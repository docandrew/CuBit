------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Clocks;
with CuBit.Launching;
with CuBit.Process_IDs;
with CuBit.Service_Replacement;
with Remote_Files;
with Startup;
with System_Snapshots.Diff;

package body Remote_Generations is
   use Interfaces;
   use type W.Status;
   use type CuBit.Launching.Switch_Answer;
   use type CuBit.Service_Replacement.Refusal;
   use type CuBit.Service_Replacement.Outcome;
   package SR renames CuBit.Service_Replacement;
   package Records renames System_Snapshots;
   package Reading renames System_Snapshots.Reading;
   package Snap_Diff renames System_Snapshots.Diff;
   use type Records.Digest;
   use type Snap_Diff.Change_Kind;

   function Launcher return CuBit.Launching.Launcher is
     (CuBit.Launching.Using (Startup.Process_Manager));

   Executables  : constant String := "executables";
   Profiles     : constant String := "profiles";
   Profile      : constant String := "profiles/system";
   Current_Name : constant String := "profiles/system/current";
   Incoming_Name : constant String := "executables/incoming";
   LF           : constant Character := ASCII.LF;
   Record_Bytes : constant := Records.Maximum_Record_Bytes;

   subtype Snapshot_Value is Records.Snapshot_Value;
   function Pin_Of (S : Snapshot_Value; Service : String) return Natural renames Records.Pin_Of;
   function Record_Text (S : Snapshot_Value) return String renames Records.Record_Text;
   function Hex (Item : Records.Digest) return String renames Records.Hex;

   function To_Wire (Item : Records.Digest) return W.Digest is
     ([for I in W.Digest_Index => Item (I)]);
   function From_Wire (Item : W.Digest) return Records.Digest is
     ([for I in W.Digest_Index => Item (I)]);

   function Decimal (Value : Unsigned_64) return String is
      Image : constant String := Value'Image;
   begin
      return Image (Image'First + 1 .. Image'Last);
   end Decimal;

   function Current_Epoch_Seconds return Unsigned_64 is
      T : CuBit.Clocks.Snapshot;
      OK : Boolean;
   begin
      CuBit.Clocks.Read (Startup.Clock, 1_000, T, OK);
      if OK and then CuBit.Clocks.Is_Valid_Wall_Time (T.Quality) then
         return T.UTC_Seconds;
      end if;
      return 0;
   end Current_Epoch_Seconds;

   function Generation_Name (N : W.Generation) return String is
     (Profile & "/" & Decimal (Unsigned_64 (N)));
   function Program_Name (Item : Records.Digest) return String is (Executables & "/" & Hex (Item));

   procedure Append_Bytes (Output : in out W.Byte_Array; Length : in out Natural; Text : String) is
      Kept : constant Natural := Natural'Min (Text'Length, Output'Length - Length);
   begin
      for I in 1 .. Kept loop
         Output (Length + I) := Character'Pos (Text (Text'First + I - 1));
      end loop;
      Length := Length + Kept;
   end Append_Bytes;

   procedure Read_Snapshot (N : W.Generation; S : out Snapshot_Value; Status : out W.Status) is
      Text : String (1 .. Record_Bytes);
      Length : Natural;
      Valid : Boolean;
   begin
      S := (others => <>);
      if N = W.No_Generation then
         Records.Set_Label (S, "Factory base image");
         Status := W.OK;
         return;
      end if;
      Remote_Files.Read_Store_Text (Generation_Name (N), Text, Length, Status);
      if Status /= W.OK then
         return;
      end if;
      Reading.Parse (Text (1 .. Length), N, S, Valid);
      if not Valid then
         Status := W.Failed;
      end if;
   end Read_Snapshot;

   procedure Numbers (Current, Latest : out W.Generation; Status : out W.Status) is
      Text : String (1 .. 16);
      Length : Natural;
      Value : Reading.Kept_Snapshot;
      Valid : Boolean;
      Size : Unsigned_64;
      Hash : W.Digest;
      Probe : W.Status;
   begin
      Current := W.No_Generation;
      Latest := W.No_Generation;
      Remote_Files.Read_Store_Text (Current_Name, Text, Length, Status);
      if Status = W.Not_Found then
         Status := W.OK;
      elsif Status = W.OK then
         Reading.Parse_Current (Text (1 .. Length), Value, Valid);
         if not Valid then
            Status := W.Failed;
            return;
         end if;
         Current := W.Generation (Value);
      else
         return;
      end if;
      for N in 1 .. W.Generation (Maximum_Generations) loop
         Remote_Files.Hash_Store (Generation_Name (N), Size, Hash, Probe);
         exit when Probe /= W.OK;
         Latest := N;
      end loop;
      if Current > Latest then
         Status := W.Failed;
      end if;
   end Numbers;

   procedure Ensure_Directories (Status : out W.Status) is
   begin
      Remote_Files.Make_Store_Directory ("", Status);
      if Status = W.OK then
         Remote_Files.Make_Store_Directory (Executables, Status);
      end if;
      if Status = W.OK then
         Remote_Files.Make_Store_Directory (Profiles, Status);
      end if;
      if Status = W.OK then
         Remote_Files.Make_Store_Directory (Profile, Status);
      end if;
   end Ensure_Directories;

   function Valid_Deadlines (Grace, Health : Unsigned_32) return Boolean is
     (Unsigned_64 (Grace) <= SR.Maximum_Stop_Grace_Ms
      and then Unsigned_64 (Health) in SR.Minimum_Health_Window_Ms .. SR.Maximum_Health_Window_Ms);

   --  Atomically switch every service whose pin differs between From and To.
   --  If a later service in a multi-service batch fails or is refused, every
   --  earlier live-switched service in the batch is reverted back to From.
   --  Persists To (when Persist_Record is True) and moves Current only on
   --  full batch success.
   procedure Switch_To
     (From, To : Snapshot_Value; Grace, Health : Unsigned_32; Persist_Record : Boolean;
      Item : in out Report; Status : out W.Status)
   is
      Diff : constant Snap_Diff.Snapshot_Diff := Snap_Diff.Compare (From, To);
      Live_Switched : array (1 .. Snap_Diff.Maximum_Service_Changes) of Positive := [others => 1];
      Live_Count : Natural := 0;
      Has_Pending_Boot : Boolean := False;

      procedure Undo_Live_Batch is
         Ignore_Answer : CuBit.Launching.Switch_Result;
      begin
         for K in reverse 1 .. Live_Count loop
            declare
               C : Snap_Diff.Service_Change renames Diff.Services (Live_Switched (K));
               Name : constant String := C.Service (1 .. C.Length);
               Old_Path : constant String :=
                 (if C.Kind = Snap_Diff.Added then ""
                  else Remote_Files.Store_Path (Program_Name (C.Old_Program)));
            begin
               CuBit.Launching.Switch_Service
                 (Launcher, Name, Old_Path, SR.Stop_Grace_Ms (Grace), SR.Health_Window_Ms (Health),
                  Ignore_Answer);
            end;
         end loop;
      end Undo_Live_Batch;
   begin
      Status := W.OK;
      Item.Target := To.Number;
      Item.Current := From.Number;

      if Diff.Service_Count > Maximum_Changed_Pins then
         Item.Result := W.Too_Many_Changes;
         return;
      end if;

      if Diff.Service_Count = 0 then
         if Persist_Record then
            Remote_Files.Write_Store_Text (Generation_Name (To.Number), Record_Text (To) & LF, Status);
         end if;
         if Status = W.OK then
            Remote_Files.Write_Store_Text (Current_Name, Reading.Current_Text (To.Number), Status);
         end if;
         Item.Result := W.Unchanged;
         Item.Current := (if Status = W.OK then To.Number else From.Number);
         return;
      end if;

      for I in 1 .. Diff.Service_Count loop
         declare
            C : Snap_Diff.Service_Change renames Diff.Services (I);
            Name : constant String := C.Service (1 .. C.Length);
            New_Path : constant String :=
              (if C.Kind = Snap_Diff.Removed then ""
               else Remote_Files.Store_Path (Program_Name (C.New_Program)));
            Answer : CuBit.Launching.Switch_Result;
         begin
            Item.Service_Length := C.Length;
            Item.Service (1 .. C.Length) := Name;
            Item.Pin := (if C.Kind = Snap_Diff.Removed then [others => 0] else To_Wire (C.New_Program));

            CuBit.Launching.Switch_Service
              (Launcher, Name, New_Path, SR.Stop_Grace_Ms (Grace), SR.Health_Window_Ms (Health), Answer);

            if Answer.Answer = CuBit.Launching.Refused_Switch and then Answer.Why = SR.Not_Replaceable then
               if C.Kind /= Snap_Diff.Removed then
                  CuBit.Launching.Stage_Service_For_Boot (Launcher, Name, New_Path, Answer);
               else
                  Answer.Answer := CuBit.Launching.Answered;
               end if;
               case Answer.Answer is
                  when CuBit.Launching.Answered =>
                     Has_Pending_Boot := True;
                  when CuBit.Launching.Refused_Switch =>
                     Undo_Live_Batch;
                     Item.Result := W.Refused;
                     Item.Detail := Unsigned_8 (SR.Refusal'Enum_Rep (Answer.Why));
                     return;
                  when CuBit.Launching.Timed_Out | CuBit.Launching.No_Process_Manager_Switch =>
                     Undo_Live_Batch;
                     Status := W.Unavailable;
                     return;
               end case;
            else
               case Answer.Answer is
                  when CuBit.Launching.Refused_Switch =>
                     Undo_Live_Batch;
                     Item.Result := W.Refused;
                     Item.Detail := Unsigned_8 (SR.Refusal'Enum_Rep (Answer.Why));
                     return;
                  when CuBit.Launching.Timed_Out | CuBit.Launching.No_Process_Manager_Switch =>
                     Undo_Live_Batch;
                     Status := W.Unavailable;
                     return;
                  when CuBit.Launching.Answered =>
                     Item.Running := CuBit.Process_IDs.To_Word (Answer.Running);
                     Item.Detail := Unsigned_8 (SR.Health_Failure'Enum_Rep (Answer.Failure));
                     case Answer.Outcome is
                        when SR.Switched =>
                           Live_Count := Live_Count + 1;
                           Live_Switched (Live_Count) := I;
                        when SR.Rolled_Back =>
                           Undo_Live_Batch;
                           Item.Result := W.Rolled_Back_Generation;
                           return;
                        when SR.Stop_Failed =>
                           Undo_Live_Batch;
                           Item.Result := W.Stop_Failed_Generation;
                           return;
                        when SR.Rollback_Failed =>
                           Undo_Live_Batch;
                           Item.Result := W.Rollback_Failed;
                           return;
                     end case;
               end case;
            end if;
         end;
      end loop;

      if Persist_Record then
         Remote_Files.Write_Store_Text (Generation_Name (To.Number), Record_Text (To) & LF, Status);
      end if;
      if Status = W.OK then
         Remote_Files.Write_Store_Text (Current_Name, Reading.Current_Text (To.Number), Status);
      end if;
      Item.Result := (if Has_Pending_Boot then W.Pending_Boot else W.Activated);
      if Status = W.OK then
         Item.Current := To.Number;
      end if;
   end Switch_To;

   procedure Activate
     (Product, Service : String; Grace, Health : Unsigned_32;
      Item : out Report; Status : out W.Status)
   is
      Current, Latest : W.Generation;
      From, To : Snapshot_Value;
      Size : Unsigned_64;
      Hash : W.Digest;
      At_Pin : Natural;
      Added : Boolean;
   begin
      Item := (others => <>);
      Item.Service_Length := Service'Length;
      Item.Service (1 .. Service'Length) := Service;
      if not Valid_Deadlines (Grace, Health) then
         Status := W.Malformed;
         return;
      end if;
      Ensure_Directories (Status);
      if Status = W.OK then
         Numbers (Current, Latest, Status);
      end if;
      if Status = W.OK then
         Read_Snapshot (Current, From, Status);
      end if;
      if Status /= W.OK then
         return;
      end if;
      Item.Current := Current;
      if Latest >= Maximum_Generations then
         Status := W.Capacity;
         return;
      end if;
      Remote_Files.Copy_To_Store (W.Workspace, Product, Incoming_Name, Size, Hash, Status);
      if Status = W.OK then
         Remote_Files.Rename_Store (Incoming_Name, Program_Name (From_Wire (Hash)), Status);
      end if;
      if Status /= W.OK then
         return;
      end if;
      Item.Pin := Hash;
      At_Pin := Pin_Of (From, Service);
      if At_Pin /= 0 and then From.Pins (At_Pin).Program = From_Wire (Hash) then
         Item.Result := W.Unchanged;
         Item.Target := Current;
         return;
      end if;
      To := From;
      To.Number := Latest + 1;
      To.Previous := Current;
      To.Created_At := Current_Epoch_Seconds;
      To.Origin := Records.Remote_Push;
      To.Starred := False;
      Records.Set_Label (To, "Updated " & Service);
      Records.Put_Pin (To, Service, From_Wire (Hash), Added);
      if not Added then
         Status := W.Capacity;
         return;
      end if;
      Switch_To (From, To, Grace, Health, Persist_Record => True, Item => Item, Status => Status);
   end Activate;

   procedure Rollback
     (Grace, Health : Unsigned_32; Item : out Report; Status : out W.Status)
   is
      Current, Latest : W.Generation;
      From, To : Snapshot_Value;
   begin
      Item := (others => <>);
      if not Valid_Deadlines (Grace, Health) then
         Status := W.Malformed;
         return;
      end if;
      Numbers (Current, Latest, Status);
      if Status /= W.OK then
         return;
      end if;
      Item.Current := Current;
      if Current = W.No_Generation then
         Item.Result := W.No_Previous_Generation;
         return;
      end if;
      Read_Snapshot (Current, From, Status);
      if Status = W.OK then
         Read_Snapshot (From.Previous, To, Status);
      end if;
      if Status /= W.OK then
         return;
      end if;
      Switch_To (From, To, Grace, Health, Persist_Record => False, Item => Item, Status => Status);
   end Rollback;

   procedure Switch_To_Snapshot
     (Target_Number : W.Generation; Grace, Health : Unsigned_32;
      Item : out Report; Status : out W.Status)
   is
      Current, Latest : W.Generation;
      From, To : Snapshot_Value;
   begin
      Item := (others => <>);
      if not Valid_Deadlines (Grace, Health) then
         Status := W.Malformed;
         return;
      end if;
      Numbers (Current, Latest, Status);
      if Status /= W.OK then
         return;
      end if;
      Item.Current := Current;
      if Target_Number > Latest then
         Status := W.Not_Found;
         return;
      end if;
      if Target_Number = Current then
         Item.Result := W.Unchanged;
         Item.Target := Current;
         return;
      end if;
      Read_Snapshot (Current, From, Status);
      if Status = W.OK then
         Read_Snapshot (Target_Number, To, Status);
      end if;
      if Status /= W.OK then
         return;
      end if;
      Switch_To (From, To, Grace, Health, Persist_Record => False, Item => Item, Status => Status);
   end Switch_To_Snapshot;

   procedure Revert_Service
     (Service : String; Target_Number : W.Generation;
      Grace, Health : Unsigned_32; Item : out Report; Status : out W.Status)
   is
      Current, Latest : W.Generation;
      From, Target, Next : Snapshot_Value;
   begin
      Item := (others => <>);
      Item.Service_Length := Service'Length;
      Item.Service (1 .. Service'Length) := Service;
      if not Valid_Deadlines (Grace, Health) then
         Status := W.Malformed;
         return;
      end if;
      Numbers (Current, Latest, Status);
      if Status /= W.OK then
         return;
      end if;
      Item.Current := Current;
      if Target_Number > Latest then
         Status := W.Not_Found;
         return;
      end if;
      if Latest >= Maximum_Generations then
         Status := W.Capacity;
         return;
      end if;
      Read_Snapshot (Current, From, Status);
      if Status = W.OK then
         Read_Snapshot (Target_Number, Target, Status);
      end if;
      if Status /= W.OK then
         return;
      end if;
      Next := Records.Revert_Service (From, Target, Service, Latest + 1, Current_Epoch_Seconds);
      Switch_To (From, Next, Grace, Health, Persist_Record => True, Item => Item, Status => Status);
   end Revert_Service;

   procedure Record_Snapshot
     (Label : String; Item : out Report; Status : out W.Status)
   is
      Current, Latest : W.Generation;
      From, Recorded : Snapshot_Value;
   begin
      Item := (others => <>);
      Ensure_Directories (Status);
      if Status = W.OK then
         Numbers (Current, Latest, Status);
      end if;
      if Status = W.OK then
         Read_Snapshot (Current, From, Status);
      end if;
      if Status /= W.OK then
         return;
      end if;
      Item.Current := Current;
      if Latest >= Maximum_Generations then
         Status := W.Capacity;
         return;
      end if;
      Recorded := From;
      Recorded.Number := Latest + 1;
      Recorded.Previous := Current;
      Recorded.Created_At := Current_Epoch_Seconds;
      Recorded.Origin := Records.Recorded;
      Recorded.Starred := True;
      Records.Set_Label (Recorded, (if Label'Length > 0 then Label else "Recorded snapshot"));
      Remote_Files.Write_Store_Text (Generation_Name (Recorded.Number), Record_Text (Recorded) & LF, Status);
      if Status = W.OK then
         Remote_Files.Write_Store_Text (Current_Name, Reading.Current_Text (Recorded.Number), Status);
      end if;
      if Status = W.OK then
         Item.Result := W.Activated;
         Item.Current := Recorded.Number;
         Item.Target := Recorded.Number;
      end if;
   end Record_Snapshot;

   procedure Diff_Snapshots
     (From_Number, To_Number : W.Generation;
      Output : out W.Byte_Array; Length : out Natural; Status : out W.Status)
   is
      Current, Latest : W.Generation;
      A, B : Snapshot_Value;
   begin
      Output := [others => 0];
      Length := 0;
      Numbers (Current, Latest, Status);
      if Status /= W.OK then
         return;
      end if;
      if From_Number > Latest or else To_Number > Latest then
         Status := W.Not_Found;
         return;
      end if;
      Read_Snapshot (From_Number, A, Status);
      if Status = W.OK then
         Read_Snapshot (To_Number, B, Status);
      end if;
      if Status /= W.OK then
         return;
      end if;
      Append_Bytes (Output, Length, Snap_Diff.Format_Diff (Snap_Diff.Compare (A, B)) & LF);
   end Diff_Snapshots;

   procedure Export_Snapshot
     (Number : W.Generation; Output : out W.Byte_Array; Length : out Natural; Status : out W.Status)
   is
      Current, Latest : W.Generation;
      S : Snapshot_Value;
   begin
      Output := [others => 0];
      Length := 0;
      Numbers (Current, Latest, Status);
      if Status /= W.OK then
         return;
      end if;
      if Number > Latest then
         Status := W.Not_Found;
         return;
      end if;
      Read_Snapshot (Number, S, Status);
      if Status /= W.OK then
         return;
      end if;
      Append_Bytes (Output, Length, Records.Export_Declarative (S));
   end Export_Snapshot;

   procedure List (Output : out W.Byte_Array; Length : out Natural; Status : out W.Status) is
      Current, Latest : W.Generation;
      Text : String (1 .. Record_Bytes);
      Got : Natural;
   begin
      Output := [others => 0];
      Length := 0;
      Numbers (Current, Latest, Status);
      if Status /= W.OK then
         return;
      end if;
      for N in 1 .. Latest loop
         Remote_Files.Read_Store_Text (Generation_Name (N), Text, Got, Status);
         if Status /= W.OK then
            return;
         end if;
         while Got > 0 and then Text (Got) in LF | ASCII.CR loop
            Got := Got - 1;
         end loop;
         Append_Bytes (Output, Length, Text (1 .. Got) & LF);
      end loop;
      Append_Bytes (Output, Length, "current " & Decimal (Unsigned_64 (Current)) & LF);
   end List;

   procedure Put_U32 (Data : in out W.Byte_Array; Offset : Positive; Value : Unsigned_32) is
   begin
      Data (Offset)     := Unsigned_8 (Shift_Right (Value, 24) and 16#FF#);
      Data (Offset + 1) := Unsigned_8 (Shift_Right (Value, 16) and 16#FF#);
      Data (Offset + 2) := Unsigned_8 (Shift_Right (Value, 8) and 16#FF#);
      Data (Offset + 3) := Unsigned_8 (Value and 16#FF#);
   end Put_U32;

   procedure Put_U64 (Data : in out W.Byte_Array; Offset : Positive; Value : Unsigned_64) is
   begin
      for I in 0 .. 7 loop
         Data (Offset + I) := Unsigned_8 (Shift_Right (Value, 56 - 8 * I) and 16#FF#);
      end loop;
   end Put_U64;

   procedure Encode (Item : Report; Data : in out W.Byte_Array) is
   begin
      Data (1) := Unsigned_8 (W.Generation_Result'Enum_Rep (Item.Result));
      Data (2) := Item.Detail;
      Put_U32 (Data, 3, Unsigned_32 (Item.Current));
      Put_U32 (Data, 7, Unsigned_32 (Item.Target));
      for I in W.Digest_Index loop
         Data (10 + I) := Item.Pin (I);
      end loop;
      Put_U64 (Data, 43, Item.Running);
   end Encode;

   function Image (Item : Report) return String is
      Service : constant String := Item.Service (1 .. Item.Service_Length);
      Prefix : constant String := (if Service'Length > 0 then Service & ": " else "");
   begin
      case Item.Result is
         when W.Activated =>
            return Prefix & "snapshot " & Decimal (Unsigned_64 (Item.Current)) & " active";
         when W.Pending_Boot =>
            return Prefix & "snapshot " & Decimal (Unsigned_64 (Item.Current)) & " pending next boot";
         when W.Unchanged =>
            return Prefix & "unchanged (snapshot " & Decimal (Unsigned_64 (Item.Current)) & ")";
         when W.Refused =>
            return Prefix & "refused (code" & Unsigned_8'Image (Item.Detail) & ")";
         when W.Rolled_Back_Generation =>
            return Prefix & "rolled back to snapshot " & Decimal (Unsigned_64 (Item.Current));
         when W.Stop_Failed_Generation =>
            return Prefix & "stop failed; snapshot " & Decimal (Unsigned_64 (Item.Current)) & " kept";
         when W.Rollback_Failed =>
            return Prefix & "rollback failed";
         when W.No_Previous_Generation =>
            return "already at factory base image (snapshot 0)";
         when W.Too_Many_Changes =>
            return "too many service pin changes for one switch";
      end case;
   end Image;

end Remote_Generations;
