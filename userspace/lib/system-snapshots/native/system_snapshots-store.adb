------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;
with System;
with System.Storage_Elements; use System.Storage_Elements;
with CuBit.Child_Exits;
with CuBit.Clocks;
with CuBit.Filesystems; use CuBit.Filesystems;
with CuBit.Handles.Memory_Objects;
with CuBit.Launch_Arguments;
with CuBit.Launch_Grants;
with CuBit.Launching;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Monotonic;
with CuBit.Outlet_Rings;
with CuBit.Process_IDs;
with CuBit.Program_Descriptions;
with CuBit.Published_Clock;
with CuBit.Service_Replacement;
with CuBit.Stream_Regions;
with CuBit.Streams;
with CuBit.Waits;
with SPARKNaCl;
with SPARKTLSCrypto.Hashing.SHA256;
with System_Snapshots.Reading;

package body System_Snapshots.Store is

   package SR renames CuBit.Service_Replacement;
   package LA renames CuBit.Launch_Arguments;
   package LG renames CuBit.Launch_Grants;
   package MO renames CuBit.Handles.Memory_Objects;
   package PP renames CuBit.Program_Descriptions;
   package SHA renames SPARKTLSCrypto.Hashing.SHA256;
   use type CuBit.Launching.Switch_Answer;
   use type CuBit.Launching.Launch_Result;
   use type SR.Refusal;
   use type SR.Outcome;
   use type Diff.Change_Kind;
   use type CuBit.Child_Exits.Termination_Kind;

   LF : constant Character := ASCII.LF;
   PAGE_BYTES : constant := 4_096;
   BUFFER_PAGES : constant := 16;          --  64 KiB transfer loan
   BUFFER_BYTES : constant := BUFFER_PAGES * PAGE_BYTES;
   MAX_PATH : constant := 4_096;

   Executables_Dir  : constant String := Storehouse_Root & "/executables";
   Profiles_Dir     : constant String := Storehouse_Root & "/profiles";
   System_Dir       : constant String := Storehouse_Root & "/profiles/system";
   Current_File     : constant String := System_Dir & "/current";
   Snapshots_Dir    : constant String := Storehouse_Root & "/snapshots";
   Config_Snap_Dir  : constant String := Snapshots_Dir & "/config";
   Vault_Snap_Dir   : constant String := Snapshots_Dir & "/vaults";
   Incoming_File    : constant String := Executables_Dir & "/incoming.local";

   FS_Endpoint    : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
   PM_Endpoint    : CuBit.Handles.Services.Process_Manager.Optional_Endpoint := (Present => False);
   Clock_Endpoint : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;

   Loan   : CuBit.Memory_Loans.Buffer;
   Buffer : System.Address := System.Null_Address;
   Ready  : Boolean := False;

   function Decimal (Value : Unsigned_64) return String is
      Image : constant String := Value'Image;
   begin
      return Image (Image'First + 1 .. Image'Last);
   end Decimal;

   function Snapshot_File (N : Snapshot_Number) return String is
     (System_Dir & "/" & Decimal (Unsigned_64 (N)));

   function Program_File (D : Digest) return String is
     (Executables_Dir & "/" & Hex (D));

   procedure Set_Msg (R : in out Action_Report; Text : String) is
      Kept : constant Natural := Natural'Min (Text'Length, Maximum_Message_Bytes);
   begin
      R.Message := [others => ' '];
      R.Message_Length := Kept;
      if Kept > 0 then
         R.Message (1 .. Kept) := Text (Text'First .. Text'First + Kept - 1);
      end if;
   end Set_Msg;

   procedure Initialize
     (Filesystem      : CuBit.Handles.Endpoint;
      Process_Manager : CuBit.Handles.Services.Process_Manager.Optional_Endpoint;
      Clock           : CuBit.Handles.Endpoint)
   is
   begin
      FS_Endpoint := Filesystem;
      PM_Endpoint := Process_Manager;
      Clock_Endpoint := Clock;
      if not Ready and then CuBit.Handles.Valid (FS_Endpoint) then
         CuBit.Memory_Loans.Create_Mapped (BUFFER_PAGES, Loan, Ready);
         if Ready then
            Buffer := Loan.Base;
         end if;
      end if;
   end Initialize;

   function Available return Boolean is
     (Ready and then CuBit.Handles.Valid (FS_Endpoint));

   function Now_UTC return Unsigned_64 is
      T : CuBit.Clocks.Snapshot;
      OK : Boolean;
   begin
      if CuBit.Handles.Valid (Clock_Endpoint) then
         CuBit.Clocks.Read (Clock_Endpoint, 1_000, T, OK);
         if OK and then CuBit.Clocks.Is_Valid_Wall_Time (T.Quality) then
            return T.UTC_Seconds;
         end if;
      end if;
      return 0;
   end Now_UTC;

   function Map_FS (Label : Unsigned_32) return Store_Status is
     (case Label is
         when REPLY_OK => OK,
         when REPLY_NOT_FOUND => Not_Found,
         when REPLY_ACCESS_DENIED | REPLY_READ_ONLY => Not_Granted,
         when REPLY_NO_SPACE => Capacity,
         when REPLY_VOLUME_UNAVAILABLE => Unavailable,
         when others => Failed);

   procedure Put_Buf (Offset : Natural; Text : String) is
      Target : String (1 .. Text'Length) with Import, Address => Buffer + Storage_Offset (Offset);
   begin
      Target := Text;
   end Put_Buf;

   function Call_FS (Req : in out Message) return Store_Status is
   begin
      Req.tag := capCall (FS_Endpoint, Req, Wait_Forever);
      return Map_FS (Req.tag.label);
   end Call_FS;

   function Call_FS_Lent (Req : in out Message; Writable : Boolean) return Store_Status is
   begin
      Req.tag := CuBit.Memory_Loans.Call_Lending
        (FS_Endpoint, Req, Loan, Writable => Writable, Deadline => Wait_Forever);
      return Map_FS (Req.tag.label);
   end Call_FS_Lent;

   function Path_Msg (Label : Unsigned_32; Length : Natural) return Message is
     (tag => (label => Label, length => 4, protocol => 0, ipc => <>, reserved => 0),
      authorityTag => 0,
      words => [0 => 0, 1 => Unsigned_64 (Length), 2 => 0, 3 => 0],
      senderDomain => <>);

   procedure Make_Dir (Path : String; Status : out Store_Status) is
      Req : Message;
   begin
      if not Available or else Path'Length not in 1 .. MAX_PATH then
         Status := Unavailable;
         return;
      end if;
      Put_Buf (0, Path);
      Req := Path_Msg (OP_MKDIR, Path'Length);
      Status := Call_FS_Lent (Req, Writable => False);
      if Req.tag.label = REPLY_ALREADY_EXISTS then
         Status := OK;
      end if;
   end Make_Dir;

   procedure Rename_Path (From, To : String; Status : out Store_Status) is
      Req : Message;
   begin
      if not Available or else From'Length not in 1 .. MAX_PATH or else To'Length not in 1 .. MAX_PATH then
         Status := Unavailable;
         return;
      end if;
      Put_Buf (0, From);
      Put_Buf (From'Length, To);
      Req := (tag => (label => OP_RENAME, length => 4, protocol => 0, ipc => <>, reserved => 0),
              authorityTag => 0,
              words => [0 => 0, 1 => Unsigned_64 (From'Length), 2 => Unsigned_64 (To'Length), 3 => 0],
              senderDomain => <>);
      Status := Call_FS_Lent (Req, Writable => False);
   end Rename_Path;

   procedure Open_File
     (Path : String; Options : Open_Options; Handle : out Unsigned_64; Status : out Store_Status)
   is
      Req : Message;
   begin
      Handle := 0;
      if not Available or else Path'Length not in 1 .. MAX_PATH then
         Status := Unavailable;
         return;
      end if;
      Put_Buf (0, Path);
      Req := Path_Msg (OP_OPEN, Path'Length);
      Req.words (2) := Unsigned_64 (Options);
      Status := Call_FS_Lent (Req, Writable => False);
      if Status = OK then
         Handle := Req.words (0);
      end if;
   end Open_File;

   procedure Close_File (Handle : in out Unsigned_64) is
      Req : Message;
      Ignore : Store_Status;
   begin
      if Handle /= 0 and then Available then
         Req := (tag => (label => OP_CLOSE, length => 1, protocol => 0, ipc => <>, reserved => 0),
                 authorityTag => 0, words => [0 => Handle, others => 0], senderDomain => <>);
         Ignore := Call_FS (Req);
      end if;
      Handle := 0;
   end Close_File;

   function File_Exists (Path : String) return Boolean is
      H : Unsigned_64;
      S : Store_Status;
   begin
      Open_File (Path, OPEN_READ_ONLY, H, S);
      if S = OK then
         Close_File (H);
         return True;
      end if;
      return False;
   end File_Exists;

   procedure Read_Text_File
     (Path : String; Text : out String; Length : out Natural; Status : out Store_Status)
   is
      H : Unsigned_64;
      Offset : Unsigned_64 := 0;
      Req : Message;
      Chunk : Natural;
   begin
      Length := 0;
      Open_File (Path, OPEN_READ_ONLY, H, Status);
      if Status /= OK then
         return;
      end if;
      while Length < Text'Length loop
         Chunk := Natural'Min (BUFFER_BYTES, Text'Length - Length);
         Req := (tag => (label => OP_READ_AT, length => 4, protocol => 0, ipc => <>, reserved => 0),
                 authorityTag => 0,
                 words => [0 => H, 1 => Offset, 2 => Unsigned_64 (Chunk), 3 => 0],
                 senderDomain => <>);
         Status := Call_FS_Lent (Req, Writable => True);
         exit when Status /= OK;
         declare
            Got : constant Natural := Natural'Min (Chunk, Natural (Req.words (0)));
            Src : String (1 .. Got) with Import, Address => Buffer;
         begin
            exit when Got = 0;
            Text (Text'First + Length .. Text'First + Length + Got - 1) := Src;
            Length := Length + Got;
            Offset := Offset + Unsigned_64 (Got);
            exit when Got < Chunk;
         end;
      end loop;
      Close_File (H);
   end Read_Text_File;

   procedure Write_Text_Atomic (Path, Text : String; Status : out Store_Status) is
      Tmp : constant String := Path & ".tmp";
      H : Unsigned_64;
      Offset : Natural := 0;
      Req : Message;
   begin
      Open_File (Tmp, OPEN_WRITE_ONLY or OPEN_CREATE or OPEN_TRUNCATE, H, Status);
      if Status /= OK then
         return;
      end if;
      while Offset < Text'Length loop
         declare
            Chunk : constant Natural := Natural'Min (BUFFER_BYTES, Text'Length - Offset);
         begin
            Put_Buf (0, Text (Text'First + Offset .. Text'First + Offset + Chunk - 1));
            Req := (tag => (label => OP_WRITE_AT, length => 4, protocol => 0, ipc => <>, reserved => 0),
                    authorityTag => 0,
                    words => [0 => H, 1 => Unsigned_64 (Offset), 2 => Unsigned_64 (Chunk), 3 => 0],
                    senderDomain => <>);
            Status := Call_FS_Lent (Req, Writable => False);
            exit when Status /= OK;
            Offset := Offset + Chunk;
         end;
      end loop;
      Close_File (H);
      if Status = OK then
         Rename_Path (Tmp, Path, Status);
      end if;
   end Write_Text_Atomic;

   --  Stream Source_Path into Dest_Temp while computing FIPS SHA-256, then
   --  rename to Target_Dir/<sha256>.
   procedure Copy_Content_Addressed
     (Source_Path, Target_Dir, Temp_Path : String; Hash : out Digest; Status : out Store_Status)
   is
      Src_H, Dst_H : Unsigned_64 := 0;
      Offset : Unsigned_64 := 0;
      Req : Message;
      Ctx : SHA.Context;
      Out_Digest : SHA.Digest;
   begin
      Hash := Zero_Digest;
      Open_File (Source_Path, OPEN_READ_ONLY, Src_H, Status);
      if Status /= OK then
         return;
      end if;
      Open_File (Temp_Path, OPEN_WRITE_ONLY or OPEN_CREATE or OPEN_TRUNCATE, Dst_H, Status);
      if Status /= OK then
         Close_File (Src_H);
         return;
      end if;
      SHA.Init (Ctx);
      loop
         Req := (tag => (label => OP_READ_AT, length => 4, protocol => 0, ipc => <>, reserved => 0),
                 authorityTag => 0,
                 words => [0 => Src_H, 1 => Offset, 2 => Unsigned_64 (BUFFER_BYTES), 3 => 0],
                 senderDomain => <>);
         Status := Call_FS_Lent (Req, Writable => True);
         exit when Status /= OK;
         declare
            Got : constant Natural := Natural'Min (BUFFER_BYTES, Natural (Req.words (0)));
         begin
            exit when Got = 0;
            declare
               Bytes : SPARKNaCl.Byte_Seq (0 .. SPARKNaCl.I32 (Got - 1)) with Import, Address => Buffer;
            begin
               SHA.Update (Ctx, Bytes);
            end;
            Req := (tag => (label => OP_WRITE_AT, length => 4, protocol => 0, ipc => <>, reserved => 0),
                    authorityTag => 0,
                    words => [0 => Dst_H, 1 => Offset, 2 => Unsigned_64 (Got), 3 => 0],
                    senderDomain => <>);
            Status := Call_FS_Lent (Req, Writable => False);
            exit when Status /= OK;
            Offset := Offset + Unsigned_64 (Got);
            exit when Got < BUFFER_BYTES;
         end;
      end loop;
      Close_File (Src_H);
      Close_File (Dst_H);
      if Status /= OK then
         return;
      end if;
      SHA.Final (Ctx, Out_Digest);
      for I in Digest_Index loop
         Hash (I) := Unsigned_8 (Out_Digest (SPARKNaCl.N32 (I - 1)));
      end loop;
      Rename_Path (Temp_Path, Target_Dir & "/" & Hex (Hash), Status);
   end Copy_Content_Addressed;

   procedure Copy_Sidecar_If_Present (Source_Path, Target_Path : String) is
      Src_H, Dst_H : Unsigned_64 := 0;
      Temp_Path    : constant String := Incoming_File & ".sig";
      Offset       : Unsigned_64 := 0;
      Req          : Message;
      St           : Store_Status := OK;
   begin
      if not File_Exists (Source_Path) then
         return;
      end if;
      Open_File (Source_Path, OPEN_READ_ONLY, Src_H, St);
      if St /= OK then
         return;
      end if;
      Open_File (Temp_Path, OPEN_WRITE_ONLY or OPEN_CREATE or OPEN_TRUNCATE, Dst_H, St);
      if St /= OK then
         Close_File (Src_H);
         return;
      end if;
      loop
         Req := (tag => (label => OP_READ_AT, length => 4, protocol => 0, ipc => <>, reserved => 0),
                 authorityTag => 0,
                 words => [0 => Src_H, 1 => Offset, 2 => Unsigned_64 (BUFFER_BYTES), 3 => 0],
                 senderDomain => <>);
         St := Call_FS_Lent (Req, Writable => True);
         exit when St /= OK;
         declare
            Got : constant Natural := Natural'Min (BUFFER_BYTES, Natural (Req.words (0)));
         begin
            exit when Got = 0;
            Req := (tag => (label => OP_WRITE_AT, length => 4, protocol => 0, ipc => <>, reserved => 0),
                    authorityTag => 0,
                    words => [0 => Dst_H, 1 => Offset, 2 => Unsigned_64 (Got), 3 => 0],
                    senderDomain => <>);
            St := Call_FS_Lent (Req, Writable => False);
            exit when St /= OK;
            Offset := Offset + Unsigned_64 (Got);
            exit when Got < BUFFER_BYTES;
         end;
      end loop;
      Close_File (Src_H);
      Close_File (Dst_H);
      if St = OK and then Offset > 0 then
         Rename_Path (Temp_Path, Target_Path, St);
      end if;
   end Copy_Sidecar_If_Present;

   procedure Ensure_Store_Dirs (Status : out Store_Status) is
   begin
      Make_Dir (Storehouse_Root, Status);
      if Status = OK then Make_Dir (Executables_Dir, Status); end if;
      if Status = OK then Make_Dir (Profiles_Dir, Status); end if;
      if Status = OK then Make_Dir (System_Dir, Status); end if;
   end Ensure_Store_Dirs;

   procedure Numbers (Current, Latest : out Snapshot_Number; Status : out Store_Status) is
      Buf : String (1 .. 16);
      Len : Natural;
      Cur : Reading.Kept_Snapshot;
      Valid : Boolean;
   begin
      Current := Image_Snapshot;
      Latest := Image_Snapshot;
      Read_Text_File (Current_File, Buf, Len, Status);
      if Status = Not_Found then
         Status := OK;
      elsif Status = OK then
         Reading.Parse_Current (Buf (1 .. Len), Cur, Valid);
         if not Valid then
            Status := Invalid_Record;
            return;
         end if;
         Current := Snapshot_Number (Cur);
      else
         return;
      end if;
      for N in 1 .. Snapshot_Number (Reading.Maximum_Snapshots) loop
         exit when not File_Exists (Snapshot_File (N));
         Latest := N;
      end loop;
      if Current > Latest then
         Status := Invalid_Record;
      end if;
   end Numbers;

   procedure Read_Snapshot
     (N : Snapshot_Number; S : out Snapshot_Value; Status : out Store_Status)
   is
      Buf : String (1 .. Maximum_Record_Bytes);
      Len : Natural;
      Valid : Boolean;
   begin
      S := (others => <>);
      if N = Image_Snapshot then
         Set_Label (S, "Factory base image");
         Status := OK;
         return;
      end if;
      Read_Text_File (Snapshot_File (N), Buf, Len, Status);
      if Status /= OK then
         return;
      end if;
      Reading.Parse (Buf (1 .. Len), N, S, Valid);
      if not Valid then
         Status := Invalid_Record;
      end if;
   end Read_Snapshot;

   procedure Compare_Snapshots
     (From_N, To_N : Snapshot_Number;
      Result : out Diff.Snapshot_Diff; Status : out Store_Status)
   is
      A, B : Snapshot_Value;
   begin
      Result := (others => <>);
      Read_Snapshot (From_N, A, Status);
      if Status = OK then
         Read_Snapshot (To_N, B, Status);
      end if;
      if Status = OK then
         Result := Diff.Compare (A, B);
      end if;
   end Compare_Snapshots;

   --  Multi-service atomic batch switch via procmgr (rolls back earlier live
   --  switches in the batch if a later service fails its health window).
   procedure Switch_Batch
     (From, To : Snapshot_Value; Grace_Ms, Health_Ms : Unsigned_32; Persist_Record : Boolean;
      Report : out Action_Report)
   is
      D : constant Diff.Snapshot_Diff := Diff.Compare (From, To);
      Live_Switched : array (1 .. Diff.Maximum_Service_Changes) of Positive := [others => 1];
      Live_Count : Natural := 0;
      Has_Pending_Boot : Boolean := False;
      Status : Store_Status := OK;
      Launcher : constant CuBit.Launching.Launcher := CuBit.Launching.Using (PM_Endpoint);

      procedure Undo_Live_Batch is
         Ignore : CuBit.Launching.Switch_Result;
      begin
         for K in reverse 1 .. Live_Count loop
            declare
               C : Diff.Service_Change renames D.Services (Live_Switched (K));
               Name : constant String := C.Service (1 .. C.Length);
               Old_Path : constant String :=
                 (if C.Kind = Diff.Added then "" else Program_File (C.Old_Program));
            begin
               CuBit.Launching.Switch_Service
                 (Launcher, Name, Old_Path, SR.Stop_Grace_Ms (Grace_Ms),
                  SR.Health_Window_Ms (Health_Ms), Ignore);
            end;
         end loop;
      end Undo_Live_Batch;
   begin
      Report := (Outcome => Store_Error, Status => OK, Current => From.Number,
                 Target => To.Number, others => <>);

      if D.Service_Count > Maximum_Pins then
         Report.Outcome := Too_Many_Changes;
         Set_Msg (Report, "too many service changes in one batch");
         return;
      end if;

      if D.Service_Count = 0 then
         if Persist_Record then
            Write_Text_Atomic (Snapshot_File (To.Number), Record_Text (To) & LF, Status);
         end if;
         if Status = OK then
            Write_Text_Atomic (Current_File, Reading.Current_Text (Reading.Kept_Snapshot (To.Number)), Status);
         end if;
         Report.Status := Status;
         if Status = OK then
            Report.Outcome := Unchanged;
            Report.Current := To.Number;
            Set_Msg (Report, "snapshot #" & Decimal (Unsigned_64 (To.Number)) & " active (no service change)");
         else
            Set_Msg (Report, "could not write snapshot record");
         end if;
         return;
      end if;

      if not PM_Endpoint.Present then
         Report.Status := Unavailable;
         Set_Msg (Report, "process-manager endpoint unavailable");
         return;
      end if;

      for I in 1 .. D.Service_Count loop
         declare
            C : Diff.Service_Change renames D.Services (I);
            Name : constant String := C.Service (1 .. C.Length);
            New_Path : constant String :=
              (if C.Kind = Diff.Removed then "" else Program_File (C.New_Program));
            Answer : CuBit.Launching.Switch_Result;
         begin
            Report.Pin := (if C.Kind = Diff.Removed then Zero_Digest else C.New_Program);
            CuBit.Launching.Switch_Service
              (Launcher, Name, New_Path, SR.Stop_Grace_Ms (Grace_Ms),
               SR.Health_Window_Ms (Health_Ms), Answer);

            if Answer.Answer = CuBit.Launching.Refused_Switch and then Answer.Why = SR.Not_Replaceable then
               if C.Kind /= Diff.Removed then
                  CuBit.Launching.Stage_Service_For_Boot (Launcher, Name, New_Path, Answer);
               else
                  Answer.Answer := CuBit.Launching.Answered;
               end if;
               case Answer.Answer is
                  when CuBit.Launching.Answered =>
                     Has_Pending_Boot := True;
                  when CuBit.Launching.Refused_Switch =>
                     Undo_Live_Batch;
                     Report.Outcome := Refused;
                     Report.Detail := Unsigned_8 (SR.Refusal'Enum_Rep (Answer.Why));
                     Set_Msg (Report, Name & " refused for boot: " & SR.Refusal_Name (Answer.Why));
                     return;
                  when CuBit.Launching.Timed_Out | CuBit.Launching.No_Process_Manager_Switch =>
                     Undo_Live_Batch;
                     Report.Status := Unavailable;
                     Set_Msg (Report, "procmgr unavailable during boot staging of " & Name);
                     return;
               end case;
            else
               case Answer.Answer is
                  when CuBit.Launching.Refused_Switch =>
                     Undo_Live_Batch;
                     Report.Outcome := Refused;
                     Report.Detail := Unsigned_8 (SR.Refusal'Enum_Rep (Answer.Why));
                     Set_Msg (Report, Name & " refused: " & SR.Refusal_Name (Answer.Why)
                              & (if Answer.Why = SR.Switch_Off
                                 then " (turn on Allow app replacement in Deskbar)" else ""));
                     return;
                  when CuBit.Launching.Timed_Out | CuBit.Launching.No_Process_Manager_Switch =>
                     Undo_Live_Batch;
                     Report.Status := Unavailable;
                     Set_Msg (Report, "procmgr timed out switching " & Name);
                     return;
                  when CuBit.Launching.Answered =>
                     Report.Running_PID := CuBit.Process_IDs.To_Word (Answer.Running);
                     Report.Detail := Unsigned_8 (SR.Health_Failure'Enum_Rep (Answer.Failure));
                     case Answer.Outcome is
                        when SR.Switched =>
                           Live_Count := Live_Count + 1;
                           Live_Switched (Live_Count) := I;
                        when SR.Rolled_Back =>
                           Undo_Live_Batch;
                           Report.Outcome := Rolled_Back;
                           Set_Msg (Report, Name & " failed health window; rolled back to snapshot #"
                                    & Decimal (Unsigned_64 (From.Number)));
                           return;
                        when SR.Stop_Failed =>
                           Undo_Live_Batch;
                           Report.Outcome := Stop_Failed;
                           Set_Msg (Report, Name & " did not stop within grace period");
                           return;
                        when SR.Rollback_Failed =>
                           Undo_Live_Batch;
                           Report.Outcome := Rollback_Failed;
                           Set_Msg (Report, Name & " rollback failed");
                           return;
                     end case;
               end case;
            end if;
         end;
      end loop;

      if Persist_Record then
         Write_Text_Atomic (Snapshot_File (To.Number), Record_Text (To) & LF, Status);
      end if;
      if Status = OK then
         Write_Text_Atomic (Current_File, Reading.Current_Text (Reading.Kept_Snapshot (To.Number)), Status);
      end if;
      Report.Status := Status;
      if Status = OK then
         Report.Current := To.Number;
         Report.Outcome := (if Has_Pending_Boot then Pending_Boot else Activated);
         Set_Msg (Report, "snapshot #" & Decimal (Unsigned_64 (To.Number))
                  & (if Has_Pending_Boot then " staged for next boot" else " active")
                  & " (" & Decimal (Unsigned_64 (D.Service_Count)) & " service"
                  & (if D.Service_Count = 1 then "" else "s") & " updated)");
      else
         Set_Msg (Report, "switched services, but failed to persist snapshot record");
      end if;
   end Switch_Batch;

   procedure Activate_Service
     (Service, Source_Path : String;
      Grace_Ms : Unsigned_32 := 0; Health_Ms : Unsigned_32 := 5_000;
      Origin : Snapshot_Origin := Local_Build; Label : String := "";
      Report : out Action_Report)
   is
      Current, Latest : Snapshot_Number;
      From, To : Snapshot_Value;
      Hash : Digest;
      Status : Store_Status;
      Added : Boolean;
      At_Pin : Natural;
   begin
      Report := (others => <>);
      if not Valid_Service_Name (Service) then
         Report.Status := Invalid_Record;
         Set_Msg (Report, "invalid service name: " & Service);
         return;
      end if;
      Ensure_Store_Dirs (Status);
      if Status = OK then Numbers (Current, Latest, Status); end if;
      if Status = OK then Read_Snapshot (Current, From, Status); end if;
      if Status /= OK then
         Report.Status := Status;
         Set_Msg (Report, "storehouse unavailable (" & Store_Status'Image (Status) & ")");
         return;
      end if;
      Report.Current := Current;
      if Latest >= Snapshot_Number (Reading.Maximum_Snapshots) then
         Report.Status := Capacity;
         Set_Msg (Report, "snapshot capacity reached");
         return;
      end if;
      Copy_Content_Addressed (Source_Path, Executables_Dir, Incoming_File, Hash, Status);
      if Status /= OK then
         Report.Status := Status;
         Set_Msg (Report, "could not stage " & Source_Path & " (" & Store_Status'Image (Status) & ")");
         return;
      end if;
      if Service = "com.cubit-os.kernel" then
         Copy_Sidecar_If_Present (Source_Path & ".cbsig", Program_File (Hash) & ".cbsig");
      end if;
      At_Pin := Pin_Of (From, Service);
      if At_Pin /= 0 and then From.Pins (At_Pin).Program = Hash then
         Report.Outcome := Unchanged;
         Report.Target := Current;
         Report.Pin := Hash;
         Set_Msg (Report, Service & " already runs " & Hex (Hash) (1 .. 12));
         return;
      end if;
      To := From;
      To.Number := Latest + 1;
      To.Previous := Current;
      To.Created_At := Now_UTC;
      To.Origin := Origin;
      To.Starred := False;
      Set_Label (To, (if Label'Length > 0 then Label else "Updated " & Service));
      Put_Pin (To, Service, Hash, Added);
      if not Added then
         Report.Status := Capacity;
         Set_Msg (Report, "too many pinned services");
         return;
      end if;
      Switch_Batch (From, To, Grace_Ms, Health_Ms, Persist_Record => True, Report => Report);
   end Activate_Service;

   procedure Activate_By_Digest
     (Service : String; Program_Digest : Digest;
      Grace_Ms : Unsigned_32 := 0; Health_Ms : Unsigned_32 := 5_000;
      Origin : Snapshot_Origin := Local_Build; Label : String := "";
      Report : out Action_Report)
   is
      Current, Latest : Snapshot_Number;
      From, To : Snapshot_Value;
      Status : Store_Status;
      Added : Boolean;
   begin
      Report := (others => <>);
      if not Valid_Service_Name (Service) then
         Report.Status := Invalid_Record;
         Set_Msg (Report, "invalid service name: " & Service);
         return;
      end if;
      Ensure_Store_Dirs (Status);
      if Status = OK then Numbers (Current, Latest, Status); end if;
      if Status /= OK then
         Report.Status := Status;
         Set_Msg (Report, "could not access storehouse");
         return;
      end if;
      Report.Current := Current;
      if Latest >= Snapshot_Number (Reading.Maximum_Snapshots) then
         Report.Status := Capacity;
         Set_Msg (Report, "snapshot capacity reached");
         return;
      end if;
      if not File_Exists (Program_File (Program_Digest)) then
         Report.Status := Not_Found;
         Set_Msg (Report, "executable not found in storehouse: " & Hex (Program_Digest));
         return;
      end if;
      Read_Snapshot (Current, From, Status);
      if Status /= OK then
         Report.Status := Status;
         Set_Msg (Report, "could not read current snapshot");
         return;
      end if;
      To := From;
      To.Number := Latest + 1;
      To.Previous := Current;
      To.Created_At := Now_UTC;
      To.Origin := Origin;
      To.Starred := False;
      Set_Label (To, (if Label'Length > 0 then Label else "Updated " & Service));
      Put_Pin (To, Service, Program_Digest, Added);
      if not Added then
         Report.Status := Capacity;
         Set_Msg (Report, "too many pinned services");
         return;
      end if;
      Switch_Batch (From, To, Grace_Ms, Health_Ms, Persist_Record => True, Report => Report);
   end Activate_By_Digest;

   procedure Unlink_File (Path : String) is
      Req : Message;
      Ignore : Store_Status;
      pragma Unreferenced (Ignore);
   begin
      if not Available or else Path'Length not in 1 .. MAX_PATH then
         return;
      end if;
      Put_Buf (0, Path);
      Req := Path_Msg (OP_UNLINK, Path'Length);
      Ignore := Call_FS_Lent (Req, Writable => False);
   end Unlink_File;

   procedure GC_Storehouse
     (Keep_Recent : Natural;
      Removed     : out Natural;
      Kept        : out Natural;
      Status      : out Store_Status)
   is
      Current, Latest : Snapshot_Number;
      Max_Refs : constant := 256;
      type Digest_List is array (1 .. Max_Refs) of Digest;
      Keep_Digests : Digest_List := [others => Zero_Digest];
      Keep_Count   : Natural := 0;
      Prune_Digests : Digest_List := [others => Zero_Digest];
      Prune_Count   : Natural := 0;
      S : Snapshot_Value;
      St : Store_Status;
      Cutoff : Snapshot_Number;

      function Contains (List : Digest_List; Count : Natural; D : Digest) return Boolean is
      begin
         for I in 1 .. Count loop
            if List (I) = D then
               return True;
            end if;
         end loop;
         return False;
      end Contains;

      procedure Add_Unique (List : in out Digest_List; Count : in out Natural; D : Digest) is
      begin
         if not Contains (List, Count, D) and then Count < Max_Refs then
            Count := Count + 1;
            List (Count) := D;
         end if;
      end Add_Unique;
   begin
      Removed := 0;
      Kept := 0;
      Numbers (Current, Latest, Status);
      if Status /= OK then
         return;
      end if;
      if Latest = Image_Snapshot then
         return;
      end if;
      Cutoff := (if Natural (Latest) > Keep_Recent
                 then Latest - Snapshot_Number (Keep_Recent)
                 else Image_Snapshot);

      for N in Snapshot_Number range 1 .. Latest loop
         Read_Snapshot (N, S, St);
         if St = OK then
            if N = Current or else S.Starred or else N > Cutoff then
               Kept := Kept + 1;
               for P in 1 .. S.Count loop
                  Add_Unique (Keep_Digests, Keep_Count, S.Pins (P).Program);
               end loop;
            else
               for P in 1 .. S.Count loop
                  Add_Unique (Prune_Digests, Prune_Count, S.Pins (P).Program);
               end loop;
               Unlink_File (Snapshot_File (N));
               Removed := Removed + 1;
            end if;
         end if;
      end loop;

      for I in 1 .. Prune_Count loop
         if not Contains (Keep_Digests, Keep_Count, Prune_Digests (I)) then
            Unlink_File (Program_File (Prune_Digests (I)));
            Unlink_File (Program_File (Prune_Digests (I)) & ".cbsig");
         end if;
      end loop;
      Status := OK;
   end GC_Storehouse;

   procedure Switch_To_Snapshot
     (Target_Number : Snapshot_Number;
      Grace_Ms : Unsigned_32 := 2_000; Health_Ms : Unsigned_32 := 5_000;
      Report : out Action_Report)
   is
      Current, Latest : Snapshot_Number;
      From, To : Snapshot_Value;
      Status : Store_Status;
   begin
      Report := (others => <>);
      Numbers (Current, Latest, Status);
      if Status /= OK then
         Report.Status := Status;
         Set_Msg (Report, "could not read snapshot index");
         return;
      end if;
      Report.Current := Current;
      if Target_Number > Latest then
         Report.Status := Not_Found;
         Set_Msg (Report, "snapshot #" & Decimal (Unsigned_64 (Target_Number)) & " not found");
         return;
      end if;
      if Target_Number = Current then
         Report.Outcome := Unchanged;
         Report.Target := Current;
         Set_Msg (Report, "already on snapshot #" & Decimal (Unsigned_64 (Current)));
         return;
      end if;
      Read_Snapshot (Current, From, Status);
      if Status = OK then Read_Snapshot (Target_Number, To, Status); end if;
      if Status /= OK then
         Report.Status := Status;
         Set_Msg (Report, "could not read snapshot record");
         return;
      end if;
      Switch_Batch (From, To, Grace_Ms, Health_Ms, Persist_Record => False, Report => Report);
   end Switch_To_Snapshot;

   procedure Rollback
     (Grace_Ms : Unsigned_32 := 2_000; Health_Ms : Unsigned_32 := 5_000;
      Report : out Action_Report)
   is
      Current, Latest : Snapshot_Number;
      From, To : Snapshot_Value;
      Status : Store_Status;
   begin
      Report := (others => <>);
      Numbers (Current, Latest, Status);
      if Status /= OK then
         Report.Status := Status;
         Set_Msg (Report, "could not read snapshot index");
         return;
      end if;
      Report.Current := Current;
      if Current = Image_Snapshot then
         Report.Outcome := No_Previous;
         Set_Msg (Report, "already at factory base image (snapshot #0)");
         return;
      end if;
      Read_Snapshot (Current, From, Status);
      if Status = OK then Read_Snapshot (From.Previous, To, Status); end if;
      if Status /= OK then
         Report.Status := Status;
         Set_Msg (Report, "could not read previous snapshot");
         return;
      end if;
      Switch_Batch (From, To, Grace_Ms, Health_Ms, Persist_Record => False, Report => Report);
   end Rollback;

   procedure Revert_Service
     (Service : String; Target_Number : Snapshot_Number;
      Grace_Ms : Unsigned_32 := 2_000; Health_Ms : Unsigned_32 := 5_000;
      Report : out Action_Report)
   is
      Current, Latest : Snapshot_Number;
      From, Target, Next : Snapshot_Value;
      Status : Store_Status;
   begin
      Report := (others => <>);
      if not Valid_Service_Name (Service) then
         Report.Status := Invalid_Record;
         Set_Msg (Report, "invalid service name: " & Service);
         return;
      end if;
      Numbers (Current, Latest, Status);
      if Status /= OK then
         Report.Status := Status;
         Set_Msg (Report, "could not read snapshot index");
         return;
      end if;
      Report.Current := Current;
      if Target_Number > Latest then
         Report.Status := Not_Found;
         Set_Msg (Report, "snapshot #" & Decimal (Unsigned_64 (Target_Number)) & " not found");
         return;
      end if;
      if Latest >= Snapshot_Number (Reading.Maximum_Snapshots) then
         Report.Status := Capacity;
         Set_Msg (Report, "snapshot capacity reached");
         return;
      end if;
      Read_Snapshot (Current, From, Status);
      if Status = OK then Read_Snapshot (Target_Number, Target, Status); end if;
      if Status /= OK then
         Report.Status := Status;
         Set_Msg (Report, "could not read snapshot records");
         return;
      end if;
      Next := System_Snapshots.Revert_Service (From, Target, Service, Latest + 1, Now_UTC);
      Switch_Batch (From, Next, Grace_Ms, Health_Ms, Persist_Record => True, Report => Report);
   end Revert_Service;

   procedure Record_Snapshot
     (Label          : String;
      Config_DB_Path : String := "@system/system-config.sqlite";
      Vault_Path     : String := "@system/secrets/vault-0000000000000000.cbvt";
      Report         : out Action_Report)
   is
      Current, Latest : Snapshot_Number;
      From, Snap : Snapshot_Value;
      Status, Aux : Store_Status;
      Digest_Val : Digest;
   begin
      Report := (others => <>);
      Ensure_Store_Dirs (Status);
      if Status = OK then Numbers (Current, Latest, Status); end if;
      if Status = OK then Read_Snapshot (Current, From, Status); end if;
      if Status /= OK then
         Report.Status := Status;
         Set_Msg (Report, "could not access storehouse");
         return;
      end if;
      Report.Current := Current;
      if Latest >= Snapshot_Number (Reading.Maximum_Snapshots) then
         Report.Status := Capacity;
         Set_Msg (Report, "snapshot capacity reached");
         return;
      end if;
      Snap := From;
      Snap.Number := Latest + 1;
      Snap.Previous := Current;
      Snap.Created_At := Now_UTC;
      Snap.Origin := Recorded;
      Snap.Starred := True;
      Set_Label (Snap, (if Label'Length > 0 then Label else "Recorded snapshot"));

      --  Optional local-only SQLite config backup (never exported to GitOps).
      if Config_DB_Path'Length > 0 and then File_Exists (Config_DB_Path) then
         Make_Dir (Snapshots_Dir, Aux);
         if Aux = OK then Make_Dir (Config_Snap_Dir, Aux); end if;
         if Aux = OK then
            Copy_Content_Addressed (Config_DB_Path, Config_Snap_Dir, Config_Snap_Dir & "/incoming.tmp",
                                    Digest_Val, Aux);
            if Aux = OK then
               Snap.Has_Config_DB := True;
               Snap.Config_DB := Digest_Val;
            end if;
         end if;
      end if;

      --  Optional local-only machine-bound AES-256-GCM vault backup (never exported).
      if Vault_Path'Length > 0 and then File_Exists (Vault_Path) then
         Make_Dir (Snapshots_Dir, Aux);
         if Aux = OK then Make_Dir (Vault_Snap_Dir, Aux); end if;
         if Aux = OK then
            Copy_Content_Addressed (Vault_Path, Vault_Snap_Dir, Vault_Snap_Dir & "/incoming.tmp",
                                    Digest_Val, Aux);
            if Aux = OK then
               Snap.Has_Secrets_Vault := True;
               Snap.Secrets_Vault := Digest_Val;
            end if;
         end if;
      end if;

      Write_Text_Atomic (Snapshot_File (Snap.Number), Record_Text (Snap) & LF, Status);
      if Status = OK then
         Write_Text_Atomic (Current_File, Reading.Current_Text (Reading.Kept_Snapshot (Snap.Number)), Status);
      end if;
      Report.Status := Status;
      if Status = OK then
         Report.Outcome := Activated;
         Report.Current := Snap.Number;
         Report.Target := Snap.Number;
         Set_Msg (Report, "recorded " & Diff.Summary_Line (Snap, Is_Current => True));
      else
         Set_Msg (Report, "failed to write recorded snapshot");
      end if;
   end Record_Snapshot;

   procedure Toggle_Starred
     (N : Snapshot_Number; New_Starred : out Boolean; Status : out Store_Status)
   is
      S : Snapshot_Value;
   begin
      New_Starred := False;
      if N = Image_Snapshot then
         New_Starred := True;
         Status := OK;
         return;
      end if;
      Read_Snapshot (N, S, Status);
      if Status /= OK then
         return;
      end if;
      S.Starred := not S.Starred;
      New_Starred := S.Starred;
      Write_Text_Atomic (Snapshot_File (N), Record_Text (S) & LF, Status);
   end Toggle_Starred;

   procedure Export_Declarative_Snapshot
     (N           : Snapshot_Number;
      Target_Path : String;
      Text        : out String;
      Text_Length : out Natural;
      Status      : out Store_Status)
   is
      S : Snapshot_Value;
   begin
      Text_Length := 0;
      Read_Snapshot (N, S, Status);
      if Status /= OK then
         return;
      end if;
      declare
         Exported : constant String := Export_Declarative (S);
         Kept : constant Natural := Natural'Min (Exported'Length, Text'Length);
      begin
         if Target_Path'Length > 0 then
            Write_Text_Atomic (Target_Path, Exported, Status);
            if Status /= OK then
               return;
            end if;
         end if;
         Text_Length := Kept;
         if Kept > 0 then
            Text (Text'First .. Text'First + Kept - 1) := Exported (Exported'First .. Exported'First + Kept - 1);
         end if;
      end;
   end Export_Declarative_Snapshot;

   --  Run native ccl-build.app locally on CuBit, streaming stdout/stderr from
   --  launcher-owned outlet rings into a log file and returning a tail summary.
   procedure Build_Component
     (Component_Rel_Path : String;
      Work_Root          : String := "@system/work";
      Log_File           : String := "@system/work/last-build.log";
      Exit_Code          : out Integer;
      Summary            : out String;
      Summary_Length     : out Natural;
      Status             : out Store_Status)
   is
      Program : constant String := "ccl-build.app";
      Toolchain_Import : constant String := "gnat-15.3.0-cubit=/toolchain";
      Workspace_Abs : constant String := "/work/remote";
      Block : LA.Builder;
      Block_Len : LA.Present_Length;
      Places : LG.Builder;
      Region : LG.Bytes (1 .. LG.Maximum_Bytes);
      Region_Len : LG.Byte_Count := 0;
      Accepted, Added : Boolean := True;

      Ring_Pages : constant Positive := 16;
      Ring_Bases : array (1 .. 2) of Unsigned_64 := [others => 0];
      Ring_Refs  : array (1 .. 2) of MO.Memory := [others => MO.No_Memory];
      Ring_Lent  : array (1 .. 2) of Boolean := [others => False];
      Rings      : CuBit.Outlet_Rings.Table := (others => <>);
      Child      : CuBit.Launching.Child;
      Launched   : CuBit.Launching.Launch_Result;
      Failure    : LA.Launch_Failure;
      Launcher   : constant CuBit.Launching.Launcher := CuBit.Launching.Using (PM_Endpoint);

      Max_Log : constant := 32_768;
      type Log_Access is access String (1 .. Max_Log);
      Log_Buf : constant Log_Access := new String (1 .. Max_Log);
      Log_Len : Natural := 0;

      procedure Arg (T : String) is
      begin
         if Accepted then
            LA.Add_Argument (Block, T, Added);
            Accepted := Added;
         end if;
      end Arg;

      procedure Append_Log (Data : String) is
         Room : constant Natural := Max_Log - Log_Len;
         Take : constant Natural := Natural'Min (Room, Data'Length);
      begin
         if Take > 0 then
            Log_Buf (Log_Len + 1 .. Log_Len + Take) := Data (Data'First .. Data'First + Take - 1);
            Log_Len := Log_Len + Take;
         end if;
      end Append_Log;

      procedure Drain_Ring (Base : Unsigned_64) is
         Str : String (1 .. 4_096);
         Got : Natural;
      begin
         if Base = 0 then
            return;
         end if;
         loop
            Got := CuBit.Stream_Regions.Read_Owned (Base, Ring_Pages, Str'Address, Str'Length);
            exit when Got = 0;
            Append_Log (Str (1 .. Got));
         end loop;
      end Drain_Ring;

      procedure Release_Rings is
         Ignore_Rev : Boolean;
         pragma Unreferenced (Ignore_Rev);
      begin
         for I in Ring_Refs'Range loop
            if Ring_Lent (I) and then MO.Valid (Ring_Refs (I)) then
               Ignore_Rev := MO.Close (Ring_Refs (I));
               Ring_Refs (I) := MO.No_Memory;
               Ring_Lent (I) := False;
            end if;
         end loop;
      end Release_Rings;
      Use_Vmhost : constant Boolean := File_Exists ("@vmhost/build-params.ccl");
      Source_Abs : constant String := (if Use_Vmhost then "@vmhost" else Workspace_Abs);
   begin
      Exit_Code := -1;
      Summary_Length := 0;
      Status := OK;

      if not Available or else not PM_Endpoint.Present then
         Status := Unavailable;
         return;
      end if;

      LA.Start (Block);
      Arg (Program);
      Arg ("build");
      Arg ("--store");
      Arg ("/storehouse");
      Arg ("--source-root");
      Arg (Source_Abs);
      Arg ("--import");
      Arg (Toolchain_Import);
      Arg ("--out");
      Arg (Workspace_Abs & "/out");
      Arg ("--signing");
      Arg ("secrets");
      Arg ("--jobs");
      declare
         Jobs_Img : constant String := Positive'Image (CuBit.Published_Clock.Online_CPUs);
      begin
         Arg (Jobs_Img (Jobs_Img'First + 1 .. Jobs_Img'Last));
      end;
      Arg (Source_Abs & "/" & Component_Rel_Path);
      LA.Finish (Block, Block_Len, Added);
      Accepted := Accepted and Added;

      LG.Start (Places);
      LG.Add (Places, LG.All_Rights, "@system/storehouse", Added);
      Accepted := Accepted and Added;
      LG.Add (Places, LG.Read_Right, "@system/toolchain", Added);
      Accepted := Accepted and Added;
      LG.Add (Places, LG.Read_Right, "@system/tools", Added);
      Accepted := Accepted and Added;
      if Use_Vmhost then
         LG.Add (Places, LG.Read_Right, "@vmhost", Added);
         Accepted := Accepted and Added;
      end if;
      LG.Add (Places, LG.All_Rights, Work_Root & "/remote", Added);
      Accepted := Accepted and Added;
      LG.Finish (Places, Region, Region_Len);

      if not Accepted then
         Status := Invalid_Record;
         return;
      end if;

      --  Attach stdout/stderr outlet rings via program descriptor.
      declare
         Descriptor : PP.Bytes (1 .. PP.Maximum_Descriptor_Bytes);
         Desc_Len   : PP.Descriptor_Length;
         Desc_Res   : CuBit.Launching.Launch_Result;
         Desc_Fail  : LA.Launch_Failure;
         Sig        : PP.Signature;
         Idx        : PP.Connector_Index;
         OK, Found  : Boolean;
         Grant      : Unsigned_64;
         Out_Names  : constant array (1 .. 2) of access constant String :=
           [1 => new String'("unix.stdout"), 2 => new String'("unix.stderr")];
      begin
         CuBit.Launching.Describe (Launcher, Program, Descriptor, Desc_Len, Desc_Res, Desc_Fail);
         if Desc_Res = CuBit.Launching.Launched and then Desc_Len > 0 then
            PP.Decode (Descriptor (1 .. Desc_Len), Sig, OK);
            if OK then
               for O in 1 .. 2 loop
                  PP.Find_Connector (Sig, Out_Names (O).all, Idx, Found);
                  if Found then
                     CuBit.Launching.Lend_Ring
                       (Launcher, Ring_Pages, CuBit.Streams.TYPE_TEXT_LINE,
                        Ring_Bases (O), Grant, Ring_Refs (O), OK);
                     if OK then
                        Rings.Count := Rings.Count + 1;
                        Rings.Entries (Rings.Count) := (Outlet => Idx, Grant => Grant);
                        Ring_Lent (O) := True;
                     end if;
                  end if;
               end loop;
            end if;
         end if;
      end;

      CuBit.Launching.Launch
        (Launcher, Program, Block.Data (1 .. Block_Len), Region (1 .. Region_Len),
         Child, Launched, Failure, Rings);

      if Launched /= CuBit.Launching.Launched then
         Release_Rings;
         Status := Not_Granted;
         declare
            Msg : constant String := "ccl-build.app launch refused (" & LA.Launch_Failure'Image (Failure) & ")";
            Kept : constant Natural := Natural'Min (Msg'Length, Summary'Length);
         begin
            Summary_Length := Kept;
            Summary (Summary'First .. Summary'First + Kept - 1) := Msg (Msg'First .. Msg'First + Kept - 1);
         end;
         return;
      end if;

      declare
         Deadline : constant Unsigned_64 := CuBit.Monotonic.Milliseconds + 300_000;
         Ended    : CuBit.Child_Exits.Report;
         Done     : Boolean := False;
         Ignore_S : Unsigned_64;
         pragma Unreferenced (Ignore_S);
      begin
         loop
            Drain_Ring (Ring_Bases (1));
            Drain_Ring (Ring_Bases (2));
            CuBit.Launching.Poll_Exit (Child, Done, Ended);
            exit when Done or else CuBit.Monotonic.Milliseconds >= Deadline;
            Ignore_S := CuBit.Waits.Sleep_For (50);
         end loop;
         Drain_Ring (Ring_Bases (1));
         Drain_Ring (Ring_Bases (2));
         if Done then
            if Ended.Kind = CuBit.Child_Exits.Exited then
               Exit_Code := Integer (Ended.Code);
            else
               Exit_Code := -1;
            end if;
         else
            Exit_Code := -2;
         end if;
      end;

      Release_Rings;

      if Log_File'Length > 0 and then Log_Len > 0 then
         declare
            Aux : Store_Status;
         begin
            Write_Text_Atomic (Log_File, Log_Buf (1 .. Log_Len), Aux);
         end;
      end if;

      declare
         Header : constant String :=
           "ccl-build exit=" & Integer'Image (Exit_Code)
           & (if Log_File'Length > 0 then " (log: " & Log_File & ")" else "") & LF;
         Avail : constant Natural := (if Summary'Length > Header'Length then Summary'Length - Header'Length else 0);
         Take : constant Natural := Natural'Min (Avail, Log_Len);
         Tail_Start : constant Positive := (if Take > 0 then Log_Len - Take + 1 else 1);
      begin
         Summary_Length := Natural'Min (Header'Length, Summary'Length);
         Summary (Summary'First .. Summary'First + Summary_Length - 1) :=
           Header (Header'First .. Header'First + Summary_Length - 1);
         if Take > 0 then
            Summary (Summary'First + Summary_Length .. Summary'First + Summary_Length + Take - 1) :=
              Log_Buf (Tail_Start .. Log_Len);
            Summary_Length := Summary_Length + Take;
         end if;
      end;
   end Build_Component;

   --  Single active background ccl-build.app slot (non-blocking).
   Async_Max_Log : constant := 32_768;
   type Async_Log_Access is access String (1 .. Async_Max_Log);
   Async_Active     : Boolean := False;
   Async_ID         : Unsigned_64 := 0;
   Async_Next_ID    : Unsigned_64 := 1;
   Async_Child      : CuBit.Launching.Child;
   Async_Ring_Bases : array (1 .. 2) of Unsigned_64 := [others => 0];
   Async_Ring_Refs  : array (1 .. 2) of MO.Memory := [others => MO.No_Memory];
   Async_Ring_Lent  : array (1 .. 2) of Boolean := [others => False];
   Async_Log_Buf    : Async_Log_Access := null;
   Async_Log_Len    : Natural := 0;
   Async_Log_Path   : String (1 .. 128) := [others => ' '];
   Async_Log_Path_L : Natural := 0;

   procedure Release_Async_Rings is
      Ignore_Rev : Boolean;
      pragma Unreferenced (Ignore_Rev);
   begin
      for I in Async_Ring_Refs'Range loop
         if Async_Ring_Lent (I) and then MO.Valid (Async_Ring_Refs (I)) then
            Ignore_Rev := MO.Close (Async_Ring_Refs (I));
            Async_Ring_Refs (I) := MO.No_Memory;
            Async_Ring_Bases (I) := 0;
            Async_Ring_Lent (I) := False;
         end if;
      end loop;
   end Release_Async_Rings;

   procedure Start_Build_Component
     (Component_Rel_Path : String;
      Work_Root          : String := "@system/work";
      Log_File           : String := "@system/work/last-build.log";
      Build_ID           : out Unsigned_64;
      Status             : out Store_Status)
   is
      Program          : constant String := "ccl-build.app";
      Workspace_Abs    : constant String := "/work/remote";
      Toolchain_Import : constant String := "gnat-15.3.0-cubit=/toolchain";
      Use_Vmhost       : constant Boolean := File_Exists ("@vmhost/build-params.ccl");
      Source_Abs       : constant String := (if Use_Vmhost then "@vmhost" else Workspace_Abs);
      Ring_Pages       : constant Positive := 4;
      Launcher         : constant CuBit.Launching.Launcher := CuBit.Launching.Using (PM_Endpoint);
      Block            : LA.Builder;
      Block_Len        : LA.Present_Length;
      Places           : LG.Builder;
      Region           : LG.Bytes (1 .. LG.Maximum_Bytes);
      Region_Len       : LG.Byte_Count;
      Rings            : CuBit.Outlet_Rings.Table := (others => <>);
      Added            : Boolean := False;
      Accepted         : Boolean := True;
      Launched         : CuBit.Launching.Launch_Result;
      Failure          : LA.Launch_Failure;

      procedure Arg (T : String) is
      begin
         if Accepted then
            LA.Add_Argument (Block, T, Added);
            Accepted := Added;
         end if;
      end Arg;
   begin
      Build_ID := 0;
      Status := OK;

      if not Available or else not PM_Endpoint.Present then
         Status := Unavailable;
         return;
      end if;
      if Async_Active then
         --  Reap an already-exited prior build if the caller stopped polling.
         declare
            Ended : CuBit.Child_Exits.Report;
            Done  : Boolean := False;
         begin
            CuBit.Launching.Poll_Exit (Async_Child, Done, Ended);
            if Done then
               Release_Async_Rings;
               Async_Active := False;
            else
               Status := Not_Granted;
               return;
            end if;
         end;
      end if;

      if Async_Log_Buf = null then
         Async_Log_Buf := new String (1 .. Async_Max_Log);
      end if;
      Async_Log_Len := 0;
      Async_Log_Path := [others => ' '];
      Async_Log_Path_L := Natural'Min (Log_File'Length, Async_Log_Path'Length);
      if Async_Log_Path_L > 0 then
         Async_Log_Path (1 .. Async_Log_Path_L) :=
           Log_File (Log_File'First .. Log_File'First + Async_Log_Path_L - 1);
      end if;

      LA.Start (Block);
      Arg (Program);
      Arg ("build");
      Arg ("--store");
      Arg ("/storehouse");
      Arg ("--source-root");
      Arg (Source_Abs);
      Arg ("--import");
      Arg (Toolchain_Import);
      Arg ("--out");
      Arg (Workspace_Abs & "/out");
      Arg ("--signing");
      Arg ("secrets");
      Arg ("--jobs");
      declare
         Jobs_Img : constant String := Positive'Image (CuBit.Published_Clock.Online_CPUs);
      begin
         Arg (Jobs_Img (Jobs_Img'First + 1 .. Jobs_Img'Last));
      end;
      Arg (Source_Abs & "/" & Component_Rel_Path);
      LA.Finish (Block, Block_Len, Added);
      Accepted := Accepted and Added;

      LG.Start (Places);
      LG.Add (Places, LG.All_Rights, "@system/storehouse", Added);
      Accepted := Accepted and Added;
      LG.Add (Places, LG.Read_Right, "@system/toolchain", Added);
      Accepted := Accepted and Added;
      LG.Add (Places, LG.Read_Right, "@system/tools", Added);
      Accepted := Accepted and Added;
      if Use_Vmhost then
         LG.Add (Places, LG.Read_Right, "@vmhost", Added);
         Accepted := Accepted and Added;
      end if;
      LG.Add (Places, LG.All_Rights, Work_Root & "/remote", Added);
      Accepted := Accepted and Added;
      LG.Finish (Places, Region, Region_Len);

      if not Accepted then
         Status := Invalid_Record;
         return;
      end if;

      declare
         Descriptor : PP.Bytes (1 .. PP.Maximum_Descriptor_Bytes);
         Desc_Len   : PP.Descriptor_Length;
         Desc_Res   : CuBit.Launching.Launch_Result;
         Desc_Fail  : LA.Launch_Failure;
         Sig        : PP.Signature;
         Idx        : PP.Connector_Index;
         OK, Found  : Boolean;
         Grant      : Unsigned_64;
      begin
         CuBit.Launching.Describe (Launcher, Program, Descriptor, Desc_Len, Desc_Res, Desc_Fail);
         if Desc_Res = CuBit.Launching.Launched and then Desc_Len > 0 then
            PP.Decode (Descriptor (1 .. Desc_Len), Sig, OK);
            if OK then
               for O in 1 .. 2 loop
                  declare
                     Out_Name : constant String :=
                       (if O = 1 then "unix.stdout" else "unix.stderr");
                  begin
                     PP.Find_Connector (Sig, Out_Name, Idx, Found);
                     if Found then
                        CuBit.Launching.Lend_Ring
                          (Launcher, Ring_Pages, CuBit.Streams.TYPE_TEXT_LINE,
                           Async_Ring_Bases (O), Grant, Async_Ring_Refs (O), OK);
                        if OK then
                           Rings.Count := Rings.Count + 1;
                           Rings.Entries (Rings.Count) := (Outlet => Idx, Grant => Grant);
                           Async_Ring_Lent (O) := True;
                        end if;
                     end if;
                  end;
               end loop;
            end if;
         end if;
      end;

      CuBit.Launching.Launch
        (Launcher, Program, Block.Data (1 .. Block_Len), Region (1 .. Region_Len),
         Async_Child, Launched, Failure, Rings);
      if Launched /= CuBit.Launching.Launched then
         Release_Async_Rings;
         Status := Not_Granted;
         return;
      end if;

      Async_Active := True;
      Async_ID := Async_Next_ID;
      Async_Next_ID := Async_Next_ID + 1;
      Build_ID := Async_ID;
   end Start_Build_Component;

   procedure Poll_Build_Component
     (Build_ID     : Unsigned_64;
      State        : out Async_Build_State;
      Exit_Code    : out Integer;
      Chunk        : out String;
      Chunk_Length : out Natural)
   is
      Ring_Pages : constant Positive := 4;
      Ended      : CuBit.Child_Exits.Report;
      Done       : Boolean := False;

      procedure Drain_One (Base : Unsigned_64) is
         Str : String (1 .. 1_024);
         Got : Natural;
      begin
         if Base = 0 then
            return;
         end if;
         loop
            exit when Chunk_Length >= Chunk'Length;
            declare
               Want : constant Natural := Natural'Min (Str'Length, Chunk'Length - Chunk_Length);
            begin
               Got := CuBit.Stream_Regions.Read_Owned (Base, Ring_Pages, Str'Address, Want);
               exit when Got = 0;
               Chunk (Chunk'First + Chunk_Length .. Chunk'First + Chunk_Length + Got - 1) :=
                 Str (1 .. Got);
               Chunk_Length := Chunk_Length + Got;
               if Async_Log_Buf /= null then
                  declare
                     Room : constant Natural := Async_Max_Log - Async_Log_Len;
                     Take : constant Natural := Natural'Min (Room, Got);
                  begin
                     if Take > 0 then
                        Async_Log_Buf (Async_Log_Len + 1 .. Async_Log_Len + Take) := Str (1 .. Take);
                        Async_Log_Len := Async_Log_Len + Take;
                     end if;
                  end;
               end if;
            end;
         end loop;
      end Drain_One;
   begin
      State := Async_Unknown;
      Exit_Code := -1;
      Chunk_Length := 0;
      if not Async_Active or else Build_ID /= Async_ID then
         return;
      end if;

      Drain_One (Async_Ring_Bases (1));
      Drain_One (Async_Ring_Bases (2));
      CuBit.Launching.Poll_Exit (Async_Child, Done, Ended);
      if Done then
         Drain_One (Async_Ring_Bases (1));
         Drain_One (Async_Ring_Bases (2));
         Release_Async_Rings;
         Async_Active := False;
         if Async_Log_Path_L > 0 and then Async_Log_Buf /= null and then Async_Log_Len > 0 then
            declare
               Aux : Store_Status;
            begin
               Write_Text_Atomic
                 (Async_Log_Path (1 .. Async_Log_Path_L),
                  Async_Log_Buf (1 .. Async_Log_Len), Aux);
            end;
         end if;
         if Ended.Kind = CuBit.Child_Exits.Exited then
            Exit_Code := Integer (Ended.Code);
            State := (if Exit_Code = 0 then Async_Finished else Async_Failed);
         else
            Exit_Code := -1;
            State := Async_Failed;
         end if;
      else
         State := Async_Running;
         Exit_Code := 0;
      end if;
   end Poll_Build_Component;

   procedure Run_By_Digest
     (Program_Digest : Digest;
      Exit_Code      : out Integer;
      Summary        : out String;
      Summary_Length : out Natural;
      Status         : out Store_Status)
   is
      Src_Path    : constant String := Program_File (Program_Digest);
      Hex_Str     : constant String := Hex (Program_Digest);
      Gen_Dir     : constant String := "@system/work/generations";
      Temp_Path   : constant String := Gen_Dir & "/run.tmp";
      Staged_Path : constant String := Gen_Dir & "/" & Hex_Str;
      Got_Hash    : Digest;
      Launcher    : constant CuBit.Launching.Launcher := CuBit.Launching.Using (PM_Endpoint);
      Child       : CuBit.Launching.Child;
      Launched    : CuBit.Launching.Launch_Result;
      Failure     : LA.Launch_Failure;
      Block       : LA.Builder;
      Block_Len   : LA.Present_Length;
      Added       : Boolean := False;
      Empty_Place : constant LG.Bytes (1 .. 0) := [others => 0];
      Empty_Rings : constant CuBit.Outlet_Rings.Table := (others => <>);

      procedure Set_Out (S : String) is
         Kept : constant Natural := Natural'Min (S'Length, Summary'Length);
      begin
         Summary_Length := Kept;
         if Kept > 0 then
            Summary (Summary'First .. Summary'First + Kept - 1) :=
              S (S'First .. S'First + Kept - 1);
         end if;
      end Set_Out;
   begin
      Exit_Code := -1;
      Summary_Length := 0;
      Status := OK;
      if not Available or else not PM_Endpoint.Present then
         Status := Unavailable;
         Set_Out ("storehouse or process-manager unavailable");
         return;
      end if;
      Make_Dir ("@system/work", Status);
      Make_Dir (Gen_Dir, Status);
      Copy_Content_Addressed (Src_Path, Gen_Dir, Temp_Path, Got_Hash, Status);
      if Status /= OK then
         Set_Out ("executable " & Hex_Str (1 .. 12) & " not found in @system/storehouse/executables/");
         return;
      end if;
      if Got_Hash /= Program_Digest then
         Status := Invalid_Record;
         Set_Out ("storehouse digest mismatch for " & Hex_Str (1 .. 12));
         return;
      end if;
      LA.Start (Block);
      LA.Add_Argument (Block, Staged_Path, Added);
      LA.Finish (Block, Block_Len, Added);
      CuBit.Launching.Launch
        (Launcher, Staged_Path, Block.Data (1 .. Block_Len), Empty_Place,
         Child, Launched, Failure, Empty_Rings);
      if Launched /= CuBit.Launching.Launched then
         Status := Not_Granted;
         Set_Out ("procmgr refused launch (" & LA.Launch_Failure'Image (Failure) &
                  " — ensure Allow app replacement is ON and binary is signed)");
         return;
      end if;
      declare
         Deadline : constant Unsigned_64 := CuBit.Monotonic.Milliseconds + 10_000;
         Ended    : CuBit.Child_Exits.Report;
         Done     : Boolean := False;
         Ignore_S : Unsigned_64;
         pragma Unreferenced (Ignore_S);
      begin
         loop
            CuBit.Launching.Poll_Exit (Child, Done, Ended);
            exit when Done or else CuBit.Monotonic.Milliseconds >= Deadline;
            Ignore_S := CuBit.Waits.Sleep_For (30);
         end loop;
         if Done then
            if Ended.Kind = CuBit.Child_Exits.Exited then
               Exit_Code := Integer (Ended.Code);
               Set_Out ("ran " & Hex_Str (1 .. 12) & " (SIGN-001 verified): exited code" &
                        Integer'Image (Exit_Code));
            else
               Exit_Code := -1;
               Set_Out ("ran " & Hex_Str (1 .. 12) & ": terminated");
            end if;
         else
            Exit_Code := 0;
            Set_Out ("started " & Hex_Str (1 .. 12) & " (SIGN-001 verified, still running)");
         end if;
      end;
   end Run_By_Digest;

end System_Snapshots.Store;
