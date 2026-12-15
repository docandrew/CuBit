with System.Storage_Elements; use System.Storage_Elements;
with CuBit.Directory_Pages;
with CuBit.File_Access;
with CuBit.Filesystem_Places;
with CuBit.Filesystem_Queues;
with CuBit.Filesystems;
with CuBit.Monotonic;
with CuBit.UI.Clipboard;
with CuBit.Waits;

package body Text_Host_Native is
   package FQ renames CuBit.Filesystem_Queues;
   package Files renames CuBit.Filesystems;
   use type FS.Token;
   use type Files.Open_Options;
   use type CuBit.UI.Clipboard.Outcome;

   --  The transfer arena: the load's path, the save's two paths (a rename
   --  names both, back to back), then a data area for each.
   LOAD_PATH_AT : constant := 0;
   SAVE_PATH_AT : constant := MAXIMUM_NAME;
   DIR_PATH_AT  : constant := 3 * MAXIMUM_NAME;
   DIR_DATA_AT  : constant := 4 * MAXIMUM_NAME;
   PAGE_BYTES   : constant := 4_096;
   DATA_AT      : constant := DIR_DATA_AT + PAGE_BYTES;
   SAVE_SUFFIX  : constant String := ".text-save";


   function Half (H : Host) return Unsigned_64 is
     (if FS.Is_Open (H.Session) and then FS.Arena_Bytes (H.Session) > DATA_AT + 2 * PAGE_BYTES
      then (FS.Arena_Bytes (H.Session) - DATA_AT) / 2 / PAGE_BYTES * PAGE_BYTES else PAGE_BYTES);
   function Load_Data_At (H : Host) return Unsigned_64 is
      pragma Unreferenced (H);
   begin
      return DATA_AT;
   end Load_Data_At;
   function Save_Data_At (H : Host) return Unsigned_64 is (DATA_AT + Half (H));

   function Chunk_Limit (H : Host) return Positive is (Positive (Half (H)));

   procedure Load_Places (H : in out Host);

   procedure Open (H : in out Host; Endpoint : CuBit.Handles.Endpoint; Ready : out Boolean) is
   begin
      FS.Open (H.Session, Endpoint, FQ.Transfer_Pages, Ready);
      H.Paste := new String (1 .. PASTE_BYTES);
      if Ready then
         Load_Places (H);
      end if;
   end Open;

   procedure Close (H : in out Host) is
   begin
      if FS.Is_Open (H.Session) then
         FS.Close (H.Session);
      end if;
   end Close;

   procedure Set_Surface (H : in out Host; Surface : Unsigned_64) is
   begin
      H.Surface := Surface;
   end Set_Surface;

   procedure Offer (H : in out Host; Name : String) is
   begin
      if H.Offered_Count < MAXIMUM_OFFERED and then Name'Length <= MAXIMUM_NAME then
         H.Offered_Count := H.Offered_Count + 1;
         H.Offered (H.Offered_Count).Length := Name'Length;
         H.Offered (H.Offered_Count).Text (1 .. Name'Length) := Name;
      end if;
   end Offer;

   function Last_Reply (H : Host) return Unsigned_32 is (H.Reply);
   function Waiting (H : Host) return Boolean is (FS.Is_Open (H.Session) and then FS.Outstanding (H.Session) > 0);

   procedure Arm_Wake (H : in out Host) is
      Accepted : Boolean;
      pragma Warnings (Off, Accepted);
   begin
      if Waiting (H) then
         FS.Arm_Wake (H.Session, Accepted);
      end if;
   end Arm_Wake;

   --  Copies between private memory and the shared arena (copy first;
   --  what the service wrote is only data).
   procedure Put (H : Host; Offset : Unsigned_64; Bytes : String) is
      Target : String (1 .. Bytes'Length)
        with Import, Address => FS.Arena (H.Session) + Storage_Offset (Offset);
   begin
      Target := Bytes;
   end Put;

   procedure Take (H : Host; Offset : Unsigned_64; Into : out String) is
      Source : constant String (1 .. Into'Length)
        with Import, Address => FS.Arena (H.Session) + Storage_Offset (Offset);
   begin
      Into := Source;
   end Take;

   function Clock_Us return Unsigned_64 is
      Reading : constant CuBit.Monotonic.Reading := CuBit.Monotonic.Read;
   begin
      return (if Reading.Available then Reading.Microseconds else 0);
   end Clock_Us;

   function Last_Load (H : Host) return Load_Times is (H.Times);

   --  Where a submitted request's token is kept.
   type Tag_Slot is (Load_Slot, Save_Slot, Dir_Slot, No_Slot);

   function Submit (H : in out Host; Request : FQ.Request; Slot : Tag_Slot) return Boolean is
      Tag : FS.Token := 0;
   begin
      if not FS.Is_Open (H.Session) or else not FS.Can_Submit (H.Session) then
         return False;
      end if;
      FS.Submit (H.Session, Request, Tag);
      case Slot is
         when Load_Slot => H.Load_Tag := Tag;
         when Save_Slot => H.Save_Tag := Tag;
         when Dir_Slot  => H.Dir_Tag  := Tag;
         when No_Slot   => null;
      end case;
      return True;
   end Submit;

   procedure Fire (H : in out Host; Request : FQ.Request) is
      Ignored : Boolean;
   begin
      Ignored := Submit (H, Request, No_Slot);
   end Fire;

   --  Reap every answer that waits and keep the load's and the save's.
   procedure Drain (H : in out Host) is
      Item : FS.Q.Completion;
      Got : Boolean;
   begin
      if not FS.Is_Open (H.Session) then
         return;
      end if;
      loop
         FS.Reap (H.Session, Item, Got);
         exit when not Got;
         if H.Load_Tag /= 0 and then Item.Tag = H.Load_Tag then
            if H.Load = Load_Opening then
               H.Times.Open_Reaped := Clock_Us;
            elsif H.Times.Read_Reaped = 0 then
               H.Times.Read_Reaped := Clock_Us;
            end if;
            H.Load_Answer := (True, Item.Answer.Status, Item.Answer.Value);
            H.Load_Tag := 0;
         elsif H.Save_Tag /= 0 and then Item.Tag = H.Save_Tag then
            H.Save_Answer := (True, Item.Answer.Status, Item.Answer.Value);
            H.Save_Tag := 0;
         elsif H.Dir_Tag /= 0 and then Item.Tag = H.Dir_Tag then
            H.Dir_Answer := (True, Item.Answer.Status, Item.Answer.Value);
            H.Dir_Tag := 0;
         end if;
      end loop;
   end Drain;

   function Status_Of (Reply : Unsigned_32) return Text_Hosts.File_Status is
     (if Reply = Files.REPLY_NOT_FOUND then Text_Hosts.Not_Found
      elsif Reply = Files.REPLY_ACCESS_DENIED then Text_Hosts.Not_Granted
      elsif Reply = Files.REPLY_READ_ONLY then Text_Hosts.Read_Only_Place
      else Text_Hosts.Failed);

   ---------------------------------------------------------------------------
   --  Loading.

   procedure Start_Load (H : in out Host; Name : String; Size : out Byte_Count;
                                    Status : out Text_Hosts.File_Status) is
   begin
      --  The size is not asked first (that would be a round trip before the
      --  first byte): the document grows within its capacity as chunks come.
      Size := 0;
      if H.Load /= No_Load or else Name'Length = 0 or else Name'Length > MAXIMUM_NAME then
         Status := Text_Hosts.Failed;
         return;
      end if;
      Put (H, LOAD_PATH_AT, Name);
      H.Load_Answer := (others => <>);
      H.Times := (Open_Sent => Clock_Us, others => 0);
      if Submit (H, (Operation => FQ.Queue_Open, Options => Unsigned_32 (Files.OPEN_READ_ONLY),
                     Length => Unsigned_64 (Name'Length), Arena_Offset => LOAD_PATH_AT, others => <>), Load_Slot)
      then
         H.Load := Load_Opening;
         H.Load_Position := 0;
         Status := Text_Hosts.Pending;
      else
         Status := Text_Hosts.Failed;
      end if;
   end Start_Load;

   procedure Next_Read (H : in out Host) is
   begin
      H.Load_Asked := Half (H);
      if Submit (H, (Operation => FQ.Queue_Read_At, Handle => H.Load_Handle, Position => H.Load_Position,
                     Length => H.Load_Asked, Arena_Offset => Load_Data_At (H), others => <>), Load_Slot)
      then
         if H.Times.Read_Sent = 0 then
            H.Times.Read_Sent := Clock_Us;
         end if;
         H.Load := Load_Reading;
      else
         --  The queue is full: try again at the next poll.
         H.Load_Tag := 0;
         H.Load := Load_Reading;
         H.Load_Asked := 0;
      end if;
   end Next_Read;

   procedure Poll_Load (H : in out Host; Into : out String; Got : out Natural;
                                   Status : out Text_Hosts.File_Status) is
   begin
      Got := 0;
      Status := Text_Hosts.Pending;
      Drain (H);
      case H.Load is
         when No_Load =>
            Status := Text_Hosts.Failed;
         when Load_Opening =>
            if H.Load_Answer.Held then
               H.Load_Answer.Held := False;
               if H.Load_Answer.Status /= Files.REPLY_OK then
                  H.Reply := H.Load_Answer.Status;
                  H.Load := No_Load;
                  Status := Status_Of (H.Load_Answer.Status);
               else
                  H.Load_Handle := H.Load_Answer.Value;
                  Next_Read (H);
               end if;
            end if;
         when Load_Reading =>
            if H.Load_Tag = 0 and then not H.Load_Answer.Held and then H.Load_Asked = 0 then
               Next_Read (H);
            elsif H.Load_Answer.Held then
               H.Load_Answer.Held := False;
               if H.Load_Answer.Status /= Files.REPLY_OK then
                  H.Reply := H.Load_Answer.Status;
                  Fire (H, (Operation => FQ.Queue_Close, Handle => H.Load_Handle, others => <>));
                  H.Load := No_Load;
                  Status := Text_Hosts.Failed;
               else
                  Got := Natural (Unsigned_64'Min (Unsigned_64'Min (H.Load_Answer.Value, H.Load_Asked),
                                                   Unsigned_64 (Into'Length)));
                  Take (H, Load_Data_At (H), Into (Into'First .. Into'First + Got - 1));
                  H.Load_Position := H.Load_Position + Unsigned_64 (Got);
                  if Unsigned_64 (Got) < H.Load_Asked then
                     Fire (H, (Operation => FQ.Queue_Close, Handle => H.Load_Handle, others => <>));
                     H.Load := No_Load;
                     Status := Text_Hosts.Done;
                  else
                     Next_Read (H);
                  end if;
               end if;
            end if;
         when Load_Closing =>
            H.Load := No_Load;
            Status := Text_Hosts.Done;
      end case;
   end Poll_Load;

   ---------------------------------------------------------------------------
   --  Saving: the sibling, written, flushed, closed, renamed over.

   procedure Fail_Save (H : in out Host; Reply : Unsigned_32) is
   begin
      H.Reply := Reply;
      if H.Save_Handle /= 0 then
         Fire (H, (Operation => FQ.Queue_Close, Handle => H.Save_Handle, others => <>));
         H.Save_Handle := 0;
      end if;
      --  The partial sibling goes; the original was never touched.
      Put (H, SAVE_PATH_AT, H.Temporary.Text (1 .. H.Temporary.Length));
      Fire (H, (Operation => FQ.Queue_Unlink, Length => Unsigned_64 (H.Temporary.Length),
                Arena_Offset => SAVE_PATH_AT, others => <>));
      H.Save := Save_Failed;
   end Fail_Save;

   --  Move the save along with what its answer says.
   procedure Advance_Save (H : in out Host) is
   begin
      Drain (H);
      if not H.Save_Answer.Held then
         return;
      end if;
      H.Save_Answer.Held := False;
      if H.Save_Answer.Status /= Files.REPLY_OK then
         Fail_Save (H, H.Save_Answer.Status);
         return;
      end if;
      case H.Save is
         when Save_Opening =>
            H.Save_Handle := H.Save_Answer.Value;
            H.Save := Save_Ready;
         when Save_Writing =>
            H.Save := Save_Ready;
         when Save_Flushing =>
            if Submit (H, (Operation => FQ.Queue_Close, Handle => H.Save_Handle, others => <>), Save_Slot) then
               H.Save := Save_Closing;
            else
               Fail_Save (H, Files.REPLY_NO_SPACE);
            end if;
         when Save_Closing =>
            H.Save_Handle := 0;
            Put (H, SAVE_PATH_AT, H.Temporary.Text (1 .. H.Temporary.Length) & H.Target.Text (1 .. H.Target.Length));
            if Submit (H, (Operation => FQ.Queue_Rename, Position => Unsigned_64 (H.Temporary.Length),
                           Length => Unsigned_64 (H.Temporary.Length + H.Target.Length),
                           Arena_Offset => SAVE_PATH_AT, others => <>), Save_Slot)
            then
               H.Save := Save_Renaming;
            else
               Fail_Save (H, Files.REPLY_NO_SPACE);
            end if;
         when Save_Renaming =>
            H.Save := Save_Done;
         when others => null;
      end case;
   end Advance_Save;

   procedure Start_Save (H : in out Host; Name : String; Status : out Text_Hosts.File_Status) is
      Slash : Natural := Name'First - 1;
   begin
      if H.Save not in No_Save | Save_Done | Save_Failed or else Name'Length = 0
        or else Name'Length + SAVE_SUFFIX'Length + 1 > MAXIMUM_NAME
      then
         Status := Text_Hosts.Failed;
         return;
      end if;
      for I in Name'Range loop
         if Name (I) = '/' then
            Slash := I;
         end if;
      end loop;
      declare
         Sibling : constant String :=
           Name (Name'First .. Slash) & "." & Name (Slash + 1 .. Name'Last) & SAVE_SUFFIX;
      begin
         H.Target.Length := Name'Length;
         H.Target.Text (1 .. Name'Length) := Name;
         H.Temporary.Length := Sibling'Length;
         H.Temporary.Text (1 .. Sibling'Length) := Sibling;
         Put (H, SAVE_PATH_AT, Sibling);
         H.Save_Answer := (others => <>);
         H.Finish_Requested := False;
         H.Save_Position := 0;
         H.Save_Handle := 0;
         if Submit (H, (Operation => FQ.Queue_Open,
                        Options => Unsigned_32 (Files.OPEN_WRITE_ONLY or Files.OPEN_CREATE or Files.OPEN_TRUNCATE),
                        Length => Unsigned_64 (Sibling'Length), Arena_Offset => SAVE_PATH_AT, others => <>),
                    Save_Slot)
         then
            H.Save := Save_Opening;
            Status := Text_Hosts.Done;
         else
            Status := Text_Hosts.Failed;
         end if;
      end;
   end Start_Save;

   procedure Save_Chunk (H : in out Host; Bytes : String; Status : out Text_Hosts.File_Status) is
   begin
      Advance_Save (H);
      if H.Save = Save_Failed then
         Status := Status_Of (H.Reply);
         return;
      elsif H.Save /= Save_Ready or else Unsigned_64 (Bytes'Length) > Half (H) then
         Status := Text_Hosts.Busy;
         return;
      end if;
      Put (H, Save_Data_At (H), Bytes);
      if Submit (H, (Operation => FQ.Queue_Write_At, Handle => H.Save_Handle, Position => H.Save_Position,
                     Length => Unsigned_64 (Bytes'Length), Arena_Offset => Save_Data_At (H), others => <>),
                 Save_Slot)
      then
         H.Save_Position := H.Save_Position + Unsigned_64 (Bytes'Length);
         H.Save := Save_Writing;
         Status := Text_Hosts.Done;
      else
         Status := Text_Hosts.Busy;
      end if;
   end Save_Chunk;

   procedure Finish_Save (H : in out Host; Status : out Text_Hosts.File_Status) is
   begin
      H.Finish_Requested := True;
      Status := (if H.Save = Save_Failed then Status_Of (H.Reply) else Text_Hosts.Pending);
   end Finish_Save;

   procedure Poll_Save (H : in out Host; Status : out Text_Hosts.File_Status) is
   begin
      Advance_Save (H);
      if H.Finish_Requested and then H.Save = Save_Ready then
         --  Every write answered: make it durable, then close and rename.
         if Submit (H, (Operation => FQ.Queue_Flush, Handle => H.Save_Handle, others => <>), Save_Slot) then
            H.Save := Save_Flushing;
         end if;
      end if;
      case H.Save is
         when Save_Done =>
            H.Save := No_Save;
            H.Finish_Requested := False;
            Status := Text_Hosts.Done;
         when Save_Failed =>
            H.Save := No_Save;
            H.Finish_Requested := False;
            Status := Status_Of (H.Reply);
         when others =>
            Status := Text_Hosts.Pending;
      end case;
   end Poll_Save;

   ---------------------------------------------------------------------------
   --  The clipboard service.

   procedure Copy (H : in out Host; Text : String) is
      Result : CuBit.UI.Clipboard.Outcome;
   begin
      CuBit.UI.Clipboard.Copy_Text (H.Surface, Text, CuBit.UI.Clipboard.Ordinary, Result);
   end Copy;

   procedure Request_Paste (H : in out Host) is
      Last : Natural;
      Kind : CuBit.UI.Clipboard.Sensitivity;
      Result : CuBit.UI.Clipboard.Outcome;
   begin
      --  Inside the key's handling: the desktop's activation grant holds.
      CuBit.UI.Clipboard.Paste_Text (H.Surface, CuBit.UI.Clipboard.Ordinary, H.Paste.all, Last, Kind, Result);
      H.Paste_Ready := True;
      H.Paste_Truncated := False;
      H.Paste_Length := (if Result = CuBit.UI.Clipboard.Done then Last - H.Paste'First + 1 else 0);
   end Request_Paste;

   procedure Poll_Paste
     (H : in out Host; Into : out String; Length : out Natural; Ready, Truncated : out Boolean)
   is
   begin
      Ready := H.Paste_Ready;
      H.Paste_Ready := False;
      Length := Natural'Min (H.Paste_Length, Into'Length);
      Truncated := H.Paste_Length > Into'Length or else H.Paste_Truncated;
      Into (Into'First .. Into'First + Length - 1) := H.Paste (1 .. Length);
   end Poll_Paste;

   function Granted_Count (H : Host) return Natural is (H.Offered_Count);
   function Granted_Name (H : Host; Index : Positive) return String is
     (H.Offered (Index).Text (1 .. H.Offered (Index).Length));
   --  Names are already scoped ("@nvme:0/Documents/notes.txt").
   function Display_Name (H : Host; Name : String) return String is (Name);

   procedure Sort_Names (List : in out CuBit.File_Selection.File_List) is
      use CuBit.File_Selection;
      function Lower (C : Character) return Character is
        (if C in 'A' .. 'Z' then Character'Val (Character'Pos (C) + 32) else C);
      function Less (A, B : File_Name) return Boolean is
         N : constant Natural := Natural'Min (A.Length, B.Length);
      begin
         for K in 1 .. N loop
            if Lower (A.Text (K)) /= Lower (B.Text (K)) then
               return Lower (A.Text (K)) < Lower (B.Text (K));
            end if;
         end loop;
         return A.Length < B.Length;
      end Less;
      Tmp : File_Name;
   begin
      if List.Count < 2 then
         return;
      end if;
      for I in 2 .. List.Count loop
         Tmp := List.Names (I);
         declare
            J : Natural := I - 1;
         begin
            while J >= 1 and then Less (Tmp, List.Names (J)) loop
               List.Names (J + 1) := List.Names (J);
               J := J - 1;
            end loop;
            List.Names (J + 1) := Tmp;
         end;
      end loop;
   end Sort_Names;

   procedure Call_Dir
     (H : in out Host; Request : FQ.Request;
      Status : out Unsigned_32; Value : out Unsigned_64; Replied : out Boolean)
   is
      Deadline : constant Unsigned_64 := CuBit.Monotonic.Milliseconds + 2_000;
      Ignore : Unsigned_64;
   begin
      Status := 0;
      Value := 0;
      Replied := False;
      H.Dir_Answer := (others => <>);
      if not Submit (H, Request, Dir_Slot) then
         return;
      end if;
      loop
         Drain (H);
         if H.Dir_Answer.Held then
            Status := H.Dir_Answer.Status;
            Value := H.Dir_Answer.Value;
            H.Dir_Answer := (others => <>);
            Replied := True;
            return;
         end if;
         exit when CuBit.Monotonic.Milliseconds >= Deadline;
         Ignore := CuBit.Waits.Sleep_For (1);
      end loop;
   end Call_Dir;

   procedure List_Directory
     (H : in out Host; Folder : String;
      Folders, Files : out CuBit.File_Selection.File_List; Ok : out Boolean)
   is
      package V2 renames CuBit.Directory_Pages;
      Status : Unsigned_32;
      Handle, Pages, Dummy : Unsigned_64;
      Replied, Valid, Ended, Accepted : Boolean;
      Copy : V2.Page;
      Entries : V2.Entry_Count;
      Used : V2.Used_Bytes;
      Resume, Stamp : Unsigned_64;
      Maximum_Pages : constant := 64;
      function Query_Path return String is
         Last : Natural := Folder'Last;
      begin
         --  Keep "@alias/" root slash intact; trim trailing slash on subpaths.
         if Folder'Length > 1 and then Folder (Last) = '/' then
            declare
               First_Slash : Natural := Folder'First;
            begin
               while First_Slash <= Last and then Folder (First_Slash) /= '/' loop
                  First_Slash := First_Slash + 1;
               end loop;
               if First_Slash < Last then
                  Last := Last - 1;
               end if;
            end;
         end if;
         return Folder (Folder'First .. Last);
      end Query_Path;
      Target : constant String := Query_Path;
   begin
      Folders := (others => <>);
      Files := (others => <>);
      Ok := False;
      if not FS.Is_Open (H.Session) or else Target'Length = 0 or else Target'Length > MAXIMUM_NAME then
         return;
      end if;
      Put (H, DIR_PATH_AT, Target);
      Call_Dir (H, (Operation => FQ.Queue_Open_Directory, Length => Unsigned_64 (Target'Length),
                    Arena_Offset => DIR_PATH_AT, others => <>), Status, Handle, Replied);
      if not Replied then
         return;
      elsif Status = Text_Host_Native.Files.REPLY_NOT_FOUND then
         Ok := True;
         return;
      elsif Status /= Text_Host_Native.Files.REPLY_OK then
         return;
      end if;
      Ok := True;
      for Page_Count in 1 .. Maximum_Pages loop
         Call_Dir (H, (Operation => FQ.Queue_Read_Directory, Options => FQ.Directory_Metadata,
                       Handle => Handle, Length => V2.Page_Bytes, Arena_Offset => DIR_DATA_AT,
                       others => <>), Status, Pages, Replied);
         exit when not Replied or else Status /= Text_Host_Native.Files.REPLY_OK or else Pages = 0;
         declare
            Shared : constant V2.Page with Import, Address => FS.Arena (H.Session) + Storage_Offset (DIR_DATA_AT);
         begin
            Copy := Shared;
         end;
         V2.Check (Copy, Valid, Entries, Used, Ended, Resume, Stamp);
         exit when not Valid;
         declare
            Offset : Natural := V2.Header_Bytes;
            Item : V2.Facts;
            Name : V2.Name_Bytes;
            Length : V2.Name_Length;
            Next : Natural;
            Got_Entry : Boolean;
         begin
            for E in 1 .. Entries loop
               V2.Get (Copy, Offset, Used, Item, Name, Length, Next, Got_Entry);
               exit when not Got_Entry;
               declare
                  Text : String (1 .. Length);
                  Is_Save_Tmp : Boolean := False;
               begin
                  for K in 1 .. Length loop
                     Text (K) := Character'Val (Name (K));
                  end loop;
                  if Length > SAVE_SUFFIX'Length
                    and then Text (Length - SAVE_SUFFIX'Length + 1 .. Length) = SAVE_SUFFIX
                  then
                     Is_Save_Tmp := True;
                  end if;
                  if Text /= "." and then Text /= ".." and then not Is_Save_Tmp then
                     if Item.Kind = V2.Kind_Directory then
                        CuBit.File_Selection.Append (Folders, Text, Accepted);
                     elsif Item.Kind = V2.Kind_File then
                        CuBit.File_Selection.Append (Files, Text, Accepted);
                     end if;
                  end if;
               end;
               Offset := Next;
            end loop;
         end;
         exit when Ended;
      end loop;
      Call_Dir (H, (Operation => FQ.Queue_Close_Directory, Handle => Handle, others => <>),
                Status, Dummy, Replied);
      Sort_Names (Folders);
      Sort_Names (Files);
   end List_Directory;

   procedure Load_Places (H : in out Host) is
      package FA renames CuBit.File_Access;
      package FP renames CuBit.Filesystem_Places;
      Status      : Unsigned_32;
      Got         : Unsigned_64;
      Replied     : Boolean;
      Arena_Room  : constant Unsigned_64 :=
        (if FS.Arena_Bytes (H.Session) > DATA_AT then FS.Arena_Bytes (H.Session) - DATA_AT else 0);
      Max_Bytes   : constant Natural :=
        Natural (Unsigned_64'Min (Unsigned_64 (FA.Maximum_Entries * FA.Wire_Entry_Bytes), Arena_Room));
      Entry_Count : Natural;

      function Starts_With (S, Head : String) return Boolean is
        (S'Length >= Head'Length and then S (S'First .. S'First + Head'Length - 1) = Head);

      function Is_Single_File (S : String) return Boolean is
         Last_Slash : Natural := 0;
         Last_Dot   : Natural := 0;
      begin
         if S'Length = 0 or else S (S'Last) = '/' then
            return False;
         end if;
         for I in S'Range loop
            if S (I) = '/' then Last_Slash := I;
            elsif S (I) = '.' then Last_Dot := I;
            end if;
         end loop;
         return Last_Slash > 0 and then Last_Dot > Last_Slash + 1 and then Last_Dot < S'Last;
      end Is_Single_File;

      function Format_Slug (Raw : String) return String is
         Res      : String (1 .. Raw'Length);
         Cap_Next : Boolean := True;
      begin
         for I in Raw'Range loop
            declare
               C       : constant Character := Raw (I);
               Out_Idx : constant Positive := I - Raw'First + 1;
            begin
               if C = '_' or else C = '-' then
                  Res (Out_Idx) := ' ';
                  Cap_Next := True;
               elsif Cap_Next and then C in 'a' .. 'z' then
                  Res (Out_Idx) := Character'Val (Character'Pos (C) - 32);
                  Cap_Next := False;
               else
                  Res (Out_Idx) := C;
                  Cap_Next := False;
               end if;
            end;
         end loop;
         return Res;
      end Format_Slug;

      function Label_For (Prefix : String; Writable : Boolean) return String is
         Zone_Head : constant String := "@system/zones/";
         User_Head : constant String := "@system/users/";
         Dom_Head  : constant String := "@system/domains/";
         Sys_Head  : constant String := "@system/";
         Suffix    : constant String := (if Writable then "" else " (RO)");
      begin
         if Prefix = "@system" or else Prefix = "@system/" then
            return "System" & Suffix;
         elsif Starts_With (Prefix, Zone_Head) and then Prefix'Length > Zone_Head'Length then
            return Format_Slug (Prefix (Prefix'First + Zone_Head'Length .. Prefix'Last)) & Suffix;
         elsif Starts_With (Prefix, User_Head) and then Prefix'Length > User_Head'Length then
            return Format_Slug (Prefix (Prefix'First + User_Head'Length .. Prefix'Last)) & Suffix;
         elsif Starts_With (Prefix, Dom_Head) and then Prefix'Length > Dom_Head'Length then
            return Format_Slug (Prefix (Prefix'First + Dom_Head'Length .. Prefix'Last)) & Suffix;
         elsif Starts_With (Prefix, Sys_Head) and then Prefix'Length > Sys_Head'Length then
            return Format_Slug (Prefix (Prefix'First + Sys_Head'Length .. Prefix'Last)) & Suffix;
         else
            return Prefix & Suffix;
         end if;
      end Label_For;

      procedure Add_Place (Lbl, Path : String) is
         Dir_Path : constant String :=
           (if Path'Length > 0 and then Path (Path'Last) = '/' then Path else Path & "/");
         L_Len : constant Natural := Natural'Min (Lbl'Length, MAX_PLACE_LABEL);
         P_Len : constant Natural := Natural'Min (Dir_Path'Length, MAX_PLACE_PATH);
      begin
         if H.Places_Count < MAXIMUM_PLACES and then L_Len > 0 and then P_Len > 0 then
            H.Places_Count := H.Places_Count + 1;
            H.Places (H.Places_Count).Label := [others => ' '];
            H.Places (H.Places_Count).Label (1 .. L_Len) := Lbl (Lbl'First .. Lbl'First + L_Len - 1);
            H.Places (H.Places_Count).Label_Len := L_Len;
            H.Places (H.Places_Count).Path := [others => ' '];
            H.Places (H.Places_Count).Path (1 .. P_Len) := Dir_Path (Dir_Path'First .. Dir_Path'First + P_Len - 1);
            H.Places (H.Places_Count).Path_Len := P_Len;
         end if;
      end Add_Place;
   begin
      H.Places_Count := 0;
      if Max_Bytes < FA.Wire_Entry_Bytes then
         return;
      end if;
      Call_Dir (H, (Operation => FQ.Queue_List_Places, Length => Unsigned_64 (Max_Bytes),
                    Arena_Offset => DATA_AT, others => <>), Status, Got, Replied);
      if not Replied or else Status /= Text_Host_Native.Files.REPLY_OK or else Got = 0 then
         return;
      end if;
      Entry_Count := Natural (Unsigned_64'Min (Got, Unsigned_64 (Max_Bytes / FA.Wire_Entry_Bytes)));
      declare
         type Byte_Buf is array (1 .. Max_Bytes) of Unsigned_8;
         Shared : Byte_Buf
           with Import, Address => FS.Arena (H.Session) + Storage_Offset (DATA_AT);
         Copy   : constant Byte_Buf := Shared;
      begin
         for N in 1 .. Entry_Count loop
            declare
               Base        : constant Positive := (N - 1) * FA.Wire_Entry_Bytes + 1;
               Rights_Mask : constant Unsigned_8 := Copy (Base + FP.Rights_At);
               Len         : constant Natural :=
                 Natural'Min
                   (Natural (Copy (Base + FP.Prefix_Length_At))
                    + FP.Byte_Radix * Natural (Copy (Base + FP.Prefix_Length_At + 1)),
                    FA.Maximum_Prefix_Bytes);
               Prefix      : String (1 .. Len);
               Writable    : constant Boolean := (Rights_Mask and 2) /= 0;
            begin
               for K in Prefix'Range loop
                  Prefix (K) := Character'Val (Copy (Base + FP.Prefix_At + K - 1));
               end loop;
               if Len > 0
                 and then not Is_Single_File (Prefix)
                 and then Prefix /= "@system/Recovery"
                 and then not Starts_With (Prefix, "@system/Recovery/")
               then
                  if Writable
                    and then (Starts_With (Prefix, "@system/zones/")
                              or else Starts_With (Prefix, "@system/users/")
                              or else Starts_With (Prefix, "@system/domains/"))
                  then
                     Add_Place ("Documents", Prefix & "/Documents");
                  end if;
                  Add_Place (Label_For (Prefix, Writable), Prefix);
               end if;
            end;
         end loop;
      end;
   end Load_Places;

   function Place_Count (H : Host) return Natural is (H.Places_Count);

   function Place_Label (H : Host; Index : Positive) return String is
   begin
      if Index <= H.Places_Count then
         return H.Places (Index).Label (1 .. H.Places (Index).Label_Len);
      end if;
      return "";
   end Place_Label;

   function Place_Path (H : Host; Index : Positive) return String is
   begin
      if Index <= H.Places_Count then
         return H.Places (Index).Path (1 .. H.Places (Index).Path_Len);
      end if;
      return "";
   end Place_Path;
end Text_Host_Native;
