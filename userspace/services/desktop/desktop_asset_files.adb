with System; use System;
with System.Storage_Elements; use System.Storage_Elements;
with Desktop_Endpoints;
with CuBit.Directory_Pages;
with CuBit.File_Access;
with CuBit.Futex_Locks;
with CuBit.Settings;
with Startup;
with CuBit.Filesystem_Events;
with CuBit.Filesystem_Queues;
with CuBit.Filesystem_Sessions;
with CuBit.Filesystems;
with CuBit.Messages;
with CuBit.Monotonic;

package body Desktop_Asset_Files is
   use Interfaces;
   package FS renames CuBit.Filesystem_Sessions;
   package FQ renames CuBit.Filesystem_Queues;
   package DP renames CuBit.Directory_Pages;
   package FA renames CuBit.File_Access;
   package VE renames CuBit.Volume_Ejection;
   package Q renames CuBit.QOI;
   use type FS.Token;
   use type FS.Wait_Result;

   --  A transfer window of Arena_Pages: the path in its first page, file
   --  data or directory/places replies in the rest.
   Arena_Pages : constant := 64;
   Path_At     : constant := 0;
   Data_At     : constant := FQ.Page_Bytes;
   Chunk_Bytes : constant := (Arena_Pages - 1) * FQ.Page_Bytes;
   pragma Compile_Time_Error (Arena_Pages > FQ.Transfer_Pages, "arena too large");
   pragma Compile_Time_Error (Maximum_Path > FQ.Page_Bytes, "path page too small");

   Maximum_Root : constant := 128;
   subtype Root_Length is Natural range 0 .. Maximum_Root;
   Volume_Mark  : constant Character := '@';
   Separator    : constant Character := '/';

   --  Guards Session & Chunk across main-thread asset loading and
   --  Desktop_Async_Worker Desktop Icons filesystem calls.
   Session_Lock    : CuBit.Futex_Locks.Mutex;
   Chunk           : Q.Byte_Array (1 .. Chunk_Bytes) := [others => 0];
   Session         : FS.Session;
   Watch_ID        : Unsigned_64 := 0;
   Watched_Dir     : String (1 .. Maximum_Path) := [others => ' '];
   Watched_Dir_Len : Natural range 0 .. Maximum_Path := 0;
   Last_Namespace  : Unsigned_32 := 0;
   Namespace_Init  : Boolean := False;

   function Status_Name (Status : Unsigned_32) return String is
     (if Status = CuBit.Filesystems.REPLY_NOT_FOUND then "not found"
      elsif Status = CuBit.Filesystems.REPLY_ACCESS_DENIED then "access denied"
      elsif Status = CuBit.Messages.REPLY_TIMEOUT then "deadline passed"
      else "status" & Status'Image);

   function Describe (Result : Read_Result) return String is
     (case Result.Status is
        when Complete => "read" & Result.Bytes'Image & " bytes",
        when Refused => "rejected after" & Result.Bytes'Image & " bytes",
        when No_Asset_Root => Startup.Settings.System_Assets_Root.Setting_Key & " is not a valid asset root",
        when No_Filesystem => "no filesystem queue",
        when Open_Failed => "open failed (" & Status_Name (Result.Open_Reply) & ")",
        when Read_Failed => "read failed after" & Result.Bytes'Image & " bytes",
        when Too_Large => "larger than" & Result.Bytes'Image & " bytes");

   --  The configured asset root: a volume path ending in a separator, made
   --  of printable characters, with no parent references.
   procedure Read_Root (Root : out String; Length : out Root_Length) is
      use all type CuBit.Settings.Outcome;
      Stored : constant Startup.Settings.System_Assets_Root.Reading := Startup.Settings.System_Assets_Root.Read;
   begin
      Length := 0;
      if Stored.Kind /= Present or else Stored.Item.Length not in 2 .. Maximum_Root then
         return;
      end if;
      declare
         Copy : constant String := CuBit.Settings.Image (Stored.Item);
         Size : constant Natural := Copy'Length;
      begin
         if Copy (1) /= Volume_Mark or else Copy (Size) /= Separator or else
           (for some C of Copy => C not in '!' .. '~') or else
           (for some I in 1 .. Size - 1 => Copy (I .. I + 1) = "..")
         then
            return;
         end if;
         Root (Root'First .. Root'First + Size - 1) := Copy;
         Length := Size;
      end;
   end Read_Root;

   --  One request, waited for until Deadline. Caller holds Session_Lock.
   function Call
     (Item : FQ.Request; Deadline : Unsigned_64; Value : out Unsigned_64) return Unsigned_32
   is
      Tag : FS.Token;
      Answer : FQ.Queues.Completion;
      Got : Boolean;
      Waited : FS.Wait_Result;
   begin
      Value := 0;
      if not FS.Can_Submit (Session) then
         return CuBit.Filesystems.REPLY_ERR;
      end if;
      FS.Submit (Session, Item, Tag);
      if Tag = 0 then
         return CuBit.Filesystems.REPLY_ERR;
      end if;
      FS.Wait_Answer (Session, Deadline, Waited);
      if Waited /= FS.Answer_Waiting then
         return CuBit.Messages.REPLY_TIMEOUT;
      end if;
      FS.Reap (Session, Answer, Got);
      if not Got or else Answer.Tag /= Tag then
         return CuBit.Filesystems.REPLY_ERR;
      end if;
      Value := Answer.Answer.Value;
      return Answer.Answer.Status;
   end Call;

   procedure Write_Path_To_Arena (Text : String; Offset : Storage_Offset := Path_At) is
      Shared : String (1 .. Text'Length)
        with Import, Address => FS.Arena (Session) + Offset;
   begin
      Shared := Text;
   end Write_Path_To_Arena;

   procedure Close_On_Transport_Error (Status : Unsigned_32) is
   begin
      if Status = CuBit.Messages.REPLY_TIMEOUT or else Status = CuBit.Filesystems.REPLY_ERR then
         FS.Close (Session);
         Watch_ID := 0;
         Watched_Dir_Len := 0;
      end if;
   end Close_On_Transport_Error;

   procedure Read
     (File        : String;
      Max_Bytes   : Unsigned_64;
      Budget_Ms   : Natural;
      Result      : out Read_Result;
      Path        : out String;
      Path_Length : out Natural)
   is
      Started : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Deadline : constant Unsigned_64 := CuBit.Messages.Deadline_After (Unsigned_64 (Budget_Ms));
      Root : String (1 .. Maximum_Root);
      Length : Root_Length;

      procedure Finish (Status : Read_Status) is
      begin
         Result.Status := Status;
         Result.Elapsed_Ms :=
           CuBit.Monotonic.Milliseconds - Started;
      end Finish;

      procedure Read_File (Handle : Unsigned_64) is
         Count : Unsigned_64;
         Status : Unsigned_32;
      begin
         loop
            Status := Call ((Operation => FQ.Queue_Read_At, Handle => Handle,
                             Position => Result.Bytes, Length => Chunk_Bytes,
                             Arena_Offset => Data_At, others => <>),
                            Deadline, Count);
            if Status /= CuBit.Filesystems.REPLY_OK or else Count > Chunk_Bytes then
               Finish (Read_Failed);
               return;
            end if;
            if Count = 0 then
               Finish (Complete);
               return;
            end if;
            Result.Bytes := Result.Bytes + Count;
            if Result.Bytes > Max_Bytes then
               Finish (Too_Large);
               return;
            end if;
            declare
               Shared : constant Q.Byte_Array (1 .. Positive (Count))
                 with Import, Address => FS.Arena (Session) + Storage_Offset (Data_At);
            begin
               Chunk (1 .. Positive (Count)) := Shared;
            end;
            Feed (Chunk (1 .. Positive (Count)));
            if not Wants_More then
               Finish (Refused);
               return;
            end if;
         end loop;
      end Read_File;
   begin
      Result := (others => <>);
      Path := [others => ' '];
      Path_Length := 0;
      Read_Root (Root, Length);
      if Length = 0 or else Length + File'Length > Maximum_Path then
         Finish (No_Asset_Root);
         return;
      end if;
      Path_Length := Length + File'Length;
      Path (1 .. Path_Length) := Root (1 .. Length) & File;

      CuBit.Futex_Locks.Lock (Session_Lock);
      begin
         declare
            Opened : Boolean;
            Handle, Ignore : Unsigned_64 := 0;
            Ignore_Close : Unsigned_32;
         begin
            FS.Open (Session, Desktop_Endpoints.Files, Arena_Pages, Opened);
            if not Opened then
               Finish (No_Filesystem);
               CuBit.Futex_Locks.Unlock (Session_Lock);
               return;
            end if;
            Write_Path_To_Arena (Path (1 .. Path_Length));
            Result.Open_Reply :=
              Call ((Operation => FQ.Queue_Open,
                     Options => Unsigned_32 (CuBit.Filesystems.OPEN_READ_ONLY),
                     Length => Unsigned_64 (Path_Length), Arena_Offset => Path_At, others => <>),
                    Deadline, Handle);
            if Result.Open_Reply = CuBit.Filesystems.REPLY_OK then
               Read_File (Handle);
               Ignore_Close := Call ((Operation => FQ.Queue_Close, Handle => Handle, others => <>),
                                     Deadline, Ignore);
            else
               Finish (Open_Failed);
            end if;
            if not Read_Whole (Result) and then
              (Result.Status /= Open_Failed or else
               Result.Open_Reply = CuBit.Messages.REPLY_TIMEOUT or else
               Result.Open_Reply = CuBit.Filesystems.REPLY_ERR)
            then
               FS.Close (Session);
            end if;
         end;
      exception
         when others =>
            FS.Close (Session);
            CuBit.Futex_Locks.Unlock (Session_Lock);
            raise;
      end;
      CuBit.Futex_Locks.Unlock (Session_Lock);
   end Read;

   procedure List_Directory
     (Dir_Path  : String;
      Budget_Ms : Natural;
      Entries   : out Dir_Entry_Array;
      Count     : out Natural;
      Exists    : out Boolean;
      OK        : out Boolean)
   is
      Deadline : constant Unsigned_64 := CuBit.Messages.Deadline_After (Unsigned_64 (Budget_Ms));
      Opened   : Boolean := False;
      Handle   : Unsigned_64 := 0;
      Status   : Unsigned_32 := CuBit.Filesystems.REPLY_ERR;
      Ign_Val  : Unsigned_64 := 0;
      Ign_Stat : Unsigned_32 := 0;
      pragma Unreferenced (Ign_Stat);
   begin
      Entries := [others => (others => <>)];
      Count := 0;
      Exists := False;
      OK := False;
      if Dir_Path'Length = 0 or else Dir_Path'Length > FQ.Page_Bytes then
         return;
      end if;

      CuBit.Futex_Locks.Lock (Session_Lock);
      begin
         FS.Open (Session, Desktop_Endpoints.Files, Arena_Pages, Opened);
         if not Opened then
            CuBit.Futex_Locks.Unlock (Session_Lock);
            return;
         end if;

         Write_Path_To_Arena (Dir_Path);
         Status := Call
           ((Operation    => FQ.Queue_Open_Directory,
             Length       => Unsigned_64 (Dir_Path'Length),
             Arena_Offset => Path_At,
             others       => <>),
            Deadline, Handle);
         if Status = CuBit.Filesystems.REPLY_NOT_FOUND then
            OK := True;
            Exists := False;
            CuBit.Futex_Locks.Unlock (Session_Lock);
            return;
         elsif Status /= CuBit.Filesystems.REPLY_OK then
            Close_On_Transport_Error (Status);
            CuBit.Futex_Locks.Unlock (Session_Lock);
            return;
         end if;

         Exists := True;
         declare
            Pages_Val : Unsigned_64 := 0;
            Page_Copy : DP.Page := [others => 0];
            Ended     : Boolean := False;
         begin
            for Page_Iter in 1 .. 8 loop
               Status := Call
                 ((Operation    => FQ.Queue_Read_Directory,
                   Options      => FQ.Directory_Metadata,
                   Handle       => Handle,
                   Length       => Unsigned_64 (DP.Page_Bytes),
                   Arena_Offset => Data_At,
                   others       => <>),
                  Deadline, Pages_Val);
               if Status /= CuBit.Filesystems.REPLY_OK then
                  Close_On_Transport_Error (Status);
                  exit;
               end if;
               if Pages_Val = 0 then
                  OK := True;
                  exit;
               end if;
               declare
                  Shared_Page : constant DP.Page
                    with Import, Address => FS.Arena (Session) + Storage_Offset (Data_At);
               begin
                  Page_Copy := Shared_Page;
               end;
               declare
                  Valid_Page : Boolean := False;
                  P_Count    : DP.Entry_Count := 0;
                  P_Used     : DP.Used_Bytes := DP.Header_Bytes;
                  Resume     : Unsigned_64 := 0;
                  Stamp      : Unsigned_64 := 0;
                  Off        : Natural := DP.Header_Bytes;
               begin
                  DP.Check (Page_Copy, Valid_Page, P_Count, P_Used, Ended, Resume, Stamp);
                  if not Valid_Page then
                     exit;
                  end if;
                  for E_Idx in 1 .. P_Count loop
                     declare
                        Facts  : DP.Facts;
                        Name_B : DP.Name_Bytes;
                        N_Len  : DP.Name_Length := 0;
                        Next_O : Natural := Off;
                        E_OK   : Boolean := False;
                     begin
                        DP.Get (Page_Copy, Off, P_Used, Facts, Name_B, N_Len, Next_O, E_OK);
                        exit when not E_OK;
                        Off := Next_O;
                        if Count < Max_Dir_Entries and then N_Len in 1 .. Max_Entry_Name then
                           Count := Count + 1;
                           Entries (Count).Name := [others => ' '];
                           for K in 1 .. N_Len loop
                              Entries (Count).Name (K) := Character'Val (Name_B (K));
                           end loop;
                           Entries (Count).Name_Len := N_Len;
                           Entries (Count).Is_Dir := (Facts.Kind = DP.Kind_Directory);
                           Entries (Count).Size := Facts.Size;
                           Entries (Count).Modified_Ms := Facts.Modified;
                        end if;
                     end;
                  end loop;
                  OK := True;
                  exit when Ended or else Count >= Max_Dir_Entries;
               end;
            end loop;
         end;

         Ign_Stat := Call
           ((Operation => FQ.Queue_Close_Directory, Handle => Handle, others => <>),
            Deadline, Ign_Val);
      exception
         when others =>
            FS.Close (Session);
            CuBit.Futex_Locks.Unlock (Session_Lock);
            return;
      end;
      CuBit.Futex_Locks.Unlock (Session_Lock);
   end List_Directory;

   procedure List_Places
     (Budget_Ms : Natural;
      Places    : out Place_Array;
      Count     : out Natural;
      OK        : out Boolean)
   is
      Deadline  : constant Unsigned_64 := CuBit.Messages.Deadline_After (Unsigned_64 (Budget_Ms));
      Opened    : Boolean := False;
      Status    : Unsigned_32 := CuBit.Filesystems.REPLY_ERR;
      Raw_Count : Unsigned_64 := 0;
      Max_Bytes : constant Unsigned_64 := Unsigned_64 (FA.Maximum_Entries * FA.Wire_Entry_Bytes);
   begin
      Places := [others => (others => <>)];
      Count := 0;
      OK := False;

      CuBit.Futex_Locks.Lock (Session_Lock);
      begin
         FS.Open (Session, Desktop_Endpoints.Files, Arena_Pages, Opened);
         if not Opened then
            CuBit.Futex_Locks.Unlock (Session_Lock);
            return;
         end if;

         Status := Call
           ((Operation    => FQ.Queue_List_Places,
             Length       => Max_Bytes,
             Arena_Offset => Data_At,
             others       => <>),
            Deadline, Raw_Count);
         if Status /= CuBit.Filesystems.REPLY_OK then
            Close_On_Transport_Error (Status);
            CuBit.Futex_Locks.Unlock (Session_Lock);
            return;
         end if;

         declare
            N : constant Natural := Natural (Unsigned_64'Min (Raw_Count, Unsigned_64 (FA.Maximum_Entries)));
         begin
            for I in 0 .. N - 1 loop
               exit when Count >= Max_Places;
               declare
                  Base : constant Storage_Offset :=
                    Storage_Offset (Data_At) + Storage_Offset (I * FA.Wire_Entry_Bytes);
                  Raw_Entry : array (0 .. FA.Wire_Entry_Bytes - 1) of Unsigned_8
                    with Import, Address => FS.Arena (Session) + Base;
                  Rights_Byte : constant Unsigned_8 := Raw_Entry (0);
                  PLen : constant Natural :=
                    Natural (Raw_Entry (1)) + Natural (Raw_Entry (2)) * 256;
               begin
                  if PLen in 1 .. Max_Entry_Name
                    and then FA.Valid_Rights (Rights_Byte)
                  then
                     Count := Count + 1;
                     Places (Count).Prefix := [others => ' '];
                     for K in 1 .. PLen loop
                        Places (Count).Prefix (K) :=
                          Character'Val (Raw_Entry (FA.Wire_Header_Bytes + K - 1));
                     end loop;
                     Places (Count).Len := PLen;
                     Places (Count).Writable :=
                       FA.Rights_From_Wire (Rights_Byte) (FA.Write_Objects);
                  end if;
               end;
            end loop;
            OK := True;
         end;
      exception
         when others =>
            FS.Close (Session);
            CuBit.Futex_Locks.Unlock (Session_Lock);
            return;
      end;
      CuBit.Futex_Locks.Unlock (Session_Lock);
   end List_Places;

   procedure Single_Path_Op
     (Op        : Unsigned_32;
      Path_Str  : String;
      Budget_Ms : Natural;
      Status    : out Unsigned_32)
   is
      Deadline : constant Unsigned_64 := CuBit.Messages.Deadline_After (Unsigned_64 (Budget_Ms));
      Opened   : Boolean := False;
      Val      : Unsigned_64 := 0;
   begin
      Status := CuBit.Filesystems.REPLY_ERR;
      if Path_Str'Length = 0 or else Path_Str'Length > FQ.Page_Bytes then
         return;
      end if;
      CuBit.Futex_Locks.Lock (Session_Lock);
      begin
         FS.Open (Session, Desktop_Endpoints.Files, Arena_Pages, Opened);
         if Opened then
            Write_Path_To_Arena (Path_Str);
            Status := Call
              ((Operation    => Op,
                Length       => Unsigned_64 (Path_Str'Length),
                Arena_Offset => Path_At,
                others       => <>),
               Deadline, Val);
            Close_On_Transport_Error (Status);
         end if;
      exception
         when others =>
            FS.Close (Session);
            Status := CuBit.Filesystems.REPLY_ERR;
      end;
      CuBit.Futex_Locks.Unlock (Session_Lock);
   end Single_Path_Op;

   procedure Make_Directory
     (Dir_Path  : String;
      Budget_Ms : Natural;
      Status    : out Unsigned_32) is
   begin
      Single_Path_Op (FQ.Queue_Mkdir, Dir_Path, Budget_Ms, Status);
   end Make_Directory;

   procedure Unlink_Path
     (File_Path : String;
      Budget_Ms : Natural;
      Status    : out Unsigned_32) is
   begin
      Single_Path_Op (FQ.Queue_Unlink, File_Path, Budget_Ms, Status);
   end Unlink_Path;

   procedure Remove_Directory
     (Dir_Path  : String;
      Budget_Ms : Natural;
      Status    : out Unsigned_32) is
   begin
      Single_Path_Op (FQ.Queue_Rmdir, Dir_Path, Budget_Ms, Status);
   end Remove_Directory;

   procedure Rename_Path
     (Old_Path  : String;
      New_Path  : String;
      Budget_Ms : Natural;
      Status    : out Unsigned_32)
   is
      Deadline : constant Unsigned_64 := CuBit.Messages.Deadline_After (Unsigned_64 (Budget_Ms));
      Opened   : Boolean := False;
      Val      : Unsigned_64 := 0;
      Total    : constant Natural := Old_Path'Length + New_Path'Length;
   begin
      Status := CuBit.Filesystems.REPLY_ERR;
      if Old_Path'Length = 0 or else New_Path'Length = 0 or else Total > FQ.Page_Bytes then
         return;
      end if;
      CuBit.Futex_Locks.Lock (Session_Lock);
      begin
         FS.Open (Session, Desktop_Endpoints.Files, Arena_Pages, Opened);
         if Opened then
            Write_Path_To_Arena (Old_Path & New_Path);
            Status := Call
              ((Operation    => FQ.Queue_Rename,
                Position     => Unsigned_64 (Old_Path'Length),
                Length       => Unsigned_64 (Total),
                Arena_Offset => Path_At,
                others       => <>),
               Deadline, Val);
            Close_On_Transport_Error (Status);
         end if;
      exception
         when others =>
            FS.Close (Session);
            Status := CuBit.Filesystems.REPLY_ERR;
      end;
      CuBit.Futex_Locks.Unlock (Session_Lock);
   end Rename_Path;

   procedure Eject_Volume
     (Locator     : String;
      Force_Close : Boolean;
      Budget_Ms   : Natural;
      Answer      : out VE.Answer;
      Valid       : out Boolean;
      Status      : out Unsigned_32)
   is
      Deadline : constant Unsigned_64 := CuBit.Messages.Deadline_After (Unsigned_64 (Budget_Ms));
      Opened   : Boolean := False;
      Val      : Unsigned_64 := 0;
      Policy   : constant VE.Open_Handle_Policy :=
        (if Force_Close then VE.Close_Open_Handles else VE.Refuse_If_Open);
   begin
      Answer := (Result => VE.Not_Attached, Open => 0);
      Valid := False;
      Status := CuBit.Filesystems.REPLY_ERR;
      if Locator'Length = 0 or else Locator'Length > FQ.Page_Bytes then
         return;
      end if;
      CuBit.Futex_Locks.Lock (Session_Lock);
      begin
         FS.Open (Session, Desktop_Endpoints.Files, Arena_Pages, Opened);
         if Opened then
            Write_Path_To_Arena (Locator);
            Status := Call
              ((Operation    => FQ.Queue_Eject,
                Options      => VE.Policy_Code (Policy),
                Position     => Unsigned_64 (Locator'Length),
                Length       => Unsigned_64 (Locator'Length),
                Arena_Offset => Path_At,
                others       => <>),
               Deadline, Val);
            if Status = CuBit.Filesystems.REPLY_OK then
               VE.Decode (Val, Answer, Valid);
            else
               Close_On_Transport_Error (Status);
            end if;
         end if;
      exception
         when others =>
            FS.Close (Session);
            Watch_ID := 0;
            Watched_Dir_Len := 0;
            Status := CuBit.Filesystems.REPLY_ERR;
      end;
      CuBit.Futex_Locks.Unlock (Session_Lock);
   end Eject_Volume;

   procedure Init_Events is
      Opened    : Boolean := False;
      Ev_Opened : Boolean := False;
   begin
      CuBit.Futex_Locks.Lock (Session_Lock);
      begin
         FS.Open (Session, Desktop_Endpoints.Files, Arena_Pages, Opened);
         if Opened then
            FS.Open_Events (Session, Ev_Opened);
            Last_Namespace := FS.Namespace (Session);
            Namespace_Init := True;
         end if;
      exception
         when others =>
            null;
      end;
      CuBit.Futex_Locks.Unlock (Session_Lock);
   end Init_Events;

   procedure Watch_Directory
     (Dir_Path  : String;
      Budget_Ms : Natural;
      OK        : out Boolean)
   is
      Deadline : constant Unsigned_64 := CuBit.Messages.Deadline_After (Unsigned_64 (Budget_Ms));
      Opened   : Boolean := False;
      Handle   : Unsigned_64 := 0;
      New_ID   : Unsigned_64 := 0;
      Ignore   : Unsigned_64 := 0;
      Status   : Unsigned_32 := CuBit.Filesystems.REPLY_ERR;
   begin
      OK := False;
      if Dir_Path'Length = 0 or else Dir_Path'Length > Maximum_Path then
         return;
      end if;
      CuBit.Futex_Locks.Lock (Session_Lock);
      begin
         if Watch_ID /= 0
           and then Watched_Dir_Len = Dir_Path'Length
           and then Watched_Dir (1 .. Watched_Dir_Len) = Dir_Path
           and then FS.Events_Open (Session)
         then
            OK := True;
            CuBit.Futex_Locks.Unlock (Session_Lock);
            return;
         end if;

         FS.Open (Session, Desktop_Endpoints.Files, Arena_Pages, Opened);
         if not Opened or else not FS.Events_Open (Session) then
            CuBit.Futex_Locks.Unlock (Session_Lock);
            return;
         end if;

         if Watch_ID /= 0 then
            Status := Call
              ((Operation => FQ.Queue_Unwatch, Handle => Watch_ID, others => <>),
               Deadline, Ignore);
            Watch_ID := 0;
            Watched_Dir_Len := 0;
         end if;

         Write_Path_To_Arena (Dir_Path);
         Status := Call
           ((Operation    => FQ.Queue_Open_Directory,
             Length       => Unsigned_64 (Dir_Path'Length),
             Arena_Offset => Path_At,
             others       => <>),
            Deadline, Handle);
         if Status = CuBit.Filesystems.REPLY_OK then
            Status := Call
              ((Operation => FQ.Queue_Watch, Handle => Handle, others => <>),
               Deadline, New_ID);
            if Status = CuBit.Filesystems.REPLY_OK and then New_ID /= 0 then
               Watch_ID := New_ID;
               Watched_Dir (1 .. Dir_Path'Length) := Dir_Path;
               Watched_Dir_Len := Dir_Path'Length;
               OK := True;
            end if;
            Status := Call
              ((Operation => FQ.Queue_Close, Handle => Handle, others => <>),
               Deadline, Ignore);
         end if;
      exception
         when others =>
            FS.Close (Session);
            Watch_ID := 0;
            Watched_Dir_Len := 0;
            OK := False;
      end;
      CuBit.Futex_Locks.Unlock (Session_Lock);
   end Watch_Directory;

   function Has_Watch_Change return Boolean is
      use type FS.Event_Result;
      Changed : Boolean := False;
      Ev      : CuBit.Filesystem_Events.Event;
      Name    : CuBit.Filesystem_Events.Name_Bytes;
      Len     : CuBit.Filesystem_Events.Name_Length;
      Res     : FS.Event_Result;
      NS      : Unsigned_32;
      pragma Unreferenced (Ev, Name, Len);
   begin
      CuBit.Futex_Locks.Lock (Session_Lock);
      begin
         if FS.Is_Open (Session) then
            if FS.Events_Open (Session) then
               for I in 1 .. 64 loop
                  FS.Take_Event (Session, Ev, Name, Len, Res);
                  exit when Res = FS.Empty;
                  if Res = FS.Taken then
                     Changed := True;
                  end if;
               end loop;
            end if;
            NS := FS.Namespace (Session);
            if not Namespace_Init then
               Last_Namespace := NS;
               Namespace_Init := True;
            elsif NS /= Last_Namespace then
               Last_Namespace := NS;
               Changed := True;
            end if;
         end if;
      exception
         when others =>
            CuBit.Futex_Locks.Unlock (Session_Lock);
            raise;
      end;
      CuBit.Futex_Locks.Unlock (Session_Lock);
      return Changed;
   end Has_Watch_Change;
end Desktop_Asset_Files;
