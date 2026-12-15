with System.Storage_Elements; use System.Storage_Elements;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Filesystems; use CuBit.Filesystems;
with CuBit.File_Access;
with CuBit.Filesystem_Events;
with CuBit.Filesystem_Places;
with CuBit.Filesystem_Queues;
with CuBit.Directory_Pages;
with CuBit.Channel_Protocol;
with CuBit.Channels;
with CuBit.Memory_Loans;
with CCL_Native_Bindings;
with CuBit.Volume_Descriptions;
with CuBit.Volume_Ejection;

--  Places through the filesystem's request queue (docs/filesystem-data-
--  plane.md): one queue and arena lent once, then a listing is a handful of
--  queue entries (open, a few pairs of directory and inspection pages per
--  request, close) instead of a message and a grant per page.
package body CCL_Places is
   use Interfaces;
   package FQ renames CuBit.Filesystem_Queues;
   package Q renames FQ.Queues;
   use type Q.Token;

   --  Fallback roots when Queue_List_Places returns no specific scoped place
   --  (e.g. System-domain headless test runs with wildcard filesystem ACLs).
   ROOT_COUNT : constant := 2;
   function Root_Text (Index : Positive) return String is
     (if Index = 1 then "@system/work" else "@mem:0/work");

   PAGE_BYTES : constant := DIRECTORY_PAGE_BYTES;
   --  Room for sixteen Directory.Page.V2 pages per request.
   PAGES_PER_REQUEST : constant := 16;
   ARENA_BYTES : constant := PAGES_PER_REQUEST * PAGE_BYTES;
   ARENA_PAGES : constant := ARENA_BYTES / PAGE_BYTES;
   ANSWER_SPINS : constant := 256;

   --  The queue's channels (FQ): a small transfer arena, the pair, and the
   --  optional event ring (Event_Connector) for Queue_Watch notifications.
   Transfer_Link, Queue_Link, Event_Link : CuBit.Channels.Channel;
   Queue_Address, Server_Address, Arena_Address : Unsigned_64 := 0;
   Ready, Refused : Boolean := False;
   Client : Q.Client;
   Next_Tag : Q.Token := 0;
   Kicked : Unsigned_32 := 0;

   --  This client's region (it writes) and the service's (read-only here).
   function Word (Offset : Natural) return System.Address is
     (To_Address (Integer_Address (Queue_Address + Unsigned_64 (Offset))));
   function Server_Word (Offset : Natural) return System.Address is
     (To_Address (Integer_Address (Server_Address + Unsigned_64 (Offset))));

   --  Open the queue's channels once: no dirty arena (listings never
   --  write).
   function Initialize return Boolean is
      use type CuBit.Channels.Open_Result;
      Result : CuBit.Channels.Open_Result;
      Ignore_Refusal : CuBit.Channel_Protocol.Open_Refusal;
   begin
      if Ready then return True; end if;
      if Refused then return False; end if;
      Refused := True;
      CuBit.Channels.Open
        (CCL_Native_Bindings.Filesystem, (FQ.TRANSFER_CONTRACT with delta Buffers => ARENA_PAGES),
         CuBit.Channels.Producing, Transfer_Link, Result, Ignore_Refusal,
         Connector => FQ.Transfer_Connector);
      if Result /= CuBit.Channels.Opened then return False; end if;
      CuBit.Channels.Open
        (CCL_Native_Bindings.Filesystem, FQ.QUEUE_CONTRACT, CuBit.Channels.Producing, Queue_Link, Result,
         Ignore_Refusal, Connector => FQ.Queue_Connector);
      if Result /= CuBit.Channels.Opened then
         CuBit.Channels.Close (Transfer_Link);
         return False;
      end if;
      Queue_Address := Queue_Link.Own_Base;
      Server_Address := Queue_Link.Peer_Base;
      Arena_Address := Unsigned_64 (To_Integer (CuBit.Channels.Buffer_Address (Transfer_Link, 0)));
      Ready := True;
      Refused := False;
      return Ready;
   end Initialize;

   --  One request through the queue, waiting for its answer.
   procedure Call
     (Operation : Unsigned_32; Handle, Length : Unsigned_64;
      Status : out Unsigned_32; Value : out Unsigned_64; Options : Unsigned_32 := 0;
      Position : Unsigned_64 := 0)
   is
      --  The rings are written and read only inside the proved Submit and
      --  Reap; the shared header words are volatile.
      Requests : Q.Submissions.Ring with Import, Address => Word (FQ.Client_Requests_At);
      Answers : constant Q.Completions.Ring with Import, Address => Server_Word (FQ.Server_Answers_At);
      Submitted : Unsigned_32 with Import, Volatile, Address => Word (FQ.Client_Submitted_At);
      Taken : constant Unsigned_32 with Import, Volatile, Address => Server_Word (FQ.Server_Taken_At);
      Wake : constant Unsigned_32 with Import, Volatile, Address => Server_Word (FQ.Server_Wake_At);
      Answered : constant Unsigned_32 with Import, Volatile, Address => Server_Word (FQ.Server_Answered_At);
      Reaped : Unsigned_32 with Import, Volatile, Address => Word (FQ.Client_Reaped_At);
      Result : Q.Completion;
      Accepted : Boolean;
      Waiting : Message := NULL_MESSAGE;
      Armed : Unsigned_32;
   begin
      Status := REPLY_ERR;
      Value := 0;
      Q.Accept_Taken (Client, Q.Submissions.Index (Taken), Accepted);
      if not Q.Can_Submit (Client) then return; end if;
      Next_Tag := Next_Tag + 1;
      Q.Submit (Client, Requests, Next_Tag,
                (Operation => Operation, Options => Options, Handle => Handle, Length => Length,
                 Position => Position, others => <>));
      Submitted := Unsigned_32 (Client.Requests.Produced);
      --  The count before the wake word: kick only a service that sleeps.
      Armed := Wake;
      if Armed /= 0 and then Armed /= Kicked then
         Kicked := Armed;
         CuBit.Channels.Kick (Queue_Link);
      end if;
      for Look in 1 .. Natural'Last loop
         Q.Completions.Accept_Produced (Client.Answers, Q.Completions.Index (Answered), Accepted);
         exit when Client.Answers.Available > 0;
         if Look > ANSWER_SPINS then
            --  Block until an answer waits (the wake is answered then).
            Waiting.tag := (label => FQ.OP_FS_WAKE, length => 0, protocol => 0, ipc => <>, reserved => 0);
            declare
               Wake_Tag : constant MessageTag :=
                 capCall (CCL_Native_Bindings.Filesystem, Waiting, CuBit.Messages.Wait_Forever);
               pragma Unreferenced (Wake_Tag);
            begin
               null;
            end;
         end if;
      end loop;
      Q.Reap (Client, Answers, Result, Accepted);
      Reaped := Unsigned_32 (Client.Answers.Consumed);
      if Accepted and then Result.Tag = Next_Tag then
         Status := Result.Answer.Status;
         Value := Result.Answer.Value;
      end if;
   end Call;

   function Outcome (Label : Unsigned_32) return Result_Kind is
     (case Label is
         when REPLY_OK => Listed_All,
         when REPLY_NOT_FOUND => Not_Found,
         when REPLY_ACCESS_DENIED => Access_Denied,
         when others => Failed);

   procedure Open (Path : String; Directory : out Unsigned_64; Result : out Result_Kind) is
      Status : Unsigned_32;
   begin
      Directory := 0;
      if Path'Length = 0 or else Path'Length > ARENA_BYTES then
         Result := Not_Found; return;
      end if;
      declare
         Bytes : String (1 .. Path'Length)
           with Import, Address => To_Address (Integer_Address (Arena_Address));
      begin
         Bytes := Path;
      end;
      Call (FQ.Queue_Open_Directory, 0, Path'Length, Status, Directory);
      Result := Outcome (Status);
   end Open;

   procedure Close (Directory : Unsigned_64) is
      Status : Unsigned_32;
      Ignored : Unsigned_64;
   begin
      Call (FQ.Queue_Close_Directory, Directory, 0, Status, Ignored);
   end Close;

   Home_Path   : String (1 .. Files.MAXIMUM_PATH) := [others => ' '];
   Home_Length : Natural range 0 .. Files.MAXIMUM_PATH := 0;
   Home_Tried  : Boolean := False;

   function Is_Single_File_Grant (S : String) return Boolean is
      Last_Slash : Natural := 0;
      Last_Dot   : Natural := 0;
   begin
      if S'Length = 0 or else S (S'Last) = '/' then
         return False;
      end if;
      for I in S'Range loop
         if S (I) = '/' then
            Last_Slash := I;
         elsif S (I) = '.' then
            Last_Dot := I;
         end if;
      end loop;
      return Last_Slash > 0 and then Last_Dot > Last_Slash + 1 and then Last_Dot < S'Last;
   end Is_Single_File_Grant;

   function Starts_With (S, Prefix : String) return Boolean is
     (S'Length >= Prefix'Length
      and then S (S'First .. S'First + Prefix'Length - 1) = Prefix);

   function Is_Zone_Home_Path (S : String) return Boolean is
     (Starts_With (S, "@system/zones/")
      or else Starts_With (S, "@system/users/")
      or else Starts_With (S, "@system/domains/"));

   procedure List_Places (Items : out Place_List; Count : out Place_Count; Result : out Result_Kind) is
      package FA renames CuBit.File_Access;
      package FP renames CuBit.Filesystem_Places;
      Status      : Unsigned_32;
      Got         : Unsigned_64;
      Max_Bytes   : constant Natural :=
        Natural'Min (FA.Maximum_Entries * FA.Wire_Entry_Bytes, ARENA_BYTES);
      Entry_Count : Natural;
   begin
      Items := [others => <>];
      Count := 0;
      if not Initialize then
         Result := Unavailable;
         return;
      end if;
      Call (FQ.Queue_List_Places, 0, Unsigned_64 (Max_Bytes), Status, Got);
      if Status /= REPLY_OK then
         Result := Outcome (Status);
         return;
      end if;
      Entry_Count := Natural (Unsigned_64'Min (Got, Unsigned_64 (Max_Bytes / FA.Wire_Entry_Bytes)));
      if Entry_Count > 0 then
         declare
            type Byte_Buf is array (1 .. Max_Bytes) of Unsigned_8;
            Arena : Byte_Buf
              with Import, Address => To_Address (Integer_Address (Arena_Address));
            Copy  : constant Byte_Buf := Arena;
         begin
            for N in 1 .. Entry_Count loop
               declare
                  Base        : constant Positive := (N - 1) * FA.Wire_Entry_Bytes + 1;
                  Rights_Mask : constant Unsigned_8 := Copy (Base + FP.Rights_At);
                  Len         : constant Natural :=
                    Natural'Min
                      (Natural (Copy (Base + FP.Prefix_Length_At))
                       + FP.Byte_Radix * Natural (Copy (Base + FP.Prefix_Length_At + 1)),
                       Natural'Min (FA.Maximum_Prefix_Bytes, Files.MAXIMUM_PATH));
                  Prefix      : String (1 .. Len);
               begin
                  for K in Prefix'Range loop
                     Prefix (K) := Character'Val (Copy (Base + FP.Prefix_At + K - 1));
                  end loop;
                  if Len > 0
                    and then not Is_Single_File_Grant (Prefix)
                    and then Prefix /= "@system/Recovery"
                    and then not Starts_With (Prefix, "@system/Recovery/")
                    and then Count < MAXIMUM_PLACES
                  then
                     Count := Count + 1;
                     Items (Count).Path (1 .. Len) := Prefix;
                     Items (Count).Path_Length := Len;
                     Items (Count).Readable := (Rights_Mask and 1) /= 0;
                     Items (Count).Writable := (Rights_Mask and 2) /= 0;
                  end if;
               end;
            end loop;
         end;
      end if;
      Result := Listed_All;
   end List_Places;

   function Home return String is
      Directory : Unsigned_64;
      Result    : Result_Kind;

      procedure Try_Set_Home (Candidate : String; Done : out Boolean) is
         Open_Res : Result_Kind;
      begin
         Done := False;
         if Candidate'Length = 0 or else Candidate'Length > Files.MAXIMUM_PATH then
            return;
         end if;
         Open (Candidate, Directory, Open_Res);
         if Open_Res = Listed_All then
            Close (Directory);
            Home_Path (1 .. Candidate'Length) := Candidate;
            Home_Length := Candidate'Length;
            Done := True;
         end if;
      end Try_Set_Home;
   begin
      if not Home_Tried and then Initialize then
         Home_Tried := True;
         declare
            Places : Place_List;
            Count  : Place_Count;
            Picked : Boolean := False;
         begin
            List_Places (Places, Count, Result);
            if Result = Listed_All and then Count > 0 then
               --  1. Prefer the active Zone's own writable home root.
               for I in 1 .. Count loop
                  declare
                     P : constant String := Places (I).Path (1 .. Places (I).Path_Length);
                  begin
                     if Places (I).Writable and then Is_Zone_Home_Path (P) then
                        Try_Set_Home (P, Picked);
                        exit when Picked;
                     end if;
                  end;
               end loop;
               --  2. Otherwise prefer any non-USB writable place (e.g. @system/work).
               if not Picked then
                  for I in 1 .. Count loop
                     declare
                        P : constant String := Places (I).Path (1 .. Places (I).Path_Length);
                     begin
                        if Places (I).Writable and then not Starts_With (P, "@usb:") then
                           Try_Set_Home (P, Picked);
                           exit when Picked;
                        end if;
                     end;
                  end loop;
               end if;
            end if;
            --  3. Fallback for System-domain tests with wildcard filesystem ACLs.
            if not Picked then
               for Index in 1 .. ROOT_COUNT loop
                  Try_Set_Home (Root_Text (Index), Picked);
                  exit when Picked;
               end loop;
            end if;
         end;
      end if;
      return (if Home_Length = 0 then "" else Home_Path (1 .. Home_Length));
   end Home;

   Sys_Vol_Checked : Boolean := False;
   Sys_Vol_Path    : String (1 .. CuBit.Volume_Descriptions.Maximum_Name_Bytes + 1) := [others => ' '];
   Sys_Vol_Len     : Natural := 0;

   function System_Volume return String is
      package VD renames CuBit.Volume_Descriptions;

      procedure Try_Probe (Path : String; Found : out Boolean) is
         Status : Unsigned_32;
         Value  : Unsigned_64;
         Image  : VD.Record_Image;
         Item   : VD.Description;
         OK     : Boolean := False;
      begin
         Found := False;
         if Path'Length = 0 or else Path'Length > ARENA_BYTES or else not Initialize then
            return;
         end if;
         declare
            Bytes : String (1 .. Path'Length)
              with Import, Address => To_Address (Integer_Address (Arena_Address));
         begin
            Bytes := Path;
         end;
         Call (FQ.Queue_Describe_Volume, 0,
               Unsigned_64'Max (Unsigned_64 (Path'Length), VD.Record_Bytes),
               Status, Value, Position => Unsigned_64 (Path'Length));
         if Status /= REPLY_OK or else Value /= VD.Record_Bytes then
            return;
         end if;
         declare
            Raw : VD.Record_Image
              with Import, Address => To_Address (Integer_Address (Arena_Address));
         begin
            Image := Raw;
         end;
         VD.Decode (Image, Item, OK);
         if OK and then Item.Length > 0 then
            Sys_Vol_Path (1) := '@';
            for K in 1 .. Item.Length loop
               Sys_Vol_Path (K + 1) := Character'Val (Item.Name (K));
            end loop;
            Sys_Vol_Len := Item.Length + 1;
            Found := True;
         end if;
      end Try_Probe;
   begin
      if not Sys_Vol_Checked then
         Sys_Vol_Checked := True;
         declare
            Found : Boolean := False;
            H     : constant String := Home;
         begin
            if H'Length > 0
              and then ((H'Length >= 8 and then H (H'First .. H'First + 7) = "@system/")
                        or else H = "@system")
            then
               Try_Probe (H, Found);
            end if;
            if not Found then
               Try_Probe ("@system/", Found);
            end if;
         end;
      end if;
      return (if Sys_Vol_Len = 0 then "" else Sys_Vol_Path (1 .. Sys_Vol_Len));
   end System_Volume;

   --  Take one Directory.Page.V2 from the arena: copied, then checked.
   --  On_Page: the entries it carries.
   procedure Take_Page
     (Index : Natural; Entries : in out Listing; Count : in out Listed_Count;
      Total : in out Natural; Valid, At_End : out Boolean;
      On_Page : out CuBit.Directory_Pages.Entry_Count)
   is
      package DP renames CuBit.Directory_Pages;
      Shared : constant DP.Page
        with Import, Address => To_Address (Integer_Address (Arena_Address + Unsigned_64 (Index * PAGE_BYTES)));
      Copy : constant DP.Page := Shared;
      Entry_Count : DP.Entry_Count;
      Used : DP.Used_Bytes;
      Resume, Stamp : Unsigned_64;
      At_Entry : Natural := DP.Header_Bytes;
      Item : DP.Facts;
      Name : DP.Name_Bytes;
      Length : DP.Name_Length;
      Next : Natural;
      OK : Boolean;
   begin
      DP.Check (Copy, Valid, Entry_Count, Used, At_End, Resume, Stamp);
      On_Page := (if Valid then Entry_Count else 0);
      if not Valid then return; end if;
      for Ordinal in 1 .. Entry_Count loop
         DP.Get (Copy, At_Entry, Used, Item, Name, Length, Next, OK);
         exit when not OK;   --  Check accepted every entry
         At_Entry := Next;
         if Total < Natural'Last then Total := Total + 1; end if;
         if Count < Files.MAXIMUM_LISTED then
            Count := Count + 1;
            Length := Natural'Min (Length, Files.MAXIMUM_NAME);
            for C in 1 .. Length loop
               Entries (Count).Name (C) := Character'Val (Name (C));
            end loop;
            Entries (Count).Name_Length := Length;
            Entries (Count).Kind :=
              (case Item.Kind is
                  when DIRECTORY_KIND_FILE => Files.File,
                  when DIRECTORY_KIND_DIRECTORY => Files.Directory,
                  when DIRECTORY_KIND_SYMLINK => Files.Link,
                  when others => Files.Other);
            Entries (Count).Size := (if (Item.Valid and INSPECTED_SIZE) /= 0 then Item.Size else 0);
            if (Item.Valid and INSPECTED_TIMES) /= 0 then
               Entries (Count).Modified_Ms := Item.Modified;
            end if;
            if (Item.Valid and INSPECTED_MODE) /= 0 then
               Entries (Count).Mode := Natural (Item.Mode and 16#FFFF#);
            end if;
            if (Item.Valid and INSPECTED_LINKS) /= 0 then
               Entries (Count).Links := Natural (Item.Links and 16#FFFF#);
            end if;
         end if;
      end loop;
   end Take_Page;

   procedure List
     (Path : String; Entries : out Listing; Count : out Listed_Count;
      Total : out Natural; Result : out Result_Kind)
   is
      Directory : Unsigned_64;
      Status : Unsigned_32;
      Filled : Unsigned_64;
      Valid, At_End : Boolean := False;
      On_Page : CuBit.Directory_Pages.Entry_Count;
   begin
      Entries := [others => <>];
      Count := 0;
      Total := 0;
      if not Initialize then Result := Unavailable; return; end if;
      Open (Path, Directory, Result);
      if Result /= Listed_All then return; end if;
      --  Only a page with Page_End ends the listing (BUG-006). A reply may
      --  carry fewer pages than asked for without ending the directory (the
      --  service stops at a page it could not read once it has filled
      --  some): the next request goes on from the service's cursor, and
      --  reports that failure if it stays. Every page but the last lists at
      --  least one entry (the service ends a page only when the next record
      --  does not fit, and any one record fits an empty page), so an empty
      --  page that does not end, or a reply of no pages, is the service's
      --  failure: each round makes progress, and the directory is finite.
      loop
         Call (FQ.Queue_Read_Directory, Directory, ARENA_BYTES, Status, Filled,
               Options => FQ.Directory_Metadata);
         Result := Outcome (Status);
         exit when Result /= Listed_All;
         if Filled = 0 or else Filled > PAGES_PER_REQUEST then Result := Failed; exit; end if;
         for Index in 0 .. Natural (Filled) - 1 loop
            Take_Page (Index, Entries, Count, Total, Valid, At_End, On_Page);
            if not Valid or else (On_Page = 0 and then not At_End) then Result := Failed; end if;
            exit when Result /= Listed_All or else At_End;
         end loop;
         exit when Result /= Listed_All or else At_End;
      end loop;
      Close (Directory);
   end List;

   ---------------------------------------------------------------------------
   --  Files: the filesystem's message requests through one page lent once
   --  (a file's bytes a page at a time; never a path outside the scopes the
   --  service checks on every open).
   ---------------------------------------------------------------------------
   File_Loan : CuBit.Memory_Loans.Buffer;
   File_Page : System.Address := System.Null_Address;
   File_Ready : Boolean := False;

   function File_Initialize return Boolean is
   begin
      if File_Ready then return True; end if;
      CuBit.Memory_Loans.Create_Mapped (1, File_Loan, File_Ready);
      if File_Ready then
         File_Page := File_Loan.Base;
      end if;
      return File_Ready;
   end File_Initialize;

   procedure Put_Page (Text : String) is
      Bytes : String (1 .. Text'Length) with Import, Address => File_Page;
   begin
      Bytes := Text;
   end Put_Page;

   function File_Call (Request : in out Message) return Result_Kind is
   begin
      Request.tag := capCall (CCL_Native_Bindings.Filesystem, Request, CuBit.Messages.Wait_Forever);
      return (if Request.tag.label = REPLY_ALREADY_EXISTS then Listed_All else Outcome (Request.tag.label));
   end File_Call;

   function File_Call_Lent (Request : in out Message; Writable : Boolean) return Result_Kind is
   begin
      Request.tag := CuBit.Memory_Loans.Call_Lending
        (CCL_Native_Bindings.Filesystem, Request, File_Loan, Writable => Writable,
         Deadline => CuBit.Messages.Wait_Forever);
      return (if Request.tag.label = REPLY_ALREADY_EXISTS then Listed_All else Outcome (Request.tag.label));
   end File_Call_Lent;

   procedure Open_File (Path : String; Options : Open_Options; File : out File_Handle; Result : out Result_Kind) is
      Request : Message;
   begin
      File := File_Handle (0);
      if not File_Initialize then Result := Unavailable; return; end if;
      if Path'Length = 0 or else Path'Length > PAGE_BYTES then Result := Not_Found; return; end if;
      Put_Page (Path);
      Request := Open_Request (Path'Length, Options);
      Request.tag := CuBit.Memory_Loans.Call_Lending
        (CCL_Native_Bindings.Filesystem, Request, File_Loan, Writable => False,
         Deadline => CuBit.Messages.Wait_Forever);
      Result := Outcome (Request.tag.label);
      if Result = Listed_All then
         File := File_Handle (Request.words (0));
      end if;
   end Open_File;

   procedure Close_File (File : File_Handle) is
      Request : Message := Close_Request (File);
      Ignored : Result_Kind;
   begin
      Ignored := File_Call (Request);
   end Close_File;

   procedure Read_At
     (Path : String; Offset : Natural; Into : out String; Last : out Natural; Result : out Result_Kind)
   is
      File : File_Handle;
      Request : Message;
      Got : Natural := 0;
   begin
      Into := [others => ' '];
      Last := Into'First - 1;
      Open_File (Path, OPEN_READ_ONLY, File, Result);
      if Result /= Listed_All then return; end if;
      while Got < Into'Length loop
         declare
            Wanted : constant Natural := Natural'Min (PAGE_BYTES, Into'Length - Got);
            Bytes : String (1 .. PAGE_BYTES) with Import, Address => File_Page;
            N : Natural;
         begin
            Request := Read_At_Request (File, Unsigned_64 (Wanted), Unsigned_64 (Offset + Got));
            Result := File_Call_Lent (Request, Writable => True);
            exit when Result /= Listed_All;
            N := Natural (Unsigned_64'Min (Request.words (0), Unsigned_64 (Wanted)));
            exit when N = 0;
            Into (Into'First + Got .. Into'First + Got + N - 1) := Bytes (1 .. N);
            Got := Got + N;
            exit when N < Wanted;
         end;
      end loop;
      Last := Into'First + Got - 1;
      Close_File (File);
   end Read_At;

   procedure Create (Path : String; Result : out Result_Kind) is
      File : File_Handle;
   begin
      Open_File (Path, OPEN_READ_WRITE or OPEN_CREATE or OPEN_EXCLUSIVE, File, Result);
      if Result = Listed_All then
         Close_File (File);
      elsif Result = Failed then
         --  It exists already (REPLY_ALREADY_EXISTS): left as it is.
         Open_File (Path, OPEN_READ_ONLY, File, Result);
         if Result = Listed_All then Close_File (File); end if;
      end if;
   end Create;

   procedure Write_At (Path : String; Offset : Natural; Text : String; Result : out Result_Kind) is
      File : File_Handle;
      Request : Message;
      Done : Natural := 0;
   begin
      Open_File (Path, OPEN_READ_WRITE, File, Result);
      if Result /= Listed_All then return; end if;
      while Done < Text'Length loop
         declare
            N : constant Natural := Natural'Min (PAGE_BYTES, Text'Length - Done);
         begin
            Put_Page (Text (Text'First + Done .. Text'First + Done + N - 1));
            Request := Write_At_Request (File, Unsigned_64 (N), Unsigned_64 (Offset + Done));
            Result := File_Call_Lent (Request, Writable => False);
            if Result = Listed_All and then Request.words (0) /= Unsigned_64 (N) then
               Result := Failed;
            end if;
            exit when Result /= Listed_All;
            Done := Done + N;
         end;
      end loop;
      Close_File (File);
   end Write_At;
   procedure Eject
     (Locator : String; Close_Open : Boolean; Outcome : out Eject_Outcome; Open : out Natural)
   is
      package VE renames CuBit.Volume_Ejection;
      Status : Unsigned_32;
      Value : Unsigned_64;
      Answer : VE.Answer;
      Valid : Boolean;
   begin
      Outcome := Service_Unavailable;
      Open := 0;
      if Locator'Length = 0 or else Locator'Length > ARENA_BYTES or else not Initialize then
         return;
      end if;
      declare
         Bytes : String (1 .. Locator'Length)
           with Import, Address => To_Address (Integer_Address (Arena_Address));
      begin
         Bytes := Locator;
      end;
      Call (FQ.Queue_Eject, 0, ARENA_BYTES, Status, Value,
            Options => VE.Policy_Code (if Close_Open then VE.Close_Open_Handles else VE.Refuse_If_Open),
            Position => Locator'Length);
      if Status /= REPLY_OK then
         return;
      end if;
      VE.Decode (Value, Answer, Valid);
      if not Valid then
         return;
      end if;
      Open := Natural (Unsigned_32'Min (Answer.Open, Unsigned_32 (Integer'Last)));
      Outcome := (case Answer.Result is
                    when VE.Safe_To_Remove => Safe_To_Remove,
                    when VE.Open_Handles => Open_Handles,
                    when VE.Not_Removable => Not_Removable,
                    when VE.Not_Attached => Not_Attached,
                    when VE.Flush_Failed => Flush_Failed,
                    when VE.Access_Denied => Access_Denied);
   end Eject;

   procedure Watch_Directory (Path : String; Watch_ID : out Natural; OK : out Boolean) is
      use type CuBit.Channels.Open_Result;
      Open_Res : CuBit.Channels.Open_Result;
      Ignore_Refusal : CuBit.Channel_Protocol.Open_Refusal;
      Status, W_Status, C_Status : Unsigned_32;
      Dir_Handle, W_Val, C_Val   : Unsigned_64;
   begin
      Watch_ID := 0;
      OK := False;
      if Path'Length = 0 or else Path'Length > ARENA_BYTES or else not Initialize then
         return;
      end if;
      if not Event_Link.Active then
         CuBit.Channels.Open
           (CCL_Native_Bindings.Filesystem, FQ.EVENT_CONTRACT, CuBit.Channels.Consuming,
            Event_Link, Open_Res, Ignore_Refusal, Connector => FQ.Event_Connector);
         if Open_Res /= CuBit.Channels.Opened then
            return;
         end if;
      end if;
      declare
         Bytes : String (1 .. Path'Length)
           with Import, Address => To_Address (Integer_Address (Arena_Address));
      begin
         Bytes := Path;
      end;
      Call (FQ.Queue_Open_Directory, 0, Unsigned_64 (Path'Length), Status, Dir_Handle);
      if Status /= REPLY_OK then
         debugPrint ("ccl-places: watch open failed for " & Path & " status=" & Status'Image & ASCII.LF);
         return;
      end if;
      Call (FQ.Queue_Watch, Dir_Handle, 0, W_Status, W_Val, Options => FQ.Watch_Subtree);
      Call (FQ.Queue_Close_Directory, Dir_Handle, 0, C_Status, C_Val);
      if W_Status = REPLY_OK and then W_Val > 0 and then W_Val <= Unsigned_64 (Natural'Last) then
         Watch_ID := Natural (W_Val);
         OK := True;
         debugPrint ("ccl-places: watching " & Path & " id=" & Watch_ID'Image & ASCII.LF);
      else
         debugPrint ("ccl-places: Queue_Watch failed for " & Path & " status=" & W_Status'Image & ASCII.LF);
      end if;
   end Watch_Directory;

   procedure Poll_Watch (Changed : out Boolean; Watch_ID : out Natural) is
      package FE renames CuBit.Filesystem_Events;
      use type CuBit.Channels.Take_Result;
      Bytes   : FE.Record_Bytes := [others => 0];
      Used    : Natural;
      Take_R  : CuBit.Channels.Take_Result;
      Ev      : FE.Event;
      Name    : FE.Name_Bytes;
      N_Len   : FE.Name_Length;
      Decoded : Boolean;
   begin
      Changed := False;
      Watch_ID := 0;
      if not Event_Link.Active then
         return;
      end if;
      CuBit.Channels.Take (Event_Link, Bytes'Address, Bytes'Length, Used, Take_R);
      if Take_R /= CuBit.Channels.Taken then
         return;
      end if;
      FE.Decode (Bytes, Used, Ev, Name, N_Len, Decoded);
      if Decoded then
         Changed := True;
         Watch_ID := Ev.Watch;
      else
         Changed := True;
      end if;
   end Poll_Watch;

   function Namespace_Generation return Interfaces.Unsigned_32 is
   begin
      if not Ready then
         return 0;
      end if;
      declare
         NS : constant Unsigned_32
           with Import, Volatile, Address => Server_Word (FQ.Server_Namespace_At);
      begin
         return NS;
      end;
   end Namespace_Generation;

end CCL_Places;
