------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with System.Storage_Elements; use System.Storage_Elements;
with CuBit.Filesystems;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;
with CuBit.String;

package body NineP_Host is

   package FS renames CuBit.Filesystems;
   package ML renames CuBit.Memory_Loans;

   use type HSP.Remote_Handle_ID;

   Host_Endpoint : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
   Loan          : ML.Buffer;
   Loan_Ready    : Boolean := False;
   Mounted       : Boolean := False;
   Cached_RO     : Boolean := True;

   --  Per-handle directory identity & cache cursors (indexed by Remote_Handle_ID).
   Cache_Slot_Count    : constant := 4;
   Slot_Capacity_Bytes : constant := 65_536;
   subtype Cache_Slot_Index is Natural range 0 .. Cache_Slot_Count;
   subtype Active_Cache_Slot is Positive range 1 .. Cache_Slot_Count;

   type Open_Dir_State is record
      Is_Dir             : Boolean          := False;
      Qid_Path           : Unsigned_64      := 0;
      Qid_Version        : Unsigned_32      := 0;
      Mtime_Sec          : Unsigned_64      := 0;
      Serving_Slot       : Cache_Slot_Index := 0;
      Filling_Slot       : Cache_Slot_Index := 0;
      Fill_Expect_Cookie : Unsigned_64      := 0;
   end record;
   Open_Dirs : array (HSP.Remote_Handle_ID range 1 .. HSP.Max_Remote_Handles) of Open_Dir_State;

   --  Coherent names-only directory listing cache keyed by
   --  (Qid_Path, Qid_Version, Mtime_Sec). Revalidated on every Open via
   --  9P2000.L Twalk+Tgetattr (which triggers Linux NFS close-to-open checks).
   type Cache_Arena_Array is array (1 .. Slot_Capacity_Bytes) of Unsigned_8;
   type Cache_Slot is record
      Valid       : Boolean     := False;
      Complete    : Boolean     := False;
      Qid_Path    : Unsigned_64 := 0;
      Qid_Version : Unsigned_32 := 0;
      Mtime_Sec   : Unsigned_64 := 0;
      Used_Bytes  : Natural     := 0;
      Entry_Count : Natural     := 0;
      Use_Seq     : Unsigned_64 := 0;
      Data        : Cache_Arena_Array;
   end record;
   Dir_Cache     : array (Active_Cache_Slot) of Cache_Slot;
   Dir_Cache_Seq : Unsigned_64 := 0;

   --  Single-slot leftover prefetch buffer so fs_server's 4 KiB page boundary
   --  never forces virtio-9p.drv to re-read or re-stat tail entries.
   Prefetch_Handle      : HSP.Remote_Handle_ID := HSP.No_Remote_Handle;
   Prefetch_Want_Stat   : Boolean              := False;
   Prefetch_Count       : Natural              := 0;
   Prefetch_At_End      : Boolean              := False;
   Prefetch_Next_Cookie : Unsigned_64          := 0;
   Prefetch_Batch       : HSP.Dir_Entry_Batch;

   procedure Invalidate_Dir_Cache is
   begin
      for S in Active_Cache_Slot loop
         Dir_Cache (S).Valid    := False;
         Dir_Cache (S).Complete := False;
      end loop;
      for H in Open_Dirs'Range loop
         Open_Dirs (H).Serving_Slot := 0;
         Open_Dirs (H).Filling_Slot := 0;
      end loop;
      Prefetch_Handle := HSP.No_Remote_Handle;
      Prefetch_Count  := 0;
   end Invalidate_Dir_Cache;

   function Slot_In_Use (Slot : Active_Cache_Slot) return Boolean is
   begin
      for H in Open_Dirs'Range loop
         if Open_Dirs (H).Serving_Slot = Slot
           or else Open_Dirs (H).Filling_Slot = Slot
         then
            return True;
         end if;
      end loop;
      return False;
   end Slot_In_Use;

   function Find_Complete_Cache
     (Qid_Path    : Unsigned_64;
      Qid_Version : Unsigned_32;
      Mtime_Sec   : Unsigned_64) return Cache_Slot_Index
   is
   begin
      if Qid_Path = 0 then
         return 0;
      end if;
      for S in Active_Cache_Slot loop
         if Dir_Cache (S).Valid and then Dir_Cache (S).Complete
           and then Dir_Cache (S).Qid_Path = Qid_Path
           and then Dir_Cache (S).Qid_Version = Qid_Version
           and then Dir_Cache (S).Mtime_Sec = Mtime_Sec
         then
            return S;
         end if;
      end loop;
      return 0;
   end Find_Complete_Cache;

   function Pick_Fill_Slot return Cache_Slot_Index is
      Best     : Cache_Slot_Index := 0;
      Best_Seq : Unsigned_64 := Unsigned_64'Last;
   begin
      for S in Active_Cache_Slot loop
         if not Slot_In_Use (S) then
            if not Dir_Cache (S).Valid then
               return S;
            elsif Dir_Cache (S).Use_Seq < Best_Seq then
               Best := S;
               Best_Seq := Dir_Cache (S).Use_Seq;
            end if;
         end if;
      end loop;
      return Best;
   end Pick_Fill_Slot;

   procedure Append_To_Cache_Slot
     (Slot  : Active_Cache_Slot;
      Batch : HSP.Dir_Entry_Batch;
      Count : Natural;
      OK    : out Boolean)
   is
      Pos : Natural := Dir_Cache (Slot).Used_Bytes;
   begin
      OK := True;
      for I in 1 .. Count loop
         declare
            E     : HSP.Dir_Entry_Record renames Batch (I);
            NLen  : constant Natural := Natural (E.Name_Length);
            Need  : constant Natural := 10 + NLen;
            Q     : Unsigned_64 := E.Qid_Path;
         begin
            if NLen = 0 or else NLen > HSP.Max_Name_Bytes
              or else Slot_Capacity_Bytes - Pos < Need
            then
               OK := False;
               return;
            end if;
            for B in 1 .. 8 loop
               Dir_Cache (Slot).Data (Pos + B) := Unsigned_8 (Q and 16#FF#);
               Q := Shift_Right (Q, 8);
            end loop;
            Dir_Cache (Slot).Data (Pos + 9)  := E.Kind;
            Dir_Cache (Slot).Data (Pos + 10) := E.Name_Length;
            for K in 1 .. NLen loop
               Dir_Cache (Slot).Data (Pos + 10 + K) := E.Name (K);
            end loop;
            Pos := Pos + Need;
            Dir_Cache (Slot).Entry_Count := Dir_Cache (Slot).Entry_Count + 1;
         end;
      end loop;
      Dir_Cache (Slot).Used_Bytes := Pos;
   end Append_To_Cache_Slot;

   procedure Read_From_Cache_Slot
     (Slot        : Active_Cache_Slot;
      Cookie      : Unsigned_64;
      Batch       : out HSP.Dir_Entry_Batch;
      Count       : out Natural;
      At_End      : out Boolean;
      Next_Cookie : out Unsigned_64)
   is
      Used : constant Natural := Dir_Cache (Slot).Used_Bytes;
      Pos  : Natural := (if Cookie = 0 then 0 else Natural (Unsigned_64'Min (Cookie, Unsigned_64 (Used))));
   begin
      Count := 0;
      At_End := False;
      Next_Cookie := Cookie;
      while Pos + 10 <= Used and then Count < HSP.Max_Dir_Batch loop
         declare
            NLen : constant Natural := Natural (Dir_Cache (Slot).Data (Pos + 10));
            Q    : Unsigned_64 := 0;
            Rec  : HSP.Dir_Entry_Record;
         begin
            exit when NLen = 0 or else Pos + 10 + NLen > Used;
            for B in reverse 1 .. 8 loop
               Q := Shift_Left (Q, 8) or Unsigned_64 (Dir_Cache (Slot).Data (Pos + B));
            end loop;
            Pos := Pos + 10;
            Rec.Qid_Path    := Q;
            Rec.Kind        := Dir_Cache (Slot).Data (Pos - 1);
            Rec.Name_Length := Unsigned_8 (NLen);
            Rec.Has_Stat    := 0;
            for K in 1 .. NLen loop
               Rec.Name (K) := Dir_Cache (Slot).Data (Pos + K);
            end loop;
            Pos := Pos + NLen;
            Rec.Next_Cookie := Unsigned_64 (Pos);
            Count := Count + 1;
            Batch (Count) := Rec;
            Next_Cookie := Unsigned_64 (Pos);
         end;
      end loop;
      if Pos >= Used then
         At_End := True;
      end if;
   end Read_From_Cache_Slot;

   function Ensure_Loan return Boolean is
   begin
      if Loan_Ready then
         return True;
      end if;
      ML.Create_Mapped (HSP.Loan_Pages, Loan, Loan_Ready);
      return Loan_Ready;
   end Ensure_Loan;

   function Ensure_Mounted return Boolean is
      Info : HSP.Share_Info_Record;
      OK   : Boolean;
   begin
      if not CuBit.Handles.Valid (Host_Endpoint) then
         return False;
      end if;
      if Mounted then
         return True;
      end if;
      Describe (Info, OK);
      return OK;
   end Ensure_Mounted;

   procedure Attach (Endpoint : CuBit.Handles.Endpoint; Attached : out Boolean) is
   begin
      Attached := not CuBit.Handles.Valid (Host_Endpoint)
        and then CuBit.Handles.Valid (Endpoint);
      if Attached then
         Host_Endpoint := Endpoint;
         Mounted := False;
         Cached_RO := True;
         Invalidate_Dir_Cache;
         debugPrint ("FS: @vmhost VirtIO-9P share endpoint attached" & ASCII.LF);
      end if;
   end Attach;

   function Present return Boolean is
   begin
      return Ensure_Mounted;
   end Present;

   function Is_Read_Only return Boolean is
   begin
      if not Ensure_Mounted then
         return True;
      end if;
      return Cached_RO;
   end Is_Read_Only;

   procedure Describe
     (Info       : out HSP.Share_Info_Record;
      Mounted_OK : out Boolean)
   is
      Req : constant Message :=
        (tag => (label => HSP.Op_Info, length => 0, protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0, words => [others => 0], senderDomain => <>);
      Rep : Message;
      OK  : Boolean;
   begin
      Info := (others => <>);
      Mounted_OK := False;
      if not CuBit.Handles.Valid (Host_Endpoint) or else not Ensure_Loan then
         return;
      end if;
      ML.Call_Lending
        (Target   => Host_Endpoint,
         Item     => Loan,
         Writable => True,
         Request  => Req,
         Reply    => Rep,
         OK       => OK);
      if not OK or else Rep.tag.label /= FS.REPLY_OK then
         return;
      end if;
      declare
         Src : HSP.Share_Info_Record with Import, Address => Loan.Base;
      begin
         Info := Src;
      end;
      Cached_RO := (Info.Flags and HSP.Flag_Read_Only) /= 0;
      Mounted := True;
      Mounted_OK := True;
   end Describe;

   procedure Open
     (Rel_Path    : String;
      Mode        : HSP.Open_Mode;
      Create_Mode : Unsigned_32;
      Handle      : out HSP.Remote_Handle_ID;
      Stat        : out HSP.Stat_Record;
      Status      : out Unsigned_32)
   is
      Req : constant Message :=
        (tag => (label => HSP.Op_Open, length => 3, protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0,
         words => [0 => Unsigned_64 (Rel_Path'Length),
                   1 => Unsigned_64 (HSP.Open_Mode'Enum_Rep (Mode)),
                   2 => Unsigned_64 (Create_Mode),
                   others => 0],
         senderDomain => <>);
      Rep : Message;
      OK  : Boolean;
   begin
      Handle := HSP.No_Remote_Handle;
      Stat := (others => <>);
      Status := FS.REPLY_NOT_FOUND;
      if not Ensure_Mounted or else not Ensure_Loan then
         Status := FS.REPLY_VOLUME_UNAVAILABLE;
         return;
      end if;
      if Rel_Path'Length > HSP.Max_Path_Bytes then
         Status := FS.REPLY_OUT_OF_RANGE;
         return;
      end if;
      if Rel_Path'Length > 0 then
         declare
            Dst : String (1 .. Rel_Path'Length) with Import, Address => Loan.Base;
         begin
            Dst := Rel_Path;
         end;
      end if;
      ML.Call_Lending
        (Target   => Host_Endpoint,
         Item     => Loan,
         Writable => True,
         Request  => Req,
         Reply    => Rep,
         OK       => OK);
      if not OK then
         Status := FS.REPLY_IO_ERROR;
         return;
      end if;
      Status := Rep.tag.label;
      if Status /= FS.REPLY_OK then
         return;
      end if;
      if Rep.tag.length < 1 or else Rep.words (0) < 1
        or else Rep.words (0) > HSP.Max_Remote_Handles
      then
         Status := FS.REPLY_IO_ERROR;
         return;
      end if;
      Handle := HSP.Remote_Handle_ID (Rep.words (0));
      declare
         Src : HSP.Stat_Record with Import, Address => Loan.Base;
      begin
         Stat := Src;
      end;
      if HSP."=" (Mode, HSP.Mode_Read_Dir) then
         Open_Dirs (Handle) :=
           (Is_Dir             => True,
            Qid_Path           => Stat.Qid_Path,
            Qid_Version        => Stat.Qid_Version,
            Mtime_Sec          => Stat.Mtime_Sec,
            Serving_Slot       => 0,
            Filling_Slot       => 0,
            Fill_Expect_Cookie => 0);
      else
         Open_Dirs (Handle) := (others => <>);
         if HSP."=" (Mode, HSP.Mode_Create_File) then
            Invalidate_Dir_Cache;
         end if;
      end if;
   end Open;

   procedure Close (Handle : HSP.Remote_Handle_ID) is
      Msg : Message :=
        (tag => (label => HSP.Op_Close, length => 1, protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0, words => [0 => Unsigned_64 (Handle), others => 0],
         senderDomain => <>);
      Ignore : MessageTag;
   begin
      if Handle = HSP.No_Remote_Handle or else not CuBit.Handles.Valid (Host_Endpoint) then
         return;
      end if;
      if Open_Dirs (Handle).Filling_Slot /= 0 then
         declare
            S : constant Active_Cache_Slot := Open_Dirs (Handle).Filling_Slot;
         begin
            if not Dir_Cache (S).Complete then
               Dir_Cache (S).Valid := False;
            end if;
         end;
      end if;
      Open_Dirs (Handle) := (others => <>);
      if Prefetch_Handle = Handle then
         Prefetch_Handle := HSP.No_Remote_Handle;
         Prefetch_Count  := 0;
      end if;
      Ignore := capCall (Host_Endpoint, Msg, CuBit.Messages.Wait_Forever);
   end Close;

   procedure Stat_Handle
     (Handle : HSP.Remote_Handle_ID;
      Stat   : out HSP.Stat_Record;
      Status : out Unsigned_32)
   is
      Req : constant Message :=
        (tag => (label => HSP.Op_Stat_Handle, length => 1, protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0, words => [0 => Unsigned_64 (Handle), others => 0],
         senderDomain => <>);
      Rep : Message;
      OK  : Boolean;
   begin
      Stat := (others => <>);
      Status := FS.REPLY_IO_ERROR;
      if Handle = HSP.No_Remote_Handle or else not Ensure_Mounted or else not Ensure_Loan then
         return;
      end if;
      ML.Call_Lending
        (Target   => Host_Endpoint,
         Item     => Loan,
         Writable => True,
         Request  => Req,
         Reply    => Rep,
         OK       => OK);
      if not OK then
         return;
      end if;
      Status := Rep.tag.label;
      if Status = FS.REPLY_OK then
         declare
            Src : HSP.Stat_Record with Import, Address => Loan.Base;
         begin
            Stat := Src;
         end;
      end if;
   end Stat_Handle;

   procedure Read
     (Handle      : HSP.Remote_Handle_ID;
      Offset      : Unsigned_64;
      Count       : Unsigned_64;
      Destination : System.Address;
      Bytes       : out Unsigned_64;
      Status      : out Unsigned_32)
   is
      Pos       : Unsigned_64 := Offset;
      Remaining : Unsigned_64 := Count;
      Chunk     : Unsigned_64;
      Got       : Unsigned_64;
      Copied    : System.Address;
      pragma Unreferenced (Copied);
   begin
      Bytes := 0;
      Status := FS.REPLY_OK;
      if Handle = HSP.No_Remote_Handle or else not Ensure_Mounted or else not Ensure_Loan then
         Status := FS.REPLY_IO_ERROR;
         return;
      end if;
      while Remaining > 0 loop
         Chunk := Unsigned_64'Min (Remaining, Unsigned_64 (HSP.Max_Transfer_Bytes));
         declare
            Req : constant Message :=
              (tag => (label => HSP.Op_Read, length => 3, protocol => 0, ipc => <>, reserved => 0),
               authorityTag => 0,
               words => [0 => Unsigned_64 (Handle), 1 => Pos, 2 => Chunk, others => 0],
               senderDomain => <>);
            Rep : Message;
            OK  : Boolean;
         begin
            ML.Call_Lending
              (Target   => Host_Endpoint,
               Item     => Loan,
               Writable => True,
               Request  => Req,
               Reply    => Rep,
               OK       => OK);
            if not OK then
               Status := FS.REPLY_IO_ERROR;
               return;
            end if;
            if Rep.tag.label /= FS.REPLY_OK then
               Status := Rep.tag.label;
               return;
            end if;
            Got := (if Rep.tag.length >= 1 then Unsigned_64'Min (Rep.words (0), Chunk) else 0);
            if Got > 0 then
               Copied := CuBit.String.memcpy
                 (Destination + Storage_Offset (Bytes), Loan.Base, Storage_Count (Got));
               Bytes := Bytes + Got;
               Pos := Pos + Got;
               Remaining := Remaining - Got;
            end if;
            exit when Got < Chunk;
         end;
      end loop;
   end Read;

   procedure Write
     (Handle : HSP.Remote_Handle_ID;
      Offset : Unsigned_64;
      Count  : Unsigned_64;
      Source : System.Address;
      Bytes  : out Unsigned_64;
      Status : out Unsigned_32)
   is
      Pos       : Unsigned_64 := Offset;
      Remaining : Unsigned_64 := Count;
      Chunk     : Unsigned_64;
      Done      : Unsigned_64;
      Copied    : System.Address;
      pragma Unreferenced (Copied);
   begin
      Bytes := 0;
      Status := FS.REPLY_OK;
      if Handle = HSP.No_Remote_Handle or else not Ensure_Mounted or else not Ensure_Loan then
         Status := FS.REPLY_IO_ERROR;
         return;
      end if;
      if Cached_RO then
         Status := FS.REPLY_READ_ONLY;
         return;
      end if;
      while Remaining > 0 loop
         Chunk := Unsigned_64'Min (Remaining, Unsigned_64 (HSP.Max_Transfer_Bytes));
         Copied := CuBit.String.memcpy
           (Loan.Base, Source + Storage_Offset (Bytes), Storage_Count (Chunk));
         declare
            Req : constant Message :=
              (tag => (label => HSP.Op_Write, length => 3, protocol => 0, ipc => <>, reserved => 0),
               authorityTag => 0,
               words => [0 => Unsigned_64 (Handle), 1 => Pos, 2 => Chunk, others => 0],
               senderDomain => <>);
            Rep : Message;
            OK  : Boolean;
         begin
            ML.Call_Lending
              (Target   => Host_Endpoint,
               Item     => Loan,
               Writable => False,
               Request  => Req,
               Reply    => Rep,
               OK       => OK);
            if not OK then
               Status := FS.REPLY_IO_ERROR;
               return;
            end if;
            if Rep.tag.label /= FS.REPLY_OK then
               Status := Rep.tag.label;
               return;
            end if;
            Done := (if Rep.tag.length >= 1 then Unsigned_64'Min (Rep.words (0), Chunk) else 0);
            Bytes := Bytes + Done;
            Pos := Pos + Done;
            Remaining := Remaining - Done;
            exit when Done < Chunk;
         end;
      end loop;
   end Write;

   procedure Truncate
     (Handle   : HSP.Remote_Handle_ID;
      New_Size : Unsigned_64;
      Status   : out Unsigned_32)
   is
      Msg : Message :=
        (tag => (label => HSP.Op_Truncate, length => 2, protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0,
         words => [0 => Unsigned_64 (Handle), 1 => New_Size, others => 0],
         senderDomain => <>);
      Tag : MessageTag;
   begin
      if Handle = HSP.No_Remote_Handle or else not Ensure_Mounted then
         Status := FS.REPLY_IO_ERROR;
         return;
      end if;
      if Cached_RO then
         Status := FS.REPLY_READ_ONLY;
         return;
      end if;
      Tag := capCall (Host_Endpoint, Msg, CuBit.Messages.Wait_Forever);
      Status := Tag.label;
   end Truncate;

   procedure Flush
     (Handle : HSP.Remote_Handle_ID;
      Status : out Unsigned_32)
   is
      Msg : Message :=
        (tag => (label => HSP.Op_Flush, length => 1, protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0,
         words => [0 => Unsigned_64 (Handle), others => 0],
         senderDomain => <>);
      Tag : MessageTag;
   begin
      if Handle = HSP.No_Remote_Handle or else not Ensure_Mounted then
         Status := FS.REPLY_IO_ERROR;
         return;
      end if;
      Tag := capCall (Host_Endpoint, Msg, CuBit.Messages.Wait_Forever);
      Status := Tag.label;
   end Flush;

   procedure Readdir
     (Handle      : HSP.Remote_Handle_ID;
      Cookie      : Unsigned_64;
      Want_Stat   : Boolean;
      Batch       : out HSP.Dir_Entry_Batch;
      Count       : out Natural;
      At_End      : out Boolean;
      Next_Cookie : out Unsigned_64;
      Status      : out Unsigned_32)
   is
      Req : constant Message :=
        (tag => (label => HSP.Op_Readdir, length => 3, protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0,
         words => [0 => Unsigned_64 (Handle),
                   1 => Cookie,
                   2 => (if Want_Stat then 1 else 0),
                   others => 0],
         senderDomain => <>);
      Rep : Message;
      OK  : Boolean;
   begin
      Count := 0;
      At_End := True;
      Next_Cookie := Cookie;
      Status := FS.REPLY_IO_ERROR;
      if Handle = HSP.No_Remote_Handle or else not Ensure_Mounted or else not Ensure_Loan then
         return;
      end if;

      --  1. Coherent names-only cache lookup (validated against Qid+Mtime from Open).
      if not Want_Stat and then Open_Dirs (Handle).Is_Dir then
         if Cookie = 0 then
            Open_Dirs (Handle).Serving_Slot := 0;
            Open_Dirs (Handle).Filling_Slot := 0;
            declare
               Hit : constant Cache_Slot_Index :=
                 Find_Complete_Cache
                   (Open_Dirs (Handle).Qid_Path,
                    Open_Dirs (Handle).Qid_Version,
                    Open_Dirs (Handle).Mtime_Sec);
            begin
               if Hit /= 0 then
                  Dir_Cache_Seq := Dir_Cache_Seq + 1;
                  Dir_Cache (Hit).Use_Seq := Dir_Cache_Seq;
                  Open_Dirs (Handle).Serving_Slot := Hit;
               elsif Open_Dirs (Handle).Qid_Path /= 0 then
                  declare
                     Fill : constant Cache_Slot_Index := Pick_Fill_Slot;
                  begin
                     if Fill /= 0 then
                        Dir_Cache_Seq := Dir_Cache_Seq + 1;
                        Dir_Cache (Fill).Valid       := True;
                        Dir_Cache (Fill).Complete    := False;
                        Dir_Cache (Fill).Qid_Path    := Open_Dirs (Handle).Qid_Path;
                        Dir_Cache (Fill).Qid_Version := Open_Dirs (Handle).Qid_Version;
                        Dir_Cache (Fill).Mtime_Sec   := Open_Dirs (Handle).Mtime_Sec;
                        Dir_Cache (Fill).Used_Bytes  := 0;
                        Dir_Cache (Fill).Entry_Count := 0;
                        Dir_Cache (Fill).Use_Seq     := Dir_Cache_Seq;
                        Open_Dirs (Handle).Filling_Slot       := Fill;
                        Open_Dirs (Handle).Fill_Expect_Cookie := 0;
                     end if;
                  end;
               end if;
            end;
         end if;

         if Open_Dirs (Handle).Serving_Slot /= 0 then
            Read_From_Cache_Slot
              (Open_Dirs (Handle).Serving_Slot, Cookie, Batch, Count, At_End, Next_Cookie);
            Status := FS.REPLY_OK;
            return;
         end if;
      end if;

      --  2. Leftover prefetch slice from the previous virtio-9p Op_Readdir batch.
      if Prefetch_Handle = Handle and then Prefetch_Want_Stat = Want_Stat
        and then Prefetch_Count > 0 and then Cookie /= 0
      then
         for Idx in 1 .. Prefetch_Count loop
            if Prefetch_Batch (Idx).Next_Cookie = Cookie then
               if Idx < Prefetch_Count then
                  Count := Prefetch_Count - Idx;
                  for K in 1 .. Count loop
                     Batch (K) := Prefetch_Batch (Idx + K);
                  end loop;
                  At_End      := Prefetch_At_End;
                  Next_Cookie := Prefetch_Next_Cookie;
                  Status      := FS.REPLY_OK;
                  return;
               elsif Prefetch_At_End then
                  Count       := 0;
                  At_End      := True;
                  Next_Cookie := Cookie;
                  Status      := FS.REPLY_OK;
                  return;
               end if;
               exit;
            end if;
         end loop;
      end if;

      ML.Call_Lending
        (Target   => Host_Endpoint,
         Item     => Loan,
         Writable => True,
         Request  => Req,
         Reply    => Rep,
         OK       => OK);
      if not OK then
         return;
      end if;
      Status := Rep.tag.label;
      if Status /= FS.REPLY_OK or else Rep.tag.length < 3 then
         if Status = FS.REPLY_OK then
            Status := FS.REPLY_IO_ERROR;
         end if;
         return;
      end if;
      Count := Natural (Unsigned_64'Min (Rep.words (0), Unsigned_64 (HSP.Max_Dir_Batch)));
      At_End := Rep.words (1) /= 0;
      Next_Cookie := Rep.words (2);
      if Count > 0 then
         declare
            Src : HSP.Dir_Entry_Batch with Import, Address => Loan.Base;
         begin
            for I in 1 .. Count loop
               Batch (I) := Src (I);
               Prefetch_Batch (I) := Src (I);
            end loop;
         end;
         Prefetch_Handle      := Handle;
         Prefetch_Want_Stat   := Want_Stat;
         Prefetch_Count       := Count;
         Prefetch_At_End      := At_End;
         Prefetch_Next_Cookie := Next_Cookie;
      else
         Prefetch_Handle := HSP.No_Remote_Handle;
         Prefetch_Count  := 0;
      end if;

      --  3. Accumulate monotonic names-only scan into the coherent cache slot.
      if not Want_Stat and then Open_Dirs (Handle).Filling_Slot /= 0 then
         declare
            S       : constant Active_Cache_Slot := Open_Dirs (Handle).Filling_Slot;
            App_OK  : Boolean := True;
         begin
            if Cookie = Open_Dirs (Handle).Fill_Expect_Cookie then
               if Count > 0 then
                  Append_To_Cache_Slot (S, Batch, Count, App_OK);
               end if;
               if not App_OK then
                  Dir_Cache (S).Valid := False;
                  Open_Dirs (Handle).Filling_Slot := 0;
               else
                  Open_Dirs (Handle).Fill_Expect_Cookie := Next_Cookie;
                  if At_End then
                     Dir_Cache (S).Complete := True;
                     Open_Dirs (Handle).Filling_Slot := 0;
                  end if;
               end if;
            else
               Dir_Cache (S).Valid := False;
               Open_Dirs (Handle).Filling_Slot := 0;
            end if;
         end;
      end if;
   end Readdir;

   procedure Mkdir
     (Rel_Path : String;
      Mode     : Unsigned_32;
      Status   : out Unsigned_32)
   is
      Req : constant Message :=
        (tag => (label => HSP.Op_Mkdir, length => 2, protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0,
         words => [0 => Unsigned_64 (Rel_Path'Length), 1 => Unsigned_64 (Mode), others => 0],
         senderDomain => <>);
      Rep : Message;
      OK  : Boolean;
   begin
      if not Ensure_Mounted or else not Ensure_Loan then
         Status := FS.REPLY_VOLUME_UNAVAILABLE;
         return;
      end if;
      if Cached_RO then
         Status := FS.REPLY_READ_ONLY;
         return;
      end if;
      if Rel_Path'Length = 0 or else Rel_Path'Length > HSP.Max_Path_Bytes then
         Status := FS.REPLY_OUT_OF_RANGE;
         return;
      end if;
      declare
         Dst : String (1 .. Rel_Path'Length) with Import, Address => Loan.Base;
      begin
         Dst := Rel_Path;
      end;
      ML.Call_Lending
        (Target   => Host_Endpoint,
         Item     => Loan,
         Writable => False,
         Request  => Req,
         Reply    => Rep,
         OK       => OK);
      Status := (if OK then Rep.tag.label else FS.REPLY_IO_ERROR);
      if Status = FS.REPLY_OK then
         Invalidate_Dir_Cache;
      end if;
   end Mkdir;

   procedure Unlink
     (Rel_Path : String;
      Is_Dir   : Boolean;
      Status   : out Unsigned_32)
   is
      Req : constant Message :=
        (tag => (label => HSP.Op_Unlink, length => 2, protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0,
         words => [0 => Unsigned_64 (Rel_Path'Length),
                   1 => (if Is_Dir then 1 else 0),
                   others => 0],
         senderDomain => <>);
      Rep : Message;
      OK  : Boolean;
   begin
      if not Ensure_Mounted or else not Ensure_Loan then
         Status := FS.REPLY_VOLUME_UNAVAILABLE;
         return;
      end if;
      if Cached_RO then
         Status := FS.REPLY_READ_ONLY;
         return;
      end if;
      if Rel_Path'Length = 0 or else Rel_Path'Length > HSP.Max_Path_Bytes then
         Status := FS.REPLY_OUT_OF_RANGE;
         return;
      end if;
      declare
         Dst : String (1 .. Rel_Path'Length) with Import, Address => Loan.Base;
      begin
         Dst := Rel_Path;
      end;
      ML.Call_Lending
        (Target   => Host_Endpoint,
         Item     => Loan,
         Writable => False,
         Request  => Req,
         Reply    => Rep,
         OK       => OK);
      Status := (if OK then Rep.tag.label else FS.REPLY_IO_ERROR);
      if Status = FS.REPLY_OK then
         Invalidate_Dir_Cache;
      end if;
   end Unlink;

   procedure Rename
     (Old_Path : String;
      New_Path : String;
      Status   : out Unsigned_32)
   is
      Req : constant Message :=
        (tag => (label => HSP.Op_Rename, length => 2, protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0,
         words => [0 => Unsigned_64 (Old_Path'Length),
                   1 => Unsigned_64 (New_Path'Length),
                   others => 0],
         senderDomain => <>);
      Rep : Message;
      OK  : Boolean;
   begin
      if not Ensure_Mounted or else not Ensure_Loan then
         Status := FS.REPLY_VOLUME_UNAVAILABLE;
         return;
      end if;
      if Cached_RO then
         Status := FS.REPLY_READ_ONLY;
         return;
      end if;
      if Old_Path'Length = 0 or else New_Path'Length = 0
        or else Old_Path'Length > HSP.Max_Path_Bytes
        or else New_Path'Length > HSP.Max_Path_Bytes
      then
         Status := FS.REPLY_OUT_OF_RANGE;
         return;
      end if;
      declare
         Dst_Old : String (1 .. Old_Path'Length) with Import, Address => Loan.Base;
         Dst_New : String (1 .. New_Path'Length)
           with Import, Address => Loan.Base + Storage_Offset (Old_Path'Length);
      begin
         Dst_Old := Old_Path;
         Dst_New := New_Path;
      end;
      ML.Call_Lending
        (Target   => Host_Endpoint,
         Item     => Loan,
         Writable => False,
         Request  => Req,
         Reply    => Rep,
         OK       => OK);
      Status := (if OK then Rep.tag.label else FS.REPLY_IO_ERROR);
      if Status = FS.REPLY_OK then
         Invalidate_Dir_Cache;
      end if;
   end Rename;

end NineP_Host;
