------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Userspace VirtIO-9P (9P2000.L) host folder sharing driver (@vmhost).
--
--  @description
--  Drives QEMU/KVM/UTM virtio-9p-pci (1AF4:1009 transitional / 1AF4:1049
--  modern) over VirtIO 1.0+ modern PCI transport. Negotiates 9P2000.L with
--  128 KiB msize, reads the device's mount_tag, attaches root fid 0, and
--  serves CuBit.Host_Share_Protocol IPC requests from filesystem.svc.
--
--  Security boundaries:
--  - Read-only by default unless Flag_Read_Write is explicitly granted by
--    devmgr in Configure.
--  - Rejects symlinks, sockets, FIFOs, and device nodes; never traverses
--    symlinks during path walks.
--  - Uses SPARK-verified CuBit.NineP_Codec and CuBit.Virtio_Split_Queue.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System; use System;
with System.Storage_Elements; use System.Storage_Elements;

with CuBit.Barriers;
with CuBit.Device_Interrupts;
with CuBit.Filesystems;
with CuBit.Foundation;
with CuBit.Foundation.Driver;
with CuBit.Foundation.Lifecycle;
with CuBit.Foundation.Runtime;
with CuBit.Handles;
with CuBit.Handles.Memory_Objects;
with CuBit.Host_Share_Protocol;
with CuBit.Launch_Configurations;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Monotonic;
with CuBit.NineP_Codec;
with CuBit.String;
with CuBit.Virtio_9P_Control;
with CuBit.Virtio_Modern;
with CuBit.Virtio_Split_Queue;
with CuBit.Virtio_Types;
with CuBit.Waits;
with Launch_Configuration;
with Startup;

procedure main is
   use ASCII;
   package F    renames CuBit.Foundation;
   package LC   renames CuBit.Foundation.Lifecycle;
   package RT   renames CuBit.Foundation.Runtime;
   package VT   renames CuBit.Virtio_Types;
   package VM   renames CuBit.Virtio_Modern;
   package VQ   renames CuBit.Virtio_Split_Queue;
   package NP   renames CuBit.NineP_Codec;
   package HSP  renames CuBit.Host_Share_Protocol;
   package FS   renames CuBit.Filesystems;
   package ML   renames CuBit.Memory_Loans;
   package MO   renames CuBit.Handles.Memory_Objects;
   package Ctrl renames CuBit.Virtio_9P_Control;

   use type NP.Fid_ID, NP.Tag_ID, NP.POSIX_Errno, NP.Open_Flags,
            NP.Codec_Status;
   use type HSP.Remote_Handle_ID, HSP.Open_Mode, HSP.Object_Kind;

   --  VirtIO-9P device feature bit 0: mount_tag present in device config.
   F_MOUNT_TAG : constant VT.Feature_Bits := 1;

   REQUEST_QUEUE  : constant VT.Queue_Index := 0;
   MSIX_ENTRY     : constant VT.MSIX_Vector := 0;
   QUEUE_CAPACITY : constant VT.Ring_Capacity := 16;
   subtype Ring_Slot_Index is Natural range 0 .. QUEUE_CAPACITY - 1;

   --  DMA memory layout inside the 512 KiB (order 7) region at DMA_BASE.
   DMA_BASE   : constant System.Address := To_Address (16#0000_7000_0000_0000#);
   DESC_OFF   : constant Storage_Offset := 16#00000#;
   AVAIL_OFF  : constant Storage_Offset := 16#00400#;
   USED_OFF   : constant Storage_Offset := 16#00800#;
   TX_OFF     : constant Storage_Offset := 16#01000#;
   RX_OFF     : constant Storage_Offset := 16#21000#;

   pragma Compile_Time_Error
     (Natural (RX_OFF) + NP.Max_Message_Bytes > Ctrl.DMA_Bytes,
      "virtio-9p DMA layout exceeds allocated DMA region");

   type Desc_Array  is array (Ring_Slot_Index) of VT.Vring_Desc;
   type Avail_Array is array (Ring_Slot_Index) of Unsigned_16;
   type Vring_Avail is record
      Flags : Unsigned_16;
      Idx   : Unsigned_16;
      Ring  : Avail_Array;
   end record with Volatile;
   for Vring_Avail use record
      Flags at 0 range 0 .. 15;
      Idx   at 2 range 0 .. 15;
      Ring  at 4 range 0 .. QUEUE_CAPACITY * 16 - 1;
   end record;

   type Used_Array is array (Ring_Slot_Index) of VT.Used_Elem;
   type Vring_Used is record
      Flags : Unsigned_16;
      Idx   : Unsigned_16;
      Ring  : Used_Array;
   end record with Volatile;
   for Vring_Used use record
      Flags at 0 range 0 .. 15;
      Idx   at 2 range 0 .. 15;
      Ring  at 4 range 0 .. QUEUE_CAPACITY * 64 - 1;
   end record;

   Descs : Desc_Array  with Import, Volatile, Address => DMA_BASE + DESC_OFF;
   Avail : Vring_Avail with Import, Address => DMA_BASE + AVAIL_OFF;
   Used  : Vring_Used  with Import, Address => DMA_BASE + USED_OFF;

   TX_Buf : NP.Byte_Array (0 .. NP.Max_Message_Bytes - 1)
     with Import, Address => DMA_BASE + TX_OFF;
   RX_Buf : NP.Byte_Array (0 .. NP.Max_Message_Bytes - 1)
     with Import, Address => DMA_BASE + RX_OFF;

   Transport       : VM.Transport;
   Transport_Bound : Boolean := False;
   Attached_Root   : Boolean := False;
   Tracker         : VQ.Queue_Tracker;
   Queue_Size      : VT.Ring_Capacity := QUEUE_CAPACITY;
   DMA_Phys        : Unsigned_64 := 0;
   Has_IRQ         : Boolean := False;
   Faulted         : Boolean := False;

   Read_Only    : Boolean := True;
   Msize        : Natural range NP.Min_Msize .. NP.Max_Message_Bytes := NP.Max_Message_Bytes;
   Next_Tag     : NP.Tag_ID := 1;

   --  Mount tag read from VirtIO-9P device config.
   Tag_Bytes    : HSP.Tag_Array := [others => 0];
   Tag_Length   : Natural range 0 .. HSP.Max_Tag_Bytes := 0;

   --  Reserved 9P fids:
   --    0         : attached root directory
   --    1 .. 255  : open client handles (Remote_Handle_ID)
   --    256, 257  : internal scratch fids (always clunked before IPC reply)
   --    513..767  : unopened companion walk-fids for open directories (512 + H)
   Root_Fid      : constant NP.Fid_ID := 0;
   Scratch_Fid1  : constant NP.Fid_ID := 256;
   Scratch_Fid2  : constant NP.Fid_ID := 257;
   Walk_Fid_Base : constant NP.Fid_ID := 512;

   type Handle_Slot is record
      Active       : Boolean         := False;
      Kind         : HSP.Object_Kind := HSP.Kind_Other;
      Writable     : Boolean         := False;
      Has_Walk_Fid : Boolean         := False;
   end record;
   Handles : array (HSP.Remote_Handle_ID range 1 .. HSP.Max_Remote_Handles) of Handle_Slot;

   --  POSIX S_IFMT constants.
   S_IFMT  : constant Unsigned_32 := 16#F000#;
   S_IFREG : constant Unsigned_32 := 16#8000#;
   S_IFDIR : constant Unsigned_32 := 16#4000#;

   --  Linux errno values returned by QEMU 9P2000.L server.
   EPERM     : constant NP.POSIX_Errno := 1;
   ENOENT    : constant NP.POSIX_Errno := 2;
   EACCES    : constant NP.POSIX_Errno := 13;
   EEXIST    : constant NP.POSIX_Errno := 17;
   ENOTDIR   : constant NP.POSIX_Errno := 20;
   EISDIR    : constant NP.POSIX_Errno := 21;
   ENOSPC    : constant NP.POSIX_Errno := 28;
   EROFS     : constant NP.POSIX_Errno := 30;
   ENOTEMPTY : constant NP.POSIX_Errno := 39;

   procedure Print_Dec (Value : Unsigned_64) is
      Text : constant String := Value'Image;
   begin
      debugPrint (Text (Text'First + 1 .. Text'Last));
   end Print_Dec;

   function Next_Request_Tag return NP.Tag_ID is
      T : constant NP.Tag_ID := Next_Tag;
   begin
      Next_Tag := (if Next_Tag = NP.No_Tag - 1 then 1 else Next_Tag + 1);
      return T;
   end Next_Request_Tag;

   function Errno_To_Reply (E : NP.POSIX_Errno) return Unsigned_32 is
   begin
      if E = ENOENT then
         return FS.REPLY_NOT_FOUND;
      elsif E = EACCES or else E = EPERM then
         return FS.REPLY_ACCESS_DENIED;
      elsif E = EEXIST then
         return FS.REPLY_ALREADY_EXISTS;
      elsif E = ENOTDIR or else E = EISDIR then
         return FS.REPLY_WRONG_OBJECT_TYPE;
      elsif E = ENOSPC then
         return FS.REPLY_NO_SPACE;
      elsif E = EROFS then
         return FS.REPLY_READ_ONLY;
      elsif E = ENOTEMPTY then
         return FS.REPLY_NOT_EMPTY;
      else
         return FS.REPLY_IO_ERROR;
      end if;
   end Errno_To_Reply;

   function Status_To_Reply (CS : NP.Codec_Status; Errno : NP.POSIX_Errno) return Unsigned_32 is
   begin
      if CS = NP.OK then
         return FS.REPLY_OK;
      elsif CS = NP.Remote_Error then
         return Errno_To_Reply (Errno);
      elsif CS = NP.Invalid_Name then
         return FS.REPLY_ERR;
      else
         return FS.REPLY_IO_ERROR;
      end if;
   end Status_To_Reply;

   function Mode_To_Kind (Mode : NP.File_Mode) return HSP.Object_Kind is
      Fmt : constant Unsigned_32 := Unsigned_32 (Mode) and S_IFMT;
   begin
      if Fmt = S_IFREG then
         return HSP.Kind_File;
      elsif Fmt = S_IFDIR then
         return HSP.Kind_Directory;
      else
         return HSP.Kind_Other;
      end if;
   end Mode_To_Kind;

   ---------------------------------------------------------------------------
   --  Synchronous 9P RPC over virtqueue 0 (2-descriptor chain: TX -> RX)
   ---------------------------------------------------------------------------
   procedure Transact
     (Req_Len  : Natural;
      Resp_Len : out Natural;
      OK       : out Boolean)
   is
      D_Tx, D_Rx : VT.Desc_Index;
      Slot       : VT.Desc_Index;
      Got_Tx, Got_Rx, Submitted, Took, Valid_Idx : Boolean;
      Pending    : Natural;
      Used_Entry : VT.Used_Elem;
      Deadline   : constant Unsigned_64 := CuBit.Monotonic.Milliseconds + 5_000;
      Ignore_U64 : Unsigned_64;
   begin
      Resp_Len := 0;
      OK := False;
      if Faulted or else Req_Len < NP.Header_Bytes or else Req_Len > Msize then
         return;
      end if;

      VQ.Alloc_Desc (Tracker, D_Tx, Got_Tx);
      VQ.Alloc_Desc (Tracker, D_Rx, Got_Rx);
      if not Got_Tx or else not Got_Rx then
         if Got_Tx then
            VQ.Free_Desc (Tracker, D_Tx, Took);
         end if;
         if Got_Rx then
            VQ.Free_Desc (Tracker, D_Rx, Took);
         end if;
         return;
      end if;

      Descs (Ring_Slot_Index (D_Tx)) :=
        (Addr  => DMA_Phys + Unsigned_64 (TX_OFF),
         Len   => Unsigned_32 (Req_Len),
         Flags => VT.Desc_F_Next,
         Next  => Unsigned_16 (D_Rx));
      Descs (Ring_Slot_Index (D_Rx)) :=
        (Addr  => DMA_Phys + Unsigned_64 (RX_OFF),
         Len   => Unsigned_32 (Msize),
         Flags => VT.Desc_F_Write,
         Next  => 0);

      VQ.Note_Submit (Tracker, Slot, Submitted);
      if not Submitted then
         VQ.Free_Desc (Tracker, D_Tx, Took);
         VQ.Free_Desc (Tracker, D_Rx, Took);
         return;
      end if;

      Avail.Ring (Ring_Slot_Index (Slot)) := Unsigned_16 (D_Tx);
      CuBit.Barriers.Full_Barrier;
      Avail.Idx := Tracker.Avail_Idx;
      CuBit.Barriers.Full_Barrier;
      VM.Notify (Transport, REQUEST_QUEUE);

      loop
         CuBit.Barriers.Full_Barrier;
         VQ.Check_Used (Tracker, Used.Idx, Pending, Valid_Idx);
         if not Valid_Idx then
            debugPrint ("virtio-9p: invalid used index; faulting device" & LF);
            VM.Fail (Transport);
            Faulted := True;
            return;
         end if;
         exit when Pending > 0;
         if CuBit.Monotonic.Milliseconds >= Deadline then
            debugPrint ("virtio-9p: RPC timeout" & LF);
            VM.Fail (Transport);
            Faulted := True;
            return;
         end if;
         if Wait_For_Activity_Until (CuBit.Monotonic.Milliseconds + 2) = Unavailable then
            Ignore_U64 := CuBit.Waits.Sleep_For (1);
         end if;
      end loop;

      VQ.Take_Used (Tracker, Slot, Took);
      Used_Entry := Used.Ring (Ring_Slot_Index (Slot));
      VQ.Free_Desc (Tracker, D_Tx, Took);
      VQ.Free_Desc (Tracker, D_Rx, Took);

      if not VQ.Valid_Used_Id (Tracker, Used_Entry.Id)
        or else Used_Entry.Id /= Unsigned_32 (D_Tx)
        or else Used_Entry.Len < NP.Header_Bytes
        or else Used_Entry.Len > Unsigned_32 (Msize)
      then
         debugPrint ("virtio-9p: malformed used entry" & LF);
         return;
      end if;

      Resp_Len := Natural (Used_Entry.Len);
      OK := True;
   end Transact;

   ---------------------------------------------------------------------------
   --  9P2000.L primitive wrappers
   ---------------------------------------------------------------------------
   procedure Clunk (Fid : NP.Fid_ID) is
      Tag      : constant NP.Tag_ID := Next_Request_Tag;
      Req_Len  : Natural;
      Resp_Len : Natural;
      CS       : NP.Codec_Status;
      Errno    : NP.POSIX_Errno;
      OK       : Boolean;
   begin
      if Faulted then
         return;
      end if;
      NP.Encode_Tclunk (TX_Buf, Tag, Fid, Req_Len, CS);
      if CS = NP.OK then
         Transact (Req_Len, Resp_Len, OK);
         if OK then
            NP.Decode_Rclunk (RX_Buf, Resp_Len, Tag, Errno, CS);
         end if;
      end if;
   end Clunk;

   procedure Getattr
     (Fid    : NP.Fid_ID;
      Attr   : out NP.Attr_Info;
      Status : out Unsigned_32)
   is
      Tag      : constant NP.Tag_ID := Next_Request_Tag;
      Req_Len  : Natural;
      Resp_Len : Natural;
      CS       : NP.Codec_Status;
      Errno    : NP.POSIX_Errno;
      OK       : Boolean;
   begin
      Attr := (others => <>);
      Status := FS.REPLY_IO_ERROR;
      NP.Encode_Tgetattr (TX_Buf, Tag, Fid, NP.Getattr_Basic, Req_Len, CS);
      if CS /= NP.OK then
         return;
      end if;
      Transact (Req_Len, Resp_Len, OK);
      if not OK then
         return;
      end if;
      NP.Decode_Rgetattr (RX_Buf, Resp_Len, Tag, Attr, Errno, CS);
      Status := Status_To_Reply (CS, Errno);
   end Getattr;

   function Attr_To_Stat (A : NP.Attr_Info) return HSP.Stat_Record is
   begin
      return
        (Kind        => HSP.Object_Kind'Enum_Rep (Mode_To_Kind (A.Mode)),
         Mode        => Unsigned_32 (A.Mode),
         Nlink       => Unsigned_32 (Unsigned_64'Min (A.Nlink, Unsigned_64 (Unsigned_32'Last))),
         Uid         => A.UID,
         Gid         => A.GID,
         Reserved    => 0,
         Size_Bytes  => A.Size,
         Qid_Path    => A.Item_Qid.Path,
         Qid_Version => A.Item_Qid.Version,
         Reserved2   => 0,
         Mtime_Sec   => A.Mtime_Sec,
         Ctime_Sec   => A.Mtime_Sec,
         Atime_Sec   => A.Mtime_Sec);
   end Attr_To_Stat;

   --  Walk relative path (empty = clone Root_Fid) to Target_Fid one validated
   --  component at a time. Rejects '.', '..', control characters, and symlinks.
   procedure Walk_Path
     (Rel_Path   : String;
      Target_Fid : NP.Fid_ID;
      Status     : out Unsigned_32)
   is
      Pos       : Natural := Rel_Path'First;
      Start     : Natural;
      Cur_Base  : NP.Fid_ID := Root_Fid;
      Has_Fid   : Boolean := False;
      Tag       : NP.Tag_ID;
      Req_Len   : Natural;
      Resp_Len  : Natural;
      Count     : Natural;
      Last_Qid  : NP.Qid;
      Errno     : NP.POSIX_Errno;
      CS        : NP.Codec_Status;
      OK        : Boolean;
   begin
      Status := FS.REPLY_OK;

      while Pos <= Rel_Path'Last and then Rel_Path (Pos) = '/' loop
         Pos := Pos + 1;
      end loop;

      if Pos > Rel_Path'Last then
         Tag := Next_Request_Tag;
         NP.Encode_Twalk_Clone (TX_Buf, Tag, Root_Fid, Target_Fid, Req_Len, CS);
         if CS /= NP.OK then
            Status := FS.REPLY_ERR;
            return;
         end if;
         Transact (Req_Len, Resp_Len, OK);
         if not OK then
            Status := FS.REPLY_IO_ERROR;
            return;
         end if;
         NP.Decode_Rwalk (RX_Buf, Resp_Len, Tag, Count, Last_Qid, Errno, CS);
         Status := Status_To_Reply (CS, Errno);
         return;
      end if;

      while Pos <= Rel_Path'Last loop
         Start := Pos;
         while Pos <= Rel_Path'Last and then Rel_Path (Pos) /= '/' loop
            Pos := Pos + 1;
         end loop;
         declare
            Comp : constant String := Rel_Path (Start .. Pos - 1);
         begin
            if not NP.Valid_Component (Comp) then
               if Has_Fid then
                  Clunk (Target_Fid);
               end if;
               Status := FS.REPLY_ERR;
               return;
            end if;
            Tag := Next_Request_Tag;
            NP.Encode_Twalk_Step (TX_Buf, Tag, Cur_Base, Target_Fid, Comp, Req_Len, CS);
            if CS /= NP.OK then
               if Has_Fid then
                  Clunk (Target_Fid);
               end if;
               Status := FS.REPLY_ERR;
               return;
            end if;
            Transact (Req_Len, Resp_Len, OK);
            if not OK then
               if Has_Fid then
                  Clunk (Target_Fid);
               end if;
               Status := FS.REPLY_IO_ERROR;
               return;
            end if;
            NP.Decode_Rwalk (RX_Buf, Resp_Len, Tag, Count, Last_Qid, Errno, CS);
            if CS /= NP.OK then
               if Has_Fid then
                  Clunk (Target_Fid);
               end if;
               Status := Status_To_Reply (CS, Errno);
               return;
            end if;
            if Count /= 1 then
               if Has_Fid then
                  Clunk (Target_Fid);
               end if;
               Status := FS.REPLY_NOT_FOUND;
               return;
            end if;
            if (Last_Qid.Kind and NP.Qid_Symlink) /= 0 then
               Clunk (Target_Fid);
               Status := FS.REPLY_WRONG_OBJECT_TYPE;
               return;
            end if;
            Cur_Base := Target_Fid;
            Has_Fid := True;
         end;

         while Pos <= Rel_Path'Last and then Rel_Path (Pos) = '/' loop
            Pos := Pos + 1;
         end loop;
      end loop;
   end Walk_Path;

   procedure Split_Parent_Leaf
     (Rel_Path   : String;
      Parent_End : out Natural;
      Leaf_Start : out Natural;
      Leaf_End   : out Natural;
      OK         : out Boolean)
   is
      First : Natural := Rel_Path'First;
      Last  : Natural := Rel_Path'Last;
   begin
      Parent_End := 0;
      Leaf_Start := 1;
      Leaf_End := 0;
      OK := False;

      while First <= Last and then Rel_Path (First) = '/' loop
         First := First + 1;
      end loop;
      while Last >= First and then Rel_Path (Last) = '/' loop
         Last := Last - 1;
      end loop;
      if First > Last then
         return;
      end if;

      for I in reverse First .. Last loop
         if Rel_Path (I) = '/' then
            Parent_End := I - 1;
            Leaf_Start := I + 1;
            Leaf_End := Last;
            OK := Leaf_Start <= Leaf_End
              and then NP.Valid_Component (Rel_Path (Leaf_Start .. Leaf_End));
            return;
         end if;
      end loop;

      Parent_End := 0;
      Leaf_Start := First;
      Leaf_End := Last;
      OK := NP.Valid_Component (Rel_Path (Leaf_Start .. Leaf_End));
   end Split_Parent_Leaf;

   procedure Alloc_Handle (H : out HSP.Remote_Handle_ID; OK : out Boolean) is
   begin
      H := HSP.No_Remote_Handle;
      OK := False;
      for I in Handles'Range loop
         if not Handles (I).Active then
            H := I;
            OK := True;
            return;
         end if;
      end loop;
   end Alloc_Handle;

   procedure Reply_Simple
     (To    : Process_ID;
      Label : Unsigned_32;
      W0    : Unsigned_64 := 0;
      W1    : Unsigned_64 := 0;
      W2    : Unsigned_64 := 0;
      Len   : Unsigned_8  := 1)
   is
      Ignore : Unsigned_64;
   begin
      Ignore := reply (To,
        (tag => (label => Label, length => Len, protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0, words => [0 => W0, 1 => W1, 2 => W2, others => 0],
         senderDomain => <>));
   end Reply_Simple;

   ---------------------------------------------------------------------------
   --  IPC request handlers
   ---------------------------------------------------------------------------
   procedure Handle_Info (Sender : Process_ID) is
      Mem      : MO.Memory;
      Base     : System.Address;
      Mapped   : Unsigned_64;
      OK       : Boolean;
      Tag      : constant NP.Tag_ID := Next_Request_Tag;
      Req_Len  : Natural;
      Resp_Len : Natural;
      CS       : NP.Codec_Status;
      Errno    : NP.POSIX_Errno;
      FS_Info  : NP.Statfs_Info;
      Info     : HSP.Share_Info_Record;
      Blk      : Unsigned_32 := 4096;
   begin
      ML.Map_Offered (Sender, HSP.Share_Info_Bytes, True, Mem, Base, Mapped, OK);
      if not OK then
         Reply_Simple (Sender, FS.REPLY_ERR, Len => 0);
         return;
      end if;

      Info.Flags := (if Read_Only then HSP.Flag_Read_Only else 0);
      Info.Tag_Length := Unsigned_32 (Tag_Length);
      Info.Tag_Bytes := Tag_Bytes;

      NP.Encode_Tstatfs (TX_Buf, Tag, Root_Fid, Req_Len, CS);
      if CS = NP.OK then
         Transact (Req_Len, Resp_Len, OK);
         if OK then
            NP.Decode_Rstatfs (RX_Buf, Resp_Len, Tag, FS_Info, Errno, CS);
            if CS = NP.OK then
               if FS_Info.Block_Size >= 512 and then FS_Info.Block_Size <= 65_536
                 and then (FS_Info.Block_Size and (FS_Info.Block_Size - 1)) = 0
               then
                  Blk := FS_Info.Block_Size;
               end if;
               Info.Block_Size := Blk;
               Info.Total_Blocks := FS_Info.Blocks;
               Info.Free_Blocks :=
                 (if Read_Only then 0
                  else Unsigned_64'Min (FS_Info.Bavail, FS_Info.Blocks));
               Info.Total_Inodes := FS_Info.Files;
               Info.Free_Inodes :=
                 (if Read_Only then 0
                  else Unsigned_64'Min (FS_Info.Ffree, FS_Info.Files));
            end if;
         end if;
      end if;

      declare
         Dst : HSP.Share_Info_Record with Import, Address => Base;
      begin
         Dst := Info;
      end;
      ML.Close_Mapped (Mem);
      Reply_Simple (Sender, FS.REPLY_OK,
                    W0 => Unsigned_64 (Tag_Length),
                    W1 => Unsigned_64 (Info.Flags),
                    W2 => Unsigned_64 (Info.Block_Size),
                    Len => 3);
   end Handle_Info;

   procedure Handle_Open (Sender : Process_ID; Msg : Message) is
      Path_Len : constant Unsigned_64 := Msg.words (0);
      Mode_Raw : constant Unsigned_64 := Msg.words (1);
      C_Mode   : constant Unsigned_32 := Unsigned_32 (Msg.words (2) and 16#777#);
      Mode     : HSP.Open_Mode;
      Mem      : MO.Memory;
      Base     : System.Address;
      Mapped   : Unsigned_64;
      OK       : Boolean;
      Path_Buf : String (1 .. HSP.Max_Path_Bytes) := [others => ' '];
      H        : HSP.Remote_Handle_ID;
      Fid      : NP.Fid_ID;
      Status   : Unsigned_32;
      Attr     : NP.Attr_Info;
      Obj_Kind : HSP.Object_Kind;
      Tag      : NP.Tag_ID;
      Req_Len  : Natural;
      Resp_Len : Natural;
      CS       : NP.Codec_Status;
      Qid      : NP.Qid;
      Iounit   : Unsigned_32;
      Errno    : NP.POSIX_Errno;
   begin
      if Msg.tag.length < 2 or else Path_Len > HSP.Max_Path_Bytes then
         Reply_Simple (Sender, FS.REPLY_ERR, Len => 0);
         return;
      end if;
      case Mode_Raw is
         when 1 => Mode := HSP.Mode_Read_File;
         when 2 => Mode := HSP.Mode_Read_Dir;
         when 3 => Mode := HSP.Mode_Write_File;
         when 4 => Mode := HSP.Mode_Create_File;
         when 5 => Mode := HSP.Mode_Truncate_File;
         when others =>
            Reply_Simple (Sender, FS.REPLY_ERR, Len => 0);
            return;
      end case;

      if Read_Only and then Mode in HSP.Mode_Write_File | HSP.Mode_Create_File | HSP.Mode_Truncate_File then
         Reply_Simple (Sender, FS.REPLY_READ_ONLY, Len => 0);
         return;
      end if;

      ML.Map_Offered (Sender, Unsigned_64'Max (Path_Len, HSP.Stat_Record_Bytes),
                      True, Mem, Base, Mapped, OK);
      if not OK then
         Reply_Simple (Sender, FS.REPLY_ERR, Len => 0);
         return;
      end if;
      if Path_Len > 0 then
         declare
            Src : String (1 .. Natural (Path_Len)) with Import, Address => Base;
         begin
            Path_Buf (1 .. Natural (Path_Len)) := Src;
         end;
      end if;

      Alloc_Handle (H, OK);
      if not OK then
         ML.Close_Mapped (Mem);
         Reply_Simple (Sender, FS.REPLY_NO_SPACE, Len => 0);
         return;
      end if;
      Fid := NP.Fid_ID (H);

      if Mode = HSP.Mode_Create_File then
         declare
            P_End, L_Start, L_End : Natural;
            Split_OK : Boolean;
            Rel : String renames Path_Buf (1 .. Natural (Path_Len));
         begin
            Split_Parent_Leaf (Rel, P_End, L_Start, L_End, Split_OK);
            if not Split_OK then
               ML.Close_Mapped (Mem);
               Reply_Simple (Sender, FS.REPLY_ERR, Len => 0);
               return;
            end if;
            Walk_Path ((if P_End >= Rel'First then Rel (Rel'First .. P_End) else ""),
                       Fid, Status);
            if Status /= FS.REPLY_OK then
               ML.Close_Mapped (Mem);
               Reply_Simple (Sender, Status, Len => 0);
               return;
            end if;
            Tag := Next_Request_Tag;
            NP.Encode_Tlcreate
              (TX_Buf, Tag, Fid, Rel (L_Start .. L_End),
               NP.Dotl_Rdwr, NP.File_Mode (if C_Mode = 0 then 8#644# else C_Mode),
               0, Req_Len, CS);
            OK := CS = NP.OK;
            if OK then
               Transact (Req_Len, Resp_Len, OK);
            end if;
            if not OK then
               Clunk (Fid);
               ML.Close_Mapped (Mem);
               Reply_Simple (Sender, FS.REPLY_IO_ERROR, Len => 0);
               return;
            end if;
            NP.Decode_Rlcreate (RX_Buf, Resp_Len, Tag, Qid, Iounit, Errno, CS);
            if CS /= NP.OK then
               Clunk (Fid);
               ML.Close_Mapped (Mem);
               Reply_Simple (Sender, Status_To_Reply (CS, Errno), Len => 0);
               return;
            end if;
            Getattr (Fid, Attr, Status);
            if Status /= FS.REPLY_OK then
               Clunk (Fid);
               ML.Close_Mapped (Mem);
               Reply_Simple (Sender, Status, Len => 0);
               return;
            end if;
            Handles (H) :=
              (Active => True, Kind => HSP.Kind_File, Writable => True, Has_Walk_Fid => False);
         end;
      else
         Walk_Path (Path_Buf (1 .. Natural (Path_Len)), Fid, Status);
         if Status /= FS.REPLY_OK then
            ML.Close_Mapped (Mem);
            Reply_Simple (Sender, Status, Len => 0);
            return;
         end if;

         Getattr (Fid, Attr, Status);
         if Status /= FS.REPLY_OK then
            Clunk (Fid);
            ML.Close_Mapped (Mem);
            Reply_Simple (Sender, Status, Len => 0);
            return;
         end if;

         Obj_Kind := Mode_To_Kind (Attr.Mode);
         if (Mode = HSP.Mode_Read_Dir and then Obj_Kind /= HSP.Kind_Directory)
           or else (Mode /= HSP.Mode_Read_Dir and then Obj_Kind /= HSP.Kind_File)
         then
            Clunk (Fid);
            ML.Close_Mapped (Mem);
            Reply_Simple (Sender, FS.REPLY_WRONG_OBJECT_TYPE, Len => 0);
            return;
         end if;

         declare
            Flags : constant NP.Open_Flags :=
              (case Mode is
                  when HSP.Mode_Read_File     => NP.Dotl_Rdonly,
                  when HSP.Mode_Read_Dir      => NP.Dotl_Rdonly or NP.Dotl_Directory,
                  when HSP.Mode_Write_File | HSP.Mode_Truncate_File => NP.Dotl_Rdwr,
                  when HSP.Mode_Create_File   => NP.Dotl_Rdwr);
            Cloned_Walk : Boolean := False;
            Walk_Count  : Natural;
            Walk_Qid    : NP.Qid;
         begin
            --  For open directories, clone an unopened walk-fid before Tlopen
            --  so Handle_Readdir can stat child entries when metadata is requested.
            if Mode = HSP.Mode_Read_Dir then
               Tag := Next_Request_Tag;
               NP.Encode_Twalk_Clone (TX_Buf, Tag, Fid, Walk_Fid_Base + Fid, Req_Len, CS);
               if CS = NP.OK then
                  Transact (Req_Len, Resp_Len, OK);
                  if OK then
                     NP.Decode_Rwalk (RX_Buf, Resp_Len, Tag, Walk_Count, Walk_Qid, Errno, CS);
                     Cloned_Walk := CS = NP.OK;
                  end if;
               end if;
            end if;

            Tag := Next_Request_Tag;
            NP.Encode_Tlopen (TX_Buf, Tag, Fid, Flags, Req_Len, CS);
            OK := CS = NP.OK;
            if OK then
               Transact (Req_Len, Resp_Len, OK);
            end if;
            if not OK then
               if Cloned_Walk then
                  Clunk (Walk_Fid_Base + Fid);
               end if;
               Clunk (Fid);
               ML.Close_Mapped (Mem);
               Reply_Simple (Sender, FS.REPLY_IO_ERROR, Len => 0);
               return;
            end if;
            NP.Decode_Rlopen (RX_Buf, Resp_Len, Tag, Qid, Iounit, Errno, CS);
            if CS /= NP.OK then
               if Cloned_Walk then
                  Clunk (Walk_Fid_Base + Fid);
               end if;
               Clunk (Fid);
               ML.Close_Mapped (Mem);
               Reply_Simple (Sender, Status_To_Reply (CS, Errno), Len => 0);
               return;
            end if;

            if Mode = HSP.Mode_Truncate_File then
               Tag := Next_Request_Tag;
               NP.Encode_Tsetattr_Size (TX_Buf, Tag, Fid, 0, Req_Len, CS);
               if CS = NP.OK then
                  Transact (Req_Len, Resp_Len, OK);
                  if OK then
                     NP.Decode_Rsetattr (RX_Buf, Resp_Len, Tag, Errno, CS);
                     if CS = NP.OK then
                        Getattr (Fid, Attr, Status);
                     end if;
                  end if;
               end if;
            end if;

            Handles (H) :=
              (Active       => True,
               Kind         => Obj_Kind,
               Writable     => Mode in HSP.Mode_Write_File | HSP.Mode_Truncate_File,
               Has_Walk_Fid => Cloned_Walk);
         end;
      end if;

      declare
         Dst : HSP.Stat_Record with Import, Address => Base;
      begin
         Dst := Attr_To_Stat (Attr);
      end;
      ML.Close_Mapped (Mem);
      Reply_Simple (Sender, FS.REPLY_OK, W0 => Unsigned_64 (H), Len => 1);
   end Handle_Open;

   procedure Handle_Close (Sender : Process_ID; Msg : Message) is
      H_Raw : constant Unsigned_64 := Msg.words (0);
      H     : HSP.Remote_Handle_ID;
   begin
      if Msg.tag.length < 1 or else H_Raw < 1 or else H_Raw > HSP.Max_Remote_Handles then
         Reply_Simple (Sender, FS.REPLY_ERR, Len => 0);
         return;
      end if;
      H := HSP.Remote_Handle_ID (H_Raw);
      if Handles (H).Active then
         if Handles (H).Has_Walk_Fid then
            Clunk (Walk_Fid_Base + NP.Fid_ID (H));
         end if;
         Clunk (NP.Fid_ID (H));
         Handles (H) := (others => <>);
      end if;
      Reply_Simple (Sender, FS.REPLY_OK, Len => 0);
   end Handle_Close;

   procedure Handle_Read (Sender : Process_ID; Msg : Message) is
      H_Raw    : constant Unsigned_64 := Msg.words (0);
      Offset   : constant Unsigned_64 := Msg.words (1);
      Req_Cnt  : constant Unsigned_64 := Msg.words (2);
      H        : HSP.Remote_Handle_ID;
      Max_Data : constant Unsigned_64 :=
        Unsigned_64 (Natural'Min (HSP.Max_Transfer_Bytes, Msize - 16));
      Count    : Unsigned_32;
      Mem      : MO.Memory;
      Base     : System.Address;
      Mapped   : Unsigned_64;
      Tag      : constant NP.Tag_ID := Next_Request_Tag;
      Req_Len  : Natural;
      Resp_Len : Natural;
      Data_Off : Natural;
      Data_Len : Natural;
      Errno    : NP.POSIX_Errno;
      CS       : NP.Codec_Status;
      OK       : Boolean;
      Copied   : System.Address;
      pragma Unreferenced (Copied);
   begin
      if Msg.tag.length < 3 or else H_Raw < 1 or else H_Raw > HSP.Max_Remote_Handles then
         Reply_Simple (Sender, FS.REPLY_ERR, Len => 0);
         return;
      end if;
      H := HSP.Remote_Handle_ID (H_Raw);
      if not Handles (H).Active or else Handles (H).Kind /= HSP.Kind_File then
         Reply_Simple (Sender, FS.REPLY_WRONG_OBJECT_TYPE, Len => 0);
         return;
      end if;
      if Req_Cnt = 0 then
         Reply_Simple (Sender, FS.REPLY_OK, W0 => 0, Len => 1);
         return;
      end if;
      Count := Unsigned_32 (Unsigned_64'Min (Req_Cnt, Max_Data));

      ML.Map_Offered (Sender, Unsigned_64 (Count), True, Mem, Base, Mapped, OK);
      if not OK then
         Reply_Simple (Sender, FS.REPLY_ERR, Len => 0);
         return;
      end if;

      NP.Encode_Tread (TX_Buf, Tag, NP.Fid_ID (H), Offset, Count, Req_Len, CS);
      OK := CS = NP.OK;
      if OK then
         Transact (Req_Len, Resp_Len, OK);
      end if;
      if not OK then
         ML.Close_Mapped (Mem);
         Reply_Simple (Sender, FS.REPLY_IO_ERROR, Len => 0);
         return;
      end if;
      NP.Decode_Rread (RX_Buf, Resp_Len, Tag, Data_Off, Data_Len, Errno, CS);
      if CS /= NP.OK then
         ML.Close_Mapped (Mem);
         Reply_Simple (Sender, Status_To_Reply (CS, Errno), Len => 0);
         return;
      end if;
      if Data_Len > Natural (Count) then
         ML.Close_Mapped (Mem);
         Reply_Simple (Sender, FS.REPLY_IO_ERROR, Len => 0);
         return;
      end if;
      if Data_Len > 0 then
         Copied := CuBit.String.memcpy
           (Base, RX_Buf (Data_Off)'Address, Storage_Count (Data_Len));
      end if;
      ML.Close_Mapped (Mem);
      Reply_Simple (Sender, FS.REPLY_OK, W0 => Unsigned_64 (Data_Len), Len => 1);
   end Handle_Read;

   procedure Handle_Readdir (Sender : Process_ID; Msg : Message) is
      H_Raw        : constant Unsigned_64 := Msg.words (0);
      Start_Cookie : constant Unsigned_64 := Msg.words (1);
      Want_Stat    : constant Boolean := Msg.tag.length >= 3 and then Msg.words (2) /= 0;
      H            : HSP.Remote_Handle_ID;
      Mem          : MO.Memory;
      Base         : System.Address;
      Mapped       : Unsigned_64;
      OK           : Boolean;
      Tag          : NP.Tag_ID;
      Req_Len      : Natural;
      Resp_Len     : Natural;
      Data_Off     : Natural;
      Data_Len     : Natural;
      Errno        : NP.POSIX_Errno;
      CS           : NP.Codec_Status;
      Cookie       : Unsigned_64 := Start_Cookie;
      Count        : Natural := 0;
      At_End       : Boolean := False;
      Max_Chunk    : constant Unsigned_32 := Unsigned_32 (Natural'Min (65_536, Msize - 32));
   begin
      if Msg.tag.length < 2 or else H_Raw < 1 or else H_Raw > HSP.Max_Remote_Handles then
         Reply_Simple (Sender, FS.REPLY_ERR, Len => 0);
         return;
      end if;
      H := HSP.Remote_Handle_ID (H_Raw);
      if not Handles (H).Active or else Handles (H).Kind /= HSP.Kind_Directory then
         Reply_Simple (Sender, FS.REPLY_WRONG_OBJECT_TYPE, Len => 0);
         return;
      end if;

      ML.Map_Offered (Sender, HSP.Loan_Bytes, True, Mem, Base, Mapped, OK);
      if not OK then
         Reply_Simple (Sender, FS.REPLY_ERR, Len => 0);
         return;
      end if;

      declare
         Batch : HSP.Dir_Entry_Batch with Import, Address => Base;
         Pos   : Natural;
         End_P : Natural;
         Ent   : NP.Dir_Entry;
         Got   : Boolean;
      begin
         for Rounds in 1 .. 4 loop
            Tag := Next_Request_Tag;
            NP.Encode_Treaddir (TX_Buf, Tag, NP.Fid_ID (H), Cookie, Max_Chunk, Req_Len, CS);
            OK := CS = NP.OK;
            if OK then
               Transact (Req_Len, Resp_Len, OK);
            end if;
            if not OK then
               ML.Close_Mapped (Mem);
               Reply_Simple (Sender, FS.REPLY_IO_ERROR, Len => 0);
               return;
            end if;
            NP.Decode_Rreaddir (RX_Buf, Resp_Len, Tag, Data_Off, Data_Len, Errno, CS);
            if CS /= NP.OK then
               ML.Close_Mapped (Mem);
               Reply_Simple (Sender, Status_To_Reply (CS, Errno), Len => 0);
               return;
            end if;
            if Data_Len = 0 then
               At_End := True;
               exit;
            end if;

            Pos := Data_Off;
            End_P := Data_Off + Data_Len;
            while Pos < End_P and then Count < HSP.Max_Dir_Batch loop
               NP.Next_Dir_Entry (RX_Buf, Pos, End_P, Got, Ent, CS);
               exit when not Got or else CS /= NP.OK;
               Cookie := Ent.Next_Offset;

               declare
                  Name_Str : String renames Ent.Name (1 .. Ent.Name_Len);
               begin
                  if NP.Valid_Component (Name_Str) then
                     declare
                        Rec  : HSP.Dir_Entry_Record;
                        Kind : HSP.Object_Kind := HSP.Kind_Other;
                     begin
                        if Ent.D_Type = 8 then
                           Kind := HSP.Kind_File;
                        elsif Ent.D_Type = 4 then
                           Kind := HSP.Kind_Directory;
                        elsif Ent.D_Type = 0 then
                           if (Ent.Item_Qid.Kind and NP.Qid_Dir) /= 0 then
                              Kind := HSP.Kind_Directory;
                           elsif (Ent.Item_Qid.Kind and NP.Qid_Symlink) = 0 then
                              Kind := HSP.Kind_File;
                           end if;
                        end if;
                        if Kind in HSP.Kind_File | HSP.Kind_Directory then
                           Count := Count + 1;
                           Rec.Next_Cookie := Ent.Next_Offset;
                           Rec.Qid_Path    := Ent.Item_Qid.Path;
                           Rec.Kind        := Unsigned_8 (HSP.Object_Kind'Enum_Rep (Kind));
                           Rec.Name_Length := Unsigned_8 (Ent.Name_Len);
                           for K in 1 .. Ent.Name_Len loop
                              Rec.Name (K) := Unsigned_8 (Character'Pos (Name_Str (K)));
                           end loop;
                           Batch (Count) := Rec;
                        end if;
                     end;
                  end if;
               end;
            end loop;

            exit when Count > 0;
         end loop;

         --  When metadata is requested, stat each entry via our unopened walk-fid.
         if Want_Stat and then Handles (H).Has_Walk_Fid and then Count > 0 then
            declare
               Walk_Fid : constant NP.Fid_ID := Walk_Fid_Base + NP.Fid_ID (H);
               Nqids    : Natural;
               Step_Qid : NP.Qid;
               Attr     : NP.Attr_Info;
               St_Stat  : Unsigned_32;
            begin
               for I in 1 .. Count loop
                  declare
                     Nlen : constant Natural := Natural (Batch (I).Name_Length);
                     Name : String (1 .. Nlen);
                  begin
                     if Nlen in 1 .. NP.Max_Name_Bytes then
                        for K in 1 .. Nlen loop
                           Name (K) := Character'Val (Batch (I).Name (K));
                        end loop;
                        Tag := Next_Request_Tag;
                        NP.Encode_Twalk_Step (TX_Buf, Tag, Walk_Fid, Scratch_Fid1, Name, Req_Len, CS);
                        if CS = NP.OK then
                           Transact (Req_Len, Resp_Len, OK);
                           if OK then
                              NP.Decode_Rwalk (RX_Buf, Resp_Len, Tag, Nqids, Step_Qid, Errno, CS);
                              if CS = NP.OK and then Nqids = 1 then
                                 Getattr (Scratch_Fid1, Attr, St_Stat);
                                 Clunk (Scratch_Fid1);
                                 if St_Stat = FS.REPLY_OK then
                                    Batch (I).Size_Bytes := Attr.Size;
                                    Batch (I).Mtime_Sec  := Attr.Mtime_Sec;
                                    Batch (I).Ctime_Sec  := Attr.Mtime_Sec;
                                    Batch (I).Atime_Sec  := Attr.Mtime_Sec;
                                    Batch (I).Mode       := Unsigned_32 (Attr.Mode);
                                    Batch (I).Nlink      := Unsigned_32
                                      (Unsigned_64'Min (Attr.Nlink, Unsigned_64 (Unsigned_32'Last)));
                                    Batch (I).Uid        := Attr.UID;
                                    Batch (I).Gid        := Attr.GID;
                                    Batch (I).Has_Stat   := 1;
                                 end if;
                              end if;
                           end if;
                        end if;
                     end if;
                  end;
               end loop;
            end;
         end if;
      end;

      ML.Close_Mapped (Mem);
      Reply_Simple (Sender, FS.REPLY_OK,
                    W0 => Unsigned_64 (Count),
                    W1 => (if At_End then 1 else 0),
                    W2 => Cookie,
                    Len => 3);
   end Handle_Readdir;

   procedure Handle_Stat_Handle (Sender : Process_ID; Msg : Message) is
      H_Raw  : constant Unsigned_64 := Msg.words (0);
      H      : HSP.Remote_Handle_ID;
      Mem    : MO.Memory;
      Base   : System.Address;
      Mapped : Unsigned_64;
      OK     : Boolean;
      Attr   : NP.Attr_Info;
      Status : Unsigned_32;
   begin
      if Msg.tag.length < 1 or else H_Raw < 1 or else H_Raw > HSP.Max_Remote_Handles then
         Reply_Simple (Sender, FS.REPLY_ERR, Len => 0);
         return;
      end if;
      H := HSP.Remote_Handle_ID (H_Raw);
      if not Handles (H).Active then
         Reply_Simple (Sender, FS.REPLY_ERR, Len => 0);
         return;
      end if;
      ML.Map_Offered (Sender, HSP.Stat_Record_Bytes, True, Mem, Base, Mapped, OK);
      if not OK then
         Reply_Simple (Sender, FS.REPLY_ERR, Len => 0);
         return;
      end if;
      Getattr (NP.Fid_ID (H), Attr, Status);
      if Status = FS.REPLY_OK then
         declare
            Dst : HSP.Stat_Record with Import, Address => Base;
         begin
            Dst := Attr_To_Stat (Attr);
         end;
      end if;
      ML.Close_Mapped (Mem);
      Reply_Simple (Sender, Status, Len => 0);
   end Handle_Stat_Handle;

   procedure Handle_Write (Sender : Process_ID; Msg : Message) is
      H_Raw    : constant Unsigned_64 := Msg.words (0);
      Offset   : constant Unsigned_64 := Msg.words (1);
      Req_Cnt  : constant Unsigned_64 := Msg.words (2);
      H        : HSP.Remote_Handle_ID;
      Max_Data : constant Unsigned_64 :=
        Unsigned_64 (Natural'Min (HSP.Max_Transfer_Bytes, Msize - 32));
      Count    : Natural;
      Mem      : MO.Memory;
      Base     : System.Address;
      Mapped   : Unsigned_64;
      Tag      : constant NP.Tag_ID := Next_Request_Tag;
      Req_Len  : Natural;
      Resp_Len : Natural;
      Written  : Unsigned_32;
      Errno    : NP.POSIX_Errno;
      CS       : NP.Codec_Status;
      OK       : Boolean;
   begin
      if Read_Only then
         Reply_Simple (Sender, FS.REPLY_READ_ONLY, Len => 0);
         return;
      end if;
      if Msg.tag.length < 3 or else H_Raw < 1 or else H_Raw > HSP.Max_Remote_Handles then
         Reply_Simple (Sender, FS.REPLY_ERR, Len => 0);
         return;
      end if;
      H := HSP.Remote_Handle_ID (H_Raw);
      if not Handles (H).Active or else Handles (H).Kind /= HSP.Kind_File
        or else not Handles (H).Writable
      then
         Reply_Simple (Sender, FS.REPLY_ACCESS_DENIED, Len => 0);
         return;
      end if;
      if Req_Cnt = 0 then
         Reply_Simple (Sender, FS.REPLY_OK, W0 => 0, Len => 1);
         return;
      end if;
      Count := Natural (Unsigned_64'Min (Req_Cnt, Max_Data));

      ML.Map_Offered (Sender, Unsigned_64 (Count), False, Mem, Base, Mapped, OK);
      if not OK then
         Reply_Simple (Sender, FS.REPLY_ERR, Len => 0);
         return;
      end if;

      declare
         Src : NP.Byte_Array (0 .. Count - 1) with Import, Address => Base;
      begin
         NP.Encode_Twrite (TX_Buf, Tag, NP.Fid_ID (H), Offset, Src, Req_Len, CS);
      end;
      ML.Close_Mapped (Mem);
      if CS /= NP.OK then
         Reply_Simple (Sender, FS.REPLY_ERR, Len => 0);
         return;
      end if;
      Transact (Req_Len, Resp_Len, OK);
      if not OK then
         Reply_Simple (Sender, FS.REPLY_IO_ERROR, Len => 0);
         return;
      end if;
      NP.Decode_Rwrite (RX_Buf, Resp_Len, Tag, Written, Errno, CS);
      if CS /= NP.OK then
         Reply_Simple (Sender, Status_To_Reply (CS, Errno), Len => 0);
         return;
      end if;
      Reply_Simple (Sender, FS.REPLY_OK, W0 => Unsigned_64 (Written), Len => 1);
   end Handle_Write;

   procedure Handle_Truncate (Sender : Process_ID; Msg : Message) is
      H_Raw    : constant Unsigned_64 := Msg.words (0);
      New_Size : constant Unsigned_64 := Msg.words (1);
      H        : HSP.Remote_Handle_ID;
      Tag      : constant NP.Tag_ID := Next_Request_Tag;
      Req_Len  : Natural;
      Resp_Len : Natural;
      Errno    : NP.POSIX_Errno;
      CS       : NP.Codec_Status;
      OK       : Boolean;
   begin
      if Read_Only then
         Reply_Simple (Sender, FS.REPLY_READ_ONLY, Len => 0);
         return;
      end if;
      if Msg.tag.length < 2 or else H_Raw < 1 or else H_Raw > HSP.Max_Remote_Handles then
         Reply_Simple (Sender, FS.REPLY_ERR, Len => 0);
         return;
      end if;
      H := HSP.Remote_Handle_ID (H_Raw);
      if not Handles (H).Active or else not Handles (H).Writable then
         Reply_Simple (Sender, FS.REPLY_ACCESS_DENIED, Len => 0);
         return;
      end if;
      NP.Encode_Tsetattr_Size (TX_Buf, Tag, NP.Fid_ID (H), New_Size, Req_Len, CS);
      OK := CS = NP.OK;
      if OK then
         Transact (Req_Len, Resp_Len, OK);
      end if;
      if not OK then
         Reply_Simple (Sender, FS.REPLY_IO_ERROR, Len => 0);
         return;
      end if;
      NP.Decode_Rsetattr (RX_Buf, Resp_Len, Tag, Errno, CS);
      Reply_Simple (Sender, Status_To_Reply (CS, Errno), Len => 0);
   end Handle_Truncate;

   procedure Handle_Flush (Sender : Process_ID; Msg : Message) is
      H_Raw    : constant Unsigned_64 := Msg.words (0);
      H        : HSP.Remote_Handle_ID;
      Tag      : constant NP.Tag_ID := Next_Request_Tag;
      Req_Len  : Natural;
      Resp_Len : Natural;
      Errno    : NP.POSIX_Errno;
      CS       : NP.Codec_Status;
      OK       : Boolean;
   begin
      if Msg.tag.length < 1 or else H_Raw < 1 or else H_Raw > HSP.Max_Remote_Handles then
         Reply_Simple (Sender, FS.REPLY_ERR, Len => 0);
         return;
      end if;
      H := HSP.Remote_Handle_ID (H_Raw);
      if not Handles (H).Active then
         Reply_Simple (Sender, FS.REPLY_ERR, Len => 0);
         return;
      end if;
      if Read_Only then
         Reply_Simple (Sender, FS.REPLY_OK, Len => 0);
         return;
      end if;
      NP.Encode_Tfsync (TX_Buf, Tag, NP.Fid_ID (H), Req_Len, CS);
      OK := CS = NP.OK;
      if OK then
         Transact (Req_Len, Resp_Len, OK);
      end if;
      if not OK then
         Reply_Simple (Sender, FS.REPLY_IO_ERROR, Len => 0);
         return;
      end if;
      NP.Decode_Rfsync (RX_Buf, Resp_Len, Tag, Errno, CS);
      Reply_Simple (Sender, Status_To_Reply (CS, Errno), Len => 0);
   end Handle_Flush;

   procedure Handle_Mkdir (Sender : Process_ID; Msg : Message) is
      Path_Len : constant Unsigned_64 := Msg.words (0);
      C_Mode   : constant Unsigned_32 :=
        (if Msg.tag.length >= 2 and then (Msg.words (1) and 16#777#) /= 0
         then Unsigned_32 (Msg.words (1) and 16#777#) else 8#755#);
      Mem      : MO.Memory;
      Base     : System.Address;
      Mapped   : Unsigned_64;
      Path_Buf : String (1 .. HSP.Max_Path_Bytes) := [others => ' '];
      P_End, L_Start, L_End : Natural;
      OK       : Boolean;
      Status   : Unsigned_32;
      Tag      : constant NP.Tag_ID := Next_Request_Tag;
      Req_Len  : Natural;
      Resp_Len : Natural;
      New_Qid  : NP.Qid;
      Errno    : NP.POSIX_Errno;
      CS       : NP.Codec_Status;
   begin
      if Read_Only then
         Reply_Simple (Sender, FS.REPLY_READ_ONLY, Len => 0);
         return;
      end if;
      if Msg.tag.length < 1 or else Path_Len = 0 or else Path_Len > HSP.Max_Path_Bytes then
         Reply_Simple (Sender, FS.REPLY_ERR, Len => 0);
         return;
      end if;
      ML.Map_Offered (Sender, Path_Len, False, Mem, Base, Mapped, OK);
      if not OK then
         Reply_Simple (Sender, FS.REPLY_ERR, Len => 0);
         return;
      end if;
      declare
         Src : String (1 .. Natural (Path_Len)) with Import, Address => Base;
      begin
         Path_Buf (1 .. Natural (Path_Len)) := Src;
      end;
      ML.Close_Mapped (Mem);

      declare
         Rel : String renames Path_Buf (1 .. Natural (Path_Len));
      begin
         Split_Parent_Leaf (Rel, P_End, L_Start, L_End, OK);
         if not OK then
            Reply_Simple (Sender, FS.REPLY_ERR, Len => 0);
            return;
         end if;
         Walk_Path ((if P_End >= Rel'First then Rel (Rel'First .. P_End) else ""),
                    Scratch_Fid1, Status);
         if Status /= FS.REPLY_OK then
            Reply_Simple (Sender, Status, Len => 0);
            return;
         end if;
         NP.Encode_Tmkdir
           (TX_Buf, Tag, Scratch_Fid1, Rel (L_Start .. L_End),
            NP.File_Mode (C_Mode), 0, Req_Len, CS);
         OK := CS = NP.OK;
         if OK then
            Transact (Req_Len, Resp_Len, OK);
         end if;
         Clunk (Scratch_Fid1);
         if not OK then
            Reply_Simple (Sender, FS.REPLY_IO_ERROR, Len => 0);
            return;
         end if;
         NP.Decode_Rmkdir (RX_Buf, Resp_Len, Tag, New_Qid, Errno, CS);
         Reply_Simple (Sender, Status_To_Reply (CS, Errno), Len => 0);
      end;
   end Handle_Mkdir;

   procedure Handle_Unlink (Sender : Process_ID; Msg : Message) is
      Path_Len : constant Unsigned_64 := Msg.words (0);
      Is_Dir   : constant Boolean := Msg.tag.length >= 2 and then Msg.words (1) /= 0;
      Mem      : MO.Memory;
      Base     : System.Address;
      Mapped   : Unsigned_64;
      Path_Buf : String (1 .. HSP.Max_Path_Bytes) := [others => ' '];
      P_End, L_Start, L_End : Natural;
      OK       : Boolean;
      Status   : Unsigned_32;
      Tag      : constant NP.Tag_ID := Next_Request_Tag;
      Req_Len  : Natural;
      Resp_Len : Natural;
      Errno    : NP.POSIX_Errno;
      CS       : NP.Codec_Status;
   begin
      if Read_Only then
         Reply_Simple (Sender, FS.REPLY_READ_ONLY, Len => 0);
         return;
      end if;
      if Msg.tag.length < 1 or else Path_Len = 0 or else Path_Len > HSP.Max_Path_Bytes then
         Reply_Simple (Sender, FS.REPLY_ERR, Len => 0);
         return;
      end if;
      ML.Map_Offered (Sender, Path_Len, False, Mem, Base, Mapped, OK);
      if not OK then
         Reply_Simple (Sender, FS.REPLY_ERR, Len => 0);
         return;
      end if;
      declare
         Src : String (1 .. Natural (Path_Len)) with Import, Address => Base;
      begin
         Path_Buf (1 .. Natural (Path_Len)) := Src;
      end;
      ML.Close_Mapped (Mem);

      declare
         Rel : String renames Path_Buf (1 .. Natural (Path_Len));
      begin
         Split_Parent_Leaf (Rel, P_End, L_Start, L_End, OK);
         if not OK then
            Reply_Simple (Sender, FS.REPLY_ERR, Len => 0);
            return;
         end if;
         Walk_Path ((if P_End >= Rel'First then Rel (Rel'First .. P_End) else ""),
                    Scratch_Fid1, Status);
         if Status /= FS.REPLY_OK then
            Reply_Simple (Sender, Status, Len => 0);
            return;
         end if;
         NP.Encode_Tunlinkat
           (TX_Buf, Tag, Scratch_Fid1, Rel (L_Start .. L_End),
            (if Is_Dir then NP.At_Removedir else 0), Req_Len, CS);
         OK := CS = NP.OK;
         if OK then
            Transact (Req_Len, Resp_Len, OK);
         end if;
         Clunk (Scratch_Fid1);
         if not OK then
            Reply_Simple (Sender, FS.REPLY_IO_ERROR, Len => 0);
            return;
         end if;
         NP.Decode_Runlinkat (RX_Buf, Resp_Len, Tag, Errno, CS);
         Reply_Simple (Sender, Status_To_Reply (CS, Errno), Len => 0);
      end;
   end Handle_Unlink;

   procedure Handle_Rename (Sender : Process_ID; Msg : Message) is
      Old_Len : constant Unsigned_64 := Msg.words (0);
      New_Len : constant Unsigned_64 := Msg.words (1);
      Mem     : MO.Memory;
      Base    : System.Address;
      Mapped  : Unsigned_64;
      Old_Buf : String (1 .. HSP.Max_Path_Bytes) := [others => ' '];
      New_Buf : String (1 .. HSP.Max_Path_Bytes) := [others => ' '];
      OP_End, OL_Start, OL_End : Natural;
      NP_End, NL_Start, NL_End : Natural;
      OK, OK2  : Boolean;
      Status   : Unsigned_32;
      Tag      : constant NP.Tag_ID := Next_Request_Tag;
      Req_Len  : Natural;
      Resp_Len : Natural;
      Errno    : NP.POSIX_Errno;
      CS       : NP.Codec_Status;
   begin
      if Read_Only then
         Reply_Simple (Sender, FS.REPLY_READ_ONLY, Len => 0);
         return;
      end if;
      if Msg.tag.length < 2 or else Old_Len = 0 or else New_Len = 0
        or else Old_Len > HSP.Max_Path_Bytes or else New_Len > HSP.Max_Path_Bytes
      then
         Reply_Simple (Sender, FS.REPLY_ERR, Len => 0);
         return;
      end if;
      ML.Map_Offered (Sender, Old_Len + New_Len, False, Mem, Base, Mapped, OK);
      if not OK then
         Reply_Simple (Sender, FS.REPLY_ERR, Len => 0);
         return;
      end if;
      declare
         Src_Old : String (1 .. Natural (Old_Len)) with Import, Address => Base;
         Src_New : String (1 .. Natural (New_Len))
           with Import, Address => Base + Storage_Offset (Old_Len);
      begin
         Old_Buf (1 .. Natural (Old_Len)) := Src_Old;
         New_Buf (1 .. Natural (New_Len)) := Src_New;
      end;
      ML.Close_Mapped (Mem);

      declare
         Rel_Old : String renames Old_Buf (1 .. Natural (Old_Len));
         Rel_New : String renames New_Buf (1 .. Natural (New_Len));
      begin
         Split_Parent_Leaf (Rel_Old, OP_End, OL_Start, OL_End, OK);
         Split_Parent_Leaf (Rel_New, NP_End, NL_Start, NL_End, OK2);
         if not OK or else not OK2 then
            Reply_Simple (Sender, FS.REPLY_ERR, Len => 0);
            return;
         end if;
         Walk_Path ((if OP_End >= Rel_Old'First then Rel_Old (Rel_Old'First .. OP_End) else ""),
                    Scratch_Fid1, Status);
         if Status /= FS.REPLY_OK then
            Reply_Simple (Sender, Status, Len => 0);
            return;
         end if;
         Walk_Path ((if NP_End >= Rel_New'First then Rel_New (Rel_New'First .. NP_End) else ""),
                    Scratch_Fid2, Status);
         if Status /= FS.REPLY_OK then
            Clunk (Scratch_Fid1);
            Reply_Simple (Sender, Status, Len => 0);
            return;
         end if;
         NP.Encode_Trenameat
           (TX_Buf, Tag,
            Scratch_Fid1, Rel_Old (OL_Start .. OL_End),
            Scratch_Fid2, Rel_New (NL_Start .. NL_End),
            Req_Len, CS);
         OK := CS = NP.OK;
         if OK then
            Transact (Req_Len, Resp_Len, OK);
         end if;
         Clunk (Scratch_Fid1);
         Clunk (Scratch_Fid2);
         if not OK then
            Reply_Simple (Sender, FS.REPLY_IO_ERROR, Len => 0);
            return;
         end if;
         NP.Decode_Rrenameat (RX_Buf, Resp_Len, Tag, Errno, CS);
         Reply_Simple (Sender, Status_To_Reply (CS, Errno), Len => 0);
      end;
   end Handle_Rename;

   ---------------------------------------------------------------------------
   --  CuBit.Foundation.Driver lifecycle callbacks
   ---------------------------------------------------------------------------
   procedure Configure_9P
     (Has_Config            : Boolean;
      From                  : Process_ID;
      Request               : Message;
      Config_OK             : out Boolean;
      IRQ                   : out CuBit.Handles.Interrupt;
      IRQ_Count             : out Positive;
      Bind_IRQ_To_Thread    : out Boolean;
      Send_Reply            : out Boolean;
      Reply_Label           : out F.Operation_Label;
      Bind_IRQ_Before_Reply : out Boolean)
   is
      Valid         : Boolean :=
        Has_Config
        and then From /= No_Process
        and then From = Registered_Driver (DRIVER_DEVMGR)
        and then Request.tag.label = Ctrl.Operation'Enum_Rep (Ctrl.Configure)
        and then Request.tag.length = 3;
      Configuration : Launch_Configuration.Queue_Configuration;
      Configured    : Boolean;
      Accepted      : VT.Feature_Bits;
      OK            : Boolean;
      Limit         : Unsigned_16;
      Raw_Len       : Unsigned_16;
      Tag_Str       : String (1 .. HSP.Max_Tag_Bytes) := [others => ' '];

      procedure Fail_Configure (Why : String) is
      begin
         debugPrint ("virtio-9p: " & Why & LF);
         if Transport_Bound then
            VM.Reset (Transport);
         end if;
         Config_OK   := False;
         Reply_Label := F.Operation_Label (FS.REPLY_ERR);
      end Fail_Configure;
   begin
      Config_OK             := False;
      IRQ                   := CuBit.Handles.No_Interrupt;
      IRQ_Count             := 1;
      Bind_IRQ_To_Thread    := True;
      Send_Reply            := Has_Config;
      Reply_Label           := F.Operation_Label (FS.REPLY_ERR);
      Bind_IRQ_Before_Reply := False;

      debugPrint ("virtio-9p: starting" & LF);

      if Valid then
         Read_Only := (Ctrl.High (Request.words (2)) and Ctrl.Flag_Read_Write) = 0;
         VM.Bind
           (T                => Transport,
            Base_Address     => Ctrl.Modern_Virtual_Address,
            Max_Mapped_Bytes => Ctrl.Maximum_Modern_Bytes,
            Common           => Ctrl.Low (Request.words (0)),
            Device           => Ctrl.High (Request.words (0)),
            Notify           => Ctrl.Low (Request.words (1)),
            Multiplier       => Ctrl.High (Request.words (1)),
            Mapped           => Ctrl.Low (Request.words (2)),
            Min_Device_Bytes => 2,
            OK               => Valid);
      end if;
      Has_IRQ := Startup.Device.Present
        and then CuBit.Device_Interrupts.Block_Of (Startup.Device.Value).Valid;
      if not Valid then
         return;
      end if;
      Transport_Bound := True;

      CuBit.Launch_Configurations.Get
        (Launch_Configuration.Virtio_9P, Configuration, Configured);
      if not Configured or else Configuration.DMA = 0 then
         Fail_Configure ("no DMA region configured");
         return;
      end if;
      DMA_Phys := Configuration.DMA;

      VM.Negotiate
        (Transport,
         Required => F_MOUNT_TAG,
         Optional => 0,
         Accepted => Accepted,
         OK       => OK);
      if not OK then
         Fail_Configure ("VirtIO feature negotiation failed");
         return;
      end if;

      Raw_Len := VM.Device_U16 (Transport, 0);
      if Raw_Len = 0 or else not VM.Device_Fits (Transport, 2, Unsigned_64 (Raw_Len)) then
         Fail_Configure ("missing or invalid mount_tag");
         return;
      end if;
      Tag_Length := Natural'Min (Natural (Raw_Len), HSP.Max_Tag_Bytes);
      for I in 1 .. Tag_Length loop
         Tag_Bytes (I) := VM.Device_Byte (Transport, Unsigned_64 (1 + I));
         Tag_Str (I) := (if Tag_Bytes (I) in 16#20# .. 16#7E#
                         then Character'Val (Tag_Bytes (I)) else '?');
      end loop;
      debugPrint ("virtio-9p: mount_tag=""" & Tag_Str (1 .. Tag_Length) & """" &
                  (if Read_Only then " (read-only)" else " (read-write)") & LF);

      Limit := VM.Queue_Limit (Transport, REQUEST_QUEUE);
      if Limit < Unsigned_16 (QUEUE_CAPACITY) then
         if Limit >= 4 then
            Queue_Size := 4;
         else
            Fail_Configure ("virtqueue 0 too small");
            return;
         end if;
      end if;

      declare
         Zero : array (0 .. 4095) of Unsigned_8 with Import, Address => DMA_BASE;
      begin
         Zero := [others => 0];
      end;
      VQ.Init (Tracker, Queue_Size);
      Avail.Flags := 0;
      Avail.Idx := 0;

      VM.Setup_Queue
        (T           => Transport,
         Index       => REQUEST_QUEUE,
         Size        => Queue_Size,
         Desc_Phys   => DMA_Phys + Unsigned_64 (DESC_OFF),
         Driver_Phys => DMA_Phys + Unsigned_64 (AVAIL_OFF),
         Device_Phys => DMA_Phys + Unsigned_64 (USED_OFF),
         Vector      => (if Has_IRQ then MSIX_ENTRY else VT.No_Vector),
         OK          => OK);
      if OK then
         VM.Set_Config_Vector (Transport, VT.No_Vector, OK);
      end if;
      if not OK then
         Fail_Configure ("queue 0 setup failed");
         return;
      end if;
      VM.Start (Transport);

      if Has_IRQ then
         IRQ := Startup.Device.Value;
      end if;
      Config_OK   := True;
      Reply_Label := F.Operation_Label (FS.REPLY_OK);
   end Configure_9P;

   procedure Probe_9P
     (Present   : out Boolean;
      IRQ       : out CuBit.Handles.Interrupt;
      IRQ_Count : out Positive)
   is
      Req_Len  : Natural;
      Resp_Len : Natural;
      Neg_Ms   : Unsigned_32;
      Root_Qid : NP.Qid;
      Tag      : NP.Tag_ID;
      Errno    : NP.POSIX_Errno;
      CS       : NP.Codec_Status;
      OK       : Boolean;
   begin
      Present   := False;
      IRQ       := CuBit.Handles.No_Interrupt;
      IRQ_Count := 1;

      --  9P2000.L session bring-up: Tversion + Tattach (root fid 0).
      NP.Encode_Tversion (TX_Buf, Unsigned_32 (NP.Max_Message_Bytes), Req_Len, CS);
      OK := CS = NP.OK;
      if OK then
         Transact (Req_Len, Resp_Len, OK);
      end if;
      if not OK then
         debugPrint ("virtio-9p: Tversion transport failed" & LF);
         VM.Fail (Transport);
         return;
      end if;
      NP.Decode_Rversion (RX_Buf, Resp_Len, Neg_Ms, CS);
      if CS /= NP.OK or else Neg_Ms < NP.Min_Msize then
         debugPrint ("virtio-9p: server did not accept 9P2000.L" & LF);
         VM.Fail (Transport);
         return;
      end if;
      Msize := Natural'Min (Natural (Neg_Ms), NP.Max_Message_Bytes);

      Tag := Next_Request_Tag;
      NP.Encode_Tattach (TX_Buf, Tag, Root_Fid, "", Req_Len, CS);
      OK := CS = NP.OK;
      if OK then
         Transact (Req_Len, Resp_Len, OK);
      end if;
      if not OK then
         debugPrint ("virtio-9p: Tattach transport failed" & LF);
         VM.Fail (Transport);
         return;
      end if;
      NP.Decode_Rattach (RX_Buf, Resp_Len, Tag, Root_Qid, Errno, CS);
      if CS /= NP.OK then
         debugPrint ("virtio-9p: Tattach failed" & LF);
         VM.Fail (Transport);
         return;
      end if;

      Attached_Root := True;
      debugPrint ("virtio-9p: 9P2000.L attached (msize=");
      Print_Dec (Unsigned_64 (Msize));
      debugPrint (")" & LF);
      Present := True;
   end Probe_9P;

   procedure Handle_9P_Request
     (From    : Process_ID;
      Request : Message;
      Done    : in out Boolean)
   is
      pragma Unreferenced (Done);
   begin
      if Faulted then
         Reply_Simple (From, FS.REPLY_IO_ERROR, Len => 0);
      else
         case Request.tag.label is
            when HSP.Op_Info        => Handle_Info (From);
            when HSP.Op_Open        => Handle_Open (From, Request);
            when HSP.Op_Close       => Handle_Close (From, Request);
            when HSP.Op_Read        => Handle_Read (From, Request);
            when HSP.Op_Readdir     => Handle_Readdir (From, Request);
            when HSP.Op_Stat_Handle => Handle_Stat_Handle (From, Request);
            when HSP.Op_Write       => Handle_Write (From, Request);
            when HSP.Op_Truncate    => Handle_Truncate (From, Request);
            when HSP.Op_Flush       => Handle_Flush (From, Request);
            when HSP.Op_Mkdir       => Handle_Mkdir (From, Request);
            when HSP.Op_Unlink      => Handle_Unlink (From, Request);
            when HSP.Op_Rename      => Handle_Rename (From, Request);
            when others             => Reply_Simple (From, FS.REPLY_ERR, Len => 0);
         end case;
      end if;
   end Handle_9P_Request;

   procedure Quiesce_9P is
   begin
      if Transport_Bound then
         if Attached_Root and then not Faulted then
            for H in Handles'Range loop
               if Handles (H).Active then
                  if Handles (H).Has_Walk_Fid then
                     Clunk (Walk_Fid_Base + NP.Fid_ID (H));
                  end if;
                  Clunk (NP.Fid_ID (H));
                  Handles (H) := (others => <>);
               end if;
            end loop;
            Clunk (Root_Fid);
            Attached_Root := False;
         end if;
         VM.Reset (Transport);
         Transport_Bound := False;
      end if;
   end Quiesce_9P;

   package Virtio_9P_Driver is new CuBit.Foundation.Driver
     (Service_Role              => F.No_Role,
      Max_Carried_Handles       => 1,
      Route_Console_To_Logstore => True,
      Readiness                 => LC.Immediate_Zero_Word,
      Missing_Policy            => LC.Exit_On_Missing,
      Configure_Mode            => LC.Wait_Configure_IPC,
      Configure_Timeout_Ms      => RT.Wait_Forever_Ms,
      Configure_And_Bind        => Configure_9P,
      Probe_And_Init            => Probe_9P,
      Handle_Request            => Handle_9P_Request,
      Quiesce                   => Quiesce_9P);

begin
   Virtio_9P_Driver.Run (Devmgr => Startup.Ready);
end main;
