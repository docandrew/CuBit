------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  VFS-side IPC client to isolated volume-backend services.
------------------------------------------------------------------------------
pragma Ada_2022;
with System.Storage_Elements; use System.Storage_Elements;
with CuBit.Barriers;
with CuBit.Busy_Poll;
with CuBit.Directory_Pages;
with CuBit.Filesystems; use CuBit.Filesystems;
with CuBit.Foundation;
with CuBit.Foundation.Contracts.Volume_Backend;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Handles.Notifications;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Monotonic;
with CuBit.Volume_Backend_Channel;
with Memory_Object_ABI;
with Notification_ABI;

package body Fs_Volumes is

   package DP  renames CuBit.Directory_Pages;
   package H   renames CuBit.Handles;
   package IPC renames CuBit.Handles.IPC;
   package F   renames CuBit.Foundation;
   package CVB renames CuBit.Foundation.Contracts.Volume_Backend;
   package MA  renames Memory_Object_ABI;
   package MO  renames CuBit.Handles.Memory_Objects;
   package N   renames CuBit.Handles.Notifications;
   package VBC renames CuBit.Volume_Backend_Channel;

   use type H.Endpoint;
   use type MA.Outcome;
   use type VBP.Mount_ID, VBP.Volume_Object_ID, VBP.Backend_Kind;
   use type VBC.Token;
   use type N.ABI.Outcome;

   Ring_Busy_Poll_Us       : constant Unsigned_64 := 500;
   Ring_Wait_Slice_Us      : constant Unsigned_64 := 5_000_000;  --  5 s liveness check slice
   Max_Ring_Wait_Slices    : constant Natural := 6;              --  30 s bounded ring timeout
   Ring_Control_Timeout_Ms : constant Unsigned_64 := 5_000;      --  5 s open/close ring IPC
   Backend_Call_Timeout_Ms : constant Unsigned_64 := 30_000;     --  30 s bounded backend IPC
   Scratch_Dir_Page        : DP.Page;

   ---------------------------------------------------------------------------
   --  VFS-level Path & Object-Attr Cache (BSS, zero stack overhead).
   --  Applies uniformly across ALL volume backends (extfs, fat32, bcachefs).
   --  Coherency: filesystem.svc is the sole VFS authority for mounted volumes.
   ---------------------------------------------------------------------------
   Path_Cache_Sets : constant := 1_024;
   Path_Cache_Ways : constant := 4;
   Path_Cache_Max  : constant := 96;
   Obj_Cache_Sets  : constant := 1_024;
   Obj_Cache_Ways  : constant := 4;

   subtype Path_Set_Index is Natural range 0 .. Path_Cache_Sets - 1;
   subtype Path_Way_Index is Natural range 0 .. Path_Cache_Ways - 1;
   subtype Obj_Set_Index  is Natural range 0 .. Obj_Cache_Sets - 1;
   subtype Obj_Way_Index  is Natural range 0 .. Obj_Cache_Ways - 1;

   type Path_Cache_Entry is record
      Epoch    : Unsigned_64          := 0;
      Mount    : VBP.Mount_ID         := VBP.No_Mount;
      Obj_ID   : VBP.Volume_Object_ID := VBP.No_Object;
      Is_Dir   : Boolean              := False;
      Len      : Natural              := 0;
      Text     : String (1 .. Path_Cache_Max) := [others => ' '];
   end record;

   type Obj_Cache_Entry is record
      Epoch : Unsigned_64          := 0;
      Mount : VBP.Mount_ID         := VBP.No_Mount;
      Obj   : VBP.Volume_Object_ID := VBP.No_Object;
      Attr  : VBP.Object_Attr_Record := VBP.Null_Object_Attr;
   end record;

   Path_Cache : array (Path_Set_Index, Path_Way_Index) of Path_Cache_Entry;
   Path_Hands : array (Path_Set_Index) of Path_Way_Index := [others => 0];
   Obj_Cache  : array (Obj_Set_Index, Obj_Way_Index) of Obj_Cache_Entry;
   Obj_Hands  : array (Obj_Set_Index) of Obj_Way_Index := [others => 0];
   Cache_Epoch : Unsigned_64 := 1;

   procedure Invalidate_All_Caches is
   begin
      if Cache_Epoch = Unsigned_64'Last then
         for S in Path_Set_Index loop
            for W in Path_Way_Index loop
               Path_Cache (S, W).Epoch := 0;
            end loop;
         end loop;
         for S in Obj_Set_Index loop
            for W in Obj_Way_Index loop
               Obj_Cache (S, W).Epoch := 0;
            end loop;
         end loop;
         Cache_Epoch := 1;
      else
         Cache_Epoch := Cache_Epoch + 1;
      end if;
   end Invalidate_All_Caches;

   function Hash_Path (Mount : VBP.Mount_ID; Path : String) return Path_Set_Index is
      H : Unsigned_64 := 16#CBF2_9CE4_8422_2325# xor Unsigned_64 (Mount);
   begin
      for C of Path loop
         H := (H xor Unsigned_64 (Character'Pos (C))) * 16#0000_0100_0000_01B3#;
      end loop;
      return Path_Set_Index ((H xor Shift_Right (H, 32)) mod Unsigned_64 (Path_Cache_Sets));
   end Hash_Path;

   function Hash_Obj (Mount : VBP.Mount_ID; Obj : VBP.Volume_Object_ID) return Obj_Set_Index is
      H : constant Unsigned_64 :=
        (Unsigned_64 (Obj) * 16#9E37_79B9_7F4A_7C15#) xor Unsigned_64 (Mount);
   begin
      return Obj_Set_Index ((H xor Shift_Right (H, 16)) mod Unsigned_64 (Obj_Cache_Sets));
   end Hash_Obj;

   procedure Obj_Cache_Put (Mount : VBP.Mount_ID; Attr : VBP.Object_Attr_Record) is
      Set : Obj_Set_Index;
      Way : Obj_Way_Index;
   begin
      if Mount = VBP.No_Mount or else Attr.Object_ID = VBP.No_Object then
         return;
      end if;
      Set := Hash_Obj (Mount, Attr.Object_ID);
      for W in Obj_Way_Index loop
         if Obj_Cache (Set, W).Epoch = Cache_Epoch
           and then Obj_Cache (Set, W).Mount = Mount
           and then Obj_Cache (Set, W).Obj = Attr.Object_ID
         then
            Obj_Cache (Set, W).Attr := Attr;
            return;
         end if;
      end loop;
      Way := Obj_Hands (Set);
      Obj_Hands (Set) := (if Way = Obj_Way_Index'Last then 0 else Way + 1);
      Obj_Cache (Set, Way) :=
        (Epoch => Cache_Epoch, Mount => Mount, Obj => Attr.Object_ID, Attr => Attr);
   end Obj_Cache_Put;

   procedure Obj_Cache_Get
     (Mount : VBP.Mount_ID;
      Obj   : VBP.Volume_Object_ID;
      Attr  : out VBP.Object_Attr_Record;
      Hit   : out Boolean)
   is
      Set : Obj_Set_Index;
   begin
      Attr := VBP.Null_Object_Attr;
      Hit  := False;
      if Mount = VBP.No_Mount or else Obj = VBP.No_Object then
         return;
      end if;
      Set := Hash_Obj (Mount, Obj);
      for W in Obj_Way_Index loop
         if Obj_Cache (Set, W).Epoch = Cache_Epoch
           and then Obj_Cache (Set, W).Mount = Mount
           and then Obj_Cache (Set, W).Obj = Obj
         then
            Attr := Obj_Cache (Set, W).Attr;
            Hit  := True;
            return;
         end if;
      end loop;
   end Obj_Cache_Get;

   procedure Obj_Cache_Invalidate (Mount : VBP.Mount_ID; Obj : VBP.Volume_Object_ID) is
      Set : Obj_Set_Index;
   begin
      if Mount = VBP.No_Mount or else Obj = VBP.No_Object then
         return;
      end if;
      Set := Hash_Obj (Mount, Obj);
      for W in Obj_Way_Index loop
         if Obj_Cache (Set, W).Epoch = Cache_Epoch
           and then Obj_Cache (Set, W).Mount = Mount
           and then Obj_Cache (Set, W).Obj = Obj
         then
            Obj_Cache (Set, W).Epoch := 0;
            return;
         end if;
      end loop;
   end Obj_Cache_Invalidate;

   procedure Obj_Cache_Update_Write
     (Mount    : VBP.Mount_ID;
      Obj      : VBP.Volume_Object_ID;
      New_Size : Unsigned_64;
      Mtime    : Unsigned_64)
   is
      Set : Obj_Set_Index;
   begin
      if Mount = VBP.No_Mount or else Obj = VBP.No_Object then
         return;
      end if;
      Set := Hash_Obj (Mount, Obj);
      for W in Obj_Way_Index loop
         if Obj_Cache (Set, W).Epoch = Cache_Epoch
           and then Obj_Cache (Set, W).Mount = Mount
           and then Obj_Cache (Set, W).Obj = Obj
         then
            Obj_Cache (Set, W).Attr.Size_Bytes   := New_Size;
            Obj_Cache (Set, W).Attr.Modified_Sec := Mtime;
            if Mtime /= 0 then
               Obj_Cache (Set, W).Attr.Object_Flags :=
                 Obj_Cache (Set, W).Attr.Object_Flags and not VBP.Object_Flag_No_Times;
            end if;
            return;
         end if;
      end loop;
   end Obj_Cache_Update_Write;

   procedure Path_Cache_Put
     (Mount : VBP.Mount_ID;
      Path  : String;
      Attr  : VBP.Object_Attr_Record)
   is
      use type VBP.Object_Kind;
      Set : Path_Set_Index;
      Way : Path_Way_Index;
   begin
      if Mount = VBP.No_Mount or else Attr.Object_ID = VBP.No_Object
        or else Path'Length > Path_Cache_Max
      then
         return;
      end if;
      Obj_Cache_Put (Mount, Attr);
      Set := Hash_Path (Mount, Path);
      for W in Path_Way_Index loop
         if Path_Cache (Set, W).Epoch = Cache_Epoch
           and then Path_Cache (Set, W).Mount = Mount
           and then Path_Cache (Set, W).Len = Path'Length
           and then (Path'Length = 0 or else Path_Cache (Set, W).Text (1 .. Path'Length) = Path)
         then
            Path_Cache (Set, W).Obj_ID := Attr.Object_ID;
            Path_Cache (Set, W).Is_Dir := (Attr.Kind = VBP.Kind_Directory);
            return;
         end if;
      end loop;
      Way := Path_Hands (Set);
      Path_Hands (Set) := (if Way = Path_Way_Index'Last then 0 else Way + 1);
      Path_Cache (Set, Way).Epoch  := Cache_Epoch;
      Path_Cache (Set, Way).Mount  := Mount;
      Path_Cache (Set, Way).Obj_ID := Attr.Object_ID;
      Path_Cache (Set, Way).Is_Dir := (Attr.Kind = VBP.Kind_Directory);
      Path_Cache (Set, Way).Len    := Path'Length;
      if Path'Length > 0 then
         Path_Cache (Set, Way).Text (1 .. Path'Length) := Path;
      end if;
   end Path_Cache_Put;

   procedure Path_Cache_Find
     (Mount  : VBP.Mount_ID;
      Path   : String;
      Obj_ID : out VBP.Volume_Object_ID;
      Is_Dir : out Boolean;
      Hit    : out Boolean)
   is
      Set : Path_Set_Index;
   begin
      Obj_ID := VBP.No_Object;
      Is_Dir := False;
      Hit    := False;
      if Mount = VBP.No_Mount or else Path'Length > Path_Cache_Max then
         return;
      end if;
      Set := Hash_Path (Mount, Path);
      for W in Path_Way_Index loop
         if Path_Cache (Set, W).Epoch = Cache_Epoch
           and then Path_Cache (Set, W).Mount = Mount
           and then Path_Cache (Set, W).Len = Path'Length
           and then (Path'Length = 0 or else Path_Cache (Set, W).Text (1 .. Path'Length) = Path)
         then
            Obj_ID := Path_Cache (Set, W).Obj_ID;
            Is_Dir := Path_Cache (Set, W).Is_Dir;
            Hit    := True;
            return;
         end if;
      end loop;
   end Path_Cache_Find;

   procedure Path_Cache_Remove (Mount : VBP.Mount_ID; Path : String) is
      Set : Path_Set_Index;
   begin
      if Mount = VBP.No_Mount or else Path'Length > Path_Cache_Max then
         return;
      end if;
      Set := Hash_Path (Mount, Path);
      for W in Path_Way_Index loop
         if Path_Cache (Set, W).Epoch = Cache_Epoch
           and then Path_Cache (Set, W).Mount = Mount
           and then Path_Cache (Set, W).Len = Path'Length
           and then (Path'Length = 0 or else Path_Cache (Set, W).Text (1 .. Path'Length) = Path)
         then
            Path_Cache (Set, W).Epoch := 0;
            return;
         end if;
      end loop;
   end Path_Cache_Remove;

   type Backend_Connection is limited record
      Connected        : Boolean                  := False;
      Endpoint         : CuBit.Handles.Endpoint   := CuBit.Handles.No_Endpoint;
      Loan             : CuBit.Memory_Loans.Buffer;
      Ring_Active      : Boolean                  := False;
      Ring_Client_Loan : CuBit.Memory_Loans.Buffer;
      Ring_Server_Mem  : MO.Memory                := MO.No_Memory;
      Ring_Write_Base  : System.Address           := System.Null_Address;
      Ring_Read_Base   : System.Address           := System.Null_Address;
      Ring_Arena_Bytes : Unsigned_64              := 0;
      Ring_Wait        : N.Waitable               := N.No_Waitable;
      Ring_Waker       : N.Waker                  := N.No_Waker;
      Ring_Ch          : VBC.Client;
      Ring_Tag         : VBC.Token                := 1;
   end record;

   Backends : array (Backend_Slot) of Backend_Connection;

   function Input_Base (Slot : Backend_Slot) return System.Address is
     (if Backends (Slot).Ring_Active then Backends (Slot).Ring_Write_Base
      else Backends (Slot).Loan.Base);

   function Output_Base (Slot : Backend_Slot) return System.Address is
     (if Backends (Slot).Ring_Active then Backends (Slot).Ring_Read_Base
      else Backends (Slot).Loan.Base);

   function Transfer_Chunk_Limit (Slot : Backend_Slot) return Unsigned_64 is
     (if Backends (Slot).Ring_Active then Backends (Slot).Ring_Arena_Bytes
      else Unsigned_64 (VBP.Loan_Bytes));

   function Uses_Ring (Fs : Store) return Boolean is
     (Fs.Mounted and then Backends (Fs.Slot).Connected and then Backends (Fs.Slot).Ring_Active);

   function Request_Length (Op : CVB.Op_Kind) return Unsigned_8 is
     (case Op is
        when CVB.Op_Mount | CVB.Op_Read_Dir | CVB.Op_Read_Dir_Pages
           | CVB.Op_Read_Data | CVB.Op_Write_Data
           | CVB.Op_Rename | CVB.Op_Open_Backend_Ring => 4,
        when CVB.Op_Lookup_Child | CVB.Op_Create_File | CVB.Op_Resize_File | CVB.Op_Unlink => 3,
        when CVB.Op_Flush_Volume | CVB.Op_Stat_Object | CVB.Op_Reclaim_Object
           | CVB.Op_Lookup_Path | CVB.Op_Mkdir | CVB.Op_Rmdir => 2,
        when CVB.Op_Rebind | CVB.Op_Stat_Volume => 1,
        when CVB.Op_Close_Backend_Ring => 0);

   function Make_Req
     (Op : CVB.Op_Kind;
      W0 : Unsigned_64 := 0;
      W1 : Unsigned_64 := 0;
      W2 : Unsigned_64 := 0;
      W3 : Unsigned_64 := 0) return Message
   is
      C : F.Operation_Contract renames CVB.Contract (Op);
   begin
      return
        (tag          => (label    => Unsigned_32 (C.Label),
                          length   => Request_Length (Op),
                          protocol => 0,
                          ipc      => <>,
                          reserved => 0),
         authorityTag => 0,
         words        => [0 => W0, 1 => W1, 2 => W2, 3 => W3],
         senderDomain => <>);
   end Make_Req;

   procedure Close_Backend_Ring (Slot : Backend_Slot) is
      Conn         : Backend_Connection renames Backends (Slot);
      Msg          : Message;
      Ignore_Tag   : MessageTag;
      Ignore_Close : Boolean;
      pragma Unreferenced (Ignore_Tag, Ignore_Close);
   begin
      if Conn.Ring_Active and then H.Valid (Conn.Endpoint) then
         Msg := Make_Req (CVB.Op_Close_Backend_Ring);
         Ignore_Tag := IPC.Call (Conn.Endpoint, Msg, Deadline_After (Ring_Control_Timeout_Ms));
      end if;
      VBC.Detach_Client (Conn.Ring_Ch);
      if MO.Valid (Conn.Ring_Server_Mem) then
         CuBit.Memory_Loans.Close_Mapped (Conn.Ring_Server_Mem);
         Conn.Ring_Server_Mem := MO.No_Memory;
      end if;
      if N.Valid (Conn.Ring_Waker) then
         Ignore_Close := N.Close (Conn.Ring_Waker);
         Conn.Ring_Waker := N.No_Waker;
      end if;
      if N.Valid (Conn.Ring_Wait) then
         Ignore_Close := N.Close (Conn.Ring_Wait);
         Conn.Ring_Wait := N.No_Waitable;
      end if;
      if CuBit.Memory_Loans.Ready (Conn.Ring_Client_Loan) then
         CuBit.Memory_Loans.Close (Conn.Ring_Client_Loan);
      end if;
      Conn.Ring_Active      := False;
      Conn.Ring_Write_Base  := System.Null_Address;
      Conn.Ring_Read_Base   := System.Null_Address;
      Conn.Ring_Arena_Bytes := 0;
      Conn.Ring_Tag         := 1;
      Invalidate_All_Caches;
   end Close_Backend_Ring;

   procedure Try_Open_Backend_Ring (Slot : Backend_Slot) is
      Conn         : Backend_Connection renames Backends (Slot);
      Data_Pages   : constant Unsigned_64 := Unsigned_64 (VBP.Ring_Default_Pages);
      Total_Pages  : constant Unsigned_64 :=
        Unsigned_64 (VBP.Ring_Client_Hdr_Pages) + Data_Pages;
      Min_Server   : constant Unsigned_64 :=
        (Unsigned_64 (VBP.Ring_Server_Hdr_Pages) + Data_Pages) * Unsigned_64 (VBP.Ring_Page_Bytes);
      Loan_OK      : Boolean := False;
      Client_Wait  : N.Waitable := N.No_Waitable;
      Client_Waker : N.Waker := N.No_Waker;
      Server_Mem   : MO.Memory := MO.No_Memory;
      Server_Base  : System.Address := System.Null_Address;
      Mapped_Bytes : Unsigned_64 := 0;
      Mapped_OK    : Boolean := False;
      Msg          : Message;
      Call_Res     : IPC.Call_Result;
      Waker_Acc    : IPC.Accepted_Waker;
      Ignore_Close : Boolean;
      Ignore_HC    : IPC.Close_Result;
      pragma Unreferenced (Ignore_Close, Ignore_HC);

      procedure Abort_Open is
      begin
         if MO.Valid (Server_Mem) then
            CuBit.Memory_Loans.Close_Mapped (Server_Mem);
         end if;
         if N.Valid (Client_Waker) then
            Ignore_Close := N.Close (Client_Waker);
         end if;
         if N.Valid (Client_Wait) then
            Ignore_Close := N.Close (Client_Wait);
         end if;
         if CuBit.Memory_Loans.Ready (Conn.Ring_Client_Loan) then
            CuBit.Memory_Loans.Close (Conn.Ring_Client_Loan);
         end if;
      end Abort_Open;
   begin
      Close_Backend_Ring (Slot);
      CuBit.Memory_Loans.Create_Mapped (Total_Pages, Conn.Ring_Client_Loan, Loan_OK);
      if not Loan_OK then
         return;
      end if;
      if N.Create (N.Own_Process, Client_Wait) /= N.ABI.Ok then
         Abort_Open;
         return;
      end if;
      if N.Mint_Waker (Client_Wait, Badge => 1, Grant => False, Result => Client_Waker)
        /= N.ABI.Ok
      then
         Abort_Open;
         return;
      end if;

      declare
         type Hdr_Page is array (0 .. VBP.Ring_Page_Bytes - 1) of Unsigned_8;
         --  SEC-025: own client ring header page zeroed before sharing RO with backend.
         Hdr : Hdr_Page with Import, Address => Conn.Ring_Client_Loan.Base;
      begin
         Hdr := [others => 0];
      end;

      Msg := Make_Req
        (CVB.Op_Open_Backend_Ring,
         W0 => Data_Pages,
         W1 => VBP.Ring_Protocol_Version);
      Call_Res := IPC.Call_With
        (Target   => Conn.Endpoint,
         Msg      => Msg,
         Deadline => Deadline_After (Ring_Control_Timeout_Ms),
         Handles  =>
           [1 => CuBit.Memory_Loans.Lend (Conn.Ring_Client_Loan, Writable => False),
            2 => IPC.Moved (Client_Waker)],
         Capacity => 2);
      if Call_Res.Sent_Taken then
         Client_Waker := N.No_Waker;
      end if;
      if not Call_Res.Answered
        or else Msg.tag.label /= REPLY_OK
        or else Msg.tag.length < 1
        or else Msg.words (0) /= Data_Pages * Unsigned_64 (VBP.Ring_Page_Bytes)
        or else Call_Res.Received.Count /= 2
      then
         for I in 1 .. Call_Res.Received.Count loop
            Ignore_HC := IPC.Close (IPC.Carried_At (Call_Res.Received, I));
         end loop;
         Abort_Open;
         return;
      end if;

      CuBit.Memory_Loans.Map_Carried
        (Item         => IPC.Carried_At (Call_Res.Received, 1),
         Min_Bytes    => Min_Server,
         Writable     => False,
         Mem          => Server_Mem,
         Base         => Server_Base,
         Mapped_Bytes => Mapped_Bytes,
         OK           => Mapped_OK);
      if not Mapped_OK or else Mapped_Bytes < Min_Server then
         Ignore_HC := IPC.Close (IPC.Carried_At (Call_Res.Received, 2));
         Abort_Open;
         return;
      end if;

      Waker_Acc := IPC.Accept_Waker (IPC.Carried_At (Call_Res.Received, 2));
      if not Waker_Acc.OK then
         Abort_Open;
         return;
      end if;

      Conn.Ring_Server_Mem  := Server_Mem;
      Conn.Ring_Wait        := Client_Wait;
      Conn.Ring_Waker       := Waker_Acc.Value;
      Conn.Ring_Write_Base  :=
        Conn.Ring_Client_Loan.Base + Storage_Offset (VBP.Ring_Client_Arena_Off);
      Conn.Ring_Read_Base   :=
        Server_Base + Storage_Offset (VBP.Ring_Server_Arena_Off);
      Conn.Ring_Arena_Bytes := Data_Pages * Unsigned_64 (VBP.Ring_Page_Bytes);
      Conn.Ring_Tag         := 1;
      VBC.Attach_Client
        (Conn.Ring_Ch,
         Own_Region    => Conn.Ring_Client_Loan.Base,
         Server_Region => Server_Base);
      Conn.Ring_Active := True;
   end Try_Open_Backend_Ring;

   function Server_Ring_Alive (Conn : Backend_Connection) return Boolean is
      Desc : MO.Description;
   begin
      if not Conn.Ring_Active or else not MO.Valid (Conn.Ring_Server_Mem) then
         return False;
      end if;
      if MO.Describe (Conn.Ring_Server_Mem, MA.Handle_View, Desc) /= MA.Done then
         return False;
      end if;
      return (Desc.Flags and MA.Describe_Current) /= 0;
   end Server_Ring_Alive;

   procedure Call_Backend_Ring
     (Slot        : Backend_Slot;
      Op          : CVB.Op_Kind;
      W0          : Unsigned_64 := 0;
      W1          : Unsigned_64 := 0;
      W2          : Unsigned_64 := 0;
      W3          : Unsigned_64 := 0;
      Data_Len    : Unsigned_64 := 0;
      Reply       : out Message;
      Reply_Label : out Unsigned_32)
   is
      Conn      : Backend_Connection renames Backends (Slot);
      Tag       : constant VBC.Token := Conn.Ring_Tag;
      Req       : constant VBP.Ring_Request :=
        (Opcode   => Unsigned_32 (CVB.Contract (Op).Label),
         Flags    => 0,
         W0       => W0,
         W1       => W1,
         W2       => W2,
         W3       => W3,
         Data_Len => Data_Len,
         Reserved => 0);
      Submitted : Boolean := False;
      Ring_Peer : Boolean := False;
      Got       : Boolean := False;
      CQE       : VBC.Queues.Completion;
      Start_TSC : Unsigned_64;
      Wake_Out  : Unsigned_64;
      Wait_Out  : Unsigned_64;
      Now_Us      : Unsigned_64;
      Deadline    : Unsigned_64;
      Warned      : Boolean := False;
      Wait_Slices : Natural := 0;
   begin
      Reply := NULL_MESSAGE;
      if not Conn.Ring_Active then
         Reply_Label := REPLY_VOLUME_GONE;
         return;
      end if;
      Conn.Ring_Tag := (if Conn.Ring_Tag = VBC.Token'Last then 1 else Conn.Ring_Tag + 1);
      if not VBC.Can_Submit (Conn.Ring_Ch) then
         if not Server_Ring_Alive (Conn) then
            Close_Backend_Ring (Slot);
            Reply_Label := REPLY_VOLUME_GONE;
         else
            Reply_Label := REPLY_BUSY;
         end if;
         return;
      end if;
      VBC.Submit (Conn.Ring_Ch, Tag, Req, Submitted, Ring_Peer);
      if not Submitted then
         Reply_Label := REPLY_BUSY;
         return;
      end if;
      if Ring_Peer then
         Wake_Out := N.Wake (Conn.Ring_Waker);
         if Notification_ABI.Is_Status (Wake_Out) then
            Close_Backend_Ring (Slot);
            Reply_Label := REPLY_VOLUME_GONE;
            return;
         end if;
      end if;

      Start_TSC := CuBit.Busy_Poll.Now;
      loop
         if VBC.Completions_Waiting (Conn.Ring_Ch) then
            VBC.Reap (Conn.Ring_Ch, CQE, Got);
            if Got and then CQE.Tag = Tag then
               Reply.tag.label  := CQE.Answer.Reply_Label;
               Reply.tag.length := Unsigned_8 (Unsigned_32'Min (CQE.Answer.Word_Count, 4));
               Reply.words      := [0 => CQE.Answer.W0, 1 => CQE.Answer.W1,
                                    2 => CQE.Answer.W2, 3 => CQE.Answer.W3];
               Reply_Label      := CQE.Answer.Reply_Label;
               return;
            end if;
            Close_Backend_Ring (Slot);
            Reply_Label := REPLY_IO_ERROR;
            return;
         end if;

         if CuBit.Busy_Poll.Within (Start_TSC, Ring_Busy_Poll_Us) then
            CuBit.Barriers.Pause;
         else
            if not Server_Ring_Alive (Conn) then
               Close_Backend_Ring (Slot);
               Reply_Label := REPLY_VOLUME_GONE;
               return;
            end if;
            if VBC.Arm_For_Completions (Conn.Ring_Ch) then
               if not Server_Ring_Alive (Conn) then
                  VBC.Disarm_For_Completions (Conn.Ring_Ch);
                  Close_Backend_Ring (Slot);
                  Reply_Label := REPLY_VOLUME_GONE;
                  return;
               end if;
               Now_Us := CuBit.Monotonic.Microseconds;
               Deadline :=
                 (if Now_Us = CuBit.Monotonic.Unavailable_Us
                     or else Now_Us > N.Forever - 1 - Ring_Wait_Slice_Us
                  then N.Forever
                  else Now_Us + Ring_Wait_Slice_Us);
               Wait_Out := N.Wait (Conn.Ring_Wait, Deadline);
               VBC.Disarm_For_Completions (Conn.Ring_Ch);
               if Notification_ABI.Is_Status (Wait_Out) then
                  Close_Backend_Ring (Slot);
                  Reply_Label := REPLY_VOLUME_GONE;
                  return;
               elsif Wait_Out = 0
                 and then not VBC.Completions_Waiting (Conn.Ring_Ch)
               then
                  Wait_Slices := Wait_Slices + 1;
                  if not Warned then
                     Warned := True;
                     debugPrint ("FS: backend ring wait >5s op=" &
                                 CVB.Op_Kind'Image (Op) & ASCII.LF);
                  end if;
                  if Wait_Slices >= Max_Ring_Wait_Slices then
                     debugPrint ("FS: backend ring timed out after 30s op=" &
                                 CVB.Op_Kind'Image (Op) & ASCII.LF);
                     Close_Backend_Ring (Slot);
                     Reply_Label := REPLY_DEADLINE;
                     return;
                  end if;
               end if;
            end if;
            Start_TSC := CuBit.Busy_Poll.Now;
         end if;
      end loop;
   end Call_Backend_Ring;

   procedure Call_Backend_Plain
     (Fs          : Store;
      Op          : CVB.Op_Kind;
      W0          : Unsigned_64 := 0;
      W1          : Unsigned_64 := 0;
      W2          : Unsigned_64 := 0;
      W3          : Unsigned_64 := 0;
      Reply       : out Message;
      Reply_Label : out Unsigned_32)
   is
      Msg : Message;
      Tag : MessageTag;
   begin
      Reply := NULL_MESSAGE;
      if not Fs.Mounted or else Fs.ID = VBP.No_Mount
        or else not Backends (Fs.Slot).Connected
        or else not H.Valid (Backends (Fs.Slot).Endpoint)
      then
         Reply_Label := REPLY_VOLUME_GONE;
         return;
      end if;
      if Backends (Fs.Slot).Ring_Active then
         Call_Backend_Ring (Fs.Slot, Op, W0, W1, W2, W3, 0, Reply, Reply_Label);
         return;
      end if;
      Msg := Make_Req (Op, W0, W1, W2, W3);
      Tag := IPC.Call (Backends (Fs.Slot).Endpoint, Msg, Deadline_After (Backend_Call_Timeout_Ms));
      if Tag.label = REPLY_TIMEOUT then
         debugPrint ("FS: backend IPC timed out op=" & CVB.Op_Kind'Image (Op) & ASCII.LF);
         Reply_Label := REPLY_DEADLINE;
         return;
      elsif Tag.label = 0 then
         Reply_Label := REPLY_IO_ERROR;
         return;
      end if;
      Reply := Msg;
      Reply_Label := Tag.label;
   end Call_Backend_Plain;

   procedure Call_Backend_With_Loan
     (Fs          : Store;
      Op          : CVB.Op_Kind;
      W0          : Unsigned_64 := 0;
      W1          : Unsigned_64 := 0;
      W2          : Unsigned_64 := 0;
      W3          : Unsigned_64 := 0;
      Reply       : out Message;
      Reply_Label : out Unsigned_32;
      Data_Len    : Unsigned_64 := 0)
   is
      Req : constant Message := Make_Req (Op, W0, W1, W2, W3);
      OK  : Boolean := False;
   begin
      Reply := NULL_MESSAGE;
      if not Fs.Mounted or else Fs.ID = VBP.No_Mount
        or else not Backends (Fs.Slot).Connected
        or else not H.Valid (Backends (Fs.Slot).Endpoint)
      then
         Reply_Label := REPLY_VOLUME_GONE;
         return;
      end if;
      if Backends (Fs.Slot).Ring_Active then
         Call_Backend_Ring (Fs.Slot, Op, W0, W1, W2, W3, Data_Len, Reply, Reply_Label);
         return;
      end if;
      if not CuBit.Memory_Loans.Ready (Backends (Fs.Slot).Loan) then
         Reply_Label := REPLY_VOLUME_GONE;
         return;
      end if;
      CuBit.Memory_Loans.Call_Lending
        (Target   => Backends (Fs.Slot).Endpoint,
         Item     => Backends (Fs.Slot).Loan,
         Writable => F.Loan_Writable (CVB.Contract (Op).Loan),
         Request  => Req,
         Reply    => Reply,
         OK       => OK,
         Deadline => Deadline_After (Backend_Call_Timeout_Ms));
      if not OK then
         CuBit.Memory_Loans.Revoke_Peers (Backends (Fs.Slot).Loan);
         if Reply.tag.label = REPLY_TIMEOUT then
            debugPrint ("FS: backend loan IPC timed out op=" & CVB.Op_Kind'Image (Op) & ASCII.LF);
            Reply_Label := REPLY_DEADLINE;
         else
            Reply_Label := REPLY_IO_ERROR;
         end if;
         return;
      end if;
      Reply_Label := Reply.tag.label;
   end Call_Backend_With_Loan;

   procedure Write_String_To_Loan (Base : System.Address; Offset : Natural; Text : String) is
   begin
      if Text'Length > 0 then
         declare
            --  SEC-025: own write into caller-owned loan buffer before IPC send.
            Dst : String (1 .. Text'Length)
              with Import, Address => Base + Storage_Offset (Offset);
         begin
            Dst := Text;
         end;
      end if;
   end Write_String_To_Loan;

   procedure Read_Attr_From_Loan
     (Base            : System.Address;
      Attr            : out VBP.Object_Attr_Record;
      Valid           : out Boolean;
      Allow_No_Object : Boolean := False)
   is
      --  SEC-025: single-read snapshot from caller-owned loan after synchronous IPC reply.
      Src    : VBP.Object_Attr_Bytes_Array with Import, Address => Base;
      Copied : constant VBP.Object_Attr_Bytes_Array := Src;
   begin
      VBP.Decode_Object_Attr (Copied, Attr, Valid, Allow_No_Object => Allow_No_Object);
   end Read_Attr_From_Loan;

   procedure Register_Backend
     (Slot     : Backend_Slot;
      Endpoint : CuBit.Handles.Endpoint;
      OK       : out Boolean)
   is
      Loan_OK    : Boolean := True;
      Ignore_Cls : IPC.Close_Result;
   begin
      OK := False;
      if not H.Valid (Endpoint) then
         return;
      end if;
      if not CuBit.Memory_Loans.Ready (Backends (Slot).Loan) then
         CuBit.Memory_Loans.Create_Mapped (VBP.Loan_Pages, Backends (Slot).Loan, Loan_OK);
         if not Loan_OK then
            return;
         end if;
      end if;
      if H.Valid (Backends (Slot).Endpoint)
        and then Backends (Slot).Endpoint /= Endpoint
      then
         Close_Backend_Ring (Slot);
         Ignore_Cls := IPC.Close (Backends (Slot).Endpoint);
      end if;
      Backends (Slot).Endpoint  := Endpoint;
      Backends (Slot).Connected := True;
      Try_Open_Backend_Ring (Slot);
      OK := True;
   end Register_Backend;

   procedure Clear_Backend (Slot : Backend_Slot) is
      Ignore_Cls : IPC.Close_Result;
   begin
      Close_Backend_Ring (Slot);
      if H.Valid (Backends (Slot).Endpoint) then
         Ignore_Cls := IPC.Close (Backends (Slot).Endpoint);
      end if;
      Backends (Slot).Endpoint  := H.No_Endpoint;
      Backends (Slot).Connected := False;
   end Clear_Backend;

   function Backend_Present (Slot : Backend_Slot) return Boolean is
     (Backends (Slot).Connected and then H.Valid (Backends (Slot).Endpoint));

   function Backend_Endpoint (Slot : Backend_Slot) return CuBit.Handles.Endpoint is
     (Backends (Slot).Endpoint);

   function Any_Backend_Present return Boolean is
     (for some S in Backend_Slot => Backend_Present (S));

   procedure Mount_Volume
     (Fs             : out Store;
      Block_Ep       : CuBit.Handles.Endpoint;
      Volume_Key     : Unsigned_64;
      Transfer_Pages : Unsigned_64;
      Window         : Fs_Partitions.Volume_Window;
      Result         : out Volume_Admission.Admission_Result)
   is
      Tried_Any     : Boolean := False;
      Saw_Invalid   : Boolean := False;
      Saw_IO        : Boolean := False;
      Saw_No_Space  : Boolean := False;
   begin
      Fs := (others => <>);
      Result := Volume_Admission.No_Device;
      if not H.Valid (Block_Ep) then
         return;
      end if;

      for Slot in Backend_Slot loop
         if Backend_Present (Slot) then
            Tried_Any := True;
            declare
               Req : Message := Make_Req
                 (CVB.Op_Mount,
                  W0 => Volume_Key,
                  W1 => Window.First,
                  W2 => Window.Blocks,
                  W3 => Transfer_Pages);
               Res : constant IPC.Call_Result :=
                 IPC.Call_With
                   (Target   => Backends (Slot).Endpoint,
                    Msg      => Req,
                    Deadline => Deadline_After (Backend_Call_Timeout_Ms),
                    Handles  => [1 => IPC.Copied (H.Copy (Block_Ep, H.Read_Write))],
                    Capacity => 0);
            begin
               if not Res.Answered then
                  Saw_IO := True;
               elsif Res.Tag.label = REPLY_OK and then Res.Tag.length >= 3 then
                  declare
                     Kind  : VBP.Backend_Kind := VBP.Backend_Ext2;
                     Flags : Unsigned_32 := 0;
                     BSize : Unsigned_32 := 4_096;
                     Valid : Boolean := False;
                  begin
                     VBP.Unpack_Mount_Info (Req.words (2), Kind, Flags, BSize, Valid);
                     if Valid and then Req.words (0) /= 0 and then Req.words (1) /= 0 then
                        Fs :=
                          (Mounted        => True,
                           Slot           => Slot,
                           Kind           => Kind,
                           ID             => VBP.Mount_ID (Req.words (0)),
                           Root_ID        => VBP.Volume_Object_ID (Req.words (1)),
                           Block_Size     => BSize,
                           Flags          => Flags,
                           Transfer_Pages => Transfer_Pages,
                           Quarantined    => (Flags and VBP.Flag_Read_Only) /= 0);
                        Invalidate_All_Caches;
                        Result := Volume_Admission.Admitted;
                        return;
                     end if;
                     Saw_Invalid := True;
                  end;
               elsif Res.Tag.label = VBP.REPLY_UNSUPPORTED_FS then
                  null; --  Try next backend.
               elsif Res.Tag.label = REPLY_MALFORMED_FILESYSTEM then
                  Saw_Invalid := True;
                  exit;
               elsif Res.Tag.label = REPLY_NO_SPACE then
                  Saw_No_Space := True;
                  exit;
               else
                  Saw_IO := True;
                  exit;
               end if;
            end;
         end if;
      end loop;

      if not Tried_Any then
         Result := Volume_Admission.Provider_Not_Ready;
      elsif Saw_No_Space then
         Result := Volume_Admission.Insufficient_Resources;
      elsif Saw_Invalid then
         Result := Volume_Admission.Invalid_Filesystem;
      elsif Saw_IO then
         Result := Volume_Admission.Device_Error;
      else
         Result := Volume_Admission.Unsupported_Filesystem;
      end if;
   end Mount_Volume;

   procedure Rebind_Volume
     (Fs           : in out Store;
      New_Block_Ep : CuBit.Handles.Endpoint;
      Reply_Label  : out Unsigned_32)
   is
      Req : Message;
      Res : IPC.Call_Result;
   begin
      if not Fs.Mounted or else Fs.ID = VBP.No_Mount
        or else not Backend_Present (Fs.Slot)
      then
         Reply_Label := REPLY_VOLUME_GONE;
         return;
      elsif not H.Valid (New_Block_Ep) then
         Reply_Label := REPLY_ERR;
         return;
      end if;
      Req := Make_Req (CVB.Op_Rebind, W0 => Unsigned_64 (Fs.ID));
      Res := IPC.Call_With
        (Target   => Backends (Fs.Slot).Endpoint,
         Msg      => Req,
         Deadline => Deadline_After (Backend_Call_Timeout_Ms),
         Handles  => [1 => IPC.Copied (H.Copy (New_Block_Ep, H.Read_Write))],
         Capacity => 0);
      if not Res.Answered then
         Reply_Label :=
           (if Res.Tag.label = REPLY_TIMEOUT then REPLY_DEADLINE else REPLY_IO_ERROR);
         return;
      end if;
      Reply_Label := Res.Tag.label;
      if Reply_Label = REPLY_OK then
         Invalidate_All_Caches;
      end if;
   end Rebind_Volume;

   procedure Flush_Volume
     (Fs          : in out Store;
      Mode        : Unsigned_64;
      Dirty       : out Boolean;
      Reply_Label : out Unsigned_32)
   is
      Rep : Message;
   begin
      Dirty := False;
      Call_Backend_Plain
        (Fs, CVB.Op_Flush_Volume,
         W0 => Unsigned_64 (Fs.ID),
         W1 => Mode,
         Reply => Rep, Reply_Label => Reply_Label);
      if Rep.tag.length >= 1 then
         Dirty := Rep.words (0) /= 0;
      end if;
      if Mode = VBP.Flush_Retire and then Reply_Label = REPLY_OK then
         Invalidate_All_Caches;
         Fs.Quarantined := True;
         Fs.Mounted     := False;
      elsif Mode = VBP.Flush_Detach_Clean and then Reply_Label = REPLY_OK then
         Invalidate_All_Caches;
         Fs.Quarantined := True;
      end if;
   end Flush_Volume;

   procedure Retire_Volume (Fs : in out Store) is
      Dirty  : Boolean;
      Ignore : Unsigned_32;
   begin
      Invalidate_All_Caches;
      if Fs.Mounted and then Backend_Present (Fs.Slot) then
         Flush_Volume (Fs, VBP.Flush_Retire, Dirty, Ignore);
      end if;
      Fs.Quarantined := True;
      Fs.Mounted     := False;
   end Retire_Volume;

   procedure Restore_Mount
     (Fs             : out Store;
      Kind           : VBP.Backend_Kind;
      ID             : VBP.Mount_ID;
      Transfer_Pages : Unsigned_64;
      OK             : out Boolean)
   is
      Slot      : constant Backend_Slot := Slot_Of_Kind (Kind);
      Stat      : VBP.Volume_Stat_Record;
      Root_Attr : VBP.Object_Attr_Record;
      Lbl       : Unsigned_32;
   begin
      OK := False;
      Fs := (others => <>);
      if ID = VBP.No_Mount or else not Backend_Present (Slot) then
         return;
      end if;
      Fs :=
        (Mounted        => True,
         Slot           => Slot,
         Kind           => Kind,
         ID             => ID,
         Root_ID        => VBP.No_Object,
         Block_Size     => 4_096,
         Flags          => 0,
         Transfer_Pages => Transfer_Pages,
         Quarantined    => False);
      Stat_Volume (Fs, Stat, Lbl);
      if Lbl /= REPLY_OK then
         Fs := (others => <>);
         return;
      end if;
      Fs.Block_Size  := Stat.Block_Size;
      Fs.Flags       := Stat.Flags;
      Fs.Quarantined := (Stat.Flags and VBP.Flag_Read_Only) /= 0;
      Lookup_Path (Fs, "", Root_Attr, Lbl);
      if Lbl = REPLY_OK then
         Fs.Root_ID := Root_Attr.Object_ID;
      end if;
      OK := True;
   end Restore_Mount;

   procedure Stat_Volume
     (Fs          : Store;
      Stat        : out VBP.Volume_Stat_Record;
      Reply_Label : out Unsigned_32)
   is
      Rep : Message;
   begin
      Stat := (others => <>);
      Call_Backend_With_Loan
        (Fs, CVB.Op_Stat_Volume,
         W0 => Unsigned_64 (Fs.ID),
         Reply => Rep, Reply_Label => Reply_Label);
      if Reply_Label = REPLY_OK then
         declare
            --  SEC-025: single-read snapshot from caller-owned loan or ring arena.
            Src    : VBP.Volume_Stat_Bytes_Array
              with Import, Address => Output_Base (Fs.Slot);
            Copied : constant VBP.Volume_Stat_Bytes_Array := Src;
            Dec_OK : Boolean;
         begin
            VBP.Decode_Volume_Stat (Copied, Stat, Dec_OK);
            if not Dec_OK then
               Reply_Label := REPLY_IO_ERROR;
            end if;
         end;
      end if;
   end Stat_Volume;

   function Uses_Path_Cache (Fs : Store) return Boolean is
     (Fs.Mounted and then Fs.Kind /= VBP.Backend_FAT32);

   procedure Cache_Remember_Path
     (Fs   : Store;
      Path : String;
      Attr : VBP.Object_Attr_Record)
   is
   begin
      if Uses_Path_Cache (Fs) then
         Path_Cache_Put (Fs.ID, Path, Attr);
      elsif Fs.Mounted then
         Obj_Cache_Put (Fs.ID, Attr);
      end if;
   end Cache_Remember_Path;

   procedure Lookup_Dir_ID
     (Fs          : Store;
      Path        : String;
      Dir_ID      : out VBP.Volume_Object_ID;
      Reply_Label : out Unsigned_32)
   is
      Cached_ID : VBP.Volume_Object_ID;
      Is_Dir    : Boolean;
      Hit       : Boolean;
      Attr      : VBP.Object_Attr_Record;
   begin
      Dir_ID := VBP.No_Object;
      if not Fs.Mounted or else not Backend_Present (Fs.Slot) then
         Reply_Label := REPLY_VOLUME_GONE;
         return;
      end if;
      if Uses_Path_Cache (Fs) then
         Path_Cache_Find (Fs.ID, Path, Cached_ID, Is_Dir, Hit);
         if Hit and then Is_Dir and then Cached_ID /= VBP.No_Object then
            Dir_ID      := Cached_ID;
            Reply_Label := REPLY_OK;
            return;
         end if;
      end if;
      Lookup_Path (Fs, Path, Attr, Reply_Label);
      if Reply_Label = REPLY_OK then
         Dir_ID := Attr.Object_ID;
      end if;
   end Lookup_Dir_ID;

   procedure Lookup_Path
     (Fs          : Store;
      Path        : String;
      Attr        : out VBP.Object_Attr_Record;
      Reply_Label : out Unsigned_32)
   is
      Rep       : Message;
      Cached_ID : VBP.Volume_Object_ID;
      Is_Dir    : Boolean;
      P_Hit     : Boolean;
      O_Hit     : Boolean;
   begin
      Attr := VBP.Null_Object_Attr;
      if not Fs.Mounted or else not Backend_Present (Fs.Slot) then
         Reply_Label := REPLY_VOLUME_GONE;
         return;
      elsif Path'Length > MAXIMUM_PATH_BYTES then
         Reply_Label := REPLY_ERR;
         return;
      end if;
      if Uses_Path_Cache (Fs) then
         Path_Cache_Find (Fs.ID, Path, Cached_ID, Is_Dir, P_Hit);
         if P_Hit then
            Obj_Cache_Get (Fs.ID, Cached_ID, Attr, O_Hit);
            if O_Hit then
               Reply_Label := REPLY_OK;
               return;
            end if;
         end if;
      end if;
      Write_String_To_Loan (Input_Base (Fs.Slot), 0, Path);
      Call_Backend_With_Loan
        (Fs, CVB.Op_Lookup_Path,
         W0 => Unsigned_64 (Fs.ID),
         W1 => Unsigned_64 (Path'Length),
         Reply => Rep, Reply_Label => Reply_Label,
         Data_Len => Unsigned_64 (Path'Length));
      if Reply_Label = REPLY_OK then
         declare
            Dec_OK : Boolean;
         begin
            Read_Attr_From_Loan (Output_Base (Fs.Slot), Attr, Dec_OK);
            if not Dec_OK then
               Attr        := VBP.Null_Object_Attr;
               Reply_Label := REPLY_IO_ERROR;
            elsif Uses_Path_Cache (Fs) then
               Path_Cache_Put (Fs.ID, Path, Attr);
            else
               Obj_Cache_Put (Fs.ID, Attr);
            end if;
         end;
      end if;
   end Lookup_Path;

   procedure Lookup_Child
     (Fs          : Store;
      Dir_ID      : VBP.Volume_Object_ID;
      Name        : String;
      Attr        : out VBP.Object_Attr_Record;
      Reply_Label : out Unsigned_32)
   is
      Rep : Message;
   begin
      Attr := VBP.Null_Object_Attr;
      if not Fs.Mounted or else not Backend_Present (Fs.Slot) then
         Reply_Label := REPLY_VOLUME_GONE;
         return;
      elsif Name'Length not in 1 .. VBP.Max_Name_Bytes then
         Reply_Label := REPLY_ERR;
         return;
      end if;
      Write_String_To_Loan (Input_Base (Fs.Slot), 0, Name);
      Call_Backend_With_Loan
        (Fs, CVB.Op_Lookup_Child,
         W0 => Unsigned_64 (Fs.ID),
         W1 => Unsigned_64 (Dir_ID),
         W2 => Unsigned_64 (Name'Length),
         Reply => Rep, Reply_Label => Reply_Label,
         Data_Len => Unsigned_64 (Name'Length));
      if Reply_Label = REPLY_OK then
         declare
            Dec_OK : Boolean;
         begin
            Read_Attr_From_Loan (Output_Base (Fs.Slot), Attr, Dec_OK);
            if not Dec_OK then
               Attr        := VBP.Null_Object_Attr;
               Reply_Label := REPLY_IO_ERROR;
            end if;
         end;
      end if;
   end Lookup_Child;

   procedure Stat_Object
     (Fs          : Store;
      Obj_ID      : VBP.Volume_Object_ID;
      Attr        : out VBP.Object_Attr_Record;
      Reply_Label : out Unsigned_32)
   is
      Rep : Message;
      Hit : Boolean;
   begin
      Attr := VBP.Null_Object_Attr;
      if Fs.Mounted then
         Obj_Cache_Get (Fs.ID, Obj_ID, Attr, Hit);
         if Hit then
            Reply_Label := REPLY_OK;
            return;
         end if;
      end if;
      Call_Backend_With_Loan
        (Fs, CVB.Op_Stat_Object,
         W0 => Unsigned_64 (Fs.ID),
         W1 => Unsigned_64 (Obj_ID),
         Reply => Rep, Reply_Label => Reply_Label);
      if Reply_Label = REPLY_OK then
         declare
            Dec_OK : Boolean;
         begin
            Read_Attr_From_Loan (Output_Base (Fs.Slot), Attr, Dec_OK);
            if not Dec_OK then
               Attr        := VBP.Null_Object_Attr;
               Reply_Label := REPLY_IO_ERROR;
            else
               Obj_Cache_Put (Fs.ID, Attr);
            end if;
         end;
      end if;
   end Stat_Object;

   procedure Read_Dir
     (Fs          : Store;
      Dir_ID      : VBP.Volume_Object_ID;
      Cursor      : Unsigned_64;
      Want_Stat   : Boolean;
      Entries     : out Dir_Entry_Batch;
      Count       : out Natural;
      Next_Cursor : out Unsigned_64;
      At_End      : out Boolean;
      Reply_Label : out Unsigned_32)
   is
      Rep   : Message;
      Flags : constant Unsigned_64 := (if Want_Stat then VBP.Read_Dir_Want_Stat else 0);
   begin
      Count       := 0;
      Next_Cursor := Cursor;
      At_End      := False;
      Call_Backend_With_Loan
        (Fs, CVB.Op_Read_Dir,
         W0 => Unsigned_64 (Fs.ID),
         W1 => Unsigned_64 (Dir_ID),
         W2 => Cursor,
         W3 => Flags,
         Reply => Rep, Reply_Label => Reply_Label);
      if Reply_Label = REPLY_OK and then Rep.tag.length >= 3 then
         Count := Natural'Min (Natural (Rep.words (0)), VBP.Max_Dir_Batch);
         Next_Cursor := Rep.words (1);
         At_End := Rep.words (2) /= 0;
         declare
            Base   : constant System.Address := Output_Base (Fs.Slot);
            Dec_OK : Boolean;
         begin
            for I in 1 .. Count loop
               declare
                  --  SEC-025: single-read snapshot of packed entry from caller loan.
                  Src    : VBP.Dir_Entry_Bytes_Array
                    with Import,
                         Address => Base + Storage_Offset ((I - 1) * VBP.Backend_Dir_Entry_Bytes);
                  Copied : constant VBP.Dir_Entry_Bytes_Array := Src;
               begin
                  VBP.Decode_Dir_Entry (Copied, Entries (I), Dec_OK);
                  if not Dec_OK then
                     Count       := 0;
                     At_End      := False;
                     Reply_Label := REPLY_IO_ERROR;
                     return;
                  end if;
               end;
            end loop;
         end;
      end if;
   end Read_Dir;

   procedure Read_Dir_Pages
     (Fs              : Store;
      Dir_ID          : VBP.Volume_Object_ID;
      Object_Prefix   : Unsigned_64;
      Resume_Prefix   : Unsigned_64;
      Namespace_Stamp : Unsigned_64;
      Cursor          : in out Unsigned_64;
      Target          : System.Address;
      Max_Pages       : Positive;
      Filled          : out Natural;
      At_End          : out Boolean;
      Supported       : out Boolean;
      Reply_Label     : out Unsigned_32)
   is
      Rep   : Message;
      Limit : constant Natural :=
        Natural (Unsigned_64'Min
          (Unsigned_64 (Max_Pages),
           Transfer_Chunk_Limit (Fs.Slot) / Unsigned_64 (VBP.Ring_Page_Bytes)));
   begin
      Filled      := 0;
      At_End      := False;
      Supported   := False;
      Reply_Label := REPLY_UNSUPPORTED_OBJECT;
      if not Fs.Mounted or else not Backend_Present (Fs.Slot) or else Limit = 0 then
         return;
      end if;
      declare
         type Input_Words is array (0 .. 2) of Unsigned_64;
         --  SEC-025: own write into client-owned ring arena or loan buffer.
         In_W : Input_Words with Import, Address => Input_Base (Fs.Slot);
      begin
         In_W := [0 => Object_Prefix, 1 => Resume_Prefix, 2 => Namespace_Stamp];
      end;
      Call_Backend_With_Loan
        (Fs, CVB.Op_Read_Dir_Pages,
         W0 => Unsigned_64 (Fs.ID),
         W1 => Unsigned_64 (Dir_ID),
         W2 => Cursor,
         W3 => Unsigned_64 (Limit),
         Reply => Rep, Reply_Label => Reply_Label,
         Data_Len => Unsigned_64 (VBP.Read_Dir_Pages_Input_Bytes));
      if Reply_Label = REPLY_UNSUPPORTED_OBJECT then
         Supported := False;
         return;
      end if;
      Supported := True;
      if Reply_Label = REPLY_OK and then Rep.tag.length >= 3 then
         declare
            Count_Pages  : constant Natural := Natural'Min (Natural (Rep.words (0)), Limit);
            Out_Cursor   : constant Unsigned_64 := Rep.words (1);
            Out_End      : constant Boolean := Rep.words (2) /= 0;
            Want_Vol_Tag : constant Unsigned_64 := Shift_Right (Object_Prefix, 56);
            Want_Res_Hi  : constant Unsigned_64 := Resume_Prefix and 16#FFFF_FFFF_0000_0000#;
            Base         : constant System.Address := Output_Base (Fs.Slot);
         begin
            --  Validate every backend-packed Directory.Page.V2 against our
            --  SPARK-proved checker and volume/directory prefixes before
            --  publishing to the client buffer.
            for P in 0 .. Count_Pages - 1 loop
               declare
                  Page_Valid  : Boolean := False;
                  Entry_Cnt   : DP.Entry_Count := 0;
                  Used_B      : DP.Used_Bytes := DP.Header_Bytes;
                  Page_End    : Boolean := False;
                  Page_Resume : Unsigned_64 := 0;
                  Page_Stamp  : Unsigned_64 := 0;
                  Off         : Natural := DP.Header_Bytes;
                  Next_Off    : Natural := DP.Header_Bytes;
                  Obj_Word    : Unsigned_64 := 0;
                  Kind_B      : Unsigned_8 := 0;
                  Name_Off    : Natural := 0;
                  Name_Len    : DP.Name_Length := 0;
                  Meta_OK     : Boolean := False;
                  --  SEC-025: single-read snapshot of backend-produced page into private BSS.
                  Src_Page    : DP.Page
                    with Import, Address => Base + Storage_Offset (P * DP.Page_Bytes);
                  --  SEC-025: own write of verified page into client target buffer.
                  Dst_Page    : DP.Page
                    with Import, Address => Target + Storage_Offset (P * DP.Page_Bytes);
               begin
                  Scratch_Dir_Page := Src_Page;
                  DP.Check
                    (Scratch_Dir_Page, Page_Valid, Entry_Cnt, Used_B,
                     Page_End, Page_Resume, Page_Stamp);
                  if not Page_Valid
                    or else Page_Stamp /= Namespace_Stamp
                    or else (Page_Resume and 16#FFFF_FFFF_0000_0000#) /= Want_Res_Hi
                  then
                     Filled      := 0;
                     At_End      := False;
                     Reply_Label := REPLY_IO_ERROR;
                     return;
                  end if;
                  for E in 1 .. Entry_Cnt loop
                     DP.Get_Entry_Meta
                       (Scratch_Dir_Page, Off, Used_B,
                        Obj_Word, Kind_B, Name_Off, Name_Len, Next_Off, Meta_OK);
                     if not Meta_OK or else Shift_Right (Obj_Word, 56) /= Want_Vol_Tag then
                        Filled      := 0;
                        At_End      := False;
                        Reply_Label := REPLY_IO_ERROR;
                        return;
                     end if;
                     Off := Next_Off;
                  end loop;
                  Dst_Page := Scratch_Dir_Page;
               end;
            end loop;
            Filled := Count_Pages;
            Cursor := Out_Cursor;
            At_End := Out_End;
         end;
      end if;
   end Read_Dir_Pages;

   procedure Read_Data
     (Fs          : Store;
      Obj_ID      : VBP.Volume_Object_ID;
      Offset      : Unsigned_64;
      Target      : System.Address;
      Count       : Unsigned_64;
      Bytes_Read  : out Unsigned_64;
      Reply_Label : out Unsigned_32)
   is
      Done_Total : Unsigned_64 := 0;
      Remaining  : Unsigned_64 := Count;
   begin
      Bytes_Read  := 0;
      Reply_Label := REPLY_OK;
      if Count = 0 then
         return;
      end if;
      if not Fs.Mounted or else not Backend_Present (Fs.Slot) then
         Reply_Label := REPLY_VOLUME_GONE;
         return;
      end if;
      while Remaining > 0 loop
         declare
            Chunk : constant Unsigned_64 :=
              Unsigned_64'Min (Remaining, Transfer_Chunk_Limit (Fs.Slot));
            Rep   : Message;
            Got   : Unsigned_64 := 0;
         begin
            Call_Backend_With_Loan
              (Fs, CVB.Op_Read_Data,
               W0 => Unsigned_64 (Fs.ID),
               W1 => Unsigned_64 (Obj_ID),
               W2 => Offset + Done_Total,
               W3 => Chunk,
               Reply => Rep, Reply_Label => Reply_Label);
            if Rep.tag.length >= 1 then
               Got := Unsigned_64'Min (Rep.words (0), Chunk);
            end if;
            if Got > 0 then
               declare
                  N   : constant Natural := Natural (Got);
                  --  SEC-025: single-read snapshot from caller-owned loan or ring arena.
                  Src : VBP.Byte_Buffer (0 .. N - 1)
                    with Import, Address => Output_Base (Fs.Slot);
                  --  SEC-025: own copy into caller-supplied target buffer.
                  Dst : VBP.Byte_Buffer (0 .. N - 1)
                    with Import, Address => Target + Storage_Offset (Done_Total);
               begin
                  Dst := Src;
               end;
               Done_Total := Done_Total + Got;
               Remaining  := Remaining - Got;
            end if;
            exit when Reply_Label /= REPLY_OK or else Got < Chunk;
         end;
      end loop;
      Bytes_Read := Done_Total;
   end Read_Data;

   procedure Write_Data
     (Fs            : Store;
      Obj_ID        : VBP.Volume_Object_ID;
      Offset        : Unsigned_64;
      Source        : System.Address;
      Count         : Unsigned_64;
      Bytes_Written : out Unsigned_64;
      New_Size      : out Unsigned_64;
      New_Mtime     : out Unsigned_64;
      Reply_Label   : out Unsigned_32)
   is
      Done_Total : Unsigned_64 := 0;
      Remaining  : Unsigned_64 := Count;
   begin
      Bytes_Written := 0;
      New_Size      := 0;
      New_Mtime     := 0;
      Reply_Label   := REPLY_OK;
      if Count = 0 then
         return;
      end if;
      if not Fs.Mounted or else not Backend_Present (Fs.Slot) then
         Reply_Label := REPLY_VOLUME_GONE;
         return;
      end if;
      while Remaining > 0 loop
         declare
            Chunk : constant Unsigned_64 :=
              Unsigned_64'Min (Remaining, Transfer_Chunk_Limit (Fs.Slot));
            N     : constant Natural := Natural (Chunk);
            Rep   : Message;
            Done  : Unsigned_64 := 0;
         begin
            declare
               --  SEC-025: single-read snapshot of source write buffer.
               Src : VBP.Byte_Buffer (0 .. N - 1)
                 with Import, Address => Source + Storage_Offset (Done_Total);
               --  SEC-025: own write into caller-owned loan or ring arena.
               Dst : VBP.Byte_Buffer (0 .. N - 1)
                 with Import, Address => Input_Base (Fs.Slot);
            begin
               Dst := Src;
            end;
            Call_Backend_With_Loan
              (Fs, CVB.Op_Write_Data,
               W0 => Unsigned_64 (Fs.ID),
               W1 => Unsigned_64 (Obj_ID),
               W2 => Offset + Done_Total,
               W3 => Chunk,
               Reply => Rep, Reply_Label => Reply_Label,
               Data_Len => Chunk);
            if Rep.tag.length >= 3 then
               Done      := Unsigned_64'Min (Rep.words (0), Chunk);
               New_Size  := Rep.words (1);
               New_Mtime := Rep.words (2);
            elsif Rep.tag.length >= 1 then
               Done := Unsigned_64'Min (Rep.words (0), Chunk);
            end if;
            Done_Total := Done_Total + Done;
            Remaining  := Remaining - Done;
            exit when Reply_Label /= REPLY_OK or else Done < Chunk;
         end;
      end loop;
      Bytes_Written := Done_Total;
      if Reply_Label in REPLY_RECOVERY_REQUIRED | REPLY_IO_ERROR | REPLY_VOLUME_GONE then
         Invalidate_All_Caches;
      elsif Done_Total > 0 or else Reply_Label = REPLY_OK then
         Obj_Cache_Update_Write (Fs.ID, Obj_ID, New_Size, New_Mtime);
      end if;
   end Write_Data;

   procedure Create_File
     (Fs          : Store;
      Dir_ID      : VBP.Volume_Object_ID;
      Name        : String;
      Attr        : out VBP.Object_Attr_Record;
      Reply_Label : out Unsigned_32)
   is
      Rep : Message;
   begin
      Attr := VBP.Null_Object_Attr;
      if not Fs.Mounted or else not Backend_Present (Fs.Slot) then
         Reply_Label := REPLY_VOLUME_GONE;
         return;
      elsif Name'Length not in 1 .. VBP.Max_Name_Bytes then
         Reply_Label := REPLY_ERR;
         return;
      end if;
      Write_String_To_Loan (Input_Base (Fs.Slot), 0, Name);
      Call_Backend_With_Loan
        (Fs, CVB.Op_Create_File,
         W0 => Unsigned_64 (Fs.ID),
         W1 => Unsigned_64 (Dir_ID),
         W2 => Unsigned_64 (Name'Length),
         Reply => Rep, Reply_Label => Reply_Label,
         Data_Len => Unsigned_64 (Name'Length));
      if Reply_Label = REPLY_OK then
         Obj_Cache_Invalidate (Fs.ID, Dir_ID);
         declare
            Dec_OK : Boolean;
         begin
            Read_Attr_From_Loan (Output_Base (Fs.Slot), Attr, Dec_OK);
            if not Dec_OK then
               Attr        := VBP.Null_Object_Attr;
               Reply_Label := REPLY_IO_ERROR;
            else
               Obj_Cache_Put (Fs.ID, Attr);
            end if;
         end;
      end if;
   end Create_File;

   procedure Resize_File
     (Fs          : Store;
      Obj_ID      : VBP.Volume_Object_ID;
      New_Size    : Unsigned_64;
      Attr        : out VBP.Object_Attr_Record;
      Reply_Label : out Unsigned_32)
   is
      Rep : Message;
   begin
      Attr := VBP.Null_Object_Attr;
      Call_Backend_With_Loan
        (Fs, CVB.Op_Resize_File,
         W0 => Unsigned_64 (Fs.ID),
         W1 => Unsigned_64 (Obj_ID),
         W2 => New_Size,
         Reply => Rep, Reply_Label => Reply_Label);
      if Reply_Label = REPLY_OK then
         declare
            Dec_OK : Boolean;
         begin
            Read_Attr_From_Loan (Output_Base (Fs.Slot), Attr, Dec_OK);
            if not Dec_OK then
               Attr        := VBP.Null_Object_Attr;
               Reply_Label := REPLY_IO_ERROR;
            else
               Obj_Cache_Put (Fs.ID, Attr);
            end if;
         end;
      end if;
   end Resize_File;

   procedure Unlink_Path
     (Fs            : Store;
      Path          : String;
      Keep_Orphan   : Boolean;
      Unlinked_Attr : out VBP.Object_Attr_Record;
      Reply_Label   : out Unsigned_32)
   is
      Rep    : Message;
      Dec_OK : Boolean;
   begin
      Unlinked_Attr := VBP.Null_Object_Attr;
      if not Fs.Mounted or else not Backend_Present (Fs.Slot) then
         Reply_Label := REPLY_VOLUME_GONE;
         return;
      elsif Path'Length not in 1 .. MAXIMUM_PATH_BYTES then
         Reply_Label := REPLY_ERR;
         return;
      end if;
      Write_String_To_Loan (Input_Base (Fs.Slot), 0, Path);
      Call_Backend_With_Loan
        (Fs, CVB.Op_Unlink,
         W0 => Unsigned_64 (Fs.ID),
         W1 => (if Keep_Orphan then 1 else 0),
         W2 => Unsigned_64 (Path'Length),
         Reply => Rep, Reply_Label => Reply_Label,
         Data_Len => Unsigned_64 (Path'Length));
      if Reply_Label = REPLY_OK then
         Path_Cache_Remove (Fs.ID, Path);
         Read_Attr_From_Loan
           (Output_Base (Fs.Slot), Unlinked_Attr, Dec_OK, Allow_No_Object => True);
         if not Dec_OK then
            Unlinked_Attr := VBP.Null_Object_Attr;
         elsif Unlinked_Attr.Object_ID /= VBP.No_Object then
            Obj_Cache_Invalidate (Fs.ID, Unlinked_Attr.Object_ID);
         end if;
      elsif Reply_Label in REPLY_RECOVERY_REQUIRED | REPLY_IO_ERROR | REPLY_VOLUME_GONE then
         Invalidate_All_Caches;
      end if;
   end Unlink_Path;

   procedure Reclaim_Object
     (Fs          : Store;
      Obj_ID      : VBP.Volume_Object_ID;
      Reply_Label : out Unsigned_32)
   is
      Rep : Message;
   begin
      Obj_Cache_Invalidate (Fs.ID, Obj_ID);
      Call_Backend_Plain
        (Fs, CVB.Op_Reclaim_Object,
         W0 => Unsigned_64 (Fs.ID),
         W1 => Unsigned_64 (Obj_ID),
         Reply => Rep, Reply_Label => Reply_Label);
   end Reclaim_Object;

   procedure Rename_Path
     (Fs            : Store;
      Old_Path      : String;
      New_Path      : String;
      Keep_Replaced : Boolean;
      Replaced_Attr : out VBP.Object_Attr_Record;
      Reply_Label   : out Unsigned_32)
   is
      Rep    : Message;
      Dec_OK : Boolean;
   begin
      Replaced_Attr := VBP.Null_Object_Attr;
      if not Fs.Mounted or else not Backend_Present (Fs.Slot) then
         Reply_Label := REPLY_VOLUME_GONE;
         return;
      elsif Old_Path'Length not in 1 .. MAXIMUM_PATH_BYTES
        or else New_Path'Length not in 1 .. MAXIMUM_PATH_BYTES
      then
         Reply_Label := REPLY_ERR;
         return;
      end if;
      Write_String_To_Loan (Input_Base (Fs.Slot), 0, Old_Path);
      Write_String_To_Loan (Input_Base (Fs.Slot), Old_Path'Length, New_Path);
      Call_Backend_With_Loan
        (Fs, CVB.Op_Rename,
         W0 => Unsigned_64 (Fs.ID),
         W1 => Unsigned_64 (Old_Path'Length),
         W2 => Unsigned_64 (New_Path'Length),
         W3 => (if Keep_Replaced then 1 else 0),
         Reply => Rep, Reply_Label => Reply_Label,
         Data_Len => Unsigned_64 (Old_Path'Length + New_Path'Length));
      if Reply_Label = REPLY_OK then
         Invalidate_All_Caches;
         Read_Attr_From_Loan
           (Output_Base (Fs.Slot), Replaced_Attr, Dec_OK, Allow_No_Object => True);
         if not Dec_OK then
            Replaced_Attr := VBP.Null_Object_Attr;
         end if;
      elsif Reply_Label in REPLY_RECOVERY_REQUIRED | REPLY_IO_ERROR | REPLY_VOLUME_GONE then
         Invalidate_All_Caches;
      end if;
   end Rename_Path;

   procedure Make_Directory
     (Fs            : Store;
      Path          : String;
      Created_ID    : out VBP.Volume_Object_ID;
      Parent_Failed : out Boolean;
      Reply_Label   : out Unsigned_32)
   is
      Rep : Message;
   begin
      Created_ID    := VBP.No_Object;
      Parent_Failed := False;
      if not Fs.Mounted or else not Backend_Present (Fs.Slot) then
         Reply_Label := REPLY_VOLUME_GONE;
         return;
      elsif Path'Length not in 1 .. MAXIMUM_PATH_BYTES then
         Reply_Label := REPLY_ERR;
         return;
      end if;
      Write_String_To_Loan (Input_Base (Fs.Slot), 0, Path);
      Call_Backend_With_Loan
        (Fs, CVB.Op_Mkdir,
         W0 => Unsigned_64 (Fs.ID),
         W1 => Unsigned_64 (Path'Length),
         Reply => Rep, Reply_Label => Reply_Label,
         Data_Len => Unsigned_64 (Path'Length));
      if Reply_Label = REPLY_OK
        or else Reply_Label in REPLY_RECOVERY_REQUIRED | REPLY_IO_ERROR | REPLY_VOLUME_GONE
      then
         --  Refresh parent directory nlink/mtime in Obj_Cache (O(1) epoch bump).
         Invalidate_All_Caches;
      end if;
      if Rep.tag.length >= 2 then
         Created_ID    := VBP.Volume_Object_ID (Rep.words (0));
         Parent_Failed := Rep.words (1) /= 0;
      end if;
   end Make_Directory;

   procedure Remove_Directory
     (Fs          : Store;
      Path        : String;
      Removed_ID  : out VBP.Volume_Object_ID;
      Reply_Label : out Unsigned_32)
   is
      Rep : Message;
   begin
      Removed_ID := VBP.No_Object;
      if not Fs.Mounted or else not Backend_Present (Fs.Slot) then
         Reply_Label := REPLY_VOLUME_GONE;
         return;
      elsif Path'Length not in 1 .. MAXIMUM_PATH_BYTES then
         Reply_Label := REPLY_ERR;
         return;
      end if;
      Write_String_To_Loan (Input_Base (Fs.Slot), 0, Path);
      Call_Backend_With_Loan
        (Fs, CVB.Op_Rmdir,
         W0 => Unsigned_64 (Fs.ID),
         W1 => Unsigned_64 (Path'Length),
         Reply => Rep, Reply_Label => Reply_Label,
         Data_Len => Unsigned_64 (Path'Length));
      if Reply_Label = REPLY_OK then
         Invalidate_All_Caches;
      end if;
      if Rep.tag.length >= 1 then
         Removed_ID := VBP.Volume_Object_ID (Rep.words (0));
      end if;
   end Remove_Directory;

end Fs_Volumes;
