------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with System.Storage_Elements; use System.Storage_Elements;

with CuBit.Block_Ring_Client;
with CuBit.Filesystems; use CuBit.Filesystems;
with CuBit.Foundation.Contracts.Volume_Backend;
with CuBit.Foundation.Service;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Handles.Notifications;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Volume_Backend_Channel;
with Domain_Identities;
with Memory_Object_ABI;
with Notification_ABI;

package body CuBit.Foundation.Filesystem is

   package CVB renames CuBit.Foundation.Contracts.Volume_Backend;
   package H   renames CuBit.Handles;
   package IPC renames CuBit.Handles.IPC;
   package MA  renames Memory_Object_ABI;
   package MO  renames CuBit.Handles.Memory_Objects;
   package N   renames CuBit.Handles.Notifications;
   package RT  renames CuBit.Foundation.Runtime;
   package VBC renames CuBit.Volume_Backend_Channel;
   package VBP renames CuBit.Volume_Backend_Protocol;

   use type IPC.Reply_Outcome;
   use type MA.Outcome;
   use type N.ABI.Outcome;
   use type VBP.Mount_ID;
   use type VBP.Volume_Object_ID;
   use type Volume_Admission.Admission_Result;

   Max_Drain_Batch : constant := 32;

   ---------------------------------------------------------------------------
   --  BSS service state (kept out of stack frames)
   ---------------------------------------------------------------------------
   type Mount_Record is record
      Used           : Boolean                := False;
      ID             : VBP.Mount_ID           := VBP.No_Mount;
      Endpoint       : H.Endpoint             := H.No_Endpoint;
      Loan           : CuBit.Memory_Loans.Buffer;
      Buffer         : System.Address         := System.Null_Address;
      Transfer_Pages : Unsigned_64            := 16;
   end record;

   Mounts        : array (Mount_Slot) of Mount_Record;
   Next_Mount_ID : Unsigned_64 := 1;
   Active_Devmgr : H.Endpoint  := H.No_Endpoint;

   Scratch_Write : VBP.Byte_Buffer (0 .. VBP.Loan_Bytes - 1)
     with Alignment => 8;
   Scratch_Path  : String (1 .. 2 * Natural (MAXIMUM_PATH_BYTES)) :=
     [others => ' '];

   --  Persistent Volume_Backend_Ring v2 transport state
   Ring_Open       : Boolean                   := False;
   Ring_Owner      : Process_ID                := No_Process;
   Client_Mem      : MO.Memory                 := MO.No_Memory;
   Server_Buf      : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
   Peer_Waker      : N.Waker                   := N.No_Waker;
   Client_In_Base  : System.Address            := System.Null_Address;
   Server_Out_Base : System.Address            := System.Null_Address;
   Arena_Bytes     : Unsigned_64               := 0;
   Channel         : VBC.Server;

   In_Call         : Boolean                   := False;
   Current_Reply   : VBP.Ring_Result           := (others => <>);

   ---------------------------------------------------------------------------
   --  Authorization, mount lookup, and payload/reply routing
   ---------------------------------------------------------------------------
   function Is_Authorized (From : Process_ID; Req : Message) return Boolean is
     (From /= No_Process
      and then (From = Registered_Driver (DRIVER_FS)
                or else From = Registered_Driver (DRIVER_DEVMGR)
                or else From = Registered_Driver (DRIVER_PROCMGR)
                or else Req.senderDomain = Domain_Identities.System_Domain));

   procedure Find_Mount
     (ID_Word : Unsigned_64;
      Found   : out Boolean;
      Slot    : out Mount_Slot)
   is
      Target : constant VBP.Mount_ID := VBP.Mount_ID (ID_Word);
   begin
      Found := False;
      Slot  := Mount_Slot'First;
      if Target = VBP.No_Mount then
         return;
      end if;
      for S in Mount_Slot loop
         if Mounts (S).Used and then Mounts (S).ID = Target then
            Found := True;
            Slot  := S;
            return;
         end if;
      end loop;
   end Find_Mount;

   procedure Reply_Words
     (To    : Process_ID;
      Label : Unsigned_32;
      Words : MessageWords;
      Len   : Unsigned_8)
   is
      Msg    : Message := NULL_MESSAGE;
      Ignore : Unsigned_64;
      pragma Unreferenced (Ignore);
   begin
      if In_Call then
         Current_Reply :=
           (Reply_Label => Label,
            Word_Count  => Unsigned_32 (Len),
            W0          => Words (0),
            W1          => Words (1),
            W2          => Words (2),
            W3          => Words (3),
            Data_Len    => 0,
            Reserved    => 0);
         return;
      end if;
      Msg.tag :=
        (label => Label, length => Len, protocol => 0, ipc => <>, reserved => 0);
      Msg.words := Words;
      Ignore := reply (To, Msg);
   end Reply_Words;

   procedure Reply_Error (To : Process_ID; Label : Unsigned_32) is
   begin
      Reply_Words (To, Label, [others => 0], 0);
   end Reply_Error;

   procedure Acquire_Payload
     (From      : Process_ID;
      Min_Bytes : Unsigned_64;
      Writable  : Boolean;
      Mem       : out MO.Memory;
      In_Base   : out System.Address;
      Out_Base  : out System.Address;
      Bytes     : out Unsigned_64;
      OK        : out Boolean)
   is
      Addr : System.Address := System.Null_Address;
   begin
      Mem      := MO.No_Memory;
      In_Base  := System.Null_Address;
      Out_Base := System.Null_Address;
      Bytes    := 0;
      OK       := False;

      if In_Call then
         if not Ring_Open or else Arena_Bytes < Min_Bytes then
            return;
         end if;
         In_Base  := Client_In_Base;
         Out_Base := Server_Out_Base;
         Bytes    := Arena_Bytes;
         OK       := True;
         return;
      end if;

      CuBit.Memory_Loans.Map_Offered
        (From, Min_Bytes, Writable => Writable,
         Mem => Mem, Base => Addr, Mapped_Bytes => Bytes, OK => OK);
      if OK then
         In_Base  := Addr;
         Out_Base := Addr;
      end if;
   end Acquire_Payload;

   procedure Release_Payload (Mem : in out MO.Memory) is
   begin
      if not In_Call and then MO.Valid (Mem) then
         CuBit.Memory_Loans.Close_Mapped (Mem);
      end if;
      Mem := MO.No_Memory;
   end Release_Payload;

   procedure Write_Attr_To_Out
     (Attr : VBP.Object_Attr_Record;
      Base : System.Address)
   is
      Encoded : VBP.Object_Attr_Bytes_Array;
      --  SEC-025: own write into service-owned ring arena or mapped output loan.
      Target  : VBP.Object_Attr_Bytes_Array with Import, Address => Base;
   begin
      VBP.Encode_Object_Attr (Attr, Encoded);
      Target := Encoded;
   end Write_Attr_To_Out;

   ---------------------------------------------------------------------------
   --  Volume_Backend_Ring v2 lifecycle
   ---------------------------------------------------------------------------
   function Ring_Active return Boolean is (Ring_Open);

   function Client_Ring_Alive return Boolean is
      Desc : MO.Description;
   begin
      if not Ring_Open or else not MO.Valid (Client_Mem) then
         return False;
      end if;
      if MO.Describe (Client_Mem, MA.Handle_View, Desc) /= MA.Done then
         return False;
      end if;
      return (Desc.Flags and MA.Describe_Current) /= 0;
   end Client_Ring_Alive;

   function Is_Ring_Authority (From : Process_ID; Req : Message) return Boolean is
      FS_PID : constant Process_ID := Registered_Driver (DRIVER_FS);
   begin
      if From = No_Process then
         return False;
      end if;
      if FS_PID /= No_Process then
         return From = FS_PID;
      end if;
      return Req.senderDomain = Domain_Identities.System_Domain;
   end Is_Ring_Authority;

   procedure Close_Ring is
      Ignore_Close : Boolean;
      pragma Unreferenced (Ignore_Close);
   begin
      VBC.Detach_Server (Channel);
      if MO.Valid (Client_Mem) then
         CuBit.Memory_Loans.Close_Mapped (Client_Mem);
         Client_Mem := MO.No_Memory;
      end if;
      if CuBit.Memory_Loans.Ready (Server_Buf) then
         CuBit.Memory_Loans.Close (Server_Buf);
      end if;
      if N.Valid (Peer_Waker) then
         Ignore_Close := N.Close (Peer_Waker);
         Peer_Waker := N.No_Waker;
      end if;
      Ring_Open       := False;
      Ring_Owner      := No_Process;
      Client_In_Base  := System.Null_Address;
      Server_Out_Base := System.Null_Address;
      Arena_Bytes     := 0;
      In_Call         := False;
   end Close_Ring;

   procedure Handle_Open_Ring (From : Process_ID; Req : Message) is
      Data_Pages   : Unsigned_64;
      New_Client   : MO.Memory := MO.No_Memory;
      Client_Base  : System.Address := System.Null_Address;
      Mapped_Bytes : Unsigned_64 := 0;
      Mapped_OK    : Boolean := False;
      New_Server   : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
      Server_OK    : Boolean := False;
      Peer_Wake    : IPC.Accepted_Waker;
      Own_Waker    : N.Waker := N.No_Waker;
      Min_Client   : Unsigned_64;
      Server_Pages : Unsigned_64;
      Rec          : IPC.Received_Handles;
      Rep          : Message := NULL_MESSAGE;
      Rep_Res      : IPC.Reply_Result;
      Ignore_HC    : IPC.Close_Result;
      Ignore_Bool  : Boolean;
      Ignore_Rep   : Unsigned_64;
      pragma Unreferenced (Ignore_HC, Ignore_Bool, Ignore_Rep);
   begin
      if In_Call
        or else not Is_Ring_Authority (From, Req)
        or else (Ring_Open and then From /= Ring_Owner and then Client_Ring_Alive)
        or else Req.tag.length < 2
        or else Req.words (0) = 0
        or else Req.words (0) > Unsigned_64 (VBP.Ring_Max_Pages)
        or else Req.words (1) /= VBP.Ring_Protocol_Version
        or else not IPC.Offers (Req)
      then
         Reply_Error (From, (if not Is_Ring_Authority (From, Req) then REPLY_ACCESS_DENIED else REPLY_ERR));
         return;
      end if;

      Data_Pages := Req.words (0);
      Min_Client :=
        (Unsigned_64 (VBP.Ring_Client_Hdr_Pages) + Data_Pages)
        * Unsigned_64 (VBP.Ring_Page_Bytes);
      Server_Pages := Unsigned_64 (VBP.Ring_Server_Hdr_Pages) + Data_Pages;

      Rec := IPC.Take_Offered (From, 2);
      if Rec.Count /= 2 then
         for I in 1 .. Rec.Count loop
            Ignore_HC := IPC.Close (IPC.Carried_At (Rec, I));
         end loop;
         Reply_Error (From, REPLY_ERR);
         return;
      end if;

      CuBit.Memory_Loans.Map_Carried
        (Item         => IPC.Carried_At (Rec, 1),
         Min_Bytes    => Min_Client,
         Writable     => False,
         Mem          => New_Client,
         Base         => Client_Base,
         Mapped_Bytes => Mapped_Bytes,
         OK           => Mapped_OK);
      if not Mapped_OK or else Mapped_Bytes < Min_Client then
         if MO.Valid (New_Client) then
            CuBit.Memory_Loans.Close_Mapped (New_Client);
         end if;
         Ignore_HC := IPC.Close (IPC.Carried_At (Rec, 2));
         Reply_Error (From, REPLY_ERR);
         return;
      end if;

      Peer_Wake := IPC.Accept_Waker (IPC.Carried_At (Rec, 2));
      if not Peer_Wake.OK then
         Ignore_HC := IPC.Close (IPC.Carried_At (Rec, 2));
         CuBit.Memory_Loans.Close_Mapped (New_Client);
         Reply_Error (From, REPLY_ERR);
         return;
      end if;

      CuBit.Memory_Loans.Create_Mapped (Server_Pages, New_Server, Server_OK);
      if not Server_OK then
         Ignore_Bool := N.Close (Peer_Wake.Value);
         CuBit.Memory_Loans.Close_Mapped (New_Client);
         Reply_Error (From, REPLY_NO_SPACE);
         return;
      end if;

      declare
         type Hdr_Page is array (0 .. VBP.Ring_Page_Bytes - 1) of Unsigned_8;
         --  SEC-025: own server ring header page zeroed before sharing RO with peer.
         Hdr : Hdr_Page with Import, Address => New_Server.Base;
      begin
         Hdr := [others => 0];
      end;

      if N.Mint_Thread_Waker (N.Channel_Root_Badge, Grant => False, Result => Own_Waker)
        /= Notification_ABI.Ok
      then
         CuBit.Memory_Loans.Close (New_Server);
         Ignore_Bool := N.Close (Peer_Wake.Value);
         CuBit.Memory_Loans.Close_Mapped (New_Client);
         Reply_Error (From, REPLY_ERR);
         return;
      end if;

      Rep.tag := (label => REPLY_OK, length => 1, protocol => 0, ipc => <>, reserved => 0);
      Rep.words := [0 => Data_Pages * Unsigned_64 (VBP.Ring_Page_Bytes), others => 0];
      Rep_Res := IPC.Reply_With
        (From, Rep,
         [1 => IPC.Copied (MO.Copy (New_Server.Mem, H.Read_Only)),
          2 => IPC.Moved (Own_Waker)]);
      if Rep_Res.Outcome /= IPC.Transferred then
         Ignore_Bool := N.Close (Own_Waker);
         CuBit.Memory_Loans.Close (New_Server);
         Ignore_Bool := N.Close (Peer_Wake.Value);
         CuBit.Memory_Loans.Close_Mapped (New_Client);
         if Rep_Res.Outcome = IPC.Refused then
            Reply_Error (From, REPLY_ERR);
         end if;
         return;
      end if;

      Close_Ring;
      Ring_Open       := True;
      Ring_Owner      := From;
      Client_Mem      := New_Client;
      Server_Buf      := New_Server;
      Peer_Waker      := Peer_Wake.Value;
      Client_In_Base  := Client_Base + Storage_Offset (VBP.Ring_Client_Arena_Off);
      Server_Out_Base := Server_Buf.Base + Storage_Offset (VBP.Ring_Server_Arena_Off);
      Arena_Bytes     := Data_Pages * Unsigned_64 (VBP.Ring_Page_Bytes);
      VBC.Attach_Server
        (Channel,
         Own_Region    => Server_Buf.Base,
         Client_Region => Client_Base);
   end Handle_Open_Ring;

   procedure Handle_Close_Ring (From : Process_ID; Req : Message) is
   begin
      if In_Call then
         Reply_Error (From, REPLY_ERR);
         return;
      end if;
      if Ring_Open and then From /= Ring_Owner and then not Is_Ring_Authority (From, Req) then
         Reply_Error (From, REPLY_ACCESS_DENIED);
         return;
      end if;
      Close_Ring;
      Reply_Error (From, REPLY_OK);
   end Handle_Close_Ring;

   ---------------------------------------------------------------------------
   --  Mount lifecycle handlers
   ---------------------------------------------------------------------------
   procedure Retire_Slot (S : Mount_Slot) is
      Ignore_Cls : IPC.Close_Result;
      pragma Unreferenced (Ignore_Cls);
   begin
      Retire_Volume (S);
      if H.Valid (Mounts (S).Endpoint) then
         CuBit.Block_Ring_Client.Close_For_Endpoint (Mounts (S).Endpoint);
      end if;
      if CuBit.Memory_Loans.Ready (Mounts (S).Loan) then
         CuBit.Memory_Loans.Close (Mounts (S).Loan);
      end if;
      if H.Valid (Mounts (S).Endpoint) then
         Ignore_Cls := IPC.Close (Mounts (S).Endpoint);
      end if;
      Mounts (S) := (others => <>);
   end Retire_Slot;

   procedure Handle_Mount (From : Process_ID; Req : Message) is
      Has_Slot   : Boolean := False;
      Slot       : Mount_Slot := Mount_Slot'First;
      Volume_Key : Unsigned_64;
      Win_First  : Unsigned_64;
      Win_Blocks : Unsigned_64;
      Xfer_Pages : Unsigned_64;
      Ring_Slot  : Unsigned_32 := 0;
      Read_Base  : System.Address := System.Null_Address;
      Loan_OK    : Boolean := False;
      Root_Obj   : VBP.Volume_Object_ID := VBP.No_Object;
      Kind       : VBP.Backend_Kind := VBP.Backend_Ext2;
      Flags      : Unsigned_32 := 0;
      Block_Size : Unsigned_32 := 4_096;
      Adm        : Volume_Admission.Admission_Result := Volume_Admission.Invalid_Filesystem;
      Ignore_Cls : IPC.Close_Result;
      pragma Unreferenced (Ignore_Cls);
   begin
      if In_Call or else Req.tag.length /= 4 or else not IPC.Offers (Req) then
         Reply_Error (From, REPLY_ERR);
         return;
      end if;
      for S in Mount_Slot loop
         if not Mounts (S).Used then
            Has_Slot := True;
            Slot     := S;
            exit;
         end if;
      end loop;
      declare
         Offered : constant IPC.Accepted_Endpoint :=
           IPC.Accept_Endpoint (IPC.Carried_At (IPC.Take_Offered (From, 1), 1));
      begin
         if not Offered.OK or else not Has_Slot then
            if Offered.OK then
               Ignore_Cls := IPC.Close (Offered.Value);
            end if;
            Reply_Error (From, (if not Has_Slot then REPLY_NO_SPACE else REPLY_ERR));
            return;
         end if;

         Volume_Key := Req.words (0);
         Win_First  := Req.words (1);
         Win_Blocks := Req.words (2);
         Xfer_Pages := Unsigned_64'Max (1, Unsigned_64'Min (4_096, Req.words (3)));

         CuBit.Block_Ring_Client.Open_For_Endpoint
           (Endpoint   => Offered.Value,
            Data_Pages => Xfer_Pages,
            Loan       => Mounts (Slot).Loan,
            Write_Base => Mounts (Slot).Buffer,
            Read_Base  => Read_Base,
            Ring_Slot  => Ring_Slot,
            OK         => Loan_OK);
         if not Loan_OK
           or else Ring_Slot = 0
           or else System."=" (Mounts (Slot).Buffer, System.Null_Address)
           or else System."=" (Read_Base, System.Null_Address)
         then
            CuBit.Block_Ring_Client.Close_For_Endpoint (Offered.Value);
            CuBit.Memory_Loans.Close (Mounts (Slot).Loan);
            Mounts (Slot).Buffer := System.Null_Address;
            Ignore_Cls := IPC.Close (Offered.Value);
            Reply_Error (From, REPLY_NO_SPACE);
            return;
         end if;

         Mount_Volume
           (Slot          => Slot,
            Endpoint      => Offered.Value,
            Volume_Key    => Volume_Key,
            Loan          => Mounts (Slot).Loan,
            Buffer        => Mounts (Slot).Buffer,
            Buffer_Bytes  => Unsigned_32 (Xfer_Pages) * 4_096,
            Window_First  => Win_First,
            Window_Blocks => Win_Blocks,
            Root_Object   => Root_Obj,
            Kind          => Kind,
            Flags         => Flags,
            Block_Size    => Block_Size,
            Result        => Adm);
         if Adm /= Volume_Admission.Admitted then
            CuBit.Block_Ring_Client.Close_For_Endpoint (Offered.Value);
            CuBit.Memory_Loans.Close (Mounts (Slot).Loan);
            Mounts (Slot).Buffer := System.Null_Address;
            Ignore_Cls := IPC.Close (Offered.Value);
            case Adm is
               when Volume_Admission.Unsupported_Filesystem =>
                  Reply_Error (From, VBP.REPLY_UNSUPPORTED_FS);
               when Volume_Admission.Invalid_Filesystem
                  | Volume_Admission.Invalid_Description =>
                  Reply_Error (From, REPLY_MALFORMED_FILESYSTEM);
               when Volume_Admission.Insufficient_Resources =>
                  Reply_Error (From, REPLY_NO_SPACE);
               when others =>
                  Reply_Error (From, REPLY_IO_ERROR);
            end case;
            return;
         end if;

         Mounts (Slot).Used           := True;
         Mounts (Slot).ID             := VBP.Mount_ID (Next_Mount_ID);
         Mounts (Slot).Endpoint       := Offered.Value;
         Mounts (Slot).Transfer_Pages := Xfer_Pages;
         Next_Mount_ID := Next_Mount_ID + 1;

         Reply_Words
           (From, REPLY_OK,
            [0 => Unsigned_64 (Mounts (Slot).ID),
             1 => Unsigned_64 (Root_Obj),
             2 => VBP.Pack_Mount_Info (Kind, Flags, Block_Size),
             3 => 0],
            4);
      end;
   end Handle_Mount;

   procedure Handle_Flush_Volume (From : Process_ID; Req : Message) is
      Found       : Boolean;
      Slot        : Mount_Slot;
      Mode        : constant Unsigned_64 := Req.words (1);
      Dirty_After : Boolean := False;
      Rep_Label   : Unsigned_32 := REPLY_OK;
   begin
      Find_Mount (Req.words (0), Found, Slot);
      if Req.tag.length < 2 or else not Found then
         Reply_Error (From, REPLY_ERR);
         return;
      end if;
      if Mode = VBP.Flush_Retire then
         Retire_Slot (Slot);
         Reply_Words (From, REPLY_OK, [0 => 0, others => 0], 1);
         return;
      end if;
      Flush_Volume
        (Slot        => Slot,
         Detach      => (Mode = VBP.Flush_Detach_Clean),
         Dirty_After => Dirty_After,
         Reply_Label => Rep_Label);
      Reply_Words (From, Rep_Label, [0 => (if Dirty_After then 1 else 0), others => 0], 1);
   end Handle_Flush_Volume;

   procedure Handle_Rebind (From : Process_ID; Req : Message) is
      Found       : Boolean;
      Slot        : Mount_Slot;
      Dirty_After : Boolean;
      pragma Warnings (Off, Dirty_After);
      Flush_Label : Unsigned_32;
      New_Loan    : CuBit.Memory_Loans.Buffer;
      New_Buf     : System.Address := System.Null_Address;
      Read_Base   : System.Address := System.Null_Address;
      Ring_Slot   : Unsigned_32 := 0;
      Loan_OK     : Boolean := False;
      Rebind_OK   : Boolean := False;
      Ignore_Cls  : IPC.Close_Result;
      pragma Unreferenced (Ignore_Cls);
   begin
      Find_Mount (Req.words (0), Found, Slot);
      if In_Call or else not Found or else not IPC.Offers (Req) then
         Reply_Error (From, REPLY_ERR);
         return;
      end if;
      declare
         Offered : constant IPC.Accepted_Endpoint :=
           IPC.Accept_Endpoint (IPC.Carried_At (IPC.Take_Offered (From, 1), 1));
      begin
         if not Offered.OK then
            Reply_Error (From, REPLY_ERR);
            return;
         end if;
         if Is_Dirty (Slot) then
            Flush_Volume (Slot, Detach => False, Dirty_After => Dirty_After, Reply_Label => Flush_Label);
            if Flush_Label /= REPLY_OK then
               Ignore_Cls := IPC.Close (Offered.Value);
               Reply_Error (From, Flush_Label);
               return;
            end if;
         end if;

         CuBit.Block_Ring_Client.Open_For_Endpoint
           (Endpoint   => Offered.Value,
            Data_Pages => Mounts (Slot).Transfer_Pages,
            Loan       => New_Loan,
            Write_Base => New_Buf,
            Read_Base  => Read_Base,
            Ring_Slot  => Ring_Slot,
            OK         => Loan_OK);
         if not Loan_OK
           or else Ring_Slot = 0
           or else System."=" (New_Buf, System.Null_Address)
           or else System."=" (Read_Base, System.Null_Address)
         then
            CuBit.Block_Ring_Client.Close_For_Endpoint (Offered.Value);
            CuBit.Memory_Loans.Close (New_Loan);
            Ignore_Cls := IPC.Close (Offered.Value);
            Reply_Error (From, REPLY_NO_SPACE);
            return;
         end if;

         Rebind_Volume
           (Slot         => Slot,
            Endpoint     => Offered.Value,
            Loan         => New_Loan,
            Buffer       => New_Buf,
            Buffer_Bytes => Unsigned_32 (Mounts (Slot).Transfer_Pages) * 4_096,
            OK           => Rebind_OK);
         if not Rebind_OK then
            CuBit.Block_Ring_Client.Close_For_Endpoint (Offered.Value);
            CuBit.Memory_Loans.Close (New_Loan);
            Ignore_Cls := IPC.Close (Offered.Value);
            Reply_Error (From, REPLY_IO_ERROR);
            return;
         end if;

         if H.Valid (Mounts (Slot).Endpoint) then
            CuBit.Block_Ring_Client.Close_For_Endpoint (Mounts (Slot).Endpoint);
            Ignore_Cls := IPC.Close (Mounts (Slot).Endpoint);
         end if;
         if CuBit.Memory_Loans.Ready (Mounts (Slot).Loan) then
            CuBit.Memory_Loans.Close (Mounts (Slot).Loan);
         end if;
         Mounts (Slot).Endpoint := Offered.Value;
         Mounts (Slot).Loan     := New_Loan;
         Mounts (Slot).Buffer   := New_Buf;
         Reply_Error (From, REPLY_OK);
      end;
   end Handle_Rebind;

   ---------------------------------------------------------------------------
   --  Data & metadata operation handlers
   ---------------------------------------------------------------------------
   procedure Handle_Stat_Volume (From : Process_ID; Req : Message) is
      Found    : Boolean;
      Slot     : Mount_Slot;
      Mem      : MO.Memory := MO.No_Memory;
      In_Addr  : System.Address := System.Null_Address;
      Out_Addr : System.Address := System.Null_Address;
      Bytes    : Unsigned_64 := 0;
      OK       : Boolean := False;
      Rec      : VBP.Volume_Stat_Record;
      Enc      : VBP.Volume_Stat_Bytes_Array;
   begin
      Find_Mount (Req.words (0), Found, Slot);
      if not Found then
         Reply_Error (From, REPLY_ERR);
         return;
      end if;
      Acquire_Payload
        (From, Unsigned_64 (CVB.Contract (CVB.Op_Stat_Volume).Min_Loan_Bytes),
         Writable => Loan_Writable (CVB.Contract (CVB.Op_Stat_Volume).Loan),
         Mem => Mem, In_Base => In_Addr, Out_Base => Out_Addr, Bytes => Bytes, OK => OK);
      pragma Unreferenced (In_Addr);
      if not OK then
         Reply_Error (From, REPLY_ERR);
         return;
      end if;
      Stat_Volume (Slot, Rec);
      VBP.Encode_Volume_Stat (Rec, Enc);
      declare
         --  SEC-025: own write into service-owned ring arena or mapped output loan.
         Target : VBP.Volume_Stat_Bytes_Array with Import, Address => Out_Addr;
      begin
         Target := Enc;
      end;
      Release_Payload (Mem);
      Reply_Error (From, REPLY_OK);
   end Handle_Stat_Volume;

   procedure Handle_Lookup_Path (From : Process_ID; Req : Message) is
      Found    : Boolean;
      Slot     : Mount_Slot;
      Len_U64  : constant Unsigned_64 := Req.words (1);
      Mem      : MO.Memory := MO.No_Memory;
      In_Addr  : System.Address := System.Null_Address;
      Out_Addr : System.Address := System.Null_Address;
      Bytes    : Unsigned_64 := 0;
      OK       : Boolean := False;
      Len      : Natural;
      Attr     : VBP.Object_Attr_Record := VBP.Null_Object_Attr;
      Rep_Lab  : Unsigned_32 := REPLY_ERR;
   begin
      Find_Mount (Req.words (0), Found, Slot);
      if not Found or else Len_U64 > Unsigned_64 (MAXIMUM_PATH_BYTES) then
         Reply_Error (From, REPLY_ERR);
         return;
      end if;
      Len := Natural (Len_U64);
      Acquire_Payload
        (From, Unsigned_64'Max (Len_U64, Unsigned_64 (VBP.Object_Attr_Bytes)),
         Writable => Loan_Writable (CVB.Contract (CVB.Op_Lookup_Path).Loan),
         Mem => Mem, In_Base => In_Addr, Out_Base => Out_Addr, Bytes => Bytes, OK => OK);
      if not OK then
         Reply_Error (From, REPLY_ERR);
         return;
      end if;
      if Len > 0 then
         declare
            --  SEC-025: single-read snapshot of path bytes into private BSS Scratch_Path.
            Shared : String (1 .. Len) with Import, Address => In_Addr;
         begin
            Scratch_Path (1 .. Len) := Shared;
         end;
      end if;
      Lookup_Path (Slot, Scratch_Path (1 .. Len), Attr, Rep_Lab);
      if Rep_Lab = REPLY_OK then
         Write_Attr_To_Out (Attr, Out_Addr);
      end if;
      Release_Payload (Mem);
      Reply_Error (From, Rep_Lab);
   end Handle_Lookup_Path;

   procedure Handle_Lookup_Child (From : Process_ID; Req : Message) is
      Found    : Boolean;
      Slot     : Mount_Slot;
      Dir_Obj  : constant VBP.Volume_Object_ID := VBP.Volume_Object_ID (Req.words (1));
      Len_U64  : constant Unsigned_64 := Req.words (2);
      Mem      : MO.Memory := MO.No_Memory;
      In_Addr  : System.Address := System.Null_Address;
      Out_Addr : System.Address := System.Null_Address;
      Bytes    : Unsigned_64 := 0;
      OK       : Boolean := False;
      Len      : Natural;
      Attr     : VBP.Object_Attr_Record := VBP.Null_Object_Attr;
      Rep_Lab  : Unsigned_32 := REPLY_ERR;
   begin
      Find_Mount (Req.words (0), Found, Slot);
      if not Found or else Dir_Obj = VBP.No_Object
        or else Len_U64 not in 1 .. Unsigned_64 (VBP.Max_Name_Bytes)
      then
         Reply_Error (From, REPLY_ERR);
         return;
      end if;
      Len := Natural (Len_U64);
      Acquire_Payload
        (From, Unsigned_64'Max (Len_U64, Unsigned_64 (VBP.Object_Attr_Bytes)),
         Writable => Loan_Writable (CVB.Contract (CVB.Op_Lookup_Child).Loan),
         Mem => Mem, In_Base => In_Addr, Out_Base => Out_Addr, Bytes => Bytes, OK => OK);
      if not OK then
         Reply_Error (From, REPLY_ERR);
         return;
      end if;
      declare
         --  SEC-025: single-read snapshot of child name into private BSS Scratch_Path.
         Shared : String (1 .. Len) with Import, Address => In_Addr;
      begin
         Scratch_Path (1 .. Len) := Shared;
      end;
      Lookup_Child (Slot, Dir_Obj, Scratch_Path (1 .. Len), Attr, Rep_Lab);
      if Rep_Lab = REPLY_OK then
         Write_Attr_To_Out (Attr, Out_Addr);
      end if;
      Release_Payload (Mem);
      Reply_Error (From, Rep_Lab);
   end Handle_Lookup_Child;

   procedure Handle_Stat_Object (From : Process_ID; Req : Message) is
      Found    : Boolean;
      Slot     : Mount_Slot;
      Obj_ID   : constant VBP.Volume_Object_ID := VBP.Volume_Object_ID (Req.words (1));
      Mem      : MO.Memory := MO.No_Memory;
      In_Addr  : System.Address := System.Null_Address;
      Out_Addr : System.Address := System.Null_Address;
      Bytes    : Unsigned_64 := 0;
      OK       : Boolean := False;
      Attr     : VBP.Object_Attr_Record := VBP.Null_Object_Attr;
      Rep_Lab  : Unsigned_32 := REPLY_ERR;
   begin
      Find_Mount (Req.words (0), Found, Slot);
      if not Found or else Obj_ID = VBP.No_Object then
         Reply_Error (From, REPLY_ERR);
         return;
      end if;
      Acquire_Payload
        (From, Unsigned_64 (CVB.Contract (CVB.Op_Stat_Object).Min_Loan_Bytes),
         Writable => Loan_Writable (CVB.Contract (CVB.Op_Stat_Object).Loan),
         Mem => Mem, In_Base => In_Addr, Out_Base => Out_Addr, Bytes => Bytes, OK => OK);
      pragma Unreferenced (In_Addr);
      if not OK then
         Reply_Error (From, REPLY_ERR);
         return;
      end if;
      Stat_Object (Slot, Obj_ID, Attr, Rep_Lab);
      if Rep_Lab = REPLY_OK then
         Write_Attr_To_Out (Attr, Out_Addr);
      end if;
      Release_Payload (Mem);
      Reply_Error (From, Rep_Lab);
   end Handle_Stat_Object;

   procedure Handle_Read_Dir (From : Process_ID; Req : Message) is
      Found       : Boolean;
      Slot        : Mount_Slot;
      Dir_Obj     : constant VBP.Volume_Object_ID := VBP.Volume_Object_ID (Req.words (1));
      Cursor      : constant Unsigned_64 := Req.words (2);
      Want_Stat   : constant Boolean := (Req.words (3) and VBP.Read_Dir_Want_Stat) /= 0;
      Mem         : MO.Memory := MO.No_Memory;
      In_Addr     : System.Address := System.Null_Address;
      Out_Addr    : System.Address := System.Null_Address;
      Bytes       : Unsigned_64 := 0;
      OK          : Boolean := False;
      Entry_Count : Natural := 0;
      Next_Cursor : Unsigned_64 := 0;
      At_End      : Boolean := False;
      Rep_Lab     : Unsigned_32 := REPLY_ERR;
   begin
      Find_Mount (Req.words (0), Found, Slot);
      if not Found or else Dir_Obj = VBP.No_Object then
         Reply_Error (From, REPLY_ERR);
         return;
      end if;
      Acquire_Payload
        (From, Unsigned_64 (CVB.Contract (CVB.Op_Read_Dir).Min_Loan_Bytes),
         Writable => Loan_Writable (CVB.Contract (CVB.Op_Read_Dir).Loan),
         Mem => Mem, In_Base => In_Addr, Out_Base => Out_Addr, Bytes => Bytes, OK => OK);
      pragma Unreferenced (In_Addr);
      if not OK then
         Reply_Error (From, REPLY_ERR);
         return;
      end if;
      Read_Dir
        (Slot         => Slot,
         Dir_Object   => Dir_Obj,
         Cursor       => Cursor,
         Want_Stat    => Want_Stat,
         Out_Addr     => Out_Addr,
         Out_Capacity => Bytes,
         Entry_Count  => Entry_Count,
         Next_Cursor  => Next_Cursor,
         At_End       => At_End,
         Reply_Label  => Rep_Lab);
      Release_Payload (Mem);
      if Rep_Lab /= REPLY_OK then
         Reply_Error (From, Rep_Lab);
      else
         Reply_Words
           (From, REPLY_OK,
            [0 => Unsigned_64 (Entry_Count),
             1 => Next_Cursor,
             2 => (if At_End then 1 else 0),
             3 => 0],
            3);
      end if;
   end Handle_Read_Dir;

   procedure Handle_Read_Dir_Pages (From : Process_ID; Req : Message) is
      Found       : Boolean;
      Slot        : Mount_Slot;
      Dir_Obj     : constant VBP.Volume_Object_ID := VBP.Volume_Object_ID (Req.words (1));
      Cursor      : Unsigned_64 := Req.words (2);
      Raw_Pages   : constant Unsigned_64 := Req.words (3) and 16#FFFF#;
      Want_Stat   : constant Boolean := (Shift_Right (Req.words (3), 16) and 1) /= 0;
      Max_Pages   : Positive;
      Mem         : MO.Memory := MO.No_Memory;
      In_Addr     : System.Address := System.Null_Address;
      Out_Addr    : System.Address := System.Null_Address;
      Bytes       : Unsigned_64 := 0;
      OK          : Boolean := False;
      Obj_Prefix  : Unsigned_64 := 0;
      Res_Prefix  : Unsigned_64 := 0;
      NS_Stamp    : Unsigned_64 := 0;
      Filled      : Natural := 0;
      At_End      : Boolean := False;
      Supported   : Boolean := False;
      Rep_Lab     : Unsigned_32 := REPLY_UNSUPPORTED_OBJECT;
   begin
      Find_Mount (Req.words (0), Found, Slot);
      if not Found or else Dir_Obj = VBP.No_Object
        or else Want_Stat
        or else Raw_Pages = 0
        or else Raw_Pages > Unsigned_64 (VBP.Ring_Max_Pages)
      then
         Reply_Error (From, (if Want_Stat then REPLY_UNSUPPORTED_OBJECT else REPLY_ERR));
         return;
      end if;
      Max_Pages := Positive (Raw_Pages);
      Acquire_Payload
        (From,
         Unsigned_64'Max
           (Unsigned_64 (Max_Pages) * Unsigned_64 (VBP.Ring_Page_Bytes),
            Unsigned_64 (VBP.Read_Dir_Pages_Input_Bytes)),
         Writable => Loan_Writable (CVB.Contract (CVB.Op_Read_Dir_Pages).Loan),
         Mem => Mem, In_Base => In_Addr, Out_Base => Out_Addr, Bytes => Bytes, OK => OK);
      if not OK then
         Reply_Error (From, REPLY_ERR);
         return;
      end if;
      declare
         type Input_Words is array (0 .. 2) of Unsigned_64;
         --  SEC-025: single-read snapshot of Read_Dir_Pages prefixes into local words.
         In_W : Input_Words with Import, Address => In_Addr;
      begin
         Obj_Prefix := In_W (0);
         Res_Prefix := In_W (1);
         NS_Stamp   := In_W (2);
      end;
      Read_Dir_Pages
        (Slot            => Slot,
         Dir_Object      => Dir_Obj,
         Object_Prefix   => Obj_Prefix,
         Resume_Prefix   => Res_Prefix,
         Namespace_Stamp => NS_Stamp,
         Cursor          => Cursor,
         Out_Addr        => Out_Addr,
         Max_Pages       => Max_Pages,
         Filled          => Filled,
         At_End          => At_End,
         Supported       => Supported,
         Reply_Label     => Rep_Lab);
      Release_Payload (Mem);
      if not Supported then
         Reply_Error (From, REPLY_UNSUPPORTED_OBJECT);
      elsif Rep_Lab /= REPLY_OK then
         Reply_Error (From, Rep_Lab);
      else
         Reply_Words
           (From, REPLY_OK,
            [0 => Unsigned_64 (Filled),
             1 => Cursor,
             2 => (if At_End then 1 else 0),
             3 => 0],
            3);
      end if;
   end Handle_Read_Dir_Pages;

   procedure Handle_Read_Data (From : Process_ID; Req : Message) is
      Found     : Boolean;
      Slot      : Mount_Slot;
      Obj_ID    : constant VBP.Volume_Object_ID := VBP.Volume_Object_ID (Req.words (1));
      Offset    : constant Unsigned_64 := Req.words (2);
      Count     : constant Unsigned_64 := Req.words (3);
      Max_Count : constant Unsigned_64 :=
        (if In_Call then Unsigned_64 (VBP.Ring_Max_Pages * VBP.Ring_Page_Bytes)
         else Unsigned_64 (VBP.Loan_Bytes));
      Mem       : MO.Memory := MO.No_Memory;
      In_Addr   : System.Address := System.Null_Address;
      Out_Addr  : System.Address := System.Null_Address;
      Bytes     : Unsigned_64 := 0;
      OK        : Boolean := False;
      Got_Bytes : Unsigned_64 := 0;
      Rep_Lab   : Unsigned_32 := REPLY_ERR;
   begin
      Find_Mount (Req.words (0), Found, Slot);
      if not Found or else Obj_ID = VBP.No_Object or else Count > Max_Count then
         Reply_Error (From, REPLY_ERR);
         return;
      end if;
      if Count = 0 then
         Reply_Words (From, REPLY_OK, [0 => 0, others => 0], 1);
         return;
      end if;
      Acquire_Payload
        (From, Count,
         Writable => Loan_Writable (CVB.Contract (CVB.Op_Read_Data).Loan),
         Mem => Mem, In_Base => In_Addr, Out_Base => Out_Addr, Bytes => Bytes, OK => OK);
      pragma Unreferenced (In_Addr);
      if not OK then
         Reply_Error (From, REPLY_ERR);
         return;
      end if;
      Read_Data (Slot, Obj_ID, Offset, Out_Addr, Count, Got_Bytes, Rep_Lab);
      Release_Payload (Mem);
      Reply_Words (From, Rep_Lab, [0 => Got_Bytes, others => 0], 1);
   end Handle_Read_Data;

   procedure Handle_Write_Data (From : Process_ID; Req : Message) is
      Found     : Boolean;
      Slot      : Mount_Slot;
      Obj_ID    : constant VBP.Volume_Object_ID := VBP.Volume_Object_ID (Req.words (1));
      Offset    : constant Unsigned_64 := Req.words (2);
      Count     : constant Unsigned_64 := Req.words (3);
      Max_Count : constant Unsigned_64 :=
        (if In_Call then Unsigned_64 (VBP.Ring_Max_Pages * VBP.Ring_Page_Bytes)
         else Unsigned_64 (VBP.Loan_Bytes));
      Mem       : MO.Memory := MO.No_Memory;
      In_Addr   : System.Address := System.Null_Address;
      Out_Addr  : System.Address := System.Null_Address;
      Bytes     : Unsigned_64 := 0;
      OK        : Boolean := False;
      Src_Addr  : System.Address;
      Done_B    : Unsigned_64 := 0;
      New_Size  : Unsigned_64 := 0;
      Mod_Sec   : Unsigned_64 := 0;
      Rep_Lab   : Unsigned_32 := REPLY_ERR;
   begin
      Find_Mount (Req.words (0), Found, Slot);
      if not Found or else Obj_ID = VBP.No_Object or else Count > Max_Count then
         Reply_Error (From, REPLY_ERR);
         return;
      end if;
      if Count = 0 then
         Reply_Words (From, REPLY_OK, [0 => 0, 1 => 0, 2 => 0, 3 => 0], 3);
         return;
      end if;
      Acquire_Payload
        (From, Count,
         Writable => Loan_Writable (CVB.Contract (CVB.Op_Write_Data).Loan),
         Mem => Mem, In_Base => In_Addr, Out_Base => Out_Addr, Bytes => Bytes, OK => OK);
      pragma Unreferenced (Out_Addr);
      if not OK then
         Reply_Error (From, REPLY_ERR);
         return;
      end if;
      if In_Call then
         Src_Addr := In_Addr;
      else
         declare
            Len    : constant Natural := Natural (Count);
            --  SEC-025: single-read snapshot of legacy IPC write loan into private BSS Scratch_Write.
            Shared : VBP.Byte_Buffer (0 .. Len - 1) with Import, Address => In_Addr;
         begin
            Scratch_Write (0 .. Len - 1) := Shared;
         end;
         Release_Payload (Mem);
         Src_Addr := Scratch_Write'Address;
      end if;

      Write_Data (Slot, Obj_ID, Offset, Src_Addr, Count, Done_B, New_Size, Mod_Sec, Rep_Lab);
      if In_Call then
         Release_Payload (Mem);
      end if;
      Reply_Words
        (From, Rep_Lab,
         [0 => Done_B, 1 => New_Size, 2 => Mod_Sec, 3 => 0],
         3);
   end Handle_Write_Data;

   procedure Handle_Create_File (From : Process_ID; Req : Message) is
      Found    : Boolean;
      Slot     : Mount_Slot;
      Dir_Obj  : constant VBP.Volume_Object_ID := VBP.Volume_Object_ID (Req.words (1));
      Len_U64  : constant Unsigned_64 := Req.words (2);
      Mem      : MO.Memory := MO.No_Memory;
      In_Addr  : System.Address := System.Null_Address;
      Out_Addr : System.Address := System.Null_Address;
      Bytes    : Unsigned_64 := 0;
      OK       : Boolean := False;
      Len      : Natural;
      Attr     : VBP.Object_Attr_Record := VBP.Null_Object_Attr;
      Rep_Lab  : Unsigned_32 := REPLY_ERR;
   begin
      Find_Mount (Req.words (0), Found, Slot);
      if not Found or else Dir_Obj = VBP.No_Object
        or else Len_U64 not in 1 .. Unsigned_64 (VBP.Max_Name_Bytes)
      then
         Reply_Error (From, REPLY_ERR);
         return;
      end if;
      Len := Natural (Len_U64);
      Acquire_Payload
        (From, Unsigned_64'Max (Len_U64, Unsigned_64 (VBP.Object_Attr_Bytes)),
         Writable => Loan_Writable (CVB.Contract (CVB.Op_Create_File).Loan),
         Mem => Mem, In_Base => In_Addr, Out_Base => Out_Addr, Bytes => Bytes, OK => OK);
      if not OK then
         Reply_Error (From, REPLY_ERR);
         return;
      end if;
      declare
         --  SEC-025: single-read snapshot of filename into private BSS Scratch_Path.
         Shared : String (1 .. Len) with Import, Address => In_Addr;
      begin
         Scratch_Path (1 .. Len) := Shared;
      end;
      Create_File (Slot, Dir_Obj, Scratch_Path (1 .. Len), Attr, Rep_Lab);
      if Rep_Lab = REPLY_OK then
         Write_Attr_To_Out (Attr, Out_Addr);
      end if;
      Release_Payload (Mem);
      Reply_Error (From, Rep_Lab);
   end Handle_Create_File;

   procedure Handle_Resize_File (From : Process_ID; Req : Message) is
      Found    : Boolean;
      Slot     : Mount_Slot;
      Obj_ID   : constant VBP.Volume_Object_ID := VBP.Volume_Object_ID (Req.words (1));
      New_Size : constant Unsigned_64 := Req.words (2);
      Mem      : MO.Memory := MO.No_Memory;
      In_Addr  : System.Address := System.Null_Address;
      Out_Addr : System.Address := System.Null_Address;
      Bytes    : Unsigned_64 := 0;
      OK       : Boolean := False;
      Attr     : VBP.Object_Attr_Record := VBP.Null_Object_Attr;
      Rep_Lab  : Unsigned_32 := REPLY_ERR;
   begin
      Find_Mount (Req.words (0), Found, Slot);
      if not Found or else Obj_ID = VBP.No_Object then
         Reply_Error (From, REPLY_ERR);
         return;
      end if;
      Acquire_Payload
        (From, Unsigned_64 (CVB.Contract (CVB.Op_Resize_File).Min_Loan_Bytes),
         Writable => Loan_Writable (CVB.Contract (CVB.Op_Resize_File).Loan),
         Mem => Mem, In_Base => In_Addr, Out_Base => Out_Addr, Bytes => Bytes, OK => OK);
      pragma Unreferenced (In_Addr);
      if not OK then
         Reply_Error (From, REPLY_ERR);
         return;
      end if;
      Resize_File (Slot, Obj_ID, New_Size, Attr, Rep_Lab);
      if Rep_Lab = REPLY_OK then
         Write_Attr_To_Out (Attr, Out_Addr);
      end if;
      Release_Payload (Mem);
      Reply_Error (From, Rep_Lab);
   end Handle_Resize_File;

   procedure Handle_Unlink (From : Process_ID; Req : Message) is
      Found       : Boolean;
      Slot        : Mount_Slot;
      Keep_Orphan : constant Boolean := Req.words (1) /= 0;
      Len_U64     : constant Unsigned_64 := Req.words (2);
      Mem         : MO.Memory := MO.No_Memory;
      In_Addr     : System.Address := System.Null_Address;
      Out_Addr    : System.Address := System.Null_Address;
      Bytes       : Unsigned_64 := 0;
      OK          : Boolean := False;
      Len         : Natural;
      Has_Attr    : Boolean := False;
      Attr        : VBP.Object_Attr_Record := VBP.Null_Object_Attr;
      Rep_Lab     : Unsigned_32 := REPLY_ERR;
   begin
      Find_Mount (Req.words (0), Found, Slot);
      if not Found or else Len_U64 not in 1 .. Unsigned_64 (MAXIMUM_PATH_BYTES) then
         Reply_Error (From, REPLY_ERR);
         return;
      end if;
      Len := Natural (Len_U64);
      Acquire_Payload
        (From, Unsigned_64'Max (Len_U64, Unsigned_64 (VBP.Object_Attr_Bytes)),
         Writable => Loan_Writable (CVB.Contract (CVB.Op_Unlink).Loan),
         Mem => Mem, In_Base => In_Addr, Out_Base => Out_Addr, Bytes => Bytes, OK => OK);
      if not OK then
         Reply_Error (From, REPLY_ERR);
         return;
      end if;
      declare
         --  SEC-025: single-read snapshot of unlink path into private BSS Scratch_Path.
         Shared : String (1 .. Len) with Import, Address => In_Addr;
      begin
         Scratch_Path (1 .. Len) := Shared;
      end;
      Unlink (Slot, Scratch_Path (1 .. Len), Keep_Orphan, Has_Attr, Attr, Rep_Lab);
      Write_Attr_To_Out ((if Has_Attr then Attr else VBP.Null_Object_Attr), Out_Addr);
      Release_Payload (Mem);
      Reply_Error (From, Rep_Lab);
   end Handle_Unlink;

   procedure Handle_Reclaim_Object (From : Process_ID; Req : Message) is
      Found   : Boolean;
      Slot    : Mount_Slot;
      Obj_ID  : constant VBP.Volume_Object_ID := VBP.Volume_Object_ID (Req.words (1));
      Rep_Lab : Unsigned_32 := REPLY_ERR;
   begin
      Find_Mount (Req.words (0), Found, Slot);
      if not Found or else Obj_ID = VBP.No_Object then
         Reply_Error (From, REPLY_ERR);
         return;
      end if;
      Reclaim_Object (Slot, Obj_ID, Rep_Lab);
      Reply_Error (From, Rep_Lab);
   end Handle_Reclaim_Object;

   procedure Handle_Rename (From : Process_ID; Req : Message) is
      Found         : Boolean;
      Slot          : Mount_Slot;
      Old_U64       : constant Unsigned_64 := Req.words (1);
      New_U64       : constant Unsigned_64 := Req.words (2);
      Keep_Replaced : constant Boolean := Req.words (3) /= 0;
      Mem           : MO.Memory := MO.No_Memory;
      In_Addr       : System.Address := System.Null_Address;
      Out_Addr      : System.Address := System.Null_Address;
      Bytes         : Unsigned_64 := 0;
      OK            : Boolean := False;
      Old_Len       : Natural;
      New_Len       : Natural;
      Has_Attr      : Boolean := False;
      Attr          : VBP.Object_Attr_Record := VBP.Null_Object_Attr;
      Rep_Lab       : Unsigned_32 := REPLY_ERR;
   begin
      Find_Mount (Req.words (0), Found, Slot);
      if not Found
        or else Old_U64 not in 1 .. Unsigned_64 (MAXIMUM_PATH_BYTES)
        or else New_U64 not in 1 .. Unsigned_64 (MAXIMUM_PATH_BYTES)
      then
         Reply_Error (From, REPLY_ERR);
         return;
      end if;
      Old_Len := Natural (Old_U64);
      New_Len := Natural (New_U64);
      Acquire_Payload
        (From, Unsigned_64'Max (Old_U64 + New_U64, Unsigned_64 (VBP.Object_Attr_Bytes)),
         Writable => Loan_Writable (CVB.Contract (CVB.Op_Rename).Loan),
         Mem => Mem, In_Base => In_Addr, Out_Base => Out_Addr, Bytes => Bytes, OK => OK);
      if not OK then
         Reply_Error (From, REPLY_ERR);
         return;
      end if;
      declare
         Total  : constant Natural := Old_Len + New_Len;
         --  SEC-025: single-read snapshot of rename paths into private BSS Scratch_Path.
         Shared : String (1 .. Total) with Import, Address => In_Addr;
      begin
         Scratch_Path (1 .. Total) := Shared;
      end;
      Rename
        (Slot,
         Scratch_Path (1 .. Old_Len),
         Scratch_Path (Old_Len + 1 .. Old_Len + New_Len),
         Keep_Replaced, Has_Attr, Attr, Rep_Lab);
      Write_Attr_To_Out ((if Has_Attr then Attr else VBP.Null_Object_Attr), Out_Addr);
      Release_Payload (Mem);
      Reply_Error (From, Rep_Lab);
   end Handle_Rename;

   procedure Handle_Mkdir (From : Process_ID; Req : Message) is
      Found         : Boolean;
      Slot          : Mount_Slot;
      Len_U64       : constant Unsigned_64 := Req.words (1);
      Mem           : MO.Memory := MO.No_Memory;
      In_Addr       : System.Address := System.Null_Address;
      Out_Addr      : System.Address := System.Null_Address;
      Bytes         : Unsigned_64 := 0;
      OK            : Boolean := False;
      Len           : Natural;
      Created       : VBP.Volume_Object_ID := VBP.No_Object;
      Parent_Failed : Boolean := False;
      Rep_Lab       : Unsigned_32 := REPLY_ERR;
   begin
      Find_Mount (Req.words (0), Found, Slot);
      if not Found or else Len_U64 not in 1 .. Unsigned_64 (MAXIMUM_PATH_BYTES) then
         Reply_Error (From, REPLY_ERR);
         return;
      end if;
      Len := Natural (Len_U64);
      Acquire_Payload
        (From, Len_U64,
         Writable => Loan_Writable (CVB.Contract (CVB.Op_Mkdir).Loan),
         Mem => Mem, In_Base => In_Addr, Out_Base => Out_Addr, Bytes => Bytes, OK => OK);
      pragma Unreferenced (Out_Addr);
      if not OK then
         Reply_Error (From, REPLY_ERR);
         return;
      end if;
      declare
         --  SEC-025: single-read snapshot of mkdir path into private BSS Scratch_Path.
         Shared : String (1 .. Len) with Import, Address => In_Addr;
      begin
         Scratch_Path (1 .. Len) := Shared;
      end;
      Release_Payload (Mem);

      Make_Directory (Slot, Scratch_Path (1 .. Len), Created, Parent_Failed, Rep_Lab);
      if Parent_Failed then
         Reply_Words (From, Rep_Lab, [0 => 0, 1 => 1, others => 0], 2);
      else
         Reply_Words (From, Rep_Lab, [0 => Unsigned_64 (Created), 1 => 0, others => 0], 2);
      end if;
   end Handle_Mkdir;

   procedure Handle_Rmdir (From : Process_ID; Req : Message) is
      Found    : Boolean;
      Slot     : Mount_Slot;
      Len_U64  : constant Unsigned_64 := Req.words (1);
      Mem      : MO.Memory := MO.No_Memory;
      In_Addr  : System.Address := System.Null_Address;
      Out_Addr : System.Address := System.Null_Address;
      Bytes    : Unsigned_64 := 0;
      OK       : Boolean := False;
      Len      : Natural;
      Removed  : VBP.Volume_Object_ID := VBP.No_Object;
      Rep_Lab  : Unsigned_32 := REPLY_ERR;
   begin
      Find_Mount (Req.words (0), Found, Slot);
      if not Found or else Len_U64 not in 1 .. Unsigned_64 (MAXIMUM_PATH_BYTES) then
         Reply_Error (From, REPLY_ERR);
         return;
      end if;
      Len := Natural (Len_U64);
      Acquire_Payload
        (From, Len_U64,
         Writable => Loan_Writable (CVB.Contract (CVB.Op_Rmdir).Loan),
         Mem => Mem, In_Base => In_Addr, Out_Base => Out_Addr, Bytes => Bytes, OK => OK);
      pragma Unreferenced (Out_Addr);
      if not OK then
         Reply_Error (From, REPLY_ERR);
         return;
      end if;
      declare
         --  SEC-025: single-read snapshot of rmdir path into private BSS Scratch_Path.
         Shared : String (1 .. Len) with Import, Address => In_Addr;
      begin
         Scratch_Path (1 .. Len) := Shared;
      end;
      Release_Payload (Mem);

      Remove_Directory (Slot, Scratch_Path (1 .. Len), Removed, Rep_Lab);
      Reply_Words (From, Rep_Lab, [0 => Unsigned_64 (Removed), others => 0], 1);
   end Handle_Rmdir;

   ---------------------------------------------------------------------------
   --  Dispatch, ring polling, and Foundation.Service glue
   ---------------------------------------------------------------------------
   procedure Dispatch_Op (From : Process_ID; Request : Message) is
      Found : Boolean;
      Op    : CVB.Op_Kind;
   begin
      if not Is_Authorized (From, Request) then
         Reply_Error (From, REPLY_ACCESS_DENIED);
         return;
      end if;
      CVB.Lookup_Op (Operation_Label (Request.tag.label), Found, Op);
      if not Found then
         Reply_Error (From, REPLY_ERR);
         return;
      end if;
      case Op is
         when CVB.Op_Mount              => Handle_Mount (From, Request);
         when CVB.Op_Flush_Volume       => Handle_Flush_Volume (From, Request);
         when CVB.Op_Rebind             => Handle_Rebind (From, Request);
         when CVB.Op_Stat_Volume        => Handle_Stat_Volume (From, Request);
         when CVB.Op_Lookup_Path        => Handle_Lookup_Path (From, Request);
         when CVB.Op_Lookup_Child       => Handle_Lookup_Child (From, Request);
         when CVB.Op_Stat_Object        => Handle_Stat_Object (From, Request);
         when CVB.Op_Read_Dir           => Handle_Read_Dir (From, Request);
         when CVB.Op_Read_Data          => Handle_Read_Data (From, Request);
         when CVB.Op_Write_Data         => Handle_Write_Data (From, Request);
         when CVB.Op_Create_File        => Handle_Create_File (From, Request);
         when CVB.Op_Resize_File        => Handle_Resize_File (From, Request);
         when CVB.Op_Unlink             => Handle_Unlink (From, Request);
         when CVB.Op_Reclaim_Object     => Handle_Reclaim_Object (From, Request);
         when CVB.Op_Rename             => Handle_Rename (From, Request);
         when CVB.Op_Mkdir              => Handle_Mkdir (From, Request);
         when CVB.Op_Rmdir              => Handle_Rmdir (From, Request);
         when CVB.Op_Open_Backend_Ring  => Handle_Open_Ring (From, Request);
         when CVB.Op_Close_Backend_Ring => Handle_Close_Ring (From, Request);
         when CVB.Op_Read_Dir_Pages     => Handle_Read_Dir_Pages (From, Request);
      end case;
   end Dispatch_Op;

   procedure Drain_Ring (Found_Work : out Boolean) is
      Sub       : VBC.Queues.Submission;
      Got       : Boolean;
      Ring_Take : Boolean;
      Ring_Comp : Boolean;
      Drained   : Natural := 0;
      Wake_Out  : Unsigned_64;
      pragma Unreferenced (Wake_Out);
   begin
      Found_Work := False;
      if not Ring_Open then
         return;
      end if;
      if VBC.Armed_For_Requests (Channel) then
         VBC.Disarm_For_Requests (Channel);
      end if;

      while Drained < Max_Drain_Batch and then VBC.Can_Take (Channel) loop
         VBC.Take (Channel, Sub, Got, Ring_Take);
         exit when not Got;
         if Ring_Take then
            Wake_Out := N.Wake (Peer_Waker);
         end if;

         declare
            Synth : Message := NULL_MESSAGE;
         begin
            Synth.tag :=
              (label    => Sub.Item.Opcode,
               length   => 4,
               protocol => 0,
               ipc      => <>,
               reserved => 0);
            Synth.words        := [0 => Sub.Item.W0, 1 => Sub.Item.W1,
                                   2 => Sub.Item.W2, 3 => Sub.Item.W3];
            Synth.senderDomain := Domain_Identities.System_Domain;

            Current_Reply :=
              (Reply_Label => REPLY_ERR, Word_Count => 0, others => 0);
            In_Call := True;
            Dispatch_Op (Ring_Owner, Synth);
            In_Call := False;
         end;

         VBC.Complete (Channel, Sub.Tag, Current_Reply, Ring_Comp);
         if Ring_Comp then
            Wake_Out := N.Wake (Peer_Waker);
         end if;
         Drained    := Drained + 1;
         Found_Work := True;
      end loop;
   end Drain_Ring;

   procedure Init_Filesystem (OK : out Boolean) is
   begin
      if H.Valid (Active_Devmgr) then
         RT.Report_Driver_Ready (Active_Devmgr, Ready => True);
      end if;
      debugPrint (Service_Name & ".svc: ready" & ASCII.LF);
      OK := True;
   end Init_Filesystem;

   procedure Handle_Service_Request
     (From    : Process_ID;
      Request : Message;
      Done    : in out Boolean)
   is
      pragma Unreferenced (Done);
   begin
      Dispatch_Op (From, Request);
   end Handle_Service_Request;

   procedure Poll_Filesystem_Ring
     (Found_Work  : out Boolean;
      From        : out Process_ID;
      Request     : out Message;
      Got_Request : out Boolean;
      Done        : in out Boolean)
   is
      pragma Unreferenced (Done);
   begin
      From        := No_Process;
      Request     := NULL_MESSAGE;
      Got_Request := False;
      Drain_Ring (Found_Work);
      if not Found_Work then
         RT.Poll_Request (From, Request, Got_Request);
      end if;
   end Poll_Filesystem_Ring;

   procedure Before_Filesystem_Sleep
     (Skip_Sleep  : out Boolean;
      From        : out Process_ID;
      Request     : out Message;
      Got_Request : out Boolean;
      Done        : in out Boolean)
   is
      pragma Unreferenced (Done);
      Worked : Boolean := False;
   begin
      Skip_Sleep  := False;
      From        := No_Process;
      Request     := NULL_MESSAGE;
      Got_Request := False;
      if Ring_Open then
         Drain_Ring (Worked);
         if Worked then
            Skip_Sleep := True;
            return;
         end if;
         if not VBC.Arm_For_Requests (Channel) then
            Drain_Ring (Worked);
            Skip_Sleep := True;
            return;
         end if;
      end if;
      RT.Poll_Request (From, Request, Got_Request);
      if Got_Request then
         Skip_Sleep := True;
      end if;
   end Before_Filesystem_Sleep;

   procedure Quiesce_Filesystem is
      Dirty_After : Boolean;
      Rep_Lab     : Unsigned_32;
      pragma Warnings (Off, Dirty_After);
      pragma Warnings (Off, Rep_Lab);
   begin
      Close_Ring;
      for S in Mount_Slot loop
         if Mounts (S).Used then
            if Should_Flush_On_Quiesce (S) then
               Flush_Volume (S, Detach => True, Dirty_After => Dirty_After, Reply_Label => Rep_Lab);
            end if;
            Retire_Slot (S);
         end if;
      end loop;
   end Quiesce_Filesystem;

   package Inner_Service is new CuBit.Foundation.Service
     (Service_Role              => Service_Role,
      Max_Carried_Handles       => Max_Carried_Handles,
      Route_Console_To_Logstore => Route_Console_To_Logstore,
      Init                      => Init_Filesystem,
      Handle_Request            => Handle_Service_Request,
      Quiesce                   => Quiesce_Filesystem,
      Poll_While_Busy_Window_Us => Poll_While_Busy_Window_Us,
      Direct_Receive_On_Sleep   => True,
      Poll_While_Busy_Active    => Ring_Active,
      Poll_While_Busy           => Poll_Filesystem_Ring,
      Before_Sleep              => Before_Filesystem_Sleep);

   procedure Run
     (Devmgr       : H.Endpoint     := H.No_Endpoint;
      Registration : H.Notification := H.No_Notification)
   is
   begin
      Active_Devmgr := Devmgr;
      Inner_Service.Run (Registration => Registration);
   end Run;

end CuBit.Foundation.Filesystem;
