------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Userspace VirtIO-Serial / VirtIO-Console multiport driver
--  (1AF4:1003 transitional / 1AF4:1043 modern).
--
--  @description
--  Pure byte-stream transport driver exposing named virtserialport channels
--  (e.g. "com.redhat.spice.0" for QEMU VDAgent clipboard and
--  "org.qemu.guest_agent.0" for QEMU Guest Agent) to guest-tools.svc via
--  CuBit.Virtio_Serial_Protocol. Contains zero protocol interpretation.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System; use System;
with System.Storage_Elements; use System.Storage_Elements;

with CuBit.Barriers;
with CuBit.Device_Interrupts;
with CuBit.Foundation;
with CuBit.Foundation.Driver;
with CuBit.Foundation.Lifecycle;
with CuBit.Foundation.Runtime;
with CuBit.Handles;
with CuBit.Handles.Memory_Objects;
with CuBit.Launch_Configurations;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Monotonic;
with CuBit.String;
with CuBit.Virtio_Modern;
with CuBit.Virtio_Serial_Control;
with CuBit.Virtio_Serial_Protocol;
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
   package Ctrl renames CuBit.Virtio_Serial_Control;
   package VSP  renames CuBit.Virtio_Serial_Protocol;
   package ML   renames CuBit.Memory_Loans;
   package MO   renames CuBit.Handles.Memory_Objects;

   use type VT.Queue_Index;

   --  VirtIO-Console feature bit 1: VIRTIO_CONSOLE_F_MULTIPORT.
   F_MULTIPORT : constant VT.Feature_Bits := 2;

   --  VirtIO-Console control events (VirtIO 1.2 section 5.3.6.2).
   EV_DEVICE_READY : constant Unsigned_16 := 0;
   EV_PORT_ADD     : constant Unsigned_16 := 1;
   EV_PORT_REMOVE  : constant Unsigned_16 := 2;
   EV_PORT_READY   : constant Unsigned_16 := 3;
   EV_PORT_OPEN    : constant Unsigned_16 := 6;
   EV_PORT_NAME    : constant Unsigned_16 := 7;

   type Control_Msg is record
      Id    : Unsigned_32 := 0;
      Event : Unsigned_16 := 0;
      Value : Unsigned_16 := 0;
   end record with Size => 64;
   for Control_Msg use record
      Id    at 0 range 0 .. 31;
      Event at 4 range 0 .. 15;
      Value at 6 range 0 .. 15;
   end record;

   MAX_PORTS     : constant := VSP.Max_Ports;         --  4 ports (0 .. 3)
   TOTAL_QUEUES  : constant := 2 + 2 * MAX_PORTS;     --  10 queues (0 .. 9)
   QUEUE_CAP     : constant VT.Ring_Capacity := 16;
   MSIX_ENTRY    : constant VT.MSIX_Vector := 0;
   CTRL_RX_Q     : constant VT.Queue_Index := 2;
   CTRL_TX_Q     : constant VT.Queue_Index := 3;

   subtype Ring_Idx is Natural range 0 .. QUEUE_CAP - 1;
   subtype Port_Idx is Natural range 0 .. MAX_PORTS - 1;

   function Port_RX_Queue (P : Port_Idx) return VT.Queue_Index is
     (if P = 0 then 0 else VT.Queue_Index (2 * P + 2));

   function Port_TX_Queue (P : Port_Idx) return VT.Queue_Index is
     (if P = 0 then 1 else VT.Queue_Index (2 * P + 3));

   --  DMA layout inside 512 KiB (order 7) at DMA_BASE:
   --    0x00000 .. 0x09FFF : 10 virtqueues x 4 KiB each = 40 KiB
   --    0x0A000 .. 0x0AFFF : Control RX buffers (16 x 256 B = 4 KiB)
   --    0x0B000 .. 0x0BFFF : Control TX buffer (4 KiB)
   --    0x0C000 .. 0x4BFFF : 4 ports x 16 RX bufs x 4 KiB = 256 KiB
   --    0x4C000 .. 0x5BFFF : 4 ports x 16 KiB TX buf      =  64 KiB
   --    Total = 0x5C000 = 376,832 bytes <= 524,288 bytes.
   DMA_BASE       : constant System.Address := To_Address (16#0000_7000_0000_0000#);
   VRING_STRIDE   : constant Storage_Offset := 16#01000#;
   DESC_OFF       : constant Storage_Offset := 16#00000#;
   AVAIL_OFF      : constant Storage_Offset := 16#00400#;
   USED_OFF       : constant Storage_Offset := 16#00800#;
   CTRL_RX_OFF    : constant Storage_Offset := 16#0A000#;
   CTRL_RX_STRIDE : constant Storage_Offset := 256;
   CTRL_TX_OFF    : constant Storage_Offset := 16#0B000#;
   PORT_RX_BASE   : constant Storage_Offset := 16#0C000#;
   PORT_RX_BUF_SZ : constant                := 4096;
   PORT_RX_STRIDE : constant Storage_Offset := Storage_Offset (QUEUE_CAP * PORT_RX_BUF_SZ);
   PORT_TX_BASE   : constant Storage_Offset := 16#4C000#;
   PORT_TX_STRIDE : constant Storage_Offset := Storage_Offset (VSP.Max_Transfer_Bytes);

   pragma Compile_Time_Error
     (Natural (PORT_TX_BASE) + MAX_PORTS * Natural (PORT_TX_STRIDE) > Ctrl.DMA_Bytes,
      "virtio-serial DMA layout exceeds allocated DMA region");

   type Desc_Array  is array (Ring_Idx) of VT.Vring_Desc;
   type Avail_Array is array (Ring_Idx) of Unsigned_16;
   type Vring_Avail is record
      Flags : Unsigned_16;
      Idx   : Unsigned_16;
      Ring  : Avail_Array;
   end record with Volatile;
   for Vring_Avail use record
      Flags at 0 range 0 .. 15;
      Idx   at 2 range 0 .. 15;
      Ring  at 4 range 0 .. QUEUE_CAP * 16 - 1;
   end record;

   type Used_Array is array (Ring_Idx) of VT.Used_Elem;
   type Vring_Used is record
      Flags : Unsigned_16;
      Idx   : Unsigned_16;
      Ring  : Used_Array;
   end record with Volatile;
   for Vring_Used use record
      Flags at 0 range 0 .. 15;
      Idx   at 2 range 0 .. 15;
      Ring  at 4 range 0 .. QUEUE_CAP * 64 - 1;
   end record;

   function Vring_Base (Q : VT.Queue_Index) return System.Address is
     (DMA_BASE + Storage_Offset (Q) * VRING_STRIDE);

   function Vring_Phys (Q : VT.Queue_Index; DMA_Phys : Unsigned_64) return Unsigned_64 is
     (DMA_Phys + Unsigned_64 (Q) * Unsigned_64 (VRING_STRIDE));

   Transport       : VM.Transport;
   Transport_Bound : Boolean := False;
   Trackers        : array (VT.Queue_Index range 0 .. TOTAL_QUEUES - 1) of VQ.Queue_Tracker;
   Queue_Ready     : array (VT.Queue_Index range 0 .. TOTAL_QUEUES - 1) of Boolean := [others => False];
   DMA_Phys        : Unsigned_64 := 0;
   Has_IRQ         : Boolean := False;
   Faulted         : Boolean := False;
   Max_Dev_Ports   : Natural := MAX_PORTS;

   --  Per-port state + 32 KiB circular RX FIFO so incoming host bytes are
   --  never dropped while guest-tools polls.
   FIFO_SIZE : constant := 32_768;
   type FIFO_Array is array (0 .. FIFO_SIZE - 1) of Unsigned_8;

   type Port_State is record
      Added      : Boolean := False;
      Host_Open  : Boolean := False;
      Guest_Open : Boolean := False;
      Name       : String (1 .. VSP.Max_Port_Name) := [others => ' '];
      Name_Len   : Natural range 0 .. VSP.Max_Port_Name := 0;
      Head       : Natural range 0 .. FIFO_SIZE - 1 := 0;
      Tail       : Natural range 0 .. FIFO_SIZE - 1 := 0;
      Count      : Natural range 0 .. FIFO_SIZE := 0;
      Buf        : FIFO_Array := [others => 0];
   end record;
   Ports : array (Port_Idx) of Port_State;

   procedure Print_Dec (Value : Unsigned_64) is
      Text : constant String := Value'Image;
   begin
      debugPrint (Text (Text'First + 1 .. Text'Last));
   end Print_Dec;

   procedure FIFO_Push (P : Port_Idx; Src : System.Address; Len : Natural) is
      Bytes : array (0 .. Len - 1) of Unsigned_8 with Import, Address => Src;
   begin
      for I in 0 .. Len - 1 loop
         exit when Ports (P).Count = FIFO_SIZE;
         Ports (P).Buf (Ports (P).Tail) := Bytes (I);
         Ports (P).Tail := (Ports (P).Tail + 1) mod FIFO_SIZE;
         Ports (P).Count := Ports (P).Count + 1;
      end loop;
   end FIFO_Push;

   procedure FIFO_Pop (P : Port_Idx; Dst : System.Address; Max_Len : Natural; Got : out Natural) is
      Take : constant Natural := Natural'Min (Max_Len, Ports (P).Count);
   begin
      Got := Take;
      if Take = 0 then
         return;
      end if;
      declare
         Bytes : array (0 .. Take - 1) of Unsigned_8 with Import, Address => Dst;
      begin
         for I in 0 .. Take - 1 loop
            Bytes (I) := Ports (P).Buf (Ports (P).Head);
            Ports (P).Head := (Ports (P).Head + 1) mod FIFO_SIZE;
            Ports (P).Count := Ports (P).Count - 1;
         end loop;
      end;
   end FIFO_Pop;

   ---------------------------------------------------------------------------
   --  Queue helpers
   ---------------------------------------------------------------------------
   procedure Init_Queue (Q : VT.Queue_Index; OK : out Boolean) is
      Limit : constant Unsigned_16 := VM.Queue_Limit (Transport, Q);
   begin
      OK := False;
      if Limit < Unsigned_16 (QUEUE_CAP) then
         return;
      end if;
      declare
         Zero : array (0 .. 4095) of Unsigned_8 with Import, Address => Vring_Base (Q);
      begin
         Zero := [others => 0];
      end;
      VQ.Init (Trackers (Q), QUEUE_CAP);
      VM.Setup_Queue
        (T           => Transport,
         Index       => Q,
         Size        => QUEUE_CAP,
         Desc_Phys   => Vring_Phys (Q, DMA_Phys) + Unsigned_64 (DESC_OFF),
         Driver_Phys => Vring_Phys (Q, DMA_Phys) + Unsigned_64 (AVAIL_OFF),
         Device_Phys => Vring_Phys (Q, DMA_Phys) + Unsigned_64 (USED_OFF),
         Vector      => (if Has_IRQ then MSIX_ENTRY else VT.No_Vector),
         OK          => OK);
      Queue_Ready (Q) := OK;
   end Init_Queue;

   procedure Post_RX_Buf
     (Q       : VT.Queue_Index;
      Id      : Ring_Idx;
      Phys    : Unsigned_64;
      Buf_Len : Unsigned_32)
   is
      Descs : Desc_Array  with Import, Volatile, Address => Vring_Base (Q) + DESC_OFF;
      Avail : Vring_Avail with Import, Address => Vring_Base (Q) + AVAIL_OFF;
      Slot  : VT.Desc_Index;
      OK    : Boolean;
   begin
      Descs (Id) := (Addr => Phys, Len => Buf_Len, Flags => VT.Desc_F_Write, Next => 0);
      VQ.Note_Submit (Trackers (Q), Slot, OK);
      if OK then
         Avail.Ring (Ring_Idx (Slot)) := Unsigned_16 (Id);
         CuBit.Barriers.Full_Barrier;
         Avail.Idx := Trackers (Q).Avail_Idx;
      end if;
   end Post_RX_Buf;

   procedure Send_TX_Sync
     (Q        : VT.Queue_Index;
      Phys     : Unsigned_64;
      Len      : Unsigned_32;
      OK       : out Boolean)
   is
      Descs      : Desc_Array  with Import, Volatile, Address => Vring_Base (Q) + DESC_OFF;
      Avail      : Vring_Avail with Import, Address => Vring_Base (Q) + AVAIL_OFF;
      Used       : Vring_Used  with Import, Address => Vring_Base (Q) + USED_OFF;
      D_Id, Slot : VT.Desc_Index;
      Got_D, Sub, Valid_Idx, Took : Boolean;
      Pending    : Natural;
      Used_Entry : VT.Used_Elem;
      Deadline   : constant Unsigned_64 := CuBit.Monotonic.Milliseconds + 2_000;
      Ignore_U64 : Unsigned_64;
   begin
      OK := False;
      if Faulted or else not Queue_Ready (Q) or else Len = 0 then
         return;
      end if;
      VQ.Alloc_Desc (Trackers (Q), D_Id, Got_D);
      if not Got_D then
         return;
      end if;
      Descs (Ring_Idx (D_Id)) := (Addr => Phys, Len => Len, Flags => 0, Next => 0);
      VQ.Note_Submit (Trackers (Q), Slot, Sub);
      if not Sub then
         VQ.Free_Desc (Trackers (Q), D_Id, Took);
         return;
      end if;
      Avail.Ring (Ring_Idx (Slot)) := Unsigned_16 (D_Id);
      CuBit.Barriers.Full_Barrier;
      Avail.Idx := Trackers (Q).Avail_Idx;
      CuBit.Barriers.Full_Barrier;
      VM.Notify (Transport, Q);

      loop
         CuBit.Barriers.Full_Barrier;
         VQ.Check_Used (Trackers (Q), Used.Idx, Pending, Valid_Idx);
         if not Valid_Idx then
            VM.Fail (Transport);
            Faulted := True;
            return;
         end if;
         exit when Pending > 0;
         if CuBit.Monotonic.Milliseconds >= Deadline then
            return;
         end if;
         if Wait_For_Activity_Until (CuBit.Monotonic.Milliseconds + 2) = Unavailable then
            Ignore_U64 := CuBit.Waits.Sleep_For (1);
         end if;
      end loop;

      VQ.Take_Used (Trackers (Q), Slot, Took);
      Used_Entry := Used.Ring (Ring_Idx (Slot));
      pragma Unreferenced (Used_Entry);
      VQ.Free_Desc (Trackers (Q), D_Id, Took);
      OK := True;
   end Send_TX_Sync;

   procedure Send_Control (Port : Unsigned_32; Event : Unsigned_16; Value : Unsigned_16) is
      Wire : Control_Msg with Import, Address => DMA_BASE + CTRL_TX_OFF;
      OK   : Boolean;
   begin
      Wire := (Id => Port, Event => Event, Value => Value);
      CuBit.Barriers.Full_Barrier;
      Send_TX_Sync (CTRL_TX_Q, DMA_Phys + Unsigned_64 (CTRL_TX_OFF), 8, OK);
   end Send_Control;

   ---------------------------------------------------------------------------
   --  Drain control RX and data RX queues
   ---------------------------------------------------------------------------
   procedure Drain_Control is
      Used      : Vring_Used with Import, Address => Vring_Base (CTRL_RX_Q) + USED_OFF;
      Pending   : Natural;
      Valid_Idx : Boolean;
      Slot      : VT.Desc_Index;
      Took      : Boolean;
      Entry_U   : VT.Used_Elem;
      Reposted  : Boolean := False;
   begin
      if Faulted or else not Queue_Ready (CTRL_RX_Q) then
         return;
      end if;
      CuBit.Barriers.Full_Barrier;
      VQ.Check_Used (Trackers (CTRL_RX_Q), Used.Idx, Pending, Valid_Idx);
      if not Valid_Idx then
         VM.Fail (Transport);
         Faulted := True;
         return;
      end if;
      for Step in 1 .. Pending loop
         VQ.Take_Used (Trackers (CTRL_RX_Q), Slot, Took);
         Entry_U := Used.Ring (Ring_Idx (Slot));
         if VQ.Valid_Used_Id (Trackers (CTRL_RX_Q), Entry_U.Id) then
            declare
               Id   : constant Ring_Idx := Ring_Idx (Entry_U.Id);
               Off  : constant Storage_Offset := CTRL_RX_OFF + Storage_Offset (Id) * CTRL_RX_STRIDE;
               Msg  : Control_Msg with Import, Address => DMA_BASE + Off;
               Copy : constant Control_Msg := Msg;
            begin
               if Entry_U.Len >= 8 and then Copy.Id < Unsigned_32 (MAX_PORTS) then
                  declare
                     P : constant Port_Idx := Port_Idx (Copy.Id);
                  begin
                     case Copy.Event is
                        when EV_PORT_ADD =>
                           Ports (P).Added := True;
                           Send_Control (Copy.Id, EV_PORT_READY, 1);
                        when EV_PORT_REMOVE =>
                           Ports (P).Added := False;
                           Ports (P).Host_Open := False;
                           Ports (P).Guest_Open := False;
                           Ports (P).Name_Len := 0;
                        when EV_PORT_OPEN =>
                           Ports (P).Host_Open := Copy.Value /= 0;
                        when EV_PORT_NAME =>
                           declare
                              Extra : constant Natural :=
                                (if Entry_U.Len > 8 then Natural (Entry_U.Len - 8) else 0);
                              Lim   : constant Natural := Natural'Min (Extra, VSP.Max_Port_Name);
                              Raw   : array (1 .. Lim) of Unsigned_8
                                with Import, Address => DMA_BASE + Off + 8;
                              Nlen  : Natural := 0;
                           begin
                              for K in 1 .. Lim loop
                                 exit when Raw (K) = 0;
                                 Nlen := Nlen + 1;
                                 Ports (P).Name (Nlen) :=
                                   (if Raw (K) in 16#20# .. 16#7E#
                                    then Character'Val (Raw (K)) else '?');
                              end loop;
                              Ports (P).Name_Len := Nlen;
                              debugPrint ("virtio-serial: port ");
                              Print_Dec (Unsigned_64 (P));
                              debugPrint (" named """ & Ports (P).Name (1 .. Nlen) & """" & LF);
                           end;
                        when others =>
                           null;
                     end case;
                  end;
               end if;
               Post_RX_Buf
                 (CTRL_RX_Q, Id, DMA_Phys + Unsigned_64 (Off), Unsigned_32 (CTRL_RX_STRIDE));
               Reposted := True;
            end;
         end if;
      end loop;
      if Reposted then
         CuBit.Barriers.Full_Barrier;
         VM.Notify (Transport, CTRL_RX_Q);
      end if;
   end Drain_Control;

   procedure Drain_Port_RX (P : Port_Idx) is
      Q         : constant VT.Queue_Index := Port_RX_Queue (P);
      Used      : Vring_Used with Import, Address => Vring_Base (Q) + USED_OFF;
      Pending   : Natural;
      Valid_Idx : Boolean;
      Slot      : VT.Desc_Index;
      Took      : Boolean;
      Entry_U   : VT.Used_Elem;
      Reposted  : Boolean := False;
   begin
      if Faulted or else not Queue_Ready (Q) then
         return;
      end if;
      CuBit.Barriers.Full_Barrier;
      VQ.Check_Used (Trackers (Q), Used.Idx, Pending, Valid_Idx);
      if not Valid_Idx then
         VM.Fail (Transport);
         Faulted := True;
         return;
      end if;
      for Step in 1 .. Pending loop
         VQ.Take_Used (Trackers (Q), Slot, Took);
         Entry_U := Used.Ring (Ring_Idx (Slot));
         if VQ.Valid_Used_Id (Trackers (Q), Entry_U.Id) then
            declare
               Id  : constant Ring_Idx := Ring_Idx (Entry_U.Id);
               Off : constant Storage_Offset :=
                 PORT_RX_BASE + Storage_Offset (P) * PORT_RX_STRIDE
                 + Storage_Offset (Id * PORT_RX_BUF_SZ);
               Got : constant Natural := Natural'Min (Natural (Entry_U.Len), PORT_RX_BUF_SZ);
            begin
               if Got > 0 then
                  FIFO_Push (P, DMA_BASE + Off, Got);
               end if;
               Post_RX_Buf (Q, Id, DMA_Phys + Unsigned_64 (Off), PORT_RX_BUF_SZ);
               Reposted := True;
            end;
         end if;
      end loop;
      if Reposted then
         CuBit.Barriers.Full_Barrier;
         VM.Notify (Transport, Q);
      end if;
   end Drain_Port_RX;

   procedure Drain_All is
   begin
      Drain_Control;
      for P in Port_Idx loop
         if Ports (P).Added then
            Drain_Port_RX (P);
         end if;
      end loop;
   end Drain_All;

   procedure Reply_Msg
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
   end Reply_Msg;

   ---------------------------------------------------------------------------
   --  IPC Handlers (CuBit.Virtio_Serial_Protocol)
   ---------------------------------------------------------------------------
   procedure Handle_Open_Port (Sender : Process_ID; Msg : Message) is
      Nlen   : constant Unsigned_64 := Msg.words (0);
      Mem    : MO.Memory;
      Base   : System.Address;
      Mapped : Unsigned_64;
      OK     : Boolean;
      Wanted : String (1 .. VSP.Max_Port_Name) := [others => ' '];
   begin
      Drain_All;
      if Msg.tag.length < 1 or else Nlen = 0 or else Nlen > VSP.Max_Port_Name then
         Reply_Msg (Sender, VSP.Reply_Err, Len => 0);
         return;
      end if;
      ML.Map_Offered (Sender, Nlen, False, Mem, Base, Mapped, OK);
      if not OK then
         Reply_Msg (Sender, VSP.Reply_Err, Len => 0);
         return;
      end if;
      declare
         Src : String (1 .. Natural (Nlen)) with Import, Address => Base;
      begin
         Wanted (1 .. Natural (Nlen)) := Src;
      end;
      ML.Close_Mapped (Mem);

      for P in Port_Idx loop
         if Ports (P).Added and then Ports (P).Name_Len = Natural (Nlen)
           and then Ports (P).Name (1 .. Ports (P).Name_Len) = Wanted (1 .. Natural (Nlen))
         then
            if not Ports (P).Guest_Open then
               Ports (P).Guest_Open := True;
               Send_Control (Unsigned_32 (P), EV_PORT_OPEN, 1);
            end if;
            Reply_Msg (Sender, VSP.Reply_OK,
                       W0 => Unsigned_64 (P),
                       W1 => (if Ports (P).Host_Open then 1 else 0),
                       Len => 2);
            return;
         end if;
      end loop;
      Reply_Msg (Sender, VSP.Reply_Not_Found, Len => 0);
   end Handle_Open_Port;

   procedure Handle_Close_Port (Sender : Process_ID; Msg : Message) is
      P_Raw : constant Unsigned_64 := Msg.words (0);
   begin
      if Msg.tag.length < 1 or else P_Raw >= MAX_PORTS then
         Reply_Msg (Sender, VSP.Reply_Err, Len => 0);
         return;
      end if;
      declare
         P : constant Port_Idx := Port_Idx (P_Raw);
      begin
         if Ports (P).Guest_Open then
            Ports (P).Guest_Open := False;
            Send_Control (Unsigned_32 (P), EV_PORT_OPEN, 0);
         end if;
      end;
      Reply_Msg (Sender, VSP.Reply_OK, Len => 0);
   end Handle_Close_Port;

   procedure Handle_Write_Port (Sender : Process_ID; Msg : Message) is
      P_Raw  : constant Unsigned_64 := Msg.words (0);
      Count  : constant Unsigned_64 := Msg.words (1);
      Mem    : MO.Memory;
      Base   : System.Address;
      Mapped : Unsigned_64;
      OK     : Boolean;
      Copied : System.Address;
      pragma Unreferenced (Copied);
   begin
      Drain_All;
      if Msg.tag.length < 2 or else P_Raw >= MAX_PORTS or else Count > VSP.Max_Transfer_Bytes then
         Reply_Msg (Sender, VSP.Reply_Err, Len => 0);
         return;
      end if;
      if Count = 0 then
         Reply_Msg (Sender, VSP.Reply_OK, W0 => 0, Len => 1);
         return;
      end if;
      declare
         P   : constant Port_Idx := Port_Idx (P_Raw);
         Off : constant Storage_Offset := PORT_TX_BASE + Storage_Offset (P) * PORT_TX_STRIDE;
      begin
         if not Ports (P).Added or else not Ports (P).Guest_Open then
            Reply_Msg (Sender, VSP.Reply_Not_Found, Len => 0);
            return;
         end if;
         ML.Map_Offered (Sender, Count, False, Mem, Base, Mapped, OK);
         if not OK then
            Reply_Msg (Sender, VSP.Reply_Err, Len => 0);
            return;
         end if;
         Copied := CuBit.String.memcpy (DMA_BASE + Off, Base, Storage_Count (Count));
         ML.Close_Mapped (Mem);
         CuBit.Barriers.Full_Barrier;
         Send_TX_Sync (Port_TX_Queue (P), DMA_Phys + Unsigned_64 (Off), Unsigned_32 (Count), OK);
         if OK then
            Reply_Msg (Sender, VSP.Reply_OK, W0 => Count, Len => 1);
         else
            Reply_Msg (Sender, VSP.Reply_IO_Error, Len => 0);
         end if;
      end;
   end Handle_Write_Port;

   procedure Handle_Read_Port (Sender : Process_ID; Msg : Message) is
      P_Raw   : constant Unsigned_64 := Msg.words (0);
      Max_Req : constant Unsigned_64 := Msg.words (1);
      Mem     : MO.Memory;
      Base    : System.Address;
      Mapped  : Unsigned_64;
      OK      : Boolean;
      Got     : Natural := 0;
   begin
      Drain_All;
      if Msg.tag.length < 2 or else P_Raw >= MAX_PORTS
        or else Max_Req = 0 or else Max_Req > VSP.Max_Transfer_Bytes
      then
         Reply_Msg (Sender, VSP.Reply_Err, Len => 0);
         return;
      end if;
      declare
         P : constant Port_Idx := Port_Idx (P_Raw);
      begin
         if not Ports (P).Added then
            Reply_Msg (Sender, VSP.Reply_Not_Found, Len => 0);
            return;
         end if;
         ML.Map_Offered (Sender, Max_Req, True, Mem, Base, Mapped, OK);
         if not OK then
            Reply_Msg (Sender, VSP.Reply_Err, Len => 0);
            return;
         end if;
         FIFO_Pop (P, Base, Natural (Max_Req), Got);
         ML.Close_Mapped (Mem);
         Reply_Msg (Sender, VSP.Reply_OK,
                    W0 => Unsigned_64 (Got),
                    W1 => (if Ports (P).Host_Open then 1 else 0),
                    Len => 2);
      end;
   end Handle_Read_Port;

   procedure Handle_Port_Status (Sender : Process_ID; Msg : Message) is
      P_Raw : constant Unsigned_64 := Msg.words (0);
   begin
      Drain_All;
      if Msg.tag.length < 1 or else P_Raw >= MAX_PORTS then
         Reply_Msg (Sender, VSP.Reply_Err, Len => 0);
         return;
      end if;
      declare
         P : constant Port_Idx := Port_Idx (P_Raw);
      begin
         Reply_Msg (Sender, VSP.Reply_OK,
                    W0 => Unsigned_64 (Ports (P).Count),
                    W1 => (if Ports (P).Host_Open then 1 else 0),
                    W2 => (if Ports (P).Added then 1 else 0),
                    Len => 3);
      end;
   end Handle_Port_Status;

   ---------------------------------------------------------------------------
   --  CuBit.Foundation.Driver lifecycle callbacks
   ---------------------------------------------------------------------------
   procedure Configure_Serial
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
      Raw_Max       : Unsigned_32;

      procedure Fail_Configure (Why : String) is
      begin
         debugPrint ("virtio-serial: " & Why & LF);
         if Transport_Bound then
            VM.Reset (Transport);
         end if;
         Config_OK   := False;
         Reply_Label := F.Operation_Label (VSP.Reply_Err);
      end Fail_Configure;
   begin
      Config_OK             := False;
      IRQ                   := CuBit.Handles.No_Interrupt;
      IRQ_Count             := 1;
      Bind_IRQ_To_Thread    := True;
      Send_Reply            := Has_Config;
      Reply_Label           := F.Operation_Label (VSP.Reply_Err);
      Bind_IRQ_Before_Reply := False;

      debugPrint ("virtio-serial: starting" & LF);

      if Valid then
         VM.Bind
           (T                => Transport,
            Base_Address     => Ctrl.Modern_Virtual_Address,
            Max_Mapped_Bytes => Ctrl.Maximum_Modern_Bytes,
            Common           => Ctrl.Low (Request.words (0)),
            Device           => Ctrl.High (Request.words (0)),
            Notify           => Ctrl.Low (Request.words (1)),
            Multiplier       => Ctrl.High (Request.words (1)),
            Mapped           => Ctrl.Low (Request.words (2)),
            Min_Device_Bytes => 8,
            OK               => Valid);
      end if;
      Has_IRQ := Startup.Device.Present
        and then CuBit.Device_Interrupts.Block_Of (Startup.Device.Value).Valid;
      if not Valid then
         return;
      end if;
      Transport_Bound := True;

      CuBit.Launch_Configurations.Get
        (Launch_Configuration.Virtio_Serial, Configuration, Configured);
      if not Configured or else Configuration.DMA = 0 then
         Fail_Configure ("no DMA region configured");
         return;
      end if;
      DMA_Phys := Configuration.DMA;

      VM.Negotiate
        (Transport,
         Required => F_MULTIPORT,
         Optional => 0,
         Accepted => Accepted,
         OK       => OK);
      if not OK then
         Fail_Configure ("multiport feature negotiation failed");
         return;
      end if;

      Raw_Max := VM.Device_U32 (Transport, 4);
      Max_Dev_Ports := Natural'Min (Natural'Max (Natural (Raw_Max), 1), MAX_PORTS);

      --  Set up control queues (2 = RX, 3 = TX).
      Init_Queue (CTRL_RX_Q, OK);
      if OK then
         Init_Queue (CTRL_TX_Q, OK);
      end if;
      if not OK then
         Fail_Configure ("control queue setup failed");
         return;
      end if;

      --  Pre-post 16 control RX buffers.
      for Id in Ring_Idx loop
         Post_RX_Buf
           (CTRL_RX_Q, Id,
            DMA_Phys + Unsigned_64 (CTRL_RX_OFF + Storage_Offset (Id) * CTRL_RX_STRIDE),
            Unsigned_32 (CTRL_RX_STRIDE));
      end loop;

      --  Set up RX/TX queues for ports 0 .. Max_Dev_Ports - 1.
      for P in 0 .. Max_Dev_Ports - 1 loop
         declare
            Q_Rx     : constant VT.Queue_Index := Port_RX_Queue (P);
            Q_Tx     : constant VT.Queue_Index := Port_TX_Queue (P);
            Ok1, Ok2 : Boolean;
         begin
            Init_Queue (Q_Rx, Ok1);
            Init_Queue (Q_Tx, Ok2);
            if Ok1 and then Ok2 then
               for Id in Ring_Idx loop
                  Post_RX_Buf
                    (Q_Rx, Id,
                     DMA_Phys + Unsigned_64
                       (PORT_RX_BASE + Storage_Offset (P) * PORT_RX_STRIDE
                        + Storage_Offset (Id * PORT_RX_BUF_SZ)),
                     PORT_RX_BUF_SZ);
               end loop;
            end if;
         end;
      end loop;

      VM.Set_Config_Vector (Transport, VT.No_Vector, OK);
      VM.Start (Transport);
      VM.Notify (Transport, CTRL_RX_Q);
      for P in 0 .. Max_Dev_Ports - 1 loop
         if Queue_Ready (Port_RX_Queue (P)) then
            VM.Notify (Transport, Port_RX_Queue (P));
         end if;
      end loop;

      if Has_IRQ then
         IRQ := Startup.Device.Value;
      end if;
      Config_OK   := True;
      Reply_Label := F.Operation_Label (VSP.Reply_OK);
   end Configure_Serial;

   procedure Probe_Serial
     (Present   : out Boolean;
      IRQ       : out CuBit.Handles.Interrupt;
      IRQ_Count : out Positive)
   is
      Ignore_U64 : Unsigned_64;
   begin
      IRQ       := CuBit.Handles.No_Interrupt;
      IRQ_Count := 1;

      --  Announce DEVICE_READY to host so it enumerates virtserialport devices.
      Send_Control (0, EV_DEVICE_READY, 1);
      for Poll in 1 .. 25 loop
         Drain_Control;
         exit when RT.Stop_Requested;
         Ignore_U64 := CuBit.Waits.Sleep_For (10);
      end loop;

      debugPrint ("virtio-serial: ready (max_ports=");
      Print_Dec (Unsigned_64 (Max_Dev_Ports));
      debugPrint (")" & LF);
      Present := not Faulted;
   end Probe_Serial;

   procedure On_Serial_IRQ
     (Bits : Unsigned_64;
      Done : in out Boolean)
   is
      pragma Unreferenced (Bits, Done);
   begin
      if not Faulted then
         Drain_All;
      end if;
   end On_Serial_IRQ;

   procedure Handle_Serial_Request
     (From    : Process_ID;
      Request : Message;
      Done    : in out Boolean)
   is
      pragma Unreferenced (Done);
   begin
      if Faulted then
         Reply_Msg (From, VSP.Reply_IO_Error, Len => 0);
      else
         case Request.tag.label is
            when VSP.Op_Open_Port   => Handle_Open_Port (From, Request);
            when VSP.Op_Close_Port  => Handle_Close_Port (From, Request);
            when VSP.Op_Write_Port  => Handle_Write_Port (From, Request);
            when VSP.Op_Read_Port   => Handle_Read_Port (From, Request);
            when VSP.Op_Port_Status => Handle_Port_Status (From, Request);
            when others             => Reply_Msg (From, VSP.Reply_Err, Len => 0);
         end case;
      end if;
   end Handle_Serial_Request;

   procedure Quiesce_Serial is
   begin
      if Transport_Bound then
         if not Faulted then
            for P in Port_Idx loop
               if Ports (P).Guest_Open then
                  Send_Control (Unsigned_32 (P), EV_PORT_OPEN, 0);
                  Ports (P).Guest_Open := False;
               end if;
            end loop;
         end if;
         VM.Reset (Transport);
         Transport_Bound := False;
      end if;
   end Quiesce_Serial;

   package Virtio_Serial_Driver is new CuBit.Foundation.Driver
     (Service_Role              => F.No_Role,
      Max_Carried_Handles       => 1,
      Route_Console_To_Logstore => True,
      Readiness                 => LC.Immediate_Zero_Word,
      Missing_Policy            => LC.Exit_On_Missing,
      Configure_Mode            => LC.Wait_Configure_IPC,
      Configure_Timeout_Ms      => RT.Wait_Forever_Ms,
      Configure_And_Bind        => Configure_Serial,
      Probe_And_Init            => Probe_Serial,
      On_IRQ                    => On_Serial_IRQ,
      Handle_Request            => Handle_Serial_Request,
      Quiesce                   => Quiesce_Serial);

begin
   Virtio_Serial_Driver.Run (Devmgr => Startup.Ready);
end main;
