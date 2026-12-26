------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  usb-audio.svc: System-domain USB Audio (UAC1/UAC2 Isochronous, e.g.
--  Focusrite Scarlett) & USB MIDI 1.0 stream gateway.
--
--  @description
--  1. Discovers xhci.drv controllers through devmgr (Op_Devmgr_Get_USB_Music)
--     receiving a Music_Badge endpoint per controller.
--  2. Attaches 3 shared CAP_MEMORY rings to xhci.drv:
--       - 1-page USB_MIDI_Ring    (xhci -> usb-audio: live USB MIDI 1.0)
--       - 4-page VST_Audio_Ring   (xhci -> usb-audio: Isoch IN capture)
--       - 4-page VST_Audio_Ring   (usb-audio -> xhci: Isoch OUT playback)
--  3. Exposes a self-describing CCL.IPC.Server (role 60, USB_AUDIO_ROLE_BADGE)
--     with multi-port peer-to-peer SPLICE:
--       - Port 1: Inlet  "in"    : Stream<AudioBlock_48k> -> Isoch OUT
--       - Port 2: Outlet "audio" : Stream<AudioBlock_48k> <- Isoch IN (fanout 4)
--       - Port 3: Outlet "midi"  : Stream<MIDI_Event>     <- USB MIDI + inject (fanout 4)
--     and operations: set-gain, set-channel, inject-note, inject-cc, status.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with CCL.IPC;
with CCL.IPC.Audio_Contract;
with CCL.IPC.Server;
with CCL.IPC.Wire;
with CuBit.Benchmark_Clock;
with CuBit.Foundation;
with CuBit.Foundation.Authority_Policy;
with CuBit.Foundation.Runtime;
with CuBit.Foundation.Service;
with CuBit.Futex_Locks;
with CuBit.Handles;
with CuBit.Handles.Devices;
with CuBit.Handles.Endpoint_Objects;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Handles.Notifications;
with CuBit.Log;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Monotonic;
with CuBit.Protocols;
with CuBit.Threads;
with CuBit.Waits;
with Endpoint_ABI;
with Memory_Object_ABI;
with Notification_ABI;
with Startup;
with USB_MIDI_Ring;
with USB_Music_Protocol;
with VST_Audio_Ring;

procedure Main is
   package EO    renames CuBit.Handles.Endpoint_Objects;
   package H     renames CuBit.Handles;
   package HIPC  renames CuBit.Handles.IPC;
   package MO    renames CuBit.Handles.Memory_Objects;
   package Notif renames CuBit.Handles.Notifications;
   package Prot  renames CuBit.Protocols;
   package UMP   renames USB_Music_Protocol;

   use type Endpoint_ABI.Outcome;
   use type Memory_Object_ABI.Outcome;
   use type Notification_ABI.Outcome;
   use type HIPC.Reply_Outcome;
   use type System.Address;

   REPLY_OK  : constant Unsigned_32 := 16#F000#;
   REPLY_ERR : constant Unsigned_32 := 16#F001#;

   Port_Audio_Inlet  : constant Positive := 1;
   Port_Audio_Outlet : constant Positive := 2;
   Port_MIDI_Outlet  : constant Positive := 3;

   Max_Fanout      : constant := 4;
   Max_Pending     : constant := 16;
   Max_Controllers : constant := 8;

   ---------------------------------------------------------------------------
   --  Hardware bridge state (xhci.drv Music_Badge endpoints + DMA-side rings)
   ---------------------------------------------------------------------------
   Controllers       : array (1 .. Max_Controllers) of H.Endpoint := [others => H.No_Endpoint];
   Controller_Count  : Natural := 0;
   Active_MIDI_Ctrl  : Natural := 0;
   Active_Audio_Ctrl : Natural := 0;

   HW_Wait          : Notif.Waitable := Notif.No_Waitable;
   HW_MIDI_Mem      : MO.Memory := MO.No_Memory;
   HW_MIDI_Addr     : System.Address := System.Null_Address;
   HW_Audio_In_Mem  : MO.Memory := MO.No_Memory;
   HW_Audio_In_Addr : System.Address := System.Null_Address;
   HW_Audio_Out_Mem : MO.Memory := MO.No_Memory;
   HW_Audio_Out_Addr : System.Address := System.Null_Address;
   HW_Audio_In_Cons  : VST_Audio_Ring.Block_Rings.Consumer :=
     VST_Audio_Ring.Block_Rings.New_Consumer;
   HW_Audio_Out_Prod : VST_Audio_Ring.Block_Rings.Producer :=
     VST_Audio_Ring.Block_Rings.New_Producer;
   HW_Rings_Ready    : Boolean := False;

   --  Cached hardware status (updated every 500 ms on control thread)
   HW_Has_MIDI       : Boolean := False with Atomic;
   HW_Has_Audio_In   : Boolean := False with Atomic;
   HW_Has_Audio_Out  : Boolean := False with Atomic;
   HW_Cap_Channels   : Natural := 0 with Atomic;
   HW_Cap_Subslot    : Natural := 0 with Atomic;
   HW_Cap_Protocol   : Natural := 0 with Atomic;
   Gain_Pct          : Unsigned_64 := 100 with Atomic;
   Channel_Mode      : Unsigned_64 := UMP.Channel_Mono_Mix with Atomic;

   MIDI_Events_Out   : Unsigned_64 := 0 with Atomic;
   Audio_Blocks_Out  : Unsigned_64 := 0 with Atomic;
   Audio_Blocks_In   : Unsigned_64 := 0 with Atomic;

   ---------------------------------------------------------------------------
   --  CCL.IPC Peer-to-Peer Splice State
   ---------------------------------------------------------------------------
   Stop_Flag : Boolean := False with Atomic;

   --  Maps PREPARE_OUTLET Generation -> Outlet_Port (2 = audio, 3 = midi)
   type Pending_Prep is record
      Used : Boolean := False;
      Gen  : Unsigned_64 := 0;
      Port : Positive := Port_Audio_Outlet;
   end record;
   Prep_Table : array (1 .. Max_Pending) of Pending_Prep := [others => <>];
   Prep_Cursor : Positive := 1;

   --  Port 1: Inlet "in" (AudioBlock_48k -> Focusrite Isoch OUT)
   Inlet_Lock     : CuBit.Futex_Locks.Mutex;
   Inlet_Active   : Boolean := False;
   Inlet_Mem      : MO.Memory := MO.No_Memory;
   Inlet_Addr     : System.Address := System.Null_Address;
   Inlet_Gen      : Unsigned_64 := 0;
   Inlet_Consumer : VST_Audio_Ring.Block_Rings.Consumer :=
     VST_Audio_Ring.Block_Rings.New_Consumer;

   --  Port 2: Outlet "audio" (AudioBlock_48k <- Focusrite Isoch IN, fanout 4)
   type Audio_Outlet_Slot is record
      Active   : Boolean := False;
      Mem      : MO.Memory := MO.No_Memory;
      Addr     : System.Address := System.Null_Address;
      Waker    : Notif.Waker := Notif.No_Waker;
      Gen      : Unsigned_64 := 0;
      Producer : VST_Audio_Ring.Block_Rings.Producer :=
        VST_Audio_Ring.Block_Rings.New_Producer;
   end record;

   Audio_Out_Lock  : CuBit.Futex_Locks.Mutex;
   Audio_Out_Slots : array (1 .. Max_Fanout) of Audio_Outlet_Slot := [others => <>];

   --  Port 3: Outlet "midi" (MIDI_Event <- USB MIDI + inject-note/cc, fanout 4)
   type MIDI_Outlet_Slot is record
      Active : Boolean := False;
      Mem    : MO.Memory := MO.No_Memory;
      Addr   : System.Address := System.Null_Address;
      Waker  : Notif.Waker := Notif.No_Waker;
      Gen    : Unsigned_64 := 0;
   end record;

   MIDI_Out_Lock  : CuBit.Futex_Locks.Mutex;
   MIDI_Out_Slots : array (1 .. Max_Fanout) of MIDI_Outlet_Slot := [others => <>];

   ---------------------------------------------------------------------------
   --  Formatting & Note Parsing Helpers
   ---------------------------------------------------------------------------
   function U64_Img (V : Unsigned_64) return String is
      Buf : String (1 .. 20);
      Pos : Natural := Buf'Last;
      N   : Unsigned_64 := V;
   begin
      if N = 0 then
         return "0";
      end if;
      while N > 0 loop
         Buf (Pos) := Character'Val (Character'Pos ('0') + Natural (N mod 10));
         N := N / 10;
         Pos := Pos - 1;
      end loop;
      return Buf (Pos + 1 .. Buf'Last);
   end U64_Img;

   function Channel_Mode_Name (M : Unsigned_64) return String is
     (case M is
         when UMP.Channel_Mono_Mix => "mono",
         when UMP.Channel_Mono_Ch1 => "ch1",
         when UMP.Channel_Mono_Ch2 => "ch2",
         when UMP.Channel_Stereo   => "stereo",
         when others               => "mono");

   function Parse_MIDI_Note
     (Text    : String;
      Note    : out Unsigned_8;
      Is_Off  : out Boolean) return Boolean
   is
      Idx    : Integer := Text'First;
      Semi   : Integer := 0;
      Octave : Integer := 4;
      Num    : Integer := 0;
      MIDI_N : Integer;
   begin
      Note := 60;
      Is_Off := False;
      if Text'Length = 0 then
         return False;
      end if;
      if Text = "off" or else Text = "OFF" or else Text = "stop" then
         Is_Off := True;
         Note := 0;
         return True;
      end if;

      --  Accept raw MIDI note number "0" .. "127"
      if Text (Idx) in '0' .. '9' then
         for C of Text loop
            if C not in '0' .. '9' then
               return False;
            end if;
            Num := Num * 10 + (Character'Pos (C) - Character'Pos ('0'));
            if Num > 127 then
               return False;
            end if;
         end loop;
         Note := Unsigned_8 (Num);
         return True;
      end if;

      --  Accept scientific pitch names ("C4", "F#3", "Bb4", "a4")
      if Text'Length < 2 or else Text'Length > 4 then
         return False;
      end if;
      case Text (Idx) is
         when 'C' | 'c' => Semi := 0;
         when 'D' | 'd' => Semi := 2;
         when 'E' | 'e' => Semi := 4;
         when 'F' | 'f' => Semi := 5;
         when 'G' | 'g' => Semi := 7;
         when 'A' | 'a' => Semi := 9;
         when 'B' | 'b' => Semi := 11;
         when others    => return False;
      end case;
      Idx := Idx + 1;

      if Idx <= Text'Last then
         if Text (Idx) = '#' then
            Semi := Semi + 1;
            Idx := Idx + 1;
         elsif Text (Idx) = 'b' then
            Semi := Semi - 1;
            Idx := Idx + 1;
         end if;
      end if;

      if Idx /= Text'Last or else Text (Idx) not in '0' .. '8' then
         return False;
      end if;
      Octave := Character'Pos (Text (Idx)) - Character'Pos ('0');
      MIDI_N := (Octave + 1) * 12 + Semi;
      if MIDI_N < 0 or else MIDI_N > 127 then
         return False;
      end if;
      Note := Unsigned_8 (MIDI_N);
      return True;
   end Parse_MIDI_Note;

   ---------------------------------------------------------------------------
   --  Retire / Fanout Helpers
   ---------------------------------------------------------------------------
   procedure Retire_Inlet_Locked is
      Ignore_MO : Memory_Object_ABI.Outcome;
      Ignore_B  : Boolean;
   begin
      if Inlet_Active then
         if Inlet_Addr /= System.Null_Address then
            declare
               Ring_View : VST_Audio_Ring.Shared_Ring with Import, Address => Inlet_Addr;
            begin
               VST_Audio_Ring.Mark_Inactive (Ring_View);
            end;
         end if;
         if MO.Valid (Inlet_Mem) then
            Ignore_MO := MO.Unmap (Inlet_Mem);
            Ignore_B := MO.Close (Inlet_Mem);
         end if;
         Inlet_Active := False;
         Inlet_Mem := MO.No_Memory;
         Inlet_Addr := System.Null_Address;
         Inlet_Gen := 0;
         Inlet_Consumer := VST_Audio_Ring.Block_Rings.New_Consumer;
      end if;
      pragma Unreferenced (Ignore_MO, Ignore_B);
   end Retire_Inlet_Locked;

   procedure Retire_Audio_Outlet_Locked (I : Positive) is
      Ignore_MO : Memory_Object_ABI.Outcome;
      Ignore_B  : Boolean;
   begin
      if Audio_Out_Slots (I).Active then
         if MO.Valid (Audio_Out_Slots (I).Mem) then
            Ignore_MO := MO.Unmap (Audio_Out_Slots (I).Mem);
            Ignore_MO := MO.Unadopt (Audio_Out_Slots (I).Mem);
            Ignore_B := MO.Close (Audio_Out_Slots (I).Mem);
         end if;
         if Notif.Valid (Audio_Out_Slots (I).Waker) then
            Ignore_B := Notif.Close (Audio_Out_Slots (I).Waker);
         end if;
         Audio_Out_Slots (I) := (others => <>);
      end if;
      pragma Unreferenced (Ignore_MO, Ignore_B);
   end Retire_Audio_Outlet_Locked;

   procedure Retire_MIDI_Outlet_Locked (I : Positive) is
      Ignore_MO : Memory_Object_ABI.Outcome;
      Ignore_B  : Boolean;
   begin
      if MIDI_Out_Slots (I).Active then
         if MO.Valid (MIDI_Out_Slots (I).Mem) then
            Ignore_MO := MO.Unmap (MIDI_Out_Slots (I).Mem);
            Ignore_MO := MO.Unadopt (MIDI_Out_Slots (I).Mem);
            Ignore_B := MO.Close (MIDI_Out_Slots (I).Mem);
         end if;
         if Notif.Valid (MIDI_Out_Slots (I).Waker) then
            Ignore_B := Notif.Close (MIDI_Out_Slots (I).Waker);
         end if;
         MIDI_Out_Slots (I) := (others => <>);
      end if;
      pragma Unreferenced (Ignore_MO, Ignore_B);
   end Retire_MIDI_Outlet_Locked;

   procedure Broadcast_MIDI_Event (Ev : USB_MIDI_Ring.MIDI_Event) is
      Pushed : Boolean;
      Res    : Unsigned_64;
   begin
      CuBit.Futex_Locks.Lock (MIDI_Out_Lock);
      for I in MIDI_Out_Slots'Range loop
         if MIDI_Out_Slots (I).Active and then MIDI_Out_Slots (I).Addr /= System.Null_Address then
            declare
               Ring : USB_MIDI_Ring.Ring_Buffer
                 with Import, Address => MIDI_Out_Slots (I).Addr;
            begin
               if not USB_MIDI_Ring.Is_Active (Ring) then
                  Retire_MIDI_Outlet_Locked (I);
               else
                  USB_MIDI_Ring.Push (Ring, Ev, Pushed);
                  if Pushed then
                     MIDI_Events_Out := MIDI_Events_Out + 1;
                     if Notif.Valid (MIDI_Out_Slots (I).Waker) then
                        Res := Notif.Wake (MIDI_Out_Slots (I).Waker);
                        if Res = Notification_ABI.Ended then
                           Retire_MIDI_Outlet_Locked (I);
                        end if;
                     end if;
                  end if;
               end if;
            end;
         end if;
      end loop;
      CuBit.Futex_Locks.Unlock (MIDI_Out_Lock);
   end Broadcast_MIDI_Event;

   procedure Broadcast_Audio_Block (Block : VST_Audio_Ring.Audio_Block) is
      Pushed : Boolean;
      Res    : Unsigned_64;
   begin
      CuBit.Futex_Locks.Lock (Audio_Out_Lock);
      for I in Audio_Out_Slots'Range loop
         if Audio_Out_Slots (I).Active and then Audio_Out_Slots (I).Addr /= System.Null_Address then
            declare
               Ring : VST_Audio_Ring.Shared_Ring
                 with Import, Address => Audio_Out_Slots (I).Addr;
            begin
               if not VST_Audio_Ring.Is_Active (Ring) then
                  Retire_Audio_Outlet_Locked (I);
               else
                  VST_Audio_Ring.Try_Push (Audio_Out_Slots (I).Producer, Ring, Block, Pushed);
                  if Pushed then
                     Audio_Blocks_Out := Audio_Blocks_Out + 1;
                     if Notif.Valid (Audio_Out_Slots (I).Waker) then
                        Res := Notif.Wake (Audio_Out_Slots (I).Waker);
                        if Res = Notification_ABI.Ended then
                           Retire_Audio_Outlet_Locked (I);
                        end if;
                     end if;
                  end if;
               end if;
            end;
         end if;
      end loop;
      CuBit.Futex_Locks.Unlock (Audio_Out_Lock);
   end Broadcast_Audio_Block;

   function Active_Audio_Outlet_Count return Natural is
      Count : Natural := 0;
   begin
      CuBit.Futex_Locks.Lock (Audio_Out_Lock);
      for I in Audio_Out_Slots'Range loop
         if Audio_Out_Slots (I).Active then
            Count := Count + 1;
         end if;
      end loop;
      CuBit.Futex_Locks.Unlock (Audio_Out_Lock);
      return Count;
   end Active_Audio_Outlet_Count;

   function Active_MIDI_Outlet_Count return Natural is
      Count : Natural := 0;
   begin
      CuBit.Futex_Locks.Lock (MIDI_Out_Lock);
      for I in MIDI_Out_Slots'Range loop
         if MIDI_Out_Slots (I).Active then
            Count := Count + 1;
         end if;
      end loop;
      CuBit.Futex_Locks.Unlock (MIDI_Out_Lock);
      return Count;
   end Active_MIDI_Outlet_Count;

   ---------------------------------------------------------------------------
   --  Hardware Discovery & Ring Attachment (usb-audio.svc <-> xhci.drv)
   ---------------------------------------------------------------------------
   procedure Push_Capture_Params is
      Msg    : Message := NULL_MESSAGE;
      Now_Ms : Unsigned_64;
      Tag    : MessageTag;
      pragma Unreferenced (Tag);
   begin
      if Active_Audio_Ctrl = 0 or else not H.Valid (Controllers (Active_Audio_Ctrl)) then
         return;
      end if;
      Msg.tag := (label => UMP.Op_USB_Music_Set_Capture_Params, length => 2,
                  protocol => 0, ipc => <>, reserved => 0);
      Msg.words (0) := Gain_Pct;
      Msg.words (1) := Channel_Mode;
      Now_Ms := CuBit.Monotonic.Milliseconds;
      Tag := HIPC.Call
        (Controllers (Active_Audio_Ctrl), Msg,
         (if Now_Ms <= Unsigned_64'Last - 1_500 then Now_Ms + 1_500 else Unsigned_64'Last));
   end Push_Capture_Params;

   procedure Attach_MIDI_Ring_To (Ctrl : H.Endpoint) is
      Msg       : Message := NULL_MESSAGE;
      Res       : HIPC.Call_Result;
      Waker_Out : Notif.Waker := Notif.No_Waker;
      Now_Ms    : Unsigned_64;
      Ignore_B  : Boolean;
      pragma Unreferenced (Ignore_B);
   begin
      if not HW_Rings_Ready or else not H.Valid (Ctrl) then
         return;
      end if;

      if Notif.Mint_Waker (HW_Wait, Badge => 1, Grant => False, Result => Waker_Out)
           = Notification_ABI.Ok
      then
         Msg := NULL_MESSAGE;
         Msg.tag := (label => UMP.Op_USB_Music_Attach_MIDI_Ring, length => 0,
                     protocol => 0, ipc => <>, reserved => 0);
         Now_Ms := CuBit.Monotonic.Milliseconds;
         Res := HIPC.Call_With
           (Target   => Ctrl,
            Msg      => Msg,
            Deadline => (if Now_Ms <= Unsigned_64'Last - 2_000 then Now_Ms + 2_000 else Unsigned_64'Last),
            Handles  => [1 => HIPC.Copied (MO.Copy (HW_MIDI_Mem, H.Read_Write)),
                         2 => HIPC.Moved (Waker_Out)],
            Capacity => 0);
         if not Res.Sent_Taken and then Notif.Valid (Waker_Out) then
            Ignore_B := Notif.Close (Waker_Out);
         end if;
      end if;
   end Attach_MIDI_Ring_To;

   procedure Attach_Audio_Rings_To (Ctrl : H.Endpoint) is
      Msg       : Message := NULL_MESSAGE;
      Res       : HIPC.Call_Result;
      Waker_Out : Notif.Waker := Notif.No_Waker;
      Now_Ms    : Unsigned_64;
      Ignore_B  : Boolean;
      pragma Unreferenced (Ignore_B);
   begin
      if not HW_Rings_Ready or else not H.Valid (Ctrl) then
         return;
      end if;

      --  1. Attach 4-page Isoch Audio IN ring + HW_Wait waker (badge 2)
      if Notif.Mint_Waker (HW_Wait, Badge => 2, Grant => False, Result => Waker_Out)
           = Notification_ABI.Ok
      then
         Msg := NULL_MESSAGE;
         Msg.tag := (label => UMP.Op_USB_Music_Attach_Audio_In, length => 0,
                     protocol => 0, ipc => <>, reserved => 0);
         Now_Ms := CuBit.Monotonic.Milliseconds;
         Res := HIPC.Call_With
           (Target   => Ctrl,
            Msg      => Msg,
            Deadline => (if Now_Ms <= Unsigned_64'Last - 2_000 then Now_Ms + 2_000 else Unsigned_64'Last),
            Handles  => [1 => HIPC.Copied (MO.Copy (HW_Audio_In_Mem, H.Read_Write)),
                         2 => HIPC.Moved (Waker_Out)],
            Capacity => 0);
         if not Res.Sent_Taken and then Notif.Valid (Waker_Out) then
            Ignore_B := Notif.Close (Waker_Out);
         end if;
      end if;

      --  2. Attach 4-page Isoch Audio OUT ring
      Msg := NULL_MESSAGE;
      Msg.tag := (label => UMP.Op_USB_Music_Attach_Audio_Out, length => 0,
                  protocol => 0, ipc => <>, reserved => 0);
      Now_Ms := CuBit.Monotonic.Milliseconds;
      Res := HIPC.Call_With
        (Target   => Ctrl,
         Msg      => Msg,
         Deadline => (if Now_Ms <= Unsigned_64'Last - 2_000 then Now_Ms + 2_000 else Unsigned_64'Last),
         Handles  => [1 => HIPC.Copied (MO.Copy (HW_Audio_Out_Mem, H.Read_Write))],
         Capacity => 0);
      pragma Unreferenced (Res);
   end Attach_Audio_Rings_To;

   procedure Discover_XHCI_Controllers is
      Total   : Unsigned_64 := 0;
      Msg     : Message;
      Res     : HIPC.Call_Result;
      Now_Ms  : Unsigned_64;
   begin
      if not Startup.Devmgr.Present or else Controller_Count >= Max_Controllers then
         return;
      end if;

      for Idx in Controller_Count .. Max_Controllers - 1 loop
         Msg := NULL_MESSAGE;
         Msg.tag := (label => UMP.Op_Devmgr_Get_USB_Music, length => 1,
                     protocol => 0, ipc => <>, reserved => 0);
         Msg.words (0) := Unsigned_64 (Idx);
         Now_Ms := CuBit.Monotonic.Milliseconds;
         Res := HIPC.Call_With
           (Target   => Startup.Devmgr.Value,
            Msg      => Msg,
            Deadline => (if Now_Ms <= Unsigned_64'Last - 2_000 then Now_Ms + 2_000 else Unsigned_64'Last),
            Handles  => [],
            Capacity => 1);
         exit when not Res.Answered or else Msg.tag.label /= REPLY_OK;
         Total := Msg.words (0);
         if Msg.words (1) = 1 and then Res.Received.Count = 1 then
            declare
               Acc : constant HIPC.Accepted_Endpoint :=
                 HIPC.Accept_Endpoint (HIPC.Carried_At (Res.Received, 1));
            begin
               if Acc.OK and then Controller_Count < Max_Controllers then
                  Controller_Count := Controller_Count + 1;
                  Controllers (Controller_Count) := Acc.Value;
               end if;
            end;
         else
            exit;
         end if;
         exit when Unsigned_64 (Idx + 1) >= Total;
      end loop;
   end Discover_XHCI_Controllers;

   procedure Poll_HW_Status is
      Msg             : Message;
      Tag             : MessageTag;
      Now_Ms          : Unsigned_64;
      Found_MIDI      : Boolean := False;
      Found_Audio_In  : Boolean := False;
      Found_Audio_Out : Boolean := False;
      Cap_Ch          : Natural := 0;
      Cap_Sub         : Natural := 0;
      Cap_Proto       : Natural := 0;
   begin
      --  Pick up any xHCI controllers registered after usb-audio.svc started
      --  (e.g., laptops with both Thunderbolt/USB-C and PCH USB-A controllers).
      Discover_XHCI_Controllers;
      if Controller_Count = 0 then
         return;
      end if;

      for I in 1 .. Controller_Count loop
         if H.Valid (Controllers (I)) then
            Msg := NULL_MESSAGE;
            Msg.tag := (label => UMP.Op_USB_Music_Status, length => 0,
                        protocol => 0, ipc => <>, reserved => 0);
            Now_Ms := CuBit.Monotonic.Milliseconds;
            Tag := HIPC.Call
              (Controllers (I), Msg,
               (if Now_Ms <= Unsigned_64'Last - 1_000 then Now_Ms + 1_000 else Unsigned_64'Last));
            if Tag.label = REPLY_OK then
               if (Msg.words (0) and UMP.Flag_Has_MIDI) /= 0 and then not Found_MIDI then
                  Found_MIDI := True;
                  if Active_MIDI_Ctrl /= I then
                     Active_MIDI_Ctrl := I;
                     Attach_MIDI_Ring_To (Controllers (I));
                  end if;
               end if;
               if ((Msg.words (0) and UMP.Flag_Has_Audio_In) /= 0
                   or else (Msg.words (0) and UMP.Flag_Has_Audio_Out) /= 0)
                 and then not (Found_Audio_In or else Found_Audio_Out)
               then
                  Found_Audio_In  := (Msg.words (0) and UMP.Flag_Has_Audio_In) /= 0;
                  Found_Audio_Out := (Msg.words (0) and UMP.Flag_Has_Audio_Out) /= 0;
                  Cap_Ch    := Natural (Msg.words (3) and 16#FF#);
                  Cap_Sub   := Natural (Shift_Right (Msg.words (3), 8) and 16#FF#);
                  Cap_Proto := Natural (Shift_Right (Msg.words (3), 16) and 16#FF#);
                  if Active_Audio_Ctrl /= I then
                     Active_Audio_Ctrl := I;
                     Attach_Audio_Rings_To (Controllers (I));
                     Push_Capture_Params;
                  end if;
               end if;
            end if;
         end if;
      end loop;

      HW_Has_MIDI      := Found_MIDI;
      HW_Has_Audio_In  := Found_Audio_In;
      HW_Has_Audio_Out := Found_Audio_Out;
      HW_Cap_Channels  := Cap_Ch;
      HW_Cap_Subslot   := Cap_Sub;
      HW_Cap_Protocol  := Cap_Proto;
      if not Found_MIDI then
         Active_MIDI_Ctrl := 0;
      end if;
      if not Found_Audio_In and then not Found_Audio_Out then
         Active_Audio_Ctrl := 0;
      end if;
   end Poll_HW_Status;

   ---------------------------------------------------------------------------
   --  Real-Time Data-Plane Pump Thread
   ---------------------------------------------------------------------------
   procedure Pump_Thread (Argument : Unsigned_64) is
      pragma Unreferenced (Argument);
      MIDI_Ev    : USB_MIDI_Ring.MIDI_Event;
      Block      : VST_Audio_Ring.Audio_Block;
      Taken      : Boolean;
      Any_Work   : Boolean;
      Wait_Res   : Unsigned_64;
      pragma Unreferenced (Wait_Res);
   begin
      if Startup.Scheduling.Present then
         declare
            Ignore_RT : constant Unsigned_64 := CuBit.Handles.Devices.Reserve_Realtime
              (Period_Us => 5_000, Budget_Us => 600, Flags => 0,
               Authority => Startup.Scheduling.Value);
            pragma Unreferenced (Ignore_RT);
         begin
            null;
         end;
      end if;

      loop
         exit when Stop_Flag;
         Any_Work := False;

         --  1. Drain USB MIDI events from xhci.drv -> Port 3 ("midi") fanout
         if HW_Rings_Ready and then HW_MIDI_Addr /= System.Null_Address then
            declare
               Ring : USB_MIDI_Ring.Ring_Buffer with Import, Address => HW_MIDI_Addr;
            begin
               loop
                  USB_MIDI_Ring.Pop (Ring, MIDI_Ev, Taken);
                  exit when not Taken;
                  Any_Work := True;
                  Broadcast_MIDI_Event (MIDI_Ev);
               end loop;
            end;
         end if;

         --  2. Drain USB Isoch IN audio blocks from xhci.drv -> Port 2 ("audio") fanout
         if HW_Rings_Ready and then HW_Audio_In_Addr /= System.Null_Address then
            declare
               Ring : VST_Audio_Ring.Shared_Ring with Import, Address => HW_Audio_In_Addr;
            begin
               loop
                  VST_Audio_Ring.Try_Take (HW_Audio_In_Cons, Ring, Block, Taken);
                  exit when not Taken;
                  Any_Work := True;
                  Broadcast_Audio_Block (Block);
               end loop;
            end;
         end if;

         --  3. Drain Port 1 ("in") audio blocks -> xhci.drv Isoch OUT playback ring
         if HW_Rings_Ready and then HW_Audio_Out_Addr /= System.Null_Address then
            loop
               Taken := False;
               CuBit.Futex_Locks.Lock (Inlet_Lock);
               if Inlet_Active and then Inlet_Addr /= System.Null_Address then
                  declare
                     In_Ring : VST_Audio_Ring.Shared_Ring with Import, Address => Inlet_Addr;
                  begin
                     VST_Audio_Ring.Try_Take (Inlet_Consumer, In_Ring, Block, Taken);
                  end;
               end if;
               CuBit.Futex_Locks.Unlock (Inlet_Lock);
               exit when not Taken;
               Any_Work := True;
               Audio_Blocks_In := Audio_Blocks_In + 1;
               declare
                  Out_Ring : VST_Audio_Ring.Shared_Ring with Import, Address => HW_Audio_Out_Addr;
                  Push_OK  : Boolean;
               begin
                  VST_Audio_Ring.Try_Push (HW_Audio_Out_Prod, Out_Ring, Block, Push_OK);
                  pragma Unreferenced (Push_OK);
               end;
            end loop;
         end if;

         if not Any_Work then
            if Notif.Valid (HW_Wait) then
               declare
                  Now_Ms : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
                  Dead   : constant Unsigned_64 :=
                    (if Now_Ms <= Unsigned_64'Last - 10 then Now_Ms + 10 else Unsigned_64'Last);
               begin
                  Wait_Res := Notif.Wait (HW_Wait, Dead);
               end;
            else
               CuBit.Waits.Sleep_For (5);
            end if;
         end if;
      end loop;
   end Pump_Thread;

   ---------------------------------------------------------------------------
   --  CCL.IPC Operations
   ---------------------------------------------------------------------------
   CCL_Srv : CCL.IPC.Server.Instance;
   type USB_Audio_State is null record;
   Empty_State : USB_Audio_State;

   Ctrl_Req : CCL.IPC.Wire.Request_Envelope;
   Ctrl_Rep : CCL.IPC.Wire.Reply_Envelope;

   procedure Execute_Op
     (State   : in out USB_Audio_State;
      Role    : CCL.IPC.Role_Index;
      Ordinal : CCL.IPC.Op_Ordinal;
      Request : CCL.IPC.Wire.Request_Envelope;
      Reply   : out CCL.IPC.Wire.Reply_Envelope)
   is
      pragma Unreferenced (State, Role);
   begin
      case Ordinal is
         when 1 =>
            --  set-gain (gain_pct: Integer 0..400)
            declare
               Val : Integer_64 := Request.Integer_Arg;
            begin
               if Val < 0 then
                  Val := 0;
               elsif Val > 400 then
                  Val := 400;
               end if;
               Gain_Pct := Unsigned_64 (Val);
               Push_Capture_Params;
               Reply := CCL.IPC.Wire.Ok_Text_Reply ("gain=" & U64_Img (Gain_Pct) & "%");
            end;

         when 2 =>
            --  set-channel ("mono" | "ch1" | "ch2" | "stereo")
            declare
               Arg : constant String := Request.Text_Arg (1 .. Request.Text_Length);
            begin
               if Arg = "mono" or else Arg = "mono-mix" then
                  Channel_Mode := UMP.Channel_Mono_Mix;
               elsif Arg = "ch1" or else Arg = "1" then
                  Channel_Mode := UMP.Channel_Mono_Ch1;
               elsif Arg = "ch2" or else Arg = "2" then
                  Channel_Mode := UMP.Channel_Mono_Ch2;
               elsif Arg = "stereo" then
                  Channel_Mode := UMP.Channel_Stereo;
               else
                  Reply := CCL.IPC.Wire.Invalid_Request_Reply ("expected mono|ch1|ch2|stereo");
                  return;
               end if;
               Push_Capture_Params;
               Reply := CCL.IPC.Wire.Ok_Text_Reply
                 ("channel=" & Channel_Mode_Name (Channel_Mode));
            end;

         when 3 =>
            --  inject-note ("C4" | "A4" | "F#3" | "60" | "off")
            declare
               Arg    : constant String := Request.Text_Arg (1 .. Request.Text_Length);
               Note   : Unsigned_8 := 60;
               Is_Off : Boolean := False;
               Ev     : USB_MIDI_Ring.MIDI_Event;
            begin
               if not Parse_MIDI_Note (Arg, Note, Is_Off) then
                  Reply := CCL.IPC.Wire.Invalid_Request_Reply
                    ("expected note name (e.g. C4, F#3, 60) or off");
                  return;
               end if;
               if Is_Off then
                  Ev := (Kind          => USB_MIDI_Ring.Kind_Note_Off,
                         Channel       => 0,
                         Data1         => 127,
                         Data2         => 0,
                         Bend          => 0,
                         Reserved      => 0,
                         Timestamp_TSC => CuBit.Benchmark_Clock.Read_Counter);
                  Broadcast_MIDI_Event (Ev);
                  Reply := CCL.IPC.Wire.Ok_Text_Reply
                    ("midi note-off -> " & U64_Img (Unsigned_64 (Active_MIDI_Outlet_Count)) & " inlets");
               else
                  Ev := (Kind          => USB_MIDI_Ring.Kind_Note_On,
                         Channel       => 0,
                         Data1         => Note,
                         Data2         => 100,
                         Bend          => 0,
                         Reserved      => 0,
                         Timestamp_TSC => CuBit.Benchmark_Clock.Read_Counter);
                  Broadcast_MIDI_Event (Ev);
                  Reply := CCL.IPC.Wire.Ok_Text_Reply
                    ("midi note=" & Arg & " (#" & U64_Img (Unsigned_64 (Note)) &
                     ") -> " & U64_Img (Unsigned_64 (Active_MIDI_Outlet_Count)) & " inlets");
               end if;
            end;

         when 4 =>
            --  inject-cc (value: Integer 0..127 -> CC #74 cutoff)
            declare
               Val : Integer_64 := Request.Integer_Arg;
               Ev  : USB_MIDI_Ring.MIDI_Event;
            begin
               if Val < 0 then
                  Val := 0;
               elsif Val > 127 then
                  Val := 127;
               end if;
               Ev := (Kind          => USB_MIDI_Ring.Kind_CC,
                      Channel       => 0,
                      Data1         => 74,
                      Data2         => Unsigned_8 (Val),
                      Bend          => 0,
                      Reserved      => 0,
                      Timestamp_TSC => CuBit.Benchmark_Clock.Read_Counter);
               Broadcast_MIDI_Event (Ev);
               Reply := CCL.IPC.Wire.Ok_Text_Reply
                 ("midi cc74=" & U64_Img (Unsigned_64 (Val)) &
                  " -> " & U64_Img (Unsigned_64 (Active_MIDI_Outlet_Count)) & " inlets");
            end;

         when 5 =>
            --  status ()
            declare
               Bits : constant Natural := HW_Cap_Subslot * 8;
               Line : constant String :=
                 "usb-audio ctrl=" & U64_Img (Unsigned_64 (Controller_Count)) &
                 " mctrl=" & U64_Img (Unsigned_64 (Active_MIDI_Ctrl)) &
                 " actrl=" & U64_Img (Unsigned_64 (Active_Audio_Ctrl)) &
                 " midi=" & (if HW_Has_MIDI then "ready" else "absent") &
                 " audio_in=" & (if HW_Has_Audio_In then "ready" else "absent") &
                 "(" & U64_Img (Unsigned_64 (Bits)) & "b/" &
                 U64_Img (Unsigned_64 (HW_Cap_Channels)) & "ch)" &
                 " audio_out=" & (if HW_Has_Audio_Out then "ready" else "absent") &
                 " gain=" & U64_Img (Gain_Pct) & "%" &
                 " ch=" & Channel_Mode_Name (Channel_Mode) &
                 " outlets(a=" & U64_Img (Unsigned_64 (Active_Audio_Outlet_Count)) &
                 " m=" & U64_Img (Unsigned_64 (Active_MIDI_Outlet_Count)) & ")" &
                 " midi_tx=" & U64_Img (MIDI_Events_Out) &
                 " aud_tx=" & U64_Img (Audio_Blocks_Out);
            begin
               Reply := CCL.IPC.Wire.Ok_Text_Reply (Line);
            end;

         when others =>
            Reply := CCL.IPC.Wire.Unsupported_Op_Reply;
      end case;
   end Execute_Op;

   procedure Handle_CCL_IPC is new CCL.IPC.Server.Handle_Request
     (Service_State => USB_Audio_State,
      Execute_Op    => Execute_Op);

   procedure Answer_Simple
     (From  : Process_ID;
      Label : Unsigned_32;
      W0    : Unsigned_64 := 0)
   is
      Msg : constant Message :=
        (tag          => (label => Label, length => 1, protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0,
         words        => [0 => W0, others => 0],
         senderDomain => <>);
      Ignore : Boolean;
   begin
      Ignore := HIPC.Answer_Current (From, Msg);
      pragma Unreferenced (Ignore);
   end Answer_Simple;

   procedure Record_Pending_Outlet (Gen : Unsigned_64; Port : Positive) is
   begin
      Prep_Table (Prep_Cursor) := (Used => True, Gen => Gen, Port => Port);
      Prep_Cursor := (if Prep_Cursor = Max_Pending then 1 else Prep_Cursor + 1);
   end Record_Pending_Outlet;

   function Lookup_Pending_Outlet (Gen : Unsigned_64) return Natural is
   begin
      for I in Prep_Table'Range loop
         if Prep_Table (I).Used and then Prep_Table (I).Gen = Gen then
            return Prep_Table (I).Port;
         end if;
      end loop;
      return 0;
   end Lookup_Pending_Outlet;

   procedure Handle_Message (From : Process_ID; Msg : Message) is
   begin
      if Msg.tag.label = Prot.CCL_IPC_LABEL then
         declare
            Loan_Mem  : MO.Memory := MO.No_Memory;
            Loan_Base : System.Address := System.Null_Address;
            Mapped    : Unsigned_64 := 0;
            Loan_Ok   : Boolean := False;
         begin
            if Msg.words (0) = Prot.CCL_IPC_VERSION then
               CuBit.Memory_Loans.Map_Offered
                 (From         => From,
                  Min_Bytes    => CCL.IPC.Wire.Loan_Bytes,
                  Writable     => True,
                  Mem          => Loan_Mem,
                  Base         => Loan_Base,
                  Mapped_Bytes => Mapped,
                  OK           => Loan_Ok);
               pragma Unreferenced (Mapped);
            end if;
            if Loan_Ok then
               declare
                  Req_View : CCL.IPC.Wire.Request_Envelope
                    with Import, Address => Loan_Base;
               begin
                  Ctrl_Req := Req_View;
               end;
               Handle_CCL_IPC
                 (S             => CCL_Srv,
                  State         => Empty_State,
                  Caller_Domain => Msg.senderDomain,
                  Caller_Badge  => Msg.authorityTag,
                  Request       => Ctrl_Req,
                  Reply         => Ctrl_Rep);
               declare
                  Rep_View : CCL.IPC.Wire.Reply_Envelope
                    with Import, Address => Loan_Base;
               begin
                  Rep_View := Ctrl_Rep;
               end;
               CuBit.Memory_Loans.Close_Mapped (Loan_Mem);
               Answer_Simple (From, REPLY_OK);
            else
               Answer_Simple (From, REPLY_ERR);
            end if;
         end;

      elsif Msg.tag.label = Prot.CCL_IPC_PREPARE_OUTLET then
         declare
            Port      : constant Unsigned_64 := Msg.words (0);
            Gen       : constant Unsigned_64 := Msg.words (1);
            Allowed   : Boolean := False;
            Outlet_EP : H.Endpoint := H.No_Endpoint;
            M_Out     : Endpoint_ABI.Outcome := Endpoint_ABI.Refused_Call;
            Rep_Msg   : constant Message :=
              (tag          => (label => REPLY_OK, length => 1, protocol => 0, ipc => <>, reserved => 0),
               authorityTag => 0,
               words        => [0 => Gen, others => 0],
               senderDomain => <>);
            Given     : HIPC.Reply_Result;
         begin
            CCL.IPC.Server.Validate_Splice_Control
              (CCL_Srv, Msg.senderDomain, Msg.authorityTag, Allowed);
            if Allowed and then Gen /= 0
              and then (Port = Unsigned_64 (Port_Audio_Outlet)
                        or else Port = Unsigned_64 (Port_MIDI_Outlet))
            then
               M_Out := EO.Mint_Send
                 (Item   => EO.Own_Receive_Right,
                  Badge  => CCL.IPC.Server.Splice_Badge_For (Gen),
                  Grant  => False,
                  Result => Outlet_EP);
            end if;
            if M_Out = Endpoint_ABI.Ok and then H.Valid (Outlet_EP) then
               Record_Pending_Outlet (Gen, Positive (Port));
               Given := HIPC.Reply_With (From, Rep_Msg, [1 => HIPC.Moved (Outlet_EP)]);
               if Given.Outcome /= HIPC.Transferred then
                  declare
                     Ignore_C : HIPC.Close_Result := HIPC.Close (Outlet_EP);
                     pragma Unreferenced (Ignore_C);
                  begin
                     if Given.Outcome = HIPC.Refused then
                        Answer_Simple (From, REPLY_ERR);
                     end if;
                  end;
               end if;
            else
               Answer_Simple (From, REPLY_ERR);
            end if;
         end;

      elsif Msg.tag.label = Prot.CCL_IPC_CONNECT_INLET then
         declare
            Port       : constant Unsigned_64 := Msg.words (0);
            Gen        : constant Unsigned_64 := Msg.words (1);
            Offered    : constant HIPC.Received_Handles := HIPC.Take_Offered (From, 1);
            Acc_EP     : constant HIPC.Accepted_Endpoint :=
              (if Offered.Count = 1 then HIPC.Accept_Endpoint (HIPC.Carried_At (Offered, 1))
               else (OK => False, Why => <>));
            New_Mem    : MO.Memory := MO.No_Memory;
            New_Addr   : System.Address := System.Null_Address;
            Waker_Out  : Notif.Waker := Notif.No_Waker;
            Attach_Msg : Message := NULL_MESSAGE;
            Attach_Res : HIPC.Call_Result;
            Now_Ms     : Unsigned_64;
            Allowed    : Boolean := False;
            Succeeded  : Boolean := False;
            Ignore_MO  : Memory_Object_ABI.Outcome;
            Ignore_B   : Boolean;
            Ignore_C   : HIPC.Close_Result;
         begin
            CCL.IPC.Server.Validate_Splice_Control
              (CCL_Srv, Msg.senderDomain, Msg.authorityTag, Allowed);
            if Allowed and then Port = Unsigned_64 (Port_Audio_Inlet)
              and then Gen /= 0 and then Acc_EP.OK
            then
               if MO.Create (MO.Own_Process, VST_Audio_Ring.Ring_Pages,
                             Writable => True, Item => New_Mem, Grant => True)
                    = Memory_Object_ABI.Done
                 and then MO.Map (New_Mem, Writable => True, Address => New_Addr)
                    = Memory_Object_ABI.Done
                 and then New_Addr /= System.Null_Address
               then
                  declare
                     Ring_View : VST_Audio_Ring.Shared_Ring with Import, Address => New_Addr;
                  begin
                     VST_Audio_Ring.Initialize_Header (Ring_View.Header, Gen);
                  end;
                  if Notif.Mint_Waker (HW_Wait, Badge => 4, Grant => False, Result => Waker_Out)
                       = Notification_ABI.Ok
                  then
                     Attach_Msg.tag :=
                       (label => Prot.CCL_IPC_ATTACH_RING, length => 1,
                        protocol => 0, ipc => <>, reserved => 0);
                     Attach_Msg.words (0) := Gen;
                     Now_Ms := CuBit.Monotonic.Milliseconds;
                     Attach_Res := HIPC.Call_With
                       (Target   => Acc_EP.Value,
                        Msg      => Attach_Msg,
                        Deadline => (if Now_Ms <= Unsigned_64'Last - 2_000
                                     then Now_Ms + 2_000 else Unsigned_64'Last),
                        Handles  =>
                          [1 => HIPC.Copied (MO.Copy (New_Mem, H.Read_Write)),
                           2 => HIPC.Moved (Waker_Out)],
                        Capacity => 0);
                     if not Attach_Res.Sent_Taken and then Notif.Valid (Waker_Out) then
                        Ignore_B := Notif.Close (Waker_Out);
                     end if;
                     if Attach_Res.Answered and then Attach_Msg.tag.label = REPLY_OK then
                        Succeeded := True;
                     end if;
                  end if;
               end if;
               Ignore_C := HIPC.Close (Acc_EP.Value);
            elsif Acc_EP.OK then
               Ignore_C := HIPC.Close (Acc_EP.Value);
            end if;

            if Succeeded then
               CuBit.Futex_Locks.Lock (Inlet_Lock);
               Retire_Inlet_Locked;
               Inlet_Active := True;
               Inlet_Mem := New_Mem;
               Inlet_Addr := New_Addr;
               Inlet_Gen := Gen;
               Inlet_Consumer := VST_Audio_Ring.Block_Rings.New_Consumer;
               CuBit.Futex_Locks.Unlock (Inlet_Lock);
               Answer_Simple (From, REPLY_OK, Gen);
            else
               if MO.Valid (New_Mem) then
                  Ignore_MO := MO.Unmap (New_Mem);
                  Ignore_B := MO.Close (New_Mem);
               end if;
               Answer_Simple (From, REPLY_ERR);
            end if;
            pragma Unreferenced (Ignore_MO, Ignore_B, Ignore_C);
         end;

      elsif Msg.tag.label = Prot.CCL_IPC_ATTACH_RING then
         declare
            Gen       : constant Unsigned_64 := Msg.words (0);
            Port      : constant Natural := Lookup_Pending_Outlet (Gen);
            Offered   : constant HIPC.Received_Handles := HIPC.Take_Offered (From, 2);
            Acc_Mem   : constant HIPC.Accepted_Memory :=
              (if Offered.Count = 2 then HIPC.Accept_Memory (HIPC.Carried_At (Offered, 1))
               else (OK => False, Why => <>));
            Acc_Wake  : constant HIPC.Accepted_Waker :=
              (if Offered.Count = 2 then HIPC.Accept_Waker (HIPC.Carried_At (Offered, 2))
               else (OK => False, Why => <>));
            Ring_Addr : System.Address := System.Null_Address;
            Attach_Ok : Boolean := False;
            Adopted   : Boolean := False;
            Mapped    : Boolean := False;
            Installed : Boolean := False;
            Ignore_MO : Memory_Object_ABI.Outcome;
            Ignore_B  : Boolean;
         begin
            CCL.IPC.Server.Validate_Splice_Attach
              (CCL_Srv, Msg.senderDomain, Msg.authorityTag, Gen, Attach_Ok);
            if Attach_Ok and then Port in Port_Audio_Outlet | Port_MIDI_Outlet
              and then Acc_Mem.OK and then Acc_Wake.OK
            then
               Adopted := MO.Adopt (Acc_Mem.Value) = Memory_Object_ABI.Done;
               if Adopted then
                  Mapped := MO.Map (Acc_Mem.Value, Writable => True, Address => Ring_Addr)
                    = Memory_Object_ABI.Done and then Ring_Addr /= System.Null_Address;
               end if;

               if Mapped then
                  if Port = Port_Audio_Outlet then
                     CuBit.Futex_Locks.Lock (Audio_Out_Lock);
                     declare
                        Target_Slot : Positive := 1;
                        Found_Free  : Boolean := False;
                     begin
                        for I in Audio_Out_Slots'Range loop
                           if not Audio_Out_Slots (I).Active then
                              Target_Slot := I;
                              Found_Free := True;
                              exit;
                           end if;
                        end loop;
                        if not Found_Free then
                           Retire_Audio_Outlet_Locked (1);
                           Target_Slot := 1;
                        end if;
                        Audio_Out_Slots (Target_Slot) :=
                          (Active   => True,
                           Mem      => Acc_Mem.Value,
                           Addr     => Ring_Addr,
                           Waker    => Acc_Wake.Value,
                           Gen      => Gen,
                           Producer => VST_Audio_Ring.Block_Rings.New_Producer);
                        Installed := True;
                     end;
                     CuBit.Futex_Locks.Unlock (Audio_Out_Lock);
                  else
                     CuBit.Futex_Locks.Lock (MIDI_Out_Lock);
                     declare
                        Target_Slot : Positive := 1;
                        Found_Free  : Boolean := False;
                     begin
                        for I in MIDI_Out_Slots'Range loop
                           if not MIDI_Out_Slots (I).Active then
                              Target_Slot := I;
                              Found_Free := True;
                              exit;
                           end if;
                        end loop;
                        if not Found_Free then
                           Retire_MIDI_Outlet_Locked (1);
                           Target_Slot := 1;
                        end if;
                        MIDI_Out_Slots (Target_Slot) :=
                          (Active => True,
                           Mem    => Acc_Mem.Value,
                           Addr   => Ring_Addr,
                           Waker  => Acc_Wake.Value,
                           Gen    => Gen);
                        Installed := True;
                     end;
                     CuBit.Futex_Locks.Unlock (MIDI_Out_Lock);
                  end if;
               end if;
            end if;

            if Installed then
               Answer_Simple (From, REPLY_OK, Gen);
            else
               if Acc_Mem.OK then
                  if Mapped then
                     Ignore_MO := MO.Unmap (Acc_Mem.Value);
                  end if;
                  if Adopted then
                     Ignore_MO := MO.Unadopt (Acc_Mem.Value);
                  end if;
                  Ignore_B := MO.Close (Acc_Mem.Value);
               end if;
               if Acc_Wake.OK then
                  Ignore_B := Notif.Close (Acc_Wake.Value);
               end if;
               Answer_Simple (From, REPLY_ERR);
            end if;
            pragma Unreferenced (Ignore_MO, Ignore_B);
         end;

      elsif Msg.tag.label = Prot.CCL_IPC_UNSPLICE then
         declare
            Dir     : constant Unsigned_64 := Msg.words (0);
            Port    : constant Unsigned_64 := Msg.words (1);
            Gen     : constant Unsigned_64 := Msg.words (2);
            Allowed : Boolean := False;
         begin
            CCL.IPC.Server.Validate_Splice_Control
              (CCL_Srv, Msg.senderDomain, Msg.authorityTag, Allowed);
            if not Allowed then
               Answer_Simple (From, REPLY_ERR);
            else
               if Dir = 0 then
                  CuBit.Futex_Locks.Lock (Inlet_Lock);
                  if Gen = 0 or else Inlet_Gen = Gen then
                     Retire_Inlet_Locked;
                  end if;
                  CuBit.Futex_Locks.Unlock (Inlet_Lock);
               else
                  if Port = 0 or else Port = Unsigned_64 (Port_Audio_Outlet) then
                     CuBit.Futex_Locks.Lock (Audio_Out_Lock);
                     for I in Audio_Out_Slots'Range loop
                        if Audio_Out_Slots (I).Active
                          and then (Gen = 0 or else Audio_Out_Slots (I).Gen = Gen)
                        then
                           Retire_Audio_Outlet_Locked (I);
                        end if;
                     end loop;
                     CuBit.Futex_Locks.Unlock (Audio_Out_Lock);
                  end if;
                  if Port = 0 or else Port = Unsigned_64 (Port_MIDI_Outlet) then
                     CuBit.Futex_Locks.Lock (MIDI_Out_Lock);
                     for I in MIDI_Out_Slots'Range loop
                        if MIDI_Out_Slots (I).Active
                          and then (Gen = 0 or else MIDI_Out_Slots (I).Gen = Gen)
                        then
                           Retire_MIDI_Outlet_Locked (I);
                        end if;
                     end loop;
                     CuBit.Futex_Locks.Unlock (MIDI_Out_Lock);
                  end if;
               end if;
               Answer_Simple (From, REPLY_OK);
            end if;
         end;

      else
         Answer_Simple (From, REPLY_ERR);
      end if;
   end Handle_Message;

   Role_Id   : CCL.IPC.Role_Index;
   Op_Ord    : CCL.IPC.Op_Ordinal;
   Added     : Boolean;
   Pump_OK   : Boolean := False;
   Ignore_N  : Notification_ABI.Outcome;
   Next_Poll : CuBit.Foundation.Milliseconds := 0;
   pragma Unreferenced (Ignore_N);

   procedure Handle_Audio_Request
     (From    : Process_ID;
      Request : Message;
      Done    : in out Boolean)
   is
      pragma Unreferenced (Done);
   begin
      Handle_Message (From, Request);
   end Handle_Audio_Request;

   procedure Tick_Audio
     (Now  : CuBit.Foundation.Milliseconds;
      Done : in out Boolean)
   is
      pragma Unreferenced (Done);
      use type CuBit.Foundation.Milliseconds;
   begin
      if Now >= Next_Poll then
         Poll_HW_Status;
         Next_Poll := Now + 500;
      end if;
   end Tick_Audio;

   function Audio_Deadline
     (Now : CuBit.Foundation.Milliseconds) return CuBit.Foundation.Milliseconds
   is
      pragma Unreferenced (Now);
   begin
      return Next_Poll;
   end Audio_Deadline;

   package Audio_Service is new CuBit.Foundation.Service
     (Service_Role              => CuBit.Foundation.Authority_Policy.Role_USB_Audio,
      Max_Carried_Handles       => 4,
      Route_Console_To_Logstore => False,
      Handle_Request            => Handle_Audio_Request,
      Tick                      => Tick_Audio,
      Next_Deadline             => Audio_Deadline,
      Quiesce                   => CuBit.Foundation.Stateless_Exit);
begin
   CuBit.Foundation.Runtime.Route_Logstore;
   CuBit.Log.Info ("usb-audio: starting (UAC1/UAC2 Isoch + USB MIDI 1.0 stream gateway)");

   --  1. Initialize CCL.IPC.Server descriptor & operations
   CCL.IPC.Server.Initialize (CCL_Srv);
   CCL.IPC.Server.Add_Role
     (CCL_Srv, CCL.IPC.Audio_Contract.USB_AUDIO_ROLE_BADGE, CCL.IPC.Standard,
      CCL.IPC.Audio_Contract.USB_AUDIO_DESCRIPTOR, Role_Id, Added);
   if Added then
      --  1: set-gain (Int -> Text)
      CCL.IPC.Server.Add_Operation
        (CCL_Srv, Role_Id,
         (Defined => True, Has_Param => True, Arg_Kind => CCL.IPC.Wire.Integer_Payload,
          Arg_Text_Limit => 0, Arg_Binding => <>,
          Result_Kind => CCL.IPC.Wire.Text_Payload, Result_Text_Limit => 128,
          Result_Binding => <>), Op_Ord, Added);
      --  2: set-channel (Text -> Text)
      CCL.IPC.Server.Add_Operation
        (CCL_Srv, Role_Id,
         (Defined => True, Has_Param => True, Arg_Kind => CCL.IPC.Wire.Text_Payload,
          Arg_Text_Limit => 32, Arg_Binding => <>,
          Result_Kind => CCL.IPC.Wire.Text_Payload, Result_Text_Limit => 128,
          Result_Binding => <>), Op_Ord, Added);
      --  3: inject-note (Text -> Text)
      CCL.IPC.Server.Add_Operation
        (CCL_Srv, Role_Id,
         (Defined => True, Has_Param => True, Arg_Kind => CCL.IPC.Wire.Text_Payload,
          Arg_Text_Limit => 16, Arg_Binding => <>,
          Result_Kind => CCL.IPC.Wire.Text_Payload, Result_Text_Limit => 128,
          Result_Binding => <>), Op_Ord, Added);
      --  4: inject-cc (Int -> Text)
      CCL.IPC.Server.Add_Operation
        (CCL_Srv, Role_Id,
         (Defined => True, Has_Param => True, Arg_Kind => CCL.IPC.Wire.Integer_Payload,
          Arg_Text_Limit => 0, Arg_Binding => <>,
          Result_Kind => CCL.IPC.Wire.Text_Payload, Result_Text_Limit => 128,
          Result_Binding => <>), Op_Ord, Added);
      --  5: status (Unit -> Text)
      CCL.IPC.Server.Add_Operation
        (CCL_Srv, Role_Id,
         (Defined => True, Has_Param => False, Arg_Kind => CCL.IPC.Wire.None_Payload,
          Arg_Text_Limit => 0, Arg_Binding => <>,
          Result_Kind => CCL.IPC.Wire.Text_Payload, Result_Text_Limit => 256,
          Result_Binding => <>), Op_Ord, Added);
      pragma Unreferenced (Op_Ord, Added);
   end if;

   --  2. Allocate hardware bridge rings + waitable notification
   Ignore_N := Notif.Create (Notif.Own_Process, HW_Wait);
   if MO.Create (MO.Own_Process, USB_MIDI_Ring.Ring_Pages, Writable => True,
                 Item => HW_MIDI_Mem, Grant => True) = Memory_Object_ABI.Done
     and then MO.Map (HW_MIDI_Mem, Writable => True, Address => HW_MIDI_Addr) = Memory_Object_ABI.Done
     and then MO.Create (MO.Own_Process, VST_Audio_Ring.Ring_Pages, Writable => True,
                         Item => HW_Audio_In_Mem, Grant => True) = Memory_Object_ABI.Done
     and then MO.Map (HW_Audio_In_Mem, Writable => True, Address => HW_Audio_In_Addr) = Memory_Object_ABI.Done
     and then MO.Create (MO.Own_Process, VST_Audio_Ring.Ring_Pages, Writable => True,
                         Item => HW_Audio_Out_Mem, Grant => True) = Memory_Object_ABI.Done
     and then MO.Map (HW_Audio_Out_Mem, Writable => True, Address => HW_Audio_Out_Addr) = Memory_Object_ABI.Done
   then
      declare
         M_Ring : USB_MIDI_Ring.Ring_Buffer with Import, Address => HW_MIDI_Addr;
         I_Ring : VST_Audio_Ring.Shared_Ring with Import, Address => HW_Audio_In_Addr;
         O_Ring : VST_Audio_Ring.Shared_Ring with Import, Address => HW_Audio_Out_Addr;
      begin
         USB_MIDI_Ring.Initialize (M_Ring);
         VST_Audio_Ring.Initialize_Header (I_Ring.Header, 1);
         VST_Audio_Ring.Initialize_Header (O_Ring.Header, 1);
      end;
      HW_Rings_Ready := True;
   end if;

   Discover_XHCI_Controllers;
   Poll_HW_Status;
   CuBit.Threads.Start (Pump_Thread'Unrestricted_Access, 0, Pump_OK);
   if not Pump_OK then
      CuBit.Log.Warning ("usb-audio: pump thread failed to start");
   end if;
   CuBit.Log.Info ("usb-audio: ready (role 60)");

   Audio_Service.Run (Startup.Registration);
end Main;
