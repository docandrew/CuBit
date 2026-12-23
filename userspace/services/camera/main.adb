------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  camera.svc: Capability-confined USB UVC 1.1/1.5 camera broker & privacy
--  gatekeeper (Service Role 64).
--
--  @description
--  - Discovers xhci.drv controllers via devmgr (Op_Devmgr_Get_USB_Video)
--    receiving a System-only Video_Badge endpoint per controller.
--  - Leaves attached webcams in Alternate Setting 0 (zero bandwidth, hardware
--    LED OFF) until an authorized client calls Op_Camera_Start.
--  - Negotiates UVC Probe/Commit, selects the minimal fitting Isoch IN alt
--    setting, assembles & decodes YUY2 / NV12 / MJPEG frames in a dedicated
--    pump thread, and delivers tear-free 0xAARRGGBB frames into client-owned
--    Camera_Frame_Buffer shared memory.
--  - Immediately tears down streaming (Op_USB_Video_Stop_Stream -> Alt 0 ->
--    hardware LED OFF) when the last client calls Op_Camera_Stop or misses
--    its lease heartbeat (3 seconds).
--  - Exposes unforgeable Op_Camera_Privacy_Status for Deskbar / Desktop.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with Camera_Frame_Buffer;
with CuBit.Camera_Protocol;
with CuBit.Console_Route;
with CuBit.Futex_Locks;
with CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Handles.Notifications;
with CuBit.Image;
with CuBit.Image.JPEG;
with CuBit.Log;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Process_Events;
with CuBit.Monotonic;
with CuBit.Threads;
with CuBit.USB_Video_Protocol;
with CuBit.Waits;
with Memory_Object_ABI;
with Notification_ABI;
with Startup;
with UVC_Descriptors;
with UVC_MJPEG_DHT;
with UVC_Packet_Ring;
with UVC_Payload;
with UVC_Pixel_Convert;
with UVC_Probe_Commit;
with UVC_Types; use UVC_Types;

procedure Main is
   package CP    renames CuBit.Camera_Protocol;
   package VP    renames CuBit.USB_Video_Protocol;
   package CFB   renames Camera_Frame_Buffer;
   package H     renames CuBit.Handles;
   package HIPC  renames CuBit.Handles.IPC;
   package MO    renames CuBit.Handles.Memory_Objects;
   package Notif renames CuBit.Handles.Notifications;
   package Img   renames CuBit.Image;

   use type Memory_Object_ABI.Outcome;
   use type Notification_ABI.Outcome;
   use type System.Address;
   use type UVC_Descriptors.Parse_Status;
   use type UVC_Payload.Assembler_Outcome;
   use type Img.Decode_Status;

   Max_Controllers : constant := 8;
   Max_Sessions    : constant := 4;
   Max_Raw_Frame   : constant := 640 * 480 * 2;  --  614,400 B (YUY2 640x480)
   Max_Norm_MJPEG  : constant := Max_Raw_Frame + UVC_MJPEG_DHT.Standard_DHT_Bytes;

   ---------------------------------------------------------------------------
   --  Hardware state (xhci.drv Video_Badge endpoints + UVC_Packet_Ring)
   ---------------------------------------------------------------------------
   Controllers      : array (1 .. Max_Controllers) of H.Endpoint := [others => H.No_Endpoint];
   Controller_Count : Natural := 0;
   Active_Ctrl      : Natural := 0;

   HW_Wait          : Notif.Waitable := Notif.No_Waitable;
   HW_Ring_Mem      : MO.Memory := MO.No_Memory;
   HW_Ring_Addr     : System.Address := System.Null_Address;
   HW_Ring_Cons     : UVC_Packet_Ring.Packet_Rings.Consumer :=
     UVC_Packet_Ring.Packet_Rings.New_Consumer;
   HW_Ring_Ready    : Boolean := False;
   HW_Ring_Attached : Boolean := False;

   Ctrl_Loan_Mem    : MO.Memory := MO.No_Memory;
   Ctrl_Loan_Addr   : System.Address := System.Null_Address;

   HW_Present       : Boolean := False with Atomic;
   HW_Streaming     : Boolean := False with Atomic;
   HW_Stream_Epoch  : Unsigned_64 := 0 with Atomic;
   HW_Generation    : Unsigned_64 := 0 with Atomic;
   HW_Vendor_ID     : Unsigned_16 := 0 with Atomic;
   HW_Product_ID    : Unsigned_16 := 0 with Atomic;
   HW_Topology      : UVC_Descriptors.Camera_Topology;

   Active_Width_V   : Active_Width := 640 with Atomic;
   Active_Height_V  : Active_Height := 480 with Atomic;
   Active_Format_V  : Pixel_Format := Format_YUY2 with Atomic;
   Active_FPS_V     : Natural := 30 with Atomic;
   Total_Frames     : Unsigned_64 := 0 with Atomic;

   ---------------------------------------------------------------------------
   --  Client capture sessions
   ---------------------------------------------------------------------------
   type Session_Slot is record
      Active       : Boolean := False;
      ID           : Stream_ID := No_Stream;
      Owner        : Process_ID := No_Process;
      Last_Seen_Ms : Unsigned_64 := 0;
      Mem          : MO.Memory := MO.No_Memory;
      Addr         : System.Address := System.Null_Address;
      Wake         : Notif.Waker := Notif.No_Waker;
   end record;

   Session_Lock   : CuBit.Futex_Locks.Mutex;
   Sessions       : array (1 .. Max_Sessions) of Session_Slot := [others => <>];
   Active_Count   : Natural := 0 with Atomic;
   Next_Stream_ID : Stream_ID := 1;

   --  Heap-allocated pump work buffers (keeps pump thread stack tiny)
   type Raw_Frame_Ptr is access UVC_Types.Byte_Array (0 .. Max_Raw_Frame - 1);
   type Norm_MJPEG_Ptr is access UVC_Types.Byte_Array (0 .. Max_Norm_MJPEG - 1);
   type ARGB_Ptr is access UVC_Types.Pixel_Buffer (0 .. CFB.Max_Pixels - 1);
   type JPEG_Byte_Ptr is access Img.Byte_Array (1 .. Max_Norm_MJPEG);
   type JPEG_Pix_Ptr is access Img.Pixel_Buffer (0 .. CFB.Max_Pixels - 1);

   Raw_Frame_Buf  : Raw_Frame_Ptr := null;
   Norm_MJPEG_Buf : Norm_MJPEG_Ptr := null;
   ARGB_Buf       : ARGB_Ptr := null;
   JPEG_Src_Buf   : JPEG_Byte_Ptr := null;
   JPEG_Dst_Buf   : JPEG_Pix_Ptr := null;

   ---------------------------------------------------------------------------
   --  Helpers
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

   function Hex16 (V : Unsigned_16) return String is
      Hex : constant String := "0123456789ABCDEF";
      Res : String (1 .. 4);
   begin
      Res (1) := Hex (Natural (Shift_Right (V, 12) and 16#F#) + 1);
      Res (2) := Hex (Natural (Shift_Right (V, 8) and 16#F#) + 1);
      Res (3) := Hex (Natural (Shift_Right (V, 4) and 16#F#) + 1);
      Res (4) := Hex (Natural (V and 16#F#) + 1);
      return Res;
   end Hex16;

   procedure Reply_Msg
     (To    : Process_ID;
      Label : Unsigned_32;
      Len   : Unsigned_8;
      W0, W1, W2, W3 : Unsigned_64 := 0)
   is
      Ignored : Unsigned_64;
      pragma Unreferenced (Ignored);
   begin
      Ignored := reply
        (To,
         (tag          => (label => Label, length => Len, protocol => 0, ipc => <>, reserved => 0),
          authorityTag => 0,
          words        => [W0, W1, W2, W3],
          senderDomain => <>));
   end Reply_Msg;

   function Deadline_Ms (Delta_Ms : Unsigned_64) return Unsigned_64 is
      Now : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
   begin
      if Now <= Unsigned_64'Last - Delta_Ms then
         return Now + Delta_Ms;
      else
         return Unsigned_64'Last;
      end if;
   end Deadline_Ms;

   ---------------------------------------------------------------------------
   --  xhci.drv discovery & UVC control helpers
   ---------------------------------------------------------------------------
   procedure Discover_XHCI_Controllers is
      Total : Unsigned_64 := 0;
      Msg   : Message;
      Res   : HIPC.Call_Result;
   begin
      if not Startup.Devmgr.Present or else Controller_Count >= Max_Controllers then
         return;
      end if;

      for Idx in Controller_Count .. Max_Controllers - 1 loop
         Msg := NULL_MESSAGE;
         Msg.tag := (label => VP.Op_Devmgr_Get_USB_Video, length => 1,
                     protocol => 0, ipc => <>, reserved => 0);
         Msg.words (0) := Unsigned_64 (Idx);
         Res := HIPC.Call_With
           (Target   => Startup.Devmgr.Value,
            Msg      => Msg,
            Deadline => Deadline_Ms (2_000),
            Handles  => [],
            Capacity => 1);
         exit when not Res.Answered or else Msg.tag.label /= VP.Reply_OK;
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

   procedure Attach_Packet_Ring_To (Ctrl : H.Endpoint) is
      Msg       : Message := NULL_MESSAGE;
      Res       : HIPC.Call_Result;
      Waker_Out : Notif.Waker := Notif.No_Waker;
      Ignore_B  : Boolean;
      pragma Unreferenced (Ignore_B);
   begin
      if not HW_Ring_Ready or else not H.Valid (Ctrl) then
         return;
      end if;
      if Notif.Mint_Waker (HW_Wait, Badge => 1, Grant => False, Result => Waker_Out)
         /= Notification_ABI.Ok
      then
         return;
      end if;
      Msg.tag := (label => VP.Op_USB_Video_Attach_Ring, length => 0,
                  protocol => 0, ipc => <>, reserved => 0);
      Res := HIPC.Call_With
        (Target   => Ctrl,
         Msg      => Msg,
         Deadline => Deadline_Ms (2_000),
         Handles  => [1 => HIPC.Copied (MO.Copy (HW_Ring_Mem, H.Read_Write)),
                      2 => HIPC.Moved (Waker_Out)],
         Capacity => 0);
      if not Res.Sent_Taken and then Notif.Valid (Waker_Out) then
         Ignore_B := Notif.Close (Waker_Out);
      end if;
      if Res.Answered and then Msg.tag.label = VP.Reply_OK then
         HW_Ring_Attached := True;
      end if;
   end Attach_Packet_Ring_To;

   procedure Fetch_And_Parse_Descriptor (Ctrl : H.Endpoint; Desc_Len : Natural) is
      Msg : Message := NULL_MESSAGE;
      Res : HIPC.Call_Result;
      Len : constant Natural := Natural'Min (Desc_Len, VP.Max_Config_Desc_Bytes);
   begin
      HW_Topology := (others => <>);
      if Len = 0 or else not MO.Valid (Ctrl_Loan_Mem) or else Ctrl_Loan_Addr = System.Null_Address then
         return;
      end if;
      Msg.tag := (label => VP.Op_USB_Video_Get_Config_Desc, length => 1,
                  protocol => 0, ipc => <>, reserved => 0);
      Msg.words (0) := Unsigned_64 (Len);
      Res := HIPC.Call_With
        (Target   => Ctrl,
         Msg      => Msg,
         Deadline => Deadline_Ms (2_000),
         Handles  => [1 => HIPC.Copied (MO.Copy (Ctrl_Loan_Mem, H.Read_Write))],
         Capacity => 0);
      if not Res.Answered or else Msg.tag.label /= VP.Reply_OK then
         return;
      end if;

      declare
         Actual : constant Natural := Natural (Unsigned_64'Min (Unsigned_64 (Len), Msg.words (0)));
         Raw    : UVC_Types.Byte_Array (0 .. Actual - 1);
         Src    : array (0 .. VP.Max_Config_Desc_Bytes - 1) of Unsigned_8
           with Import, Address => Ctrl_Loan_Addr;
         Stat   : UVC_Descriptors.Parse_Status;
         Mode   : UVC_Descriptors.Frame_Descriptor;
         Found  : Boolean;
      begin
         if Actual < 9 then
            return;
         end if;
         for I in 0 .. Actual - 1 loop
            Raw (I) := Src (I);
         end loop;
         UVC_Descriptors.Parse_Configuration (Raw, HW_Topology, Stat);
         if Stat = UVC_Descriptors.Parsed_OK then
            UVC_Descriptors.Select_Best_Mode
              (HW_Topology, Prefer_W => 640, Prefer_H => 480,
               Max_W => CFB.Max_Width, Max_H => CFB.Max_Height,
               Max_Bytes => Max_Raw_Frame, Prefer_Raw => True,
               Selected => Mode, Found => Found);
            if Found then
               CuBit.Futex_Locks.Lock (Session_Lock);
               Active_Width_V := Mode.Width;
               Active_Height_V := Mode.Height;
               Active_Format_V := Mode.Pixel_Fmt;
               Active_FPS_V := FPS_From_Interval (Mode.Default_Interval);
               CuBit.Futex_Locks.Unlock (Session_Lock);
            end if;
            CuBit.Log.Info
              ("camera: detected " & Version_Name (HW_Topology.Version) &
               " id=" & Hex16 (HW_Vendor_ID) & ":" & Hex16 (HW_Product_ID) &
               " formats=" & U64_Img (Unsigned_64 (HW_Topology.Format_Total)) &
               " frames=" & U64_Img (Unsigned_64 (HW_Topology.Frame_Total)) &
               " alts=" & U64_Img (Unsigned_64 (HW_Topology.Alt_Total)) &
               " mode=" & U64_Img (Unsigned_64 (Active_Width_V)) & "x" &
               U64_Img (Unsigned_64 (Active_Height_V)) & " " &
               Format_Name (Active_Format_V) & " (idle alt=0, led=off)");
         else
            CuBit.Log.Warning ("camera: UVC descriptor parse returned no supported topology");
         end if;
      end;
   end Fetch_And_Parse_Descriptor;

   function UVC_Control_Xfer
     (Ctrl     : H.Endpoint;
      Is_In    : Boolean;
      Request  : UVC_Request_Code;
      Selector : VS_Control_Selector;
      VS_If    : Interface_Number;
      Buf      : in out UVC_Probe_Commit.Control_Wire_Buffer;
      Length   : UVC_Probe_Commit.Control_Length_Bytes;
      Actual   : out Natural) return Boolean
   is
      Req_Type : constant Unsigned_8 := (if Is_In then 16#A1# else 16#21#);
      Msg      : Message := NULL_MESSAGE;
      Res      : HIPC.Call_Result;
      Loan     : array (0 .. VP.Max_Control_Data_Bytes - 1) of Unsigned_8
        with Import, Address => Ctrl_Loan_Addr;
   begin
      Actual := 0;
      if not MO.Valid (Ctrl_Loan_Mem) or else Ctrl_Loan_Addr = System.Null_Address then
         return False;
      end if;
      if not Is_In then
         for I in 0 .. Length - 1 loop
            Loan (I) := Buf (I);
         end loop;
      end if;
      Msg.tag := (label => VP.Op_USB_Video_Ctrl_Transfer, length => 2,
                  protocol => 0, ipc => <>, reserved => 0);
      Msg.words (0) := VP.Pack_Ctrl_Setup
        (Req_Type => Req_Type,
         Request  => Unsigned_8 (UVC_Request_Code'Enum_Rep (Request)),
         Value    => UVC_Probe_Commit.Control_WValue (Selector),
         Index    => Unsigned_16 (VS_If));
      Msg.words (1) := Unsigned_64 (Length);
      Res := HIPC.Call_With
        (Target   => Ctrl,
         Msg      => Msg,
         Deadline => Deadline_Ms (3_000),
         Handles  => [1 => HIPC.Copied (MO.Copy (Ctrl_Loan_Mem, H.Read_Write))],
         Capacity => 0);
      if not Res.Answered or else Msg.tag.label /= VP.Reply_OK then
         return False;
      end if;
      Actual := Natural (Unsigned_64'Min (Unsigned_64 (Length), Msg.words (0)));
      if Is_In then
         for I in 0 .. Actual - 1 loop
            Buf (I) := Loan (I);
         end loop;
      end if;
      return True;
   end UVC_Control_Xfer;

   procedure Stop_Hardware_Stream is
      Msg : Message := NULL_MESSAGE;
      Res : HIPC.Call_Result;
      pragma Unreferenced (Res);
   begin
      if not HW_Streaming then
         return;
      end if;
      HW_Streaming := False;
      if Active_Ctrl in 1 .. Controller_Count and then H.Valid (Controllers (Active_Ctrl)) then
         Msg.tag := (label => VP.Op_USB_Video_Stop_Stream, length => 0,
                     protocol => 0, ipc => <>, reserved => 0);
         Res := HIPC.Call_With
           (Target   => Controllers (Active_Ctrl),
            Msg      => Msg,
            Deadline => Deadline_Ms (2_000),
            Handles  => [],
            Capacity => 0);
      end if;
      CuBit.Log.Info ("camera: hardware stream stopped (alt=0, privacy LED OFF)");
   end Stop_Hardware_Stream;

   procedure Start_Hardware_Stream
     (Req_W   : Natural;
      Req_H   : Natural;
      Req_Fmt : Pixel_Format;
      OK      : out Boolean)
   is
      Ctrl     : H.Endpoint;
      Mode     : UVC_Descriptors.Frame_Descriptor;
      Alt      : UVC_Descriptors.Alt_Setting_Descriptor;
      Found    : Boolean;
      Probe    : UVC_Probe_Commit.Stream_Control;
      Negotiated : UVC_Probe_Commit.Stream_Control;
      Wire     : UVC_Probe_Commit.Control_Wire_Buffer := [others => 0];
      Ctrl_Len : UVC_Probe_Commit.Control_Length_Bytes;
      Actual   : Natural := 0;
      Dec_OK   : Boolean := False;
      Msg      : Message := NULL_MESSAGE;
      Res      : HIPC.Call_Result;
      Pref_W   : constant Active_Width :=
        (if Req_W in 1 .. Natural (CFB.Max_Width) then Active_Width (Req_W) else 640);
      Pref_H   : constant Active_Height :=
        (if Req_H in 1 .. Natural (CFB.Max_Height) then Active_Height (Req_H) else 480);
      Pref_Raw : constant Boolean := (Req_Fmt /= Format_MJPEG);
   begin
      OK := False;
      if not HW_Present or else not HW_Topology.Present
        or else Active_Ctrl not in 1 .. Controller_Count
      then
         return;
      end if;
      Ctrl := Controllers (Active_Ctrl);
      if not H.Valid (Ctrl) then
         return;
      end if;

      if not HW_Ring_Attached then
         Attach_Packet_Ring_To (Ctrl);
      end if;

      UVC_Descriptors.Select_Best_Mode
        (HW_Topology, Prefer_W => Pref_W, Prefer_H => Pref_H,
         Max_W => CFB.Max_Width, Max_H => CFB.Max_Height,
         Max_Bytes => Max_Raw_Frame, Prefer_Raw => Pref_Raw,
         Selected => Mode, Found => Found);
      if not Found then
         CuBit.Log.Warning ("camera: no supported frame mode <= 640x480");
         return;
      end if;

      --  1. UVC Probe SET_CUR -> GET_CUR -> Commit SET_CUR
      Probe := UVC_Probe_Commit.Make_Probe_Request
        (Format => Mode.Parent_Format, Frame => Mode.Index, Interval => Mode.Default_Interval);
      UVC_Probe_Commit.Encode (Probe, HW_Topology.Version, Wire, Ctrl_Len);

      if not UVC_Control_Xfer
        (Ctrl, Is_In => False, Request => Req_Set_Cur, Selector => VS_Probe_Control,
         VS_If => HW_Topology.Streaming_Interface, Buf => Wire, Length => Ctrl_Len, Actual => Actual)
      then
         --  Fallback to UVC 1.0 26-byte probe length if camera rejects 34/48 bytes
         UVC_Probe_Commit.Encode (Probe, UVC_1_0, Wire, Ctrl_Len);
         if not UVC_Control_Xfer
           (Ctrl, Is_In => False, Request => Req_Set_Cur, Selector => VS_Probe_Control,
            VS_If => HW_Topology.Streaming_Interface, Buf => Wire, Length => Ctrl_Len, Actual => Actual)
         then
            CuBit.Log.Warning ("camera: VS_PROBE_CONTROL SET_CUR failed");
            return;
         end if;
      end if;

      if UVC_Control_Xfer
        (Ctrl, Is_In => True, Request => Req_Get_Cur, Selector => VS_Probe_Control,
         VS_If => HW_Topology.Streaming_Interface, Buf => Wire, Length => Ctrl_Len, Actual => Actual)
        and then Actual >= UVC_Probe_Commit.Size_UVC_1_0
      then
         UVC_Probe_Commit.Decode (Wire (0 .. Actual - 1), Negotiated, Dec_OK);
      end if;
      if not Dec_OK then
         Negotiated := Probe;
      end if;

      --  Commit negotiated parameters (use Actual length when GET_CUR returned shorter)
      declare
         Commit_Len : constant UVC_Probe_Commit.Control_Length_Bytes :=
           (if Dec_OK and then Actual in UVC_Probe_Commit.Size_UVC_1_0 .. Ctrl_Len
            then Actual
            else Ctrl_Len);
      begin
         if not UVC_Control_Xfer
           (Ctrl, Is_In => False, Request => Req_Set_Cur, Selector => VS_Commit_Control,
            VS_If => HW_Topology.Streaming_Interface, Buf => Wire, Length => Commit_Len, Actual => Actual)
         then
            CuBit.Log.Warning ("camera: VS_COMMIT_CONTROL SET_CUR failed");
            return;
         end if;
      end;

      --  2. Select lowest-bandwidth Isoch IN alternate setting satisfying Max_Payload_Transfer_Size
      declare
         Need : constant Max_Payload_Bytes :=
           (if Negotiated.Max_Payload_Transfer_Size > 0
            then Negotiated.Max_Payload_Transfer_Size
            else 1024);
      begin
         UVC_Descriptors.Select_Alt_Setting (HW_Topology, Need, Alt, Found);
         if not Found then
            CuBit.Log.Warning ("camera: no Isoch IN alternate setting found");
            return;
         end if;
      end;

      --  3. Re-initialize packet ring header before activating Isoch endpoint;
      --     Pump_Thread solely owns HW_Ring_Cons and resets it on HW_Stream_Epoch bump.
      if HW_Ring_Addr /= System.Null_Address then
         declare
            Ring : UVC_Packet_Ring.Shared_Ring with Import, Address => HW_Ring_Addr;
         begin
            UVC_Packet_Ring.Initialize_Header (Ring.Header, HW_Generation);
         end;
      end if;

      --  4. Command xhci.drv to configure Isoch IN endpoint & SET_INTERFACE(alt)
      Msg.tag := (label => VP.Op_USB_Video_Start_Stream, length => 3,
                  protocol => 0, ipc => <>, reserved => 0);
      Msg.words (0) := Unsigned_64 (Alt.Alt);
      Msg.words (1) := Unsigned_64 (Alt.Endpoint);
      Msg.words (2) := VP.Pack_Stream_Params
        (Packet_Bytes => Alt.Packet_Bytes,
         Max_Burst    => Natural (Alt.Max_Burst),
         Interval     => Unsigned_8 (Alt.Interval));
      Res := HIPC.Call_With
        (Target   => Ctrl,
         Msg      => Msg,
         Deadline => Deadline_Ms (3_000),
         Handles  => [],
         Capacity => 0);
      if not Res.Answered or else Msg.tag.label /= VP.Reply_OK then
         CuBit.Log.Warning ("camera: xhci Start_Stream failed");
         return;
      end if;

      CuBit.Futex_Locks.Lock (Session_Lock);
      Active_Width_V := Mode.Width;
      Active_Height_V := Mode.Height;
      Active_Format_V := Mode.Pixel_Fmt;
      Active_FPS_V := FPS_From_Interval
        (if Negotiated.Frame_Interval > 0 then Negotiated.Frame_Interval else Mode.Default_Interval);
      CuBit.Futex_Locks.Unlock (Session_Lock);
      HW_Stream_Epoch := HW_Stream_Epoch + 1;
      HW_Streaming := True;
      CuBit.Log.Info
        ("camera: streaming " & U64_Img (Unsigned_64 (Active_Width_V)) & "x" &
         U64_Img (Unsigned_64 (Active_Height_V)) & " " & Format_Name (Active_Format_V) &
         " alt=" & U64_Img (Unsigned_64 (Alt.Alt)) &
         " esit=" & U64_Img (Unsigned_64 (Alt.ESIT_Bytes)) & "B (privacy LED ON)");
      OK := True;
   end Start_Hardware_Stream;

   procedure Retire_Session_Unlocked (Idx : Positive) is
      Ignore_MO : Memory_Object_ABI.Outcome;
      Ignore_B  : Boolean;
      pragma Unreferenced (Ignore_MO, Ignore_B);
   begin
      if not Sessions (Idx).Active then
         return;
      end if;
      if MO.Valid (Sessions (Idx).Mem) then
         Ignore_MO := MO.Unmap (Sessions (Idx).Mem);
         Ignore_MO := MO.Unadopt (Sessions (Idx).Mem);
         Ignore_B := MO.Close (Sessions (Idx).Mem);
      end if;
      if Notif.Valid (Sessions (Idx).Wake) then
         Ignore_B := Notif.Close (Sessions (Idx).Wake);
      end if;
      Sessions (Idx) := (others => <>);
      if Active_Count > 0 then
         Active_Count := Active_Count - 1;
      end if;
   end Retire_Session_Unlocked;

   procedure Reap_Stale_Sessions is
      Now     : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Need_Off : Boolean := False;
   begin
      CuBit.Futex_Locks.Lock (Session_Lock);
      for I in Sessions'Range loop
         if Sessions (I).Active
           and then Now >= Sessions (I).Last_Seen_Ms
           and then (Now - Sessions (I).Last_Seen_Ms) > CP.Lease_Timeout_Ms
         then
            CuBit.Log.Info ("camera: reaping stale client session " & U64_Img (Unsigned_64 (Sessions (I).ID)));
            Retire_Session_Unlocked (I);
         end if;
      end loop;
      if Active_Count = 0 and then HW_Streaming then
         Need_Off := True;
      end if;
      CuBit.Futex_Locks.Unlock (Session_Lock);

      if Need_Off then
         Stop_Hardware_Stream;
      end if;
   end Reap_Stale_Sessions;

   procedure Poll_HW_Status is
      Msg         : Message;
      Res         : HIPC.Call_Result;
      Found_Video : Boolean := False;
   begin
      Discover_XHCI_Controllers;

      for I in 1 .. Controller_Count loop
         if H.Valid (Controllers (I)) then
            Msg := NULL_MESSAGE;
            Msg.tag := (label => VP.Op_USB_Video_Status, length => 0,
                        protocol => 0, ipc => <>, reserved => 0);
            Res := HIPC.Call_With
              (Target   => Controllers (I),
               Msg      => Msg,
               Deadline => Deadline_Ms (500),
               Handles  => [],
               Capacity => 0);
            if Res.Answered and then Msg.tag.label = VP.Reply_OK then
               declare
                  Flags    : constant Unsigned_64 := Msg.words (0);
                  Gen      : constant Unsigned_64 := Msg.words (1);
                  Info_W   : constant Unsigned_64 := Msg.words (2);
                  Desc_Len : constant Natural := Natural (Unsigned_64'Min (4096, Msg.words (3)));
               begin
                  if (Flags and VP.Flag_Present) /= 0 then
                     Found_Video := True;
                     if Active_Ctrl /= I or else not HW_Present or else Gen /= HW_Generation then
                        Active_Ctrl := I;
                        HW_Present := True;
                        HW_Generation := Gen;
                        HW_Vendor_ID := VP.Vendor_ID_Of (Info_W);
                        HW_Product_ID := VP.Product_ID_Of (Info_W);
                        HW_Ring_Attached := False;
                        HW_Streaming := (Flags and VP.Flag_Streaming) /= 0;
                        Fetch_And_Parse_Descriptor (Controllers (I), Desc_Len);
                     end if;
                     exit;
                  end if;
               end;
            end if;
         end if;
      end loop;

      if not Found_Video and then HW_Present then
         HW_Present := False;
         HW_Streaming := False;
         HW_Topology := (others => <>);
         HW_Ring_Attached := False;
         CuBit.Futex_Locks.Lock (Session_Lock);
         for S in Sessions'Range loop
            if Sessions (S).Active then
               if Sessions (S).Addr /= System.Null_Address then
                  declare
                     FB : CFB.Shared_Buffer with Import, Address => Sessions (S).Addr;
                  begin
                     CFB.Mark_Camera_Gone (FB);
                  end;
               end if;
               Retire_Session_Unlocked (S);
            end if;
         end loop;
         CuBit.Futex_Locks.Unlock (Session_Lock);
         CuBit.Log.Info ("camera: UVC webcam detached");
      end if;
   end Poll_HW_Status;

   ---------------------------------------------------------------------------
   --  Frame Decode & Client Fan-Out Pump Thread
   ---------------------------------------------------------------------------
   procedure Publish_Decoded_Frame
     (W   : Active_Width;
      H_V : Active_Height;
      Fmt : Pixel_Format;
      Px  : UVC_Types.Pixel_Buffer)
   is
      Count : constant Natural := Natural (W) * Natural (H_V);
      Now_U : constant Unsigned_64 := CuBit.Monotonic.Microseconds;
      Seq   : Unsigned_64;
      Ign   : Unsigned_64;
      pragma Unreferenced (Ign);
   begin
      if Count = 0 or else Count > CFB.Max_Pixels then
         return;
      end if;
      Total_Frames := Total_Frames + 1;
      Seq := Total_Frames;

      CuBit.Futex_Locks.Lock (Session_Lock);
      for I in Sessions'Range loop
         if Sessions (I).Active and then Sessions (I).Addr /= System.Null_Address then
            declare
               FB   : CFB.Shared_Buffer with Import, Address => Sessions (I).Addr;
               Slot : constant CFB.Slot_Index := CFB.Next_Write_Slot (FB);
            begin
               if Slot = 0 then
                  for K in 0 .. Count - 1 loop
                     FB.Slot_0 (K) := Px (K);
                  end loop;
               else
                  for K in 0 .. Count - 1 loop
                     FB.Slot_1 (K) := Px (K);
                  end loop;
               end if;
               CFB.Publish_Slot (FB, Slot, W, H_V, Fmt, Now_U, Seq);
               if Notif.Valid (Sessions (I).Wake) then
                  Ign := Notif.Wake (Sessions (I).Wake);
               end if;
            end;
         end if;
      end loop;
      CuBit.Futex_Locks.Unlock (Session_Lock);
   end Publish_Decoded_Frame;

   procedure Decode_And_Publish (Ready_Bytes : Natural) is
      W   : Active_Width;
      H_V : Active_Height;
      Fmt : Pixel_Format;
      Need_YUY2 : Natural;
      Need_NV12 : Natural;
   begin
      CuBit.Futex_Locks.Lock (Session_Lock);
      W   := Active_Width_V;
      H_V := Active_Height_V;
      Fmt := Active_Format_V;
      CuBit.Futex_Locks.Unlock (Session_Lock);
      Need_YUY2 := Natural (W) * Natural (H_V) * 2;
      Need_NV12 := Natural (W) * Natural (H_V) + (Natural (W) * Natural (H_V)) / 2;
      if Raw_Frame_Buf = null or else ARGB_Buf = null or else Ready_Bytes = 0 then
         return;
      end if;
      case Fmt is
         when Format_YUY2 =>
            if (Natural (W) mod 2) = 0 and then Ready_Bytes >= Need_YUY2 then
               UVC_Pixel_Convert.Convert_YUY2_To_ARGB
                 (Raw_Frame_Buf.all, W, H_V, ARGB_Buf.all);
               Publish_Decoded_Frame (W, H_V, Fmt, ARGB_Buf.all);
            end if;
         when Format_NV12 =>
            if (Natural (W) mod 2) = 0 and then (Natural (H_V) mod 2) = 0
              and then Ready_Bytes >= Need_NV12
            then
               UVC_Pixel_Convert.Convert_NV12_To_ARGB
                 (Raw_Frame_Buf.all, W, H_V, ARGB_Buf.all);
               Publish_Decoded_Frame (W, H_V, Fmt, ARGB_Buf.all);
            end if;
         when Format_MJPEG =>
            if Norm_MJPEG_Buf /= null and then JPEG_Src_Buf /= null and then JPEG_Dst_Buf /= null
              and then Ready_Bytes <= Max_Raw_Frame
              and then UVC_Payload.Has_Valid_MJPEG_Bounds (Raw_Frame_Buf.all, Ready_Bytes)
            then
               declare
                  Norm_Len : Natural := 0;
                  Injected : Boolean := False;
                  Norm_OK  : Boolean := False;
                  Info     : Img.Image_Info;
                  pragma Unreferenced (Injected);
               begin
                  UVC_MJPEG_DHT.Normalize_MJPEG
                    (Src      => Raw_Frame_Buf.all,
                     Src_Len  => Ready_Bytes,
                     Dst      => Norm_MJPEG_Buf.all,
                     Dst_Len  => Norm_Len,
                     Injected => Injected,
                     OK       => Norm_OK);
                  if Norm_OK and then Norm_Len > 0 and then Norm_Len <= Max_Norm_MJPEG then
                     for I in 0 .. Norm_Len - 1 loop
                        JPEG_Src_Buf (I + 1) := Norm_MJPEG_Buf (I);
                     end loop;
                     Img.JPEG.Decode
                       (JPEG_Src_Buf (1 .. Norm_Len), JPEG_Dst_Buf.all, Info);
                     if Info.Status = Img.OK
                       and then Info.Width in 1 .. Natural (CFB.Max_Width)
                       and then Info.Height in 1 .. Natural (CFB.Max_Height)
                     then
                        declare
                           JW   : constant Active_Width := Active_Width (Info.Width);
                           JH   : constant Active_Height := Active_Height (Info.Height);
                           Px_N : constant Natural := Info.Width * Info.Height;
                        begin
                           for K in 0 .. Px_N - 1 loop
                              ARGB_Buf (K) := Pixel_ARGB (JPEG_Dst_Buf (K));
                           end loop;
                           Publish_Decoded_Frame (JW, JH, Format_MJPEG, ARGB_Buf.all);
                        end;
                     end if;
                  end if;
               end;
            end if;
         when Format_Unknown =>
            null;
      end case;
   end Decode_And_Publish;

   procedure Pump_Thread (Arg : Unsigned_64) is
      pragma Unreferenced (Arg);
      Asm       : UVC_Payload.Frame_Assembler;
      Pkt       : UVC_Packet_Ring.Video_Packet;
      Carry     : UVC_Types.Byte_Array (0 .. UVC_Packet_Ring.Max_Packet_Bytes - 1) := [others => 0];
      Carry_Len : Natural := 0;
      Ready_B   : Natural := 0;
      Outcome   : UVC_Payload.Assembler_Outcome;
      Taken     : Boolean;
      Bits       : Unsigned_64;
      Ign_W      : Unsigned_64;
      Seen_Epoch : Unsigned_64 := 0;
      pragma Unreferenced (Bits, Ign_W);
   begin
      Raw_Frame_Buf  := new UVC_Types.Byte_Array (0 .. Max_Raw_Frame - 1);
      Norm_MJPEG_Buf := new UVC_Types.Byte_Array (0 .. Max_Norm_MJPEG - 1);
      ARGB_Buf       := new UVC_Types.Pixel_Buffer (0 .. CFB.Max_Pixels - 1);
      JPEG_Src_Buf   := new Img.Byte_Array (1 .. Max_Norm_MJPEG);
      JPEG_Dst_Buf   := new Img.Pixel_Buffer (0 .. CFB.Max_Pixels - 1);
      UVC_Payload.Reset (Asm);

      loop
         if not HW_Streaming or else HW_Ring_Addr = System.Null_Address then
            UVC_Payload.Reset (Asm);
            Ign_W := CuBit.Waits.Sleep_For (25);
         else
            if Seen_Epoch /= HW_Stream_Epoch then
               Seen_Epoch := HW_Stream_Epoch;
               HW_Ring_Cons := UVC_Packet_Ring.Packet_Rings.New_Consumer;
               UVC_Payload.Reset (Asm);
            end if;
            declare
               Ring : UVC_Packet_Ring.Shared_Ring with Import, Address => HW_Ring_Addr;
               Got_Any : Boolean := False;
            begin
               loop
                  UVC_Packet_Ring.Try_Take (HW_Ring_Cons, Ring, Pkt, Taken);
                  exit when not Taken;
                  Got_Any := True;
                  declare
                     Len : constant UVC_Packet_Ring.Packet_Length := UVC_Packet_Ring.Safe_Length (Pkt);
                  begin
                     if Len >= 2 then
                        declare
                           Slice : UVC_Types.Byte_Array (0 .. Len - 1);
                        begin
                           for I in 0 .. Len - 1 loop
                              Slice (I) := Pkt.Data (I);
                           end loop;
                           UVC_Payload.Push_Packet
                             (Asm, Slice, Raw_Frame_Buf.all, Carry, Carry_Len, Ready_B, Outcome);
                           if Outcome = UVC_Payload.Frame_Ready and then Ready_B > 0 then
                              Decode_And_Publish (Ready_B);
                              if Carry_Len > 0 then
                                 UVC_Payload.Apply_Carry (Asm, Carry, Carry_Len, Raw_Frame_Buf.all);
                              end if;
                           end if;
                        end;
                     end if;
                  end;
               end loop;

               if not Got_Any then
                  Bits := Notif.Wait (HW_Wait, CuBit.Monotonic.Microseconds + 50_000);
               end if;
            end;
         end if;
      end loop;
   end Pump_Thread;

   ---------------------------------------------------------------------------
   --  Client IPC Request Dispatcher (CuBit.Camera_Protocol)
   ---------------------------------------------------------------------------
   function Current_Status_Flags return Unsigned_64 is
      Flags : Unsigned_64 := 0;
   begin
      if HW_Present then
         Flags := Flags or CP.Flag_Camera_Present;
      end if;
      if HW_Streaming then
         Flags := Flags or CP.Flag_Streaming or CP.Flag_Privacy_LED_On;
      end if;
      return Flags;
   end Current_Status_Flags;

   procedure Handle_Client (Sender : Process_ID; Request : Message) is
      Is_Read_Only : constant Boolean :=
        Request.tag.label in CP.Op_Camera_List | CP.Op_Camera_Privacy_Status;
      Is_Client   : constant Boolean := Request.authorityTag = CP.Camera_Client_Tag;
      Is_Observer : constant Boolean := Request.authorityTag = CP.Camera_Observer_Tag;
   begin
      if Is_Read_Only then
         if not (Is_Client or else Is_Observer) then
            Reply_Msg (Sender, CP.Reply_Err, 1, CP.Err_Unauthorized);
            return;
         end if;
      else
         if not Is_Client then
            --  Drain and close any carried handles so an unauthorized caller
            --  can never leak capability slots into camera.svc.
            if HIPC.Offers (Request) then
               declare
                  Dropped  : constant HIPC.Received_Handles := HIPC.Take_Offered (Sender, 2);
                  Ignore_C : HIPC.Close_Result;
                  pragma Unreferenced (Ignore_C);
               begin
                  for I in 1 .. Dropped.Count loop
                     Ignore_C := HIPC.Close (HIPC.Carried_At (Dropped, I));
                  end loop;
               end;
            end if;
            Reply_Msg (Sender, CP.Reply_Err, 1, CP.Err_Unauthorized);
            return;
         end if;
      end if;

      case Request.tag.label is
         when CP.Op_Camera_List =>
            declare
               Ver : constant UVC_Version :=
                 (if HW_Topology.Present then HW_Topology.Version else UVC_Unknown);
               Mode_W : constant Unsigned_64 :=
                 (if HW_Present then
                    CP.Pack_Mode_Word
                      (Active_Width_V, Active_Height_V, Active_Format_V, Active_FPS_V, Ver)
                  else 0);
               Dev_W : constant Unsigned_64 :=
                 Unsigned_64 (HW_Vendor_ID)
                 or Shift_Left (Unsigned_64 (HW_Product_ID), 16)
                 or Shift_Left (Unsigned_64 (Active_Count), 32);
            begin
               Reply_Msg (Sender, CP.Reply_OK, 4, Current_Status_Flags, Mode_W, Dev_W, HW_Generation);
            end;

         when CP.Op_Camera_Privacy_Status =>
            Reply_Msg
              (Sender, CP.Reply_OK, 4,
               W0 => Current_Status_Flags,
               W1 => Unsigned_64 (Active_Count),
               W2 => Total_Frames,
               W3 => HW_Generation);

         when CP.Op_Camera_Start =>
            declare
               Offered   : constant HIPC.Received_Handles := HIPC.Take_Offered (Sender, 2);
               Acc_Mem   : constant HIPC.Accepted_Memory :=
                 (if Offered.Count >= 1 then HIPC.Accept_Memory (HIPC.Carried_At (Offered, 1))
                  else (OK => False, Why => <>));
               Acc_Wake  : constant HIPC.Accepted_Waker :=
                 (if Offered.Count >= 2 then HIPC.Accept_Waker (HIPC.Carried_At (Offered, 2))
                  else (OK => False, Why => <>));
               Mapped    : System.Address := System.Null_Address;
               Slot_Idx  : Natural := 0;
               New_ID    : Stream_ID := No_Stream;
               Need_HW   : Boolean := False;
               Start_OK  : Boolean := True;
               Ignore_MO : Memory_Object_ABI.Outcome;
               Ignore_B  : Boolean;
               Ignore_C  : HIPC.Close_Result;
               pragma Unreferenced (Ignore_MO, Ignore_B, Ignore_C);

               procedure Cleanup_Offered (Keep_Mem : Boolean := False; Keep_Wake : Boolean := False) is
               begin
                  if not Keep_Mem then
                     if Acc_Mem.OK then
                        Ignore_B := MO.Close (Acc_Mem.Value);
                     elsif Offered.Count >= 1 then
                        Ignore_C := HIPC.Close (HIPC.Carried_At (Offered, 1));
                     end if;
                  end if;
                  if not Keep_Wake then
                     if Acc_Wake.OK then
                        Ignore_B := Notif.Close (Acc_Wake.Value);
                     elsif Offered.Count >= 2 then
                        Ignore_C := HIPC.Close (HIPC.Carried_At (Offered, 2));
                     end if;
                  end if;
               end Cleanup_Offered;
            begin
               if not HW_Present or else not HW_Topology.Present then
                  Cleanup_Offered;
                  Reply_Msg (Sender, CP.Reply_Err, 1, CP.Err_No_Camera);
                  return;
               end if;
               if not Acc_Mem.OK
                 or else MO.Page_Count_Of (Acc_Mem.Value) < Unsigned_64 (CFB.Buffer_Pages)
               then
                  Cleanup_Offered;
                  Reply_Msg (Sender, CP.Reply_Err, 1, CP.Err_Bad_Buffer);
                  return;
               end if;
               if MO.Adopt (Acc_Mem.Value) /= Memory_Object_ABI.Done then
                  Cleanup_Offered;
                  Reply_Msg (Sender, CP.Reply_Err, 1, CP.Err_Bad_Buffer);
                  return;
               end if;
               if MO.Map (Acc_Mem.Value, Writable => True, Address => Mapped) /= Memory_Object_ABI.Done
                 or else Mapped = System.Null_Address
               then
                  Ignore_MO := MO.Unadopt (Acc_Mem.Value);
                  Cleanup_Offered;
                  Reply_Msg (Sender, CP.Reply_Err, 1, CP.Err_Bad_Buffer);
                  return;
               end if;

               CuBit.Futex_Locks.Lock (Session_Lock);
               for I in Sessions'Range loop
                  if not Sessions (I).Active then
                     Slot_Idx := I;
                     exit;
                  end if;
               end loop;
               if Slot_Idx = 0 then
                  CuBit.Futex_Locks.Unlock (Session_Lock);
                  Ignore_MO := MO.Unmap (Acc_Mem.Value);
                  Ignore_MO := MO.Unadopt (Acc_Mem.Value);
                  Cleanup_Offered;
                  Reply_Msg (Sender, CP.Reply_Err, 1, CP.Err_Too_Many);
                  return;
               end if;

               declare
                  FB : CFB.Shared_Buffer with Import, Address => Mapped;
               begin
                  CFB.Initialize (FB.Header, Unsigned_32 (HW_Generation and 16#FFFF_FFFF#));
               end;

               New_ID := Next_Stream_ID;
               Next_Stream_ID := (if Next_Stream_ID = Stream_ID'Last then 1 else Next_Stream_ID + 1);
               Sessions (Slot_Idx) :=
                 (Active       => True,
                  ID           => New_ID,
                  Owner        => Sender,
                  Last_Seen_Ms => CuBit.Monotonic.Milliseconds,
                  Mem          => Acc_Mem.Value,
                  Addr         => Mapped,
                  Wake         => (if Acc_Wake.OK then Acc_Wake.Value else Notif.No_Waker));
               if not Acc_Wake.OK then
                  Cleanup_Offered (Keep_Mem => True, Keep_Wake => False);
               end if;
               Active_Count := Active_Count + 1;
               Need_HW := not HW_Streaming;
               CuBit.Futex_Locks.Unlock (Session_Lock);

               if Need_HW then
                  declare
                     Req_W   : constant Natural := Natural (Unsigned_64'Min (4096, Request.words (0)));
                     Req_H   : constant Natural := Natural (Unsigned_64'Min (4096, Request.words (1)));
                     Req_Fmt : constant Pixel_Format :=
                       (case Request.words (2) is
                           when 1      => Format_YUY2,
                           when 2      => Format_NV12,
                           when 3      => Format_MJPEG,
                           when others => Format_Unknown);
                  begin
                     Start_Hardware_Stream (Req_W, Req_H, Req_Fmt, Start_OK);
                  end;
                  if not Start_OK then
                     CuBit.Futex_Locks.Lock (Session_Lock);
                     Retire_Session_Unlocked (Slot_Idx);
                     CuBit.Futex_Locks.Unlock (Session_Lock);
                     Reply_Msg (Sender, CP.Reply_Err, 1, CP.Err_Hardware_Fail);
                     return;
                  end if;
               end if;

               Reply_Msg
                 (Sender, CP.Reply_OK, 3,
                  W0 => Unsigned_64 (New_ID),
                  W1 => CP.Pack_Mode_Word
                          (Active_Width_V, Active_Height_V, Active_Format_V, Active_FPS_V,
                           HW_Topology.Version),
                  W2 => HW_Generation);
            end;

         when CP.Op_Camera_Stop =>
            declare
               Target_ID : constant Stream_ID := Stream_ID (Request.words (0) and 16#FFFF_FFFF#);
               Found_S   : Boolean := False;
               Remain    : Natural := 0;
               Need_Off  : Boolean := False;
            begin
               CuBit.Futex_Locks.Lock (Session_Lock);
               for I in Sessions'Range loop
                  if Sessions (I).Active and then Sessions (I).ID = Target_ID
                    and then Sessions (I).Owner = Sender
                  then
                     Retire_Session_Unlocked (I);
                     Found_S := True;
                     exit;
                  end if;
               end loop;
               Remain := Active_Count;
               Need_Off := (Remain = 0 and then HW_Streaming);
               CuBit.Futex_Locks.Unlock (Session_Lock);

               if Need_Off then
                  Stop_Hardware_Stream;
               end if;

               if Found_S then
                  Reply_Msg (Sender, CP.Reply_OK, 1, Unsigned_64 (Remain));
               else
                  Reply_Msg (Sender, CP.Reply_Err, 1, CP.Err_Bad_Session);
               end if;
            end;

         when CP.Op_Camera_Heartbeat =>
            declare
               Target_ID : constant Stream_ID := Stream_ID (Request.words (0) and 16#FFFF_FFFF#);
               Found_S   : Boolean := False;
            begin
               CuBit.Futex_Locks.Lock (Session_Lock);
               for I in Sessions'Range loop
                  if Sessions (I).Active and then Sessions (I).ID = Target_ID
                    and then Sessions (I).Owner = Sender
                  then
                     Sessions (I).Last_Seen_Ms := CuBit.Monotonic.Milliseconds;
                     Found_S := True;
                     exit;
                  end if;
               end loop;
               CuBit.Futex_Locks.Unlock (Session_Lock);

               if Found_S then
                  Reply_Msg (Sender, CP.Reply_OK, 2, Current_Status_Flags, Total_Frames);
               else
                  Reply_Msg (Sender, CP.Reply_Err, 1, CP.Err_Bad_Session);
               end if;
            end;

         when others =>
            Reply_Msg (Sender, CP.Reply_Err, 1, CP.Err_Unsupported);
      end case;
   end Handle_Client;

   Reg_Res   : Unsigned_64;
   Pump_OK   : Boolean := False;
   From      : Process_ID;
   Request   : Message;
   Found     : Boolean;
   Activity  : Activity_Result;
   Next_Poll : Unsigned_64 := 0;
   Ignore_N  : Notification_ABI.Outcome;
   Ignore_W  : Unsigned_64;
   pragma Unreferenced (Ignore_N, Ignore_W);
begin
   CuBit.Console_Route.Route_Named ("logstore");
   CuBit.Messages.On_Stop (Stop_Hardware_Stream'Unrestricted_Access);
   CuBit.Log.Info ("camera: starting (UVC 1.1/1.5 capability-confined camera broker)");

   --  1. Allocate hardware bridge packet ring + 1-page control/descriptor loan buffer
   Ignore_N := Notif.Create (Notif.Own_Process, HW_Wait);
   if MO.Create (MO.Own_Process, UVC_Packet_Ring.Ring_Pages, Writable => True,
                 Item => HW_Ring_Mem, Grant => True) = Memory_Object_ABI.Done
     and then MO.Map (HW_Ring_Mem, Writable => True, Address => HW_Ring_Addr) = Memory_Object_ABI.Done
   then
      declare
         Ring : UVC_Packet_Ring.Shared_Ring with Import, Address => HW_Ring_Addr;
      begin
         UVC_Packet_Ring.Initialize_Header (Ring.Header, 1);
      end;
      HW_Ring_Ready := True;
   end if;

   if MO.Create (MO.Own_Process, 1, Writable => True, Item => Ctrl_Loan_Mem, Grant => True)
      = Memory_Object_ABI.Done
   then
      if MO.Map (Ctrl_Loan_Mem, Writable => True, Address => Ctrl_Loan_Addr) /= Memory_Object_ABI.Done then
         Ctrl_Loan_Addr := System.Null_Address;
      end if;
   end if;

   --  2. Register Service Role 64 with procmgr
   Reg_Res := registerDriver (Unsigned_64 (CP.Camera_Service_Role), Startup.Registration);
   if Reg_Res = Unsigned_64'Last then
      CuBit.Log.Warning ("camera: service role 64 registration failed");
      return;
   end if;

   HIPC.Accept_Handles (4);
   Discover_XHCI_Controllers;
   Poll_HW_Status;

   CuBit.Threads.Start (Pump_Thread'Unrestricted_Access, 0, Pump_OK);
   if not Pump_OK then
      CuBit.Log.Warning ("camera: pump thread failed to start");
   end if;
   CuBit.Log.Info ("camera: ready (role 64)");

   --  3. Main broker loop
   loop
      CuBit.Process_Events.Serve_Defaults;
      Poll_Service_Request (From, Request, Found);
      if Found then
         Handle_Client (From, Request);
      else
         declare
            Now : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
         begin
            if Now >= Next_Poll then
               Poll_HW_Status;
               Reap_Stale_Sessions;
               Next_Poll := Now + 500;
            end if;
            Activity := Wait_For_Activity_Until (Next_Poll);
            if Activity = Unavailable then
               Ignore_W := CuBit.Waits.Sleep_For (10);
            end if;
         end;
      end if;
   end loop;
end Main;
