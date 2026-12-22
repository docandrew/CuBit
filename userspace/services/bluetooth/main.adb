------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  bluetooth.svc: System-domain native CuBitOS Bluetooth daemon (Slice 2).
--
--  @description
--  Privilege-minimized Bluetooth daemon with zero direct filesystem, network,
--  PCI, or DMA capabilities:
--    - Realtek RTL8852BE (0BDA:4853) embedded RTBTCore v2 firmware patch +
--      config download via 0xFC20, plus generic standard USB HCI support.
--    - Secure Simple Pairing (SSP) + optional secrets.svc bt/* link-key
--      persistence (FIPS 140-3 AES-256-GCM at rest, CuBit.Secure_Zero wipe).
--    - Live A2DP Sink audio pipeline (L2CAP -> SDP -> AVDTP -> fixed-point
--      SBC encoder -> RTP over ACL, fed by mixer.svc VST_Audio_Ring sink tap).
--    - Live HID keyboard & mouse input injection via Input_Sources into
--      Desktop through devmgr.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with BT_Firmware_Blobs;
with CuBit.Bluetooth_Types;
with CuBit.Bluetooth_BLE;
with CuBit.Bluetooth_GATT;
with CuBit.Bluetooth_HFP;
with CuBit.Bluetooth_RPA;
with CuBit.Bluetooth_HCI;
with CuBit.Bluetooth_BTRTL;
with CuBit.Bluetooth_L2CAP;
with CuBit.Bluetooth_SDP;
with CuBit.Bluetooth_AVDTP_SBC;
with CuBit.Bluetooth_HID;
with CuBit.Bluetooth_Protocol;
with CuBit.USB_BT_Protocol;
with CuBit.Console_Route;
with CuBit.Control_Events;
with CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Handles.Notifications;
with CuBit.Log;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Monotonic;
with CuBit.Secrets_Protocol;
with CuBit.Secure_Zero;
with CuBit.Waits;
with Input_Sources;
with Memory_Object_ABI;
with Pointer_Pending;
with Startup;
with VST_Audio_Ring;

procedure main is
   package BT    renames CuBit.Bluetooth_Types;
   package BLE   renames CuBit.Bluetooth_BLE;
   package GATT  renames CuBit.Bluetooth_GATT;
   package HFP   renames CuBit.Bluetooth_HFP;
   package RPA   renames CuBit.Bluetooth_RPA;
   package HCI   renames CuBit.Bluetooth_HCI;
   package BTRTL renames CuBit.Bluetooth_BTRTL;
   package L2CAP renames CuBit.Bluetooth_L2CAP;
   package SDP   renames CuBit.Bluetooth_SDP;
   package AVDTP renames CuBit.Bluetooth_AVDTP_SBC;
   package HID   renames CuBit.Bluetooth_HID;
   package Proto renames CuBit.Bluetooth_Protocol;
   package UBT   renames CuBit.USB_BT_Protocol;
   package SP    renames CuBit.Secrets_Protocol;
   package H     renames CuBit.Handles;
   package HIPC  renames CuBit.Handles.IPC;
   package MO    renames CuBit.Handles.Memory_Objects;
   package Notif renames CuBit.Handles.Notifications;
   package Keyboards renames Input_Sources.Keyboards;
   package Pointers  renames Input_Sources.Relative_Pointers;

   use type BT.Octet, BT.HCI_Opcode, BT.HCI_Status, BT.Decode_Status, BT.Adapter_State,
            BT.Conn_Handle, BT.Class_Of_Device, BT.L2CAP_Signal_ID,
            BT.L2CAP_CID, BT.Profile_Kind, BT.BD_Addr,
            BT.BLE_Device_Category, BT.GATT_Handle, BT.GATT_UUID16,
            BT.AVDTP_Tx_Label, BT.SBC_Sample_Rate, BT.SBC_Bitpool,
            HCI.Realtek_Chip_Family, L2CAP.Signal_Code, L2CAP.Channel_State,
            AVDTP.AVDTP_Message_Type, AVDTP.AVDTP_Signal_ID, AVDTP.AVDTP_Media_Type,
            AVDTP.AVDTP_TSEP,
            Notif.ABI.Outcome, Memory_Object_ABI.Outcome;

   Max_Controllers  : constant := 8;
   IPC_Timeout_Ms   : constant Unsigned_64 := 2_500;
   Scan_Retry_Ms    : constant Unsigned_64 := 2_000;
   Cmd_Timeout_Ms   : constant Unsigned_64 := 3_000;

   Hex_Chars : constant String := "0123456789ABCDEF";

   function Hex8 (V : Unsigned_8) return String is
     ([1 => Hex_Chars (Natural (Shift_Right (V, 4) and 16#F#) + 1),
       2 => Hex_Chars (Natural (V and 16#F#) + 1)]);

   function Hex16 (V : Unsigned_16) return String is
     (Hex8 (Unsigned_8 (Shift_Right (V, 8) and 16#FF#))
      & Hex8 (Unsigned_8 (V and 16#FF#)));

   function U64_Img (V : Unsigned_64) return String is
      S : constant String := Unsigned_64'Image (V);
   begin
      return S (S'First + 1 .. S'Last);
   end U64_Img;

   function Format_BD_Addr (A : BT.BD_Addr) return String is
     (Hex8 (Unsigned_8 (A (5))) & ":" & Hex8 (Unsigned_8 (A (4))) & ":" &
      Hex8 (Unsigned_8 (A (3))) & ":" & Hex8 (Unsigned_8 (A (2))) & ":" &
      Hex8 (Unsigned_8 (A (1))) & ":" & Hex8 (Unsigned_8 (A (0))));

   ---------------------------------------------------------------------------
   --  Embedded Realtek RTL8852BE Firmware Overlays (Read-Only .rodata)
   ---------------------------------------------------------------------------
   RTL_FW_Data : constant BT.Octet_Array (1 .. BT_Firmware_Blobs.FW_Bytes)
     with Import, Address => BT_Firmware_Blobs.FW_Address;
   RTL_Cfg_Data : constant BT.Octet_Array (1 .. BT_Firmware_Blobs.Config_Bytes)
     with Import, Address => BT_Firmware_Blobs.Config_Address;

   ---------------------------------------------------------------------------
   --  xHCI Controller Discovery & Transport State
   ---------------------------------------------------------------------------
   type Controller_Entry is record
      Endpoint    : H.Endpoint := H.No_Endpoint;
      Wake_Linked : Boolean := False;
   end record;

   Controllers      : array (1 .. Max_Controllers) of Controller_Entry;
   Controller_Count : Natural range 0 .. Max_Controllers := 0;

   Active_Ctrl      : Natural range 0 .. Max_Controllers := 0;
   Active_Gen       : Unsigned_64 := 0;
   Active_VID       : BT.USB_Vendor_ID := BT.VID_None;
   Active_PID       : BT.USB_Product_ID := BT.PID_None;
   Active_If        : Unsigned_8 := 0;
   Active_Evt_MPS   : Unsigned_16 := 0;
   Active_ACL_In    : Unsigned_16 := 0;
   Active_ACL_Out   : Unsigned_16 := 0;

   Tx_Loan          : CuBit.Memory_Loans.Buffer;
   Rx_Loan          : CuBit.Memory_Loans.Buffer;
   Sec_Loan         : CuBit.Memory_Loans.Buffer;
   Wake_Leaf        : Notif.Waitable := Notif.No_Waitable;

   ---------------------------------------------------------------------------
   --  Controller Bring-Up & Realtek btrtl v2 Patch Download State Machine
   ---------------------------------------------------------------------------
   type Init_Stage is
     (Init_None,
      Init_Reset,
      Init_Read_Version,
      Init_RTL_ROM_Version,
      Init_RTL_Chip_Type,
      Init_RTL_Download,
      Init_Post_Patch_Reset,
      Init_Post_Patch_Version,
      Init_Read_BD_Addr,
      Init_Read_Buffer_Size,
      Init_Set_Event_Mask,
      Init_LE_Set_Event_Mask,
      Init_Write_Inquiry_Mode,
      Init_Write_SSP,
      Init_Write_CoD,
      Init_Write_Local_Name,
      Init_Write_Scan_Enable,
      Init_Complete);

   Adapter_State       : BT.Adapter_State := BT.No_Adapter;
   Adapter_Powered     : Boolean := True;
   Adapter_Flags       : Unsigned_16 := 0;
   Stage               : Init_Stage := Init_None;
   Waiting_Opcode      : BT.HCI_Opcode := BT.Op_None;
   Cmd_Deadline_Ms     : Unsigned_64 := 0;
   Init_Backoff_Min_Ms : constant Unsigned_64 := 500;
   Init_Backoff_Max_Ms : constant Unsigned_64 := 30_000;
   Init_Backoff_Ms     : Unsigned_64 := Init_Backoff_Min_Ms;
   Init_Retry_Count    : Natural := 0;
   Init_Retry_At_Ms    : Unsigned_64 := 0;

   Local_Version    : HCI.Local_Version_Info;
   Local_BD_Addr    : BT.BD_Addr := BT.Null_BD_Addr;
   Local_Buffers    : HCI.Buffer_Size_Info;
   RTL_Family       : HCI.Realtek_Chip_Family := HCI.Not_Realtek;
   RTL_ROM_Ver      : BT.Octet := 0;
   RTL_Patch        : BTRTL.Patch_Slice;
   RTL_Frag_Seq     : Natural := 0;
   RTL_Frag_Total   : Natural := 0;
   RTL_Use_Config   : Boolean := False;
   Events_Processed : Unsigned_64 := 0;

   ---------------------------------------------------------------------------
   --  USB Interrupt-IN / Bulk-IN Packet Reassemblers
   ---------------------------------------------------------------------------
   Evt_Buf : BT.Octet_Array (1 .. BT.Max_HCI_Event_Bytes) := [others => 0];
   Evt_Len : Natural range 0 .. BT.Max_HCI_Event_Bytes := 0;

   ACL_Buf : BT.Octet_Array (1 .. BT.Max_ACL_Packet_Bytes) := [others => 0];
   ACL_Len : Natural range 0 .. BT.Max_ACL_Packet_Bytes := 0;

   ---------------------------------------------------------------------------
   --  Discovered Peers, SSP Pairing Target, L2CAP, A2DP & HID State
   ---------------------------------------------------------------------------
   type GATT_Phase is
     (GATT_Idle,
      GATT_Read_Battery,
      GATT_Find_Batt_CCCD,
      GATT_Write_Batt_CCCD,
      GATT_Discover_HID,
      GATT_Find_HID_CCCD,
      GATT_Write_HID_CCCD,
      GATT_Ready);

   type Peer_Record is record
      Used           : Boolean                := False;
      Addr           : BT.BD_Addr             := BT.Null_BD_Addr;
      Addr_Type      : BT.BD_Addr_Type        := BT.Public_Address;
      CoD            : BT.Class_Of_Device     := 0;
      RSSI           : BT.RSSI_dBm            := 0;
      Flags          : Unsigned_16            := 0;
      Profile        : BT.Profile_Kind        := BT.Profile_None;
      Handle         : BT.Conn_Handle         := BT.No_Conn_Handle;
      Name           : BT.Device_Name         := BT.Empty_Device_Name;
      Last_Seen      : Unsigned_64            := 0;
      Has_Link_Key   : Boolean                := False;
      Link_Key       : BT.Link_Key_Bytes      := BT.Zero_Link_Key;
      Has_IRK        : Boolean                := False;
      IRK            : BT.IRK_Bytes           := BT.Zero_IRK;
      Want_Connect   : Boolean                := False;
      Encrypted      : Boolean                := False;
      Name_Requested : Boolean                := False;
      Is_LE_Link     : Boolean                := False;
      BLE_Category   : BT.BLE_Device_Category := BT.BLE_Cat_Generic;
      Battery        : BT.Optional_Battery    := BT.No_Battery;
      Left_Battery   : BT.Optional_Battery    := BT.No_Battery;
      Right_Battery  : BT.Optional_Battery    := BT.No_Battery;
      Case_Battery   : BT.Optional_Battery    := BT.No_Battery;
      Has_Temp       : Boolean                := False;
      Temp           : BT.Centi_Celsius       := 0;
      Has_Hum        : Boolean                := False;
      Hum            : BT.Centi_Percent       := 0;
      Has_CO2        : Boolean                := False;
      CO2            : BT.CO2_PPM             := 0;
      Has_Pressure   : Boolean                := False;
      Pressure       : BT.Deci_Hectopascals   := 0;
      Air_Quality    : BT.Air_Quality_Level   := BT.AQ_Unknown;
      Age_Seconds    : BT.Sensor_Age_Seconds  := 0;
      Has_Mfg_Data   : Boolean                := False;
      Mfg_Company    : Unsigned_16            := 0;
      Mfg_Len        : BT.Mfg_Data_Length     := 0;
      Mfg_Data       : BT.Mfg_Data_Array      := [others => 0];
      GATT_Step      : GATT_Phase             := GATT_Idle;
      Batt_Handle    : BT.GATT_Handle         := BT.No_GATT_Handle;
      HID_Kbd_Handle : BT.GATT_Handle         := BT.No_GATT_Handle;
      HID_Mse_Handle : BT.GATT_Handle         := BT.No_GATT_Handle;
      HID_Rep_Handle : BT.GATT_Handle         := BT.No_GATT_Handle;
      HID_Scan_Next  : BT.GATT_Handle         := BT.No_GATT_Handle;
   end record;

   Peers            : array (Proto.Device_Index) of Peer_Record;
   Pairing_Target   : BT.BD_Addr := BT.Null_BD_Addr;
   L2CAP_Channels   : L2CAP.Channel_Table := L2CAP.Empty_Table;
   Next_Sig_ID      : BT.L2CAP_Signal_ID := 1;
   Next_AVDTP_Label : BT.AVDTP_Tx_Label := 1;

   --  HFP (RFCOMM) battery & Apple accessory state (runs alongside A2DP)
   type HFP_Phase is
     (HFP_Idle,
      HFP_SDP_Wait,
      HFP_L2CAP_Wait,
      HFP_Mux_Wait,
      HFP_PN_Wait,
      HFP_DLC_Wait,
      HFP_Ready);

   HFP_Curr       : HFP_Phase                := HFP_Idle;
   HFP_Handle     : BT.Conn_Handle           := BT.No_Conn_Handle;
   HFP_Local_CID  : BT.L2CAP_CID             := BT.CID_Null;
   HFP_Remote_CID : BT.L2CAP_CID             := BT.CID_Null;
   HFP_Channel    : BT.RFCOMM_Channel_Number := BT.No_RFCOMM_Channel;
   HFP_DLCI       : BT.RFCOMM_DLCI           := BT.DLCI_Control;
   HFP_Initiator  : Boolean                  := True;

   --  A2DP Sink audio pipeline & mixer.svc sink ring
   type A2DP_Phase is
     (A2DP_Idle,
      A2DP_SDP_Wait,
      A2DP_AVDTP_Sig_Wait,
      A2DP_Discovering,
      A2DP_Getting_Caps,
      A2DP_Configuring,
      A2DP_Opening,
      A2DP_Media_Wait,
      A2DP_Starting,
      A2DP_Streaming);

   A2DP_Curr         : A2DP_Phase := A2DP_Idle;
   A2DP_Handle       : BT.Conn_Handle := BT.No_Conn_Handle;
   A2DP_Sink_Addr    : BT.BD_Addr := BT.Null_BD_Addr;
   A2DP_Sig_Local    : BT.L2CAP_CID := BT.CID_Null;
   A2DP_Sig_Remote   : BT.L2CAP_CID := BT.CID_Null;
   A2DP_Media_Local  : BT.L2CAP_CID := BT.CID_Null;
   A2DP_Media_Remote : BT.L2CAP_CID := BT.CID_Null;
   A2DP_SEID         : BT.AVDTP_SEID := 1;
   A2DP_Cfg          : AVDTP.SBC_Config := AVDTP.Default_SBC_48k_Config;
   A2DP_Bitpool      : BT.SBC_Bitpool := 53;
   A2DP_RTP_Seq      : Unsigned_16 := 0;
   A2DP_RTP_TS       : Unsigned_32 := 0;
   A2DP_Frames_Sent  : Unsigned_64 := 0;

   BT_Audio_Mem      : MO.Memory := MO.No_Memory;
   BT_Audio_Addr     : System.Address := System.Null_Address;
   BT_Audio_Cons     : VST_Audio_Ring.Block_Rings.Consumer :=
     VST_Audio_Ring.Block_Rings.New_Consumer;
   BT_Mixer_Attached : Boolean := False;

   --  HID Keyboard & Mouse input injection sources (into Desktop via devmgr)
   Kbd_Source        : Keyboards.Source;
   Mouse_Source      : Pointers.Source;
   HID_Kbd_Tracker   : HID.Keyboard_Tracker;
   HID_Kbd_Reports   : Unsigned_64 := 0;
   HID_Mouse_Reports : Unsigned_64 := 0;
   HID_Connected     : Unsigned_64 := 0;

   function A2DP_State_Code return Unsigned_64 is
     (case A2DP_Curr is
        when A2DP_Idle | A2DP_SDP_Wait | A2DP_AVDTP_Sig_Wait => 0,
        when A2DP_Discovering | A2DP_Getting_Caps            => 1,
        when A2DP_Configuring                                => 2,
        when A2DP_Opening | A2DP_Media_Wait | A2DP_Starting  => 3,
        when A2DP_Streaming                                  => 4);

   function Next_Signal_ID return BT.L2CAP_Signal_ID is
      R : constant BT.L2CAP_Signal_ID := Next_Sig_ID;
   begin
      Next_Sig_ID := (if Next_Sig_ID = BT.L2CAP_Signal_ID'Last then 1 else Next_Sig_ID + 1);
      return R;
   end Next_Signal_ID;

   function Next_Tx_Label return BT.AVDTP_Tx_Label is
      R : constant BT.AVDTP_Tx_Label := Next_AVDTP_Label;
   begin
      Next_AVDTP_Label :=
        (if Next_AVDTP_Label = BT.AVDTP_Tx_Label'Last then 1 else Next_AVDTP_Label + 1);
      return R;
   end Next_Tx_Label;

   function Discovered_Count return Natural is
      N : Natural := 0;
   begin
      for I in Proto.Device_Index loop
         if Peers (I).Used then
            N := N + 1;
         end if;
      end loop;
      return N;
   end Discovered_Count;

   function Connected_Count return Natural is
      N : Natural := 0;
   begin
      for I in Proto.Device_Index loop
         if Peers (I).Used and then (Peers (I).Flags and Proto.Device_Flag_Connected) /= 0 then
            N := N + 1;
         end if;
      end loop;
      return N;
   end Connected_Count;

   function Find_Peer (Addr : BT.BD_Addr) return Natural is
   begin
      for I in Proto.Device_Index loop
         if Peers (I).Used and then Peers (I).Addr = Addr then
            return I;
         end if;
      end loop;
      return 0;
   end Find_Peer;

   function Find_Peer_By_Handle (Handle : BT.Conn_Handle) return Natural is
   begin
      for I in Proto.Device_Index loop
         if Peers (I).Used and then Peers (I).Handle = Handle then
            return I;
         end if;
      end loop;
      return 0;
   end Find_Peer_By_Handle;

   function Infer_Profile_From_CoD (CoD : BT.Class_Of_Device) return BT.Profile_Kind is
      Major : constant Unsigned_32 := Shift_Right (Unsigned_32 (CoD), 8) and 16#1F#;
      Minor : constant Unsigned_32 := Shift_Right (Unsigned_32 (CoD), 2) and 16#3F#;
   begin
      if Major = 16#04# then
         return BT.Profile_A2DP_Sink;
      elsif Major = 16#05# then
         if (Minor and 16#30#) = 16#30# then
            return BT.Profile_HID_Combo;
         elsif (Minor and 16#10#) /= 0 then
            return BT.Profile_HID_Keyboard;
         elsif (Minor and 16#20#) /= 0 then
            return BT.Profile_HID_Mouse;
         end if;
      end if;
      return BT.Profile_None;
   end Infer_Profile_From_CoD;

   procedure Upsert_Peer (P : HCI.Discovered_Peer) is
      Slot : Natural := Find_Peer (P.Addr);
      Now  : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Has_Rich_BLE : constant Boolean :=
        P.BLE.Battery.Known
        or else P.BLE.Has_HID_Service
        or else P.BLE.Has_Audio_Service
        or else P.BLE.Is_Sensor
        or else P.BLE.Is_Tracker
        or else P.BLE.Category /= BT.BLE_Cat_Generic;
      Incoming_Unnamed_BLE : constant Boolean :=
        P.Is_BLE and then P.Name.Length = 0 and then not Has_Rich_BLE;
      Matched_Via_RPA : Boolean := False;
   begin
      if BT.Is_Zero (P.Addr) then
         return;
      end if;

      --  1. Cryptographic IRK RPA resolution (Core Spec Vol 3 Part H §2.2.2):
      --     if a rotating BLE RPA matches a paired peer's 128-bit IRK, merge
      --     its battery/telemetry directly onto that peer without creating a
      --     duplicate unnamed RPA row.
      if P.Is_BLE and then Slot = 0 and then RPA.Is_RPA (P.Addr) then
         for I in Proto.Device_Index loop
            if Peers (I).Used and then Peers (I).Has_IRK
              and then RPA.Resolve_RPA (Peers (I).IRK, P.Addr)
            then
               Slot := I;
               Matched_Via_RPA := True;
               exit;
            end if;
         end loop;
      end if;

      --  2. Apple Continuity L/R/Case battery correlation for a uniquely
      --     connected Classic Audio headset (e.g. AirPods / Beats paired over
      --     BR/EDR where Apple Continuity broadcasts earbud/case % on an RPA).
      if P.Is_BLE and then not Matched_Via_RPA
        and then P.BLE.Has_Audio_Service
        and then (P.BLE.Left_Battery.Known or else P.BLE.Right_Battery.Known
                  or else P.BLE.Case_Battery.Known)
        and then P.Has_RSSI and then Integer (P.RSSI) >= -68
      then
         declare
            Audio_Count : Natural := 0;
            Audio_Idx   : Natural := 0;
         begin
            for I in Proto.Device_Index loop
               if Peers (I).Used
                 and then (Peers (I).Flags and Proto.Device_Flag_Connected) /= 0
                 and then (Peers (I).Flags and Proto.Device_Flag_A2DP_Sink) /= 0
                 and then not Peers (I).Has_IRK
               then
                  Audio_Count := Audio_Count + 1;
                  Audio_Idx := I;
               end if;
            end loop;
            if Audio_Count = 1 then
               if P.BLE.Left_Battery.Known then
                  Peers (Audio_Idx).Left_Battery := P.BLE.Left_Battery;
               end if;
               if P.BLE.Right_Battery.Known then
                  Peers (Audio_Idx).Right_Battery := P.BLE.Right_Battery;
               end if;
               if P.BLE.Case_Battery.Known then
                  Peers (Audio_Idx).Case_Battery := P.BLE.Case_Battery;
               end if;
               if P.BLE.Battery.Known then
                  Peers (Audio_Idx).Battery := P.BLE.Battery;
                  Peers (Audio_Idx).Flags :=
                    Peers (Audio_Idx).Flags or Proto.Device_Flag_Has_Battery;
               end if;
               Peers (Audio_Idx).Last_Seen := Now;
               return;
            end if;
         end;
      end if;
      if Slot = 0 then
         for I in Proto.Device_Index loop
            if not Peers (I).Used then
               Slot := I;
               exit;
            end if;
         end loop;
      end if;
      if Slot = 0 then
         --  Priority eviction: always evict unnamed BLE beacons before named
         --  or Classic devices, and NEVER let unnamed BLE spam evict a named
         --  or Classic Audio/HID device.
         declare
            Oldest_Time : Unsigned_64 := Unsigned_64'Last;
         begin
            for I in Proto.Device_Index loop
               if (Peers (I).Flags and Proto.Device_Flag_Connected) = 0
                 and then (Peers (I).Flags and Proto.Device_Flag_Paired) = 0
                 and then (Peers (I).Flags and Proto.Device_Flag_BLE) /= 0
                 and then Peers (I).Name.Length = 0
                 and then Peers (I).Last_Seen < Oldest_Time
               then
                  Oldest_Time := Peers (I).Last_Seen;
                  Slot := I;
               end if;
            end loop;
            if Slot = 0 and then not Incoming_Unnamed_BLE then
               Oldest_Time := Unsigned_64'Last;
               for I in Proto.Device_Index loop
                  if (Peers (I).Flags and Proto.Device_Flag_Connected) = 0
                    and then (Peers (I).Flags and Proto.Device_Flag_Paired) = 0
                    and then Peers (I).Last_Seen < Oldest_Time
                  then
                     Oldest_Time := Peers (I).Last_Seen;
                     Slot := I;
                  end if;
               end loop;
            end if;
         end;
         if Slot /= 0 then
            BT.Clear_Link_Key (Peers (Slot).Link_Key);
            Peers (Slot) := (others => <>);
         end if;
      end if;
      if Slot = 0 then
         return;
      end if;

      declare
         Rec : Peer_Record renames Peers (Slot);
      begin
            if not Rec.Used and then not P.Is_BLE then
               CuBit.Log.Info
                 ("bluetooth: classic peer " & Format_BD_Addr (P.Addr) &
                  " cod=0x" & Hex16 (Unsigned_16 (Unsigned_32 (P.CoD) and 16#FFFF#)) &
                  (if P.Name.Length > 0
                   then " name=" & P.Name.Text (1 .. P.Name.Length)
                   else ""));
            end if;
            if not Rec.Used then
               Rec.Used := True;
            Rec.Addr := P.Addr;
            Rec.Addr_Type := P.Addr_Type;
            Rec.Handle := BT.No_Conn_Handle;
         end if;
         if P.CoD /= 0 then
            Rec.CoD := P.CoD;
            Rec.Profile := Infer_Profile_From_CoD (P.CoD);
            if Rec.Profile = BT.Profile_A2DP_Sink then
               Rec.Flags := Rec.Flags or Proto.Device_Flag_A2DP_Sink;
            elsif Rec.Profile in BT.Profile_HID_Keyboard | BT.Profile_HID_Mouse | BT.Profile_HID_Combo then
               Rec.Flags := Rec.Flags or Proto.Device_Flag_HID;
            end if;
         end if;
         if P.Is_BLE then
            if Rec.CoD = 0 and then not Matched_Via_RPA then
               Rec.Flags := Rec.Flags or Proto.Device_Flag_BLE;
            end if;
            if P.BLE.Category /= BT.BLE_Cat_Generic then
               Rec.BLE_Category := P.BLE.Category;
            end if;
            if P.BLE.Has_HID_Service then
               Rec.Flags := Rec.Flags or Proto.Device_Flag_HID;
               if Rec.Profile = BT.Profile_None then
                  Rec.Profile := BT.Profile_LE_HOGP;
               end if;
            end if;
            if P.BLE.Has_Audio_Service then
               Rec.Flags := Rec.Flags or Proto.Device_Flag_A2DP_Sink;
            end if;
            if P.BLE.Is_Sensor then
               Rec.Flags := Rec.Flags or Proto.Device_Flag_Sensor;
            end if;
            if P.BLE.Is_Tracker then
               Rec.Flags := Rec.Flags or Proto.Device_Flag_Tracker;
            end if;
            if P.BLE.Category = BT.BLE_Cat_Watch then
               Rec.Flags := Rec.Flags or Proto.Device_Flag_Watch;
            end if;
            if P.BLE.Battery.Known then
               Rec.Battery := P.BLE.Battery;
               Rec.Flags := Rec.Flags or Proto.Device_Flag_Has_Battery;
            end if;
            if P.BLE.Left_Battery.Known then
               Rec.Left_Battery := P.BLE.Left_Battery;
            end if;
            if P.BLE.Right_Battery.Known then
               Rec.Right_Battery := P.BLE.Right_Battery;
            end if;
            if P.BLE.Case_Battery.Known then
               Rec.Case_Battery := P.BLE.Case_Battery;
            end if;
            if P.BLE.Has_Temperature then
               Rec.Has_Temp := True;
               Rec.Temp := P.BLE.Temperature;
            end if;
            if P.BLE.Has_Humidity then
               Rec.Has_Hum := True;
               Rec.Hum := P.BLE.Humidity;
            end if;
            if P.BLE.Has_CO2 then
               Rec.Has_CO2 := True;
               Rec.CO2 := P.BLE.CO2;
            end if;
            if P.BLE.Has_Pressure then
               Rec.Has_Pressure := True;
               Rec.Pressure := P.BLE.Pressure;
            end if;
            if BT."/=" (P.BLE.Air_Quality, BT.AQ_Unknown) then
               Rec.Air_Quality := P.BLE.Air_Quality;
            end if;
            if BT.">" (P.BLE.Age_Seconds, 0) then
               Rec.Age_Seconds := P.BLE.Age_Seconds;
            end if;
            if P.BLE.Has_Mfg_Data then
               Rec.Has_Mfg_Data := True;
               Rec.Mfg_Company := P.BLE.Mfg_Company;
               Rec.Mfg_Len := P.BLE.Mfg_Len;
               Rec.Mfg_Data := P.BLE.Mfg_Data;
            end if;
         else
            --  Classic BR/EDR discovery overrides any earlier BLE-only tag on
            --  a dual-mode device (headphones, keyboards, mice).
            Rec.Flags := Rec.Flags and (not Proto.Device_Flag_BLE);
            Rec.Addr_Type := BT.Public_Address;
         end if;
         if P.Has_RSSI then
            Rec.RSSI := P.RSSI;
         end if;
         if P.Name.Length > 0 then
            Rec.Name := P.Name;
         end if;
         Rec.Last_Seen := Now;
      end;
   end Upsert_Peer;

   ---------------------------------------------------------------------------
   --  Optional secrets.svc bt/* Link-Key Persistence (FIPS 140-3 AES-256-GCM)
   --  Never logs key bytes; always scrubs loaned IPC pages with Secure_Zero.
   ---------------------------------------------------------------------------
   procedure Secrets_Store_Link_Key (Addr : BT.BD_Addr; Key : BT.Link_Key_Bytes) is
      Name_Str : constant HCI.Secret_Name_String := HCI.Format_Secret_Name (Addr);
      Val_Hex  : HCI.Link_Key_Hex_String := HCI.Encode_Link_Key_Hex (Key);
      Msg      : Message := NULL_MESSAGE;
      Tag      : MessageTag;
      pragma Unreferenced (Tag);
   begin
      if not Startup.Secrets.Present or else not CuBit.Memory_Loans.Ready (Sec_Loan) then
         CuBit.Secure_Zero.Wipe_String (Val_Hex);
         return;
      end if;
      CuBit.Secure_Zero.Wipe_Span (Sec_Loan.Base, 4_096);
      declare
         Page : String (1 .. 4_096) with Import, Address => Sec_Loan.Base;
      begin
         Page (1 .. Name_Str'Length) := Name_Str;
         Page (Name_Str'Length + 1 .. Name_Str'Length + Val_Hex'Length) := Val_Hex;
      end;
      Msg.tag := (label => SP.Store_Operation, length => 4, protocol => 0, ipc => <>, reserved => 0);
      Msg.words :=
        [0 => SP.Tier_System,
         1 => 0,
         2 => Unsigned_64 (Name_Str'Length),
         3 => Unsigned_64 (Val_Hex'Length)];
      Tag := CuBit.Memory_Loans.Call_Lending
        (Startup.Secrets.Value, Msg, Sec_Loan, Writable => False,
         Deadline => Deadline_After (1_500));
      CuBit.Secure_Zero.Wipe_Span (Sec_Loan.Base, 4_096);
      CuBit.Secure_Zero.Wipe_String (Val_Hex);
   end Secrets_Store_Link_Key;

   procedure Secrets_Load_Link_Key
     (Addr  : BT.BD_Addr;
      Key   : out BT.Link_Key_Bytes;
      Found : out Boolean)
   is
      Name_Str : constant HCI.Secret_Name_String := HCI.Format_Secret_Name (Addr);
      Msg      : Message := NULL_MESSAGE;
      Tag      : MessageTag;
   begin
      Key := BT.Zero_Link_Key;
      Found := False;
      if not Startup.Secrets.Present or else not CuBit.Memory_Loans.Ready (Sec_Loan) then
         return;
      end if;
      CuBit.Secure_Zero.Wipe_Span (Sec_Loan.Base, 4_096);
      declare
         Page : String (1 .. 4_096) with Import, Address => Sec_Loan.Base;
      begin
         Page (1 .. Name_Str'Length) := Name_Str;
      end;
      Msg.tag := (label => SP.Use_Operation, length => 3, protocol => 0, ipc => <>, reserved => 0);
      Msg.words := [0 => SP.Tier_System, 1 => 0, 2 => Unsigned_64 (Name_Str'Length), 3 => 0];
      Tag := CuBit.Memory_Loans.Call_Lending
        (Startup.Secrets.Value, Msg, Sec_Loan, Writable => True,
         Deadline => Deadline_After (1_500));
      if Tag.label = SP.Reply_OK and then Msg.words (0) = 32 then
         declare
            Page : String (1 .. 32) with Import, Address => Sec_Loan.Base;
            St   : BT.Decode_Status;
         begin
            HCI.Decode_Link_Key_Hex (Page, Key, St);
            Found := (St = BT.OK);
         end;
      end if;
      CuBit.Secure_Zero.Wipe_Span (Sec_Loan.Base, 4_096);
   end Secrets_Load_Link_Key;

   procedure Secrets_Store_IRK (Addr : BT.BD_Addr; Key : BT.IRK_Bytes) is
      Name_Str : constant RPA.IRK_Secret_Name := RPA.Format_IRK_Secret_Name (Addr);
      Val_Hex  : RPA.IRK_Hex_String := RPA.Encode_IRK_Hex (Key);
      Msg      : Message := NULL_MESSAGE;
      Tag      : MessageTag;
      pragma Unreferenced (Tag);
   begin
      if not Startup.Secrets.Present or else not CuBit.Memory_Loans.Ready (Sec_Loan) then
         CuBit.Secure_Zero.Wipe_String (Val_Hex);
         return;
      end if;
      CuBit.Secure_Zero.Wipe_Span (Sec_Loan.Base, 4_096);
      declare
         Page : String (1 .. 4_096) with Import, Address => Sec_Loan.Base;
      begin
         Page (1 .. Name_Str'Length) := Name_Str;
         Page (Name_Str'Length + 1 .. Name_Str'Length + Val_Hex'Length) := Val_Hex;
      end;
      Msg.tag := (label => SP.Store_Operation, length => 4, protocol => 0, ipc => <>, reserved => 0);
      Msg.words :=
        [0 => SP.Tier_System,
         1 => 0,
         2 => Unsigned_64 (Name_Str'Length),
         3 => Unsigned_64 (Val_Hex'Length)];
      Tag := CuBit.Memory_Loans.Call_Lending
        (Startup.Secrets.Value, Msg, Sec_Loan, Writable => False,
         Deadline => Deadline_After (1_500));
      CuBit.Secure_Zero.Wipe_Span (Sec_Loan.Base, 4_096);
      CuBit.Secure_Zero.Wipe_String (Val_Hex);
   end Secrets_Store_IRK;

   procedure Secrets_Load_IRK
     (Addr  : BT.BD_Addr;
      Key   : out BT.IRK_Bytes;
      Found : out Boolean)
   is
      Name_Str : constant RPA.IRK_Secret_Name := RPA.Format_IRK_Secret_Name (Addr);
      Msg      : Message := NULL_MESSAGE;
      Tag      : MessageTag;
   begin
      Key := BT.Zero_IRK;
      Found := False;
      if not Startup.Secrets.Present or else not CuBit.Memory_Loans.Ready (Sec_Loan) then
         return;
      end if;
      CuBit.Secure_Zero.Wipe_Span (Sec_Loan.Base, 4_096);
      declare
         Page : String (1 .. 4_096) with Import, Address => Sec_Loan.Base;
      begin
         Page (1 .. Name_Str'Length) := Name_Str;
      end;
      Msg.tag := (label => SP.Use_Operation, length => 3, protocol => 0, ipc => <>, reserved => 0);
      Msg.words := [0 => SP.Tier_System, 1 => 0, 2 => Unsigned_64 (Name_Str'Length), 3 => 0];
      Tag := CuBit.Memory_Loans.Call_Lending
        (Startup.Secrets.Value, Msg, Sec_Loan, Writable => True,
         Deadline => Deadline_After (1_500));
      if Tag.label = SP.Reply_OK and then Msg.words (0) = 32 then
         declare
            Page : String (1 .. 32) with Import, Address => Sec_Loan.Base;
            St   : BT.Decode_Status;
         begin
            RPA.Decode_IRK_Hex (Page, Key, St);
            Found := (St = BT.OK);
         end;
      end if;
      CuBit.Secure_Zero.Wipe_Span (Sec_Loan.Base, 4_096);
   end Secrets_Load_IRK;

   procedure Secrets_Forget_Link_Key (Addr : BT.BD_Addr) is
      Name_Str : constant HCI.Secret_Name_String := HCI.Format_Secret_Name (Addr);
      Msg      : Message := NULL_MESSAGE;
      Tag      : MessageTag;
      pragma Unreferenced (Tag);
   begin
      if not Startup.Secrets.Present or else not CuBit.Memory_Loans.Ready (Sec_Loan) then
         return;
      end if;
      CuBit.Secure_Zero.Wipe_Span (Sec_Loan.Base, 4_096);
      declare
         Page : String (1 .. 4_096) with Import, Address => Sec_Loan.Base;
      begin
         Page (1 .. Name_Str'Length) := Name_Str;
      end;
      Msg.tag := (label => SP.Forget_Operation, length => 3, protocol => 0, ipc => <>, reserved => 0);
      Msg.words := [0 => SP.Tier_System, 1 => 0, 2 => Unsigned_64 (Name_Str'Length), 3 => 0];
      Tag := CuBit.Memory_Loans.Call_Lending
        (Startup.Secrets.Value, Msg, Sec_Loan, Writable => False,
         Deadline => Deadline_After (1_500));
      CuBit.Secure_Zero.Wipe_Span (Sec_Loan.Base, 4_096);
   end Secrets_Forget_Link_Key;

   ---------------------------------------------------------------------------
   --  mixer.svc A2DP Audio Output Sink Attachment
   ---------------------------------------------------------------------------
   procedure Attach_Mixer_BT_Sink is
      Waker    : Notif.Waker := Notif.No_Waker;
      Msg      : Message := NULL_MESSAGE;
      Res      : HIPC.Call_Result;
      Ignore_B : Boolean;
      pragma Unreferenced (Ignore_B);
   begin
      if BT_Mixer_Attached or else not Startup.Mixer.Present
        or else not MO.Valid (BT_Audio_Mem)
        or else System."=" (BT_Audio_Addr, System.Null_Address)
      then
         return;
      end if;
      declare
         Ring_View : VST_Audio_Ring.Shared_Ring with Import, Address => BT_Audio_Addr;
      begin
         VST_Audio_Ring.Initialize_Header (Ring_View.Header, 1);
         BT_Audio_Cons := VST_Audio_Ring.Block_Rings.New_Consumer;
      end;
      if Notif.Valid (Wake_Leaf) then
         declare
            Ignore_O : Notif.ABI.Outcome;
            pragma Unreferenced (Ignore_O);
         begin
            Ignore_O := Notif.Mint_Waker (Wake_Leaf, Badge => 2, Grant => False, Result => Waker);
         end;
      end if;
      Msg.tag := (label => Proto.Op_Mixer_Attach_BT_Sink, length => 1,
                  protocol => 0, ipc => <>, reserved => 0);
      Msg.words (0) := 1;  --  Exclusive: route mixed PCM to BT headphones
      if Notif.Valid (Waker) then
         Res := HIPC.Call_With
           (Target   => Startup.Mixer.Value,
            Msg      => Msg,
            Deadline => Deadline_After (IPC_Timeout_Ms),
            Handles  =>
              [1 => HIPC.Copied (MO.Copy (BT_Audio_Mem, H.Read_Write)),
               2 => HIPC.Moved (Waker)],
            Capacity => 0);
         if not Res.Sent_Taken then
            Ignore_B := Notif.Close (Waker);
         end if;
      else
         Res := HIPC.Call_With
           (Target   => Startup.Mixer.Value,
            Msg      => Msg,
            Deadline => Deadline_After (IPC_Timeout_Ms),
            Handles  => [1 => HIPC.Copied (MO.Copy (BT_Audio_Mem, H.Read_Write))],
            Capacity => 0);
      end if;
      if Res.Answered and then Msg.tag.label = Proto.Reply_OK then
         BT_Mixer_Attached := True;
         CuBit.Log.Info ("bluetooth: attached A2DP sink ring to mixer.svc");
      end if;
   end Attach_Mixer_BT_Sink;

   procedure Detach_Mixer_BT_Sink is
      Msg : Message := NULL_MESSAGE;
      Tag : MessageTag;
      pragma Unreferenced (Tag);
   begin
      if not BT_Mixer_Attached then
         return;
      end if;
      BT_Mixer_Attached := False;
      if Startup.Mixer.Present then
         Msg.tag := (label => Proto.Op_Mixer_Detach_BT_Sink, length => 0,
                     protocol => 0, ipc => <>, reserved => 0);
         Tag := capCall (Startup.Mixer.Value, Msg, Deadline_After (1_000));
      end if;
      CuBit.Log.Info ("bluetooth: detached A2DP sink ring from mixer.svc");
   end Detach_Mixer_BT_Sink;

   procedure Reset_A2DP is
   begin
      Detach_Mixer_BT_Sink;
      A2DP_Curr := A2DP_Idle;
      A2DP_Handle := BT.No_Conn_Handle;
      A2DP_Sink_Addr := BT.Null_BD_Addr;
      A2DP_Sig_Local := BT.CID_Null;
      A2DP_Sig_Remote := BT.CID_Null;
      A2DP_Media_Local := BT.CID_Null;
      A2DP_Media_Remote := BT.CID_Null;
      HFP_Curr := HFP_Idle;
      HFP_Handle := BT.No_Conn_Handle;
      HFP_Local_CID := BT.CID_Null;
      HFP_Remote_CID := BT.CID_Null;
      HFP_Channel := BT.No_RFCOMM_Channel;
      HFP_DLCI := BT.DLCI_Control;
   end Reset_A2DP;

   ---------------------------------------------------------------------------
   --  HID Keyboard -> CuBit Set-1 Scan Code Injection (via Input_Sources)
   ---------------------------------------------------------------------------
   procedure Inject_HID_Key (Usage : HID.HID_Key_Usage; Released : Boolean) is
      PS2_RELEASED      : constant Unsigned_8 := 16#80#;
      PS2_EXTENDED      : constant Unsigned_8 := 16#E0#;
      PS2_EXTENDED_FLAG : constant Unsigned_16 := 16#100#;
      Codes : constant array (Unsigned_8) of Unsigned_16 :=
        [4 => 30, 5 => 48, 6 => 46, 7 => 32, 8 => 18, 9 => 33, 10 => 34,
         11 => 35, 12 => 23, 13 => 36, 14 => 37, 15 => 38, 16 => 50, 17 => 49,
         18 => 24, 19 => 25, 20 => 16, 21 => 19, 22 => 31, 23 => 20, 24 => 22,
         25 => 47, 26 => 17, 27 => 45, 28 => 21, 29 => 44,
         30 => 2, 31 => 3, 32 => 4, 33 => 5, 34 => 6, 35 => 7, 36 => 8,
         37 => 9, 38 => 10, 39 => 11, 40 => 28, 41 => 1, 42 => 14, 43 => 15,
         44 => 57, 45 => 12, 46 => 13, 47 => 26, 48 => 27, 49 => 43,
         51 => 39, 52 => 40, 53 => 41, 54 => 51, 55 => 52, 56 => 53, 57 => 58,
         58 => 59, 59 => 60, 60 => 61, 61 => 62, 62 => 63, 63 => 64,
         64 => 65, 65 => 66, 66 => 67, 67 => 68, 68 => 87, 69 => 88,
         73 => 16#152#, 74 => 16#147#, 75 => 16#149#, 76 => 16#153#,
         77 => 16#14F#, 78 => 16#151#, 79 => 16#14D#, 80 => 16#14B#,
         81 => 16#150#, 82 => 16#148#,
         224 => 29, 225 => 42, 226 => 56, 227 => 16#15B#,
         228 => 16#11D#, 229 => 54, 230 => 16#138#, 231 => 16#15C#, others => 0];
      Code  : constant Unsigned_16 := Codes (Unsigned_8 (Usage));
      Stamp : constant Unsigned_64 := CuBit.Monotonic.Microseconds;
   begin
      if Code = 0 then
         return;
      end if;
      if Code >= PS2_EXTENDED_FLAG then
         Keyboards.Publish (Kbd_Source, PS2_EXTENDED, Stamp);
      end if;
      Keyboards.Publish
        (Kbd_Source,
         Unsigned_8 (Code and 16#FF#) or (if Released then PS2_RELEASED else 0),
         Stamp);
   end Inject_HID_Key;

   ---------------------------------------------------------------------------
   --  xHCI Transport Calls (CuBit.USB_BT_Protocol)
   ---------------------------------------------------------------------------
   procedure Discover_XHCI_Controllers is
      Total : Unsigned_64 := 0;
   begin
      if not Startup.Devmgr.Present then
         return;
      end if;
      while Controller_Count < Max_Controllers loop
         declare
            Msg : Message := NULL_MESSAGE;
            Res : HIPC.Call_Result;
            Acc : HIPC.Accepted_Endpoint;
         begin
            Msg.tag := (label => UBT.Op_Devmgr_Get_USB_BT, length => 1,
                        protocol => 0, ipc => <>, reserved => 0);
            Msg.words (0) := Unsigned_64 (Controller_Count);
            Res := HIPC.Call_With
              (Target   => Startup.Devmgr.Value,
               Msg      => Msg,
               Deadline => Deadline_After (IPC_Timeout_Ms),
               Handles  => [],
               Capacity => 1);
            exit when not Res.Answered or else Msg.tag.label /= UBT.Reply_OK;
            Total := Msg.words (0);
            exit when Msg.words (1) = 0 or else Res.Received.Count = 0;
            Acc := HIPC.Accept_Endpoint (HIPC.Carried_At (Res.Received, 1));
            exit when not Acc.OK;
            Controller_Count := Controller_Count + 1;
            Controllers (Controller_Count) := (Endpoint => Acc.Value, Wake_Linked => False);
            exit when Unsigned_64 (Controller_Count) >= Total;
         end;
      end loop;
   end Discover_XHCI_Controllers;

   procedure Attach_Wake_To (Idx : Positive) is
      Waker    : Notif.Waker := Notif.No_Waker;
      Msg      : Message := NULL_MESSAGE;
      Res      : HIPC.Call_Result;
      Ignore_B : Boolean;
      pragma Unreferenced (Ignore_B);
   begin
      if Controllers (Idx).Wake_Linked or else not Notif.Valid (Wake_Leaf) then
         return;
      end if;
      if Notif.Mint_Waker (Wake_Leaf, Badge => 1, Grant => False, Result => Waker) /= Notif.ABI.Ok then
         return;
      end if;
      Msg.tag := (label => UBT.Op_BT_Attach_Wake, length => 0,
                  protocol => 0, ipc => <>, reserved => 0);
      Res := HIPC.Call_With
        (Target   => Controllers (Idx).Endpoint,
         Msg      => Msg,
         Deadline => Deadline_After (IPC_Timeout_Ms),
         Handles  => [1 => HIPC.Moved (Waker)],
         Capacity => 0);
      if not Res.Sent_Taken then
         Ignore_B := Notif.Close (Waker);
      end if;
      if Res.Answered and then Msg.tag.label = UBT.Reply_OK then
         Controllers (Idx).Wake_Linked := True;
      end if;
   end Attach_Wake_To;

   function Send_HCI_Command (Pkt : HCI.HCI_Command_Packet) return Boolean is
      Msg   : Message := NULL_MESSAGE;
      Reply : Message := NULL_MESSAGE;
      OK    : Boolean := False;
   begin
      if Active_Ctrl = 0 or else Pkt.Length < UBT.Min_HCI_Command_Bytes
        or else not CuBit.Memory_Loans.Ready (Tx_Loan)
      then
         return False;
      end if;
      declare
         Buf : array (1 .. Pkt.Length) of Unsigned_8 with Import, Address => Tx_Loan.Base;
      begin
         for I in 1 .. Pkt.Length loop
            Buf (I) := Unsigned_8 (Pkt.Data (I));
         end loop;
      end;
      Msg.tag := (label => UBT.Op_BT_Send_Command, length => 1,
                  protocol => 0, ipc => <>, reserved => 0);
      Msg.words (0) := Unsigned_64 (Pkt.Length);
      CuBit.Memory_Loans.Call_Lending
        (Controllers (Active_Ctrl).Endpoint, Tx_Loan, Writable => False,
         Request => Msg, Reply => Reply, OK => OK,
         Deadline => Deadline_After (IPC_Timeout_Ms));
      CuBit.Secure_Zero.Wipe_Span (Tx_Loan.Base, Pkt.Length);
      return OK and then Reply.tag.label = UBT.Reply_OK;
   end Send_HCI_Command;

   function Send_ACL_Packet (Data : BT.Octet_Array) return Boolean is
      Msg   : Message := NULL_MESSAGE;
      Reply : Message := NULL_MESSAGE;
      OK    : Boolean := False;
   begin
      if Active_Ctrl = 0 or else Data'Length < UBT.Min_ACL_Packet_Bytes
        or else Data'Length > BT.Max_ACL_Packet_Bytes
        or else not CuBit.Memory_Loans.Ready (Tx_Loan)
      then
         return False;
      end if;
      declare
         Buf : array (1 .. Data'Length) of Unsigned_8 with Import, Address => Tx_Loan.Base;
      begin
         for I in 1 .. Data'Length loop
            Buf (I) := Unsigned_8 (Data (Data'First + I - 1));
         end loop;
      end;
      Msg.tag := (label => UBT.Op_BT_Send_ACL, length => 1,
                  protocol => 0, ipc => <>, reserved => 0);
      Msg.words (0) := Unsigned_64 (Data'Length);
      CuBit.Memory_Loans.Call_Lending
        (Controllers (Active_Ctrl).Endpoint, Tx_Loan, Writable => False,
         Request => Msg, Reply => Reply, OK => OK,
         Deadline => Deadline_After (IPC_Timeout_Ms));
      CuBit.Secure_Zero.Wipe_Span (Tx_Loan.Base, Data'Length);
      return OK and then Reply.tag.label = UBT.Reply_OK;
   end Send_ACL_Packet;

   procedure Send_L2CAP_Frame
     (Handle  : BT.Active_Conn_Handle;
      CID     : BT.L2CAP_CID;
      Payload : BT.Octet_Array)
   is
      Total       : constant Natural :=
        HCI.ACL_Header_Bytes + L2CAP.Basic_Header_Bytes + Payload'Length;
      St          : BT.Decode_Status;
      Ignore_Sent : Boolean;
      pragma Unreferenced (Ignore_Sent);
   begin
      if Payload'Length > BT.Max_L2CAP_PDU_Bytes - L2CAP.Basic_Header_Bytes
        or else Total > BT.Max_ACL_Packet_Bytes
      then
         return;
      end if;
      declare
         Pkt : BT.Octet_Array (1 .. Total) := [others => 0];
      begin
         HCI.Encode_ACL_Header
           ((Handle      => Handle,
             PB          => BT.First_Non_Flushable,
             BC          => BT.Point_To_Point,
             Data_Length => L2CAP.Basic_Header_Bytes + Payload'Length),
            Pkt (1 .. 4), St);
         if St /= BT.OK then
            return;
         end if;
         L2CAP.Encode_Basic_Header
           ((Payload_Length => Payload'Length, Channel_ID => CID),
            Pkt (5 .. 8), St);
         if St /= BT.OK then
            return;
         end if;
         for I in 0 .. Payload'Length - 1 loop
            Pkt (9 + I) := Payload (Payload'First + I);
         end loop;
         Ignore_Sent := Send_ACL_Packet (Pkt);
      end;
   end Send_L2CAP_Frame;

   procedure Start_L2CAP_Channel
     (Handle    : BT.Active_Conn_Handle;
      PSM       : BT.L2CAP_PSM;
      Local_CID : out BT.L2CAP_CID;
      OK        : out Boolean)
   is
      Sig_Pkt : L2CAP.Signal_Packet;
   begin
      L2CAP.Open_Channel (L2CAP_Channels, Handle, PSM, BT.Default_L2CAP_MTU, Local_CID, OK);
      if OK and then Local_CID in BT.Dynamic_CID then
         L2CAP.Encode_Conn_Request (Next_Signal_ID, PSM, BT.Dynamic_CID (Local_CID), Sig_Pkt);
         Send_L2CAP_Frame (Handle, BT.CID_Signaling, Sig_Pkt.Data (1 .. Sig_Pkt.Length));
      end if;
   end Start_L2CAP_Channel;

   ---------------------------------------------------------------------------
   --  HCI Bring-Up & Realtek RTL8852BE Firmware Patch Download
   ---------------------------------------------------------------------------
   procedure Issue_Init_Stage (Next : Init_Stage) is
      Pkt : HCI.HCI_Command_Packet;
      Op  : BT.HCI_Opcode := BT.Op_None;
   begin
      Stage := Next;
      case Next is
         when Init_Reset | Init_Post_Patch_Reset =>
            if Next = Init_Reset then
               Adapter_State := BT.Probing;
            end if;
            HCI.Build_Reset (Pkt);
            Op := BT.Op_Reset;
         when Init_Read_Version | Init_Post_Patch_Version =>
            HCI.Build_Read_Local_Version (Pkt);
            Op := BT.Op_Read_Local_Version;
         when Init_RTL_ROM_Version =>
            Adapter_State := BT.Patching_Firmware;
            HCI.Build_RTL_Read_ROM_Version (Pkt);
            Op := BT.Op_RTL_Read_ROM_Version;
         when Init_RTL_Chip_Type =>
            HCI.Build_RTL_Read_Chip_Type (Pkt);
            Op := BT.Op_RTL_Read_Chip_Type;
         when Init_RTL_Download =>
            declare
               Is_Last : Boolean;
               St      : BT.Decode_Status;
            begin
               BTRTL.Build_Patch_Fragment
                 (RTL_FW_Data, RTL_Patch, RTL_Cfg_Data, RTL_Use_Config,
                  RTL_Frag_Seq, Pkt, Is_Last, St);
               pragma Unreferenced (Is_Last);
               if St /= BT.OK then
                  CuBit.Log.Warning ("bluetooth: btrtl fragment build failed; skipping patch");
                  Issue_Init_Stage (Init_Read_BD_Addr);
                  return;
               end if;
               Op := BT.Op_RTL_Download_Fragment;
            end;
         when Init_Read_BD_Addr =>
            Adapter_State := BT.Initializing;
            HCI.Build_Read_BD_Addr (Pkt);
            Op := BT.Op_Read_BD_Addr;
         when Init_Read_Buffer_Size =>
            HCI.Build_Read_Buffer_Size (Pkt);
            Op := BT.Op_Read_Buffer_Size;
         when Init_Set_Event_Mask =>
            --  Enable BR/EDR + Extended Inquiry Result (bit 46) + SSP (48..53) + LE Meta (61).
            HCI.Build_Set_Event_Mask (HCI.Default_Event_Mask, Pkt);
            Op := BT.Op_Set_Event_Mask;
         when Init_LE_Set_Event_Mask =>
            HCI.Build_LE_Set_Event_Mask (HCI.Default_LE_Event_Mask, Pkt);
            Op := BT.Op_LE_Set_Event_Mask;
         when Init_Write_Inquiry_Mode =>
            HCI.Build_Write_Inquiry_Mode (Extended_With_RSSI => True, Packet => Pkt);
            Op := BT.Op_Write_Inquiry_Mode;
         when Init_Write_SSP =>
            HCI.Build_Write_Simple_Pairing_Mode (Enabled => True, Packet => Pkt);
            Op := BT.Op_Write_Simple_Pairing_Mode;
         when Init_Write_CoD =>
            HCI.Build_Write_Class_Of_Device (BT.CoD_CuBit_Workstation, Pkt);
            Op := BT.Op_Write_Class_Of_Device;
         when Init_Write_Local_Name =>
            HCI.Build_Write_Local_Name ("CuBitOS", Pkt);
            Op := BT.Op_Write_Local_Name;
         when Init_Write_Scan_Enable =>
            HCI.Build_Write_Scan_Enable (HCI.Page_Only, Pkt);
            Op := BT.Op_Write_Scan_Enable;
         when Init_Complete =>
            Waiting_Opcode := BT.Op_None;
            Init_Retry_Count := 0;
            Init_Backoff_Ms := Init_Backoff_Min_Ms;
            Init_Retry_At_Ms := 0;
            Adapter_State := BT.Ready;
            Adapter_Flags := Adapter_Flags or Proto.Adapter_Flag_Powered;
            CuBit.Log.Info
              ("bluetooth: controller ready addr=" & Format_BD_Addr (Local_BD_Addr) &
               " mfg=0x" & Hex16 (Unsigned_16 (Local_Version.Manufacturer)) &
               " lmp_sub=0x" & Hex16 (Unsigned_16 (Local_Version.LMP_Subversion)) &
               " patched=" & (if (Adapter_Flags and Proto.Adapter_Flag_FW_Patched) /= 0
                              then "1" else "0") &
               " acl_mtu=" & U64_Img (Unsigned_64 (Local_Buffers.ACL_Data_Packet_Len)));
            return;
         when Init_None =>
            Waiting_Opcode := BT.Op_None;
            return;
      end case;

      if Send_HCI_Command (Pkt) then
         Waiting_Opcode := Op;
         Cmd_Deadline_Ms := CuBit.Monotonic.Milliseconds + Cmd_Timeout_Ms;
      else
         CuBit.Log.Warning
           ("bluetooth: failed to submit HCI command op=0x" & Hex16 (Unsigned_16 (Op)));
         Waiting_Opcode := BT.Op_None;
         Adapter_State := BT.Error_State;
      end if;
   end Issue_Init_Stage;

   procedure Reset_Adapter_State is
   begin
      Reset_A2DP;
      Active_Ctrl := 0;
      Active_Gen := 0;
      Active_VID := BT.VID_None;
      Active_PID := BT.PID_None;
      Adapter_State := BT.No_Adapter;
      Adapter_Flags := 0;
      Stage := Init_None;
      Waiting_Opcode := BT.Op_None;
      Init_Retry_Count := 0;
      Init_Backoff_Ms := Init_Backoff_Min_Ms;
      Init_Retry_At_Ms := 0;
      Evt_Len := 0;
      ACL_Len := 0;
      Pairing_Target := BT.Null_BD_Addr;
      L2CAP_Channels := L2CAP.Empty_Table;
      HID_Connected := 0;
      for I in Proto.Device_Index loop
         BT.Clear_Link_Key (Peers (I).Link_Key);
         Peers (I).Has_Link_Key := False;
         Peers (I).Flags := Peers (I).Flags and (not Proto.Device_Flag_Connected);
         Peers (I).Handle := BT.No_Conn_Handle;
         Peers (I).Want_Connect := False;
         Peers (I).Encrypted := False;
      end loop;
   end Reset_Adapter_State;

   ---------------------------------------------------------------------------
   --  Profile Bring-Up Helper (After Link Established / Encrypted)
   ---------------------------------------------------------------------------
   procedure Send_ATT_Packet (Handle : BT.Active_Conn_Handle; Pkt : GATT.ATT_Packet) is
   begin
      if Pkt.Length > 0 then
         Send_L2CAP_Frame (Handle, BT.CID_ATT, Pkt.Data (1 .. Pkt.Length));
      end if;
   end Send_ATT_Packet;

   procedure Start_GATT_For_Peer (Idx : Proto.Device_Index) is
      Rec : Peer_Record renames Peers (Idx);
      Pkt : GATT.ATT_Packet;
   begin
      if not BT.Is_Valid_Handle (Rec.Handle) then
         return;
      end if;
      Rec.Batt_Handle := BT.No_GATT_Handle;
      Rec.HID_Kbd_Handle := BT.No_GATT_Handle;
      Rec.HID_Mse_Handle := BT.No_GATT_Handle;
      Rec.HID_Rep_Handle := BT.No_GATT_Handle;
      Rec.HID_Scan_Next := 16#0001#;
      Rec.GATT_Step := GATT_Read_Battery;
      GATT.Build_Read_By_Type_Req
        (16#0001#, 16#FFFF#, BT.UUID_Char_Battery_Lvl, Pkt);
      Send_ATT_Packet (BT.Active_Conn_Handle (Rec.Handle), Pkt);
   end Start_GATT_For_Peer;

   procedure Start_Profile_For_Peer (Idx : Proto.Device_Index) is
      Rec : Peer_Record renames Peers (Idx);
      CID : BT.L2CAP_CID;
      OK  : Boolean;
   begin
      if not BT.Is_Valid_Handle (Rec.Handle) then
         return;
      end if;
      Rec.Want_Connect := False;
      if Rec.Profile in BT.Profile_HID_Keyboard | BT.Profile_HID_Mouse | BT.Profile_HID_Combo then
         Start_L2CAP_Channel (BT.Active_Conn_Handle (Rec.Handle), BT.PSM_HID_Control, CID, OK);
         Start_L2CAP_Channel (BT.Active_Conn_Handle (Rec.Handle), BT.PSM_HID_Interrupt, CID, OK);
         if OK then
            HID_Connected := HID_Connected + 1;
            CuBit.Log.Info ("bluetooth: opening HID channels for " & Format_BD_Addr (Rec.Addr));
         end if;
      else
         --  Default to SDP discovery for A2DP Audio Sink (0x110B) -> AVDTP.
         Reset_A2DP;
         A2DP_Handle := Rec.Handle;
         A2DP_Sink_Addr := Rec.Addr;
         A2DP_Curr := A2DP_SDP_Wait;
         Start_L2CAP_Channel (BT.Active_Conn_Handle (Rec.Handle), BT.PSM_SDP, CID, OK);
         if OK then
            CuBit.Log.Info ("bluetooth: starting SDP A2DP discovery for " & Format_BD_Addr (Rec.Addr));
         else
            Reset_A2DP;
         end if;
      end if;
   end Start_Profile_For_Peer;

   ---------------------------------------------------------------------------
   --  HCI Event & ACL Packet Dispatch
   ---------------------------------------------------------------------------
   procedure Handle_Complete_HCI_Event (Frame : BT.Octet_Array) is
      Hdr : HCI.Event_Header;
      St  : BT.Decode_Status;
      Ignore_B : Boolean;
      pragma Unreferenced (Ignore_B);
   begin
      HCI.Decode_Event_Header (Frame, Hdr, St);
      if St /= BT.OK then
         return;
      end if;
      Events_Processed := Events_Processed + 1;

      case Hdr.Code is
         when BT.Evt_Command_Complete =>
            declare
               CC : HCI.Command_Complete_Info;
            begin
               HCI.Decode_Command_Complete (Frame, CC, St);
               if St /= BT.OK then
                  return;
               end if;
               if Waiting_Opcode /= BT.Op_None and then CC.Opcode = Waiting_Opcode then
                  Waiting_Opcode := BT.Op_None;
                  case Stage is
                     when Init_Reset =>
                        if CC.Return_Status = BT.HCI_Success then
                           Issue_Init_Stage (Init_Read_Version);
                        else
                           Adapter_State := BT.Error_State;
                        end if;
                     when Init_Read_Version =>
                        HCI.Decode_Local_Version_Complete (Frame, Local_Version, St);
                        if St = BT.OK then
                           CuBit.Log.Info
                             ("bluetooth: pre-patch version hci=" &
                              U64_Img (Unsigned_64 (Local_Version.HCI_Version)) &
                              " mfg=0x" & Hex16 (Unsigned_16 (Local_Version.Manufacturer)) &
                              " lmp_sub=0x" & Hex16 (Unsigned_16 (Local_Version.LMP_Subversion)));
                           if HCI.Is_Realtek_Controller
                             (Active_VID, Active_PID, Local_Version.Manufacturer)
                           then
                              Adapter_Flags := Adapter_Flags or Proto.Adapter_Flag_Realtek;
                              Issue_Init_Stage (Init_RTL_ROM_Version);
                           else
                              Issue_Init_Stage (Init_Read_BD_Addr);
                           end if;
                        else
                           Issue_Init_Stage (Init_Read_BD_Addr);
                        end if;
                     when Init_RTL_ROM_Version =>
                        HCI.Decode_RTL_ROM_Version_Complete (Frame, RTL_ROM_Ver, St);
                        if St = BT.OK then
                           CuBit.Log.Info
                             ("bluetooth: realtek btrtl rom_version=" &
                              U64_Img (Unsigned_64 (RTL_ROM_Ver)));
                        else
                           RTL_ROM_Ver := 0;
                        end if;
                        Issue_Init_Stage (Init_RTL_Chip_Type);
                     when Init_RTL_Chip_Type =>
                        --  Match embedded RTBTCore v2 patch (rtl8852bu_fw.bin) to ROM_Ver.
                        declare
                           Patch_St : BT.Decode_Status;
                        begin
                           BTRTL.Find_Patch
                             (RTL_FW_Data, RTL_ROM_Ver, RTL_Patch, Patch_St,
                              Fallback_First => True);
                           if Patch_St = BT.OK then
                              RTL_Use_Config := BTRTL.Is_Valid_Config (RTL_Cfg_Data);
                              RTL_Frag_Seq := 0;
                              RTL_Frag_Total := BTRTL.Download_Fragment_Count
                                (BTRTL.Total_Download_Bytes
                                   (RTL_Patch.Length,
                                    (if RTL_Use_Config then RTL_Cfg_Data'Length else 0)));
                              CuBit.Log.Info
                                ("bluetooth: btrtl downloading RTL8852BE patch rom=" &
                                 U64_Img (Unsigned_64 (RTL_Patch.Matched_ROM)) &
                                 " bytes=" & U64_Img (Unsigned_64 (RTL_Patch.Length)) &
                                 " frags=" & U64_Img (Unsigned_64 (RTL_Frag_Total)));
                              Issue_Init_Stage (Init_RTL_Download);
                           else
                              CuBit.Log.Warning ("bluetooth: no matching btrtl patch; continuing");
                              Issue_Init_Stage (Init_Read_BD_Addr);
                           end if;
                        end;
                     when Init_RTL_Download =>
                        if CC.Return_Status /= BT.HCI_Success then
                           CuBit.Log.Warning
                             ("bluetooth: btrtl frag " & U64_Img (Unsigned_64 (RTL_Frag_Seq)) &
                              " failed status=0x" & Hex8 (Unsigned_8 (CC.Return_Status)));
                           Issue_Init_Stage (Init_Read_BD_Addr);
                        elsif RTL_Frag_Seq + 1 < RTL_Frag_Total then
                           RTL_Frag_Seq := RTL_Frag_Seq + 1;
                           Issue_Init_Stage (Init_RTL_Download);
                        else
                           Adapter_Flags := Adapter_Flags or Proto.Adapter_Flag_FW_Patched;
                           CuBit.Log.Info
                             ("bluetooth: btrtl firmware download complete (" &
                              U64_Img (Unsigned_64 (RTL_Frag_Total)) & " fragments)");
                           Issue_Init_Stage (Init_Post_Patch_Reset);
                        end if;
                     when Init_Post_Patch_Reset =>
                        Issue_Init_Stage (Init_Post_Patch_Version);
                     when Init_Post_Patch_Version =>
                        HCI.Decode_Local_Version_Complete (Frame, Local_Version, St);
                        if St = BT.OK then
                           CuBit.Log.Info
                             ("bluetooth: post-patch version mfg=0x" &
                              Hex16 (Unsigned_16 (Local_Version.Manufacturer)) &
                              " lmp_sub=0x" & Hex16 (Unsigned_16 (Local_Version.LMP_Subversion)));
                        end if;
                        Issue_Init_Stage (Init_Read_BD_Addr);
                     when Init_Read_BD_Addr =>
                        HCI.Decode_BD_Addr_Complete (Frame, Local_BD_Addr, St);
                        Issue_Init_Stage (Init_Read_Buffer_Size);
                     when Init_Read_Buffer_Size =>
                        HCI.Decode_Buffer_Size_Complete (Frame, Local_Buffers, St);
                        Issue_Init_Stage (Init_Set_Event_Mask);
                     when Init_Set_Event_Mask =>
                        Issue_Init_Stage (Init_LE_Set_Event_Mask);
                     when Init_LE_Set_Event_Mask =>
                        Issue_Init_Stage (Init_Write_Inquiry_Mode);
                     when Init_Write_Inquiry_Mode =>
                        Issue_Init_Stage (Init_Write_SSP);
                     when Init_Write_SSP =>
                        if CC.Return_Status = BT.HCI_Success then
                           Adapter_Flags := Adapter_Flags or Proto.Adapter_Flag_SSP_Enabled;
                        end if;
                        Issue_Init_Stage (Init_Write_CoD);
                     when Init_Write_CoD =>
                        Issue_Init_Stage (Init_Write_Local_Name);
                     when Init_Write_Local_Name =>
                        Issue_Init_Stage (Init_Write_Scan_Enable);
                     when Init_Write_Scan_Enable =>
                        Issue_Init_Stage (Init_Complete);
                     when Init_None | Init_Complete =>
                        null;
                  end case;
               end if;
            end;

         when BT.Evt_Command_Status =>
            declare
               CS : HCI.Command_Status_Info;
            begin
               HCI.Decode_Command_Status (Frame, CS, St);
               if St = BT.OK and then CS.Cmd_Status /= BT.HCI_Success then
                  CuBit.Log.Warning
                    ("bluetooth: HCI cmd status error op=0x" &
                     Hex16 (Unsigned_16 (CS.Opcode)) & " status=0x" &
                     Hex8 (Unsigned_8 (CS.Cmd_Status)));
                  if CS.Opcode in BT.Op_Create_Connection | BT.Op_Auth_Requested then
                     Pairing_Target := BT.Null_BD_Addr;
                  end if;
               end if;
            end;

         when BT.Evt_Extended_Inquiry_Result =>
            declare
               Peer : HCI.Discovered_Peer;
            begin
               HCI.Decode_Extended_Inquiry_Result (Frame, Peer, St);
               if St = BT.OK then
                  Upsert_Peer (Peer);
               end if;
            end;

         when BT.Evt_LE_Meta =>
            if Frame'Length >= 3 then
               declare
                  Sub : constant BT.Octet := Frame (Frame'First + 2);
               begin
                  if Sub = BT.LE_Subevent_Adv_Report then
                     declare
                        Peer : HCI.Discovered_Peer;
                     begin
                        HCI.Decode_LE_Advertising_Report (Frame, Peer, St);
                        if St = BT.OK then
                           Upsert_Peer (Peer);
                        end if;
                     end;
                  elsif Sub = BT.LE_Subevent_Conn_Complete
                    or else Sub = BT.LE_Subevent_Enh_Conn_Complete
                  then
                     declare
                        Info : HCI.LE_Connection_Info;
                        Idx  : Natural;
                     begin
                        HCI.Decode_LE_Connection_Complete (Frame, Info, St);
                        if St = BT.OK then
                           if Info.Peer = Pairing_Target then
                              Pairing_Target := BT.Null_BD_Addr;
                           end if;
                           if Info.Link_Status = BT.HCI_Success
                             and then BT.Is_Valid_Handle (Info.Handle)
                           then
                              Upsert_Peer
                                ((Addr => Info.Peer, Addr_Type => Info.Peer_Type,
                                  CoD => 0, RSSI => 0, Has_RSSI => False, Is_BLE => True,
                                  Name => BT.Empty_Device_Name,
                                  BLE => BLE.Empty_Adv_Data));
                              Idx := Find_Peer (Info.Peer);
                              if Idx /= 0 then
                                 Peers (Idx).Handle := Info.Handle;
                                 Peers (Idx).Is_LE_Link := True;
                                 Peers (Idx).Want_Connect := False;
                                 Peers (Idx).Flags :=
                                   Peers (Idx).Flags or Proto.Device_Flag_Connected;
                                 CuBit.Log.Info
                                   ("bluetooth: LE connected " & Format_BD_Addr (Info.Peer) &
                                    " handle=0x" & Hex16 (Unsigned_16 (Info.Handle)));
                                 Start_GATT_For_Peer (Idx);
                              end if;
                           else
                              CuBit.Log.Warning
                                ("bluetooth: LE connection failed for " &
                                 Format_BD_Addr (Info.Peer) & " status=0x" &
                                 Hex8 (Unsigned_8 (Info.Link_Status)));
                           end if;
                        end if;
                     end;
                  end if;
               end;
            end if;

         when BT.Evt_Inquiry_Complete =>
            --  Stop BLE scan alongside Classic Inquiry completion so the
            --  Realtek radio does not stay in an endless 60 evt/s BLE scan
            --  storm that blocks subsequent HCI_Create_Connection calls.
            declare
               Stop_LE  : HCI.HCI_Command_Packet;
               Ignore_L : Boolean;
               pragma Unreferenced (Ignore_L);
            begin
               HCI.Build_LE_Set_Scan_Enable (False, False, Stop_LE);
               Ignore_L := Send_HCI_Command (Stop_LE);
            end;
            if Adapter_State = BT.Scanning then
               Adapter_State := BT.Ready;
               Adapter_Flags := Adapter_Flags and (not Proto.Adapter_Flag_Scanning);
            end if;
            CuBit.Log.Info ("bluetooth: scan complete");
            --  Resolve human-readable names for any unnamed Classic BR/EDR
            --  devices discovered without an EIR Complete Local Name.
            for I in Proto.Device_Index loop
               if Peers (I).Used
                 and then (Peers (I).Flags and Proto.Device_Flag_BLE) = 0
                 and then Peers (I).Name.Length = 0
                 and then not Peers (I).Name_Requested
               then
                  declare
                     Pkt      : HCI.HCI_Command_Packet;
                     Ignore_B : Boolean;
                     pragma Unreferenced (Ignore_B);
                  begin
                     Peers (I).Name_Requested := True;
                     HCI.Build_Remote_Name_Request (Peers (I).Addr, Pkt);
                     Ignore_B := Send_HCI_Command (Pkt);
                     exit;
                  end;
               end if;
            end loop;

         when BT.Evt_Remote_Name_Complete =>
            declare
               Ev_St     : BT.HCI_Status;
               Peer_Addr : BT.BD_Addr;
               Rem_Name  : BT.Device_Name;
               Idx       : Natural;
            begin
               HCI.Decode_Remote_Name_Complete (Frame, Ev_St, Peer_Addr, Rem_Name, St);
               if St = BT.OK and then Ev_St = BT.HCI_Success and then Rem_Name.Length > 0 then
                  Idx := Find_Peer (Peer_Addr);
                  if Idx /= 0 then
                     Peers (Idx).Name := Rem_Name;
                  end if;
               end if;
               --  Chain to the next unnamed Classic peer if not scanning.
               if Adapter_State = BT.Ready then
                  for I in Proto.Device_Index loop
                     if Peers (I).Used
                       and then (Peers (I).Flags and Proto.Device_Flag_BLE) = 0
                       and then Peers (I).Name.Length = 0
                       and then not Peers (I).Name_Requested
                     then
                        declare
                           Pkt      : HCI.HCI_Command_Packet;
                           Ignore_B : Boolean;
                           pragma Unreferenced (Ignore_B);
                        begin
                           Peers (I).Name_Requested := True;
                           HCI.Build_Remote_Name_Request (Peers (I).Addr, Pkt);
                           Ignore_B := Send_HCI_Command (Pkt);
                           exit;
                        end;
                     end if;
                  end loop;
               end if;
            end;

         when BT.Evt_Link_Key_Request =>
            declare
               Peer_Addr : BT.BD_Addr;
               Idx       : Natural;
               Key_Tmp   : BT.Link_Key_Bytes := BT.Zero_Link_Key;
               Found_Key : Boolean := False;
               Pkt       : HCI.HCI_Command_Packet;
            begin
               HCI.Decode_Link_Key_Request (Frame, Peer_Addr, St);
               if St = BT.OK then
                  Idx := Find_Peer (Peer_Addr);
                  if Idx /= 0 and then Peers (Idx).Has_Link_Key then
                     Key_Tmp := Peers (Idx).Link_Key;
                     Found_Key := True;
                  else
                     Secrets_Load_Link_Key (Peer_Addr, Key_Tmp, Found_Key);
                     if Found_Key and then Idx /= 0 then
                        Peers (Idx).Link_Key := Key_Tmp;
                        Peers (Idx).Has_Link_Key := True;
                        Peers (Idx).Flags := Peers (Idx).Flags or Proto.Device_Flag_Paired;
                        if not Peers (Idx).Has_IRK then
                           declare
                              IRK_Tmp   : BT.IRK_Bytes;
                              Found_IRK : Boolean;
                           begin
                              Secrets_Load_IRK (Peer_Addr, IRK_Tmp, Found_IRK);
                              if Found_IRK then
                                 Peers (Idx).IRK := IRK_Tmp;
                                 Peers (Idx).Has_IRK := True;
                              end if;
                              BT.Clear_IRK (IRK_Tmp);
                           end;
                        end if;
                     end if;
                  end if;
                  if Found_Key then
                     HCI.Build_Link_Key_Request_Reply (Peer_Addr, Key_Tmp, Pkt);
                     Ignore_B := Send_HCI_Command (Pkt);
                     BT.Clear_Link_Key (Key_Tmp);
                     CuBit.Secure_Zero.Wipe_Span (Pkt.Data'Address, Pkt.Length);
                  else
                     HCI.Build_Link_Key_Request_Neg_Reply (Peer_Addr, Pkt);
                     Ignore_B := Send_HCI_Command (Pkt);
                  end if;
               end if;
            end;

         when BT.Evt_IO_Cap_Request =>
            declare
               Peer_Addr : BT.BD_Addr;
               Pkt       : HCI.HCI_Command_Packet;
            begin
               HCI.Decode_IO_Cap_Request (Frame, Peer_Addr, St);
               if St = BT.OK then
                  HCI.Build_IO_Cap_Request_Reply
                    (Peer_Addr, BT.IO_Display_Yes_No, BT.Auth_General_Bonding, Pkt);
                  Ignore_B := Send_HCI_Command (Pkt);
               end if;
            end;

         when BT.Evt_User_Confirm_Request =>
            declare
               UC      : HCI.User_Confirm_Request_Info;
               Idx     : Natural;
               Allowed : Boolean;
               Pkt     : HCI.HCI_Command_Packet;
            begin
               HCI.Decode_User_Confirm_Request (Frame, UC, St);
               if St = BT.OK then
                  Idx := Find_Peer (UC.Peer);
                  Allowed :=
                    ((not BT.Is_Zero (Pairing_Target)) and then (UC.Peer = Pairing_Target))
                    or else (Idx /= 0 and then Peers (Idx).Want_Connect);
                  CuBit.Log.Info
                    ("bluetooth: SSP user confirmation for " & Format_BD_Addr (UC.Peer) &
                     (if Allowed then " (accepted)" else " (rejected unsolicited)"));
                  HCI.Build_User_Confirm_Reply (UC.Peer, Accept_Pair => Allowed, Packet => Pkt);
                  Ignore_B := Send_HCI_Command (Pkt);
               end if;
            end;

         when BT.Evt_Simple_Pairing_Complete =>
            declare
               SP_Info : HCI.Simple_Pairing_Complete_Info;
               Idx     : Natural;
               Pkt     : HCI.HCI_Command_Packet;
            begin
               HCI.Decode_Simple_Pairing_Complete (Frame, SP_Info, St);
               if St = BT.OK then
                  if SP_Info.Peer = Pairing_Target then
                     Pairing_Target := BT.Null_BD_Addr;
                  end if;
                  if SP_Info.Pair_Status = BT.HCI_Success then
                     CuBit.Log.Info ("bluetooth: SSP pairing succeeded for " & Format_BD_Addr (SP_Info.Peer));
                     Idx := Find_Peer (SP_Info.Peer);
                     if Idx /= 0 and then BT.Is_Valid_Handle (Peers (Idx).Handle) then
                        HCI.Build_Set_Conn_Encryption
                          (BT.Active_Conn_Handle (Peers (Idx).Handle), True, Pkt);
                        Ignore_B := Send_HCI_Command (Pkt);
                     end if;
                  else
                     CuBit.Log.Warning
                       ("bluetooth: SSP pairing failed status=0x" &
                        Hex8 (Unsigned_8 (SP_Info.Pair_Status)));
                  end if;
               end if;
            end;

         when BT.Evt_Link_Key_Notification =>
            declare
               LK  : HCI.Link_Key_Notification_Info;
               Idx : Natural;
            begin
               HCI.Decode_Link_Key_Notification (Frame, LK, St);
               if St = BT.OK then
                  Idx := Find_Peer (LK.Peer);
                  if Idx = 0 then
                     Upsert_Peer
                       ((Addr => LK.Peer, Addr_Type => BT.Public_Address,
                         CoD => 0, RSSI => 0, Has_RSSI => False, Is_BLE => False,
                         Name => BT.Empty_Device_Name, BLE => BLE.Empty_Adv_Data));
                     Idx := Find_Peer (LK.Peer);
                  end if;
                  if Idx /= 0 then
                     Peers (Idx).Link_Key := LK.Key;
                     Peers (Idx).Has_Link_Key := True;
                     Peers (Idx).Flags := Peers (Idx).Flags or Proto.Device_Flag_Paired;
                  end if;
                  Secrets_Store_Link_Key (LK.Peer, LK.Key);
                  BT.Clear_Link_Key (LK.Key);
                  CuBit.Log.Info ("bluetooth: stored link key for " & Format_BD_Addr (LK.Peer));
               end if;
            end;

         when BT.Evt_Auth_Complete =>
            declare
               AC  : HCI.Auth_Complete_Info;
               Idx : Natural;
               Pkt : HCI.HCI_Command_Packet;
            begin
               HCI.Decode_Auth_Complete (Frame, AC, St);
               if St = BT.OK and then AC.Auth_Status = BT.HCI_Success
                 and then BT.Is_Valid_Handle (AC.Handle)
               then
                  Idx := Find_Peer_By_Handle (AC.Handle);
                  if Idx /= 0 then
                     HCI.Build_Set_Conn_Encryption
                       (BT.Active_Conn_Handle (AC.Handle), True, Pkt);
                     Ignore_B := Send_HCI_Command (Pkt);
                  end if;
               elsif St = BT.OK then
                  CuBit.Log.Warning
                    ("bluetooth: auth failed status=0x" & Hex8 (Unsigned_8 (AC.Auth_Status)));
                  Pairing_Target := BT.Null_BD_Addr;
               end if;
            end;

         when BT.Evt_Encryption_Change =>
            declare
               EC  : HCI.Encryption_Change_Info;
               Idx : Natural;
            begin
               HCI.Decode_Encryption_Change (Frame, EC, St);
               if St = BT.OK and then EC.Enc_Status = BT.HCI_Success
                 and then EC.Enabled and then BT.Is_Valid_Handle (EC.Handle)
               then
                  Idx := Find_Peer_By_Handle (EC.Handle);
                  if Idx /= 0 then
                     Peers (Idx).Encrypted := True;
                     CuBit.Log.Info ("bluetooth: link encrypted for " & Format_BD_Addr (Peers (Idx).Addr));
                     if Peers (Idx).Want_Connect then
                        Start_Profile_For_Peer (Idx);
                     end if;
                  end if;
               elsif St = BT.OK then
                  CuBit.Log.Warning
                    ("bluetooth: encryption change status=0x" & Hex8 (Unsigned_8 (EC.Enc_Status)));
               end if;
            end;

         when BT.Evt_Connection_Complete =>
            declare
               Info : HCI.Connection_Complete_Info;
               Idx  : Natural;
               Pkt  : HCI.HCI_Command_Packet;
            begin
               HCI.Decode_Connection_Complete (Frame, Info, St);
               if St = BT.OK and then Info.Link_Status = BT.HCI_Success
                 and then BT.Is_Valid_Handle (Info.Handle)
               then
                  Idx := Find_Peer (Info.Peer);
                  if Idx = 0 then
                     Upsert_Peer
                       ((Addr => Info.Peer, Addr_Type => BT.Public_Address,
                         CoD => 0, RSSI => 0, Has_RSSI => False, Is_BLE => False,
                         Name => BT.Empty_Device_Name, BLE => BLE.Empty_Adv_Data));
                     Idx := Find_Peer (Info.Peer);
                  end if;
                  if Idx /= 0 then
                     Peers (Idx).Handle := Info.Handle;
                     Peers (Idx).Flags := Peers (Idx).Flags or Proto.Device_Flag_Connected;
                     Peers (Idx).Encrypted := Info.Encrypted;
                     CuBit.Log.Info
                       ("bluetooth: connected " & Format_BD_Addr (Info.Peer) &
                        " handle=0x" & Hex16 (Unsigned_16 (Info.Handle)));
                     if Info.Peer = Pairing_Target or else Peers (Idx).Want_Connect then
                        if Info.Encrypted then
                           if Peers (Idx).Want_Connect then
                              Start_Profile_For_Peer (Idx);
                           end if;
                        else
                           HCI.Build_Auth_Requested
                             (BT.Active_Conn_Handle (Info.Handle), Pkt);
                           Ignore_B := Send_HCI_Command (Pkt);
                        end if;
                     end if;
                  end if;
               elsif St = BT.OK then
                  CuBit.Log.Warning
                    ("bluetooth: connection failed for " & Format_BD_Addr (Info.Peer) &
                     " status=0x" & Hex8 (Unsigned_8 (Info.Link_Status)));
                  if Info.Peer = Pairing_Target then
                     Pairing_Target := BT.Null_BD_Addr;
                  end if;
                  Idx := Find_Peer (Info.Peer);
                  if Idx /= 0 then
                     Peers (Idx).Want_Connect := False;
                  end if;
               end if;
            end;

         when BT.Evt_Disconnection_Complete =>
            declare
               Info : HCI.Disconnection_Complete_Info;
            begin
               HCI.Decode_Disconnection_Complete (Frame, Info, St);
               if St = BT.OK and then BT.Is_Valid_Handle (Info.Handle) then
                  L2CAP.Close_All_For_Handle
                    (L2CAP_Channels, BT.Active_Conn_Handle (Info.Handle));
                  if Info.Handle = A2DP_Handle then
                     Reset_A2DP;
                  end if;
                  for I in Proto.Device_Index loop
                     if Peers (I).Used and then Peers (I).Handle = Info.Handle then
                        if Peers (I).Profile in
                          BT.Profile_HID_Keyboard | BT.Profile_HID_Mouse | BT.Profile_HID_Combo
                          and then HID_Connected > 0
                        then
                           HID_Connected := HID_Connected - 1;
                        end if;
                        Peers (I).Handle := BT.No_Conn_Handle;
                        Peers (I).Flags := Peers (I).Flags and (not Proto.Device_Flag_Connected);
                        Peers (I).Encrypted := False;
                        Peers (I).Want_Connect := False;
                     end if;
                  end loop;
               end if;
            end;

         when others =>
            null;
      end case;
   end Handle_Complete_HCI_Event;

   procedure On_L2CAP_Channel_Opened (Slot : L2CAP.Channel_Slot) is
      Ch : L2CAP.Channel_Entry renames L2CAP_Channels.Channels (Slot);
   begin
      if not BT.Is_Valid_Handle (Ch.Handle) then
         return;
      end if;
      case Ch.PSM is
         when BT.PSM_SDP =>
            declare
               Req : SDP.SDP_Request_Packet;
            begin
               SDP.Build_Search_Attr_Request (1, BT.UUID_Audio_Sink, 256, Req);
               Send_L2CAP_Frame
                 (BT.Active_Conn_Handle (Ch.Handle), Ch.Remote_CID,
                  Req.Data (1 .. Req.Length));
            end;
         when BT.PSM_AVDTP =>
            if A2DP_Curr = A2DP_AVDTP_Sig_Wait and then Ch.Local_CID = A2DP_Sig_Local then
               A2DP_Sig_Remote := Ch.Remote_CID;
               A2DP_Curr := A2DP_Discovering;
               declare
                  Cmd : AVDTP.AVDTP_Signal_Packet;
               begin
                  AVDTP.Build_Discover_Cmd (Next_Tx_Label, Cmd);
                  Send_L2CAP_Frame
                    (BT.Active_Conn_Handle (Ch.Handle), A2DP_Sig_Remote,
                     Cmd.Data (1 .. Cmd.Length));
               end;
            elsif A2DP_Curr = A2DP_Media_Wait and then Ch.Local_CID = A2DP_Media_Local then
               A2DP_Media_Remote := Ch.Remote_CID;
               A2DP_Curr := A2DP_Starting;
               declare
                  Cmd : AVDTP.AVDTP_Signal_Packet;
               begin
                  AVDTP.Build_SEID_Command (Next_Tx_Label, AVDTP.Sig_Start, A2DP_SEID, Cmd);
                  Send_L2CAP_Frame
                    (BT.Active_Conn_Handle (Ch.Handle), A2DP_Sig_Remote,
                     Cmd.Data (1 .. Cmd.Length));
               end;
            end if;
         when BT.PSM_HID_Control =>
            --  Switch classic HID keyboards/mice into Boot Protocol for uniform framing.
            declare
               Cmd : constant BT.Octet_Array (1 .. 1) :=
                 [1 => HID.Build_Set_Protocol (HID.Boot_Protocol)];
            begin
               Send_L2CAP_Frame (BT.Active_Conn_Handle (Ch.Handle), Ch.Remote_CID, Cmd);
            end;
         when BT.PSM_RFCOMM =>
            HFP_Handle := Ch.Handle;
            HFP_Local_CID := Ch.Local_CID;
            HFP_Remote_CID := Ch.Remote_CID;
            if HFP_Curr = HFP_L2CAP_Wait and then HFP_Initiator then
               HFP_Curr := HFP_Mux_Wait;
               declare
                  Pkt : HFP.RFCOMM_Packet;
               begin
                  HFP.Build_SABM (BT.DLCI_Control, Initiator => True, Packet => Pkt);
                  Send_L2CAP_Frame
                    (BT.Active_Conn_Handle (Ch.Handle), Ch.Remote_CID,
                     Pkt.Data (1 .. Pkt.Length));
               end;
            end if;
         when others =>
            null;
      end case;
   end On_L2CAP_Channel_Opened;

   procedure Handle_RFCOMM_PDU
     (Handle     : BT.Active_Conn_Handle;
      Remote_CID : BT.L2CAP_CID;
      Body_PDU   : BT.Octet_Array)
   is
      Frm : HFP.Decoded_RFCOMM_Frame;
      St  : BT.Decode_Status;
      Pkt : HFP.RFCOMM_Packet;
      use type BT.RFCOMM_DLCI;
      use type BT.RFCOMM_Channel_Number;
   begin
      if Body_PDU'Length > BT.Max_L2CAP_PDU_Bytes then
         return;
      end if;
      HFP.Decode_Frame (Body_PDU, Frm, St);
      if St /= BT.OK then
         return;
      end if;

      if Frm.Control = HFP.Ctrl_SABM then
         HFP.Build_UA (Frm.DLCI, Initiator => HFP_Initiator, Packet => Pkt);
         Send_L2CAP_Frame (Handle, Remote_CID, Pkt.Data (1 .. Pkt.Length));
         if Frm.DLCI /= BT.DLCI_Control then
            HFP_DLCI := Frm.DLCI;
            HFP_Curr := HFP_Ready;
            HFP.Build_MSC (Frm.DLCI, Is_Command => True, Initiator => HFP_Initiator, Packet => Pkt);
            Send_L2CAP_Frame (Handle, Remote_CID, Pkt.Data (1 .. Pkt.Length));
         end if;
      elsif Frm.Control = HFP.Ctrl_UA then
         if Frm.DLCI = BT.DLCI_Control and then HFP_Curr = HFP_Mux_Wait
           and then HFP_Channel /= BT.No_RFCOMM_Channel
         then
            HFP_DLCI := BT.RFCOMM_DLCI (Natural (HFP_Channel) * 2);
            HFP_Curr := HFP_PN_Wait;
            HFP.Build_PN (HFP_DLCI, Is_Command => True, Initiator => True,
                          MTU => 127, Credits => 7, Packet => Pkt);
            Send_L2CAP_Frame (Handle, Remote_CID, Pkt.Data (1 .. Pkt.Length));
         elsif Frm.DLCI = HFP_DLCI and then HFP_Curr = HFP_DLC_Wait then
            HFP_Curr := HFP_Ready;
            HFP.Build_MSC (HFP_DLCI, Is_Command => True, Initiator => True, Packet => Pkt);
            Send_L2CAP_Frame (Handle, Remote_CID, Pkt.Data (1 .. Pkt.Length));
         end if;
      elsif Frm.Control = HFP.Ctrl_UIH and then Frm.DLCI = BT.DLCI_Control
        and then Frm.Info_Len >= 2
      then
         declare
            MCC_Type : constant BT.Octet := Frm.Info (1) and 16#FC#;
            MCC_CR   : constant Boolean := (Frm.Info (1) and 16#02#) /= 0;
         begin
            if MCC_Type = HFP.Mux_PN then
               if MCC_CR and then Frm.Info_Len >= 3 then
                  declare
                     T_DLCI : constant Natural := Natural (Frm.Info (3) and 16#3F#);
                  begin
                     if T_DLCI <= Natural (BT.RFCOMM_DLCI'Last) then
                        HFP.Build_PN (BT.RFCOMM_DLCI (T_DLCI), Is_Command => False,
                                      Initiator => HFP_Initiator, MTU => 127, Credits => 7,
                                      Packet => Pkt);
                        Send_L2CAP_Frame (Handle, Remote_CID, Pkt.Data (1 .. Pkt.Length));
                     end if;
                  end;
               elsif not MCC_CR and then HFP_Curr = HFP_PN_Wait then
                  HFP_Curr := HFP_DLC_Wait;
                  HFP.Build_SABM (HFP_DLCI, Initiator => True, Packet => Pkt);
                  Send_L2CAP_Frame (Handle, Remote_CID, Pkt.Data (1 .. Pkt.Length));
               end if;
            elsif MCC_Type = HFP.Mux_MSC and then MCC_CR and then Frm.Info_Len >= 3 then
               declare
                  T_DLCI : constant Natural :=
                    Natural (Shift_Right (Unsigned_8 (Frm.Info (3)), 2) and 16#3F#);
               begin
                  if T_DLCI <= Natural (BT.RFCOMM_DLCI'Last) then
                     HFP.Build_MSC (BT.RFCOMM_DLCI (T_DLCI), Is_Command => False,
                                    Initiator => HFP_Initiator, Packet => Pkt);
                     Send_L2CAP_Frame (Handle, Remote_CID, Pkt.Data (1 .. Pkt.Length));
                  end if;
               end;
            end if;
         end;
      elsif Frm.Control = HFP.Ctrl_UIH and then Frm.DLCI /= BT.DLCI_Control
        and then Frm.Info_Len > 0
      then
         declare
            Resp : HFP.AT_Response;
            Idx  : constant Natural := Find_Peer_By_Handle (Handle);
         begin
            HFP.Handle_AT_Payload (Frm.Info (1 .. Frm.Info_Len), Resp);
            if Resp.Battery.Known and then Idx /= 0 then
               Peers (Idx).Battery := Resp.Battery;
               Peers (Idx).Flags := Peers (Idx).Flags or Proto.Device_Flag_Has_Battery;
               CuBit.Log.Info
                 ("bluetooth: HFP battery=" & U64_Img (Unsigned_64 (Resp.Battery.Percent)) &
                  "% for " & Format_BD_Addr (Peers (Idx).Addr));
            end if;
            if Resp.Has_Reply and then Resp.Reply_Len > 0 then
               HFP.Build_UIH_Text
                 (Frm.DLCI, Initiator => HFP_Initiator,
                  Text => Resp.Reply_Text (1 .. Resp.Reply_Len), Packet => Pkt);
               Send_L2CAP_Frame (Handle, Remote_CID, Pkt.Data (1 .. Pkt.Length));
            end if;
         end;
      end if;
   end Handle_RFCOMM_PDU;

   procedure Handle_SMP_PDU (Handle : BT.Active_Conn_Handle; Body_PDU : BT.Octet_Array) is
      Idx : constant Natural := Find_Peer_By_Handle (Handle);
      St  : BT.Decode_Status;
   begin
      if Idx = 0 or else Body_PDU'Length < 2 then
         return;
      end if;
      case Body_PDU (Body_PDU'First) is
         when RPA.SMP_Identity_Info =>
            declare
               Key : BT.IRK_Bytes;
            begin
               RPA.Decode_SMP_Identity_Info (Body_PDU, Key, St);
               if St = BT.OK and then not BT.Is_Zero_IRK (Key) then
                  Peers (Idx).IRK := Key;
                  Peers (Idx).Has_IRK := True;
                  Secrets_Store_IRK (Peers (Idx).Addr, Key);
                  BT.Clear_IRK (Key);
                  CuBit.Log.Info
                    ("bluetooth: stored BLE IRK for " & Format_BD_Addr (Peers (Idx).Addr));
               end if;
            end;
         when RPA.SMP_Identity_Addr_Info =>
            declare
               AType : BT.BD_Addr_Type;
               IAddr : BT.BD_Addr;
            begin
               RPA.Decode_SMP_Identity_Addr (Body_PDU, AType, IAddr, St);
               if St = BT.OK and then not BT.Is_Zero (IAddr) then
                  declare
                     Existing : constant Natural := Find_Peer (IAddr);
                  begin
                     if Existing /= 0 and then Existing /= Idx and then Peers (Idx).Has_IRK then
                        Peers (Existing).IRK := Peers (Idx).IRK;
                        Peers (Existing).Has_IRK := True;
                        Secrets_Store_IRK (IAddr, Peers (Idx).IRK);
                     elsif Peers (Idx).Has_IRK then
                        Secrets_Store_IRK (IAddr, Peers (Idx).IRK);
                     end if;
                  end;
               end if;
            end;
         when others =>
            null;
      end case;
   end Handle_SMP_PDU;

   procedure Handle_AVDTP_Signal (Handle : BT.Active_Conn_Handle; Body_PDU : BT.Octet_Array) is
      Hdr : AVDTP.AVDTP_Header;
      St  : BT.Decode_Status;
      Cmd : AVDTP.AVDTP_Signal_Packet;
   begin
      AVDTP.Decode_AVDTP_Header (Body_PDU, Hdr, St);
      if St /= BT.OK or else Hdr.Msg_Type /= AVDTP.Msg_Response_Accept then
         return;
      end if;
      case Hdr.Signal is
         when AVDTP.Sig_Discover =>
            declare
               Disc : AVDTP.Discover_Result;
            begin
               AVDTP.Decode_Discover_Response (Body_PDU, Disc, St);
               if St = BT.OK then
                  for I in 1 .. Disc.Count loop
                     if Disc.SEPs (I).Media_Type = AVDTP.Media_Audio
                       and then Disc.SEPs (I).TSEP = AVDTP.TSEP_Sink
                       and then not Disc.SEPs (I).In_Use
                     then
                        A2DP_SEID := Disc.SEPs (I).SEID;
                        A2DP_Curr := A2DP_Getting_Caps;
                        AVDTP.Build_SEID_Command
                          (Next_Tx_Label, AVDTP.Sig_Get_Capabilities, A2DP_SEID, Cmd);
                        Send_L2CAP_Frame (Handle, A2DP_Sig_Remote, Cmd.Data (1 .. Cmd.Length));
                        return;
                     end if;
                  end loop;
               end if;
            end;
         when AVDTP.Sig_Get_Capabilities | AVDTP.Sig_Get_All_Capabilities =>
            declare
               Caps : AVDTP.SBC_Capabilities;
            begin
               AVDTP.Decode_SBC_Capabilities (Body_PDU, Caps, St);
               if St = BT.OK and then Caps.Has_SBC then
                  A2DP_Cfg := AVDTP.Default_SBC_48k_Config;
                  if not Caps.Supports_48k and then Caps.Supports_44k1 then
                     A2DP_Cfg.Sample_Rate := BT.Rate_44100;
                  end if;
                  if not Caps.Supports_Joint and then Caps.Supports_Stereo then
                     A2DP_Cfg.Channel_Mode := BT.SBC_Stereo;
                  end if;
                  A2DP_Bitpool := BT.SBC_Bitpool'Min (53, Caps.Max_Bitpool);
                  if A2DP_Bitpool < Caps.Min_Bitpool then
                     A2DP_Bitpool := Caps.Min_Bitpool;
                  end if;
                  A2DP_Cfg.Min_Bitpool := Caps.Min_Bitpool;
                  A2DP_Cfg.Max_Bitpool := A2DP_Bitpool;
                  A2DP_Curr := A2DP_Configuring;
                  AVDTP.Build_SBC_Set_Configuration
                    (Next_Tx_Label, A2DP_SEID, 1, A2DP_Cfg, Cmd);
                  Send_L2CAP_Frame (Handle, A2DP_Sig_Remote, Cmd.Data (1 .. Cmd.Length));
               end if;
            end;
         when AVDTP.Sig_Set_Configuration =>
            A2DP_Curr := A2DP_Opening;
            AVDTP.Build_SEID_Command (Next_Tx_Label, AVDTP.Sig_Open, A2DP_SEID, Cmd);
            Send_L2CAP_Frame (Handle, A2DP_Sig_Remote, Cmd.Data (1 .. Cmd.Length));
         when AVDTP.Sig_Open =>
            declare
               Media_CID : BT.L2CAP_CID;
               OK        : Boolean;
            begin
               A2DP_Curr := A2DP_Media_Wait;
               Start_L2CAP_Channel (Handle, BT.PSM_AVDTP, Media_CID, OK);
               if OK then
                  A2DP_Media_Local := Media_CID;
               else
                  Reset_A2DP;
               end if;
            end;
         when AVDTP.Sig_Start =>
            A2DP_Curr := A2DP_Streaming;
            A2DP_RTP_Seq := 0;
            A2DP_RTP_TS := 0;
            Attach_Mixer_BT_Sink;
            CuBit.Log.Info
              ("bluetooth: A2DP streaming started SEID=" &
               U64_Img (Unsigned_64 (A2DP_SEID)) &
               " bitpool=" & U64_Img (Unsigned_64 (A2DP_Bitpool)));
         when AVDTP.Sig_Close | AVDTP.Sig_Abort | AVDTP.Sig_Suspend =>
            Reset_A2DP;
         when others =>
            null;
      end case;
   end Handle_AVDTP_Signal;

   procedure Inject_HID_Report_Bytes (Data : BT.Octet_Array) is
      Kbd_Rep   : HID.Boot_Keyboard_Report;
      Mouse_Rep : HID.Boot_Mouse_Report;
      Diff      : HID.Keyboard_Diff;
      St        : BT.Decode_Status;
   begin
      if Data'Length >= 8 then
         HID.Decode_Boot_Keyboard (Data, Kbd_Rep, St);
         if St = BT.OK then
            HID.Diff_Keyboard (HID_Kbd_Tracker, Kbd_Rep, Diff);
            for E in 1 .. Diff.Count loop
               Inject_HID_Key (Diff.Events (E).Usage, Diff.Events (E).Released);
            end loop;
            HID_Kbd_Reports := HID_Kbd_Reports + 1;
         end if;
      elsif Data'Length >= 3 then
         HID.Decode_Boot_Mouse (Data, Mouse_Rep, St);
         if St = BT.OK then
            Pointers.Publish
              (Mouse_Source,
               Pointer_Pending.Report'
                 (Buttons => Unsigned_8 (Mouse_Rep.Buttons),
                  X       => Integer (Mouse_Rep.Delta_X),
                  Y       => -Integer (Mouse_Rep.Delta_Y),
                  Wheel   => Integer (Mouse_Rep.Wheel),
                  Flags   => (if Mouse_Rep.Has_Wheel then 1 else 0)),
               CuBit.Monotonic.Microseconds);
            HID_Mouse_Reports := HID_Mouse_Reports + 1;
         end if;
      end if;
   end Inject_HID_Report_Bytes;

   procedure Advance_GATT_HID (Idx : Proto.Device_Index) is
      Rec : Peer_Record renames Peers (Idx);
      Pkt : GATT.ATT_Packet;
      Is_HID : constant Boolean :=
        (Rec.Flags and Proto.Device_Flag_HID) /= 0
        or else Rec.BLE_Category in BT.BLE_Cat_Keyboard | BT.BLE_Cat_Mouse | BT.BLE_Cat_Gamepad;
   begin
      if not Is_HID or else not BT.Is_Valid_Handle (Rec.Handle) then
         Rec.GATT_Step := GATT_Ready;
         return;
      end if;
      Rec.GATT_Step := GATT_Discover_HID;
      Rec.HID_Scan_Next := 16#0001#;
      GATT.Build_Read_By_Type_Req
        (16#0001#, 16#FFFF#, BT.UUID_Characteristic, Pkt);
      Send_ATT_Packet (BT.Active_Conn_Handle (Rec.Handle), Pkt);
   end Advance_GATT_HID;

   procedure Handle_ATT_PDU
     (Handle   : BT.Active_Conn_Handle;
      Body_PDU : BT.Octet_Array)
   is
      Idx : Natural := 0;
      Op  : BT.Octet;
      Pkt : GATT.ATT_Packet;
      St  : BT.Decode_Status;
   begin
      if Body_PDU'Length = 0 then
         return;
      end if;
      for I in Proto.Device_Index loop
         if Peers (I).Used and then Peers (I).Handle = Handle then
            Idx := I;
            exit;
         end if;
      end loop;
      if Idx = 0 then
         return;
      end if;

      Op := Body_PDU (Body_PDU'First);
      declare
         Rec : Peer_Record renames Peers (Idx);
      begin
         if Op = GATT.ATT_Op_Handle_Value_Notify then
            declare
               Note : GATT.ATT_Notification;
            begin
               GATT.Decode_Notification (Body_PDU, Note, St);
               if St = BT.OK then
                  if Note.Handle = Rec.Batt_Handle and then Note.Length >= 1 then
                     declare
                        B : constant BT.Optional_Battery :=
                          GATT.Decode_Battery_Octet (Note.Data (1));
                     begin
                        if B.Known then
                           Rec.Battery := B;
                           Rec.Flags := Rec.Flags or Proto.Device_Flag_Has_Battery;
                           CuBit.Log.Info
                             ("bluetooth: battery notify " & Format_BD_Addr (Rec.Addr) &
                              " = " & U64_Img (Unsigned_64 (B.Percent)) & "%");
                        end if;
                     end;
                  elsif Note.Length > 0
                    and then (Note.Handle = Rec.HID_Kbd_Handle
                              or else Note.Handle = Rec.HID_Mse_Handle
                              or else Note.Handle = Rec.HID_Rep_Handle)
                  then
                     Inject_HID_Report_Bytes (Note.Data (1 .. Note.Length));
                  end if;
               end if;
            end;
            return;
         end if;

         case Rec.GATT_Step is
            when GATT_Read_Battery =>
               if Op = GATT.ATT_Op_Read_By_Type_Rsp then
                  declare
                     List : GATT.Read_By_Type_List;
                  begin
                     GATT.Decode_Read_By_Type_Rsp (Body_PDU, List, St);
                     if St = BT.OK and then List.Count >= 1 then
                        Rec.Batt_Handle := List.Entries (1).Handle;
                        if List.Entries (1).Value_Len >= 1 then
                           declare
                              B : constant BT.Optional_Battery :=
                                GATT.Decode_Battery_Octet (List.Entries (1).Value (1));
                           begin
                              if B.Known then
                                 Rec.Battery := B;
                                 Rec.Flags := Rec.Flags or Proto.Device_Flag_Has_Battery;
                                 CuBit.Log.Info
                                   ("bluetooth: GATT battery " & Format_BD_Addr (Rec.Addr) &
                                    " = " & U64_Img (Unsigned_64 (B.Percent)) & "%");
                              end if;
                           end;
                        end if;
                        if Rec.Batt_Handle in BT.Active_GATT_Handle
                          and then Rec.Batt_Handle < 16#FFFD#
                        then
                           Rec.GATT_Step := GATT_Find_Batt_CCCD;
                           GATT.Build_Find_Info_Req
                             (BT.Active_GATT_Handle (Rec.Batt_Handle + 1),
                              BT.Active_GATT_Handle (Rec.Batt_Handle + 3),
                              Pkt);
                           Send_ATT_Packet (Handle, Pkt);
                           return;
                        end if;
                     end if;
                  end;
               end if;
               Advance_GATT_HID (Idx);

            when GATT_Find_Batt_CCCD =>
               if Op = GATT.ATT_Op_Find_Info_Rsp then
                  declare
                     FI : GATT.Find_Info_List;
                  begin
                     GATT.Decode_Find_Info_Rsp (Body_PDU, FI, St);
                     if St = BT.OK then
                        for K in 1 .. FI.Count loop
                           if FI.Pairs (K).UUID16 = BT.UUID_CCCD
                             and then FI.Pairs (K).Handle in BT.Active_GATT_Handle
                           then
                              Rec.GATT_Step := GATT_Write_Batt_CCCD;
                              GATT.Build_Write_CCCD_Req
                                (BT.Active_GATT_Handle (FI.Pairs (K).Handle), True, Pkt);
                              Send_ATT_Packet (Handle, Pkt);
                              return;
                           end if;
                        end loop;
                     end if;
                  end;
               end if;
               Advance_GATT_HID (Idx);

            when GATT_Write_Batt_CCCD =>
               Advance_GATT_HID (Idx);

            when GATT_Discover_HID =>
               if Op = GATT.ATT_Op_Read_By_Type_Rsp then
                  declare
                     List   : GATT.Read_By_Type_List;
                     Last_H : BT.GATT_Handle := BT.No_GATT_Handle;
                     Decl   : GATT.GATT_Char_Decl;
                     Is16   : Boolean;
                  begin
                     GATT.Decode_Read_By_Type_Rsp (Body_PDU, List, St);
                     if St = BT.OK and then List.Count >= 1 then
                        for K in 1 .. List.Count loop
                           Last_H := List.Entries (K).Handle;
                           GATT.Decode_Char_Declaration_16 (List.Entries (K), Decl, Is16);
                           if Is16 and then Decl.Value_Handle in BT.Active_GATT_Handle then
                              if Decl.UUID16 = BT.UUID_Char_HID_Boot_Kbd then
                                 Rec.HID_Kbd_Handle := Decl.Value_Handle;
                              elsif Decl.UUID16 = BT.UUID_Char_HID_Boot_Mse then
                                 Rec.HID_Mse_Handle := Decl.Value_Handle;
                              elsif Decl.UUID16 = BT.UUID_Char_HID_Report
                                and then Rec.HID_Rep_Handle = BT.No_GATT_Handle
                              then
                                 Rec.HID_Rep_Handle := Decl.Value_Handle;
                              end if;
                           end if;
                        end loop;
                        if Last_H in BT.Active_GATT_Handle and then Last_H < 16#FFFF#
                          and then Rec.HID_Mse_Handle = BT.No_GATT_Handle
                          and then Rec.HID_Kbd_Handle = BT.No_GATT_Handle
                          and then Rec.HID_Rep_Handle = BT.No_GATT_Handle
                        then
                           GATT.Build_Read_By_Type_Req
                             (BT.Active_GATT_Handle (Last_H + 1), 16#FFFF#,
                              BT.UUID_Characteristic, Pkt);
                           Send_ATT_Packet (Handle, Pkt);
                           return;
                        end if;
                     end if;
                  end;
               end if;

               declare
                  Target_H : constant BT.GATT_Handle :=
                    (if Rec.HID_Mse_Handle /= BT.No_GATT_Handle then Rec.HID_Mse_Handle
                     elsif Rec.HID_Kbd_Handle /= BT.No_GATT_Handle then Rec.HID_Kbd_Handle
                     else Rec.HID_Rep_Handle);
               begin
                  if Target_H in BT.Active_GATT_Handle and then Target_H < 16#FFFD# then
                     Rec.GATT_Step := GATT_Find_HID_CCCD;
                     GATT.Build_Find_Info_Req
                       (BT.Active_GATT_Handle (Target_H + 1),
                        BT.Active_GATT_Handle (Target_H + 3),
                        Pkt);
                     Send_ATT_Packet (Handle, Pkt);
                  else
                     Rec.GATT_Step := GATT_Ready;
                  end if;
               end;

            when GATT_Find_HID_CCCD =>
               if Op = GATT.ATT_Op_Find_Info_Rsp then
                  declare
                     FI : GATT.Find_Info_List;
                  begin
                     GATT.Decode_Find_Info_Rsp (Body_PDU, FI, St);
                     if St = BT.OK then
                        for K in 1 .. FI.Count loop
                           if FI.Pairs (K).UUID16 = BT.UUID_CCCD
                             and then FI.Pairs (K).Handle in BT.Active_GATT_Handle
                           then
                              Rec.GATT_Step := GATT_Write_HID_CCCD;
                              GATT.Build_Write_CCCD_Req
                                (BT.Active_GATT_Handle (FI.Pairs (K).Handle), True, Pkt);
                              Send_ATT_Packet (Handle, Pkt);
                              return;
                           end if;
                        end loop;
                     end if;
                  end;
               end if;
               Rec.GATT_Step := GATT_Ready;

            when GATT_Write_HID_CCCD =>
               if Op = GATT.ATT_Op_Write_Rsp then
                  HID_Connected := HID_Connected + 1;
                  CuBit.Log.Info
                    ("bluetooth: HOGP HID notifications active for " &
                     Format_BD_Addr (Rec.Addr));
               end if;
               Rec.GATT_Step := GATT_Ready;

            when GATT_Idle | GATT_Ready =>
               null;
         end case;
      end;
   end Handle_ATT_PDU;

   procedure Handle_Complete_ACL_Packet (Frame : BT.Octet_Array) is
      ACL_Hdr : HCI.ACL_Header;
      L2_Hdr  : L2CAP.Basic_Header;
      St      : BT.Decode_Status;
   begin
      HCI.Decode_ACL_Header (Frame, ACL_Hdr, St);
      if St /= BT.OK or else ACL_Hdr.Data_Length < L2CAP.Basic_Header_Bytes then
         return;
      end if;
      declare
         L2_PDU : BT.Octet_Array renames
           Frame (Frame'First + HCI.ACL_Header_Bytes ..
                  Frame'First + HCI.ACL_Header_Bytes + ACL_Hdr.Data_Length - 1);
      begin
         L2CAP.Decode_Basic_Header (L2_PDU, L2_Hdr, St);
         if St /= BT.OK or else L2_Hdr.Payload_Length = 0 then
            return;
         end if;
         declare
            Body_PDU : BT.Octet_Array renames
              L2_PDU (L2_PDU'First + L2CAP.Basic_Header_Bytes ..
                      L2_PDU'First + L2CAP.Basic_Header_Bytes + L2_Hdr.Payload_Length - 1);
         begin
            if L2_Hdr.Channel_ID = BT.CID_Signaling then
               declare
                  Sig_Hdr : L2CAP.Signal_Header;
               begin
                  L2CAP.Decode_Signal_Header (Body_PDU, Sig_Hdr, St);
                  if St /= BT.OK then
                     return;
                  end if;
                  case Sig_Hdr.Code is
                     when L2CAP.Sig_Info_Request =>
                        if Body_PDU'Length >= 6 then
                           declare
                              Info_Type : constant Unsigned_16 :=
                                BT.Read_LE16
                                  (Body_PDU (Body_PDU'First + 4),
                                   Body_PDU (Body_PDU'First + 5));
                              Rsp_Pkt   : L2CAP.Signal_Packet;
                           begin
                              L2CAP.Encode_Info_Response (Sig_Hdr.Ident, Info_Type, Rsp_Pkt);
                              Send_L2CAP_Frame
                                (ACL_Hdr.Handle, BT.CID_Signaling,
                                 Rsp_Pkt.Data (1 .. Rsp_Pkt.Length));
                           end;
                        end if;
                     when L2CAP.Sig_Conn_Request =>
                        declare
                           Info    : L2CAP.Conn_Request_Info;
                           Loc_CID : BT.L2CAP_CID;
                           Alloc   : Boolean := False;
                           Rsp_Pkt : L2CAP.Signal_Packet;
                           Cfg_Pkt : L2CAP.Signal_Packet;
                        begin
                           L2CAP.Decode_Conn_Request (Body_PDU, Info, St);
                           if St = BT.OK and then Info.Source_CID in BT.Dynamic_CID then
                              if Info.PSM in BT.PSM_RFCOMM | BT.PSM_AVDTP
                                           | BT.PSM_HID_Control | BT.PSM_HID_Interrupt
                              then
                                 L2CAP.Accept_Incoming_Channel
                                   (L2CAP_Channels, ACL_Hdr.Handle, Info.PSM,
                                    BT.Dynamic_CID (Info.Source_CID), BT.Default_L2CAP_MTU,
                                    Loc_CID, Alloc);
                                 if Alloc and then Loc_CID in BT.Dynamic_CID then
                                    if BT."=" (Info.PSM, BT.PSM_RFCOMM) then
                                       HFP_Handle := ACL_Hdr.Handle;
                                       HFP_Local_CID := Loc_CID;
                                       HFP_Remote_CID := Info.Source_CID;
                                       HFP_Initiator := False;
                                    end if;
                                    L2CAP.Encode_Conn_Response
                                      (Info.Ident, Loc_CID, Info.Source_CID,
                                       L2CAP.Conn_Success, Rsp_Pkt);
                                    Send_L2CAP_Frame
                                      (ACL_Hdr.Handle, BT.CID_Signaling,
                                       Rsp_Pkt.Data (1 .. Rsp_Pkt.Length));
                                    L2CAP.Encode_Config_Request
                                      (Next_Signal_ID, BT.Dynamic_CID (Info.Source_CID),
                                       BT.Default_L2CAP_MTU, Cfg_Pkt);
                                    Send_L2CAP_Frame
                                      (ACL_Hdr.Handle, BT.CID_Signaling,
                                       Cfg_Pkt.Data (1 .. Cfg_Pkt.Length));
                                 else
                                    L2CAP.Encode_Conn_Response
                                      (Info.Ident, BT.CID_Null, Info.Source_CID,
                                       L2CAP.Conn_Refused_Resources, Rsp_Pkt);
                                    Send_L2CAP_Frame
                                      (ACL_Hdr.Handle, BT.CID_Signaling,
                                       Rsp_Pkt.Data (1 .. Rsp_Pkt.Length));
                                 end if;
                              else
                                 L2CAP.Encode_Conn_Response
                                   (Info.Ident, BT.CID_Null, Info.Source_CID,
                                    L2CAP.Conn_Refused_PSM, Rsp_Pkt);
                                 Send_L2CAP_Frame
                                   (ACL_Hdr.Handle, BT.CID_Signaling,
                                    Rsp_Pkt.Data (1 .. Rsp_Pkt.Length));
                              end if;
                           end if;
                        end;
                     when L2CAP.Sig_Disconn_Request =>
                        declare
                           Info    : L2CAP.Disconn_Request_Info;
                           Rsp_Pkt : L2CAP.Signal_Packet;
                        begin
                           L2CAP.Decode_Disconn_Request (Body_PDU, Info, St);
                           if St = BT.OK and then Info.Dest_CID in BT.Dynamic_CID
                             and then Info.Source_CID in BT.Dynamic_CID
                           then
                              L2CAP.Close_Channel
                                (L2CAP_Channels, ACL_Hdr.Handle, BT.Dynamic_CID (Info.Dest_CID));
                              L2CAP.Encode_Disconn_Response
                                (Info.Ident, BT.Dynamic_CID (Info.Dest_CID),
                                 BT.Dynamic_CID (Info.Source_CID), Rsp_Pkt);
                              Send_L2CAP_Frame
                                (ACL_Hdr.Handle, BT.CID_Signaling,
                                 Rsp_Pkt.Data (1 .. Rsp_Pkt.Length));
                           end if;
                        end;
                     when L2CAP.Sig_Conn_Response =>
                        declare
                           Info    : L2CAP.Conn_Response_Info;
                           Matched : Boolean;
                        begin
                           L2CAP.Decode_Conn_Response (Body_PDU, Info, St);
                           if St = BT.OK then
                              L2CAP.Handle_Conn_Response
                                (L2CAP_Channels, ACL_Hdr.Handle, Info, Matched);
                              if Matched and then Info.Result in L2CAP.Conn_Success
                                and then Info.Dest_CID in BT.Dynamic_CID
                              then
                                 declare
                                    Cfg_Pkt : L2CAP.Signal_Packet;
                                 begin
                                    L2CAP.Encode_Config_Request
                                      (Next_Signal_ID, BT.Dynamic_CID (Info.Dest_CID),
                                       BT.Default_L2CAP_MTU, Cfg_Pkt);
                                    Send_L2CAP_Frame
                                      (ACL_Hdr.Handle, BT.CID_Signaling,
                                       Cfg_Pkt.Data (1 .. Cfg_Pkt.Length));
                                 end;
                              end if;
                           end if;
                        end;
                     when L2CAP.Sig_Config_Request =>
                        declare
                           Info       : L2CAP.Config_Request_Info;
                           Now_Open   : Boolean;
                           Rsp_Pkt    : L2CAP.Signal_Packet;
                           Peer_SCID  : BT.L2CAP_CID := BT.CID_Null;
                           Open_Slot  : Natural := 0;
                        begin
                           L2CAP.Decode_Config_Request (Body_PDU, Info, St);
                           if St = BT.OK and then Info.Dest_CID in BT.Dynamic_CID then
                              L2CAP.Mark_Remote_Configured
                                (L2CAP_Channels, ACL_Hdr.Handle,
                                 BT.Dynamic_CID (Info.Dest_CID), Info.Peer_MTU, Now_Open);
                              for S in L2CAP.Channel_Slot loop
                                 if L2CAP_Channels.Channels (S).State /= L2CAP.Ch_Closed
                                   and then L2CAP_Channels.Channels (S).Handle = ACL_Hdr.Handle
                                   and then L2CAP_Channels.Channels (S).Local_CID = Info.Dest_CID
                                 then
                                    Peer_SCID := L2CAP_Channels.Channels (S).Remote_CID;
                                    if L2CAP_Channels.Channels (S).State = L2CAP.Ch_Open then
                                       Open_Slot := S;
                                    end if;
                                    exit;
                                 end if;
                              end loop;
                              if Peer_SCID in BT.Dynamic_CID then
                                 L2CAP.Encode_Config_Response
                                   (Info.Ident, BT.Dynamic_CID (Peer_SCID),
                                    L2CAP.Config_Success, Info.Peer_MTU, Rsp_Pkt);
                                 Send_L2CAP_Frame
                                   (ACL_Hdr.Handle, BT.CID_Signaling,
                                    Rsp_Pkt.Data (1 .. Rsp_Pkt.Length));
                              end if;
                              if Now_Open and then Open_Slot /= 0 then
                                 On_L2CAP_Channel_Opened (L2CAP.Channel_Slot (Open_Slot));
                              end if;
                           end if;
                        end;
                     when L2CAP.Sig_Config_Response =>
                        declare
                           Info     : L2CAP.Config_Response_Info;
                           Now_Open : Boolean;
                        begin
                           L2CAP.Decode_Config_Response (Body_PDU, Info, St);
                           if St = BT.OK and then Info.Source_CID in BT.Dynamic_CID then
                              L2CAP.Mark_Local_Configured
                                (L2CAP_Channels, ACL_Hdr.Handle,
                                 BT.Dynamic_CID (Info.Source_CID), Now_Open);
                              if Now_Open then
                                 for S in L2CAP.Channel_Slot loop
                                    if L2CAP_Channels.Channels (S).State = L2CAP.Ch_Open
                                      and then L2CAP_Channels.Channels (S).Handle = ACL_Hdr.Handle
                                      and then L2CAP_Channels.Channels (S).Local_CID = Info.Source_CID
                                    then
                                       On_L2CAP_Channel_Opened (S);
                                       exit;
                                    end if;
                                 end loop;
                              end if;
                           end if;
                        end;
                     when others =>
                        null;
                  end case;
               end;
            elsif L2_Hdr.Channel_ID = BT.CID_ATT then
               Handle_ATT_PDU (ACL_Hdr.Handle, Body_PDU);
            elsif L2_Hdr.Channel_ID = BT.CID_SMP then
               Handle_SMP_PDU (ACL_Hdr.Handle, Body_PDU);
            elsif L2_Hdr.Channel_ID in BT.Dynamic_CID then
               for S in L2CAP.Channel_Slot loop
                  if L2CAP_Channels.Channels (S).Handle = ACL_Hdr.Handle
                    and then L2CAP_Channels.Channels (S).Local_CID = L2_Hdr.Channel_ID
                  then
                     case L2CAP_Channels.Channels (S).PSM is
                        when BT.PSM_SDP =>
                           declare
                              SDP_Hdr : SDP.SDP_Header;
                              SDP_Res : SDP.Service_Discovery_Result;
                              Sig_CID : BT.L2CAP_CID;
                              RF_CID  : BT.L2CAP_CID;
                              OK_Open : Boolean;
                           begin
                              SDP.Decode_Header (Body_PDU, SDP_Hdr, St);
                              if St = BT.OK and then SDP_Hdr.Transaction_ID = 1 then
                                 SDP.Parse_Search_Attr_Response
                                   (Body_PDU, BT.UUID_Audio_Sink, SDP_Res, St);
                                 if St = BT.OK and then SDP_Res.Found_L2CAP_PSM
                                   and then A2DP_Curr = A2DP_SDP_Wait
                                 then
                                    CuBit.Log.Info
                                      ("bluetooth: SDP found A2DP Sink PSM=0x" &
                                       Hex16 (Unsigned_16 (SDP_Res.PSM)));
                                    A2DP_Curr := A2DP_AVDTP_Sig_Wait;
                                    Start_L2CAP_Channel
                                      (ACL_Hdr.Handle, SDP_Res.PSM, Sig_CID, OK_Open);
                                    if OK_Open then
                                       A2DP_Sig_Local := Sig_CID;
                                    else
                                       Reset_A2DP;
                                    end if;
                                 end if;
                                 --  Query HFP Handsfree RFCOMM channel over same SDP channel.
                                 declare
                                    HFP_Req : SDP.SDP_Request_Packet;
                                 begin
                                    HFP_Curr := HFP_SDP_Wait;
                                    HFP_Handle := ACL_Hdr.Handle;
                                    SDP.Build_Search_Attr_Request (2, BT.UUID_HFP_Handsfree, 256, HFP_Req);
                                    Send_L2CAP_Frame
                                      (ACL_Hdr.Handle, L2CAP_Channels.Channels (S).Remote_CID,
                                       HFP_Req.Data (1 .. HFP_Req.Length));
                                 end;
                              elsif St = BT.OK and then SDP_Hdr.Transaction_ID = 2 then
                                 SDP.Parse_Search_Attr_Response
                                   (Body_PDU, BT.UUID_HFP_Handsfree, SDP_Res, St);
                                 if St = BT.OK and then SDP_Res.Found_RFCOMM_Channel
                                   and then HFP_Curr = HFP_SDP_Wait
                                 then
                                    CuBit.Log.Info
                                      ("bluetooth: SDP found HFP RFCOMM ch=" &
                                       U64_Img (Unsigned_64 (SDP_Res.RFCOMM_Channel)));
                                    HFP_Channel := SDP_Res.RFCOMM_Channel;
                                    HFP_Initiator := True;
                                    HFP_Curr := HFP_L2CAP_Wait;
                                    Start_L2CAP_Channel
                                      (ACL_Hdr.Handle, BT.PSM_RFCOMM, RF_CID, OK_Open);
                                    if OK_Open then
                                       HFP_Local_CID := RF_CID;
                                    else
                                       HFP_Curr := HFP_Idle;
                                    end if;
                                 end if;
                              end if;
                           end;
                        when BT.PSM_RFCOMM =>
                           Handle_RFCOMM_PDU
                             (ACL_Hdr.Handle, L2CAP_Channels.Channels (S).Remote_CID, Body_PDU);
                        when BT.PSM_AVDTP =>
                           if L2_Hdr.Channel_ID = A2DP_Sig_Local then
                              Handle_AVDTP_Signal (ACL_Hdr.Handle, Body_PDU);
                           end if;
                        when BT.PSM_HID_Interrupt =>
                           Inject_HID_Report_Bytes (Body_PDU);
                        when others =>
                           null;
                     end case;
                     exit;
                  end if;
               end loop;
            end if;
         end;
      end;
   end Handle_Complete_ACL_Packet;

   ---------------------------------------------------------------------------
   --  A2DP Live PCM -> Fixed-Point SBC -> RTP -> ACL Bulk OUT Pump
   ---------------------------------------------------------------------------
   procedure Pump_A2DP_Audio is
      Ring_View : VST_Audio_Ring.Shared_Ring with Import, Address => BT_Audio_Addr;
      Avail     : Natural := 0;
      Blk0, Blk1 : VST_Audio_Ring.Audio_Block;
      Got0, Got1 : Boolean;
      Left_PCM, Right_PCM : AVDTP.PCM_Frame_128;
      Media_Buf : BT.Octet_Array (1 .. 640) := [others => 0];
      SBC_Len   : Natural := 0;
      St        : BT.Decode_Status;
      Frames_In_Pkt : Natural := 0;
      Cursor    : Natural := AVDTP.RTP_SBC_Header_Bytes;
   begin
      if A2DP_Curr /= A2DP_Streaming
        or else not BT_Mixer_Attached
        or else System."=" (BT_Audio_Addr, System.Null_Address)
        or else not BT.Is_Valid_Handle (A2DP_Handle)
        or else A2DP_Media_Remote = BT.CID_Null
      then
         return;
      end if;

      VST_Audio_Ring.Peek_Available (BT_Audio_Cons, Ring_View, Avail);
      if Avail < 2 then
         return;
      end if;

      --  Pack up to 4 SBC frames (128 stereo PCM frames each) per RTP/L2CAP packet.
      while Avail >= 2 and then Frames_In_Pkt < 4 loop
         VST_Audio_Ring.Try_Take (BT_Audio_Cons, Ring_View, Blk0, Got0);
         exit when not Got0;
         VST_Audio_Ring.Try_Take (BT_Audio_Cons, Ring_View, Blk1, Got1);
         exit when not Got1;
         Avail := Avail - 2;

         for F in 0 .. 63 loop
            Left_PCM (F + 1)       := AVDTP.PCM_Sample (Blk0.Samples (F * 2));
            Right_PCM (F + 1)      := AVDTP.PCM_Sample (Blk0.Samples (F * 2 + 1));
            Left_PCM (64 + F + 1)  := AVDTP.PCM_Sample (Blk1.Samples (F * 2));
            Right_PCM (64 + F + 1) := AVDTP.PCM_Sample (Blk1.Samples (F * 2 + 1));
         end loop;

         exit when Media_Buf'Last - Cursor < 130;
         AVDTP.Encode_SBC_Frame
           (A2DP_Cfg, A2DP_Bitpool, Left_PCM, Right_PCM,
            Media_Buf (Cursor + 1 .. Media_Buf'Last), SBC_Len, St);
         exit when St /= BT.OK or else SBC_Len = 0;
         Cursor := Cursor + SBC_Len;
         Frames_In_Pkt := Frames_In_Pkt + 1;
      end loop;

      if Frames_In_Pkt > 0 then
         AVDTP.Encode_RTP_SBC_Header
           (A2DP_RTP_Seq, A2DP_RTP_TS, 16#4342_5431#, Frames_In_Pkt,
            Media_Buf (1 .. AVDTP.RTP_SBC_Header_Bytes), St);
         if St = BT.OK then
            Send_L2CAP_Frame
              (BT.Active_Conn_Handle (A2DP_Handle), A2DP_Media_Remote,
               Media_Buf (1 .. Cursor));
            A2DP_RTP_Seq := A2DP_RTP_Seq + 1;
            A2DP_RTP_TS := A2DP_RTP_TS + Unsigned_32 (Frames_In_Pkt * 128);
            A2DP_Frames_Sent := A2DP_Frames_Sent + Unsigned_64 (Frames_In_Pkt);
         end if;
      end if;
   end Pump_A2DP_Audio;

   procedure Drain_Transport_Rx is
      Msg   : Message;
      Reply : Message;
      OK    : Boolean;
   begin
      if Active_Ctrl = 0 or else not CuBit.Memory_Loans.Ready (Rx_Loan) then
         return;
      end if;

      for Iter in 1 .. 32 loop
         Msg := NULL_MESSAGE;
         Msg.tag := (label => UBT.Op_BT_Poll_Event, length => 1,
                     protocol => 0, ipc => <>, reserved => 0);
         Msg.words (0) := Unsigned_64 (BT.Max_HCI_Event_Bytes);
         CuBit.Memory_Loans.Call_Lending
           (Controllers (Active_Ctrl).Endpoint, Rx_Loan, Writable => True,
            Request => Msg, Reply => Reply, OK => OK,
            Deadline => Deadline_After (IPC_Timeout_Ms));
         exit when not OK or else Reply.tag.label /= UBT.Reply_OK;
         declare
            Actual    : constant Natural :=
              Natural (Unsigned_64'Min (Reply.words (0), Unsigned_64 (BT.Max_HCI_Event_Bytes)));
            Remaining : constant Unsigned_64 := Reply.words (2);
         begin
            exit when Actual = 0;
            declare
               Src : array (1 .. Actual) of Unsigned_8 with Import, Address => Rx_Loan.Base;
            begin
               for I in 1 .. Actual loop
                  if Evt_Len < BT.Max_HCI_Event_Bytes then
                     Evt_Len := Evt_Len + 1;
                     Evt_Buf (Evt_Len) := BT.Octet (Src (I));
                  else
                     Evt_Len := 0;
                     exit;
                  end if;
               end loop;
            end;
            CuBit.Secure_Zero.Wipe_Span (Rx_Loan.Base, Actual);

            if Evt_Len >= 2 then
               declare
                  Expected : constant Natural := 2 + Natural (Evt_Buf (2));
               begin
                  if Expected > BT.Max_HCI_Event_Bytes then
                     Evt_Len := 0;
                  elsif Evt_Len >= Expected then
                     Handle_Complete_HCI_Event (Evt_Buf (1 .. Expected));
                     if Evt_Len > Expected then
                        declare
                           Rem_Bytes : constant Natural := Evt_Len - Expected;
                        begin
                           for K in 1 .. Rem_Bytes loop
                              Evt_Buf (K) := Evt_Buf (Expected + K);
                           end loop;
                           Evt_Len := Rem_Bytes;
                        end;
                     else
                        Evt_Len := 0;
                     end if;
                  end if;
               end;
            end if;
            exit when Remaining = 0;
         end;
      end loop;

      for Iter in 1 .. 16 loop
         Msg := NULL_MESSAGE;
         Msg.tag := (label => UBT.Op_BT_Poll_ACL, length => 1,
                     protocol => 0, ipc => <>, reserved => 0);
         Msg.words (0) := Unsigned_64 (BT.Max_ACL_Packet_Bytes);
         CuBit.Memory_Loans.Call_Lending
           (Controllers (Active_Ctrl).Endpoint, Rx_Loan, Writable => True,
            Request => Msg, Reply => Reply, OK => OK,
            Deadline => Deadline_After (IPC_Timeout_Ms));
         exit when not OK or else Reply.tag.label /= UBT.Reply_OK;
         declare
            Actual    : constant Natural :=
              Natural (Unsigned_64'Min (Reply.words (0), Unsigned_64 (BT.Max_ACL_Packet_Bytes)));
            Remaining : constant Unsigned_64 := Reply.words (2);
         begin
            exit when Actual = 0;
            declare
               Src : array (1 .. Actual) of Unsigned_8 with Import, Address => Rx_Loan.Base;
            begin
               for I in 1 .. Actual loop
                  if ACL_Len < BT.Max_ACL_Packet_Bytes then
                     ACL_Len := ACL_Len + 1;
                     ACL_Buf (ACL_Len) := BT.Octet (Src (I));
                  else
                     ACL_Len := 0;
                     exit;
                  end if;
               end loop;
            end;
            CuBit.Secure_Zero.Wipe_Span (Rx_Loan.Base, Actual);

            if ACL_Len >= HCI.ACL_Header_Bytes then
               declare
                  Expected : constant Natural :=
                    HCI.ACL_Header_Bytes
                    + Natural (BT.Read_LE16 (ACL_Buf (3), ACL_Buf (4)));
               begin
                  if Expected > BT.Max_ACL_Packet_Bytes then
                     ACL_Len := 0;
                  elsif ACL_Len >= Expected then
                     Handle_Complete_ACL_Packet (ACL_Buf (1 .. Expected));
                     if ACL_Len > Expected then
                        declare
                           Rem_Bytes : constant Natural := ACL_Len - Expected;
                        begin
                           for K in 1 .. Rem_Bytes loop
                              ACL_Buf (K) := ACL_Buf (Expected + K);
                           end loop;
                           ACL_Len := Rem_Bytes;
                        end;
                     else
                        ACL_Len := 0;
                     end if;
                  end if;
               end;
            end if;
            exit when Remaining = 0;
         end;
      end loop;
   end Drain_Transport_Rx;

   procedure Scan_Controllers is
      Msg : Message;
      Tag : MessageTag;
   begin
      Discover_XHCI_Controllers;
      if Controller_Count = 0 then
         return;
      end if;

      if Active_Ctrl /= 0 then
         Msg := NULL_MESSAGE;
         Msg.tag := (label => UBT.Op_BT_Status, length => 0,
                     protocol => 0, ipc => <>, reserved => 0);
         Tag := capCall (Controllers (Active_Ctrl).Endpoint, Msg, Deadline_After (1_000));
         if Ending_Of (Tag) /= Call_Answered
           or else Tag.label /= UBT.Reply_OK
           or else (Msg.words (0) and UBT.Flag_Present) = 0
           or else Msg.words (1) /= Active_Gen
         then
            CuBit.Log.Info ("bluetooth: USB HCI adapter detached");
            Reset_Adapter_State;
         end if;
      end if;

      if Active_Ctrl /= 0 then
         return;
      end if;

      for I in 1 .. Controller_Count loop
         Attach_Wake_To (I);
         Msg := NULL_MESSAGE;
         Msg.tag := (label => UBT.Op_BT_Status, length => 0,
                     protocol => 0, ipc => <>, reserved => 0);
         Tag := capCall (Controllers (I).Endpoint, Msg, Deadline_After (1_000));
         if Ending_Of (Tag) = Call_Answered
           and then Tag.label = UBT.Reply_OK
           and then (Msg.words (0) and UBT.Flag_Present) /= 0
         then
            Active_Ctrl := I;
            Active_Gen := Msg.words (1);
            Active_VID := UBT.Vendor_ID_Of (Msg.words (2));
            Active_PID := UBT.Product_ID_Of (Msg.words (2));
            Active_If := UBT.Interface_Of (Msg.words (2));
            Active_Evt_MPS := UBT.Event_Packet_Max_Of (Msg.words (2));
            Active_ACL_In := UBT.ACL_In_Packet_Max_Of (Msg.words (3));
            Active_ACL_Out := UBT.ACL_Out_Packet_Max_Of (Msg.words (3));
            RTL_Family := HCI.Classify_Realtek_USB (Active_VID, Active_PID);
            if Startup.Secrets.Present then
               Adapter_Flags := Adapter_Flags or Proto.Adapter_Flag_Secrets_Ready;
            end if;
            CuBit.Log.Info
              ("bluetooth: found USB HCI id=" &
               Hex16 (Unsigned_16 (Active_VID)) & ":" & Hex16 (Unsigned_16 (Active_PID)) &
               " if=" & U64_Img (Unsigned_64 (Active_If)) &
               " evt_mps=" & U64_Img (Unsigned_64 (Active_Evt_MPS)) &
               " acl_in=" & U64_Img (Unsigned_64 (Active_ACL_In)) &
               " acl_out=" & U64_Img (Unsigned_64 (Active_ACL_Out)) &
               (case RTL_Family is
                  when HCI.Realtek_RTL8852BE => " (Realtek RTL8852BE)",
                  when HCI.Realtek_Generic   => " (Realtek USB BT)",
                  when HCI.Not_Realtek       => " (Generic USB HCI)"));
            if Adapter_Powered then
               Issue_Init_Stage (Init_Reset);
            end if;
            return;
         end if;
      end loop;
   end Scan_Controllers;

   ---------------------------------------------------------------------------
   --  Client Control Server (CuBit.Bluetooth_Protocol, Service Role 65)
   ---------------------------------------------------------------------------
   procedure Reply_Client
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
   end Reply_Client;

   procedure Handle_Client_Request (From : Process_ID; Req : Message) is
   begin
      case Req.tag.label is
         when Proto.Op_Status =>
            Reply_Client
              (From, Proto.Reply_OK, 4,
               W0 => Proto.Pack_Adapter_Word
                       (Adapter_State, Adapter_Flags, Discovered_Count, Connected_Count),
               W1 => Proto.Pack_Controller_Word
                       (Active_VID, Active_PID, Local_Version.Manufacturer,
                        Local_Version.LMP_Subversion),
               W2 => Proto.Pack_BD_Addr (Local_BD_Addr),
               W3 => Events_Processed);

         when Proto.Op_Set_Powered =>
            Adapter_Powered := Req.words (0) /= 0;
            if not Adapter_Powered then
               Reset_A2DP;
               Adapter_Flags := Adapter_Flags and (not Proto.Adapter_Flag_Powered)
                                              and (not Proto.Adapter_Flag_Scanning);
               if Active_Ctrl /= 0 then
                  declare
                     Pkt      : HCI.HCI_Command_Packet;
                     Ignore_B : Boolean;
                     pragma Unreferenced (Ignore_B);
                  begin
                     HCI.Build_Write_Scan_Enable (HCI.Scan_Disabled, Pkt);
                     Ignore_B := Send_HCI_Command (Pkt);
                  end;
                  Adapter_State := BT.No_Adapter;
               end if;
            elsif Active_Ctrl /= 0 and then Adapter_State in BT.No_Adapter | BT.Error_State | BT.Initializing | BT.Probing then
               Init_Retry_Count := 0;
               Init_Backoff_Ms := Init_Backoff_Min_Ms;
               Init_Retry_At_Ms := 0;
               Issue_Init_Stage (Init_Reset);
            end if;
            Reply_Client (From, Proto.Reply_OK, 1, (if Adapter_Powered then 1 else 0));

         when Proto.Op_Start_Scan =>
            if Active_Ctrl = 0 or else Adapter_State not in BT.Ready | BT.Scanning then
               Reply_Client (From, Proto.Reply_Err, 1, Proto.Err_No_Adapter);
               return;
            end if;
            declare
               Mode : constant Unsigned_64 := Req.words (0);
               Pkt  : HCI.HCI_Command_Packet;
               OK_C : Boolean := True;
            begin
               if Mode in Proto.Scan_Mode_Dual | Proto.Scan_Mode_Classic then
                  HCI.Build_Inquiry (Duration_Units => 8, Max_Responses => 0, Packet => Pkt);
                  OK_C := Send_HCI_Command (Pkt);
               end if;
               if OK_C and then Mode in Proto.Scan_Mode_Dual | Proto.Scan_Mode_LE then
                  HCI.Build_LE_Set_Scan_Parameters (True, 16#0020#, 16#0010#, Pkt);
                  OK_C := Send_HCI_Command (Pkt);
                  if OK_C then
                     HCI.Build_LE_Set_Scan_Enable (True, True, Pkt);
                     OK_C := Send_HCI_Command (Pkt);
                  end if;
               end if;
               if OK_C then
                  Adapter_State := BT.Scanning;
                  Adapter_Flags := Adapter_Flags or Proto.Adapter_Flag_Scanning;
                  Reply_Client (From, Proto.Reply_OK, 0);
               else
                  Reply_Client (From, Proto.Reply_Err, 1, Proto.Err_HCI_Failed);
               end if;
            end;

         when Proto.Op_Stop_Scan =>
            if Active_Ctrl = 0 then
               Reply_Client (From, Proto.Reply_Err, 1, Proto.Err_No_Adapter);
               return;
            end if;
            declare
               Pkt      : HCI.HCI_Command_Packet;
               Ignore_B : Boolean;
               pragma Unreferenced (Ignore_B);
            begin
               HCI.Build_Inquiry_Cancel (Pkt);
               Ignore_B := Send_HCI_Command (Pkt);
               HCI.Build_LE_Set_Scan_Enable (False, False, Pkt);
               Ignore_B := Send_HCI_Command (Pkt);
               if Adapter_State = BT.Scanning then
                  Adapter_State := BT.Ready;
               end if;
               Adapter_Flags := Adapter_Flags and (not Proto.Adapter_Flag_Scanning);
               Reply_Client (From, Proto.Reply_OK, 0);
            end;

         when Proto.Op_Get_Device =>
            declare
               Wanted : constant Unsigned_64 := Req.words (0);
               Seen   : Unsigned_64 := 0;
               Picked : Natural := 0;
            begin
               if Wanted = 0 or else Wanted > Proto.Max_Discovered_Devices then
                  Reply_Client (From, Proto.Reply_Err, 1, Proto.Err_Invalid_Arg);
                  return;
               end if;
               for I in Proto.Device_Index loop
                  if Peers (I).Used then
                     Seen := Seen + 1;
                     if Seen = Wanted then
                        Picked := I;
                        exit;
                     end if;
                  end if;
               end loop;
               if Picked = 0 then
                  Reply_Client (From, Proto.Reply_Err, 1, Proto.Err_Not_Found);
                  return;
               end if;
               declare
                  Rec       : Peer_Record renames Peers (Picked);
                  Name_Mem  : MO.Memory := MO.No_Memory;
                  Name_Base : System.Address := System.Null_Address;
                  Name_Size : Unsigned_64 := 0;
                  Has_Loan  : Boolean := False;
               begin
                  if Rec.Name.Length > 0 then
                     CuBit.Memory_Loans.Map_Offered
                       (From, Unsigned_64 (Rec.Name.Length), Writable => True,
                        Mem => Name_Mem, Base => Name_Base,
                        Mapped_Bytes => Name_Size, OK => Has_Loan);
                     if Has_Loan then
                        declare
                           Dst : String (1 .. Rec.Name.Length) with Import, Address => Name_Base;
                        begin
                           Dst := Rec.Name.Text (1 .. Rec.Name.Length);
                        end;
                        CuBit.Memory_Loans.Close_Mapped (Name_Mem);
                     end if;
                  end if;
                  Reply_Client
                    (From, Proto.Reply_OK, 4,
                     W0 => Proto.Pack_BD_Addr (Rec.Addr),
                     W1 => Proto.Pack_Device_Meta (Rec.Addr_Type, Rec.RSSI, Rec.CoD, Rec.Flags),
                     W2 => Proto.Pack_Profile_Meta
                             (Rec.Profile, Rec.Handle, Rec.Name.Length,
                              Rec.Battery, Rec.BLE_Category),
                     W3 => Rec.Last_Seen);
               end;
            end;

         when Proto.Op_Pair =>
            if Active_Ctrl = 0 or else Adapter_State not in BT.Ready | BT.Scanning then
               Reply_Client (From, Proto.Reply_Err, 1, Proto.Err_No_Adapter);
               return;
            end if;
            declare
               Target   : constant BT.BD_Addr := Proto.Unpack_BD_Addr (Req.words (0));
               Idx      : Natural;
               Pkt      : HCI.HCI_Command_Packet;
               Ignore_B : Boolean;
               Ignore_S : Unsigned_64;
               pragma Unreferenced (Ignore_B, Ignore_S);
            begin
               if BT.Is_Zero (Target) then
                  Reply_Client (From, Proto.Reply_Err, 1, Proto.Err_Invalid_Arg);
                  return;
               end if;
               --  Always cancel any active Classic Inquiry & BLE Scan before
               --  issuing Create_Connection (Realtek rejects/drops paging
               --  while scanning is active).
               if Adapter_State = BT.Scanning then
                  HCI.Build_Inquiry_Cancel (Pkt);
                  Ignore_B := Send_HCI_Command (Pkt);
                  Ignore_S := CuBit.Waits.Sleep_For (15);
                  Adapter_State := BT.Ready;
                  Adapter_Flags := Adapter_Flags and (not Proto.Adapter_Flag_Scanning);
               end if;
               HCI.Build_LE_Set_Scan_Enable (False, False, Pkt);
               Ignore_B := Send_HCI_Command (Pkt);
               Ignore_S := CuBit.Waits.Sleep_For (25);

               Pairing_Target := Target;
               Idx := Find_Peer (Target);
               if Idx /= 0 then
                  Peers (Idx).Want_Connect := True;
               end if;
               CuBit.Log.Info ("bluetooth: pairing " & Format_BD_Addr (Target));
               if Idx /= 0 and then BT.Is_Valid_Handle (Peers (Idx).Handle) then
                  if Peers (Idx).Is_LE_Link then
                     Start_GATT_For_Peer (Idx);
                     Reply_Client (From, Proto.Reply_OK, 0);
                     return;
                  else
                     HCI.Build_Auth_Requested (BT.Active_Conn_Handle (Peers (Idx).Handle), Pkt);
                  end if;
               elsif Idx /= 0
                 and then (Peers (Idx).Flags and Proto.Device_Flag_BLE) /= 0
                 and then Peers (Idx).CoD = 0
               then
                  HCI.Build_LE_Create_Connection (Target, Peers (Idx).Addr_Type, Pkt);
               else
                  HCI.Build_Create_Connection (Target, Pkt);
               end if;
               if Send_HCI_Command (Pkt) then
                  Reply_Client (From, Proto.Reply_OK, 0);
               else
                  Pairing_Target := BT.Null_BD_Addr;
                  Reply_Client (From, Proto.Reply_Err, 1, Proto.Err_HCI_Failed);
               end if;
            end;

         when Proto.Op_Connect =>
            if Active_Ctrl = 0 or else Adapter_State not in BT.Ready | BT.Scanning then
               Reply_Client (From, Proto.Reply_Err, 1, Proto.Err_No_Adapter);
               return;
            end if;
            declare
               Target   : constant BT.BD_Addr := Proto.Unpack_BD_Addr (Req.words (0));
               Idx      : Natural;
               Pkt      : HCI.HCI_Command_Packet;
               Ignore_B : Boolean;
               Ignore_S : Unsigned_64;
               pragma Unreferenced (Ignore_B, Ignore_S);
            begin
               if BT.Is_Zero (Target) then
                  Reply_Client (From, Proto.Reply_Err, 1, Proto.Err_Invalid_Arg);
                  return;
               end if;
               if Adapter_State = BT.Scanning then
                  HCI.Build_Inquiry_Cancel (Pkt);
                  Ignore_B := Send_HCI_Command (Pkt);
                  Ignore_S := CuBit.Waits.Sleep_For (15);
                  Adapter_State := BT.Ready;
                  Adapter_Flags := Adapter_Flags and (not Proto.Adapter_Flag_Scanning);
               end if;
               HCI.Build_LE_Set_Scan_Enable (False, False, Pkt);
               Ignore_B := Send_HCI_Command (Pkt);
               Ignore_S := CuBit.Waits.Sleep_For (25);

               Idx := Find_Peer (Target);
               if Idx /= 0 then
                  Peers (Idx).Want_Connect := True;
                  if BT.Is_Valid_Handle (Peers (Idx).Handle) then
                     Start_Profile_For_Peer (Idx);
                     Reply_Client (From, Proto.Reply_OK, 0);
                     return;
                  end if;
               end if;
               Pairing_Target := Target;
               CuBit.Log.Info ("bluetooth: connecting " & Format_BD_Addr (Target));
               if Idx /= 0
                 and then (Peers (Idx).Flags and Proto.Device_Flag_BLE) /= 0
                 and then Peers (Idx).CoD = 0
               then
                  HCI.Build_LE_Create_Connection (Target, Peers (Idx).Addr_Type, Pkt);
               else
                  HCI.Build_Create_Connection (Target, Pkt);
               end if;
               if Send_HCI_Command (Pkt) then
                  Reply_Client (From, Proto.Reply_OK, 0);
               else
                  Reply_Client (From, Proto.Reply_Err, 1, Proto.Err_HCI_Failed);
               end if;
            end;

         when Proto.Op_Disconnect =>
            declare
               Target : constant BT.BD_Addr := Proto.Unpack_BD_Addr (Req.words (0));
               Idx    : constant Natural := Find_Peer (Target);
               Pkt    : HCI.HCI_Command_Packet;
            begin
               if Active_Ctrl = 0 then
                  Reply_Client (From, Proto.Reply_Err, 1, Proto.Err_No_Adapter);
                  return;
               end if;
               if Idx = 0 or else not BT.Is_Valid_Handle (Peers (Idx).Handle) then
                  Reply_Client (From, Proto.Reply_Err, 1, Proto.Err_Not_Found);
                  return;
               end if;
               if Peers (Idx).Handle = A2DP_Handle then
                  Reset_A2DP;
               end if;
               HCI.Build_Disconnect
                 (BT.Active_Conn_Handle (Peers (Idx).Handle), 16#13#, Pkt);
               if Send_HCI_Command (Pkt) then
                  Reply_Client (From, Proto.Reply_OK, 0);
               else
                  Reply_Client (From, Proto.Reply_Err, 1, Proto.Err_HCI_Failed);
               end if;
            end;

         when Proto.Op_Remove_Device =>
            declare
               Target : constant BT.BD_Addr := Proto.Unpack_BD_Addr (Req.words (0));
               Idx    : constant Natural := Find_Peer (Target);
            begin
               if Idx = 0 then
                  Reply_Client (From, Proto.Reply_Err, 1, Proto.Err_Not_Found);
                  return;
               end if;
               if Peers (Idx).Handle = A2DP_Handle then
                  Reset_A2DP;
               end if;
               Secrets_Forget_Link_Key (Target);
               BT.Clear_Link_Key (Peers (Idx).Link_Key);
               CuBit.Secure_Zero.Wipe_Span (Peers (Idx).Link_Key'Address, BT.Link_Key_Bytes'Length);
               Peers (Idx) := (others => <>);
               Reply_Client (From, Proto.Reply_OK, 0);
            end;

         when Proto.Op_Audio_Status =>
            Reply_Client
              (From, Proto.Reply_OK, 4,
               W0 => A2DP_State_Code,
               W1 => Unsigned_64 (A2DP_SEID)
                     or Shift_Left (Unsigned_64 (BT.SBC_Sample_Rate'Pos (A2DP_Cfg.Sample_Rate)), 8)
                     or Shift_Left (Unsigned_64 (A2DP_Bitpool), 16),
               W2 => A2DP_Frames_Sent,
               W3 => Proto.Pack_BD_Addr (A2DP_Sink_Addr));

         when Proto.Op_HID_Status =>
            Reply_Client
              (From, Proto.Reply_OK, 4,
               W0 => HID_Connected,
               W1 => HID_Kbd_Reports,
               W2 => HID_Mouse_Reports,
               W3 => 0);

         when Proto.Op_Get_Telemetry =>
            declare
               Target : constant BT.BD_Addr := Proto.Unpack_BD_Addr (Req.words (0));
               Idx    : constant Natural := Find_Peer (Target);
            begin
               if Idx = 0 then
                  Reply_Client (From, Proto.Reply_Err, 1, Proto.Err_Not_Found);
                  return;
               end if;
               declare
                  Rec : Peer_Record renames Peers (Idx);
               begin
                  Reply_Client
                    (From, Proto.Reply_OK, 4,
                     W0 => Proto.Pack_Battery_Triple
                             (Rec.Battery, Rec.Left_Battery, Rec.Right_Battery, Rec.Case_Battery),
                     W1 => Proto.Pack_Env_Telemetry
                             (Rec.Has_Temp, Rec.Temp, Rec.Has_Hum, Rec.Hum),
                     W2 => Proto.Pack_Air_Telemetry
                             (Rec.Has_CO2, Rec.CO2, Rec.Has_Pressure, Rec.Pressure,
                              Rec.Air_Quality, Rec.Age_Seconds),
                     W3 => 0);
               end;
            end;

         when Proto.Op_Get_Mfg_Data =>
            declare
               Target : constant BT.BD_Addr := Proto.Unpack_BD_Addr (Req.words (0));
               Idx    : constant Natural := Find_Peer (Target);
            begin
               if Idx = 0 then
                  Reply_Client (From, Proto.Reply_Err, 1, Proto.Err_Not_Found);
                  return;
               end if;
               declare
                  Rec : Peer_Record renames Peers (Idx);
               begin
                  Reply_Client
                    (From, Proto.Reply_OK, 4,
                     W0 => Proto.Pack_Mfg_Header
                             (Rec.Has_Mfg_Data, Rec.Mfg_Company, Rec.Mfg_Len),
                     W1 => Proto.Pack_Mfg_Octets (Rec.Mfg_Data, 1),
                     W2 => Proto.Pack_Mfg_Octets (Rec.Mfg_Data, 9),
                     W3 => Proto.Pack_Mfg_Octets (Rec.Mfg_Data, 17));
               end;
            end;

         when others =>
            Reply_Client (From, Proto.Reply_Err, 1, Proto.Err_Unauthorized);
      end case;
   end Handle_Client_Request;

   ---------------------------------------------------------------------------
   --  Main Event Loop
   ---------------------------------------------------------------------------
   Tx_OK, Rx_OK, Sec_OK : Boolean := False;
   Reg_Res      : Unsigned_64;
   Ignore_N     : Notif.ABI.Outcome;
   Ignore_U64   : Unsigned_64;
   From         : Process_ID;
   Req          : Message;
   Found        : Boolean;
   Next_Scan_Ms : Unsigned_64 := 0;
   Activity     : Activity_Result;
   pragma Unreferenced (Ignore_N, Ignore_U64, Activity);
begin
   CuBit.Console_Route.Route_Named ("logstore");
   CuBit.Messages.Exit_On_Stop;
   CuBit.Log.Info
     ("bluetooth: starting (RTL8852BE btrtl v2 / SSP / A2DP-SBC / HID / role 65)");

   CuBit.Memory_Loans.Create_Mapped (1, Tx_Loan, Tx_OK);
   CuBit.Memory_Loans.Create_Mapped (1, Rx_Loan, Rx_OK);
   CuBit.Memory_Loans.Create_Mapped (1, Sec_Loan, Sec_OK);
   if not Tx_OK or else not Rx_OK then
      CuBit.Log.Warning ("bluetooth: failed to allocate 4 KiB IPC loan buffers");
      return;
   end if;
   pragma Unreferenced (Sec_OK);

   if MO.Create (MO.Own_Process, VST_Audio_Ring.Ring_Pages, Writable => True,
                 Item => BT_Audio_Mem, Grant => True) = Memory_Object_ABI.Done
   then
      if MO.Map (BT_Audio_Mem, Writable => True, Address => BT_Audio_Addr) /= Memory_Object_ABI.Done then
         BT_Audio_Addr := System.Null_Address;
      end if;
   end if;

   if Notif.Create (Notif.Own_Process, Wake_Leaf) = Notif.ABI.Ok then
      Ignore_N := Notif.Bind_Leaf_To_Thread (Wake_Leaf, Notif.Channel_Root_Badge);
   end if;

   Reg_Res := registerDriver (Unsigned_64 (Proto.Service_Role), Startup.Registration);
   if Reg_Res = Unsigned_64'Last then
      CuBit.Log.Warning ("bluetooth: service role 65 registration failed");
      return;
   end if;

   HIPC.Accept_Handles (4);
   Scan_Controllers;
   Next_Scan_Ms := CuBit.Monotonic.Milliseconds + Scan_Retry_Ms;
   CuBit.Log.Info ("bluetooth: ready (role 65)");

   loop
      --  Drain Desktop input-source control events when HID devices are active.
      declare
         Evt   : Message;
         Ended : Boolean;
      begin
         while Poll_Event (Evt) loop
            declare
               Item : constant CuBit.Control_Events.Event :=
                 CuBit.Control_Events.Decode
                   (Evt.tag.label, Evt.tag.length, Evt.words (0), Evt.words (1), Evt.words (2));
            begin
               Keyboards.Note_Event (Kbd_Source, Item, Ended);
               Pointers.Note_Event (Mouse_Source, Item, Ended);
            end;
         end loop;
      end;

      if HID_Connected > 0 and then Startup.Devmgr.Present then
         Keyboards.Service (Kbd_Source, Startup.Devmgr.Value);
         Pointers.Service (Mouse_Source, Startup.Devmgr.Value);
      end if;

      Poll_Service_Request (From, Req, Found);
      if Found then
         Handle_Client_Request (From, Req);
      end if;

      if Active_Ctrl /= 0 then
         Drain_Transport_Rx;
         Pump_A2DP_Audio;

         if Waiting_Opcode /= BT.Op_None
           and then CuBit.Monotonic.Milliseconds >= Cmd_Deadline_Ms
         then
            CuBit.Log.Warning
              ("bluetooth: HCI command timeout op=0x" &
               Hex16 (Unsigned_16 (Waiting_Opcode)) & " in stage=" &
               Init_Stage'Image (Stage));
            Waiting_Opcode := BT.Op_None;
            if Stage in Init_RTL_ROM_Version | Init_RTL_Chip_Type | Init_RTL_Download then
               Issue_Init_Stage (Init_Read_BD_Addr);
            elsif Adapter_Powered then
               if Init_Retry_Count < Natural'Last then
                  Init_Retry_Count := Init_Retry_Count + 1;
               end if;
               declare
                  Delay_Ms : constant Unsigned_64 := Init_Backoff_Ms;
               begin
                  Init_Retry_At_Ms := CuBit.Monotonic.Milliseconds + Delay_Ms;
                  if Init_Retry_Count <= 4 then
                     CuBit.Log.Info
                       ("bluetooth: retrying controller init in " &
                        U64_Img (Delay_Ms) & " ms (attempt " &
                        U64_Img (Unsigned_64 (Init_Retry_Count)) & ")");
                  end if;
                  if Init_Backoff_Ms <= Init_Backoff_Max_Ms / 2 then
                     Init_Backoff_Ms := Init_Backoff_Ms * 2;
                  else
                     Init_Backoff_Ms := Init_Backoff_Max_Ms;
                  end if;
                  if Init_Retry_Count >= 3 then
                     Adapter_State := BT.Error_State;
                  end if;
               end;
            else
               Adapter_State := BT.Error_State;
            end if;
         end if;

         if Init_Retry_At_Ms /= 0
           and then CuBit.Monotonic.Milliseconds >= Init_Retry_At_Ms
         then
            Init_Retry_At_Ms := 0;
            if Adapter_Powered and then Adapter_State /= BT.Ready then
               Issue_Init_Stage (Init_Reset);
            end if;
         end if;
      end if;

      declare
         Now : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      begin
         if Now >= Next_Scan_Ms then
            Scan_Controllers;
            Next_Scan_Ms := Now + Scan_Retry_Ms;
         end if;

         if not Found then
            if Notif.Valid (Wake_Leaf) and then Notif.Wait (Wake_Leaf, Notif.Now) /= 0 then
               null;
            else
               declare
                  Wake_At : Unsigned_64 := Next_Scan_Ms;
                  Max_Sleep : constant Unsigned_64 :=
                    (if A2DP_Curr = A2DP_Streaming then 5 else 50);
               begin
                  if Waiting_Opcode /= BT.Op_None and then Cmd_Deadline_Ms < Wake_At then
                     Wake_At := Cmd_Deadline_Ms;
                  end if;
                  if Init_Retry_At_Ms /= 0 and then Init_Retry_At_Ms < Wake_At then
                     Wake_At := Init_Retry_At_Ms;
                  end if;
                  if Wake_At > Now then
                     Activity := Wait_For_Activity_Until (Unsigned_64'Min (Wake_At, Now + Max_Sleep));
                  else
                     Ignore_U64 := CuBit.Waits.Sleep_For (5);
                  end if;
               end;
            end if;
         end if;
      end;
   end loop;
end main;
