------------------------------------------------------------------------------
--  CuBit Bluetooth Stack
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Control & status IPC protocol for bluetooth.svc (Service Role 64).
--
--  @description
--  Exposed by System-domain bluetooth.svc to admin-authorized clients
--  (Settings, Deskbar, CLI tools). Never exposes raw link keys or LTKs;
--  all key material stays confined between bluetooth.svc and secrets.svc.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Bluetooth_Types;
with CuBit.Foundation;
with CuBit.Foundation.Authority_Policy;

package CuBit.Bluetooth_Protocol with
   Pure,
   SPARK_Mode => On
is
   package BT renames CuBit.Bluetooth_Types;
   package F  renames CuBit.Foundation;
   package AP renames CuBit.Foundation.Authority_Policy;

   --  Registered service role in native-runtime-services.ccl and procmgr.
   Service_Role        : constant := 65;
   Admin_Role          : constant F.Role_ID := AP.Role_Bluetooth_Admin;
   Observer_Role       : constant F.Role_ID := AP.Role_Bluetooth_Observer;
   Mixer_BT_Sink_Role  : constant F.Role_ID := AP.Role_Mixer_BT_Sink;

   --  Unforgeable endpoint authority badges from the single Foundation policy table.
   BT_Admin_Tag          : constant Unsigned_64 := Unsigned_64 (AP.Badge_BT_Admin);
   BT_Observer_Tag       : constant Unsigned_64 := Unsigned_64 (AP.Badge_BT_Observer);
   BT_Sink_Authority_Tag : constant Unsigned_64 := Unsigned_64 (AP.Badge_BT_Sink);

   Max_Discovered_Devices : constant := 32;
   subtype Device_Index is Positive range 1 .. Max_Discovered_Devices;

   ---------------------------------------------------------------------------
   --  IPC Operation Labels (0x6400 .. 0x641F)
   ---------------------------------------------------------------------------
   --  Op_Status:
   --    Reply REPLY_OK (4 words):
   --      w0 = Pack_Adapter_Word (State, Flags, Discovered_Count, Connected_Count)
   --      w1 = Pack_Controller_Word (VID, PID, Manufacturer, LMP_Subversion)
   --      w2 = Pack_BD_Addr (Local_BD_Addr)
   --      w3 = Events_Processed_Count
   Op_Status        : constant Unsigned_32 := 16#6401#;

   --  Op_Set_Powered: w0 = 1 (power on) | 0 (power off).
   Op_Set_Powered   : constant Unsigned_32 := 16#6402#;

   --  Op_Start_Scan: w0 = mode (Scan_Mode_Dual | Scan_Mode_Classic | Scan_Mode_LE).
   Op_Start_Scan    : constant Unsigned_32 := 16#6403#;
   Op_Stop_Scan     : constant Unsigned_32 := 16#6404#;

   --  Op_Get_Device: w0 = 1-based device index (1 .. Discovered_Count).
   --    Optional writable 4 KiB loan receives up to 48-byte UTF-8 device name.
   --    Reply REPLY_OK (4 words):
   --      w0 = Pack_BD_Addr (Peer_BD_Addr)
   --      w1 = Pack_Device_Meta (Addr_Type, RSSI, CoD, Flags)
   --      w2 = Pack_Profile_Meta (Profile, Conn_Handle, Name_Length)
   --      w3 = Last_Seen_Ms
   Op_Get_Device    : constant Unsigned_32 := 16#6405#;

   --  Op_Pair / Op_Connect / Op_Disconnect / Op_Remove_Device:
   --    w0 = Pack_BD_Addr (Target_BD_Addr)
   --    w1 = Profile_Kind'Enum_Rep (optional for Op_Connect, 0 = auto)
   Op_Pair          : constant Unsigned_32 := 16#6406#;
   Op_Connect       : constant Unsigned_32 := 16#6407#;
   Op_Disconnect    : constant Unsigned_32 := 16#6408#;
   Op_Remove_Device : constant Unsigned_32 := 16#6409#;

   --  Op_Audio_Status:
   --    Reply REPLY_OK (4 words):
   --      w0 = A2DP_Stream_State (0=Idle,1=Discovered,2=Configured,3=Open,4=Streaming)
   --      w1 = SEID | (Sample_Rate_Code << 8) | (Bitpool << 16)
   --      w2 = SBC_Frames_Sent
   --      w3 = Pack_BD_Addr (Active_Sink_Addr)
   Op_Audio_Status  : constant Unsigned_32 := 16#640A#;

   --  Op_HID_Status:
   --    Reply REPLY_OK (4 words):
   --      w0 = Connected_HID_Count
   --      w1 = Keyboard_Reports_Received
   --      w2 = Mouse_Reports_Received
   --      w3 = Active_HID_Flags
   Op_HID_Status    : constant Unsigned_32 := 16#640B#;

   --  Op_Get_Telemetry: w0 = Pack_BD_Addr (Target_BD_Addr).
   --    Reply REPLY_OK (4 words):
   --      w0 = Pack_Battery_Triple (Primary, Left, Right, Case) (0..100 or 255)
   --      w1 = Pack_Env_Telemetry (Has_Temp, Temp_Centi_C, Has_Hum, Hum_Centi_Pct)
   --      w2 = Pack_Air_Telemetry (Has_CO2, CO2, Has_Pressure, Pressure, Air_Quality, Age_Seconds)
   --      w3 = Reserved (0)
   Op_Get_Telemetry : constant Unsigned_32 := 16#640C#;

   --  Op_Get_Mfg_Data: w0 = Pack_BD_Addr (Target_BD_Addr).
   --    Reply REPLY_OK (4 words):
   --      w0 = Pack_Mfg_Header (Has_Mfg, Company_ID, Length)
   --      w1 = Mfg_Data (1 .. 8)   (little-endian packed octets)
   --      w2 = Mfg_Data (9 .. 16)
   --      w3 = Mfg_Data (17 .. 24)
   Op_Get_Mfg_Data  : constant Unsigned_32 := 16#640D#;

   --  Op_Select_Audio_Sink: w0 = Pack_BD_Addr (Target_BD_Addr).
   --    Switches active A2DP sink streaming to the named connected peer.
   Op_Select_Audio_Sink : constant Unsigned_32 := 16#640E#;
   --  System-only mixer.svc -> bluetooth.svc A2DP PCM audio sink opcodes
   --  (gated strictly on Domain_Identities.System_Domain inside mixer.svc).
   Op_Mixer_Attach_BT_Sink : constant Unsigned_32 := 16#0450#;
   Op_Mixer_Detach_BT_Sink : constant Unsigned_32 := 16#0451#;

   ---------------------------------------------------------------------------
   --  Shared Typed Operation_Contract Table (FOUND-001.1)
   --  Consumed by bluetooth.svc server dispatch, CuBit.Bluetooth.Client,
   --  and CuBit.Foundation.Audit.
   ---------------------------------------------------------------------------
   type Op_Kind is
     (Kind_Status,
      Kind_Set_Powered,
      Kind_Start_Scan,
      Kind_Stop_Scan,
      Kind_Get_Device,
      Kind_Pair,
      Kind_Connect,
      Kind_Disconnect,
      Kind_Remove_Device,
      Kind_Audio_Status,
      Kind_HID_Status,
      Kind_Get_Telemetry,
      Kind_Get_Mfg_Data,
      Kind_Select_Audio_Sink);

   type Contract_Table is array (Op_Kind) of F.Operation_Contract;

   Contract : constant Contract_Table :=
     [Kind_Status =>
        (Label          => F.Operation_Label (Op_Status),
         Required_Auth  => F.Auth_Observer,
         Loan           => F.None,
         Min_Loan_Bytes => F.Zero_Bytes,
         Wipe_Loan      => False),
      Kind_Set_Powered =>
        (Label          => F.Operation_Label (Op_Set_Powered),
         Required_Auth  => F.Auth_Admin,
         Loan           => F.None,
         Min_Loan_Bytes => F.Zero_Bytes,
         Wipe_Loan      => False),
      Kind_Start_Scan =>
        (Label          => F.Operation_Label (Op_Start_Scan),
         Required_Auth  => F.Auth_Admin,
         Loan           => F.None,
         Min_Loan_Bytes => F.Zero_Bytes,
         Wipe_Loan      => False),
      Kind_Stop_Scan =>
        (Label          => F.Operation_Label (Op_Stop_Scan),
         Required_Auth  => F.Auth_Admin,
         Loan           => F.None,
         Min_Loan_Bytes => F.Zero_Bytes,
         Wipe_Loan      => False),
      Kind_Get_Device =>
        (Label          => F.Operation_Label (Op_Get_Device),
         Required_Auth  => F.Auth_Observer,
         Loan           => F.Read_Write,
         Min_Loan_Bytes => F.Byte_Count (BT.Device_Name_Length'Last),
         Wipe_Loan      => False),
      Kind_Pair =>
        (Label          => F.Operation_Label (Op_Pair),
         Required_Auth  => F.Auth_Admin,
         Loan           => F.None,
         Min_Loan_Bytes => F.Zero_Bytes,
         Wipe_Loan      => False),
      Kind_Connect =>
        (Label          => F.Operation_Label (Op_Connect),
         Required_Auth  => F.Auth_Admin,
         Loan           => F.None,
         Min_Loan_Bytes => F.Zero_Bytes,
         Wipe_Loan      => False),
      Kind_Disconnect =>
        (Label          => F.Operation_Label (Op_Disconnect),
         Required_Auth  => F.Auth_Admin,
         Loan           => F.None,
         Min_Loan_Bytes => F.Zero_Bytes,
         Wipe_Loan      => False),
      Kind_Remove_Device =>
        (Label          => F.Operation_Label (Op_Remove_Device),
         Required_Auth  => F.Auth_Admin,
         Loan           => F.None,
         Min_Loan_Bytes => F.Zero_Bytes,
         Wipe_Loan      => False),
      Kind_Audio_Status =>
        (Label          => F.Operation_Label (Op_Audio_Status),
         Required_Auth  => F.Auth_Observer,
         Loan           => F.None,
         Min_Loan_Bytes => F.Zero_Bytes,
         Wipe_Loan      => False),
      Kind_HID_Status =>
        (Label          => F.Operation_Label (Op_HID_Status),
         Required_Auth  => F.Auth_Observer,
         Loan           => F.None,
         Min_Loan_Bytes => F.Zero_Bytes,
         Wipe_Loan      => False),
      Kind_Get_Telemetry =>
        (Label          => F.Operation_Label (Op_Get_Telemetry),
         Required_Auth  => F.Auth_Observer,
         Loan           => F.None,
         Min_Loan_Bytes => F.Zero_Bytes,
         Wipe_Loan      => False),
      Kind_Get_Mfg_Data =>
        (Label          => F.Operation_Label (Op_Get_Mfg_Data),
         Required_Auth  => F.Auth_Observer,
         Loan           => F.None,
         Min_Loan_Bytes => F.Zero_Bytes,
         Wipe_Loan      => False),
      Kind_Select_Audio_Sink =>
        (Label          => F.Operation_Label (Op_Select_Audio_Sink),
         Required_Auth  => F.Auth_Admin,
         Loan           => F.None,
         Min_Loan_Bytes => F.Zero_Bytes,
         Wipe_Loan      => False)];

   function Authorized_For_Op
     (Raw_Tag : Unsigned_64;
      Op      : Op_Kind) return Boolean is
     (AP.Raw_Badge_Satisfies (Raw_Tag, AP.Provider_Bluetooth, Contract (Op).Required_Auth));

   ---------------------------------------------------------------------------
   --  Shared mixer.svc <-> bluetooth.svc A2DP Ring Contract (Strong Types)
   --  Single source of truth with compile-time invariants so producer
   --  backpressure and consumer packet batching can never disagree.
   ---------------------------------------------------------------------------
   type Audio_Block_Count is range 0 .. 32;  --  64-frame blocks in VST_Audio_Ring
   type SBC_Frame_Count   is range 1 .. 8;

   A2DP_Ring_Capacity_Blocks    : constant Audio_Block_Count := 32;
   A2DP_Blocks_Per_SBC_Frame    : constant Audio_Block_Count := 2;  --  128 / 64 frames
   A2DP_SBC_Frames_Per_Packet   : constant SBC_Frame_Count   := 4;  --  512 frames (10.67 ms)
   A2DP_Packet_Batch_Blocks     : constant Audio_Block_Count :=
     Audio_Block_Count (A2DP_SBC_Frames_Per_Packet) * A2DP_Blocks_Per_SBC_Frame;
   A2DP_Mixer_Period_Blocks     : constant Audio_Block_Count := 4;  --  256 / 64 frames
   A2DP_Mixer_High_Water_Blocks : constant Audio_Block_Count :=
     A2DP_Packet_Batch_Blocks + A2DP_Mixer_Period_Blocks;
   A2DP_Drop_Watermark_Blocks   : constant Audio_Block_Count :=
     A2DP_Mixer_High_Water_Blocks + A2DP_Packet_Batch_Blocks;
   A2DP_Tail_Flush_Ms           : constant BT.Duration_Ms    := 24;

   pragma Compile_Time_Error
     (A2DP_Mixer_High_Water_Blocks < A2DP_Packet_Batch_Blocks,
      "mixer.svc high-water mark must be >= bluetooth.svc packet batch size");
   pragma Compile_Time_Error
     (A2DP_Mixer_High_Water_Blocks + A2DP_Mixer_Period_Blocks >= A2DP_Ring_Capacity_Blocks,
      "mixer.svc high-water + one period must stay strictly below ring capacity");
   pragma Compile_Time_Error
     (A2DP_Drop_Watermark_Blocks <= A2DP_Mixer_High_Water_Blocks
      or else A2DP_Drop_Watermark_Blocks >= A2DP_Ring_Capacity_Blocks,
      "bluetooth.svc drop watermark must sit between high-water and ring capacity");

   Reply_OK  : constant Unsigned_32 := 16#F000#;
   Reply_Err : constant Unsigned_32 := 16#F001#;

   --  Adapter status flags (16-bit field in Op_Status w0)
   Adapter_Flag_Powered       : constant Unsigned_16 := 2 ** 0;
   Adapter_Flag_Scanning      : constant Unsigned_16 := 2 ** 1;
   Adapter_Flag_Realtek       : constant Unsigned_16 := 2 ** 2;
   Adapter_Flag_FW_Patched    : constant Unsigned_16 := 2 ** 3;
   Adapter_Flag_SSP_Enabled   : constant Unsigned_16 := 2 ** 4;
   Adapter_Flag_Secrets_Ready : constant Unsigned_16 := 2 ** 5;

   --  Per-device flags (16-bit field in Op_Get_Device w1)
   Device_Flag_Paired      : constant Unsigned_16 := 2 ** 0;
   Device_Flag_Connected   : constant Unsigned_16 := 2 ** 1;
   Device_Flag_A2DP_Sink   : constant Unsigned_16 := 2 ** 2;
   Device_Flag_HID         : constant Unsigned_16 := 2 ** 3;
   Device_Flag_BLE         : constant Unsigned_16 := 2 ** 4;
   Device_Flag_Has_Battery : constant Unsigned_16 := 2 ** 5;
   Device_Flag_Sensor      : constant Unsigned_16 := 2 ** 6;
   Device_Flag_Tracker     : constant Unsigned_16 := 2 ** 7;
   Device_Flag_Watch       : constant Unsigned_16 := 2 ** 8;

   Scan_Mode_Dual    : constant Unsigned_64 := 0;
   Scan_Mode_Classic : constant Unsigned_64 := 1;
   Scan_Mode_LE      : constant Unsigned_64 := 2;

   Err_Unauthorized : constant Unsigned_64 := 1;
   Err_No_Adapter   : constant Unsigned_64 := 2;
   Err_Invalid_Arg  : constant Unsigned_64 := 3;
   Err_Not_Found    : constant Unsigned_64 := 4;
   Err_Busy         : constant Unsigned_64 := 5;
   Err_HCI_Failed   : constant Unsigned_64 := 6;

   ---------------------------------------------------------------------------
   --  Pure SPARK Wire Packing Helpers (Zero Raw Bit-Math at Call Sites)
   ---------------------------------------------------------------------------
   function Pack_BD_Addr (Addr : BT.BD_Addr) return Unsigned_64 is
     (Unsigned_64 (Addr (0))
      or Shift_Left (Unsigned_64 (Addr (1)), 8)
      or Shift_Left (Unsigned_64 (Addr (2)), 16)
      or Shift_Left (Unsigned_64 (Addr (3)), 24)
      or Shift_Left (Unsigned_64 (Addr (4)), 32)
      or Shift_Left (Unsigned_64 (Addr (5)), 40));

   function Unpack_BD_Addr (Word : Unsigned_64) return BT.BD_Addr is
     ([0 => BT.Octet (Word and 16#FF#),
       1 => BT.Octet (Shift_Right (Word, 8) and 16#FF#),
       2 => BT.Octet (Shift_Right (Word, 16) and 16#FF#),
       3 => BT.Octet (Shift_Right (Word, 24) and 16#FF#),
       4 => BT.Octet (Shift_Right (Word, 32) and 16#FF#),
       5 => BT.Octet (Shift_Right (Word, 40) and 16#FF#)])
   with
      Post => Pack_BD_Addr (Unpack_BD_Addr'Result) = (Word and 16#0000_FFFF_FFFF_FFFF#);

   function Pack_Adapter_Word
     (State            : BT.Adapter_State;
      Flags            : Unsigned_16;
      Discovered_Count : Natural;
      Connected_Count  : Natural;
      Radio            : BT.Radio_State := BT.Radio_Off;
      Epoch            : BT.State_Epoch := 0) return Unsigned_64
   is
     (Unsigned_64 (BT.Adapter_State'Pos (State))
      or Shift_Left (Unsigned_64 (Flags), 8)
      or Shift_Left (Unsigned_64 (Discovered_Count) and 16#FF#, 24)
      or Shift_Left (Unsigned_64 (Connected_Count) and 16#FF#, 32)
      or Shift_Left (Unsigned_64 (BT.Radio_State'Pos (Radio)) and 16#0F#, 40)
      or Shift_Left (Unsigned_64 (Epoch), 48))
   with
      Pre => Discovered_Count <= Max_Discovered_Devices
             and then Connected_Count <= Max_Discovered_Devices;

   function Adapter_State_Of (Word : Unsigned_64) return BT.Adapter_State is
     (if (Word and 16#FF#) <= Unsigned_64 (BT.Adapter_State'Pos (BT.Adapter_State'Last))
      then BT.Adapter_State'Val (Natural (Word and 16#FF#))
      else BT.Error_State);

   function Adapter_Flags_Of (Word : Unsigned_64) return Unsigned_16 is
     (Unsigned_16 (Shift_Right (Word, 8) and 16#FFFF#));

   function Discovered_Count_Of (Word : Unsigned_64) return Natural is
     (Natural (Shift_Right (Word, 24) and 16#FF#));

   function Connected_Count_Of (Word : Unsigned_64) return Natural is
     (Natural (Shift_Right (Word, 32) and 16#FF#));

   function Radio_State_Of (Word : Unsigned_64) return BT.Radio_State is
     (if (Shift_Right (Word, 40) and 16#0F#)
         <= Unsigned_64 (BT.Radio_State'Pos (BT.Radio_State'Last))
      then BT.Radio_State'Val (Natural (Shift_Right (Word, 40) and 16#0F#))
      else BT.Radio_Off);

   function State_Epoch_Of (Word : Unsigned_64) return BT.State_Epoch is
     (BT.State_Epoch (Shift_Right (Word, 48) and 16#FFFF#));

   function Pack_Controller_Word
     (VID     : BT.USB_Vendor_ID;
      PID     : BT.USB_Product_ID;
      Mfg     : BT.Manufacturer_ID;
      LMP_Sub : BT.LMP_Subversion_ID) return Unsigned_64
   is
     (Unsigned_64 (VID)
      or Shift_Left (Unsigned_64 (PID), 16)
      or Shift_Left (Unsigned_64 (Mfg), 32)
      or Shift_Left (Unsigned_64 (LMP_Sub), 48));

   function Pack_Device_Meta
     (Addr_Type : BT.BD_Addr_Type;
      RSSI      : BT.RSSI_dBm;
      CoD       : BT.Class_Of_Device;
      Flags     : Unsigned_16) return Unsigned_64
   is
     (Unsigned_64 (BT.BD_Addr_Type'Pos (Addr_Type))
      or Shift_Left (Unsigned_64 (Unsigned_8 (Integer (RSSI) mod 256)), 8)
      or Shift_Left (Unsigned_64 (CoD), 16)
      or Shift_Left (Unsigned_64 (Flags), 40));

   function Battery_To_Wire (B : BT.Optional_Battery) return Unsigned_8 is
     (if B.Known then Unsigned_8 (B.Percent) else BT.Battery_Unknown_Wire);

   function Battery_From_Wire (V : Unsigned_8) return BT.Optional_Battery is
     (if V <= 100 then (Known => True, Percent => BT.Battery_Level (V))
      else BT.No_Battery);

   function Pack_Profile_Meta
     (Profile  : BT.Profile_Kind;
      Handle   : BT.Conn_Handle;
      Name_Len : BT.Device_Name_Length;
      Battery  : BT.Optional_Battery    := BT.No_Battery;
      Category : BT.BLE_Device_Category := BT.BLE_Cat_Generic;
      Phase    : BT.Peer_Phase          := BT.Peer_Discovered) return Unsigned_64
   is
     (Unsigned_64 (BT.Profile_Kind'Pos (Profile))
      or Shift_Left (Unsigned_64 (Handle), 8)
      or Shift_Left (Unsigned_64 (Name_Len), 24)
      or Shift_Left (Unsigned_64 (Battery_To_Wire (Battery)), 32)
      or Shift_Left (Unsigned_64 (BT.BLE_Device_Category'Pos (Category)), 40)
      or Shift_Left (Unsigned_64 (BT.Peer_Phase'Pos (Phase)) and 16#0F#, 44));

   function Battery_Of (Profile_Word : Unsigned_64) return BT.Optional_Battery is
     (Battery_From_Wire (Unsigned_8 (Shift_Right (Profile_Word, 32) and 16#FF#)));

   function BLE_Category_Of (Profile_Word : Unsigned_64) return BT.BLE_Device_Category is
     (if (Shift_Right (Profile_Word, 40) and 16#0F#)
         <= Unsigned_64 (BT.BLE_Device_Category'Pos (BT.BLE_Device_Category'Last))
      then BT.BLE_Device_Category'Val (Natural (Shift_Right (Profile_Word, 40) and 16#0F#))
      else BT.BLE_Cat_Generic);

   function Peer_Phase_Of (Profile_Word : Unsigned_64) return BT.Peer_Phase is
     (if (Shift_Right (Profile_Word, 44) and 16#0F#)
         <= Unsigned_64 (BT.Peer_Phase'Pos (BT.Peer_Phase'Last))
      then BT.Peer_Phase'Val (Natural (Shift_Right (Profile_Word, 44) and 16#0F#))
      else BT.Peer_Discovered);

   function Pack_Battery_Triple
     (Primary, Left_Bud, Right_Bud, Case_Box : BT.Optional_Battery) return Unsigned_64
   is
     (Unsigned_64 (Battery_To_Wire (Primary))
      or Shift_Left (Unsigned_64 (Battery_To_Wire (Left_Bud)), 8)
      or Shift_Left (Unsigned_64 (Battery_To_Wire (Right_Bud)), 16)
      or Shift_Left (Unsigned_64 (Battery_To_Wire (Case_Box)), 24));

   function Pack_Env_Telemetry
     (Has_Temp : Boolean;
      Temp     : BT.Centi_Celsius;
      Has_Hum  : Boolean;
      Hum      : BT.Centi_Percent) return Unsigned_64
   is
     ((if Has_Temp then Unsigned_64 (1) else 0)
      or (if Has_Hum then Unsigned_64 (2) else 0)
      or Shift_Left
           (Unsigned_64
              (if Integer (Temp) < 0
               then Unsigned_16 (65_536 + Integer (Temp))
               else Unsigned_16 (Temp)),
            16)
      or Shift_Left (Unsigned_64 (Unsigned_16 (Hum)), 32));

   function Pack_Air_Telemetry
     (Has_CO2      : Boolean;
      CO2          : BT.CO2_PPM;
      Has_Pressure : Boolean;
      Pressure     : BT.Deci_Hectopascals;
      AQ           : BT.Air_Quality_Level;
      Age          : BT.Sensor_Age_Seconds) return Unsigned_64
   is
     (Unsigned_64 (CO2)
      or Shift_Left (Unsigned_64 (Pressure), 16)
      or Shift_Left (Unsigned_64 (BT.Air_Quality_Level'Enum_Rep (AQ)), 32)
      or (if Has_CO2 then Shift_Left (Unsigned_64 (1), 36) else 0)
      or (if Has_Pressure then Shift_Left (Unsigned_64 (1), 37) else 0)
      or Shift_Left (Unsigned_64 (Age), 40));

   function Has_CO2_Of (Air_Word : Unsigned_64) return Boolean is
     ((Shift_Right (Air_Word, 36) and 1) /= 0);

   function CO2_Of (Air_Word : Unsigned_64) return BT.CO2_PPM is
     (BT.CO2_PPM (Air_Word and 16#FFFF#));

   function Has_Pressure_Of (Air_Word : Unsigned_64) return Boolean is
     ((Shift_Right (Air_Word, 37) and 1) /= 0);

   function Pressure_Of (Air_Word : Unsigned_64) return BT.Deci_Hectopascals is
     (BT.Deci_Hectopascals (Shift_Right (Air_Word, 16) and 16#FFFF#));

   function Air_Quality_Of (Air_Word : Unsigned_64) return BT.Air_Quality_Level is
     (case (Shift_Right (Air_Word, 32) and 16#0F#) is
         when 1 => BT.AQ_Green,
         when 2 => BT.AQ_Amber,
         when 3 => BT.AQ_Red,
         when others => BT.AQ_Unknown);

   function Age_Seconds_Of (Air_Word : Unsigned_64) return BT.Sensor_Age_Seconds is
     (BT.Sensor_Age_Seconds (Shift_Right (Air_Word, 40) and 16#FFFF#));

   function Pack_Mfg_Header
     (Has_Mfg : Boolean;
      Company : Unsigned_16;
      Length  : BT.Mfg_Data_Length) return Unsigned_64
   is
     (Unsigned_64 (Company)
      or Shift_Left (Unsigned_64 (Length), 16)
      or (if Has_Mfg then Shift_Left (Unsigned_64 (1), 24) else 0));

   function Has_Mfg_Of (Word : Unsigned_64) return Boolean is
     ((Shift_Right (Word, 24) and 1) /= 0);

   function Mfg_Company_Of (Word : Unsigned_64) return Unsigned_16 is
     (Unsigned_16 (Word and 16#FFFF#));

   function Mfg_Length_Of (Word : Unsigned_64) return BT.Mfg_Data_Length is
     (if Natural (Shift_Right (Word, 16) and 16#FF#) <= BT.Max_Mfg_Data_Bytes
      then BT.Mfg_Data_Length (Shift_Right (Word, 16) and 16#FF#)
      else BT.Max_Mfg_Data_Bytes);

   function Pack_Mfg_Octets
     (Data  : BT.Mfg_Data_Array;
      First : Positive) return Unsigned_64
   is
     (Unsigned_64 (Data (First))
      or Shift_Left (Unsigned_64 (Data (First + 1)), 8)
      or Shift_Left (Unsigned_64 (Data (First + 2)), 16)
      or Shift_Left (Unsigned_64 (Data (First + 3)), 24)
      or Shift_Left (Unsigned_64 (Data (First + 4)), 32)
      or Shift_Left (Unsigned_64 (Data (First + 5)), 40)
      or Shift_Left (Unsigned_64 (Data (First + 6)), 48)
      or Shift_Left (Unsigned_64 (Data (First + 7)), 56))
   with Pre => First in 1 | 9 | 17;

   function Mfg_Octet_Of
     (Word   : Unsigned_64;
      Offset : Natural) return BT.Octet
   is
     (BT.Octet (Shift_Right (Word, Offset * 8) and 16#FF#))
   with Pre => Offset <= 7;

end CuBit.Bluetooth_Protocol;
