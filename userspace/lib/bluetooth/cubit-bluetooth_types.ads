------------------------------------------------------------------------------
--  CuBit Bluetooth Stack
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Strong, distinct Ada types for the native CuBitOS Bluetooth protocol stack.
--
--  @description
--  Pure SPARK foundational type definitions shared by xhci.drv's thin USB HCI
--  transport, devmgr.svc, bluetooth.svc, and all protocol codecs (HCI, L2CAP,
--  SDP, AVDTP/SBC, HIDP). Distinct scalar/modular types enforce protocol and
--  unit boundaries at compile time and under GNATprove Level 2.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package CuBit.Bluetooth_Types with
   Pure,
   SPARK_Mode => On
is
   ---------------------------------------------------------------------------
   --  Wire Octets & Bounded Buffers
   ---------------------------------------------------------------------------
   type Octet is new Unsigned_8;
   type Octet_Array is array (Positive range <>) of Octet;

   Max_HCI_Command_Bytes : constant := 258;   --  3-byte header + 255 params
   Max_HCI_Event_Bytes   : constant := 257;   --  2-byte header + 255 params
   Max_ACL_Packet_Bytes  : constant := 1028;  --  4-byte header + 1024 payload
   Max_L2CAP_PDU_Bytes   : constant := 1024;
   Max_SDP_PDU_Bytes     : constant := 512;
   Max_AVDTP_Packet_Bytes : constant := 1024;
   Max_HID_Report_Bytes  : constant := 64;

   subtype HCI_Command_Length is Natural range 0 .. Max_HCI_Command_Bytes;
   subtype HCI_Event_Length   is Natural range 0 .. Max_HCI_Event_Bytes;
   subtype ACL_Packet_Length  is Natural range 0 .. Max_ACL_Packet_Bytes;

   ---------------------------------------------------------------------------
   --  Bluetooth Device Address (6-byte BD_ADDR, little-endian on wire)
   ---------------------------------------------------------------------------
   type BD_Addr_Index is range 0 .. 5;
   type BD_Addr is array (BD_Addr_Index) of Octet;

   Null_BD_Addr : constant BD_Addr := [others => 0];

   function Is_Zero (Addr : BD_Addr) return Boolean is
     (for all I in BD_Addr_Index => Addr (I) = 0);

   type BD_Addr_Type is
     (Public_Address,
      Random_Address,
      Public_Identity,
      Random_Identity);

   ---------------------------------------------------------------------------
   --  USB Controller & Bluetooth Manufacturer Identities
   ---------------------------------------------------------------------------
   type USB_Vendor_ID  is new Unsigned_16;
   type USB_Product_ID is new Unsigned_16;
   type Manufacturer_ID is new Unsigned_16;
   type LMP_Subversion_ID is new Unsigned_16;
   type HCI_Version_Code is new Unsigned_8;
   type LMP_Version_Code is new Unsigned_8;

   VID_None    : constant USB_Vendor_ID  := 0;
   PID_None    : constant USB_Product_ID := 0;
   VID_Realtek : constant USB_Vendor_ID  := 16#0BDA#;
   VID_IMC     : constant USB_Vendor_ID  := 16#13D3#;  --  AzureWave / IMC (Lenovo OEM)
   VID_LiteOn  : constant USB_Vendor_ID  := 16#04CA#;  --  Lite-On (Lenovo OEM)
   VID_Foxconn : constant USB_Vendor_ID  := 16#0489#;  --  Foxconn (Lenovo OEM)

   Mfg_Unknown  : constant Manufacturer_ID := 16#0000#;
   Mfg_Intel    : constant Manufacturer_ID := 16#0002#;
   Mfg_CSR      : constant Manufacturer_ID := 16#000A#;
   Mfg_Broadcom : constant Manufacturer_ID := 16#000F#;
   Mfg_Realtek  : constant Manufacturer_ID := 16#005D#;

   ---------------------------------------------------------------------------
   --  HCI Connection Handle (12-bit, Core Spec Vol 4 Part E §5.4.2)
   ---------------------------------------------------------------------------
   type Conn_Handle is range 0 .. 16#0FFF#;
   subtype Active_Conn_Handle is Conn_Handle range 16#0000# .. 16#0EFF#;
   No_Conn_Handle : constant Conn_Handle := 16#0FFF#;

   function Is_Valid_Handle (H : Conn_Handle) return Boolean is
     (H in Active_Conn_Handle);

   ---------------------------------------------------------------------------
   --  HCI Command Opcodes (6-bit OGF + 10-bit OCF)
   ---------------------------------------------------------------------------
   type HCI_OGF is range 0 .. 63;
   type HCI_OCF is range 0 .. 1023;
   type HCI_Opcode is new Unsigned_16;

   function Make_Opcode (OGF : HCI_OGF; OCF : HCI_OCF) return HCI_Opcode is
     (HCI_Opcode (Shift_Left (Unsigned_16 (OGF), 10) or Unsigned_16 (OCF)));

   function OGF_Of (Op : HCI_Opcode) return HCI_OGF is
     (HCI_OGF (Shift_Right (Unsigned_16 (Op), 10) and 16#3F#));

   function OCF_Of (Op : HCI_Opcode) return HCI_OCF is
     (HCI_OCF (Unsigned_16 (Op) and 16#03FF#));

   OGF_Link_Control    : constant HCI_OGF := 16#01#;
   OGF_Link_Policy     : constant HCI_OGF := 16#02#;
   OGF_Controller_BB   : constant HCI_OGF := 16#03#;
   OGF_Info_Params     : constant HCI_OGF := 16#04#;
   OGF_Status_Params   : constant HCI_OGF := 16#05#;
   OGF_LE_Controller   : constant HCI_OGF := 16#08#;
   OGF_Vendor_Specific : constant HCI_OGF := 16#3F#;

   Op_None                       : constant HCI_Opcode := 16#0000#;
   Op_Inquiry                    : constant HCI_Opcode := 16#0401#;
   Op_Inquiry_Cancel             : constant HCI_Opcode := 16#0402#;
   Op_Create_Connection          : constant HCI_Opcode := 16#0405#;
   Op_Disconnect                 : constant HCI_Opcode := 16#0406#;
   Op_Create_Connection_Cancel   : constant HCI_Opcode := 16#0408#;
   Op_Accept_Connection_Request  : constant HCI_Opcode := 16#0409#;
   Op_Link_Key_Request_Reply     : constant HCI_Opcode := 16#040B#;
   Op_Link_Key_Request_Neg_Reply : constant HCI_Opcode := 16#040C#;
   Op_Auth_Requested             : constant HCI_Opcode := 16#0411#;
   Op_Set_Conn_Encryption        : constant HCI_Opcode := 16#0413#;
   Op_Remote_Name_Request        : constant HCI_Opcode := 16#0419#;
   Op_IO_Cap_Request_Reply       : constant HCI_Opcode := 16#042B#;
   Op_User_Confirm_Reply         : constant HCI_Opcode := 16#042C#;
   Op_User_Confirm_Neg_Reply     : constant HCI_Opcode := 16#042D#;
   Op_IO_Cap_Request_Neg_Reply   : constant HCI_Opcode := 16#0434#;
   Op_Set_Event_Mask             : constant HCI_Opcode := 16#0C01#;
   Op_Reset                      : constant HCI_Opcode := 16#0C03#;
   Op_Write_Local_Name           : constant HCI_Opcode := 16#0C13#;
   Op_Write_Scan_Enable          : constant HCI_Opcode := 16#0C1A#;
   Op_Write_Class_Of_Device      : constant HCI_Opcode := 16#0C24#;
   Op_Write_Inquiry_Mode         : constant HCI_Opcode := 16#0C45#;
   Op_Write_Simple_Pairing_Mode  : constant HCI_Opcode := 16#0C56#;
   Op_Write_LE_Host_Support      : constant HCI_Opcode := 16#0C6D#;
   Op_Read_Local_Version         : constant HCI_Opcode := 16#1001#;
   Op_Read_Buffer_Size           : constant HCI_Opcode := 16#1005#;
   Op_Read_BD_Addr               : constant HCI_Opcode := 16#1009#;
   Op_LE_Set_Event_Mask          : constant HCI_Opcode := 16#2001#;
   Op_LE_Read_Buffer_Size        : constant HCI_Opcode := 16#2002#;
   Op_LE_Set_Scan_Parameters     : constant HCI_Opcode := 16#200B#;
   Op_LE_Set_Scan_Enable         : constant HCI_Opcode := 16#200C#;
   Op_LE_Create_Connection       : constant HCI_Opcode := 16#200D#;
   Op_LE_Create_Connection_Cancel : constant HCI_Opcode := 16#200E#;

   --  Realtek btrtl vendor-specific HCI opcodes (OGF = 0x3F).
   Op_RTL_Download_Fragment      : constant HCI_Opcode := 16#FC20#;
   Op_RTL_Read_Chip_Type         : constant HCI_Opcode := 16#FC61#;
   Op_RTL_Drop_Firmware          : constant HCI_Opcode := 16#FC66#;
   Op_RTL_Read_ROM_Version       : constant HCI_Opcode := 16#FC6D#;

   ---------------------------------------------------------------------------
   --  HCI Event & Status Codes
   ---------------------------------------------------------------------------
   type HCI_Event_Code is new Unsigned_8;
   type HCI_Status     is new Unsigned_8;

   Evt_Inquiry_Complete          : constant HCI_Event_Code := 16#01#;
   Evt_Inquiry_Result            : constant HCI_Event_Code := 16#02#;
   Evt_Connection_Complete       : constant HCI_Event_Code := 16#03#;
   Evt_Connection_Request        : constant HCI_Event_Code := 16#04#;
   Evt_Disconnection_Complete    : constant HCI_Event_Code := 16#05#;
   Evt_Auth_Complete             : constant HCI_Event_Code := 16#06#;
   Evt_Remote_Name_Complete      : constant HCI_Event_Code := 16#07#;
   Evt_Encryption_Change         : constant HCI_Event_Code := 16#08#;
   Evt_Command_Complete          : constant HCI_Event_Code := 16#0E#;
   Evt_Command_Status            : constant HCI_Event_Code := 16#0F#;
   Evt_Hardware_Error            : constant HCI_Event_Code := 16#10#;
   Evt_Num_Completed_Packets     : constant HCI_Event_Code := 16#13#;
   Evt_Link_Key_Request          : constant HCI_Event_Code := 16#17#;
   Evt_Link_Key_Notification     : constant HCI_Event_Code := 16#18#;
   Evt_Data_Buffer_Overflow      : constant HCI_Event_Code := 16#1A#;
   Evt_Inquiry_Result_RSSI       : constant HCI_Event_Code := 16#22#;
   Evt_Extended_Inquiry_Result   : constant HCI_Event_Code := 16#2F#;
   Evt_IO_Cap_Request            : constant HCI_Event_Code := 16#31#;
   Evt_IO_Cap_Response           : constant HCI_Event_Code := 16#32#;
   Evt_User_Confirm_Request      : constant HCI_Event_Code := 16#33#;
   Evt_Simple_Pairing_Complete   : constant HCI_Event_Code := 16#36#;
   Evt_LE_Meta                   : constant HCI_Event_Code := 16#3E#;

   LE_Subevent_Conn_Complete     : constant Octet := 16#01#;
   LE_Subevent_Adv_Report        : constant Octet := 16#02#;
   LE_Subevent_Enh_Conn_Complete : constant Octet := 16#0A#;

   HCI_Success                   : constant HCI_Status := 16#00#;
   HCI_Unknown_Command           : constant HCI_Status := 16#01#;
   HCI_Unknown_Connection        : constant HCI_Status := 16#02#;
   HCI_Hardware_Failure          : constant HCI_Status := 16#03#;
   HCI_Page_Timeout              : constant HCI_Status := 16#04#;
   HCI_Auth_Failure              : constant HCI_Status := 16#05#;
   HCI_Command_Disallowed        : constant HCI_Status := 16#0C#;

   ---------------------------------------------------------------------------
   --  ACL Flags, Radio & Device Classification Types
   ---------------------------------------------------------------------------
   type Packet_Boundary_Flag is
     (First_Non_Flushable,
      Continuing_Fragment,
      First_Auto_Flushable,
      Complete_L2CAP_PDU);

   type Broadcast_Flag is
     (Point_To_Point,
      Active_Peripheral_Broadcast,
      Reserved_Broadcast);

   type Class_Of_Device is range 0 .. 16#FF_FFFF#;
   type RSSI_dBm        is range -128 .. 127;

   ---------------------------------------------------------------------------
   --  BLE Battery, Environmental Telemetry, GAP Appearance & GATT Types
   ---------------------------------------------------------------------------
   type Battery_Level is range 0 .. 100;
   Battery_Unknown_Wire : constant Unsigned_8 := 16#FF#;

   type Optional_Battery is record
      Known   : Boolean       := False;
      Percent : Battery_Level := 0;
   end record;

   No_Battery : constant Optional_Battery := (Known => False, Percent => 0);

   --  Fixed-point environmental units (0.01 deg C, 0.01 % RH, ppm, 0.1 hPa).
   type Centi_Celsius     is range -5_000 .. 12_500;
   type Centi_Percent     is range 0 .. 10_000;
   type Millivolts        is range 0 .. 65_535;
   type CO2_PPM           is range 0 .. 65_535;
   type Deci_Hectopascals is range 0 .. 65_535;
   type Sensor_Age_Seconds is range 0 .. 65_535;

   type Air_Quality_Level is (AQ_Unknown, AQ_Green, AQ_Amber, AQ_Red);
   for Air_Quality_Level use
     (AQ_Unknown => 0, AQ_Green => 1, AQ_Amber => 2, AQ_Red => 3);

   Max_Mfg_Data_Bytes : constant := 24;
   subtype Mfg_Data_Length is Natural range 0 .. Max_Mfg_Data_Bytes;
   type Mfg_Data_Array is array (1 .. Max_Mfg_Data_Bytes) of Octet;

   type GAP_Appearance is new Unsigned_16;
   Appearance_Unknown    : constant GAP_Appearance := 16#0000#;
   Appearance_Watch      : constant GAP_Appearance := 16#00C0#;
   Appearance_HID_Base   : constant GAP_Appearance := 16#03C0#;
   Appearance_Keyboard   : constant GAP_Appearance := 16#03C1#;
   Appearance_Mouse      : constant GAP_Appearance := 16#03C2#;
   Appearance_Joystick   : constant GAP_Appearance := 16#03C3#;
   Appearance_Gamepad    : constant GAP_Appearance := 16#03C4#;
   Appearance_Sensor     : constant GAP_Appearance := 16#0540#;
   Appearance_Earbud     : constant GAP_Appearance := 16#0841#;
   Appearance_Headset    : constant GAP_Appearance := 16#0842#;
   Appearance_Headphones : constant GAP_Appearance := 16#0843#;
   Appearance_Speaker    : constant GAP_Appearance := 16#0844#;

   type BLE_Device_Category is
     (BLE_Cat_Generic,
      BLE_Cat_Audio,
      BLE_Cat_Keyboard,
      BLE_Cat_Mouse,
      BLE_Cat_Gamepad,
      BLE_Cat_Sensor,
      BLE_Cat_Tracker,
      BLE_Cat_Watch);

   type GATT_Handle is new Unsigned_16;
   subtype Active_GATT_Handle is GATT_Handle range 16#0001# .. 16#FFFF#;
   No_GATT_Handle : constant GATT_Handle := 16#0000#;

   type GATT_UUID16 is new Unsigned_16;
   UUID_Primary_Service   : constant GATT_UUID16 := 16#2800#;
   UUID_Characteristic    : constant GATT_UUID16 := 16#2803#;
   UUID_CCCD              : constant GATT_UUID16 := 16#2902#;
   UUID_Service_Dev_Info  : constant GATT_UUID16 := 16#180A#;
   UUID_Service_HeartRate : constant GATT_UUID16 := 16#180D#;
   UUID_Service_Battery   : constant GATT_UUID16 := 16#180F#;
   UUID_Service_HID       : constant GATT_UUID16 := 16#1812#;
   UUID_Service_Env_Sense : constant GATT_UUID16 := 16#181A#;
   UUID_Service_Audio     : constant GATT_UUID16 := 16#184E#;
   UUID_Service_BTHome    : constant GATT_UUID16 := 16#FCD2#;
   UUID_Service_Aranet    : constant GATT_UUID16 := 16#FCE0#;
   UUID_Service_Tile      : constant GATT_UUID16 := 16#FEED#;
   UUID_Service_SmartTag  : constant GATT_UUID16 := 16#FD5A#;
   UUID_Service_FMDN      : constant GATT_UUID16 := 16#FEAA#;
   UUID_Char_Battery_Lvl  : constant GATT_UUID16 := 16#2A19#;
   UUID_Char_HID_Boot_Kbd : constant GATT_UUID16 := 16#2A22#;
   UUID_Char_HID_Boot_Mse : constant GATT_UUID16 := 16#2A33#;
   UUID_Char_HID_Ctrl_Pt  : constant GATT_UUID16 := 16#2A4C#;
   UUID_Char_HID_Report   : constant GATT_UUID16 := 16#2A4D#;
   UUID_Char_HID_Proto    : constant GATT_UUID16 := 16#2A4E#;

   --  CuBit Desktop/Workstation Class of Device:
   --  Major Service = Audio + Object Transfer (0x28), Major Device = Computer (0x01),
   --  Minor = Desktop/Laptop (0x0C) -> 0x28010C.
   CoD_CuBit_Workstation : constant Class_Of_Device := 16#28010C#;

   ---------------------------------------------------------------------------
   --  L2CAP Identifiers, PSMs & MTUs (Core Spec Vol 3 Part A)
   ---------------------------------------------------------------------------
   type L2CAP_CID is new Unsigned_16;
   subtype Dynamic_CID is L2CAP_CID range 16#0040# .. 16#FFFF#;

   CID_Null           : constant L2CAP_CID := 16#0000#;
   CID_Signaling      : constant L2CAP_CID := 16#0001#;
   CID_Connectionless : constant L2CAP_CID := 16#0002#;
   CID_ATT            : constant L2CAP_CID := 16#0004#;
   CID_LE_Signaling   : constant L2CAP_CID := 16#0005#;
   CID_SMP            : constant L2CAP_CID := 16#0006#;

   type L2CAP_PSM is new Unsigned_16;

   PSM_None          : constant L2CAP_PSM := 16#0000#;
   PSM_SDP           : constant L2CAP_PSM := 16#0001#;
   PSM_RFCOMM        : constant L2CAP_PSM := 16#0003#;
   PSM_HID_Control   : constant L2CAP_PSM := 16#0011#;
   PSM_HID_Interrupt : constant L2CAP_PSM := 16#0013#;
   PSM_AVCTP         : constant L2CAP_PSM := 16#0017#;
   PSM_AVDTP         : constant L2CAP_PSM := 16#0019#;

   type L2CAP_MTU is range 48 .. 65_535;
   Default_L2CAP_MTU : constant L2CAP_MTU := 672;

   type L2CAP_Signal_ID is range 1 .. 255;

   ---------------------------------------------------------------------------
   --  SDP 16-bit Service & Protocol UUIDs
   ---------------------------------------------------------------------------
   type SDP_UUID16 is new Unsigned_16;

   UUID_SDP            : constant SDP_UUID16 := 16#0001#;
   UUID_RFCOMM         : constant SDP_UUID16 := 16#0003#;
   UUID_AVCTP          : constant SDP_UUID16 := 16#0017#;
   UUID_AVDTP          : constant SDP_UUID16 := 16#0019#;
   UUID_L2CAP          : constant SDP_UUID16 := 16#0100#;
   UUID_Audio_Source   : constant SDP_UUID16 := 16#110A#;
   UUID_Audio_Sink     : constant SDP_UUID16 := 16#110B#;
   UUID_AVRCP_Target   : constant SDP_UUID16 := 16#110C#;
   UUID_Advanced_Audio : constant SDP_UUID16 := 16#110D#;
   UUID_AVRCP          : constant SDP_UUID16 := 16#110E#;
   UUID_HFP_Handsfree  : constant SDP_UUID16 := 16#111E#;
   UUID_HFP_Audio_GW   : constant SDP_UUID16 := 16#111F#;
   UUID_HID            : constant SDP_UUID16 := 16#1124#;
   UUID_PnP_Info       : constant SDP_UUID16 := 16#1200#;

   ---------------------------------------------------------------------------
   --  RFCOMM Strongly Typed Channel & DLCI Identifiers (TS 07.10 / RFCOMM 1.2)
   ---------------------------------------------------------------------------
   type RFCOMM_Channel_Number is range 0 .. 30;
   subtype Active_RFCOMM_Channel is RFCOMM_Channel_Number range 1 .. 30;
   No_RFCOMM_Channel : constant RFCOMM_Channel_Number := 0;

   type RFCOMM_DLCI is range 0 .. 61;
   DLCI_Control : constant RFCOMM_DLCI := 0;

   ---------------------------------------------------------------------------
   --  AVDTP / A2DP / SBC Strongly Typed Parameters
   ---------------------------------------------------------------------------
   type AVDTP_SEID     is range 1 .. 62;
   type AVDTP_Tx_Label is range 0 .. 15;

   type SBC_Sample_Rate is (Rate_16000, Rate_32000, Rate_44100, Rate_48000);
   type SBC_Channel_Mode is (SBC_Mono, SBC_Dual_Channel, SBC_Stereo, SBC_Joint_Stereo);
   type SBC_Blocks is (Blocks_4, Blocks_8, Blocks_12, Blocks_16);
   type SBC_Subbands is (Subbands_4, Subbands_8);
   type SBC_Alloc_Method is (Alloc_Loudness, Alloc_SNR);
   type SBC_Bitpool is range 2 .. 250;

   ---------------------------------------------------------------------------
   --  Secure Simple Pairing (SSP) Strongly Typed Parameters
   ---------------------------------------------------------------------------
   type IO_Capability is
     (IO_Display_Only,
      IO_Display_Yes_No,
      IO_Keyboard_Only,
      IO_No_Input_No_Output);

   type Auth_Requirements is
     (Auth_No_Bonding,
      Auth_No_Bonding_MITM,
      Auth_Dedicated_Bonding,
      Auth_Dedicated_Bonding_MITM,
      Auth_General_Bonding,
      Auth_General_Bonding_MITM);

   type Link_Key_Type is
     (Key_Combination,
      Key_Local_Unit,
      Key_Remote_Unit,
      Key_Debug_Combination,
      Key_Unauth_P192,
      Key_Auth_P192,
      Key_Changed_Combination,
      Key_Unauth_P256,
      Key_Auth_P256);

   type Numeric_Passkey is range 0 .. 999_999;

   ---------------------------------------------------------------------------
   --  Link Key / LTK Sensitive Material (128-bit)
   ---------------------------------------------------------------------------
   type Link_Key_Index is range 1 .. 16;
   type Link_Key_Bytes is array (Link_Key_Index) of Octet;

   Zero_Link_Key : constant Link_Key_Bytes := [others => 0];

   procedure Clear_Link_Key (Key : out Link_Key_Bytes)
   with
      Global => null,
      Post   => (for all I in Link_Key_Index => Key (I) = 0);

   --  BLE Identity Resolving Key (128-bit, Core Spec Vol 3 Part H §2.2.2).
   type IRK_Index is range 1 .. 16;
   type IRK_Bytes is array (IRK_Index) of Octet;

   Zero_IRK : constant IRK_Bytes := [others => 0];

   function Is_Zero_IRK (Key : IRK_Bytes) return Boolean is
     (for all I in IRK_Index => Key (I) = 0);

   procedure Clear_IRK (Key : out IRK_Bytes)
   with
      Global => null,
      Post   => (for all I in IRK_Index => Key (I) = 0);

   ---------------------------------------------------------------------------
   --  Common Codec Outcomes, Bounded Names & Service States
   ---------------------------------------------------------------------------
   type Decode_Status is
     (OK,
      Truncated,
      Malformed,
      Unsupported,
      Buffer_Too_Small);

   Max_Device_Name_Length : constant := 48;
   subtype Device_Name_Length is Natural range 0 .. Max_Device_Name_Length;

   type Device_Name is record
      Length : Device_Name_Length := 0;
      Text   : String (1 .. Max_Device_Name_Length) := [others => ' '];
   end record;

   Empty_Device_Name : constant Device_Name :=
     (Length => 0, Text => [others => ' ']);

   type Adapter_State is
     (No_Adapter,
      Probing,
      Patching_Firmware,
      Initializing,
      Ready,
      Scanning,
      Error_State);
   for Adapter_State use
     (No_Adapter        => 0,
      Probing           => 1,
      Patching_Firmware => 2,
      Initializing      => 3,
      Ready             => 4,
      Scanning          => 5,
      Error_State       => 6);

   --  Authoritative Radio Arbiter FSM state exposed over IPC for stateless UIs.
   type Radio_State is
     (Radio_Off,
      Radio_Initializing,
      Radio_Idle,
      Radio_Scanning,
      Radio_Sniffing_BLE,
      Radio_Connecting,
      Radio_Pairing);
   for Radio_State use
     (Radio_Off          => 0,
      Radio_Initializing => 1,
      Radio_Idle         => 2,
      Radio_Scanning     => 3,
      Radio_Sniffing_BLE => 4,
      Radio_Connecting   => 5,
      Radio_Pairing      => 6);

   --  Authoritative per-peer connection phase exposed over IPC so Settings
   --  and Deskbar remain 100% stateless projections of bluetooth.svc.
   type Peer_Phase is
     (Peer_Discovered,
      Peer_Pairing,
      Peer_Paired,
      Peer_Connecting,
      Peer_Configuring_Audio,
      Peer_Connected_Audio,
      Peer_Audio_Suspended,
      Peer_Connected_HID,
      Peer_Connected_Generic,
      Peer_Failed);
   for Peer_Phase use
     (Peer_Discovered        => 0,
      Peer_Pairing           => 1,
      Peer_Paired            => 2,
      Peer_Connecting        => 3,
      Peer_Configuring_Audio => 4,
      Peer_Connected_Audio   => 5,
      Peer_Audio_Suspended   => 6,
      Peer_Connected_HID     => 7,
      Peer_Connected_Generic => 8,
      Peer_Failed            => 9);

   --  Monotonic wrapping state-change counter incremented on every FSM transition.
   type State_Epoch is mod 2 ** 16;

   --  Strongly typed monotonic timestamps & bounded watchdog durations (ms).
   type Timestamp_Ms is new Unsigned_64;
   type Duration_Ms  is range 0 .. 3_600_000;

   type Profile_Kind is
     (Profile_None,
      Profile_A2DP_Sink,
      Profile_HID_Keyboard,
      Profile_HID_Mouse,
      Profile_HID_Combo,
      Profile_LE_HOGP);
   for Profile_Kind use
     (Profile_None         => 0,
      Profile_A2DP_Sink    => 1,
      Profile_HID_Keyboard => 2,
      Profile_HID_Mouse    => 3,
      Profile_HID_Combo    => 4,
      Profile_LE_HOGP      => 5);

   ---------------------------------------------------------------------------
   --  Little-Endian Wire Helpers (Pure SPARK)
   ---------------------------------------------------------------------------
   function Read_LE16 (Lo, Hi : Octet) return Unsigned_16 is
     (Unsigned_16 (Lo) or Shift_Left (Unsigned_16 (Hi), 8));

   function LE16_Lo (V : Unsigned_16) return Octet is
     (Octet (V and 16#00FF#));

   function LE16_Hi (V : Unsigned_16) return Octet is
     (Octet (Shift_Right (V, 8) and 16#00FF#));

   function Read_BE16 (Hi, Lo : Octet) return Unsigned_16 is
     (Shift_Left (Unsigned_16 (Hi), 8) or Unsigned_16 (Lo));

end CuBit.Bluetooth_Types;
