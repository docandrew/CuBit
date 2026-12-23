------------------------------------------------------------------------------
--  CuBit Bluetooth Stack
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure SPARK Bluetooth HCI packet codec, event decoders, ACL framing, and
--  Realtek RTL8852BE / btrtl vendor firmware fragment encoder.
--
--  @description
--  Implements Bluetooth Core Specification Vol 4, Part E (HCI Functional
--  Specification) packet encoding/decoding without dynamic allocation or
--  raw pointer arithmetic, proved at GNATprove Level 2 (0 unproved VCs,
--  0 pragma Assume).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Bluetooth_Types; use CuBit.Bluetooth_Types;
with CuBit.Bluetooth_BLE;

package CuBit.Bluetooth_HCI with
   SPARK_Mode => On
is
   ---------------------------------------------------------------------------
   --  HCI Command Packet Buffer (3-byte header + up to 255 parameter bytes)
   ---------------------------------------------------------------------------
   subtype HCI_Param_Length is Natural range 0 .. 255;

   type HCI_Command_Packet is record
      Length : HCI_Command_Length := 0;
      Data   : Octet_Array (1 .. Max_HCI_Command_Bytes) := [others => 0];
   end record;

   procedure Encode_Command
     (Opcode : HCI_Opcode;
      Params : Octet_Array;
      Packet : out HCI_Command_Packet;
      Status : out Decode_Status)
   with
      Global => null,
      Post   => (if Status = OK then
                   Packet.Length = 3 + Params'Length
                   and then Packet.Length in 3 .. Max_HCI_Command_Bytes
                   and then Packet.Data (1) = LE16_Lo (Unsigned_16 (Opcode))
                   and then Packet.Data (2) = LE16_Hi (Unsigned_16 (Opcode))
                   and then Natural (Packet.Data (3)) = Params'Length
                 else
                   Packet.Length = 0);

   --  Typed standard HCI command builders (always succeed, exact lengths).
   procedure Build_Reset (Packet : out HCI_Command_Packet)
   with Global => null, Post => Packet.Length = 3;

   procedure Build_Read_Local_Version (Packet : out HCI_Command_Packet)
   with Global => null, Post => Packet.Length = 3;

   procedure Build_Read_BD_Addr (Packet : out HCI_Command_Packet)
   with Global => null, Post => Packet.Length = 3;

   procedure Build_Read_Buffer_Size (Packet : out HCI_Command_Packet)
   with Global => null, Post => Packet.Length = 3;

   --  Bluetooth Core Spec Vol 4 Part E §7.3.1 HCI_Set_Event_Mask:
   --  Bits 0..44 (standard BR/EDR), 45 (Remote Ext Features), 46 (Extended
   --  Inquiry Result 0x2F), 47 (Enc Key Refresh), 48..53 (SSP: IO Cap Req/Resp,
   --  User Confirm/Passkey/OOB, Simple Pairing Complete), 55 (Link Supervision),
   --  56 (Enhanced Flush), 58..60 (Passkey/Keypress/Host Features), 61 (LE Meta).
   --  Reserved bits (54, 57, 62, 63) are strictly zero.
   Default_Event_Mask : constant Unsigned_64 := 16#3DBF_FFFF_FFFF_FFFF#;

   procedure Build_Set_Event_Mask
     (Mask   : Unsigned_64;
      Packet : out HCI_Command_Packet)
   with Global => null, Post => Packet.Length = 11;

   procedure Build_Write_Simple_Pairing_Mode
     (Enabled : Boolean;
      Packet  : out HCI_Command_Packet)
   with Global => null, Post => Packet.Length = 4;

   procedure Build_Write_Inquiry_Mode
     (Extended_With_RSSI : Boolean;
      Packet             : out HCI_Command_Packet)
   with Global => null, Post => Packet.Length = 4;

   procedure Build_Write_Class_Of_Device
     (CoD    : Class_Of_Device;
      Packet : out HCI_Command_Packet)
   with Global => null, Post => Packet.Length = 6;

   procedure Build_Write_Local_Name
     (Name   : String;
      Packet : out HCI_Command_Packet)
   with Global => null, Post => Packet.Length = 251;

   type Scan_Enable_Mode is (Scan_Disabled, Inquiry_Only, Page_Only, Inquiry_And_Page);

   procedure Build_Write_Scan_Enable
     (Mode   : Scan_Enable_Mode;
      Packet : out HCI_Command_Packet)
   with Global => null, Post => Packet.Length = 4;

   --  BR/EDR Inquiry (GIAC 0x9E8B33, Duration_Units = 1..48 * 1.28 s).
   subtype Inquiry_Duration_Units is Positive range 1 .. 48;

   procedure Build_Inquiry
     (Duration_Units : Inquiry_Duration_Units;
      Max_Responses  : Octet;
      Packet         : out HCI_Command_Packet)
   with Global => null, Post => Packet.Length = 8;

   procedure Build_Inquiry_Cancel (Packet : out HCI_Command_Packet)
   with Global => null, Post => Packet.Length = 3;

   --  BR/EDR Remote Name Request (0x0419): queries the user-friendly name of
   --  a discovered Classic device whose Extended Inquiry Response lacked one.
   procedure Build_Remote_Name_Request
     (Peer   : BD_Addr;
      Packet : out HCI_Command_Packet)
   with Global => null, Post => Packet.Length = 13;

   --  Core Spec Vol 4 Part E §7.8.1 HCI_LE_Set_Event_Mask:
   --  Bits 0..9 cover LE Connection Complete (0x01), Advertising Report (0x02),
   --  Connection Update (0x03), Read Remote Features (0x04), LTK Req (0x05),
   --  Enhanced Connection Complete (0x0A).
   Default_LE_Event_Mask : constant Unsigned_64 := 16#0000_0000_0000_03FF#;

   procedure Build_LE_Set_Event_Mask
     (Mask   : Unsigned_64;
      Packet : out HCI_Command_Packet)
   with Global => null, Post => Packet.Length = 11;

   procedure Build_LE_Read_Buffer_Size (Packet : out HCI_Command_Packet)
   with Global => null, Post => Packet.Length = 3;

   --  BLE Passive/Active Scan Parameters & Enable.
   subtype LE_Scan_Interval is Unsigned_16 range 16#0004# .. 16#4000#;

   procedure Build_LE_Set_Scan_Parameters
     (Active_Scan : Boolean;
      Interval    : LE_Scan_Interval;
      Window      : LE_Scan_Interval;
      Packet      : out HCI_Command_Packet)
   with
      Global => null,
      Pre    => Window <= Interval,
      Post   => Packet.Length = 10;

   procedure Build_LE_Set_Scan_Enable
     (Enabled           : Boolean;
      Filter_Duplicates : Boolean;
      Packet            : out HCI_Command_Packet)
   with Global => null, Post => Packet.Length = 5;

   --  HCI_LE_Create_Connection (0x200D) & Cancel (0x200E) for GATT & HOGP.
   procedure Build_LE_Create_Connection
     (Peer      : BD_Addr;
      Peer_Type : BD_Addr_Type;
      Packet    : out HCI_Command_Packet)
   with Global => null, Post => Packet.Length = 28;

   procedure Build_LE_Create_Connection_Cancel (Packet : out HCI_Command_Packet)
   with Global => null, Post => Packet.Length = 3;

   procedure Build_Create_Connection
     (Peer   : BD_Addr;
      Packet : out HCI_Command_Packet)
   with Global => null, Post => Packet.Length = 16;

   procedure Build_Create_Connection_Cancel
     (Peer   : BD_Addr;
      Packet : out HCI_Command_Packet)
   with Global => null, Post => Packet.Length = 9;

   procedure Build_Accept_Connection_Request
     (Peer   : BD_Addr;
      Role   : Octet;
      Packet : out HCI_Command_Packet)
   with Global => null, Post => Packet.Length = 10;

   procedure Build_Disconnect
     (Handle : Active_Conn_Handle;
      Reason : HCI_Status;
      Packet : out HCI_Command_Packet)
   with Global => null, Post => Packet.Length = 6;

   ---------------------------------------------------------------------------
   --  Secure Simple Pairing (SSP) & Encryption HCI Command Builders
   ---------------------------------------------------------------------------
   procedure Build_Link_Key_Request_Reply
     (Peer   : BD_Addr;
      Key    : Link_Key_Bytes;
      Packet : out HCI_Command_Packet)
   with Global => null, Post => Packet.Length = 25;

   procedure Build_Link_Key_Request_Neg_Reply
     (Peer   : BD_Addr;
      Packet : out HCI_Command_Packet)
   with Global => null, Post => Packet.Length = 9;

   procedure Build_IO_Cap_Request_Reply
     (Peer   : BD_Addr;
      IO_Cap : IO_Capability;
      Auth   : Auth_Requirements;
      Packet : out HCI_Command_Packet)
   with Global => null, Post => Packet.Length = 12;

   procedure Build_IO_Cap_Request_Neg_Reply
     (Peer   : BD_Addr;
      Reason : HCI_Status;
      Packet : out HCI_Command_Packet)
   with Global => null, Post => Packet.Length = 10;

   procedure Build_User_Confirm_Reply
     (Peer   : BD_Addr;
      Accept_Pair : Boolean;
      Packet : out HCI_Command_Packet)
   with Global => null, Post => Packet.Length = 9;

   procedure Build_Auth_Requested
     (Handle : Active_Conn_Handle;
      Packet : out HCI_Command_Packet)
   with Global => null, Post => Packet.Length = 5;

   procedure Build_Set_Conn_Encryption
     (Handle  : Active_Conn_Handle;
      Enabled : Boolean;
      Packet  : out HCI_Command_Packet)
   with Global => null, Post => Packet.Length = 6;

   ---------------------------------------------------------------------------
   --  HCI Event Header & Structured Event Decoders
   ---------------------------------------------------------------------------
   type Event_Header is record
      Code         : HCI_Event_Code := 0;
      Param_Length : HCI_Param_Length := 0;
   end record;

   procedure Decode_Event_Header
     (Frame  : Octet_Array;
      Header : out Event_Header;
      Status : out Decode_Status)
   with
      Global => null,
      Post   => (if Status = OK then
                   Frame'Length >= 2
                   and then Frame'Length - 2 >= Header.Param_Length);

   type Command_Complete_Info is record
      Num_HCI_Packets : Octet := 0;
      Opcode          : HCI_Opcode := Op_None;
      Return_Status   : HCI_Status := HCI_Hardware_Failure;
      Payload_Length  : HCI_Param_Length := 0;
   end record;

   procedure Decode_Command_Complete
     (Frame  : Octet_Array;
      Info   : out Command_Complete_Info;
      Status : out Decode_Status)
   with
      Global => null,
      Post   => (if Status = OK then
                   Frame'Length >= 6
                   and then Frame'Length - 6 >= Info.Payload_Length);

   type Command_Status_Info is record
      Cmd_Status      : HCI_Status := HCI_Hardware_Failure;
      Num_HCI_Packets : Octet := 0;
      Opcode          : HCI_Opcode := Op_None;
   end record;

   procedure Decode_Command_Status
     (Frame  : Octet_Array;
      Info   : out Command_Status_Info;
      Status : out Decode_Status)
   with Global => null;

   type Local_Version_Info is record
      HCI_Version    : HCI_Version_Code  := 0;
      HCI_Revision   : Unsigned_16       := 0;
      LMP_Version    : LMP_Version_Code  := 0;
      Manufacturer   : Manufacturer_ID   := Mfg_Unknown;
      LMP_Subversion : LMP_Subversion_ID := 0;
   end record;

   procedure Decode_Local_Version_Complete
     (Frame  : Octet_Array;
      Info   : out Local_Version_Info;
      Status : out Decode_Status)
   with Global => null;

   procedure Decode_BD_Addr_Complete
     (Frame  : Octet_Array;
      Addr   : out BD_Addr;
      Status : out Decode_Status)
   with Global => null;

   type Buffer_Size_Info is record
      ACL_Data_Packet_Len : Unsigned_16 := 0;
      SCO_Data_Packet_Len : Unsigned_8  := 0;
      Total_ACL_Packets   : Unsigned_16 := 0;
      Total_SCO_Packets   : Unsigned_16 := 0;
   end record;

   procedure Decode_Buffer_Size_Complete
     (Frame  : Octet_Array;
      Info   : out Buffer_Size_Info;
      Status : out Decode_Status)
   with Global => null;

   type Discovered_Peer is record
      Addr      : BD_Addr                         := Null_BD_Addr;
      Addr_Type : BD_Addr_Type                    := Public_Address;
      CoD       : Class_Of_Device                 := 0;
      RSSI      : RSSI_dBm                        := 0;
      Has_RSSI  : Boolean                         := False;
      Is_BLE    : Boolean                         := False;
      Name      : Device_Name                     := Empty_Device_Name;
      BLE       : CuBit.Bluetooth_BLE.Parsed_Adv_Data := CuBit.Bluetooth_BLE.Empty_Adv_Data;
   end record;

   --  Parses Extended Inquiry Result (0x2F), including Complete/Shortened
   --  Local Name from EIR AD structures (AD types 0x08 / 0x09).
   procedure Decode_Extended_Inquiry_Result
     (Frame  : Octet_Array;
      Peer   : out Discovered_Peer;
      Status : out Decode_Status)
   with Global => null;

   --  Parses Remote Name Request Complete (0x07): Status(1) + BD_Addr(6) +
   --  NUL-terminated UTF-8 Remote Name (up to 248 bytes, clamped to 48 bytes).
   procedure Decode_Remote_Name_Complete
     (Frame        : Octet_Array;
      Event_Status : out HCI_Status;
      Peer         : out BD_Addr;
      Name         : out Device_Name;
      Status       : out Decode_Status)
   with Global => null;

   --  Parses the first report in an HCI LE Advertising Report (0x3E, subevent 0x02),
   --  extracting address, address type, RSSI, Local Name, and rich BLE AD telemetry.
   procedure Decode_LE_Advertising_Report
     (Frame  : Octet_Array;
      Peer   : out Discovered_Peer;
      Status : out Decode_Status)
   with Global => null;

   Max_LE_Adv_Reports : constant := 8;
   subtype LE_Adv_Report_Count is Natural range 0 .. Max_LE_Adv_Reports;
   subtype LE_Adv_Report_Index is Positive range 1 .. Max_LE_Adv_Reports;
   type Discovered_Peer_Array is array (LE_Adv_Report_Index) of Discovered_Peer;
   type Discovered_Peer_List is record
      Count : LE_Adv_Report_Count := 0;
      Items : Discovered_Peer_Array := [others => <>];
   end record;

   --  Parses all reports (up to Max_LE_Adv_Reports) in an HCI LE Advertising
   --  Report (0x3E, subevent 0x02) frame.
   procedure Decode_LE_Advertising_Reports
     (Frame  : Octet_Array;
      List   : out Discovered_Peer_List;
      Status : out Decode_Status)
   with Global => null;

   type LE_Connection_Info is record
      Link_Status : HCI_Status   := HCI_Hardware_Failure;
      Handle      : Conn_Handle  := No_Conn_Handle;
      Peer        : BD_Addr      := Null_BD_Addr;
      Peer_Type   : BD_Addr_Type := Public_Address;
   end record;

   --  Parses LE Connection Complete (subevent 0x01) and Enhanced (0x0A).
   procedure Decode_LE_Connection_Complete
     (Frame  : Octet_Array;
      Info   : out LE_Connection_Info;
      Status : out Decode_Status)
   with Global => null;

   type Connection_Complete_Info is record
      Link_Status : HCI_Status  := HCI_Hardware_Failure;
      Handle      : Conn_Handle := No_Conn_Handle;
      Peer        : BD_Addr     := Null_BD_Addr;
      Link_Type   : Octet       := 0;
      Encrypted   : Boolean     := False;
   end record;

   procedure Decode_Connection_Complete
     (Frame  : Octet_Array;
      Info   : out Connection_Complete_Info;
      Status : out Decode_Status)
   with Global => null;

   type Connection_Request_Info is record
      Peer      : BD_Addr        := Null_BD_Addr;
      CoD       : Class_Of_Device := 0;
      Link_Type : Octet          := 0;
   end record;

   procedure Decode_Connection_Request
     (Frame  : Octet_Array;
      Info   : out Connection_Request_Info;
      Status : out Decode_Status)
   with Global => null;

   type Disconnection_Complete_Info is record
      Event_Status : HCI_Status  := HCI_Hardware_Failure;
      Handle       : Conn_Handle := No_Conn_Handle;
      Reason       : HCI_Status  := 0;
   end record;

   procedure Decode_Disconnection_Complete
     (Frame  : Octet_Array;
      Info   : out Disconnection_Complete_Info;
      Status : out Decode_Status)
   with Global => null;

   ---------------------------------------------------------------------------
   --  Secure Simple Pairing (SSP) & Encryption Event Decoders
   ---------------------------------------------------------------------------
   procedure Decode_Link_Key_Request
     (Frame  : Octet_Array;
      Peer   : out BD_Addr;
      Status : out Decode_Status)
   with Global => null;

   type Link_Key_Notification_Info is record
      Peer     : BD_Addr        := Null_BD_Addr;
      Key      : Link_Key_Bytes := Zero_Link_Key;
      Key_Type : Link_Key_Type  := Key_Unauth_P256;
   end record;

   procedure Decode_Link_Key_Notification
     (Frame  : Octet_Array;
      Info   : out Link_Key_Notification_Info;
      Status : out Decode_Status)
   with Global => null;

   procedure Decode_IO_Cap_Request
     (Frame  : Octet_Array;
      Peer   : out BD_Addr;
      Status : out Decode_Status)
   with Global => null;

   type User_Confirm_Request_Info is record
      Peer    : BD_Addr         := Null_BD_Addr;
      Passkey : Numeric_Passkey := 0;
   end record;

   procedure Decode_User_Confirm_Request
     (Frame  : Octet_Array;
      Info   : out User_Confirm_Request_Info;
      Status : out Decode_Status)
   with Global => null;

   type Simple_Pairing_Complete_Info is record
      Pair_Status : HCI_Status := HCI_Hardware_Failure;
      Peer        : BD_Addr    := Null_BD_Addr;
   end record;

   procedure Decode_Simple_Pairing_Complete
     (Frame  : Octet_Array;
      Info   : out Simple_Pairing_Complete_Info;
      Status : out Decode_Status)
   with Global => null;

   type Auth_Complete_Info is record
      Auth_Status : HCI_Status  := HCI_Hardware_Failure;
      Handle      : Conn_Handle := No_Conn_Handle;
   end record;

   procedure Decode_Auth_Complete
     (Frame  : Octet_Array;
      Info   : out Auth_Complete_Info;
      Status : out Decode_Status)
   with Global => null;

   type Encryption_Change_Info is record
      Enc_Status : HCI_Status  := HCI_Hardware_Failure;
      Handle     : Conn_Handle := No_Conn_Handle;
      Enabled    : Boolean     := False;
   end record;

   procedure Decode_Encryption_Change
     (Frame  : Octet_Array;
      Info   : out Encryption_Change_Info;
      Status : out Decode_Status)
   with Global => null;

   ---------------------------------------------------------------------------
   --  secrets.svc bt/* Key Name & Hex Link-Key Serialization
   ---------------------------------------------------------------------------
   subtype Secret_Name_String is String (1 .. 15);  --  "bt/" + 12 lowercase hex
   subtype Link_Key_Hex_String is String (1 .. 32); --  16 bytes = 32 hex chars

   function Format_Secret_Name (Addr : BD_Addr) return Secret_Name_String
   with Global => null;

   function Encode_Link_Key_Hex (Key : Link_Key_Bytes) return Link_Key_Hex_String
   with Global => null;

   procedure Decode_Link_Key_Hex
     (Text   : String;
      Key    : out Link_Key_Bytes;
      Status : out Decode_Status)
   with Global => null;

   ---------------------------------------------------------------------------
   --  ACL Data Packet Header Codec (4 bytes)
   ---------------------------------------------------------------------------
   ACL_Header_Bytes : constant := 4;

   type ACL_Header is record
      Handle      : Active_Conn_Handle   := 0;
      PB          : Packet_Boundary_Flag := First_Non_Flushable;
      BC          : Broadcast_Flag       := Point_To_Point;
      Data_Length : Natural range 0 .. Max_L2CAP_PDU_Bytes := 0;
   end record;

   procedure Encode_ACL_Header
     (Header : ACL_Header;
      Out_Buf : out Octet_Array;
      Status  : out Decode_Status)
   with
      Global => null,
      Pre    => Out_Buf'Length >= ACL_Header_Bytes;

   procedure Decode_ACL_Header
     (Frame  : Octet_Array;
      Header : out ACL_Header;
      Status : out Decode_Status)
   with
      Global => null,
      Post   => (if Status = OK then
                   Frame'Length >= ACL_Header_Bytes
                   and then Frame'Length - ACL_Header_Bytes >= Header.Data_Length);

   ---------------------------------------------------------------------------
   --  Realtek btrtl Controller Detection & Firmware Patch Fragmenter
   ---------------------------------------------------------------------------
   RTL_Max_Fragment_Payload : constant := 252;
   subtype RTL_Fragment_Payload_Len is Positive range 1 .. RTL_Max_Fragment_Payload;

   type Realtek_Chip_Family is
     (Not_Realtek,
      Realtek_Generic,
      Realtek_RTL8852BE);

   function Classify_Realtek_USB
     (VID : USB_Vendor_ID;
      PID : USB_Product_ID) return Realtek_Chip_Family
   with Global => null;

   function Is_Realtek_Controller
     (VID : USB_Vendor_ID;
      PID : USB_Product_ID;
      Mfg : Manufacturer_ID) return Boolean
   is
     (Classify_Realtek_USB (VID, PID) /= Not_Realtek or else Mfg = Mfg_Realtek)
   with Global => null;

   procedure Build_RTL_Read_ROM_Version (Packet : out HCI_Command_Packet)
   with Global => null, Post => Packet.Length = 3;

   procedure Build_RTL_Read_Chip_Type (Packet : out HCI_Command_Packet)
   with Global => null, Post => Packet.Length = 3;

   --  Decodes Command Complete for Op_RTL_Read_ROM_Version (0xFC6D).
   procedure Decode_RTL_ROM_Version_Complete
     (Frame       : Octet_Array;
      ROM_Version : out Octet;
      Status      : out Decode_Status)
   with Global => null;

   --  Returns number of <= 252-byte btrtl fragments needed for Total_Bytes.
   function RTL_Fragment_Count (Total_Bytes : Positive) return Positive is
     ((Total_Bytes - 1) / RTL_Max_Fragment_Payload + 1)
   with
      Global => null,
      Pre    => Total_Bytes <= 1_048_576;

   --  Encodes a Realtek 0xFC20 firmware download fragment.
   --  Wire index wraps modulo 127 (0..126) and sets bit 7 (0x80) on Is_Last.
   --  Decodes Number Of Completed Packets (0x13, Core Spec Vol 4 Part E §7.7.19)
   --  and returns the total completed ACL packets across all reported handles.
   procedure Decode_Num_Completed_Packets
     (Frame           : Octet_Array;
      Total_Completed : out Natural;
      Status          : out Decode_Status)
   with
      Global => null,
      Post   => Total_Completed <= 65_535;

   Max_Completed_Handles : constant := 16;
   subtype Completed_Handle_Count is Natural range 0 .. Max_Completed_Handles;
   subtype Completed_Handle_Index is Positive range 1 .. Max_Completed_Handles;
   type Completed_Handle_Entry is record
      Handle    : Conn_Handle := No_Conn_Handle;
      Completed : Natural     := 0;
   end record;
   type Completed_Handle_Array is array (Completed_Handle_Index) of Completed_Handle_Entry;
   type Completed_Packets_List is record
      Count           : Completed_Handle_Count := 0;
      Total_Completed : Natural                := 0;
      Items           : Completed_Handle_Array := [others => <>];
   end record;

   --  Decodes Number Of Completed Packets (0x13) per connection handle so
   --  per-handle in-flight ACL credit accounting never leaks on disconnect.
   procedure Decode_Num_Completed_Packets_Per_Handle
     (Frame  : Octet_Array;
      List   : out Completed_Packets_List;
      Status : out Decode_Status)
   with
      Global => null,
      Post   => List.Total_Completed <= 65_535;

   procedure Build_RTL_Download_Fragment
     (Fragment_Seq : Natural;
      Is_Last      : Boolean;
      Chunk        : Octet_Array;
      Packet       : out HCI_Command_Packet;
      Status       : out Decode_Status)
   with
      Global => null,
      Post   => (if Status = OK then
                   Chunk'Length in 1 .. RTL_Max_Fragment_Payload
                   and then Packet.Length = 4 + Chunk'Length
                   and then Packet.Data (1) = LE16_Lo (Unsigned_16 (Op_RTL_Download_Fragment))
                   and then Packet.Data (2) = LE16_Hi (Unsigned_16 (Op_RTL_Download_Fragment))
                   and then Natural (Packet.Data (3)) = 1 + Chunk'Length
                 else
                   Packet.Length = 0);

end CuBit.Bluetooth_HCI;
