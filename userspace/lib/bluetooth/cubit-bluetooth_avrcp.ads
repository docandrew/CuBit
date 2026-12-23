------------------------------------------------------------------------------
--  CuBit Bluetooth Stack
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  Pure SPARK AVCTP 1.4 / AVRCP 1.6 Absolute Volume & Control Codec:
--  - Encodes AVCTP + AV/C Vendor-Dependent SetAbsoluteVolume (PDU 0x50) and
--    RegisterNotification(EVENT_VOLUME_CHANGED = 0x0D) commands so Apple
--    AirPods / Beats / modern A2DP headphones unmute their internal amplifier
--    immediately and stay volume-synced with CuBit's master volume.
--  - Decodes incoming AVCTP commands & responses (Unit Info, Subunit Info,
--    GetCapabilities, RegisterNotification, SetAbsoluteVolume, Passthrough)
--    and builds valid AV/C responses cleanly without heap allocation.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Bluetooth_Types;  use CuBit.Bluetooth_Types;

package CuBit.Bluetooth_AVRCP with
   SPARK_Mode => On
is
   --  AVRCP 1.6 §6.13.1 7-bit Absolute Volume (0 = 0%, 127 = 100%).
   type AVRCP_Volume is range 0 .. 127;

   --  AVCTP 4-bit transaction label (0 .. 15).
   type AVCTP_Tx_Label is mod 16;

   Max_AVRCP_Packet_Bytes : constant := 32;
   subtype AVRCP_Packet_Length is Natural range 0 .. Max_AVRCP_Packet_Bytes;

   type AVRCP_Packet is record
      Length : AVRCP_Packet_Length := 0;
      Data   : Octet_Array (1 .. Max_AVRCP_Packet_Bytes) := [others => 0];
   end record;

   Empty_Packet : constant AVRCP_Packet := (Length => 0, Data => [others => 0]);

   --  AV/C Command/Response Types (CType)
   CType_Control         : constant Octet := 16#00#;
   CType_Status          : constant Octet := 16#01#;
   CType_Notify          : constant Octet := 16#03#;
   CType_Not_Implemented : constant Octet := 16#08#;
   CType_Accepted        : constant Octet := 16#09#;
   CType_Rejected        : constant Octet := 16#0A#;
   CType_Stable          : constant Octet := 16#0C#;
   CType_Changed         : constant Octet := 16#0D#;
   CType_Interim         : constant Octet := 16#0F#;

   --  AV/C Subunits & Opcodes
   Subunit_Unit          : constant Octet := 16#FF#;
   Subunit_Panel         : constant Octet := 16#48#;
   Opcode_Vendor_Dep     : constant Octet := 16#00#;
   Opcode_Unit_Info      : constant Octet := 16#30#;
   Opcode_Subunit_Info   : constant Octet := 16#31#;
   Opcode_Passthrough    : constant Octet := 16#7C#;

   --  Bluetooth SIG AVRCP PDU IDs
   PDU_Get_Capabilities      : constant Octet := 16#10#;
   PDU_Register_Notification : constant Octet := 16#31#;
   PDU_Set_Absolute_Volume   : constant Octet := 16#50#;

   --  AVRCP Notification Event IDs
   Event_Volume_Changed      : constant Octet := 16#0D#;

   --  Result of handling an incoming AVCTP frame.
   type Incoming_Action is record
      Has_Reply      : Boolean      := False;
      Reply          : AVRCP_Packet := Empty_Packet;
      Has_Volume     : Boolean      := False;
      Volume         : AVRCP_Volume := 0;
      Is_Vol_Changed : Boolean      := False;
   end record;

   function Percent_To_Volume (Pct : Natural) return AVRCP_Volume
   with
      Global => null,
      Post   => (if Pct = 0 then Percent_To_Volume'Result = 0
                 elsif Pct >= 100 then Percent_To_Volume'Result = 127);

   function Volume_To_Percent (Vol : AVRCP_Volume) return Natural
   with
      Global => null,
      Post   => Volume_To_Percent'Result <= 100;

   procedure Build_Set_Absolute_Volume
     (Tx_Label : AVCTP_Tx_Label;
      Volume   : AVRCP_Volume;
      Packet   : out AVRCP_Packet)
   with
      Global => null,
      Post   => Packet.Length = 14;

   procedure Build_Register_Volume_Changed
     (Tx_Label : AVCTP_Tx_Label;
      Packet   : out AVRCP_Packet)
   with
      Global => null,
      Post   => Packet.Length = 18;

   --  Decode an incoming AVCTP/AVRCP PDU from a peer (AirPods, headphones)
   --  and construct the appropriate AV/C response when required.
   procedure Handle_AVCTP_PDU
     (PDU            : Octet_Array;
      Current_Volume : AVRCP_Volume;
      Action         : out Incoming_Action)
   with
      Global => null,
      Pre    => PDU'Length <= Max_L2CAP_PDU_Bytes;

end CuBit.Bluetooth_AVRCP;
