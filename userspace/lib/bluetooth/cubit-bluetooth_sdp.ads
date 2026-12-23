------------------------------------------------------------------------------
--  CuBit Bluetooth Stack
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure SPARK Bluetooth Service Discovery Protocol (SDP) codec & bounded
--  Protocol Descriptor List parser.
--
--  @description
--  Implements Bluetooth Core Spec Vol 3 Part B (SDP) request building and
--  non-recursive bounded Data Element (DE) parsing to discover L2CAP PSMs
--  for A2DP Audio Sink (0x110B), AVRCP (0x110E), and HID (0x1124).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Bluetooth_Types; use CuBit.Bluetooth_Types;

package CuBit.Bluetooth_SDP with
   SPARK_Mode => On
is
   SDP_Header_Bytes : constant := 5;

   type SDP_PDU_ID is
     (PDU_Error_Response,
      PDU_Service_Search_Req,
      PDU_Service_Search_Rsp,
      PDU_Service_Attr_Req,
      PDU_Service_Attr_Rsp,
      PDU_Service_Search_Attr_Req,
      PDU_Service_Search_Attr_Rsp,
      PDU_Unknown);

   type SDP_Header is record
      PDU_ID         : SDP_PDU_ID  := PDU_Unknown;
      Transaction_ID : Unsigned_16 := 0;
      Param_Length   : Natural range 0 .. Max_SDP_PDU_Bytes := 0;
   end record;

   type SDP_Request_Packet is record
      Length : Natural range 0 .. 48 := 0;
      Data   : Octet_Array (1 .. 48) := [others => 0];
   end record;

   --  Builds an SDP ServiceSearchAttributeRequest (PDU 0x06) querying
   --  ProtocolDescriptorList (0x0004) and BluetoothProfileDescriptorList (0x0009)
   --  for the given 16-bit Service Class UUID (e.g., UUID_Audio_Sink, UUID_HID).
   procedure Build_Search_Attr_Request
     (Transaction_ID : Unsigned_16;
      Service_UUID   : SDP_UUID16;
      Max_Attr_Bytes : Unsigned_16;
      Packet         : out SDP_Request_Packet)
   with
      Global => null,
      Post   => Packet.Length = 25;

   procedure Decode_Header
     (PDU    : Octet_Array;
      Header : out SDP_Header;
      Status : out Decode_Status)
   with
      Global => null,
      Post   => (if Status = OK then
                   PDU'Length >= SDP_Header_Bytes
                   and then PDU'Length - SDP_Header_Bytes >= Header.Param_Length);

   ---------------------------------------------------------------------------
   --  Bounded Data Element (DE) TLV Header Decoder
   ---------------------------------------------------------------------------
   type DE_Type is
     (DE_Nil,
      DE_Uint,
      DE_Sint,
      DE_UUID,
      DE_Text,
      DE_Bool,
      DE_Sequence,
      DE_Alternative,
      DE_URL);

   type DE_Header is record
      Kind        : DE_Type := DE_Nil;
      Header_Size : Positive range 1 .. 5 := 1;
      Value_Size  : Natural range 0 .. Max_SDP_PDU_Bytes := 0;
   end record;

   procedure Decode_DE_Header
     (Data   : Octet_Array;
      Offset : Natural;
      Header : out DE_Header;
      Status : out Decode_Status)
   with
      Global => null,
      Pre    => Offset <= Data'Length,
      Post   => (if Status = OK then
                   Offset + Header.Header_Size <= Data'Length
                   and then Header.Value_Size <= Data'Length - (Offset + Header.Header_Size));

   ---------------------------------------------------------------------------
   --  Service Record Extraction Result (Non-Recursive Bounded Scanner)
   ---------------------------------------------------------------------------
   type Service_Discovery_Result is record
      Found_Service_UUID   : Boolean               := False;
      Found_L2CAP_PSM      : Boolean               := False;
      PSM                  : L2CAP_PSM             := PSM_None;
      Found_RFCOMM_Channel : Boolean               := False;
      RFCOMM_Channel       : RFCOMM_Channel_Number := No_RFCOMM_Channel;
      Has_Version          : Boolean               := False;
      Profile_Version      : Unsigned_16           := 0;
   end record;

   --  Scans an SDP Attribute List payload (either raw attribute list or full
   --  ServiceSearchAttributeResponse PDU) in a bounded non-recursive pass to
   --  extract L2CAP PSM (following UUID_L2CAP = 0x0100) and optional profile
   --  version (following Target_UUID, e.g., UUID_Audio_Sink or UUID_HID).
   procedure Scan_Attribute_List
     (Attr_Bytes  : Octet_Array;
      Target_UUID : SDP_UUID16;
      Result      : out Service_Discovery_Result;
      Status      : out Decode_Status)
   with Global => null;

   procedure Parse_Search_Attr_Response
     (PDU         : Octet_Array;
      Target_UUID : SDP_UUID16;
      Result      : out Service_Discovery_Result;
      Status      : out Decode_Status)
   with Global => null;

end CuBit.Bluetooth_SDP;
