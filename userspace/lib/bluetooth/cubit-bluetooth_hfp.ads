------------------------------------------------------------------------------
--  CuBit Bluetooth Stack
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure SPARK Bluetooth RFCOMM (TS 07.10 / RFCOMM 1.2) frame codec and
--  Hands-Free Profile (HFP 1.7+) Audio Gateway AT-command responder & battery
--  telemetry parser.
--
--  @description
--  Implements minimal RFCOMM framing (CRC-8 FCS, SABM, UA, DM, MSC, PN, UIH)
--  and HFP Service Level Connection (SLC) handshake plus battery extraction
--  from Apple/Beats/Bose/Sony AT+IPHONEACCEV, Bluetooth HFP 1.7 HF Indicator 2
--  AT+BIEV=2,<pct>, and Plantronics/Jabra AT+XEVENT=BATTERY.
--  Verified at GNATprove Level 2 (0 unproved VCs, 0 pragma Assume).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Bluetooth_Types; use CuBit.Bluetooth_Types;

package CuBit.Bluetooth_HFP with
   SPARK_Mode => On
is
   --  RFCOMM control field codes (with P/F bit masked out via `and 16#EF#`).
   Ctrl_SABM : constant Octet := 16#2F#;
   Ctrl_UA   : constant Octet := 16#63#;
   Ctrl_DM   : constant Octet := 16#0F#;
   Ctrl_DISC : constant Octet := 16#43#;
   Ctrl_UIH  : constant Octet := 16#EF#;

   --  RFCOMM multiplexer control message types (on DLCI 0 UIH).
   Mux_PN    : constant Octet := 16#80#;
   Mux_MSC   : constant Octet := 16#E0#;

   Max_RFCOMM_Frame_Bytes : constant := 160;
   Max_RFCOMM_Info_Bytes  : constant := 128;

   type RFCOMM_Packet is record
      Length : Natural range 0 .. Max_RFCOMM_Frame_Bytes := 0;
      Data   : Octet_Array (1 .. Max_RFCOMM_Frame_Bytes) := [others => 0];
   end record;

   type Decoded_RFCOMM_Frame is record
      DLCI        : RFCOMM_DLCI := DLCI_Control;
      Control     : Octet       := 0;
      CR_Bit      : Boolean     := False;
      PF_Bit      : Boolean     := False;
      Has_Credits : Boolean     := False;
      Credits     : Octet       := 0;
      Info_Len    : Natural range 0 .. Max_RFCOMM_Info_Bytes := 0;
      Info        : Octet_Array (1 .. Max_RFCOMM_Info_Bytes) := [others => 0];
   end record;

   --  Compute RFCOMM 8-bit CRC FCS (TS 07.10 §B.3.5, polynomial x^8+x^2+x+1).
   function Compute_FCS (Data : Octet_Array) return Octet
   with
      Global => null,
      Pre    => Data'Length <= 3;

   --  Build SABM / UA / DM control frames (4 bytes total).
   procedure Build_SABM
     (DLCI      : RFCOMM_DLCI;
      Initiator : Boolean;
      Packet    : out RFCOMM_Packet)
   with
      Global => null,
      Post   => Packet.Length = 4;

   procedure Build_UA
     (DLCI      : RFCOMM_DLCI;
      Initiator : Boolean;
      Packet    : out RFCOMM_Packet)
   with
      Global => null,
      Post   => Packet.Length = 4;

   --  Build DLCI 0 RFCOMM Parameter Negotiation (PN) command/response for Target_DLCI.
   procedure Build_PN
     (Target_DLCI : RFCOMM_DLCI;
      Is_Command  : Boolean;
      Initiator   : Boolean;
      MTU         : Unsigned_16;
      Credits     : Octet;
      Packet      : out RFCOMM_Packet)
   with
      Global => null,
      Post   => Packet.Length = 14;

   --  Build DLCI 0 RFCOMM Modem Status Command (MSC) with RTC/RTR/DV asserted.
   procedure Build_MSC
     (Target_DLCI : RFCOMM_DLCI;
      Is_Command  : Boolean;
      Initiator   : Boolean;
      Packet      : out RFCOMM_Packet)
   with
      Global => null,
      Post   => Packet.Length = 8;

   --  Build an RFCOMM UIH frame carrying an ASCII AT response on Target_DLCI.
   --  When Return_Credits > 0 (and DLCI /= 0), sets P/F=1 and appends the
   --  credit-based flow-control octet so headsets never stall after 7 AT cmds.
   procedure Build_UIH_Text
     (DLCI           : RFCOMM_DLCI;
      Initiator      : Boolean;
      Text           : String;
      Packet         : out RFCOMM_Packet;
      Return_Credits : Octet := 0)
   with
      Global => null,
      Pre    => Text'Length <= 120,
      Post   => Packet.Length = Text'Length
                + (if Return_Credits > 0 and then DLCI /= DLCI_Control then 5 else 4);

   --  Decode and FCS-verify an incoming RFCOMM frame (1-byte or 2-byte length).
   procedure Decode_Frame
     (PDU    : Octet_Array;
      Frame  : out Decoded_RFCOMM_Frame;
      Status : out Decode_Status)
   with
      Global => null,
      Pre    => PDU'Length <= Max_L2CAP_PDU_Bytes;

   ---------------------------------------------------------------------------
   --  HFP Audio Gateway AT-Command Responder & Battery Extractor
   ---------------------------------------------------------------------------
   Max_AT_Reply_Bytes : constant := 120;

   type AT_Response is record
      Has_Reply     : Boolean          := False;
      Reply_Len     : Natural range 0 .. Max_AT_Reply_Bytes := 0;
      Reply_Text    : String (1 .. Max_AT_Reply_Bytes)      := [others => ' '];
      Battery       : Optional_Battery := No_Battery;
      Apple_Acc_Req : Boolean          := False;
   end record;

   --  Process one raw AT payload received over the HFP RFCOMM DLCI.
   --  Extracts battery level from AT+IPHONEACCEV, AT+BIEV=2,<pct>, and
   --  AT+XEVENT=BATTERY, and produces the standard HFP AG response string.
   procedure Handle_AT_Payload
     (Payload  : Octet_Array;
      Response : out AT_Response)
   with
      Global => null,
      Pre    => Payload'Length <= Max_RFCOMM_Info_Bytes;

end CuBit.Bluetooth_HFP;
