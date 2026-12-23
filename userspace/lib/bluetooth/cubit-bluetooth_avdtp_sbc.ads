------------------------------------------------------------------------------
--  CuBit Bluetooth Stack
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure SPARK AVDTP 1.3 signaling codec, A2DP SBC capability/configuration
--  negotiation, RTP+SBC media framing, A2DP §12.5 CRC-8, and SBC frame codec.
--
--  @description
--  Proved at GNATprove Level 2 (0 unproved VCs, 0 pragma Assume). Provides
--  end-to-end A2DP Audio Sink discovery, stream configuration, and spec-exact
--  SBC frame header/CRC-8/payload encoding for routing CuBit mixer.svc
--  48 kHz PCM audio to Bluetooth headphones.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Bluetooth_Types; use CuBit.Bluetooth_Types;

package CuBit.Bluetooth_AVDTP_SBC with
   SPARK_Mode => On
is
   ---------------------------------------------------------------------------
   --  AVDTP 1.3 Signaling Header & Procedures
   ---------------------------------------------------------------------------
   type AVDTP_Packet_Type is
     (Pkt_Single,
      Pkt_Start,
      Pkt_Continue,
      Pkt_End);

   type AVDTP_Message_Type is
     (Msg_Command,
      Msg_General_Reject,
      Msg_Response_Accept,
      Msg_Response_Reject);

   type AVDTP_Signal_ID is
     (Sig_Discover,
      Sig_Get_Capabilities,
      Sig_Set_Configuration,
      Sig_Get_Configuration,
      Sig_Reconfigure,
      Sig_Open,
      Sig_Start,
      Sig_Close,
      Sig_Suspend,
      Sig_Abort,
      Sig_Get_All_Capabilities,
      Sig_Unknown);

   type AVDTP_Header is record
      Tx_Label : AVDTP_Tx_Label     := 0;
      Pkt_Type : AVDTP_Packet_Type  := Pkt_Single;
      Msg_Type : AVDTP_Message_Type := Msg_Command;
      Signal   : AVDTP_Signal_ID    := Sig_Unknown;
   end record;

   type AVDTP_Signal_Packet is record
      Length : Natural range 0 .. 32 := 0;
      Data   : Octet_Array (1 .. 32) := [others => 0];
   end record;

   procedure Decode_AVDTP_Header
     (Packet : Octet_Array;
      Header : out AVDTP_Header;
      Status : out Decode_Status)
   with Global => null;

   procedure Build_Discover_Cmd
     (Tx_Label : AVDTP_Tx_Label;
      Packet   : out AVDTP_Signal_Packet)
   with Global => null, Post => Packet.Length = 2;

   procedure Build_SEID_Command
     (Tx_Label : AVDTP_Tx_Label;
      Signal   : AVDTP_Signal_ID;
      ACP_SEID : AVDTP_SEID;
      Packet   : out AVDTP_Signal_Packet)
   with Global => null, Post => Packet.Length = 3;

   procedure Build_Accept_Response
     (Tx_Label : AVDTP_Tx_Label;
      Signal   : AVDTP_Signal_ID;
      Packet   : out AVDTP_Signal_Packet)
   with Global => null, Post => Packet.Length = 2;

   ---------------------------------------------------------------------------
   --  AVDTP Discover Response (Stream Endpoints)
   ---------------------------------------------------------------------------
   type AVDTP_Media_Type is (Media_Audio, Media_Video, Media_Multimedia, Media_Other);
   type AVDTP_TSEP       is (TSEP_Source, TSEP_Sink);

   type SEP_Info is record
      SEID       : AVDTP_SEID       := 1;
      In_Use     : Boolean          := False;
      Media_Type : AVDTP_Media_Type := Media_Audio;
      TSEP       : AVDTP_TSEP       := TSEP_Sink;
   end record;

   Max_SEPs : constant := 16;
   subtype SEP_Count is Natural range 0 .. Max_SEPs;
   type SEP_Array is array (1 .. Max_SEPs) of SEP_Info;

   type Discover_Result is record
      Count : SEP_Count := 0;
      SEPs  : SEP_Array := [others => (others => <>)];
   end record;

   procedure Decode_Discover_Response
     (Packet : Octet_Array;
      Result : out Discover_Result;
      Status : out Decode_Status)
   with Global => null;

   ---------------------------------------------------------------------------
   --  A2DP SBC Codec Configuration & AVDTP Set_Configuration
   ---------------------------------------------------------------------------
   type SBC_Config is record
      Sample_Rate  : SBC_Sample_Rate  := Rate_48000;
      Channel_Mode : SBC_Channel_Mode := SBC_Joint_Stereo;
      Blocks       : SBC_Blocks       := Blocks_16;
      Subbands     : SBC_Subbands     := Subbands_8;
      Alloc_Method : SBC_Alloc_Method := Alloc_Loudness;
      Min_Bitpool  : SBC_Bitpool      := 2;
      Max_Bitpool  : SBC_Bitpool      := 53;
   end record;

   Default_SBC_48k_Config : constant SBC_Config :=
     (Sample_Rate  => Rate_48000,
      Channel_Mode => SBC_Joint_Stereo,
      Blocks       => Blocks_16,
      Subbands     => Subbands_8,
      Alloc_Method => Alloc_Loudness,
      Min_Bitpool  => 2,
      Max_Bitpool  => 53);

   type SBC_Capabilities is record
      Has_SBC       : Boolean     := False;
      Supports_44k1 : Boolean     := False;
      Supports_48k  : Boolean     := False;
      Supports_Stereo : Boolean   := False;
      Supports_Joint  : Boolean   := False;
      Min_Bitpool   : SBC_Bitpool := 2;
      Max_Bitpool   : SBC_Bitpool := 53;
   end record;

   --  Parses AVDTP Get_Capabilities / Get_All_Capabilities accept response
   --  for an A2DP Audio SBC Media Codec Service Capability (category 0x07).
   procedure Decode_SBC_Capabilities
     (Packet : Octet_Array;
      Caps   : out SBC_Capabilities;
      Status : out Decode_Status)
   with Global => null;

   --  Builds an AVDTP Set_Configuration command with Media Transport (0x01)
   --  and SBC Media Codec (0x07) capabilities.
   procedure Build_SBC_Set_Configuration
     (Tx_Label : AVDTP_Tx_Label;
      ACP_SEID : AVDTP_SEID;
      INT_SEID : AVDTP_SEID;
      Config   : SBC_Config;
      Packet   : out AVDTP_Signal_Packet)
   with
      Global => null,
      Pre    => Config.Min_Bitpool <= Config.Max_Bitpool,
      Post   => Packet.Length = 14;

   ---------------------------------------------------------------------------
   --  SBC Frame Math, Bit-Accurate CRC-8 (A2DP §12.5) & Frame Codec
   ---------------------------------------------------------------------------
   SBC_Syncword : constant Octet := 16#9C#;
   Max_SBC_Frame_Bytes : constant := 512;

   function Channel_Count (M : SBC_Channel_Mode) return Positive is
     (if M = SBC_Mono then 1 else 2)
   with Global => null;

   function Block_Count (B : SBC_Blocks) return Positive is
     (case B is
        when Blocks_4  => 4,
        when Blocks_8  => 8,
        when Blocks_12 => 12,
        when Blocks_16 => 16)
   with Global => null;

   function Subband_Count (S : SBC_Subbands) return Positive is
     (case S is
        when Subbands_4 => 4,
        when Subbands_8 => 8)
   with Global => null;

   --  Exact A2DP 1.3.2 §12.9 SBC frame length in bytes (always in 7 .. 1012).
   function SBC_Frame_Length
     (Mode     : SBC_Channel_Mode;
      Blocks   : SBC_Blocks;
      Subbands : SBC_Subbands;
      Bitpool  : SBC_Bitpool) return Positive
   with
      Global => null,
      Post   => SBC_Frame_Length'Result in 7 .. 1024;

   --  Exact A2DP 1.3.2 §12.5 CRC-8 (poly 0x1D, init 0x0F, MSB-first over Bit_Count bits).
   function SBC_CRC8_Bits
     (Data      : Octet_Array;
      Bit_Count : Natural) return Octet
   with
      Global => null,
      Pre    => Bit_Count <= 256 and then (Bit_Count + 7) / 8 <= Data'Length;

   type SBC_Frame_Header is record
      Sample_Rate  : SBC_Sample_Rate  := Rate_48000;
      Blocks       : SBC_Blocks       := Blocks_16;
      Channel_Mode : SBC_Channel_Mode := SBC_Joint_Stereo;
      Alloc_Method : SBC_Alloc_Method := Alloc_Loudness;
      Subbands     : SBC_Subbands     := Subbands_8;
      Bitpool      : SBC_Bitpool      := 53;
      CRC          : Octet            := 0;
   end record;

   --  Decodes and verifies an SBC frame header (including exact CRC-8 verification
   --  against the frame's scale factors and join bits).
   procedure Decode_SBC_Frame_Header
     (Frame  : Octet_Array;
      Header : out SBC_Frame_Header;
      Length : out Natural;
      Status : out Decode_Status)
   with Global => null;

   --  Encodes a valid, CRC-8-protected SBC frame (header + join/scale factors +
   --  body) using the A2DP 1.3.2 §12.6.6 80-tap (8-subband) / 40-tap (4-subband)
   --  polyphase analysis filterbank and exact §12.6.3.1 bit allocation.
   type PCM_Sample is range -32_768 .. 32_767;
   type PCM_Frame_128 is array (1 .. 128) of PCM_Sample;
   type SBC_Delay_Line is array (0 .. 79) of PCM_Sample;

   type SBC_Encoder_State is record
      X_L : SBC_Delay_Line := [others => 0];
      X_R : SBC_Delay_Line := [others => 0];
   end record;

   Initial_Encoder_State : constant SBC_Encoder_State :=
     (X_L => [others => 0], X_R => [others => 0]);

   procedure Encode_SBC_Frame_Stateful
     (State     : in out SBC_Encoder_State;
      Config    : SBC_Config;
      Bitpool   : SBC_Bitpool;
      Left_PCM  : PCM_Frame_128;
      Right_PCM : PCM_Frame_128;
      Out_Buf   : out Octet_Array;
      Frame_Len : out Natural;
      Status    : out Decode_Status)
   with
      Global => null,
      Post   => (if Status = OK then
                   Frame_Len in 7 .. Out_Buf'Length
                   and then Out_Buf (Out_Buf'First) = SBC_Syncword
                 else
                   Frame_Len = 0);

   procedure Encode_SBC_Frame
     (Config     : SBC_Config;
      Bitpool    : SBC_Bitpool;
      Left_PCM   : PCM_Frame_128;
      Right_PCM  : PCM_Frame_128;
      Out_Buf    : out Octet_Array;
      Frame_Len  : out Natural;
      Status     : out Decode_Status)
   with
      Global => null,
      Post   => (if Status = OK then
                   Frame_Len in 7 .. Out_Buf'Length
                   and then Out_Buf (Out_Buf'First) = SBC_Syncword
                 else
                   Frame_Len = 0);

   ---------------------------------------------------------------------------
   --  A2DP RTP + SBC Media Payload Header (12 + 1 = 13 bytes)
   ---------------------------------------------------------------------------
   RTP_SBC_Header_Bytes : constant := 13;

   procedure Encode_RTP_SBC_Header
     (Sequence_Num : Unsigned_16;
      Timestamp    : Unsigned_32;
      SSRC         : Unsigned_32;
      Frame_Count  : Positive;
      Out_Buf      : out Octet_Array;
      Status       : out Decode_Status)
   with
      Global => null,
      Pre    => Out_Buf'Length >= RTP_SBC_Header_Bytes and then Frame_Count <= 15;

end CuBit.Bluetooth_AVDTP_SBC;
