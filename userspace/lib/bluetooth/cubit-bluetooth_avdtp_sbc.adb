------------------------------------------------------------------------------
--  CuBit Bluetooth Stack
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.Bluetooth_AVDTP_SBC with
   SPARK_Mode => On
is
   function Signal_To_Octet (S : AVDTP_Signal_ID) return Octet is
     (case S is
        when Sig_Discover             => 16#01#,
        when Sig_Get_Capabilities     => 16#02#,
        when Sig_Set_Configuration    => 16#03#,
        when Sig_Get_Configuration    => 16#04#,
        when Sig_Reconfigure          => 16#05#,
        when Sig_Open                 => 16#06#,
        when Sig_Start                => 16#07#,
        when Sig_Close                => 16#08#,
        when Sig_Suspend              => 16#09#,
        when Sig_Abort                => 16#0A#,
        when Sig_Get_All_Capabilities => 16#0C#,
        when Sig_Unknown              => 16#00#);

   function Octet_To_Signal (B : Octet) return AVDTP_Signal_ID is
     (case B and 16#3F# is
        when 16#01# => Sig_Discover,
        when 16#02# => Sig_Get_Capabilities,
        when 16#03# => Sig_Set_Configuration,
        when 16#04# => Sig_Get_Configuration,
        when 16#05# => Sig_Reconfigure,
        when 16#06# => Sig_Open,
        when 16#07# => Sig_Start,
        when 16#08# => Sig_Close,
        when 16#09# => Sig_Suspend,
        when 16#0A# => Sig_Abort,
        when 16#0C# => Sig_Get_All_Capabilities,
        when others => Sig_Unknown);

   procedure Decode_AVDTP_Header
     (Packet : Octet_Array;
      Header : out AVDTP_Header;
      Status : out Decode_Status)
   is
   begin
      Header := (others => <>);
      if Packet'Length < 2 then
         Status := Truncated;
         return;
      end if;
      declare
         B0   : constant Octet := Packet (Packet'First);
         B1   : constant Octet := Packet (Packet'First + 1);
         Tx   : constant Octet := Shift_Right (B0, 4) and 16#0F#;
         Pkt  : constant Octet := Shift_Right (B0, 2) and 16#03#;
         Msg  : constant Octet := B0 and 16#03#;
      begin
         Header :=
           (Tx_Label => AVDTP_Tx_Label (Tx),
            Pkt_Type => (case Pkt is
                           when 0      => Pkt_Single,
                           when 1      => Pkt_Start,
                           when 2      => Pkt_Continue,
                           when others => Pkt_End),
            Msg_Type => (case Msg is
                           when 0      => Msg_Command,
                           when 1      => Msg_General_Reject,
                           when 2      => Msg_Response_Accept,
                           when others => Msg_Response_Reject),
            Signal   => Octet_To_Signal (B1));
         Status := OK;
      end;
   end Decode_AVDTP_Header;

   procedure Build_Discover_Cmd
     (Tx_Label : AVDTP_Tx_Label;
      Packet   : out AVDTP_Signal_Packet)
   is
   begin
      Packet := (Length => 2, Data => [others => 0]);
      Packet.Data (1) := Shift_Left (Octet (Tx_Label), 4);
      Packet.Data (2) := Signal_To_Octet (Sig_Discover);
   end Build_Discover_Cmd;

   procedure Build_SEID_Command
     (Tx_Label : AVDTP_Tx_Label;
      Signal   : AVDTP_Signal_ID;
      ACP_SEID : AVDTP_SEID;
      Packet   : out AVDTP_Signal_Packet)
   is
   begin
      Packet := (Length => 3, Data => [others => 0]);
      Packet.Data (1) := Shift_Left (Octet (Tx_Label), 4);
      Packet.Data (2) := Signal_To_Octet (Signal);
      Packet.Data (3) := Shift_Left (Octet (ACP_SEID), 2);
   end Build_SEID_Command;

   procedure Build_Accept_Response
     (Tx_Label : AVDTP_Tx_Label;
      Signal   : AVDTP_Signal_ID;
      Packet   : out AVDTP_Signal_Packet)
   is
   begin
      Packet := (Length => 2, Data => [others => 0]);
      --  Single packet (00), Response Accept (10) => low nibble 0x02.
      Packet.Data (1) := Shift_Left (Octet (Tx_Label), 4) or 16#02#;
      Packet.Data (2) := Signal_To_Octet (Signal);
   end Build_Accept_Response;

   procedure Decode_Discover_Response
     (Packet : Octet_Array;
      Result : out Discover_Result;
      Status : out Decode_Status)
   is
      Hdr  : AVDTP_Header;
      H_St : Decode_Status;
      Pos  : Natural := 2;
   begin
      Result := (Count => 0, SEPs => [others => (others => <>)]);
      Decode_AVDTP_Header (Packet, Hdr, H_St);
      if H_St /= OK then
         Status := H_St;
         return;
      end if;
      if Hdr.Signal /= Sig_Discover or else Hdr.Msg_Type /= Msg_Response_Accept then
         Status := Malformed;
         return;
      end if;
      if (Packet'Length - 2) mod 2 /= 0 then
         Status := Truncated;
         return;
      end if;

      while Pos + 1 < Packet'Length and then Result.Count < Max_SEPs loop
         pragma Loop_Invariant (Pos >= 2 and then Pos <= Packet'Length);
         pragma Loop_Invariant (Result.Count <= Max_SEPs);
         declare
            B0      : constant Octet := Packet (Packet'First + Pos);
            B1      : constant Octet := Packet (Packet'First + Pos + 1);
            Raw_ID  : constant Natural := Natural (Shift_Right (B0, 2) and 16#3F#);
            M_Raw   : constant Octet := Shift_Right (B1, 4) and 16#0F#;
         begin
            if Raw_ID in Natural (AVDTP_SEID'First) .. Natural (AVDTP_SEID'Last) then
               Result.Count := Result.Count + 1;
               Result.SEPs (Result.Count) :=
                 (SEID       => AVDTP_SEID (Raw_ID),
                  In_Use     => (B0 and 16#02#) /= 0,
                  Media_Type => (case M_Raw is
                                   when 0      => Media_Audio,
                                   when 1      => Media_Video,
                                   when 2      => Media_Multimedia,
                                   when others => Media_Other),
                  TSEP       => (if (B1 and 16#08#) /= 0 then TSEP_Sink else TSEP_Source));
            end if;
            Pos := Pos + 2;
         end;
      end loop;
      Status := OK;
   end Decode_Discover_Response;

   procedure Decode_SBC_Capabilities
     (Packet : Octet_Array;
      Caps   : out SBC_Capabilities;
      Status : out Decode_Status)
   is
      Hdr  : AVDTP_Header;
      H_St : Decode_Status;
      Pos  : Natural := 2;
   begin
      Caps := (others => <>);
      Decode_AVDTP_Header (Packet, Hdr, H_St);
      if H_St /= OK then
         Status := H_St;
         return;
      end if;
      if Hdr.Msg_Type /= Msg_Response_Accept
        or else Hdr.Signal not in Sig_Get_Capabilities | Sig_Get_All_Capabilities
      then
         Status := Malformed;
         return;
      end if;

      while Pos < Packet'Length loop
         pragma Loop_Invariant (Pos >= 2 and then Pos <= Packet'Length);
         if Packet'Length - Pos < 2 then
            Status := Truncated;
            return;
         end if;
         declare
            Cat : constant Octet := Packet (Packet'First + Pos);
            Len : constant Natural := Natural (Packet (Packet'First + Pos + 1));
         begin
            if Len > Packet'Length - Pos - 2 then
               Status := Truncated;
               return;
            end if;
            --  Category 0x07 = Media Codec; SBC info is 6 bytes:
            --  [Media_Type(4b)=0(Audio), Codec_Type=0(SBC), Freq/Mode, Blk/Sub/Alloc, MinBP, MaxBP]
            if Cat = 16#07# and then Len >= 6 then
               declare
                  Media_B : constant Octet := Packet (Packet'First + Pos + 2);
                  Codec_B : constant Octet := Packet (Packet'First + Pos + 3);
                  FM_B    : constant Octet := Packet (Packet'First + Pos + 4);
                  Min_BP  : constant Natural := Natural (Packet (Packet'First + Pos + 6));
                  Max_BP  : constant Natural := Natural (Packet (Packet'First + Pos + 7));
               begin
                  if Shift_Right (Media_B, 4) = 0 and then Codec_B = 0
                    and then Min_BP in Natural (SBC_Bitpool'First) .. Natural (SBC_Bitpool'Last)
                    and then Max_BP in Natural (SBC_Bitpool'First) .. Natural (SBC_Bitpool'Last)
                    and then Min_BP <= Max_BP
                  then
                     Caps.Has_SBC := True;
                     Caps.Supports_44k1 := (FM_B and 16#20#) /= 0;
                     Caps.Supports_48k := (FM_B and 16#10#) /= 0;
                     Caps.Supports_Stereo := (FM_B and 16#02#) /= 0;
                     Caps.Supports_Joint := (FM_B and 16#01#) /= 0;
                     Caps.Min_Bitpool := SBC_Bitpool (Min_BP);
                     Caps.Max_Bitpool := SBC_Bitpool (Max_BP);
                  end if;
               end;
            end if;
            Pos := Pos + 2 + Len;
         end;
      end loop;
      Status := OK;
   end Decode_SBC_Capabilities;

   procedure Build_SBC_Set_Configuration
     (Tx_Label : AVDTP_Tx_Label;
      ACP_SEID : AVDTP_SEID;
      INT_SEID : AVDTP_SEID;
      Config   : SBC_Config;
      Packet   : out AVDTP_Signal_Packet)
   is
      Freq_Bit : constant Octet :=
        (case Config.Sample_Rate is
           when Rate_16000 => 16#80#,
           when Rate_32000 => 16#40#,
           when Rate_44100 => 16#20#,
           when Rate_48000 => 16#10#);
      Mode_Bit : constant Octet :=
        (case Config.Channel_Mode is
           when SBC_Mono         => 16#08#,
           when SBC_Dual_Channel => 16#04#,
           when SBC_Stereo       => 16#02#,
           when SBC_Joint_Stereo => 16#01#);
      Blk_Bit : constant Octet :=
        (case Config.Blocks is
           when Blocks_4  => 16#80#,
           when Blocks_8  => 16#40#,
           when Blocks_12 => 16#20#,
           when Blocks_16 => 16#10#);
      Sub_Bit : constant Octet :=
        (case Config.Subbands is
           when Subbands_4 => 16#08#,
           when Subbands_8 => 16#04#);
      Alloc_Bit : constant Octet :=
        (case Config.Alloc_Method is
           when Alloc_SNR      => 16#02#,
           when Alloc_Loudness => 16#01#);
   begin
      Packet := (Length => 14, Data => [others => 0]);
      Packet.Data (1)  := Shift_Left (Octet (Tx_Label), 4);
      Packet.Data (2)  := Signal_To_Octet (Sig_Set_Configuration);
      Packet.Data (3)  := Shift_Left (Octet (ACP_SEID), 2);
      Packet.Data (4)  := Shift_Left (Octet (INT_SEID), 2);
      --  Service Capability 1: Media Transport (0x01, len 0).
      Packet.Data (5)  := 16#01#;
      Packet.Data (6)  := 16#00#;
      --  Service Capability 2: Media Codec (0x07, len 6, Audio/SBC).
      Packet.Data (7)  := 16#07#;
      Packet.Data (8)  := 16#06#;
      Packet.Data (9)  := 16#00#;  --  Media Type = Audio (0x00)
      Packet.Data (10) := 16#00#;  --  Codec Type = SBC (0x00)
      Packet.Data (11) := Freq_Bit or Mode_Bit;
      Packet.Data (12) := Blk_Bit or Sub_Bit or Alloc_Bit;
      Packet.Data (13) := Octet (Config.Min_Bitpool);
      Packet.Data (14) := Octet (Config.Max_Bitpool);
   end Build_SBC_Set_Configuration;

   ---------------------------------------------------------------------------
   --  SBC Frame Length & A2DP §12.5 Bit-Accurate CRC-8
   ---------------------------------------------------------------------------
   function SBC_Frame_Length
     (Mode     : SBC_Channel_Mode;
      Blocks   : SBC_Blocks;
      Subbands : SBC_Subbands;
      Bitpool  : SBC_Bitpool) return Positive
   is
      N_Ch   : constant Positive := Channel_Count (Mode);
      N_Blk  : constant Positive := Block_Count (Blocks);
      N_Sub  : constant Positive := Subband_Count (Subbands);
      SF_Len : constant Positive := (4 * N_Sub * N_Ch) / 8;
      Body_Bits : Natural;
   begin
      if Mode in SBC_Mono | SBC_Dual_Channel then
         Body_Bits := N_Blk * N_Ch * Natural (Bitpool);
      else
         Body_Bits :=
           (if Mode = SBC_Joint_Stereo then N_Sub else 0) + N_Blk * Natural (Bitpool);
      end if;
      return 4 + SF_Len + (Body_Bits + 7) / 8;
   end SBC_Frame_Length;

   function SBC_CRC8_Bits
     (Data      : Octet_Array;
      Bit_Count : Natural) return Octet
   is
      CRC : Unsigned_8 := 16#0F#;
   begin
      for Bit_Idx in 0 .. Bit_Count - 1 loop
         declare
            Byte_Off : constant Natural := Bit_Idx / 8;
            Shift_By : constant Natural := 7 - (Bit_Idx mod 8);
            In_Bit   : constant Unsigned_8 :=
              Shift_Right (Unsigned_8 (Data (Data'First + Byte_Off)), Shift_By) and 1;
            Top_Bit  : constant Unsigned_8 := Shift_Right (CRC, 7) and 1;
         begin
            CRC := Shift_Left (CRC, 1);
            if (Top_Bit xor In_Bit) /= 0 then
               CRC := CRC xor 16#1D#;
            end if;
         end;
      end loop;
      return Octet (CRC);
   end SBC_CRC8_Bits;

   function CRC_Bit_Count
     (Mode     : SBC_Channel_Mode;
      Subbands : SBC_Subbands) return Positive
   is
      N_Ch  : constant Positive := Channel_Count (Mode);
      N_Sub : constant Positive := Subband_Count (Subbands);
      Join  : constant Natural  := (if Mode = SBC_Joint_Stereo then N_Sub else 0);
   begin
      return 16 + Join + (N_Ch * N_Sub * 4);
   end CRC_Bit_Count;

   procedure Decode_SBC_Frame_Header
     (Frame  : Octet_Array;
      Header : out SBC_Frame_Header;
      Length : out Natural;
      Status : out Decode_Status)
   is
   begin
      Header := (others => <>);
      Length := 0;
      if Frame'Length < 4 then
         Status := Truncated;
         return;
      end if;
      if Frame (Frame'First) /= SBC_Syncword then
         Status := Malformed;
         return;
      end if;
      declare
         B1     : constant Octet := Frame (Frame'First + 1);
         BP_Raw : constant Natural := Natural (Frame (Frame'First + 2));
         CRC_In : constant Octet := Frame (Frame'First + 3);
      begin
         if BP_Raw not in Natural (SBC_Bitpool'First) .. Natural (SBC_Bitpool'Last) then
            Status := Malformed;
            return;
         end if;
         declare
            SR : constant SBC_Sample_Rate :=
              (case Shift_Right (B1, 6) and 16#03# is
                 when 0      => Rate_16000,
                 when 1      => Rate_32000,
                 when 2      => Rate_44100,
                 when others => Rate_48000);
            Blk : constant SBC_Blocks :=
              (case Shift_Right (B1, 4) and 16#03# is
                 when 0      => Blocks_4,
                 when 1      => Blocks_8,
                 when 2      => Blocks_12,
                 when others => Blocks_16);
            Mode : constant SBC_Channel_Mode :=
              (case Shift_Right (B1, 2) and 16#03# is
                 when 0      => SBC_Mono,
                 when 1      => SBC_Dual_Channel,
                 when 2      => SBC_Stereo,
                 when others => SBC_Joint_Stereo);
            Alloc : constant SBC_Alloc_Method :=
              (if (B1 and 16#02#) /= 0 then Alloc_SNR else Alloc_Loudness);
            Sub : constant SBC_Subbands :=
              (if (B1 and 16#01#) /= 0 then Subbands_8 else Subbands_4);
            BP  : constant SBC_Bitpool := SBC_Bitpool (BP_Raw);
            Expected_Len : constant Positive := SBC_Frame_Length (Mode, Blk, Sub, BP);
            C_Bits       : constant Positive := CRC_Bit_Count (Mode, Sub);
            CRC_Bytes    : constant Positive := (C_Bits + 7) / 8;
            --  Bytes after the 4-byte header that participate in CRC-8:
            Extra_Bytes  : constant Natural := CRC_Bytes - 2;
         begin
            if Frame'Length < Expected_Len or else Frame'Length < 4 + Extra_Bytes then
               Status := Truncated;
               return;
            end if;
            declare
               CRC_Input : Octet_Array (1 .. 16) := [others => 0];
            begin
               CRC_Input (1) := B1;
               CRC_Input (2) := Frame (Frame'First + 2);
               for I in 1 .. Extra_Bytes loop
                  pragma Loop_Invariant (Extra_Bytes <= 10);
                  CRC_Input (2 + I) := Frame (Frame'First + 3 + I);
               end loop;
               if SBC_CRC8_Bits (CRC_Input, C_Bits) /= CRC_In then
                  Status := Malformed;
                  return;
               end if;
            end;
            Header :=
              (Sample_Rate  => SR,
               Blocks       => Blk,
               Channel_Mode => Mode,
               Alloc_Method => Alloc,
               Subbands     => Sub,
               Bitpool      => BP,
               CRC          => CRC_In);
            Length := Expected_Len;
            Status := OK;
         end;
      end;
   end Decode_SBC_Frame_Header;

   ---------------------------------------------------------------------------
   --  A2DP 1.3.2 Appendix B §12 Fixed-Point SBC Encoder
   --  Pure SPARK: exact 80-tap (Table 12.19) / 40-tap (Table 12.18) polyphase
   --  analysis filterbank, per-subband scale factors, exact §12.6.3.1 loudness/
   --  SNR bit allocation, uniform quantization, and MSB-first bit packing.
   ---------------------------------------------------------------------------
   subtype Sub_Index is Natural range 0 .. 7;
   subtype Blk_Index is Natural range 0 .. 15;
   subtype Ch_Index  is Natural range 0 .. 1;

   --  A2DP Table 12.19: 8-subband 80-tap prototype filter (Q15, round(c * 32768)).
   type Proto8_Array is array (0 .. 79) of Integer range -8_192 .. 8_192;
   Proto8 : constant Proto8_Array :=
     [     0,      5,     11,     18,     27,     37,     48,     58,
          66,     69,     65,     53,     30,     -6,    -54,   -115,
         185,    263,    343,    418,    480,    521,    532,    502,
         424,    290,     96,   -161,   -480,   -856,  -1280,  -1743,
        2228,   2719,   3197,   3644,   4039,   4367,   4612,   4764,
        4815,   4764,   4612,   4367,   4039,   3644,   3197,   2719,
       -2228,  -1743,  -1280,   -856,   -480,   -161,     96,    290,
         424,    502,    532,    521,    480,    418,    343,    263,
        -185,   -115,    -54,     -6,     30,     53,     65,     69,
          66,     58,     48,     37,     27,     18,     11,      5];

   --  A2DP Table 12.18: 4-subband 40-tap prototype filter (Q15, round(c * 32768)).
   type Proto4_Array is array (0 .. 39) of Integer range -16_384 .. 16_384;
   Proto4 : constant Proto4_Array :=
     [     0,     18,     49,     90,    126,    128,     61,   -100,
         358,    670,    946,   1055,    848,    201,   -944,  -2544,
        4443,   6389,   8082,   9235,   9644,   9235,   8082,   6389,
       -4443,  -2544,   -944,    201,    848,   1055,    946,    670,
        -358,   -100,     61,    128,    126,     90,     49,     18];

   --  A2DP §12.6.6 analysis cosine matrix (Q14):
   --    M8[i][k] = round(16384 * cos((i + 0.5) * (k - 4) * pi / 8))
   type Cos8_16_Matrix is array (Sub_Index, 0 .. 15) of Integer range -16_384 .. 16_384;
   Cos8_16 : constant Cos8_16_Matrix :=
     [0 => [ 11585,  13623,  15137,  16069,  16384,  16069,  15137,  13623,
             11585,   9102,   6270,   3196,      0,  -3196,  -6270,  -9102],
      1 => [-11585,  -3196,   6270,  13623,  16384,  13623,   6270,  -3196,
            -11585, -16069, -15137,  -9102,      0,   9102,  15137,  16069],
      2 => [-11585, -16069,  -6270,   9102,  16384,   9102,  -6270, -16069,
            -11585,   3196,  15137,  13623,      0, -13623, -15137,  -3196],
      3 => [ 11585,  -9102, -15137,   3196,  16384,   3196, -15137,  -9102,
             11585,  13623,  -6270, -16069,      0,  16069,   6270, -13623],
      4 => [ 11585,   9102, -15137,  -3196,  16384,  -3196, -15137,   9102,
             11585, -13623,  -6270,  16069,      0, -16069,   6270,  13623],
      5 => [-11585,  16069,  -6270,  -9102,  16384,  -9102,  -6270,  16069,
            -11585,  -3196,  15137, -13623,      0,  13623, -15137,   3196],
      6 => [-11585,   3196,   6270, -13623,  16384, -13623,   6270,   3196,
            -11585,  16069, -15137,   9102,      0,  -9102,  15137, -16069],
      7 => [ 11585, -13623,  15137, -16069,  16384, -16069,  15137, -13623,
             11585,  -9102,   6270,  -3196,      0,   3196,  -6270,   9102]];

   --  M4[i][k] = round(16384 * cos((i + 0.5) * (k - 2) * pi / 4))
   type Cos4_8_Matrix is array (0 .. 3, 0 .. 7) of Integer range -16_384 .. 16_384;
   Cos4_8 : constant Cos4_8_Matrix :=
     [0 => [ 11585,  15137,  16384,  15137,  11585,   6270,      0,  -6270],
      1 => [-11585,   6270,  16384,   6270, -11585, -15137,      0,  15137],
      2 => [-11585,  -6270,  16384,  -6270, -11585,  15137,      0, -15137],
      3 => [ 11585, -15137,  16384, -15137,  11585,  -6270,      0,   6270]];

   --  A2DP Table 12.18: Loudness offset table for 8 subbands.
   type Loudness8_Table is array (SBC_Sample_Rate, Sub_Index) of Integer;
   Offset8 : constant Loudness8_Table :=
     [Rate_16000 => [-2, 0, 0, 0, 0, 0, 0, 1],
      Rate_32000 => [-3, 0, 0, 0, 0, 0, 1, 2],
      Rate_44100 => [-4, 0, 0, 0, 0, 0, 1, 2],
      Rate_48000 => [-4, 0, 0, 0, 0, 0, 1, 2]];

   --  A2DP Table 12.17: Loudness offset table for 4 subbands.
   type Loudness4_Table is array (SBC_Sample_Rate, 0 .. 3) of Integer;
   Offset4 : constant Loudness4_Table :=
     [Rate_16000 => [-1, 0, 0, 0],
      Rate_32000 => [-2, 0, 0, 1],
      Rate_44100 => [-2, 0, 0, 1],
      Rate_48000 => [-2, 0, 0, 1]];

   subtype SB_Val is Integer range -32_768 .. 32_767;
   type SB_Sample_Grid is array (Ch_Index, Blk_Index, Sub_Index) of SB_Val;
   subtype SF_Val is Natural range 0 .. 15;
   type SF_Grid is array (Ch_Index, Sub_Index) of SF_Val;
   subtype Bits_Val is Natural range 0 .. 16;
   type Bits_Grid is array (Ch_Index, Sub_Index) of Bits_Val;

   type Pow2_Array is array (0 .. 16) of Integer_64;
   Pow2 : constant Pow2_Array :=
     [0 => 1, 1 => 2, 2 => 4, 3 => 8, 4 => 16, 5 => 32, 6 => 64, 7 => 128,
      8 => 256, 9 => 512, 10 => 1024, 11 => 2048, 12 => 4096,
      13 => 8192, 14 => 16384, 15 => 32768, 16 => 65536];

   function Abs_Int (X : SB_Val) return Natural is
     (if X < 0 then Natural (-X) else Natural (X));

   function Scale_Factor_Of (Max_Abs : Natural) return SF_Val
   with Pre => Max_Abs <= 32_768
   is
      V  : Natural := Max_Abs;
      SF : SF_Val := 0;
   begin
      while V > 1 and then SF < 15 loop
         pragma Loop_Variant (Decreases => V);
         V := V / 2;
         SF := SF + 1;
      end loop;
      return SF;
   end Scale_Factor_Of;

   procedure Analyze_Channel_Block_8
     (X     : in out SBC_Delay_Line;
      PCM   : PCM_Frame_128;
      Base  : Natural;
      Out_S : in out SB_Sample_Grid;
      Ch    : Ch_Index;
      Blk   : Blk_Index)
   with Pre => Base <= 120
   is
      subtype Fold_Val is Integer_64 range -65_536 .. 65_536;
      type Fold_Array is array (0 .. 15) of Fold_Val;
      Y : Fold_Array := [others => 0];
   begin
      for I in reverse 8 .. 79 loop
         pragma Loop_Invariant (True);
         X (I) := X (I - 8);
      end loop;
      for K in 0 .. 7 loop
         pragma Loop_Invariant (True);
         X (7 - K) := PCM (1 + Base + K);
      end loop;

      for I in 0 .. 15 loop
         pragma Loop_Invariant (True);
         declare
            Acc : Integer_64 := 0;
         begin
            for J in 0 .. 4 loop
               pragma Loop_Invariant
                 (Acc in -(Integer_64 (J) * 300_000_000) .. Integer_64 (J) * 300_000_000);
               declare
                  Idx : constant Natural := I + 16 * J;
               begin
                  Acc := Acc + Integer_64 (Proto8 (Idx)) * Integer_64 (X (Idx));
               end;
            end loop;
            Y (I) := Integer_64'Max (-65_536, Integer_64'Min (65_536, Acc / 32_768));
         end;
      end loop;

      for Sub in Sub_Index loop
         pragma Loop_Invariant (True);
         declare
            Acc : Integer_64 := 0;
         begin
            for K in 0 .. 15 loop
               pragma Loop_Invariant
                 (Acc in -(Integer_64 (K) * 1_100_000_000) .. Integer_64 (K) * 1_100_000_000);
               Acc := Acc + Integer_64 (Cos8_16 (Sub, K)) * Y (K);
            end loop;
            Out_S (Ch, Blk, Sub) :=
              SB_Val (Integer_64'Max (-32_768, Integer_64'Min (32_767, Acc / 16_384)));
         end;
      end loop;
   end Analyze_Channel_Block_8;

   procedure Analyze_Channel_Block_4
     (X     : in out SBC_Delay_Line;
      PCM   : PCM_Frame_128;
      Base  : Natural;
      Out_S : in out SB_Sample_Grid;
      Ch    : Ch_Index;
      Blk   : Blk_Index)
   with Pre => Base <= 124
   is
      subtype Fold_Val is Integer_64 range -65_536 .. 65_536;
      type Fold_Array is array (0 .. 7) of Fold_Val;
      Y : Fold_Array := [others => 0];
   begin
      for I in reverse 4 .. 39 loop
         pragma Loop_Invariant (True);
         X (I) := X (I - 4);
      end loop;
      for K in 0 .. 3 loop
         pragma Loop_Invariant (True);
         X (3 - K) := PCM (1 + Base + K);
      end loop;

      for I in 0 .. 7 loop
         pragma Loop_Invariant (True);
         declare
            Acc : Integer_64 := 0;
         begin
            for J in 0 .. 4 loop
               pragma Loop_Invariant
                 (Acc in -(Integer_64 (J) * 600_000_000) .. Integer_64 (J) * 600_000_000);
               declare
                  Idx : constant Natural := I + 8 * J;
               begin
                  Acc := Acc + Integer_64 (Proto4 (Idx)) * Integer_64 (X (Idx));
               end;
            end loop;
            Y (I) := Integer_64'Max (-65_536, Integer_64'Min (65_536, Acc / 32_768));
         end;
      end loop;

      for Sub in 0 .. 3 loop
         pragma Loop_Invariant (True);
         declare
            Acc : Integer_64 := 0;
         begin
            for K in 0 .. 7 loop
               pragma Loop_Invariant
                 (Acc in -(Integer_64 (K) * 1_100_000_000) .. Integer_64 (K) * 1_100_000_000);
               Acc := Acc + Integer_64 (Cos4_8 (Sub, K)) * Y (K);
            end loop;
            Out_S (Ch, Blk, Sub) :=
              SB_Val (Integer_64'Max (-32_768, Integer_64'Min (32_767, Acc / 16_384)));
         end;
      end loop;
   end Analyze_Channel_Block_4;

   procedure Analyze_Subbands
     (State     : in out SBC_Encoder_State;
      N_Ch      : Positive;
      N_Blk     : Positive;
      N_Sub     : Positive;
      Left_PCM  : PCM_Frame_128;
      Right_PCM : PCM_Frame_128;
      Samples   : out SB_Sample_Grid)
   with Pre => N_Ch in 1 .. 2 and then N_Blk in 4 | 8 | 12 | 16 and then N_Sub in 4 | 8
   is
   begin
      Samples := [others => [others => [others => 0]]];
      for Blk in 0 .. N_Blk - 1 loop
         if N_Sub = 8 then
            Analyze_Channel_Block_8 (State.X_L, Left_PCM, Blk * 8, Samples, 0, Blk);
            if N_Ch = 2 then
               Analyze_Channel_Block_8 (State.X_R, Right_PCM, Blk * 8, Samples, 1, Blk);
            end if;
         else
            Analyze_Channel_Block_4 (State.X_L, Left_PCM, Blk * 4, Samples, 0, Blk);
            if N_Ch = 2 then
               Analyze_Channel_Block_4 (State.X_R, Right_PCM, Blk * 4, Samples, 1, Blk);
            end if;
         end if;
      end loop;
   end Analyze_Subbands;

   procedure Compute_Scale_Factors
     (N_Ch    : Positive;
      N_Blk   : Positive;
      N_Sub   : Positive;
      Samples : SB_Sample_Grid;
      SF      : out SF_Grid)
   with Pre => N_Ch in 1 .. 2 and then N_Blk in 4 | 8 | 12 | 16 and then N_Sub in 4 | 8
   is
   begin
      SF := [others => [others => 0]];
      for Ch in 0 .. N_Ch - 1 loop
         for Sub in 0 .. N_Sub - 1 loop
            declare
               Peak : Natural := 0;
            begin
               for Blk in 0 .. N_Blk - 1 loop
                  pragma Loop_Invariant (Peak <= 32_768);
                  declare
                     A : constant Natural := Abs_Int (Samples (Ch, Blk, Sub));
                  begin
                     if A > Peak then
                        Peak := A;
                     end if;
                  end;
               end loop;
               SF (Ch, Sub) := Scale_Factor_Of (Peak);
            end;
         end loop;
      end loop;
   end Compute_Scale_Factors;

   procedure Allocate_Pool
     (Config   : SBC_Config;
      N_Sub    : Positive;
      Ch_Lo    : Ch_Index;
      Ch_Hi    : Ch_Index;
      Pool     : Natural;
      SF       : SF_Grid;
      Out_Bits : in out Bits_Grid)
   with Pre =>
          N_Sub = Subband_Count (Config.Subbands)
          and then Ch_Lo <= Ch_Hi
          and then Pool <= 250
   is
      subtype BN_Val is Integer range -10 .. 20;
      type BN_Grid is array (Ch_Index, Sub_Index) of BN_Val;
      Bitneed     : BN_Grid := [others => [others => 0]];
      Max_Bitneed : BN_Val := 0;
      Bitcount    : Natural := 0;
      Slicecount  : Natural := 0;
      Bitslice    : Integer range -50 .. 30;
   begin
      for Ch in Ch_Lo .. Ch_Hi loop
         for Sub in 0 .. N_Sub - 1 loop
            declare
               SVal : constant SF_Val := SF (Ch, Sub);
               BN   : BN_Val;
            begin
               if Config.Alloc_Method = Alloc_SNR then
                  BN := BN_Val (SVal);
               elsif SVal = 0 then
                  BN := -5;
               else
                  declare
                     Off : constant Integer :=
                       (if Config.Subbands = Subbands_8
                        then Offset8 (Config.Sample_Rate, Sub)
                        else Offset4 (Config.Sample_Rate, Sub));
                     Loud : constant Integer := Integer (SVal) - Off;
                  begin
                     BN := BN_Val (if Loud > 0 then Loud / 2 else Loud);
                  end;
               end if;
               Bitneed (Ch, Sub) := BN;
               if BN > Max_Bitneed then
                  Max_Bitneed := BN;
               end if;
            end;
         end loop;
      end loop;

      --  A2DP 1.3.2 §12.6.3.1 exact bitslice search.
      Bitslice := Integer (Max_Bitneed) + 1;
      for Step in 1 .. 40 loop
         pragma Loop_Invariant (Bitcount <= Pool);
         pragma Loop_Invariant (Slicecount <= 32);
         pragma Loop_Invariant (Bitcount + Slicecount <= Pool);
         pragma Loop_Invariant (Bitslice = Integer (Max_Bitneed) + 1 - (Step - 1));
         Bitslice := Bitslice - 1;
         Bitcount := Bitcount + Slicecount;
         Slicecount := 0;
         for Ch in Ch_Lo .. Ch_Hi loop
            pragma Loop_Invariant (Slicecount <= (Ch - Ch_Lo) * 16);
            for Sub in 0 .. N_Sub - 1 loop
               pragma Loop_Invariant (Slicecount <= (Ch - Ch_Lo) * 16 + Sub * 2);
               if Integer (Bitneed (Ch, Sub)) > Bitslice + 1
                 and then Integer (Bitneed (Ch, Sub)) < Bitslice + 16
               then
                  Slicecount := Slicecount + 1;
               elsif Integer (Bitneed (Ch, Sub)) = Bitslice + 1 then
                  Slicecount := Slicecount + 2;
               end if;
            end loop;
         end loop;
         exit when Bitcount + Slicecount >= Pool;
      end loop;

      if Bitcount + Slicecount = Pool then
         Bitcount := Bitcount + Slicecount;
         Bitslice := Bitslice - 1;
      end if;

      for Ch in Ch_Lo .. Ch_Hi loop
         for Sub in 0 .. N_Sub - 1 loop
            if Integer (Bitneed (Ch, Sub)) < Bitslice + 2 then
               Out_Bits (Ch, Sub) := 0;
            else
               declare
                  Diff : constant Integer := Integer (Bitneed (Ch, Sub)) - Bitslice;
               begin
                  Out_Bits (Ch, Sub) := Bits_Val (Integer'Max (2, Integer'Min (16, Diff)));
               end;
            end if;
         end loop;
      end loop;

      --  A2DP §12.6.3.1 remainder pass 1 (subband outer, channel inner).
      for Sub in 0 .. N_Sub - 1 loop
         pragma Loop_Invariant (Bitcount <= Pool);
         for Ch in Ch_Lo .. Ch_Hi loop
            pragma Loop_Invariant (Bitcount <= Pool);
            exit when Bitcount >= Pool;
            if Out_Bits (Ch, Sub) >= 2 and then Out_Bits (Ch, Sub) < 16 then
               Out_Bits (Ch, Sub) := Out_Bits (Ch, Sub) + 1;
               Bitcount := Bitcount + 1;
            elsif Integer (Bitneed (Ch, Sub)) = Bitslice + 1
              and then Pool > Bitcount + 1
            then
               Out_Bits (Ch, Sub) := 2;
               Bitcount := Bitcount + 2;
            end if;
         end loop;
      end loop;

      --  A2DP §12.6.3.1 remainder pass 2 (subband outer, channel inner).
      for Sub in 0 .. N_Sub - 1 loop
         pragma Loop_Invariant (Bitcount <= Pool);
         for Ch in Ch_Lo .. Ch_Hi loop
            pragma Loop_Invariant (Bitcount <= Pool);
            exit when Bitcount >= Pool;
            if Out_Bits (Ch, Sub) < 16 then
               Out_Bits (Ch, Sub) := Out_Bits (Ch, Sub) + 1;
               Bitcount := Bitcount + 1;
            end if;
         end loop;
      end loop;
   end Allocate_Pool;

   procedure Compute_Bit_Allocation
     (Config  : SBC_Config;
      Bitpool : SBC_Bitpool;
      SF      : SF_Grid;
      Bits    : out Bits_Grid)
   is
      N_Sub    : constant Positive := Subband_Count (Config.Subbands);
      N_Ch     : constant Positive := Channel_Count (Config.Channel_Mode);
      Combined : constant Boolean := Config.Channel_Mode in SBC_Stereo | SBC_Joint_Stereo;
   begin
      Bits := [others => [others => 0]];
      if Combined then
         Allocate_Pool (Config, N_Sub, 0, 1, Natural (Bitpool), SF, Bits);
      else
         Allocate_Pool (Config, N_Sub, 0, 0, Natural (Bitpool), SF, Bits);
         if N_Ch = 2 then
            Allocate_Pool (Config, N_Sub, 1, 1, Natural (Bitpool), SF, Bits);
         end if;
      end if;
   end Compute_Bit_Allocation;

   procedure Put_Bits
     (Out_Buf  : in out Octet_Array;
      Expected : Positive;
      Bit_Pos  : in out Natural;
      Val      : Unsigned_32;
      Count    : Natural)
   with Pre =>
          Out_Buf'Length >= Expected
          and then Expected <= 1024
          and then Bit_Pos >= 32
          and then Bit_Pos <= Expected * 8
          and then Count <= 16,
        Post =>
          Bit_Pos >= 32
          and then Bit_Pos <= Expected * 8
          and then Out_Buf (Out_Buf'First) = Out_Buf'Old (Out_Buf'First)
   is
   begin
      for K in reverse 0 .. Count - 1 loop
         pragma Loop_Invariant (Bit_Pos >= 32 and then Bit_Pos <= Expected * 8);
         pragma Loop_Invariant (Out_Buf (Out_Buf'First) = Out_Buf'Loop_Entry (Out_Buf'First));
         if Bit_Pos < Expected * 8 then
            declare
               Byte_Off : constant Natural := Bit_Pos / 8;
               Bit_In   : constant Natural := 7 - (Bit_Pos mod 8);
               Bit_Val  : constant Unsigned_32 := Shift_Right (Val, K) and 1;
            begin
               if Bit_Val /= 0 then
                  Out_Buf (Out_Buf'First + Byte_Off) :=
                    Out_Buf (Out_Buf'First + Byte_Off)
                    or Shift_Left (Octet (1), Bit_In);
               end if;
            end;
            Bit_Pos := Bit_Pos + 1;
         end if;
      end loop;
   end Put_Bits;

   function Quantize_Sample
     (Sample : SB_Val;
      SF     : SF_Val;
      B      : Bits_Val) return Unsigned_32
   with Pre => B >= 2
   is
      Levels : constant Integer_64 := Pow2 (B) - 1;
      Denom  : constant Integer_64 := Pow2 (SF + 1);
      S_Val  : constant Integer_64 := Integer_64 (Sample);
      Num    : constant Integer_64 := (S_Val + Denom) * Levels;
      Q_Raw  : constant Integer_64 := Num / (2 * Denom);
      Q_Clmp : constant Integer_64 :=
        Integer_64'Max (0, Integer_64'Min (Levels - 1, Q_Raw));
   begin
      return Unsigned_32 (Q_Clmp);
   end Quantize_Sample;

   procedure Encode_SBC_Frame_Stateful
     (State     : in out SBC_Encoder_State;
      Config    : SBC_Config;
      Bitpool   : SBC_Bitpool;
      Left_PCM  : PCM_Frame_128;
      Right_PCM : PCM_Frame_128;
      Out_Buf   : out Octet_Array;
      Frame_Len : out Natural;
      Status    : out Decode_Status)
   is
      Expected : constant Positive :=
        SBC_Frame_Length (Config.Channel_Mode, Config.Blocks, Config.Subbands, Bitpool);
      N_Sub    : constant Positive := Subband_Count (Config.Subbands);
      N_Blk    : constant Positive := Block_Count (Config.Blocks);
      N_Ch     : constant Positive := Channel_Count (Config.Channel_Mode);
      SR_Bits : constant Octet :=
        (case Config.Sample_Rate is
           when Rate_16000 => 16#00#,
           when Rate_32000 => 16#40#,
           when Rate_44100 => 16#80#,
           when Rate_48000 => 16#C0#);
      Blk_Bits : constant Octet :=
        (case Config.Blocks is
           when Blocks_4  => 16#00#,
           when Blocks_8  => 16#10#,
           when Blocks_12 => 16#20#,
           when Blocks_16 => 16#30#);
      Mode_Bits : constant Octet :=
        (case Config.Channel_Mode is
           when SBC_Mono         => 16#00#,
           when SBC_Dual_Channel => 16#04#,
           when SBC_Stereo       => 16#08#,
           when SBC_Joint_Stereo => 16#0C#);
      Alloc_Bit : constant Octet :=
        (case Config.Alloc_Method is
           when Alloc_Loudness => 16#00#,
           when Alloc_SNR      => 16#02#);
      Sub_Bit : constant Octet :=
        (case Config.Subbands is
           when Subbands_4 => 16#00#,
           when Subbands_8 => 16#01#);
      Header_B1 : constant Octet := SR_Bits or Blk_Bits or Mode_Bits or Alloc_Bit or Sub_Bit;
      C_Bits    : constant Positive := CRC_Bit_Count (Config.Channel_Mode, Config.Subbands);
      CRC_Bytes : constant Positive := (C_Bits + 7) / 8;
      Extra     : constant Natural := CRC_Bytes - 2;
      CRC_Input : Octet_Array (1 .. 16) := [others => 0];

      Samples   : SB_Sample_Grid;
      SF        : SF_Grid;
      Bits      : Bits_Grid;
      Bit_Pos   : Natural;
   begin
      Out_Buf := [others => 0];
      Frame_Len := 0;
      if Out_Buf'Length < Expected or else Expected < 4 + Extra then
         Status := Buffer_Too_Small;
         return;
      end if;

      --  1. Exact A2DP §12.6.6 80-tap / 40-tap polyphase analysis filterbank.
      Analyze_Subbands (State, N_Ch, N_Blk, N_Sub, Left_PCM, Right_PCM, Samples);

      --  2. Per-channel, per-subband scale factors (0 .. 15).
      Compute_Scale_Factors (N_Ch, N_Blk, N_Sub, Samples, SF);

      --  3. Exact A2DP §12.6.3.1 Bit Allocation.
      Compute_Bit_Allocation (Config, Bitpool, SF, Bits);

      --  4. Write 4-byte SBC header + join bits + 4-bit scale factors.
      Out_Buf (Out_Buf'First)     := SBC_Syncword;
      Out_Buf (Out_Buf'First + 1) := Header_B1;
      Out_Buf (Out_Buf'First + 2) := Octet (Bitpool);
      Bit_Pos := 32;

      if Config.Channel_Mode = SBC_Joint_Stereo then
         Put_Bits (Out_Buf, Expected, Bit_Pos, 0, N_Sub);
      end if;

      for Ch in 0 .. N_Ch - 1 loop
         pragma Loop_Invariant (Bit_Pos >= 32 and then Bit_Pos <= Expected * 8);
         pragma Loop_Invariant (Out_Buf (Out_Buf'First) = SBC_Syncword);
         for Sub in 0 .. N_Sub - 1 loop
            pragma Loop_Invariant (Bit_Pos >= 32 and then Bit_Pos <= Expected * 8);
            pragma Loop_Invariant (Out_Buf (Out_Buf'First) = SBC_Syncword);
            Put_Bits (Out_Buf, Expected, Bit_Pos, Unsigned_32 (SF (Ch, Sub)), 4);
         end loop;
      end loop;

      --  5. Compute exact A2DP §12.5 CRC-8 over header B1..B2 + join + scale factors.
      CRC_Input (1) := Header_B1;
      CRC_Input (2) := Octet (Bitpool);
      for I in 1 .. Extra loop
         pragma Loop_Invariant (Extra <= 10);
         CRC_Input (2 + I) := Out_Buf (Out_Buf'First + 3 + I);
      end loop;
      Out_Buf (Out_Buf'First + 3) := SBC_CRC8_Bits (CRC_Input, C_Bits);

      --  6. Uniform scalar quantization & MSB-first packing (A2DP §12.6.4).
      for Blk in 0 .. N_Blk - 1 loop
         pragma Loop_Invariant (Bit_Pos >= 32 and then Bit_Pos <= Expected * 8);
         pragma Loop_Invariant (Out_Buf (Out_Buf'First) = SBC_Syncword);
         for Ch in 0 .. N_Ch - 1 loop
            pragma Loop_Invariant (Bit_Pos >= 32 and then Bit_Pos <= Expected * 8);
            pragma Loop_Invariant (Out_Buf (Out_Buf'First) = SBC_Syncword);
            for Sub in 0 .. N_Sub - 1 loop
               pragma Loop_Invariant (Bit_Pos >= 32 and then Bit_Pos <= Expected * 8);
               pragma Loop_Invariant (Out_Buf (Out_Buf'First) = SBC_Syncword);
               if Bits (Ch, Sub) >= 2 then
                  Put_Bits
                    (Out_Buf, Expected, Bit_Pos,
                     Quantize_Sample (Samples (Ch, Blk, Sub), SF (Ch, Sub), Bits (Ch, Sub)),
                     Bits (Ch, Sub));
               end if;
            end loop;
         end loop;
      end loop;

      Frame_Len := Expected;
      Status := OK;
   end Encode_SBC_Frame_Stateful;

   procedure Encode_SBC_Frame
     (Config     : SBC_Config;
      Bitpool    : SBC_Bitpool;
      Left_PCM   : PCM_Frame_128;
      Right_PCM  : PCM_Frame_128;
      Out_Buf    : out Octet_Array;
      Frame_Len  : out Natural;
      Status     : out Decode_Status)
   is
      Local_State : SBC_Encoder_State := Initial_Encoder_State;
   begin
      Encode_SBC_Frame_Stateful
        (Local_State, Config, Bitpool, Left_PCM, Right_PCM, Out_Buf, Frame_Len, Status);
   end Encode_SBC_Frame;

   ---------------------------------------------------------------------------
   --  A2DP RTP + SBC Media Payload Header
   ---------------------------------------------------------------------------
   procedure Encode_RTP_SBC_Header
     (Sequence_Num : Unsigned_16;
      Timestamp    : Unsigned_32;
      SSRC         : Unsigned_32;
      Frame_Count  : Positive;
      Out_Buf      : out Octet_Array;
      Status       : out Decode_Status)
   is
   begin
      Out_Buf := [others => 0];
      --  RTP v2, no padding, no extension, CSRC count = 0.
      Out_Buf (Out_Buf'First)     := 16#80#;
      --  Dynamic Payload Type 96 (0x60), marker = 0.
      Out_Buf (Out_Buf'First + 1) := 16#60#;
      Out_Buf (Out_Buf'First + 2) := Octet (Shift_Right (Sequence_Num, 8) and 16#FF#);
      Out_Buf (Out_Buf'First + 3) := Octet (Sequence_Num and 16#FF#);
      Out_Buf (Out_Buf'First + 4) := Octet (Shift_Right (Timestamp, 24) and 16#FF#);
      Out_Buf (Out_Buf'First + 5) := Octet (Shift_Right (Timestamp, 16) and 16#FF#);
      Out_Buf (Out_Buf'First + 6) := Octet (Shift_Right (Timestamp, 8) and 16#FF#);
      Out_Buf (Out_Buf'First + 7) := Octet (Timestamp and 16#FF#);
      Out_Buf (Out_Buf'First + 8) := Octet (Shift_Right (SSRC, 24) and 16#FF#);
      Out_Buf (Out_Buf'First + 9) := Octet (Shift_Right (SSRC, 16) and 16#FF#);
      Out_Buf (Out_Buf'First + 10) := Octet (Shift_Right (SSRC, 8) and 16#FF#);
      Out_Buf (Out_Buf'First + 11) := Octet (SSRC and 16#FF#);
      --  RFC 3016 / A2DP §4.3.4 SBC Media Payload Header (F=0, S=0, L=0, Num_Frames).
      Out_Buf (Out_Buf'First + 12) := Octet (Frame_Count);
      Status := OK;
   end Encode_RTP_SBC_Header;

end CuBit.Bluetooth_AVDTP_SBC;
