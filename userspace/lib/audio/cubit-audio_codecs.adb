------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Shared Streaming Audio Codec, Tag/Metadata, Playlist, ICY Stream, 48 kHz
--  Resampler, 10-Band EQ DSP, and 16-Band Spectrum Analyzer implementation.
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.Audio_Codecs is
   ----------------------------------------------------------------------------
   --  Small Text & Byte Helpers
   ----------------------------------------------------------------------------
   procedure Set_Text (T : out Text_64; S : String) is
      L : constant Natural := Natural'Min (S'Length, T.Data'Length);
   begin
      T.Data := [others => ' '];
      if L > 0 then
         T.Data (1 .. L) := S (S'First .. S'First + L - 1);
      end if;
      T.Len := L;
   end Set_Text;

   procedure Set_Text (T : out Text_128; S : String) is
      L : constant Natural := Natural'Min (S'Length, T.Data'Length);
   begin
      T.Data := [others => ' '];
      if L > 0 then
         T.Data (1 .. L) := S (S'First .. S'First + L - 1);
      end if;
      T.Len := L;
   end Set_Text;

   function To_Lower (C : Character) return Character is
     (if C in 'A' .. 'Z' then Character'Val (Character'Pos (C) + 32) else C);

   function Trim (S : String) return String is
      A : Natural := S'First;
      B : Natural := S'Last;
   begin
      while A <= B and then (S (A) = ' ' or else S (A) = ASCII.HT or else S (A) = ASCII.CR or else S (A) = ASCII.LF) loop
         A := A + 1;
      end loop;
      while B >= A and then (S (B) = ' ' or else S (B) = ASCII.HT or else S (B) = ASCII.CR or else S (B) = ASCII.LF) loop
         B := B - 1;
      end loop;
      return (if A <= B then S (A .. B) else "");
   end Trim;

   function Starts_With_CI (S, Prefix : String) return Boolean is
   begin
      if Prefix'Length > S'Length then
         return False;
      end if;
      for I in 0 .. Prefix'Length - 1 loop
         if To_Lower (S (S'First + I)) /= To_Lower (Prefix (Prefix'First + I)) then
            return False;
         end if;
      end loop;
      return True;
   end Starts_With_CI;

   function Parse_Int (S : String; Default : Integer := 0) return Integer is
      Neg  : Boolean := False;
      V    : Integer := 0;
      Have : Boolean := False;
      P    : Positive := S'First;
   begin
      while P <= S'Last and then S (P) = ' ' loop
         P := P + 1;
      end loop;
      if P <= S'Last and then S (P) = '-' then
         Neg := True;
         P := P + 1;
      end if;
      while P <= S'Last and then S (P) in '0' .. '9' loop
         Have := True;
         if V < 100_000_000 then
            V := V * 10 + (Character'Pos (S (P)) - Character'Pos ('0'));
         end if;
         P := P + 1;
      end loop;
      if not Have then
         return Default;
      end if;
      return (if Neg then -V else V);
   end Parse_Int;

   function Read_LE16 (D : Byte_Array; P : Positive) return Unsigned_16 is
     (Unsigned_16 (D (P)) or Shift_Left (Unsigned_16 (D (P + 1)), 8));

   function Read_LE32 (D : Byte_Array; P : Positive) return Unsigned_32 is
     (Unsigned_32 (D (P))
      or Shift_Left (Unsigned_32 (D (P + 1)), 8)
      or Shift_Left (Unsigned_32 (D (P + 2)), 16)
      or Shift_Left (Unsigned_32 (D (P + 3)), 24));

   function Read_BE24 (D : Byte_Array; P : Positive) return Unsigned_32 is
     (Shift_Left (Unsigned_32 (D (P)), 16)
      or Shift_Left (Unsigned_32 (D (P + 1)), 8)
      or Unsigned_32 (D (P + 2)));

   function Read_BE32 (D : Byte_Array; P : Positive) return Unsigned_32 is
     (Shift_Left (Unsigned_32 (D (P)), 24)
      or Shift_Left (Unsigned_32 (D (P + 1)), 16)
      or Shift_Left (Unsigned_32 (D (P + 2)), 8)
      or Unsigned_32 (D (P + 3)));

   function Bytes_To_ASCII (D : Byte_Array; First : Positive; Count : Natural) return String is
      Max_L : constant Natural := Natural'Min (128, Count);
      Buf   : String (1 .. 128) := [others => ' '];
      L     : Natural := 0;
   begin
      for I in 0 .. Max_L - 1 loop
         exit when First + I > D'Last;
         declare
            B : constant Unsigned_8 := D (First + I);
         begin
            exit when B = 0;
            if B >= 32 and then B <= 126 then
               L := L + 1;
               Buf (L) := Character'Val (B);
            end if;
         end;
      end loop;
      return Trim (Buf (1 .. L));
   end Bytes_To_ASCII;

   function Decode_ID3_Text
     (D     : Byte_Array;
      Enc   : Unsigned_8;
      First : Positive;
      Count : Natural) return String
   is
      Buf   : String (1 .. 128) := [others => ' '];
      L     : Natural := 0;
      P     : Positive := First;
      Last  : constant Natural := Natural'Min (D'Last, First + Count - 1);
      Is_LE : Boolean := False;
   begin
      if Count = 0 or else First > D'Last then
         return "";
      end if;
      if Enc = 1 or else Enc = 2 then
         if Enc = 1 and then P + 1 <= Last then
            if D (P) = 16#FF# and then D (P + 1) = 16#FE# then
               Is_LE := True;
               P := P + 2;
            elsif D (P) = 16#FE# and then D (P + 1) = 16#FF# then
               Is_LE := False;
               P := P + 2;
            else
               Is_LE := True;
            end if;
         end if;
         while P + 1 <= Last and then L < Buf'Length loop
            declare
               Code : constant Unsigned_16 :=
                 (if Is_LE
                  then Unsigned_16 (D (P)) or Shift_Left (Unsigned_16 (D (P + 1)), 8)
                  else Shift_Left (Unsigned_16 (D (P)), 8) or Unsigned_16 (D (P + 1)));
            begin
               exit when Code = 0;
               if Code >= 32 and then Code <= 126 then
                  L := L + 1;
                  Buf (L) := Character'Val (Natural (Code));
               end if;
            end;
            P := P + 2;
         end loop;
         return Trim (Buf (1 .. L));
      else
         return Bytes_To_ASCII (D, First, Count);
      end if;
   end Decode_ID3_Text;

   function Clamp_S16 (V : Integer_32) return Integer_16 is
     (if V < -32768 then -32768 elsif V > 32767 then 32767 else Integer_16 (V));

   function Format_Tag (F : Audio_Format) return String is
     (case F is
         when Fmt_WAV        => "WAV",
         when Fmt_FLAC       => "FLAC",
         when Fmt_MP3        => "MP3",
         when Fmt_OGG_Vorbis => "OGG",
         when Fmt_ICY_Stream => "LIVE",
         when Fmt_Unknown    => "RAW");

   function Detect_Format (Data : Byte_Array) return Audio_Format is
      F : constant Positive := Data'First;
      L : constant Natural := Data'Length;
   begin
      if L >= 12
        and then Data (F) = Character'Pos ('R') and then Data (F + 1) = Character'Pos ('I')
        and then Data (F + 2) = Character'Pos ('F') and then Data (F + 3) = Character'Pos ('F')
        and then Data (F + 8) = Character'Pos ('W') and then Data (F + 9) = Character'Pos ('A')
        and then Data (F + 10) = Character'Pos ('V') and then Data (F + 11) = Character'Pos ('E')
      then
         return Fmt_WAV;
      elsif L >= 4
        and then Data (F) = Character'Pos ('f') and then Data (F + 1) = Character'Pos ('L')
        and then Data (F + 2) = Character'Pos ('a') and then Data (F + 3) = Character'Pos ('C')
      then
         return Fmt_FLAC;
      elsif L >= 4
        and then Data (F) = Character'Pos ('O') and then Data (F + 1) = Character'Pos ('g')
        and then Data (F + 2) = Character'Pos ('g') and then Data (F + 3) = Character'Pos ('S')
      then
         return Fmt_OGG_Vorbis;
      elsif L >= 3
        and then ((Data (F) = Character'Pos ('I') and then Data (F + 1) = Character'Pos ('D')
                   and then Data (F + 2) = Character'Pos ('3'))
                  or else (Data (F) = 16#FF# and then (Data (F + 1) and 16#E0#) = 16#E0#))
      then
         return Fmt_MP3;
      else
         return Fmt_Unknown;
      end if;
   end Detect_Format;

   ----------------------------------------------------------------------------
   --  Vorbis Comment Parser (shared by FLAC & Ogg Vorbis!)
   ----------------------------------------------------------------------------
   procedure Parse_Vorbis_Comments
     (Data  : Byte_Array;
      First : Positive;
      Last  : Positive;
      Info  : in out Track_Info)
   is
      P : Positive := First;
   begin
      if P + 3 > Last then return; end if;
      declare
         Vendor_Len : constant Unsigned_32 := Read_LE32 (Data, P);
      begin
         if Unsigned_64 (P) + 4 + Unsigned_64 (Vendor_Len) + 4 > Unsigned_64 (Last) + 1 then
            return;
         end if;
         P := P + 4 + Natural (Vendor_Len);
      end;
      declare
         Count : constant Unsigned_32 := Unsigned_32'Min (64, Read_LE32 (Data, P));
      begin
         P := P + 4;
         for I in 1 .. Count loop
            exit when P + 3 > Last;
            declare
               CLen : constant Unsigned_32 := Read_LE32 (Data, P);
            begin
               P := P + 4;
               exit when Unsigned_64 (P) + Unsigned_64 (CLen) > Unsigned_64 (Last) + 1;
               declare
                  Entry_S : constant String := Bytes_To_ASCII (Data, P, Natural (CLen));
               begin
                  if Starts_With_CI (Entry_S, "TITLE=") then
                     Set_Text (Info.Title, Entry_S (Entry_S'First + 6 .. Entry_S'Last));
                  elsif Starts_With_CI (Entry_S, "ARTIST=") then
                     Set_Text (Info.Artist, Entry_S (Entry_S'First + 7 .. Entry_S'Last));
                  elsif Starts_With_CI (Entry_S, "ALBUM=") then
                     Set_Text (Info.Album, Entry_S (Entry_S'First + 6 .. Entry_S'Last));
                  elsif Starts_With_CI (Entry_S, "GENRE=") then
                     Set_Text (Info.Genre, Entry_S (Entry_S'First + 6 .. Entry_S'Last));
                  end if;
               end;
               P := P + Natural (CLen);
            end;
         end loop;
      end;
   end Parse_Vorbis_Comments;

   ----------------------------------------------------------------------------
   --  1. WAV / RIFF PCM Inspector & Decoder (8 / 16 / 24-bit Mono/Stereo)
   ----------------------------------------------------------------------------
   procedure Inspect_WAV
     (Data     : Byte_Array;
      Info     : out Track_Info;
      Data_At  : out Natural;
      Data_Len : out Natural)
   is
      P       : Positive := Data'First + 12;
      Got_Fmt : Boolean := False;
      Got_Dat : Boolean := False;
   begin
      Info := (Format => Fmt_WAV, others => <>);
      Data_At := 0;
      Data_Len := 0;
      if Data'Length < 44 then
         Info.Status := Truncated;
         return;
      end if;

      while P + 7 <= Data'Last loop
         declare
            C0 : constant Character := Character'Val (Data (P));
            C1 : constant Character := Character'Val (Data (P + 1));
            C2 : constant Character := Character'Val (Data (P + 2));
            C3 : constant Character := Character'Val (Data (P + 3));
            CLen : constant Unsigned_32 := Read_LE32 (Data, P + 4);
            Body_P : constant Positive := P + 8;
            Next_P : Unsigned_64;
         begin
            if CLen > 16#4000_0000# then
               Info.Status := Corrupt_Data;
               return;
            end if;
            Next_P := Unsigned_64 (Body_P) + Unsigned_64 (CLen) + Unsigned_64 (CLen and 1);
            if C0 = 'f' and then C1 = 'm' and then C2 = 't' and then C3 = ' ' then
               if CLen < 16 or else Body_P + 15 > Data'Last then
                  Info.Status := Truncated;
                  return;
               end if;
               declare
                  Fmt_Tag : constant Unsigned_16 := Read_LE16 (Data, Body_P);
                  Chans   : constant Unsigned_16 := Read_LE16 (Data, Body_P + 2);
                  SRate   : constant Unsigned_32 := Read_LE32 (Data, Body_P + 4);
                  BPS     : constant Unsigned_16 := Read_LE16 (Data, Body_P + 14);
               begin
                  if Fmt_Tag /= 1 or else Chans not in 1 .. 2 or else SRate = 0
                    or else BPS not in 8 | 16 | 24
                  then
                     Info.Status := Unsupported_Feature;
                     return;
                  end if;
                  Info.Channels := Natural (Chans);
                  Info.Sample_Rate := Natural (SRate);
                  Info.Bits_Per_Samp := Natural (BPS);
                  Info.Bitrate_Kbps := (Info.Sample_Rate * Info.Channels * Info.Bits_Per_Samp) / 1000;
                  Got_Fmt := True;
               end;
            elsif C0 = 'd' and then C1 = 'a' and then C2 = 't' and then C3 = 'a' then
               Data_At := Body_P;
               Data_Len := Natural (Unsigned_64'Min (Unsigned_64 (CLen),
                                    Unsigned_64 (Data'Last - Body_P + 1)));
               Got_Dat := True;
            elsif C0 = 'L' and then C1 = 'I' and then C2 = 'S' and then C3 = 'T'
              and then CLen >= 12 and then Body_P + 3 <= Data'Last
              and then Data (Body_P) = Character'Pos ('I') and then Data (Body_P + 1) = Character'Pos ('N')
              and then Data (Body_P + 2) = Character'Pos ('F') and then Data (Body_P + 3) = Character'Pos ('O')
            then
               declare
                  IP  : Positive := Body_P + 4;
                  End_I : constant Natural := Natural'Min (Data'Last, Body_P + Natural (CLen) - 1);
               begin
                  while IP + 7 <= End_I loop
                     declare
                        T0 : constant Character := Character'Val (Data (IP));
                        T1 : constant Character := Character'Val (Data (IP + 1));
                        T2 : constant Character := Character'Val (Data (IP + 2));
                        T3 : constant Character := Character'Val (Data (IP + 3));
                        TL : constant Unsigned_32 := Read_LE32 (Data, IP + 4);
                        Val : constant String := Bytes_To_ASCII (Data, IP + 8, Natural'Min (64, Natural (TL)));
                     begin
                        if T0 = 'I' and then T1 = 'N' and then T2 = 'A' and then T3 = 'M' then
                           Set_Text (Info.Title, Val);
                        elsif T0 = 'I' and then T1 = 'A' and then T2 = 'R' and then T3 = 'T' then
                           Set_Text (Info.Artist, Val);
                        elsif T0 = 'I' and then T1 = 'P' and then T2 = 'R' and then T3 = 'D' then
                           Set_Text (Info.Album, Val);
                        end if;
                        exit when Unsigned_64 (IP) + 8 + Unsigned_64 (TL) + Unsigned_64 (TL and 1) > Unsigned_64 (End_I) + 1;
                        IP := IP + 8 + Natural (TL) + Natural (TL and 1);
                     end;
                  end loop;
               end;
            end if;

            exit when Next_P > Unsigned_64 (Data'Last);
            P := Positive (Next_P);
         end;
      end loop;

      if not Got_Fmt or else not Got_Dat then
         Info.Status := Corrupt_Data;
         return;
      end if;
      declare
         Frame_Bytes : constant Positive := Info.Channels * (Info.Bits_Per_Samp / 8);
      begin
         Info.Total_Frames := Unsigned_64 (Data_Len / Frame_Bytes);
         Info.Duration_Sec := Natural (Info.Total_Frames / Unsigned_64 (Info.Sample_Rate));
         Info.Status := OK;
      end;
   end Inspect_WAV;

   procedure Decode_WAV
     (Data       : Byte_Array;
      Out_PCM    : out PCM_Buffer;
      Frames_Out : out Natural;
      Info       : out Track_Info)
   is
      D_At, D_Len : Natural := 0;
   begin
      Frames_Out := 0;
      Inspect_WAV (Data, Info, D_At, D_Len);
      if Info.Status /= OK or else D_At = 0 then
         return;
      end if;
      declare
         Frame_Bytes : constant Positive := Info.Channels * (Info.Bits_Per_Samp / 8);
         Max_Frames  : constant Natural := Natural'Min (D_Len / Frame_Bytes, Out_PCM'Length / 2);
         function Read_Sample (At_P : Positive) return Integer_16 is
         begin
            case Info.Bits_Per_Samp is
               when 8 =>
                  return Integer_16 ((Integer (Data (At_P)) - 128) * 256);
               when 16 =>
                  declare
                     U : constant Unsigned_16 := Read_LE16 (Data, At_P);
                  begin
                     if U >= 32768 then
                        return Integer_16 (Integer (U) - 65536);
                     else
                        return Integer_16 (U);
                     end if;
                  end;
               when others => -- 24-bit LE -> top 16 bits
                  declare
                     U : constant Unsigned_16 := Read_LE16 (Data, At_P + 1);
                  begin
                     if U >= 32768 then
                        return Integer_16 (Integer (U) - 65536);
                     else
                        return Integer_16 (U);
                     end if;
                  end;
            end case;
         end Read_Sample;
         BPS_Bytes : constant Positive := Info.Bits_Per_Samp / 8;
      begin
         for F in 0 .. Max_Frames - 1 loop
            declare
               P : constant Positive := D_At + F * Frame_Bytes;
               L : constant Integer_16 := Read_Sample (P);
               R : constant Integer_16 := (if Info.Channels = 2 then Read_Sample (P + BPS_Bytes) else L);
            begin
               Out_PCM (Out_PCM'First + F * 2)     := L;
               Out_PCM (Out_PCM'First + F * 2 + 1) := R;
            end;
         end loop;
         Frames_Out := Max_Frames;
      end;
   end Decode_WAV;

   ----------------------------------------------------------------------------
   --  2. FLAC Lossless Metadata + Bit-Exact Full Subframe Decoder
   ----------------------------------------------------------------------------
   --  Exact two's-complement arithmetic right shift (floor division by 2^S),
   --  required by the FLAC specification for LPC prediction and mid-side stereo.
   function ASR (V : Integer_64; S : Natural) return Integer_64 is
   begin
      if S = 0 then
         return V;
      elsif S >= 63 then
         return (if V < 0 then -1 else 0);
      elsif V >= 0 then
         return Integer_64 (Shift_Right (Unsigned_64 (V), S));
      else
         return -Integer_64 (Shift_Right (Unsigned_64 (-(V + 1)), S) + 1);
      end if;
   end ASR;

   procedure Inspect_FLAC
     (Data         : Byte_Array;
      Info         : out Track_Info;
      First_Frame  : out Natural)
   is
      P        : Positive := Data'First + 4;
      Is_Last  : Boolean := False;
      Got_SI   : Boolean := False;
   begin
      Info := (Format => Fmt_FLAC, others => <>);
      First_Frame := 0;
      if Data'Length < 42 then
         Info.Status := Truncated;
         return;
      end if;

      while not Is_Last and then P + 3 <= Data'Last loop
         declare
            Hdr   : constant Unsigned_8 := Data (P);
            BType : constant Unsigned_8 := Hdr and 16#7F#;
            BLen  : constant Natural := Natural (Read_BE24 (Data, P + 1));
            Body_P : constant Positive := P + 4;
         begin
            Is_Last := (Hdr and 16#80#) /= 0;
            if Unsigned_64 (Body_P) + Unsigned_64 (BLen) > Unsigned_64 (Data'Last) + 1 then
               Info.Status := Truncated;
               return;
            end if;
            if BType = 0 and then BLen >= 34 then -- STREAMINFO
               declare
                  W0 : constant Unsigned_32 := Read_BE32 (Data, Body_P + 10);
                  W1 : constant Unsigned_32 := Read_BE32 (Data, Body_P + 14);
               begin
                  Info.Sample_Rate   := Natural (Shift_Right (W0, 12));
                  Info.Channels      := Natural ((Shift_Right (W0, 9) and 7) + 1);
                  Info.Bits_Per_Samp := Natural ((Shift_Right (W0, 4) and 31) + 1);
                  Info.Total_Frames  := Shift_Left (Unsigned_64 (W0 and 15), 32) or Unsigned_64 (W1);
                  if Info.Sample_Rate > 0 then
                     Info.Duration_Sec := Natural (Info.Total_Frames / Unsigned_64 (Info.Sample_Rate));
                     if Info.Duration_Sec > 0 then
                        Info.Bitrate_Kbps := (Data'Length * 8) / (Info.Duration_Sec * 1000);
                     else
                        Info.Bitrate_Kbps := (Info.Sample_Rate * Info.Channels * Info.Bits_Per_Samp) / 1400;
                     end if;
                  end if;
                  Got_SI := (Info.Sample_Rate > 0 and then Info.Channels in 1 .. 2);
               end;
            elsif BType = 4 and then BLen >= 8 then -- VORBIS_COMMENT
               Parse_Vorbis_Comments (Data, Body_P, Body_P + BLen - 1, Info);
            end if;
            P := Body_P + BLen;
         end;
      end loop;

      if not Got_SI then
         Info.Status := Corrupt_Data;
         return;
      end if;
      First_Frame := P;
      Info.Status := OK;
   end Inspect_FLAC;

   procedure Decode_FLAC
     (Data       : Byte_Array;
      Out_PCM    : out PCM_Buffer;
      Frames_Out : out Natural;
      Info       : out Track_Info)
   is
      Pos      : Natural := 0;
      Bit_Pos  : Positive := Data'First;
      Bit_Off  : Natural range 0 .. 7 := 0;
      Err      : Boolean := False;

      function Read_Bits (N : Natural) return Unsigned_64 is
         V : Unsigned_64 := 0;
      begin
         for I in 1 .. N loop
            if Bit_Pos > Data'Last then
               Err := True;
               return 0;
            end if;
            declare
               B : constant Unsigned_8 :=
                 Shift_Right (Data (Bit_Pos), 7 - Bit_Off) and 1;
            begin
               V := Shift_Left (V, 1) or Unsigned_64 (B);
               if Bit_Off = 7 then
                  Bit_Off := 0;
                  Bit_Pos := Bit_Pos + 1;
               else
                  Bit_Off := Bit_Off + 1;
               end if;
            end;
         end loop;
         return V;
      end Read_Bits;

      function Read_Signed (N : Natural) return Integer_64 is
         U : constant Unsigned_64 := Read_Bits (N);
         Sign_Bit : constant Unsigned_64 := Shift_Left (1, N - 1);
      begin
         if N = 0 then return 0; end if;
         if (U and Sign_Bit) /= 0 then
            return Integer_64 (U) - Integer_64 (Shift_Left (Unsigned_64'(1), N));
         else
            return Integer_64 (U);
         end if;
      end Read_Signed;

      function Read_Unary return Natural is
         C : Natural := 0;
      begin
         while not Err loop
            if Read_Bits (1) = 1 then
               return C;
            end if;
            C := C + 1;
            if C > 65536 then
               Err := True;
               return 0;
            end if;
         end loop;
         return 0;
      end Read_Unary;

      procedure Align_Byte is
      begin
         if Bit_Off /= 0 then
            Bit_Off := 0;
            Bit_Pos := Bit_Pos + 1;
         end if;
      end Align_Byte;

      procedure Skip_UTF8_Num is
         B0 : constant Unsigned_8 := Unsigned_8 (Read_Bits (8));
         Extra : Natural := 0;
      begin
         if (B0 and 16#80#) = 0 then Extra := 0;
         elsif (B0 and 16#E0#) = 16#C0# then Extra := 1;
         elsif (B0 and 16#F0#) = 16#E0# then Extra := 2;
         elsif (B0 and 16#F8#) = 16#F0# then Extra := 3;
         elsif (B0 and 16#FC#) = 16#F8# then Extra := 4;
         elsif (B0 and 16#FE#) = 16#FC# then Extra := 5;
         else Extra := 6;
         end if;
         for K in 1 .. Extra loop
            declare
               Dummy : constant Unsigned_64 := Read_Bits (8);
               pragma Unreferenced (Dummy);
            begin
               null;
            end;
         end loop;
      end Skip_UTF8_Num;

      type Sub_Buf is array (0 .. 8191) of Integer_64;
      type Sub_Buf_Access is access Sub_Buf;
      Ch0 : constant Sub_Buf_Access := new Sub_Buf;
      Ch1 : constant Sub_Buf_Access := new Sub_Buf;

      procedure Decode_Residual
        (Blk_Size : Positive;
         Pred_Ord : Natural;
         Out_S    : in out Sub_Buf)
      is
         Method    : constant Natural := Natural (Read_Bits (2));
         Param_Bit : constant Natural := (if Method = 0 then 4 else 5);
         Esc_Val   : constant Natural := (if Method = 0 then 15 else 31);
         Part_Ord  : constant Natural := Natural (Read_Bits (4));
         Num_Parts : constant Positive := Positive (Shift_Left (Unsigned_32'(1), Part_Ord));
         Part_Len  : constant Natural := Blk_Size / Num_Parts;
         Idx       : Natural := Pred_Ord;
      begin
         if Method > 1 then
            Err := True;
            return;
         end if;
         for Part in 0 .. Num_Parts - 1 loop
            declare
               Param : constant Natural := Natural (Read_Bits (Param_Bit));
               Samples_In_Part : constant Natural :=
                 (if Part = 0 then (if Part_Len > Pred_Ord then Part_Len - Pred_Ord else 0)
                  else Part_Len);
            begin
               if Param = Esc_Val then
                  declare
                     Raw_Bits : constant Natural := Natural (Read_Bits (5));
                  begin
                     for K in 1 .. Samples_In_Part loop
                        exit when Idx > Out_S'Last or else Err;
                        Out_S (Idx) := (if Raw_Bits = 0 then 0 else Read_Signed (Raw_Bits));
                        Idx := Idx + 1;
                     end loop;
                  end;
               else
                  for K in 1 .. Samples_In_Part loop
                     exit when Idx > Out_S'Last or else Err;
                     declare
                        Q : constant Natural := Read_Unary;
                        R : constant Unsigned_64 := (if Param > 0 then Read_Bits (Param) else 0);
                        Folded : constant Unsigned_64 := Shift_Left (Unsigned_64 (Q), Param) or R;
                     begin
                        if (Folded and 1) = 0 then
                           Out_S (Idx) := Integer_64 (Shift_Right (Folded, 1));
                        else
                           Out_S (Idx) := -Integer_64 (Shift_Right (Folded, 1)) - 1;
                        end if;
                        Idx := Idx + 1;
                     end;
                  end loop;
               end if;
            end;
         end loop;
      end Decode_Residual;

      procedure Decode_Subframe
        (Blk_Size : Positive;
         BPS      : Positive;
         Out_S    : in out Sub_Buf)
      is
         Pad0   : constant Unsigned_64 := Read_Bits (1);
         SType  : constant Natural := Natural (Read_Bits (6));
         Wasted : Natural := 0;
         Eff_B  : Positive;
      begin
         if Pad0 /= 0 then Err := True; return; end if;
         if Read_Bits (1) = 1 then
            Wasted := Read_Unary + 1;
         end if;
         Eff_B := Positive'Max (1, Integer (BPS) - Integer (Wasted));

         if SType = 0 then -- CONSTANT
            declare
               V : constant Integer_64 := Read_Signed (Eff_B);
            begin
               for I in 0 .. Blk_Size - 1 loop
                  Out_S (I) := V;
               end loop;
            end;
         elsif SType = 1 then -- VERBATIM
            for I in 0 .. Blk_Size - 1 loop
               Out_S (I) := Read_Signed (Eff_B);
            end loop;
         elsif SType in 8 .. 12 then -- FIXED (order 0..4)
            declare
               Ord : constant Natural := SType - 8;
            begin
               for I in 0 .. Ord - 1 loop
                  Out_S (I) := Read_Signed (Eff_B);
               end loop;
               Decode_Residual (Blk_Size, Ord, Out_S);
               if not Err then
                  for I in Ord .. Blk_Size - 1 loop
                     case Ord is
                        when 0 => null;
                        when 1 => Out_S (I) := Out_S (I) + Out_S (I - 1);
                        when 2 => Out_S (I) := Out_S (I) + 2 * Out_S (I - 1) - Out_S (I - 2);
                        when 3 => Out_S (I) := Out_S (I) + 3 * Out_S (I - 1) - 3 * Out_S (I - 2) + Out_S (I - 3);
                        when 4 => Out_S (I) := Out_S (I) + 4 * Out_S (I - 1) - 6 * Out_S (I - 2) + 4 * Out_S (I - 3) - Out_S (I - 4);
                        when others => null;
                     end case;
                  end loop;
               end if;
            end;
         elsif SType >= 32 then -- LPC (order 1..32, RFC 9639: warmup samples FIRST, then prec/shift/coefs)
            declare
               Ord    : constant Positive := SType - 31;
               Prec   : Positive;
               Shift  : Integer;
               Coefs  : array (1 .. 32) of Integer_64 := [others => 0];
            begin
               for I in 0 .. Ord - 1 loop
                  Out_S (I) := Read_Signed (Eff_B);
               end loop;
               Prec  := Natural (Read_Bits (4)) + 1;
               Shift := Integer (Read_Signed (5));
               for C in 1 .. Ord loop
                  Coefs (C) := Read_Signed (Prec);
               end loop;
               Decode_Residual (Blk_Size, Ord, Out_S);
               if not Err and then Shift >= 0 then
                  for I in Ord .. Blk_Size - 1 loop
                     declare
                        Sum : Integer_64 := 0;
                     begin
                        for C in 1 .. Ord loop
                           Sum := Sum + Coefs (C) * Out_S (I - C);
                        end loop;
                        Out_S (I) := Out_S (I) + ASR (Sum, Natural (Shift));
                     end;
                  end loop;
               end if;
            end;
         else
            Err := True;
         end if;

         if Wasted > 0 and then not Err then
            for I in 0 .. Blk_Size - 1 loop
               Out_S (I) := Out_S (I) * Integer_64 (Shift_Left (Unsigned_64'(1), Wasted));
            end loop;
         end if;
      end Decode_Subframe;

      Max_Frames : constant Natural := Out_PCM'Length / 2;
      Written    : Natural := 0;
   begin
      Frames_Out := 0;
      Inspect_FLAC (Data, Info, Pos);
      if Info.Status /= OK or else Pos = 0 or else Pos > Data'Last then
         return;
      end if;

      Bit_Pos := Pos;
      Bit_Off := 0;
      while Bit_Pos + 5 <= Data'Last and then Written < Max_Frames and then not Err loop
         declare
            Sync : constant Unsigned_64 := Read_Bits (14);
            Res0 : constant Unsigned_64 := Read_Bits (1);
            Strat : constant Unsigned_64 := Read_Bits (1);
            BS_Code : constant Natural := Natural (Read_Bits (4));
            SR_Code : constant Natural := Natural (Read_Bits (4));
            Ch_Assign : constant Natural := Natural (Read_Bits (4));
            SS_Code : constant Natural := Natural (Read_Bits (3));
            Res1 : constant Unsigned_64 := Read_Bits (1);
            Blk_Size : Natural := 0;
            BPS : Positive := Info.Bits_Per_Samp;
            pragma Unreferenced (Strat, Res1);
         begin
            exit when Sync /= 16#3FFE# or else Res0 /= 0;
            Skip_UTF8_Num;
            case BS_Code is
               when 1       => Blk_Size := 192;
               when 2 .. 5  => Blk_Size := Natural (Shift_Left (Unsigned_32'(576), BS_Code - 2));
               when 6       => Blk_Size := Natural (Read_Bits (8)) + 1;
               when 7       => Blk_Size := Natural (Read_Bits (16)) + 1;
               when 8 .. 15 => Blk_Size := Natural (Shift_Left (Unsigned_32'(256), BS_Code - 8));
               when others  => Err := True;
            end case;
            if SR_Code = 12 then
               declare D : constant Unsigned_64 := Read_Bits (8); pragma Unreferenced (D); begin null; end;
            elsif SR_Code in 13 | 14 then
               declare D : constant Unsigned_64 := Read_Bits (16); pragma Unreferenced (D); begin null; end;
            end if;
            case SS_Code is
               when 1 => BPS := 8;
               when 2 => BPS := 12;
               when 4 => BPS := 16;
               when 5 => BPS := 20;
               when 6 => BPS := 24;
               when others => BPS := Info.Bits_Per_Samp;
            end case;
            declare
               CRC8 : constant Unsigned_64 := Read_Bits (8);
               pragma Unreferenced (CRC8);
            begin
               null;
            end;

            if Err or else Blk_Size = 0 or else Blk_Size > 8192 then
               exit;
            end if;

            if Ch_Assign = 0 then -- Mono
               Decode_Subframe (Blk_Size, BPS, Ch0.all);
               Ch1 (0 .. Blk_Size - 1) := Ch0 (0 .. Blk_Size - 1);
            elsif Ch_Assign in 1 | 8 | 9 | 10 then -- Stereo / decorrelated stereo
               Decode_Subframe (Blk_Size, (if Ch_Assign = 9 then BPS + 1 else BPS), Ch0.all);
               Decode_Subframe (Blk_Size, (if Ch_Assign in 8 | 10 then BPS + 1 else BPS), Ch1.all);
               if not Err then
                  if Ch_Assign = 8 then -- Left-side
                     for I in 0 .. Blk_Size - 1 loop
                        Ch1 (I) := Ch0 (I) - Ch1 (I);
                     end loop;
                  elsif Ch_Assign = 9 then -- Side-right
                     for I in 0 .. Blk_Size - 1 loop
                        Ch0 (I) := Ch0 (I) + Ch1 (I);
                     end loop;
                  elsif Ch_Assign = 10 then -- Mid-side
                     for I in 0 .. Blk_Size - 1 loop
                        declare
                           Mid  : Integer_64 := Ch0 (I) * 2;
                           Side : constant Integer_64 := Ch1 (I);
                        begin
                           if (Side mod 2) /= 0 then
                              Mid := Mid + 1;
                           end if;
                           Ch0 (I) := ASR (Mid + Side, 1);
                           Ch1 (I) := ASR (Mid - Side, 1);
                        end;
                     end loop;
                  end if;
               end if;
            else
               Err := True;
            end if;

            exit when Err;
            Align_Byte;
            declare
               CRC16 : constant Unsigned_64 := Read_Bits (16);
               pragma Unreferenced (CRC16);
               Take : constant Natural := Natural'Min (Blk_Size, Max_Frames - Written);
               Shift_Down : constant Natural := (if BPS > 16 then BPS - 16 else 0);
               Shift_Up   : constant Natural := (if BPS < 16 then 16 - BPS else 0);
            begin
               for I in 0 .. Take - 1 loop
                  declare
                     LV : Integer_64 := Ch0 (I);
                     RV : Integer_64 := Ch1 (I);
                  begin
                     if Shift_Down > 0 then
                        LV := LV / Integer_64 (Shift_Left (Unsigned_64'(1), Shift_Down));
                        RV := RV / Integer_64 (Shift_Left (Unsigned_64'(1), Shift_Down));
                     elsif Shift_Up > 0 then
                        LV := LV * Integer_64 (Shift_Left (Unsigned_64'(1), Shift_Up));
                        RV := RV * Integer_64 (Shift_Left (Unsigned_64'(1), Shift_Up));
                     end if;
                     Out_PCM (Out_PCM'First + (Written + I) * 2)     := Clamp_S16 (Integer_32 (LV));
                     Out_PCM (Out_PCM'First + (Written + I) * 2 + 1) := Clamp_S16 (Integer_32 (RV));
                  end;
               end loop;
               Written := Written + Take;
            end;
         end;
      end loop;
      Frames_Out := Written;
      Info.Status := (if Written > 0 then OK else Corrupt_Data);
   end Decode_FLAC;

   ----------------------------------------------------------------------------
   --  2B. Zero-Allocation Streaming Single-Frame FLAC & Ogg-FLAC Demuxer
   ----------------------------------------------------------------------------
   procedure Decode_FLAC_Frame
     (Work         : in out FLAC_Workspace;
      Frame        : Byte_Array;
      Default_Rate : Positive;
      Default_BPS  : Positive;
      Out_PCM      : out PCM_Buffer;
      Frames_Out   : out Natural;
      Sample_Rate  : out Natural;
      OK           : out Boolean)
   is
      Bit_Pos : Positive := Frame'First;
      Bit_Off : Natural range 0 .. 7 := 0;
      Err     : Boolean := False;

      function Read_Bits (N : Natural) return Unsigned_64 is
         V : Unsigned_64 := 0;
      begin
         for I in 1 .. N loop
            if Bit_Pos > Frame'Last then
               Err := True;
               return 0;
            end if;
            declare
               B : constant Unsigned_8 :=
                 Shift_Right (Frame (Bit_Pos), 7 - Bit_Off) and 1;
            begin
               V := Shift_Left (V, 1) or Unsigned_64 (B);
               if Bit_Off = 7 then
                  Bit_Off := 0;
                  Bit_Pos := Bit_Pos + 1;
               else
                  Bit_Off := Bit_Off + 1;
               end if;
            end;
         end loop;
         return V;
      end Read_Bits;

      function Read_Signed (N : Natural) return Integer_64 is
         U : constant Unsigned_64 := Read_Bits (N);
         Sign_Bit : constant Unsigned_64 := Shift_Left (1, N - 1);
      begin
         if N = 0 then return 0; end if;
         if (U and Sign_Bit) /= 0 then
            return Integer_64 (U) - Integer_64 (Shift_Left (Unsigned_64'(1), N));
         else
            return Integer_64 (U);
         end if;
      end Read_Signed;

      function Read_Unary return Natural is
         C : Natural := 0;
      begin
         while not Err loop
            if Read_Bits (1) = 1 then
               return C;
            end if;
            C := C + 1;
            if C > 65536 then
               Err := True;
               return 0;
            end if;
         end loop;
         return 0;
      end Read_Unary;

      procedure Skip_UTF8_Num is
         B0 : constant Unsigned_8 := Unsigned_8 (Read_Bits (8));
         Extra : Natural := 0;
      begin
         if (B0 and 16#80#) = 0 then Extra := 0;
         elsif (B0 and 16#E0#) = 16#C0# then Extra := 1;
         elsif (B0 and 16#F0#) = 16#E0# then Extra := 2;
         elsif (B0 and 16#F8#) = 16#F0# then Extra := 3;
         elsif (B0 and 16#FC#) = 16#F8# then Extra := 4;
         elsif (B0 and 16#FE#) = 16#FC# then Extra := 5;
         else Extra := 6;
         end if;
         for K in 1 .. Extra loop
            declare
               Dummy : constant Unsigned_64 := Read_Bits (8);
               pragma Unreferenced (Dummy);
            begin
               null;
            end;
         end loop;
      end Skip_UTF8_Num;

      procedure Decode_Residual
        (Blk_Size : Positive;
         Pred_Ord : Natural;
         Out_S    : in out FLAC_Subframe_Buf)
      is
         Method    : constant Natural := Natural (Read_Bits (2));
         Param_Bit : constant Natural := (if Method = 0 then 4 else 5);
         Esc_Val   : constant Natural := (if Method = 0 then 15 else 31);
         Part_Ord  : constant Natural := Natural (Read_Bits (4));
         Num_Parts : constant Positive := Positive (Shift_Left (Unsigned_32'(1), Part_Ord));
         Part_Len  : constant Natural := Blk_Size / Num_Parts;
         Idx       : Natural := Pred_Ord;
      begin
         if Method > 1 then
            Err := True;
            return;
         end if;
         for Part in 0 .. Num_Parts - 1 loop
            declare
               Param : constant Natural := Natural (Read_Bits (Param_Bit));
               Samples_In_Part : constant Natural :=
                 (if Part = 0 then (if Part_Len > Pred_Ord then Part_Len - Pred_Ord else 0)
                  else Part_Len);
            begin
               if Param = Esc_Val then
                  declare
                     Raw_Bits : constant Natural := Natural (Read_Bits (5));
                  begin
                     for K in 1 .. Samples_In_Part loop
                        exit when Idx > Out_S'Last or else Err;
                        Out_S (Idx) := (if Raw_Bits = 0 then 0 else Read_Signed (Raw_Bits));
                        Idx := Idx + 1;
                     end loop;
                  end;
               else
                  for K in 1 .. Samples_In_Part loop
                     exit when Idx > Out_S'Last or else Err;
                     declare
                        Q : constant Natural := Read_Unary;
                        R : constant Unsigned_64 := (if Param > 0 then Read_Bits (Param) else 0);
                        Folded : constant Unsigned_64 := Shift_Left (Unsigned_64 (Q), Param) or R;
                     begin
                        if (Folded and 1) = 0 then
                           Out_S (Idx) := Integer_64 (Shift_Right (Folded, 1));
                        else
                           Out_S (Idx) := -Integer_64 (Shift_Right (Folded, 1)) - 1;
                        end if;
                        Idx := Idx + 1;
                     end;
                  end loop;
               end if;
            end;
         end loop;
      end Decode_Residual;

      procedure Decode_Subframe
        (Blk_Size : Positive;
         BPS      : Positive;
         Out_S    : in out FLAC_Subframe_Buf)
      is
         Pad0   : constant Unsigned_64 := Read_Bits (1);
         SType  : constant Natural := Natural (Read_Bits (6));
         Wasted : Natural := 0;
         Eff_B  : Positive;
      begin
         if Pad0 /= 0 then Err := True; return; end if;
         if Read_Bits (1) = 1 then
            Wasted := Read_Unary + 1;
         end if;
         Eff_B := Positive'Max (1, Integer (BPS) - Integer (Wasted));

         if SType = 0 then
            declare
               V : constant Integer_64 := Read_Signed (Eff_B);
            begin
               for I in 0 .. Blk_Size - 1 loop
                  Out_S (I) := V;
               end loop;
            end;
         elsif SType = 1 then
            for I in 0 .. Blk_Size - 1 loop
               Out_S (I) := Read_Signed (Eff_B);
            end loop;
         elsif SType in 8 .. 12 then
            declare
               Ord : constant Natural := SType - 8;
            begin
               for I in 0 .. Ord - 1 loop
                  Out_S (I) := Read_Signed (Eff_B);
               end loop;
               Decode_Residual (Blk_Size, Ord, Out_S);
               if not Err then
                  for I in Ord .. Blk_Size - 1 loop
                     case Ord is
                        when 0 => null;
                        when 1 => Out_S (I) := Out_S (I) + Out_S (I - 1);
                        when 2 => Out_S (I) := Out_S (I) + 2 * Out_S (I - 1) - Out_S (I - 2);
                        when 3 => Out_S (I) := Out_S (I) + 3 * Out_S (I - 1) - 3 * Out_S (I - 2) + Out_S (I - 3);
                        when 4 => Out_S (I) := Out_S (I) + 4 * Out_S (I - 1) - 6 * Out_S (I - 2) + 4 * Out_S (I - 3) - Out_S (I - 4);
                        when others => null;
                     end case;
                  end loop;
               end if;
            end;
         elsif SType >= 32 then
            declare
               Ord   : constant Positive := SType - 31;
               Prec  : Positive;
               Shift : Integer;
               Coefs : array (1 .. 32) of Integer_64 := [others => 0];
            begin
               for I in 0 .. Ord - 1 loop
                  Out_S (I) := Read_Signed (Eff_B);
               end loop;
               Prec  := Natural (Read_Bits (4)) + 1;
               Shift := Integer (Read_Signed (5));
               for C in 1 .. Ord loop
                  Coefs (C) := Read_Signed (Prec);
               end loop;
               Decode_Residual (Blk_Size, Ord, Out_S);
               if not Err and then Shift >= 0 then
                  for I in Ord .. Blk_Size - 1 loop
                     declare
                        Sum : Integer_64 := 0;
                     begin
                        for C in 1 .. Ord loop
                           Sum := Sum + Coefs (C) * Out_S (I - C);
                        end loop;
                        Out_S (I) := Out_S (I) + ASR (Sum, Natural (Shift));
                     end;
                  end loop;
               end if;
            end;
         else
            Err := True;
         end if;

         if Wasted > 0 and then not Err then
            for I in 0 .. Blk_Size - 1 loop
               Out_S (I) := Out_S (I) * Integer_64 (Shift_Left (Unsigned_64'(1), Wasted));
            end loop;
         end if;
      end Decode_Subframe;

      SR_Table : constant array (1 .. 11) of Positive :=
        [88_200, 176_400, 192_000, 8_000, 16_000, 22_050, 24_000, 32_000, 44_100, 48_000, 96_000];
      Sync      : Unsigned_64;
      Res0      : Unsigned_64;
      Strat     : Unsigned_64;
      BS_Code   : Natural;
      SR_Code   : Natural;
      Ch_Assign : Natural;
      SS_Code   : Natural;
      Res1      : Unsigned_64;
      Blk_Size  : Natural := 0;
      BPS       : Positive := Default_BPS;
   begin
      Frames_Out := 0;
      Sample_Rate := Default_Rate;
      OK := False;
      if Frame'Length < 8 then
         return;
      end if;

      Sync := Read_Bits (14);
      Res0 := Read_Bits (1);
      Strat := Read_Bits (1);
      BS_Code := Natural (Read_Bits (4));
      SR_Code := Natural (Read_Bits (4));
      Ch_Assign := Natural (Read_Bits (4));
      SS_Code := Natural (Read_Bits (3));
      Res1 := Read_Bits (1);
      pragma Unreferenced (Strat, Res1);

      if Sync /= 16#3FFE# or else Res0 /= 0 then
         return;
      end if;
      Skip_UTF8_Num;

      case BS_Code is
         when 1       => Blk_Size := 192;
         when 2 .. 5  => Blk_Size := Natural (Shift_Left (Unsigned_32'(576), BS_Code - 2));
         when 6       => Blk_Size := Natural (Read_Bits (8)) + 1;
         when 7       => Blk_Size := Natural (Read_Bits (16)) + 1;
         when 8 .. 15 => Blk_Size := Natural (Shift_Left (Unsigned_32'(256), BS_Code - 8));
         when others  => return;
      end case;

      if SR_Code in 1 .. 11 then
         Sample_Rate := SR_Table (SR_Code);
      elsif SR_Code = 12 then
         Sample_Rate := Natural (Read_Bits (8)) * 1000;
      elsif SR_Code = 13 then
         Sample_Rate := Natural (Read_Bits (16));
      elsif SR_Code = 14 then
         Sample_Rate := Natural (Read_Bits (16)) * 10;
      end if;

      case SS_Code is
         when 1 => BPS := 8;
         when 2 => BPS := 12;
         when 4 => BPS := 16;
         when 5 => BPS := 20;
         when 6 => BPS := 24;
         when others => BPS := Default_BPS;
      end case;

      declare
         CRC8 : constant Unsigned_64 := Read_Bits (8);
         pragma Unreferenced (CRC8);
      begin
         null;
      end;

      if Err or else Blk_Size = 0 or else Blk_Size > FLAC_Max_Block then
         return;
      end if;

      if Ch_Assign = 0 then
         Decode_Subframe (Blk_Size, BPS, Work.Ch0);
         Work.Ch1 (0 .. Blk_Size - 1) := Work.Ch0 (0 .. Blk_Size - 1);
      elsif Ch_Assign in 1 | 8 | 9 | 10 then
         Decode_Subframe (Blk_Size, (if Ch_Assign = 9 then BPS + 1 else BPS), Work.Ch0);
         Decode_Subframe (Blk_Size, (if Ch_Assign in 8 | 10 then BPS + 1 else BPS), Work.Ch1);
         if not Err then
            if Ch_Assign = 8 then
               for I in 0 .. Blk_Size - 1 loop
                  Work.Ch1 (I) := Work.Ch0 (I) - Work.Ch1 (I);
               end loop;
            elsif Ch_Assign = 9 then
               for I in 0 .. Blk_Size - 1 loop
                  Work.Ch0 (I) := Work.Ch0 (I) + Work.Ch1 (I);
               end loop;
            elsif Ch_Assign = 10 then
               for I in 0 .. Blk_Size - 1 loop
                  declare
                     Mid  : Integer_64 := Work.Ch0 (I) * 2;
                     Side : constant Integer_64 := Work.Ch1 (I);
                  begin
                     if (Side mod 2) /= 0 then
                        Mid := Mid + 1;
                     end if;
                     Work.Ch0 (I) := ASR (Mid + Side, 1);
                     Work.Ch1 (I) := ASR (Mid - Side, 1);
                  end;
               end loop;
            end if;
         end if;
      else
         return;
      end if;

      if Err then
         return;
      end if;

      declare
         Take       : constant Natural := Natural'Min (Blk_Size, Out_PCM'Length / 2);
         Shift_Down : constant Natural := (if BPS > 16 then BPS - 16 else 0);
         Shift_Up   : constant Natural := (if BPS < 16 then 16 - BPS else 0);
      begin
         for I in 0 .. Take - 1 loop
            declare
               LV : Integer_64 := Work.Ch0 (I);
               RV : Integer_64 := Work.Ch1 (I);
            begin
               if Shift_Down > 0 then
                  LV := ASR (LV, Shift_Down);
                  RV := ASR (RV, Shift_Down);
               elsif Shift_Up > 0 then
                  LV := LV * Integer_64 (Shift_Left (Unsigned_64'(1), Shift_Up));
                  RV := RV * Integer_64 (Shift_Left (Unsigned_64'(1), Shift_Up));
               end if;
               Out_PCM (Out_PCM'First + I * 2)     := Clamp_S16 (Integer_32 (LV));
               Out_PCM (Out_PCM'First + I * 2 + 1) := Clamp_S16 (Integer_32 (RV));
            end;
         end loop;
         Frames_Out := Take;
         OK := (Take > 0);
      end;
   end Decode_FLAC_Frame;

   procedure Ogg_Reset (D : out Ogg_FLAC_Demuxer) is
   begin
      D.Stage := Ogg_Sync;
      D.Sync_Match := 0;
      D.Hdr_Pos := 0;
      D.Seg_Count := 0;
      D.Seg_Pos := 0;
      D.Cur_Seg := 0;
      D.Cur_Seg_Left := 0;
      D.Packet_Len := 0;
      D.Packet_Drop := False;
      D.Packet_Done := False;
      D.Sample_Rate := 44_100;
      D.Channels := 2;
      D.Bits_Per_Samp := 16;
      D.Artist := (others => <>);
      D.Title := (others => <>);
      D.Meta_Changed := False;
      D.Frames_Decoded := 0;
   end Ogg_Reset;

   procedure Ogg_Feed_Byte
     (D              : in out Ogg_FLAC_Demuxer;
      B              : Unsigned_8;
      Packet_Ready   : out Boolean;
      Is_Audio_Frame : out Boolean)
   is
      OggS_Magic : constant array (1 .. 4) of Unsigned_8 :=
        [Character'Pos ('O'), Character'Pos ('g'), Character'Pos ('g'), Character'Pos ('S')];

      procedure Classify_Packet is
         P_Len : constant Natural := D.Packet_Len;
      begin
         D.Packet_Done := True;
         if D.Packet_Drop or else P_Len < 4 then
            return;
         end if;
         Packet_Ready := True;
         --  1. Ogg-FLAC BOS header: 0x7F "FLAC" + version + header_count + "fLaC" + STREAMINFO
         if P_Len >= 51 and then D.Packet (1) = 16#7F#
           and then D.Packet (2) = Character'Pos ('F')
           and then D.Packet (3) = Character'Pos ('L')
           and then D.Packet (4) = Character'Pos ('A')
           and then D.Packet (5) = Character'Pos ('C')
           and then D.Packet (10) = Character'Pos ('f')
           and then D.Packet (11) = Character'Pos ('L')
           and then D.Packet (12) = Character'Pos ('a')
           and then D.Packet (13) = Character'Pos ('C')
         then
            declare
               W0 : constant Unsigned_32 := Read_BE32 (D.Packet, 28);
               SR : constant Natural := Natural (Shift_Right (W0, 12));
               CH : constant Natural := Natural ((Shift_Right (W0, 9) and 7) + 1);
               BP : constant Natural := Natural ((Shift_Right (W0, 4) and 31) + 1);
            begin
               if SR in 8_000 .. 192_000 then D.Sample_Rate := SR; end if;
               if CH in 1 .. 2 then D.Channels := CH; end if;
               if BP in 8 .. 24 then D.Bits_Per_Samp := BP; end if;
            end;
            return;
         end if;

         --  2. VORBIS_COMMENT metadata block: (byte0 and 0x7F) = 4
         if P_Len >= 12 and then (D.Packet (1) and 16#7F#) = 4 then
            declare
               Info : Track_Info;
            begin
               Parse_Vorbis_Comments (D.Packet, 5, P_Len, Info);
               if Info.Artist.Len > 0 or else Info.Title.Len > 0 then
                  if Info.Artist.Len > 0 then D.Artist := Info.Artist; end if;
                  if Info.Title.Len > 0 then D.Title := Info.Title; end if;
                  D.Meta_Changed := True;
               end if;
            end;
            return;
         end if;

         --  3. Raw FLAC audio frame: 0xFF 0xF8 / 0xFF 0xF9
         if D.Packet (1) = 16#FF# and then (D.Packet (2) and 16#FC#) = 16#F8# then
            Is_Audio_Frame := True;
            D.Frames_Decoded := D.Frames_Decoded + 1;
         end if;
      end Classify_Packet;

      procedure Advance_Segment is
      begin
         while D.Cur_Seg < D.Seg_Count loop
            D.Cur_Seg := D.Cur_Seg + 1;
            D.Cur_Seg_Left := Natural (D.Seg_Table (D.Cur_Seg));
            if D.Cur_Seg_Left > 0 then
               return;
            else
               Classify_Packet;
               if Packet_Ready then
                  return;
               end if;
            end if;
         end loop;
         D.Stage := Ogg_Sync;
         D.Sync_Match := 0;
      end Advance_Segment;
   begin
      Packet_Ready := False;
      Is_Audio_Frame := False;

      if D.Packet_Done then
         D.Packet_Len := 0;
         D.Packet_Drop := False;
         D.Packet_Done := False;
      end if;

      case D.Stage is
         when Ogg_Sync =>
            if B = OggS_Magic (D.Sync_Match + 1) then
               D.Sync_Match := D.Sync_Match + 1;
               D.Hdr (D.Sync_Match) := B;
               if D.Sync_Match = 4 then
                  D.Hdr_Pos := 4;
                  D.Stage := Ogg_Header;
               end if;
            else
               D.Sync_Match := (if B = OggS_Magic (1) then 1 else 0);
               if D.Sync_Match = 1 then
                  D.Hdr (1) := B;
               end if;
            end if;

         when Ogg_Header =>
            D.Hdr_Pos := D.Hdr_Pos + 1;
            D.Hdr (D.Hdr_Pos) := B;
            if D.Hdr_Pos = 27 then
               D.Seg_Count := Natural (D.Hdr (27));
               if (D.Hdr (6) and 1) = 0 then
                  D.Packet_Len := 0;
                  D.Packet_Drop := False;
               end if;
               if D.Seg_Count = 0 then
                  D.Stage := Ogg_Sync;
                  D.Sync_Match := 0;
               else
                  D.Seg_Pos := 0;
                  D.Stage := Ogg_Lace;
               end if;
            end if;

         when Ogg_Lace =>
            D.Seg_Pos := D.Seg_Pos + 1;
            D.Seg_Table (D.Seg_Pos) := B;
            if D.Seg_Pos = D.Seg_Count then
               D.Stage := Ogg_Body;
               D.Cur_Seg := 0;
               D.Cur_Seg_Left := 0;
               Advance_Segment;
            end if;

         when Ogg_Body =>
            if D.Cur_Seg_Left = 0 then
               Advance_Segment;
               if D.Stage /= Ogg_Body then
                  return;
               end if;
            end if;
            if not D.Packet_Drop then
               if D.Packet_Len < Ogg_Max_Packet then
                  D.Packet_Len := D.Packet_Len + 1;
                  D.Packet (D.Packet_Len) := B;
               else
                  D.Packet_Drop := True;
               end if;
            end if;
            D.Cur_Seg_Left := D.Cur_Seg_Left - 1;
            if D.Cur_Seg_Left = 0 then
               declare
                  Seg_Len : constant Unsigned_8 := D.Seg_Table (D.Cur_Seg);
               begin
                  if Seg_Len < 255 then
                     Classify_Packet;
                     if D.Cur_Seg >= D.Seg_Count then
                        D.Stage := Ogg_Sync;
                        D.Sync_Match := 0;
                     end if;
                  else
                     Advance_Segment;
                  end if;
               end;
            end if;
      end case;
   end Ogg_Feed_Byte;

   procedure Resampler_Reset (R : out Stream_Resampler) is
   begin
      R.Has_Prev := False;
      R.Prev_L := 0;
      R.Prev_R := 0;
      R.Frac_Acc := 0;
   end Resampler_Reset;

   procedure Resample_Stereo_Stream
     (R          : in out Stream_Resampler;
      Src        : PCM_Buffer;
      Src_Frames : Natural;
      Src_Rate   : Positive;
      Dst        : out PCM_Buffer;
      Dst_Rate   : Positive;
      Dst_Frames : out Natural)
   is
      Max_Out  : constant Natural := Dst'Length / 2;
      Rate_In  : constant Unsigned_64 := Unsigned_64 (Src_Rate);
      Rate_Out : constant Unsigned_64 := Unsigned_64 (Dst_Rate);
      Pos      : Unsigned_64 := R.Frac_Acc;
      Limit    : constant Unsigned_64 := Unsigned_64 (Src_Frames) * Rate_Out;
      Written  : Natural := 0;
   begin
      Dst_Frames := 0;
      if Src_Frames = 0 or else Max_Out = 0 then
         return;
      end if;
      if Src_Rate = Dst_Rate then
         declare
            Take : constant Natural := Natural'Min (Src_Frames, Max_Out);
         begin
            Dst (Dst'First .. Dst'First + Take * 2 - 1) :=
              Src (Src'First .. Src'First + Take * 2 - 1);
            R.Prev_L := Src (Src'First + (Take - 1) * 2);
            R.Prev_R := Src (Src'First + (Take - 1) * 2 + 1);
            R.Has_Prev := True;
            R.Frac_Acc := 0;
            Dst_Frames := Take;
            return;
         end;
      end if;

      if not R.Has_Prev then
         R.Prev_L := Src (Src'First);
         R.Prev_R := Src (Src'First + 1);
         R.Has_Prev := True;
      end if;

      while Pos < Limit and then Written < Max_Out loop
         declare
            Idx  : constant Natural := Natural (Pos / Rate_Out);
            Frac : constant Integer_64 := Integer_64 (Pos mod Rate_Out);
            Inv  : constant Integer_64 := Integer_64 (Rate_Out) - Frac;
            L0, R0, L1, R1 : Integer_64;
         begin
            if Idx = 0 then
               L0 := Integer_64 (R.Prev_L);
               R0 := Integer_64 (R.Prev_R);
            else
               L0 := Integer_64 (Src (Src'First + (Idx - 1) * 2));
               R0 := Integer_64 (Src (Src'First + (Idx - 1) * 2 + 1));
            end if;
            L1 := Integer_64 (Src (Src'First + Idx * 2));
            R1 := Integer_64 (Src (Src'First + Idx * 2 + 1));

            Dst (Dst'First + Written * 2) :=
              Clamp_S16 (Integer_32 ((L0 * Inv + L1 * Frac) / Integer_64 (Rate_Out)));
            Dst (Dst'First + Written * 2 + 1) :=
              Clamp_S16 (Integer_32 ((R0 * Inv + R1 * Frac) / Integer_64 (Rate_Out)));
            Written := Written + 1;
            Pos := Pos + Rate_In;
         end;
      end loop;

      R.Prev_L := Src (Src'First + (Src_Frames - 1) * 2);
      R.Prev_R := Src (Src'First + (Src_Frames - 1) * 2 + 1);
      R.Frac_Acc := (if Pos >= Limit then Pos - Limit else 0);
      Dst_Frames := Written;
   end Resample_Stereo_Stream;

   ----------------------------------------------------------------------------
   --  3. MP3 (ID3v2 / ID3v1 + MPEG-1 Layer III Header & Duration Inspector)
   ----------------------------------------------------------------------------
   procedure Inspect_MP3 (Data : Byte_Array; Info : out Track_Info) is
      P : Positive := Data'First;
      MPEG1_L3_BR : constant array (0 .. 15) of Natural :=
        [0, 32, 40, 48, 56, 64, 80, 96, 112, 128, 160, 192, 224, 256, 320, 0];
      MPEG1_SR : constant array (0 .. 3) of Natural := [44100, 48000, 32000, 0];
   begin
      Info := (Format => Fmt_MP3, Bits_Per_Samp => 16, others => <>);
      if Data'Length < 10 then
         Info.Status := Truncated;
         return;
      end if;

      --  Parse ID3v2 header & frames if present
      if Data (P) = Character'Pos ('I') and then Data (P + 1) = Character'Pos ('D')
        and then Data (P + 2) = Character'Pos ('3')
      then
         declare
            Ver : constant Unsigned_8 := Data (P + 3);
            Tag_Size : constant Natural :=
              Natural (Shift_Left (Unsigned_32 (Data (P + 6) and 16#7F#), 21)
                       or Shift_Left (Unsigned_32 (Data (P + 7) and 16#7F#), 14)
                       or Shift_Left (Unsigned_32 (Data (P + 8) and 16#7F#), 7)
                       or Unsigned_32 (Data (P + 9) and 16#7F#));
            FP : Positive := P + 10;
            Tag_End : constant Natural := Natural'Min (Data'Last, P + 10 + Tag_Size - 1);
         begin
            while Ver in 3 | 4 and then FP + 10 <= Tag_End loop
               exit when Data (FP) = 0;
               declare
                  ID : constant String :=
                    [Character'Val (Data (FP)), Character'Val (Data (FP + 1)),
                     Character'Val (Data (FP + 2)), Character'Val (Data (FP + 3))];
                  FLen : constant Natural :=
                    (if Ver = 4 then
                        Natural (Shift_Left (Unsigned_32 (Data (FP + 4) and 16#7F#), 21)
                                 or Shift_Left (Unsigned_32 (Data (FP + 5) and 16#7F#), 14)
                                 or Shift_Left (Unsigned_32 (Data (FP + 6) and 16#7F#), 7)
                                 or Unsigned_32 (Data (FP + 7) and 16#7F#))
                     else Natural (Read_BE32 (Data, FP + 4)));
               begin
                  exit when FLen = 0 or else FP + 10 + FLen - 1 > Tag_End;
                  if FLen > 1 then
                     declare
                        Enc    : constant Unsigned_8 := Data (FP + 10);
                        Text_S : constant String := Decode_ID3_Text (Data, Enc, FP + 11, FLen - 1);
                     begin
                        if ID = "TIT2" then Set_Text (Info.Title, Text_S);
                        elsif ID = "TPE1" then Set_Text (Info.Artist, Text_S);
                        elsif ID = "TALB" then Set_Text (Info.Album, Text_S);
                        elsif ID = "TCON" then Set_Text (Info.Genre, Text_S);
                        end if;
                     end;
                  end if;
                  FP := FP + 10 + FLen;
               end;
            end loop;
            while Ver = 2 and then FP + 6 <= Tag_End loop
               exit when Data (FP) = 0;
               declare
                  ID   : constant String :=
                    [Character'Val (Data (FP)), Character'Val (Data (FP + 1)),
                     Character'Val (Data (FP + 2))];
                  FLen : constant Natural := Natural (Read_BE24 (Data, FP + 3));
               begin
                  exit when FLen = 0 or else FP + 6 + FLen - 1 > Tag_End;
                  if FLen > 1 then
                     declare
                        Enc    : constant Unsigned_8 := Data (FP + 6);
                        Text_S : constant String := Decode_ID3_Text (Data, Enc, FP + 7, FLen - 1);
                     begin
                        if ID = "TT2" then Set_Text (Info.Title, Text_S);
                        elsif ID = "TP1" then Set_Text (Info.Artist, Text_S);
                        elsif ID = "TAL" then Set_Text (Info.Album, Text_S);
                        elsif ID = "TCO" then Set_Text (Info.Genre, Text_S);
                        end if;
                     end;
                  end if;
                  FP := FP + 6 + FLen;
               end;
            end loop;
            if P + 10 + Tag_Size <= Data'Last then
               P := P + 10 + Tag_Size;
            end if;
         end;
      end if;

      --  Scan for first valid MPEG-1 Layer III frame sync (0xFF 0xFB / 0xFA / 0xF3 / 0xF2)
      declare
         Limit : constant Natural := Natural'Min (Data'Last - 3, P + 4096);
      begin
         while P <= Limit loop
            if Data (P) = 16#FF# and then (Data (P + 1) and 16#E0#) = 16#E0# then
               declare
                  B1 : constant Unsigned_8 := Data (P + 1);
                  B2 : constant Unsigned_8 := Data (P + 2);
                  B3 : constant Unsigned_8 := Data (P + 3);
                  Ver_Bits : constant Natural := Natural (Shift_Right (B1, 3) and 3);
                  Lay_Bits : constant Natural := Natural (Shift_Right (B1, 1) and 3);
                  BR_Idx   : constant Natural := Natural (Shift_Right (B2, 4) and 15);
                  SR_Idx   : constant Natural := Natural (Shift_Right (B2, 2) and 3);
                  Mode_B   : constant Natural := Natural (Shift_Right (B3, 6) and 3);
               begin
                  if Ver_Bits = 3 and then Lay_Bits = 1
                    and then MPEG1_L3_BR (BR_Idx) > 0 and then MPEG1_SR (SR_Idx) > 0
                  then
                     Info.Bitrate_Kbps := MPEG1_L3_BR (BR_Idx);
                     Info.Sample_Rate  := MPEG1_SR (SR_Idx);
                     Info.Channels     := (if Mode_B = 3 then 1 else 2);
                     declare
                        Audio_Bytes : constant Natural := Data'Last - P + 1;
                     begin
                        Info.Duration_Sec := (Audio_Bytes * 8) / (Info.Bitrate_Kbps * 1000);
                        Info.Total_Frames := Unsigned_64 (Info.Duration_Sec) * Unsigned_64 (Info.Sample_Rate);
                     end;
                     Info.Status := OK;
                     return;
                  end if;
               end;
            end if;
            P := P + 1;
         end loop;
      end;

      --  ID3v1 fallback at tail (last 128 bytes)
      if Data'Length >= 128 then
         declare
            T : constant Positive := Data'Last - 127;
         begin
            if Data (T) = Character'Pos ('T') and then Data (T + 1) = Character'Pos ('A')
              and then Data (T + 2) = Character'Pos ('G')
            then
               if Info.Title.Len = 0 then Set_Text (Info.Title, Bytes_To_ASCII (Data, T + 3, 30)); end if;
               if Info.Artist.Len = 0 then Set_Text (Info.Artist, Bytes_To_ASCII (Data, T + 33, 30)); end if;
               if Info.Album.Len = 0 then Set_Text (Info.Album, Bytes_To_ASCII (Data, T + 63, 30)); end if;
            end if;
         end;
      end if;
      Info.Status := Corrupt_Data;
   end Inspect_MP3;

   ----------------------------------------------------------------------------
   --  4. Ogg Vorbis Page Framing + Identification & Comment Header Inspector
   ----------------------------------------------------------------------------
   procedure Inspect_Ogg (Data : Byte_Array; Info : out Track_Info) is
      P       : Positive := Data'First;
      Got_ID  : Boolean := False;
      Max_Gran : Unsigned_64 := 0;
   begin
      Info := (Format => Fmt_OGG_Vorbis, Bits_Per_Samp => 16, others => <>);
      while P + 27 <= Data'Last loop
         exit when Data (P) /= Character'Pos ('O') or else Data (P + 1) /= Character'Pos ('g')
           or else Data (P + 2) /= Character'Pos ('g') or else Data (P + 3) /= Character'Pos ('S');
         declare
            Gran_Lo : constant Unsigned_32 := Read_LE32 (Data, P + 6);
            Gran_Hi : constant Unsigned_32 := Read_LE32 (Data, P + 10);
            Gran    : constant Unsigned_64 := Shift_Left (Unsigned_64 (Gran_Hi), 32) or Unsigned_64 (Gran_Lo);
            NSegs   : constant Natural := Natural (Data (P + 26));
            Payload_Len : Natural := 0;
            Body_P  : Positive;
         begin
            exit when P + 27 + NSegs > Data'Last + 1;
            for S in 0 .. NSegs - 1 loop
               Payload_Len := Payload_Len + Natural (Data (P + 27 + S));
            end loop;
            Body_P := P + 27 + NSegs;
            exit when Unsigned_64 (Body_P) + Unsigned_64 (Payload_Len) > Unsigned_64 (Data'Last) + 1;

            if Gran /= 16#FFFF_FFFF_FFFF_FFFF# and then Gran > Max_Gran then
               Max_Gran := Gran;
            end if;

            if Payload_Len >= 30
              and then Data (Body_P) = 1
              and then Bytes_To_ASCII (Data, Body_P + 1, 6) = "vorbis"
            then
               Info.Channels    := Natural (Data (Body_P + 11));
               Info.Sample_Rate := Natural (Read_LE32 (Data, Body_P + 12));
               Info.Bitrate_Kbps := Natural (Read_LE32 (Data, Body_P + 20) / 1000);
               Got_ID := (Info.Sample_Rate > 0 and then Info.Channels in 1 .. 2);
            elsif Payload_Len >= 16
              and then Data (Body_P) = 3
              and then Bytes_To_ASCII (Data, Body_P + 1, 6) = "vorbis"
            then
               Parse_Vorbis_Comments (Data, Body_P + 7, Body_P + Payload_Len - 1, Info);
            end if;

            exit when Body_P + Payload_Len > Data'Last;
            P := Body_P + Payload_Len;
         end;
      end loop;

      if not Got_ID then
         Info.Status := Corrupt_Data;
         return;
      end if;
      Info.Total_Frames := Max_Gran;
      if Info.Sample_Rate > 0 then
         Info.Duration_Sec := Natural (Max_Gran / Unsigned_64 (Info.Sample_Rate));
      end if;
      Info.Status := OK;
   end Inspect_Ogg;

   ----------------------------------------------------------------------------
   --  Unified Inspect & Decode_PCM Dispatchers
   ----------------------------------------------------------------------------
   function ID3v2_Tag_Bytes (Data : Byte_Array) return Natural is
      P : constant Positive := Data'First;
   begin
      if Data'Length < 10 then
         return 0;
      end if;
      if Data (P) = Character'Pos ('I')
        and then Data (P + 1) = Character'Pos ('D')
        and then Data (P + 2) = Character'Pos ('3')
        and then Data (P + 3) in 2 .. 4
      then
         declare
            Flags : constant Unsigned_8 := Data (P + 5);
            Sz    : constant Unsigned_32 :=
              Shift_Left (Unsigned_32 (Data (P + 6) and 16#7F#), 21)
              or Shift_Left (Unsigned_32 (Data (P + 7) and 16#7F#), 14)
              or Shift_Left (Unsigned_32 (Data (P + 8) and 16#7F#), 7)
              or Unsigned_32 (Data (P + 9) and 16#7F#);
            Footer : constant Unsigned_32 := (if (Flags and 16#10#) /= 0 then 10 else 0);
         begin
            if Sz <= 32 * 1024 * 1024 then
               return Natural (10 + Sz + Footer);
            end if;
         end;
      end if;
      return 0;
   end ID3v2_Tag_Bytes;

   procedure Inspect_MP3_Frames
     (Frame_Buf    : Byte_Array;
      Audio_Bytes  : Unsigned_64;
      Sample_Rate  : out Natural;
      Channels     : out Natural;
      Bitrate_Kbps : out Natural;
      Duration_Sec : out Natural;
      OK           : out Boolean)
   is
      MPEG1_L3_BR : constant array (0 .. 15) of Natural :=
        [0, 32, 40, 48, 56, 64, 80, 96, 112, 128, 160, 192, 224, 256, 320, 0];
      MPEG2_L3_BR : constant array (0 .. 15) of Natural :=
        [0, 8, 16, 24, 32, 40, 48, 56, 64, 80, 96, 112, 128, 144, 160, 0];
      MPEG1_SR : constant array (0 .. 3) of Natural := [44_100, 48_000, 32_000, 0];
      MPEG2_SR : constant array (0 .. 3) of Natural := [22_050, 24_000, 16_000, 0];
      P        : Positive := Frame_Buf'First;
      Limit    : constant Natural :=
        (if Frame_Buf'Length >= 4
         then Natural'Min (Frame_Buf'Last - 3, Frame_Buf'First + 4_096)
         else 0);
   begin
      Sample_Rate  := 0;
      Channels     := 0;
      Bitrate_Kbps := 0;
      Duration_Sec := 0;
      OK           := False;
      if Frame_Buf'Length < 4 then
         return;
      end if;

      while P <= Limit loop
         if Frame_Buf (P) = 16#FF# and then (Frame_Buf (P + 1) and 16#E0#) = 16#E0# then
            declare
               B1       : constant Unsigned_8 := Frame_Buf (P + 1);
               B2       : constant Unsigned_8 := Frame_Buf (P + 2);
               B3       : constant Unsigned_8 := Frame_Buf (P + 3);
               Ver_Bits : constant Natural := Natural (Shift_Right (B1, 3) and 3);
               Lay_Bits : constant Natural := Natural (Shift_Right (B1, 1) and 3);
               BR_Idx   : constant Natural := Natural (Shift_Right (B2, 4) and 15);
               SR_Idx   : constant Natural := Natural (Shift_Right (B2, 2) and 3);
               Mode_B   : constant Natural := Natural (Shift_Right (B3, 6) and 3);
               Is_MPEG1 : constant Boolean := (Ver_Bits = 3);
               Is_MPEG2 : constant Boolean := (Ver_Bits = 2);
               BR       : constant Natural :=
                 (if Is_MPEG1 then MPEG1_L3_BR (BR_Idx)
                  elsif Is_MPEG2 then MPEG2_L3_BR (BR_Idx)
                  else 0);
               SR       : constant Natural :=
                 (if Is_MPEG1 then MPEG1_SR (SR_Idx)
                  elsif Is_MPEG2 then MPEG2_SR (SR_Idx)
                  else 0);
            begin
               if (Is_MPEG1 or else Is_MPEG2) and then Lay_Bits = 1 and then BR > 0 and then SR > 0 then
                  Sample_Rate  := SR;
                  Channels     := (if Mode_B = 3 then 1 else 2);
                  Bitrate_Kbps := BR;
                  OK           := True;

                  --  Check for Xing / Info VBR header inside this first frame.
                  declare
                     Side_Info : constant Natural :=
                       (if Is_MPEG1 then (if Channels = 1 then 17 else 32)
                        else (if Channels = 1 then 9 else 17));
                     X_Pos     : constant Positive := P + 4 + Side_Info;
                     SPF       : constant Unsigned_64 := (if Is_MPEG1 then 1152 else 576);
                     Got_VBR   : Boolean := False;
                  begin
                     if X_Pos + 11 <= Frame_Buf'Last
                       and then ((Frame_Buf (X_Pos) = Character'Pos ('X')
                                  and then Frame_Buf (X_Pos + 1) = Character'Pos ('i')
                                  and then Frame_Buf (X_Pos + 2) = Character'Pos ('n')
                                  and then Frame_Buf (X_Pos + 3) = Character'Pos ('g'))
                                 or else (Frame_Buf (X_Pos) = Character'Pos ('I')
                                          and then Frame_Buf (X_Pos + 1) = Character'Pos ('n')
                                          and then Frame_Buf (X_Pos + 2) = Character'Pos ('f')
                                          and then Frame_Buf (X_Pos + 3) = Character'Pos ('o')))
                     then
                        declare
                           Flags : constant Unsigned_32 := Read_BE32 (Frame_Buf, X_Pos + 4);
                        begin
                           if (Flags and 1) /= 0 then
                              declare
                                 N_Frames : constant Unsigned_32 := Read_BE32 (Frame_Buf, X_Pos + 8);
                                 Dur64    : constant Unsigned_64 :=
                                   (Unsigned_64 (N_Frames) * SPF) / Unsigned_64 (SR);
                              begin
                                 if Dur64 > 0 and then Dur64 < 86_400 then
                                    Duration_Sec := Natural (Dur64);
                                    if Audio_Bytes > 0 then
                                       Bitrate_Kbps :=
                                         Natural ((Audio_Bytes * 8) / (Dur64 * 1000));
                                    end if;
                                    Got_VBR := True;
                                 end if;
                              end;
                           end if;
                        end;
                     end if;

                     if not Got_VBR and then Audio_Bytes > 0 then
                        declare
                           Dur64 : constant Unsigned_64 :=
                             (Audio_Bytes * 8) / Unsigned_64 (BR * 1000);
                        begin
                           if Dur64 < 86_400 then
                              Duration_Sec := Natural (Dur64);
                           end if;
                        end;
                     end if;
                  end;
                  return;
               end if;
            end;
         end if;
         P := P + 1;
      end loop;
   end Inspect_MP3_Frames;

   function Looks_Like_Image (Data : Byte_Array; Pos, Last : Natural) return Boolean is
   begin
      if Pos > Last or else Last - Pos + 1 < 4 then
         return False;
      end if;
      --  JPEG (FF D8), PNG (89 50 4E 47), QOI (qoif), BMP (BM)
      return (Data (Pos) = 16#FF# and then Data (Pos + 1) = 16#D8#)
        or else (Data (Pos) = 16#89# and then Data (Pos + 1) = 16#50#
                 and then Data (Pos + 2) = 16#4E# and then Data (Pos + 3) = 16#47#)
        or else (Data (Pos) = Character'Pos ('q') and then Data (Pos + 1) = Character'Pos ('o')
                 and then Data (Pos + 2) = Character'Pos ('i') and then Data (Pos + 3) = Character'Pos ('f'))
        or else (Data (Pos) = Character'Pos ('B') and then Data (Pos + 1) = Character'Pos ('M'));
   end Looks_Like_Image;

   procedure Extract_Artwork
     (Data      : Byte_Array;
      Img_Start : out Natural;
      Img_Len   : out Natural;
      Found     : out Boolean)
   is
      P        : constant Positive := Data'First;
      Best_Pos : Natural := 0;
      Best_Len : Natural := 0;
      Best_Pri : Natural := 0; -- 2 = front cover (type 3), 1 = any other image

      procedure Consider_Candidate (Pic_Type : Unsigned_8; Start_Pos, Frame_End : Natural) is
         Q   : Natural := Start_Pos;
         Pri : constant Natural := (if Pic_Type = 3 then 2 else 1);
      begin
         --  Allow up to 4 slack NUL bytes from quirky taggers before JPEG/PNG magic.
         for Skip in 0 .. 4 loop
            exit when Q + Skip > Frame_End;
            if Looks_Like_Image (Data, Q + Skip, Frame_End) then
               Q := Q + Skip;
               if Pri > Best_Pri then
                  Best_Pri := Pri;
                  Best_Pos := Q;
                  Best_Len := Frame_End - Q + 1;
               end if;
               return;
            end if;
         end loop;
      end Consider_Candidate;
   begin
      Img_Start := 0;
      Img_Len := 0;
      Found := False;
      if Data'Length < 16 then
         return;
      end if;

      --  Case 1: FLAC METADATA_BLOCK_PICTURE (block type 6)
      if Data (P) = Character'Pos ('f') and then Data (P + 1) = Character'Pos ('L')
        and then Data (P + 2) = Character'Pos ('a') and then Data (P + 3) = Character'Pos ('C')
      then
         declare
            FP      : Positive := P + 4;
            Is_Last : Boolean := False;
         begin
            while not Is_Last and then FP + 3 <= Data'Last loop
               declare
                  Hdr    : constant Unsigned_8 := Data (FP);
                  BType  : constant Unsigned_8 := Hdr and 16#7F#;
                  BLen   : constant Natural := Natural (Read_BE24 (Data, FP + 1));
                  Body_P : constant Positive := FP + 4;
               begin
                  Is_Last := (Hdr and 16#80#) /= 0;
                  exit when Unsigned_64 (Body_P) + Unsigned_64 (BLen) > Unsigned_64 (Data'Last) + 1;
                  if BType = 6 and then BLen >= 32 then
                     declare
                        BEnd     : constant Natural := Body_P + BLen - 1;
                        Q        : Unsigned_64 := Unsigned_64 (Body_P);
                        Pic_Type : constant Unsigned_32 := Read_BE32 (Data, Body_P);
                        Mime_Len : Unsigned_32;
                        Desc_Len : Unsigned_32;
                        Data_Len : Unsigned_32;
                     begin
                        Q := Q + 4;
                        if Q + 4 <= Unsigned_64 (BEnd) + 1 then
                           Mime_Len := Read_BE32 (Data, Positive (Q));
                           Q := Q + 4 + Unsigned_64 (Mime_Len);
                           if Q + 4 <= Unsigned_64 (BEnd) + 1 then
                              Desc_Len := Read_BE32 (Data, Positive (Q));
                              Q := Q + 4 + Unsigned_64 (Desc_Len) + 16; -- w, h, depth, colors
                              if Q + 4 <= Unsigned_64 (BEnd) + 1 then
                                 Data_Len := Read_BE32 (Data, Positive (Q));
                                 Q := Q + 4;
                                 if Data_Len >= 8
                                   and then Q + Unsigned_64 (Data_Len) <= Unsigned_64 (BEnd) + 1
                                 then
                                    Consider_Candidate
                                      (Unsigned_8 (Pic_Type and 16#FF#),
                                       Positive (Q),
                                       Positive (Q + Unsigned_64 (Data_Len) - 1));
                                 end if;
                              end if;
                           end if;
                        end if;
                     end;
                  end if;
                  FP := Body_P + BLen;
               end;
            end loop;
         end;

      --  Case 2: ID3v2.2 PIC / ID3v2.3 & ID3v2.4 APIC
      elsif Data (P) = Character'Pos ('I') and then Data (P + 1) = Character'Pos ('D')
        and then Data (P + 2) = Character'Pos ('3')
      then
         declare
            Ver      : constant Unsigned_8 := Data (P + 3);
            Tag_Size : constant Natural :=
              Natural (Shift_Left (Unsigned_32 (Data (P + 6) and 16#7F#), 21)
                       or Shift_Left (Unsigned_32 (Data (P + 7) and 16#7F#), 14)
                       or Shift_Left (Unsigned_32 (Data (P + 8) and 16#7F#), 7)
                       or Unsigned_32 (Data (P + 9) and 16#7F#));
            FP       : Positive := P + 10;
            Tag_End  : constant Natural := Natural'Min (Data'Last, P + 10 + Tag_Size - 1);
         begin
            --  Skip optional ID3v2 extended header (flags bit 6).
            if Ver in 3 | 4 and then (Data (P + 5) and 16#40#) /= 0 and then FP + 4 <= Tag_End then
               declare
                  Ext_Sz : constant Natural :=
                    (if Ver = 4 then
                        Natural (Shift_Left (Unsigned_32 (Data (FP) and 16#7F#), 21)
                                 or Shift_Left (Unsigned_32 (Data (FP + 1) and 16#7F#), 14)
                                 or Shift_Left (Unsigned_32 (Data (FP + 2) and 16#7F#), 7)
                                 or Unsigned_32 (Data (FP + 3) and 16#7F#))
                     else 4 + Natural (Read_BE32 (Data, FP)));
               begin
                  if Unsigned_64 (FP) + Unsigned_64 (Ext_Sz) <= Unsigned_64 (Tag_End) then
                     FP := FP + Ext_Sz;
                  end if;
               end;
            end if;

            while Ver in 3 | 4 and then FP + 10 <= Tag_End loop
               exit when Data (FP) = 0;
               declare
                  ID   : constant String :=
                    [Character'Val (Data (FP)), Character'Val (Data (FP + 1)),
                     Character'Val (Data (FP + 2)), Character'Val (Data (FP + 3))];
                  FLen : constant Natural :=
                    (if Ver = 4 then
                        Natural (Shift_Left (Unsigned_32 (Data (FP + 4) and 16#7F#), 21)
                                 or Shift_Left (Unsigned_32 (Data (FP + 5) and 16#7F#), 14)
                                 or Shift_Left (Unsigned_32 (Data (FP + 6) and 16#7F#), 7)
                                 or Unsigned_32 (Data (FP + 7) and 16#7F#))
                     else Natural (Read_BE32 (Data, FP + 4)));
               begin
                  exit when FLen = 0 or else Unsigned_64 (FP) + 10 + Unsigned_64 (FLen) - 1 > Unsigned_64 (Tag_End);
                  if ID = "APIC" and then FLen >= 16 then
                     declare
                        FStart : constant Positive := FP + 10;
                        FEnd   : constant Positive := FP + 10 + FLen - 1;
                        Enc    : constant Unsigned_8 := Data (FStart);
                        Q      : Natural := FStart + 1;
                        PType  : Unsigned_8 := 0;
                     begin
                        --  Skip NUL-terminated ASCII MIME type
                        while Q <= FEnd and then Data (Q) /= 0 loop
                           Q := Q + 1;
                        end loop;
                        if Q + 2 <= FEnd then
                           Q := Q + 1; -- skip NUL
                           PType := Data (Q);
                           Q := Q + 1; -- skip picture type
                           --  Skip NUL-terminated description (2-byte NUL for UTF-16)
                           if Enc in 1 | 2 then
                              while Q + 1 <= FEnd and then not (Data (Q) = 0 and then Data (Q + 1) = 0) loop
                                 Q := Q + 2;
                              end loop;
                              if Q + 2 <= FEnd then
                                 Q := Q + 2;
                                 Consider_Candidate (PType, Q, FEnd);
                              end if;
                           else
                              while Q <= FEnd and then Data (Q) /= 0 loop
                                 Q := Q + 1;
                              end loop;
                              if Q + 1 <= FEnd then
                                 Q := Q + 1;
                                 Consider_Candidate (PType, Q, FEnd);
                              end if;
                           end if;
                        end if;
                     end;
                  end if;
                  FP := FP + 10 + FLen;
               end;
            end loop;

            while Ver = 2 and then FP + 6 <= Tag_End loop
               exit when Data (FP) = 0;
               declare
                  ID   : constant String :=
                    [Character'Val (Data (FP)), Character'Val (Data (FP + 1)),
                     Character'Val (Data (FP + 2))];
                  FLen : constant Natural := Natural (Read_BE24 (Data, FP + 3));
               begin
                  exit when FLen = 0 or else Unsigned_64 (FP) + 6 + Unsigned_64 (FLen) - 1 > Unsigned_64 (Tag_End);
                  if ID = "PIC" and then FLen >= 12 then
                     declare
                        FStart : constant Positive := FP + 6;
                        FEnd   : constant Positive := FP + 6 + FLen - 1;
                        Enc    : constant Unsigned_8 := Data (FStart);
                        PType  : constant Unsigned_8 := Data (FStart + 4);
                        Q      : Natural := FStart + 5; -- enc(1) + fmt(3) + type(1)
                     begin
                        if Enc in 1 | 2 then
                           while Q + 1 <= FEnd and then not (Data (Q) = 0 and then Data (Q + 1) = 0) loop
                              Q := Q + 2;
                           end loop;
                           if Q + 2 <= FEnd then
                              Q := Q + 2;
                              Consider_Candidate (PType, Q, FEnd);
                           end if;
                        else
                           while Q <= FEnd and then Data (Q) /= 0 loop
                              Q := Q + 1;
                           end loop;
                           if Q + 1 <= FEnd then
                              Q := Q + 1;
                              Consider_Candidate (PType, Q, FEnd);
                           end if;
                        end if;
                     end;
                  end if;
                  FP := FP + 6 + FLen;
               end;
            end loop;
         end;
      end if;

      if Best_Pri > 0 and then Best_Len > 0 then
         Img_Start := Best_Pos;
         Img_Len := Best_Len;
         Found := True;
      end if;
   end Extract_Artwork;

   procedure Inspect (Data : Byte_Array; Info : out Track_Info) is
      D1, D2 : Natural;
   begin
      case Detect_Format (Data) is
         when Fmt_WAV        => Inspect_WAV (Data, Info, D1, D2);
         when Fmt_FLAC       => Inspect_FLAC (Data, Info, D1);
         when Fmt_MP3        => Inspect_MP3 (Data, Info);
         when Fmt_OGG_Vorbis => Inspect_Ogg (Data, Info);
         when others         => Info := (Status => Unknown_Format, others => <>);
      end case;
   end Inspect;

   procedure Decode_PCM
     (Data       : Byte_Array;
      Out_PCM    : out PCM_Buffer;
      Frames_Out : out Natural;
      Info       : out Track_Info)
   is
   begin
      Frames_Out := 0;
      case Detect_Format (Data) is
         when Fmt_WAV  => Decode_WAV (Data, Out_PCM, Frames_Out, Info);
         when Fmt_FLAC => Decode_FLAC (Data, Out_PCM, Frames_Out, Info);
         when Fmt_MP3  => Inspect_MP3 (Data, Info);
         when Fmt_OGG_Vorbis => Inspect_Ogg (Data, Info);
         when others   => Info := (Status => Unknown_Format, others => <>);
      end case;
   end Decode_PCM;

   ----------------------------------------------------------------------------
   --  Playlists (.m3u / .pls) & Icecast ICY Metadata Parsers
   ----------------------------------------------------------------------------
   procedure Parse_M3U
     (Text  : String;
      Items : out Playlist_Array;
      Count : out Natural)
   is
      Pos      : Positive := (if Text'Length > 0 then Text'First else 1);
      Pend_Tit : Text_64;
      Pend_Dur : Integer := -1;
   begin
      Count := 0;
      if Text'Length = 0 then return; end if;
      while Pos <= Text'Last and then Count < Max_Playlist_Items loop
         declare
            L_Start : constant Positive := Pos;
            L_End   : Natural := Pos;
         begin
            while L_End <= Text'Last and then Text (L_End) /= ASCII.LF loop
               L_End := L_End + 1;
            end loop;
            declare
               Line : constant String :=
                 Trim (Text (L_Start .. (if L_End > L_Start then L_End - 1 else L_Start - 1)));
            begin
               if Line'Length > 0 then
                  if Starts_With_CI (Line, "#EXTINF:") then
                     declare
                        Rest : constant String := Line (Line'First + 8 .. Line'Last);
                        Comma : Natural := 0;
                     begin
                        for I in Rest'Range loop
                           if Rest (I) = ',' then
                              Comma := I;
                              exit;
                           end if;
                        end loop;
                        if Comma > Rest'First then
                           Pend_Dur := Parse_Int (Rest (Rest'First .. Comma - 1), -1);
                           if Comma < Rest'Last then
                              Set_Text (Pend_Tit, Trim (Rest (Comma + 1 .. Rest'Last)));
                           end if;
                        end if;
                     end;
                  elsif Line (Line'First) /= '#' then
                     Count := Count + 1;
                     Set_Text (Items (Count).Location, Line);
                     if Pend_Tit.Len > 0 then
                        Items (Count).Title := Pend_Tit;
                     else
                        Set_Text (Items (Count).Title, Line);
                     end if;
                     Items (Count).Duration_Sec := Pend_Dur;
                     Pend_Tit := (others => <>);
                     Pend_Dur := -1;
                  end if;
               end if;
            end;
            Pos := L_End + 1;
         end;
      end loop;
   end Parse_M3U;

   procedure Parse_PLS
     (Text  : String;
      Items : out Playlist_Array;
      Count : out Natural)
   is
      Pos : Positive := (if Text'Length > 0 then Text'First else 1);
   begin
      Count := 0;
      if Text'Length = 0 then return; end if;
      while Pos <= Text'Last loop
         declare
            L_Start : constant Positive := Pos;
            L_End   : Natural := Pos;
         begin
            while L_End <= Text'Last and then Text (L_End) /= ASCII.LF loop
               L_End := L_End + 1;
            end loop;
            declare
               Line : constant String :=
                 Trim (Text (L_Start .. (if L_End > L_Start then L_End - 1 else L_Start - 1)));
               Eq   : Natural := 0;
            begin
               for I in Line'Range loop
                  if Line (I) = '=' then Eq := I; exit; end if;
               end loop;
               if Eq > Line'First and then Eq < Line'Last then
                  declare
                     K : constant String := Trim (Line (Line'First .. Eq - 1));
                     V : constant String := Trim (Line (Eq + 1 .. Line'Last));
                  begin
                     if Starts_With_CI (K, "File") then
                        declare
                           Idx : constant Integer := Parse_Int (K (K'First + 4 .. K'Last), 0);
                        begin
                           if Idx in 1 .. Max_Playlist_Items then
                              Set_Text (Items (Idx).Location, V);
                              if Idx > Count then Count := Idx; end if;
                           end if;
                        end;
                     elsif Starts_With_CI (K, "Title") then
                        declare
                           Idx : constant Integer := Parse_Int (K (K'First + 5 .. K'Last), 0);
                        begin
                           if Idx in 1 .. Max_Playlist_Items then
                              Set_Text (Items (Idx).Title, V);
                              if Idx > Count then Count := Idx; end if;
                           end if;
                        end;
                     elsif Starts_With_CI (K, "Length") then
                        declare
                           Idx : constant Integer := Parse_Int (K (K'First + 6 .. K'Last), 0);
                        begin
                           if Idx in 1 .. Max_Playlist_Items then
                              Items (Idx).Duration_Sec := Parse_Int (V, -1);
                           end if;
                        end;
                     end if;
                  end;
               end if;
            end;
            Pos := L_End + 1;
         end;
      end loop;
   end Parse_PLS;

   procedure Parse_ICY_Headers
     (Headers : String;
      Info    : out ICY_Header_Info)
   is
      Pos : Positive := (if Headers'Length > 0 then Headers'First else 1);
   begin
      Info := (others => <>);
      if Headers'Length = 0 then return; end if;
      while Pos <= Headers'Last loop
         declare
            L_Start : constant Positive := Pos;
            L_End   : Natural := Pos;
         begin
            while L_End <= Headers'Last and then Headers (L_End) /= ASCII.LF loop
               L_End := L_End + 1;
            end loop;
            declare
               Line : constant String :=
                 Trim (Headers (L_Start .. (if L_End > L_Start then L_End - 1 else L_Start - 1)));
               Colon : Natural := 0;
            begin
               for I in Line'Range loop
                  if Line (I) = ':' then Colon := I; exit; end if;
               end loop;
               if Colon > Line'First and then Colon < Line'Last then
                  declare
                     K : constant String := Trim (Line (Line'First .. Colon - 1));
                     V : constant String := Trim (Line (Colon + 1 .. Line'Last));
                  begin
                     if Starts_With_CI (K, "icy-name") then
                        Set_Text (Info.Station_Name, V);
                     elsif Starts_With_CI (K, "icy-genre") then
                        Set_Text (Info.Genre, V);
                     elsif Starts_With_CI (K, "content-type") then
                        Set_Text (Info.Content_Type, V);
                     elsif Starts_With_CI (K, "icy-br") then
                        Info.Bitrate_Kbps := Natural'Max (0, Parse_Int (V, 0));
                     elsif Starts_With_CI (K, "icy-metaint") then
                        Info.Meta_Int := Natural'Max (0, Parse_Int (V, 0));
                     end if;
                  end;
               end if;
            end;
            Pos := L_End + 1;
         end;
      end loop;
   end Parse_ICY_Headers;

   procedure Parse_ICY_Stream_Title
     (Payload : String;
      Artist  : out Text_64;
      Title   : out Text_64;
      Found   : out Boolean)
   is
      Key : constant String := "StreamTitle='";
   begin
      Artist := (others => <>);
      Title := (others => <>);
      Found := False;
      if Payload'Length < Key'Length + 1 then
         return;
      end if;
      for I in Payload'First .. Payload'Last - Key'Length + 1 loop
         if Starts_With_CI (Payload (I .. Payload'Last), Key) then
            declare
               V_First : constant Positive := I + Key'Length;
               V_Last  : Natural := V_First - 1;
            begin
               for J in V_First .. Payload'Last loop
                  if Payload (J) = ''' and then (J = Payload'Last or else Payload (J + 1) = ';') then
                     V_Last := J - 1;
                     exit;
                  end if;
               end loop;
               if V_Last >= V_First then
                  declare
                     Full : constant String := Trim (Payload (V_First .. V_Last));
                     Sep  : Natural := 0;
                  begin
                     Found := Full'Length > 0;
                     for K in Full'First .. Full'Last - 2 loop
                        if Full (K .. K + 2) = " - " then
                           Sep := K;
                           exit;
                        end if;
                     end loop;
                     if Sep > Full'First then
                        Set_Text (Artist, Trim (Full (Full'First .. Sep - 1)));
                        Set_Text (Title, Trim (Full (Sep + 3 .. Full'Last)));
                     else
                        Set_Text (Title, Full);
                     end if;
                  end;
               end if;
               return;
            end;
         end if;
      end loop;
   end Parse_ICY_Stream_Title;

   ----------------------------------------------------------------------------
   --  Linear Stereo Resampler, 10-Band EQ DSP & 16-Band Spectrum Analyzer
   ----------------------------------------------------------------------------
   procedure Resample_Stereo
     (Src        : PCM_Buffer;
      Src_Frames : Natural;
      Src_Rate   : Positive;
      Dst        : out PCM_Buffer;
      Dst_Rate   : Positive;
      Dst_Frames : out Natural)
   is
   begin
      Dst_Frames := 0;
      if Src_Frames = 0 or else Dst'Length < 2 then
         return;
      end if;
      if Src_Rate = Dst_Rate then
         declare
            Take : constant Natural := Natural'Min (Src_Frames, Dst'Length / 2);
         begin
            Dst (Dst'First .. Dst'First + Take * 2 - 1) :=
              Src (Src'First .. Src'First + Take * 2 - 1);
            Dst_Frames := Take;
         end;
         return;
      end if;
      declare
         Target : constant Natural :=
           Natural'Min (Dst'Length / 2,
                        Natural ((Unsigned_64 (Src_Frames) * Unsigned_64 (Dst_Rate)) / Unsigned_64 (Src_Rate)));
         Step_FP : constant Unsigned_64 :=
           (Unsigned_64 (Src_Rate) * 65_536) / Unsigned_64 (Dst_Rate);
         Pos_FP  : Unsigned_64 := 0;
      begin
         for F in 0 .. Target - 1 loop
            declare
               I0   : constant Natural := Natural'Min (Src_Frames - 1, Natural (Shift_Right (Pos_FP, 16)));
               I1   : constant Natural := Natural'Min (Src_Frames - 1, I0 + 1);
               Frac : constant Integer_32 := Integer_32 (Pos_FP and 16#FFFF#);
               L0   : constant Integer_32 := Integer_32 (Src (Src'First + I0 * 2));
               R0   : constant Integer_32 := Integer_32 (Src (Src'First + I0 * 2 + 1));
               L1   : constant Integer_32 := Integer_32 (Src (Src'First + I1 * 2));
               R1   : constant Integer_32 := Integer_32 (Src (Src'First + I1 * 2 + 1));
            begin
               Dst (Dst'First + F * 2)     := Clamp_S16 (L0 + ((L1 - L0) * Frac) / 65536);
               Dst (Dst'First + F * 2 + 1) := Clamp_S16 (R0 + ((R1 - R0) * Frac) / 65536);
            end;
            Pos_FP := Pos_FP + Step_FP;
         end loop;
         Dst_Frames := Target;
      end;
   end Resample_Stereo;

   function Preset_Name (P : EQ_Preset) return String is
     (case P is
         when Preset_Flat       => "Flat",
         when Preset_Rock       => "Rock",
         when Preset_Electronic => "Electronic",
         when Preset_Jazz       => "Jazz",
         when Preset_Classical  => "Classical",
         when Preset_Bass_Boost => "Bass Boost");

   function Preset_Bands (P : EQ_Preset) return EQ_Band_Array is
     (case P is
         when Preset_Flat       => [12, 12, 12, 12, 12, 12, 12, 12, 12, 12],
         when Preset_Rock       => [17, 15, 11,  9, 10, 14, 16, 17, 17, 17],
         when Preset_Electronic => [18, 16, 13, 10, 12, 14, 15, 16, 18, 17],
         when Preset_Jazz       => [14, 13, 12, 14, 15, 14, 13, 12, 13, 14],
         when Preset_Classical  => [12, 12, 12, 12, 12, 12, 10, 10, 10,  8],
         when Preset_Bass_Boost => [21, 19, 16, 13, 12, 12, 12, 12, 12, 12]);

   function Band_Label (B : EQ_Band_Index) return String is
     (case B is
         when 1  => "60",
         when 2  => "170",
         when 3  => "310",
         when 4  => "600",
         when 5  => "1K",
         when 6  => "3K",
         when 7  => "6K",
         when 8  => "12K",
         when 9  => "14K",
         when 10 => "16K");

   procedure Load_Preset (EQ : in out EQ_State; P : EQ_Preset) is
   begin
      EQ.Preset := P;
      EQ.Bands := Preset_Bands (P);
   end Load_Preset;

   procedure Reset_EQ (EQ : in out EQ_State) is
   begin
      EQ.Preamp := 12;
      Load_Preset (EQ, Preset_Flat);
      EQ.Mem := [others => [others => 0]];
   end Reset_EQ;

   --  Gain LUT for -12 .. +12 dB (0..24) in Q8 fixed point (256 = 0 dB unity)
   DB_Gain_Q8 : constant array (EQ_Slider_Level) of Integer_32 :=
     [ 64,  72,  81,  91, 102, 114, 128, 144, 161, 181, 203, 228,
      256, 287, 322, 362, 406, 456, 512, 575, 645, 724, 813, 912, 1024];

   procedure Process_EQ_And_Gain
     (EQ         : in out EQ_State;
      PCM        : in out PCM_Buffer;
      Frames     : Natural;
      Volume_Pct : Natural;
      Balance    : Natural)
   is
      Vol   : constant Integer_32 := Integer_32 (Natural'Min (100, Volume_Pct));
      Bal   : constant Integer_32 := Integer_32 (Natural'Min (100, Balance));
      Bal_L : constant Integer_32 := (if Bal <= 50 then 100 else (100 - Bal) * 2);
      Bal_R : constant Integer_32 := (if Bal >= 50 then 100 else Bal * 2);
      Pre   : constant Integer_32 := (if EQ.Enabled then DB_Gain_Q8 (EQ.Preamp) else 256);
      --  Fold 10 bands into 3 real-time shelving/peaking regions (Low 1..3, Mid 4..6, High 7..10)
      G_Low : constant Integer_32 :=
        (DB_Gain_Q8 (EQ.Bands (1)) + DB_Gain_Q8 (EQ.Bands (2)) + DB_Gain_Q8 (EQ.Bands (3))) / 3;
      G_Mid : constant Integer_32 :=
        (DB_Gain_Q8 (EQ.Bands (4)) + DB_Gain_Q8 (EQ.Bands (5)) + DB_Gain_Q8 (EQ.Bands (6))) / 3;
      G_Hi  : constant Integer_32 :=
        (DB_Gain_Q8 (EQ.Bands (7)) + DB_Gain_Q8 (EQ.Bands (8))
         + DB_Gain_Q8 (EQ.Bands (9)) + DB_Gain_Q8 (EQ.Bands (10))) / 4;
   begin
      for F in 0 .. Frames - 1 loop
         for Ch in 1 .. 2 loop
            declare
               Idx  : constant Natural := PCM'First + F * 2 + (Ch - 1);
               X    : constant Integer_32 := Integer_32 (PCM (Idx));
               Y    : Integer_32;
               Gain : constant Integer_32 := (Vol * (if Ch = 1 then Bal_L else Bal_R)) / 100;
            begin
               if EQ.Enabled then
                  --  1-pole low-pass (~500 Hz, alpha=1/14) & mid-pass (~3.2 kHz, alpha=1/3)
                  EQ.Mem (1, Ch) := EQ.Mem (1, Ch) + (X - EQ.Mem (1, Ch)) / 14;
                  EQ.Mem (2, Ch) := EQ.Mem (2, Ch) + (X - EQ.Mem (2, Ch)) / 3;
                  declare
                     Low  : constant Integer_32 := EQ.Mem (1, Ch);
                     Mid  : constant Integer_32 := EQ.Mem (2, Ch) - Low;
                     High : constant Integer_32 := X - EQ.Mem (2, Ch);
                  begin
                     Y := ((Low * G_Low + Mid * G_Mid + High * G_Hi) / 256);
                     Y := (Y * Pre) / 256;
                  end;
               else
                  Y := X;
               end if;
               Y := (Y * Gain) / 100;
               PCM (Idx) := Clamp_S16 (Y);
            end;
         end loop;
      end loop;
   end Process_EQ_And_Gain;

   procedure Analyze_Spectrum
     (Spec   : in out Spectrum_State;
      PCM    : PCM_Buffer;
      Frames : Natural)
   is
      Take : constant Natural := Natural'Min (Frames, 512);
      Max_L : Integer_32 := 0;
      Max_R : Integer_32 := 0;
   begin
      if Take < 16 then
         Decay_Spectrum (Spec);
         return;
      end if;
      for F in 0 .. Take - 1 loop
         declare
            AL : constant Integer_32 := abs Integer_32 (PCM (PCM'First + F * 2));
            AR : constant Integer_32 := abs Integer_32 (PCM (PCM'First + F * 2 + 1));
         begin
            if AL > Max_L then Max_L := AL; end if;
            if AR > Max_R then Max_R := AR; end if;
         end;
      end loop;
      Spec.Peak_L := Natural'Min (100, Natural ((Max_L * 100) / 32767));
      Spec.Peak_R := Natural'Min (100, Natural ((Max_R * 100) / 32767));

      --  16-band energy estimator via strided differences across octave lags
      declare
         Lags : constant array (Spec_Band_Index) of Positive :=
           [64, 48, 36, 28, 22, 17, 13, 10, 8, 6, 5, 4, 3, 2, 2, 1];
      begin
         for B in Spec_Band_Index loop
            declare
               Lag : constant Positive := Lags (B);
               Acc : Unsigned_64 := 0;
               Cnt : Natural := 0;
               Lvl : Natural;
            begin
               for F in Lag .. Take - 1 loop
                  declare
                     S0 : constant Integer_32 :=
                       (Integer_32 (PCM (PCM'First + F * 2))
                        + Integer_32 (PCM (PCM'First + F * 2 + 1))) / 2;
                     S1 : constant Integer_32 :=
                       (Integer_32 (PCM (PCM'First + (F - Lag) * 2))
                        + Integer_32 (PCM (PCM'First + (F - Lag) * 2 + 1))) / 2;
                     D  : constant Integer_32 :=
                       (if B <= 4 then abs (S0 + S1) / 2 else abs (S0 - S1));
                  begin
                     Acc := Acc + Unsigned_64 (D);
                     Cnt := Cnt + 1;
                  end;
               end loop;
               if Cnt > 0 then
                  --  Perceptual high-frequency tilt so all 16 spectrum bands dance vividly
                  declare
                     Tilt : constant Unsigned_64 := 180 + Unsigned_64 (B) * 52;
                  begin
                     Lvl := Natural'Min (100, Natural ((Acc * Tilt) / (Unsigned_64 (Cnt) * 32767)));
                  end;
               else
                  Lvl := 0;
               end if;
               --  Fast attack, smooth decay
               if Lvl >= Spec.Bars (B) then
                  Spec.Bars (B) := Lvl;
               else
                  Spec.Bars (B) := (Spec.Bars (B) * 3 + Lvl) / 4;
               end if;
               if Spec.Bars (B) >= Spec.Peaks (B) then
                  Spec.Peaks (B) := Spec.Bars (B);
               elsif Spec.Peaks (B) > 2 then
                  Spec.Peaks (B) := Spec.Peaks (B) - 2;
               else
                  Spec.Peaks (B) := 0;
               end if;
            end;
         end loop;
      end;
   end Analyze_Spectrum;

   procedure Decay_Spectrum (Spec : in out Spectrum_State) is
   begin
      Spec.Peak_L := (Spec.Peak_L * 3) / 4;
      Spec.Peak_R := (Spec.Peak_R * 3) / 4;
      for B in Spec_Band_Index loop
         Spec.Bars (B) := (Spec.Bars (B) * 3) / 4;
         if Spec.Peaks (B) > 3 then
            Spec.Peaks (B) := Spec.Peaks (B) - 3;
         else
            Spec.Peaks (B) := 0;
         end if;
      end loop;
   end Decay_Spectrum;
end CuBit.Audio_Codecs;
