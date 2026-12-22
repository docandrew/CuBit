------------------------------------------------------------------------------
--  CuBit Pure-SPARK MJPEG ITU-T T.81 Annex K Huffman Table (DHT) Injector Body
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package body UVC_MJPEG_DHT with
   SPARK_Mode => On
is
   --  Standard ITU-T T.81 (ISO/IEC 10918-1) Annex K.3 Huffman tables
   --  packed as one valid 420-byte DHT (0xFFC4) JPEG segment:
   --    * Table K.3: DC Luminance   (Tc=0, Th=0 -> 0x00, 16 counts + 12 symbols)
   --    * Table K.4: DC Chrominance (Tc=0, Th=1 -> 0x01, 16 counts + 12 symbols)
   --    * Table K.5: AC Luminance   (Tc=1, Th=0 -> 0x10, 16 counts + 162 symbols)
   --    * Table K.6: AC Chrominance (Tc=1, Th=1 -> 0x11, 16 counts + 162 symbols)
   Standard_DHT : constant Byte_Array (0 .. Standard_DHT_Bytes - 1) :=
     [
      --  Marker 0xFFC4, Length 0x01A2 (418 bytes)
      16#FF#, 16#C4#, 16#01#, 16#A2#,

      --  DC Luminance (Table K.3, class 0 / id 0)
      16#00#,
      16#00#, 16#01#, 16#05#, 16#01#, 16#01#, 16#01#, 16#01#, 16#01#,
      16#01#, 16#00#, 16#00#, 16#00#, 16#00#, 16#00#, 16#00#, 16#00#,
      16#00#, 16#01#, 16#02#, 16#03#, 16#04#, 16#05#, 16#06#, 16#07#,
      16#08#, 16#09#, 16#0A#, 16#0B#,

      --  DC Chrominance (Table K.4, class 0 / id 1)
      16#01#,
      16#00#, 16#03#, 16#01#, 16#01#, 16#01#, 16#01#, 16#01#, 16#01#,
      16#01#, 16#01#, 16#01#, 16#00#, 16#00#, 16#00#, 16#00#, 16#00#,
      16#00#, 16#01#, 16#02#, 16#03#, 16#04#, 16#05#, 16#06#, 16#07#,
      16#08#, 16#09#, 16#0A#, 16#0B#,

      --  AC Luminance (Table K.5, class 1 / id 0)
      16#10#,
      16#00#, 16#02#, 16#01#, 16#03#, 16#03#, 16#02#, 16#04#, 16#03#,
      16#05#, 16#05#, 16#04#, 16#04#, 16#00#, 16#00#, 16#01#, 16#7D#,
      16#01#, 16#02#, 16#03#, 16#00#, 16#04#, 16#11#, 16#05#, 16#12#,
      16#21#, 16#31#, 16#41#, 16#06#, 16#13#, 16#51#, 16#61#, 16#07#,
      16#22#, 16#71#, 16#14#, 16#32#, 16#81#, 16#91#, 16#A1#, 16#08#,
      16#23#, 16#42#, 16#B1#, 16#C1#, 16#15#, 16#52#, 16#D1#, 16#F0#,
      16#24#, 16#33#, 16#62#, 16#72#, 16#82#, 16#09#, 16#0A#, 16#16#,
      16#17#, 16#18#, 16#19#, 16#1A#, 16#25#, 16#26#, 16#27#, 16#28#,
      16#29#, 16#2A#, 16#34#, 16#35#, 16#36#, 16#37#, 16#38#, 16#39#,
      16#3A#, 16#43#, 16#44#, 16#45#, 16#46#, 16#47#, 16#48#, 16#49#,
      16#4A#, 16#53#, 16#54#, 16#55#, 16#56#, 16#57#, 16#58#, 16#59#,
      16#5A#, 16#63#, 16#64#, 16#65#, 16#66#, 16#67#, 16#68#, 16#69#,
      16#6A#, 16#73#, 16#74#, 16#75#, 16#76#, 16#77#, 16#78#, 16#79#,
      16#7A#, 16#83#, 16#84#, 16#85#, 16#86#, 16#87#, 16#88#, 16#89#,
      16#8A#, 16#92#, 16#93#, 16#94#, 16#95#, 16#96#, 16#97#, 16#98#,
      16#99#, 16#9A#, 16#A2#, 16#A3#, 16#A4#, 16#A5#, 16#A6#, 16#A7#,
      16#A8#, 16#A9#, 16#AA#, 16#B2#, 16#B3#, 16#B4#, 16#B5#, 16#B6#,
      16#B7#, 16#B8#, 16#B9#, 16#BA#, 16#C2#, 16#C3#, 16#C4#, 16#C5#,
      16#C6#, 16#C7#, 16#C8#, 16#C9#, 16#CA#, 16#D2#, 16#D3#, 16#D4#,
      16#D5#, 16#D6#, 16#D7#, 16#D8#, 16#D9#, 16#DA#, 16#E1#, 16#E2#,
      16#E3#, 16#E4#, 16#E5#, 16#E6#, 16#E7#, 16#E8#, 16#E9#, 16#EA#,
      16#F1#, 16#F2#, 16#F3#, 16#F4#, 16#F5#, 16#F6#, 16#F7#, 16#F8#,
      16#F9#, 16#FA#,

      --  AC Chrominance (Table K.6, class 1 / id 1)
      16#11#,
      16#00#, 16#02#, 16#01#, 16#02#, 16#04#, 16#04#, 16#03#, 16#04#,
      16#07#, 16#05#, 16#04#, 16#04#, 16#00#, 16#01#, 16#02#, 16#77#,
      16#00#, 16#01#, 16#02#, 16#03#, 16#11#, 16#04#, 16#05#, 16#21#,
      16#31#, 16#06#, 16#12#, 16#41#, 16#51#, 16#07#, 16#61#, 16#71#,
      16#13#, 16#22#, 16#32#, 16#81#, 16#08#, 16#14#, 16#42#, 16#91#,
      16#A1#, 16#B1#, 16#C1#, 16#09#, 16#23#, 16#33#, 16#52#, 16#F0#,
      16#15#, 16#62#, 16#72#, 16#D1#, 16#0A#, 16#16#, 16#24#, 16#34#,
      16#E1#, 16#25#, 16#F1#, 16#17#, 16#18#, 16#19#, 16#1A#, 16#26#,
      16#27#, 16#28#, 16#29#, 16#2A#, 16#35#, 16#36#, 16#37#, 16#38#,
      16#39#, 16#3A#, 16#43#, 16#44#, 16#45#, 16#46#, 16#47#, 16#48#,
      16#49#, 16#4A#, 16#53#, 16#54#, 16#55#, 16#56#, 16#57#, 16#58#,
      16#59#, 16#5A#, 16#63#, 16#64#, 16#65#, 16#66#, 16#67#, 16#68#,
      16#69#, 16#6A#, 16#73#, 16#74#, 16#75#, 16#76#, 16#77#, 16#78#,
      16#79#, 16#7A#, 16#82#, 16#83#, 16#84#, 16#85#, 16#86#, 16#87#,
      16#88#, 16#89#, 16#8A#, 16#92#, 16#93#, 16#94#, 16#95#, 16#96#,
      16#97#, 16#98#, 16#99#, 16#9A#, 16#A2#, 16#A3#, 16#A4#, 16#A5#,
      16#A6#, 16#A7#, 16#A8#, 16#A9#, 16#AA#, 16#B2#, 16#B3#, 16#B4#,
      16#B5#, 16#B6#, 16#B7#, 16#B8#, 16#B9#, 16#BA#, 16#C2#, 16#C3#,
      16#C4#, 16#C5#, 16#C6#, 16#C7#, 16#C8#, 16#C9#, 16#CA#, 16#D2#,
      16#D3#, 16#D4#, 16#D5#, 16#D6#, 16#D7#, 16#D8#, 16#D9#, 16#DA#,
      16#E2#, 16#E3#, 16#E4#, 16#E5#, 16#E6#, 16#E7#, 16#E8#, 16#E9#,
      16#EA#, 16#F2#, 16#F3#, 16#F4#, 16#F5#, 16#F6#, 16#F7#, 16#F8#,
      16#F9#, 16#FA#];

   procedure Inspect_MJPEG
     (Data       : Byte_Array;
      Length     : Natural;
      Has_DHT    : out Boolean;
      SOS_Offset : out Natural;
      Valid      : out Boolean)
   is
      Pos      : Natural := 2;
      Seen_DHT : Boolean := False;
   begin
      Has_DHT := False;
      SOS_Offset := 0;
      Valid := False;

      if Length < 4 then
         return;
      end if;
      if Data (0) /= 16#FF# or else Data (1) /= 16#D8# then
         return;
      end if;

      while Pos < Length loop
         pragma Loop_Invariant (Pos >= 2 and then Pos <= Length);
         pragma Loop_Variant (Increases => Pos);

         --  Every JPEG marker starts with 0xFF.
         if Data (Pos) /= 16#FF# then
            return;
         end if;

         --  Skip optional 0xFF fill bytes before marker code (ITU-T T.81 B.1.1.2).
         declare
            Mark_Start : constant Natural := Pos;
            Marker     : Unsigned_8 := 16#FF#;
         begin
            while Pos < Length and then Data (Pos) = 16#FF# loop
               pragma Loop_Invariant (Pos >= Mark_Start and then Pos <= Length);
               pragma Loop_Variant (Increases => Pos);
               Pos := Pos + 1;
            end loop;

            if Pos >= Length then
               return;
            end if;

            Marker := Data (Pos);
            Pos := Pos + 1;

            if Marker = 16#DA# then
               --  Found SOS (Start of Scan): report exact start of 0xFF 0xDA marker.
               if Mark_Start >= 2 and then Mark_Start <= Length - 2 then
                  Has_DHT := Seen_DHT;
                  SOS_Offset := Mark_Start;
                  Valid := True;
               end if;
               return;
            elsif Marker = 16#D9# then
               --  EOI before SOS: no scan data present.
               return;
            elsif Marker = 16#00# or else Marker = 16#01#
              or else Marker in 16#D0# .. 16#D8#
            then
               --  Standalone / restart / TEM marker with no length field.
               null;
            else
               if Marker = 16#C4# then
                  Seen_DHT := True;
               end if;
               if Length - Pos < 2 then
                  return;
               end if;
               declare
                  Seg_Len : constant Natural :=
                    Natural (Data (Pos)) * 256 + Natural (Data (Pos + 1));
               begin
                  if Seg_Len < 2 or else Seg_Len > Length - Pos then
                     return;
                  end if;
                  Pos := Pos + Seg_Len;
               end;
            end if;
         end;
      end loop;
   end Inspect_MJPEG;

   procedure Copy_Slice
     (Src     : Byte_Array;
      Src_Pos : Natural;
      Dst     : in out Byte_Array;
      Dst_Pos : Natural;
      Count   : Natural)
   with Pre =>
     Src'First = 0
     and then Dst'First = 0
     and then Src_Pos <= Src'Length
     and then Count <= Src'Length - Src_Pos
     and then Dst_Pos <= Dst'Length
     and then Count <= Dst'Length - Dst_Pos
   is
   begin
      if Count = 0 then
         return;
      end if;
      for I in 0 .. Count - 1 loop
         Dst (Dst_Pos + I) := Src (Src_Pos + I);
      end loop;
   end Copy_Slice;

   procedure Normalize_MJPEG
     (Src      : Byte_Array;
      Src_Len  : Natural;
      Dst      : out Byte_Array;
      Dst_Len  : out Natural;
      Injected : out Boolean;
      OK       : out Boolean)
   is
      Has_DHT : Boolean;
      SOS_Off : Natural;
      Valid   : Boolean;
   begin
      Dst := [others => 0];
      Dst_Len := 0;
      Injected := False;
      OK := False;

      Inspect_MJPEG (Src, Src_Len, Has_DHT, SOS_Off, Valid);
      if not Valid then
         return;
      end if;

      if Has_DHT then
         if Src_Len > Dst'Length then
            return;
         end if;
         Copy_Slice (Src, 0, Dst, 0, Src_Len);
         Dst_Len := Src_Len;
         Injected := False;
         OK := True;
      else
         if Dst'Length < Standard_DHT_Bytes
           or else Src_Len > Dst'Length - Standard_DHT_Bytes
         then
            return;
         end if;
         --  1. Copy header segments before SOS (0 .. SOS_Off - 1)
         Copy_Slice (Src, 0, Dst, 0, SOS_Off);
         --  2. Inject 420-byte standard ITU-T T.81 Annex K DHT segment
         Copy_Slice (Standard_DHT, 0, Dst, SOS_Off, Standard_DHT_Bytes);
         --  3. Copy SOS marker and entropy-coded scan + EOI (SOS_Off .. Src_Len - 1)
         Copy_Slice (Src, SOS_Off, Dst, SOS_Off + Standard_DHT_Bytes, Src_Len - SOS_Off);
         Dst_Len := Src_Len + Standard_DHT_Bytes;
         Injected := True;
         OK := True;
      end if;
   end Normalize_MJPEG;

end UVC_MJPEG_DHT;
