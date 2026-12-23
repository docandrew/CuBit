------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Bounded PNG decoder (reusing SPARK-proved Inflate_Streams) & lossless RGBA
--  PNG encoder with IEEE CRC-32 and Adler-32.
--  Supports Color Types 0 (Gray), 2 (RGB), 3 (Indexed + tRNS), 4 (Gray+Alpha),
--  6 (RGBA), 1/2/4/8/16-bit depth, and all 5 PNG scanline filters.
------------------------------------------------------------------------------
pragma Ada_2022;
with Inflate_Streams;

package body CuBit.Image.PNG is
   use type Inflate_Streams.Progress, Inflate_Streams.Byte_Count;

   type Inflater_Access is access Inflate_Streams.Inflater;
   Shared_Inf : Inflater_Access := null;

   --  Reusable scanline scratch buffers (heap-allocated once, zero stack bloat)
   Max_Row_Bytes : constant Positive := Max_Side * 8 + 4;
   type Row_Buf is array (0 .. Max_Row_Bytes - 1) of Unsigned_8;
   type Row_Buf_Access is access Row_Buf;
   Prev_Row : Row_Buf_Access := null;
   Curr_Row : Row_Buf_Access := null;

   Chunk_Out_Cap : constant Positive := 16_384;
   type Inflate_Buf_Access is access Inflate_Streams.Byte_Array (1 .. Chunk_Out_Cap);
   Inf_Out : Inflate_Buf_Access := null;

   --  IEEE 802.3 CRC-32 lookup table (polynomial 0xEDB88320)
   type CRC_Table_Type is array (Unsigned_8) of Unsigned_32;
   CRC_Table : CRC_Table_Type := [others => 0];
   CRC_Ready : Boolean := False;

   procedure Init_CRC is
   begin
      if CRC_Ready then
         return;
      end if;
      for N in Unsigned_8 loop
         declare
            C : Unsigned_32 := Unsigned_32 (N);
         begin
            for K in 1 .. 8 loop
               if (C and 1) /= 0 then
                  C := 16#EDB8_8320# xor Shift_Right (C, 1);
               else
                  C := Shift_Right (C, 1);
               end if;
            end loop;
            CRC_Table (N) := C;
         end;
      end loop;
      CRC_Ready := True;
   end Init_CRC;

   function Update_CRC (C : Unsigned_32; B : Unsigned_8) return Unsigned_32 is
     (CRC_Table (Unsigned_8 ((C xor Unsigned_32 (B)) and 16#FF#)) xor Shift_Right (C, 8));

   function Read_BE32 (Data : Byte_Array; Pos : Positive) return Unsigned_32 is
     (Shift_Left (Unsigned_32 (Data (Pos)), 24)
      or Shift_Left (Unsigned_32 (Data (Pos + 1)), 16)
      or Shift_Left (Unsigned_32 (Data (Pos + 2)), 8)
      or Unsigned_32 (Data (Pos + 3)));

   function Paeth (A, B, C : Unsigned_8) return Unsigned_8 is
      IA : constant Integer := Integer (A);
      IB : constant Integer := Integer (B);
      IC : constant Integer := Integer (C);
      P  : constant Integer := IA + IB - IC;
      PA : constant Integer := abs (P - IA);
      PB : constant Integer := abs (P - IB);
      PC : constant Integer := abs (P - IC);
   begin
      if PA <= PB and then PA <= PC then
         return A;
      elsif PB <= PC then
         return B;
      else
         return C;
      end if;
   end Paeth;

   procedure Inspect (Data : Byte_Array; Info : out Image_Info) is
      F : constant Positive := Data'First;
   begin
      Info := (Format => Fmt_PNG, others => <>);
      if Data'Length < 33 then
         Info.Status := Truncated;
         return;
      end if;
      if Data (F) /= 16#89# or else Data (F + 1) /= 16#50#
        or else Data (F + 2) /= 16#4E# or else Data (F + 3) /= 16#47#
        or else Data (F + 4) /= 16#0D# or else Data (F + 5) /= 16#0A#
        or else Data (F + 6) /= 16#1A# or else Data (F + 7) /= 16#0A#
      then
         Info.Status := Unknown_Format;
         return;
      end if;
      --  First chunk must be IHDR (length 13)
      if Read_BE32 (Data, F + 8) /= 13
        or else Data (F + 12) /= Character'Pos ('I')
        or else Data (F + 13) /= Character'Pos ('H')
        or else Data (F + 14) /= Character'Pos ('D')
        or else Data (F + 15) /= Character'Pos ('R')
      then
         Info.Status := Corrupt_Data;
         return;
      end if;
      declare
         W     : constant Unsigned_32 := Read_BE32 (Data, F + 16);
         H     : constant Unsigned_32 := Read_BE32 (Data, F + 20);
         Depth : constant Unsigned_8  := Data (F + 24);
         CType : constant Unsigned_8  := Data (F + 25);
         Comp  : constant Unsigned_8  := Data (F + 26);
         Filt  : constant Unsigned_8  := Data (F + 27);
         Inter : constant Unsigned_8  := Data (F + 28);
      begin
         if W = 0 or else H = 0 or else Comp /= 0 or else Filt /= 0 then
            Info.Status := Corrupt_Data;
            return;
         end if;
         if W > Unsigned_32 (Max_Side) or else H > Unsigned_32 (Max_Side)
           or else Unsigned_64 (W) * Unsigned_64 (H) > Unsigned_64 (Max_Pixels)
         then
            Info.Status := Too_Large;
            return;
         end if;
         if Inter /= 0 then
            Info.Status := Unsupported_Feature;
            return;
         end if;
         case CType is
            when 0 =>
               if Depth not in 1 | 2 | 4 | 8 | 16 then
                  Info.Status := Corrupt_Data; return;
               end if;
               Info.Has_Alpha := False;
               Info.Bits_Per_Pixel := Natural (Depth);
            when 2 =>
               if Depth not in 8 | 16 then
                  Info.Status := Corrupt_Data; return;
               end if;
               Info.Has_Alpha := False;
               Info.Bits_Per_Pixel := Natural (Depth) * 3;
            when 3 =>
               if Depth not in 1 | 2 | 4 | 8 then
                  Info.Status := Corrupt_Data; return;
               end if;
               Info.Has_Alpha := False;
               Info.Bits_Per_Pixel := Natural (Depth);
            when 4 =>
               if Depth not in 8 | 16 then
                  Info.Status := Corrupt_Data; return;
               end if;
               Info.Has_Alpha := True;
               Info.Bits_Per_Pixel := Natural (Depth) * 2;
            when 6 =>
               if Depth not in 8 | 16 then
                  Info.Status := Corrupt_Data; return;
               end if;
               Info.Has_Alpha := True;
               Info.Bits_Per_Pixel := Natural (Depth) * 4;
            when others =>
               Info.Status := Corrupt_Data;
               return;
         end case;
         Info.Width := Natural (W);
         Info.Height := Natural (H);
         Info.Status := OK;
      end;
   end Inspect;

   procedure Decode
     (Data   : Byte_Array;
      Pixels : in out Pixel_Buffer;
      Info   : out Image_Info)
   is
      F     : constant Positive := Data'First;
      W, H  : Natural;
      Depth : Unsigned_8;
      CType : Unsigned_8;
      Bpp   : Positive;       --  bytes per pixel for filter step (>= 1)
      Row_Stride : Positive;  --  bytes per filtered scanline (excluding filter byte)

      type Palette_Array is array (0 .. 255) of Unsigned_32;
      Palette       : Palette_Array := [others => 16#FF00_0000#];
      Palette_Count : Natural := 0;

      Row_Y         : Natural := 0;
      Row_Pos       : Natural := 0; -- 0 = expecting filter byte, 1..Row_Stride = payload
      Cur_Filter    : Unsigned_8 := 0;
      Saw_IEND      : Boolean := False;
      Saw_IDAT      : Boolean := False;
      Filter_Err    : Boolean := False;

      procedure Emit_Row (Y : Natural) is
         PF : constant Natural := Pixels'First + Y * W;
         --  Unfilter Curr_Row (0 .. Row_Stride - 1) in-place using Prev_Row
      begin
         for I in 0 .. Row_Stride - 1 loop
            declare
               Raw : constant Unsigned_8 := Curr_Row (I);
               A   : constant Unsigned_8 := (if I >= Bpp then Curr_Row (I - Bpp) else 0);
               B   : constant Unsigned_8 := (if Y > 0 then Prev_Row (I) else 0);
               C   : constant Unsigned_8 := (if Y > 0 and then I >= Bpp then Prev_Row (I - Bpp) else 0);
               V   : Unsigned_8;
            begin
               case Cur_Filter is
                  when 0 => V := Raw;
                  when 1 => V := Raw + A;
                  when 2 => V := Raw + B;
                  when 3 => V := Raw + Unsigned_8 ((Natural (A) + Natural (B)) / 2);
                  when 4 => V := Raw + Paeth (A, B, C);
                  when others =>
                     Filter_Err := True;
                     return;
               end case;
               Curr_Row (I) := V;
            end;
         end loop;

         --  Convert scanline to 0xAARRGGBB
         case CType is
            when 6 => -- RGBA (8 or 16 bit)
               if Depth = 8 then
                  for X in 0 .. W - 1 loop
                     declare
                        O : constant Natural := X * 4;
                     begin
                        Pixels (PF + X) :=
                          Shift_Left (Unsigned_32 (Curr_Row (O + 3)), 24)
                          or Shift_Left (Unsigned_32 (Curr_Row (O)), 16)
                          or Shift_Left (Unsigned_32 (Curr_Row (O + 1)), 8)
                          or Unsigned_32 (Curr_Row (O + 2));
                     end;
                  end loop;
               else
                  for X in 0 .. W - 1 loop
                     declare
                        O : constant Natural := X * 8;
                     begin
                        Pixels (PF + X) :=
                          Shift_Left (Unsigned_32 (Curr_Row (O + 6)), 24)
                          or Shift_Left (Unsigned_32 (Curr_Row (O)), 16)
                          or Shift_Left (Unsigned_32 (Curr_Row (O + 2)), 8)
                          or Unsigned_32 (Curr_Row (O + 4));
                     end;
                  end loop;
               end if;

            when 2 => -- RGB (8 or 16 bit)
               if Depth = 8 then
                  for X in 0 .. W - 1 loop
                     declare
                        O : constant Natural := X * 3;
                     begin
                        Pixels (PF + X) :=
                          16#FF00_0000#
                          or Shift_Left (Unsigned_32 (Curr_Row (O)), 16)
                          or Shift_Left (Unsigned_32 (Curr_Row (O + 1)), 8)
                          or Unsigned_32 (Curr_Row (O + 2));
                     end;
                  end loop;
               else
                  for X in 0 .. W - 1 loop
                     declare
                        O : constant Natural := X * 6;
                     begin
                        Pixels (PF + X) :=
                          16#FF00_0000#
                          or Shift_Left (Unsigned_32 (Curr_Row (O)), 16)
                          or Shift_Left (Unsigned_32 (Curr_Row (O + 2)), 8)
                          or Unsigned_32 (Curr_Row (O + 4));
                     end;
                  end loop;
               end if;

            when 0 => -- Grayscale (1/2/4/8/16 bit)
               if Depth = 8 then
                  for X in 0 .. W - 1 loop
                     declare
                        G : constant Unsigned_32 := Unsigned_32 (Curr_Row (X));
                     begin
                        Pixels (PF + X) :=
                          16#FF00_0000# or Shift_Left (G, 16) or Shift_Left (G, 8) or G;
                     end;
                  end loop;
               elsif Depth = 16 then
                  for X in 0 .. W - 1 loop
                     declare
                        G : constant Unsigned_32 := Unsigned_32 (Curr_Row (X * 2));
                     begin
                        Pixels (PF + X) :=
                          16#FF00_0000# or Shift_Left (G, 16) or Shift_Left (G, 8) or G;
                     end;
                  end loop;
               else
                  declare
                     Mask  : constant Unsigned_8 := Shift_Left (1, Natural (Depth)) - 1;
                     Scale : constant Unsigned_32 := 255 / Unsigned_32 (Mask);
                     PPB   : constant Positive := 8 / Positive (Depth);
                  begin
                     for X in 0 .. W - 1 loop
                        declare
                           Byte_V : constant Unsigned_8 := Curr_Row (X / PPB);
                           Shift  : constant Natural :=
                             8 - Natural (Depth) * ((X mod PPB) + 1);
                           G : constant Unsigned_32 :=
                             Unsigned_32 (Shift_Right (Byte_V, Shift) and Mask) * Scale;
                        begin
                           Pixels (PF + X) :=
                             16#FF00_0000# or Shift_Left (G, 16) or Shift_Left (G, 8) or G;
                        end;
                     end loop;
                  end;
               end if;

            when 4 => -- Grayscale + Alpha
               declare
                  Step : constant Positive := (if Depth = 16 then 4 else 2);
                  AOff : constant Positive := (if Depth = 16 then 2 else 1);
               begin
                  for X in 0 .. W - 1 loop
                     declare
                        G : constant Unsigned_32 := Unsigned_32 (Curr_Row (X * Step));
                        A : constant Unsigned_32 := Unsigned_32 (Curr_Row (X * Step + AOff));
                     begin
                        Pixels (PF + X) :=
                          Shift_Left (A, 24) or Shift_Left (G, 16) or Shift_Left (G, 8) or G;
                     end;
                  end loop;
               end;

            when 3 => -- Indexed palette
               declare
                  Mask : constant Unsigned_8 := Shift_Left (1, Natural (Depth)) - 1;
                  PPB  : constant Positive := 8 / Positive (Depth);
               begin
                  for X in 0 .. W - 1 loop
                     declare
                        Idx : constant Natural :=
                          (if Depth = 8 then Natural (Curr_Row (X))
                           else Natural (Shift_Right
                             (Curr_Row (X / PPB),
                              8 - Natural (Depth) * ((X mod PPB) + 1)) and Mask));
                     begin
                        Pixels (PF + X) :=
                          (if Idx < Palette_Count then Palette (Idx) else 16#FF00_0000#);
                     end;
                  end loop;
               end;

            when others =>
               null;
         end case;

         Prev_Row (0 .. Row_Stride - 1) := Curr_Row (0 .. Row_Stride - 1);
      end Emit_Row;

      procedure Consume_Inflated (Buf : Inflate_Streams.Byte_Array; Count : Natural) is
      begin
         for I in 1 .. Count loop
            exit when Row_Y >= H or else Filter_Err;
            if Row_Pos = 0 then
               Cur_Filter := Buf (I);
               Row_Pos := 1;
            else
               Curr_Row (Row_Pos - 1) := Buf (I);
               Row_Pos := Row_Pos + 1;
               if Row_Pos > Row_Stride then
                  Emit_Row (Row_Y);
                  Row_Y := Row_Y + 1;
                  Row_Pos := 0;
               end if;
            end if;
         end loop;
      end Consume_Inflated;
   begin
      Inspect (Data, Info);
      if Info.Status /= OK then
         return;
      end if;
      W := Info.Width;
      H := Info.Height;
      if Pixels'Length < W * H then
         Info.Status := Buffer_Too_Small;
         return;
      end if;

      Depth := Data (F + 24);
      CType := Data (F + 25);
      declare
         Samples : constant Positive :=
           (case CType is
               when 0 | 3 => 1,
               when 2     => 3,
               when 4     => 2,
               when others => 4);
         Bits_Per_Px : constant Positive := Samples * Positive (Depth);
      begin
         Bpp := Positive'Max (1, (Bits_Per_Px + 7) / 8);
         Row_Stride := (W * Bits_Per_Px + 7) / 8;
      end;

      if Shared_Inf = null then
         Shared_Inf := new Inflate_Streams.Inflater;
      end if;
      if Prev_Row = null then
         Prev_Row := new Row_Buf;
      end if;
      if Curr_Row = null then
         Curr_Row := new Row_Buf;
      end if;
      if Inf_Out = null then
         Inf_Out := new Inflate_Streams.Byte_Array (1 .. Chunk_Out_Cap);
      end if;

      declare
         Total_Raw : constant Inflate_Streams.Byte_Count :=
           Inflate_Streams.Byte_Count (H) * Inflate_Streams.Byte_Count (Row_Stride + 1);
         Pos : Positive := F + 8;
         Res : Inflate_Streams.Progress := Inflate_Streams.Need_Input;
      begin
         Inflate_Streams.Start (Shared_Inf.all, Inflate_Streams.Zlib_Stream, Total_Raw);

         while Pos + 11 <= Data'Last and then not Saw_IEND loop
            declare
               CLen  : constant Unsigned_32 := Read_BE32 (Data, Pos);
               CT0   : constant Unsigned_8 := Data (Pos + 4);
               CT1   : constant Unsigned_8 := Data (Pos + 5);
               CT2   : constant Unsigned_8 := Data (Pos + 6);
               CT3   : constant Unsigned_8 := Data (Pos + 7);
               DPos  : constant Positive := Pos + 8;
               Next_P : Unsigned_64;
            begin
               if CLen > 16#4000_0000# then
                  Info.Status := Corrupt_Data;
                  return;
               end if;
               Next_P := Unsigned_64 (DPos) + Unsigned_64 (CLen) + 4;
               if Next_P > Unsigned_64 (Data'Last) + 1 then
                  Info.Status := Truncated;
                  return;
               end if;

               if CT0 = Character'Pos ('P') and then CT1 = Character'Pos ('L')
                 and then CT2 = Character'Pos ('T') and then CT3 = Character'Pos ('E')
               then
                  if (CLen mod 3) /= 0 or else CLen > 768 then
                     Info.Status := Corrupt_Data;
                     return;
                  end if;
                  Palette_Count := Natural (CLen / 3);
                  for I in 0 .. Palette_Count - 1 loop
                     declare
                        O : constant Positive := DPos + I * 3;
                     begin
                        Palette (I) :=
                          16#FF00_0000#
                          or Shift_Left (Unsigned_32 (Data (O)), 16)
                          or Shift_Left (Unsigned_32 (Data (O + 1)), 8)
                          or Unsigned_32 (Data (O + 2));
                     end;
                  end loop;

               elsif CT0 = Character'Pos ('t') and then CT1 = Character'Pos ('R')
                 and then CT2 = Character'Pos ('N') and then CT3 = Character'Pos ('S')
               then
                  if CType = 3 then
                     Info.Has_Alpha := True;
                     for I in 0 .. Natural'Min (255, Natural (CLen) - 1) loop
                        Palette (I) :=
                          (Palette (I) and 16#00FF_FFFF#)
                          or Shift_Left (Unsigned_32 (Data (DPos + I)), 24);
                     end loop;
                  end if;

               elsif CT0 = Character'Pos ('I') and then CT1 = Character'Pos ('D')
                 and then CT2 = Character'Pos ('A') and then CT3 = Character'Pos ('T')
               then
                  Saw_IDAT := True;
                  if CLen > 0 then
                     declare
                        In_Buf : Inflate_Streams.Byte_Array (1 .. Natural (CLen))
                          with Import, Address => Data (DPos)'Address;
                        In_Next  : Positive := 1;
                        Out_Next : Positive := 1;
                     begin
                        loop
                           Out_Next := 1;
                           Inflate_Streams.Inflate
                             (Shared_Inf.all, In_Buf, In_Next, Inf_Out.all, Out_Next, Res);
                           if Out_Next > 1 then
                              Consume_Inflated (Inf_Out.all, Out_Next - 1);
                           end if;
                           if Filter_Err or else Res = Inflate_Streams.Refused then
                              Info.Status := Corrupt_Data;
                              return;
                           end if;
                           exit when Res = Inflate_Streams.Finished
                             or else (Res = Inflate_Streams.Need_Input and then In_Next > In_Buf'Last);
                        end loop;
                     end;
                  end if;

               elsif CT0 = Character'Pos ('I') and then CT1 = Character'Pos ('E')
                 and then CT2 = Character'Pos ('N') and then CT3 = Character'Pos ('D')
               then
                  Saw_IEND := True;
               end if;

               exit when Next_P > Unsigned_64 (Data'Last);
               Pos := Positive (Next_P);
            end;
         end loop;

         if not Saw_IDAT then
            Info.Status := Corrupt_Data;
            return;
         end if;
         Inflate_Streams.Finish (Shared_Inf.all, Res);
         if Res /= Inflate_Streams.Finished or else Row_Y < H then
            Info.Status := (if Row_Y < H then Truncated else Corrupt_Data);
            return;
         end if;
         Info.Status := OK;
      end;
   end Decode;

   ----------------------------------------------------------------------------
   --  Fast Lossless RGBA PNG Encoder (Valid RFC 1950 Zlib Stored Deflate Blocks)
   ----------------------------------------------------------------------------
   function Max_Encoded_Bytes (W, H : Positive) return Positive is
      Row_Raw_Len : constant Unsigned_64 := 1 + Unsigned_64 (W) * 4;
      Total_Raw   : constant Unsigned_64 := Unsigned_64 (H) * Row_Raw_Len;
      Max_Blk     : constant Unsigned_64 := 65_535;
      Num_Blocks  : constant Unsigned_64 := (Total_Raw + Max_Blk - 1) / Max_Blk;
      IDAT_Len    : constant Unsigned_64 := 2 + Total_Raw + Num_Blocks * 5 + 4;
      Total       : constant Unsigned_64 := IDAT_Len + 64;
   begin
      if Total > Unsigned_64 (Positive'Last) then
         return Positive'Last;
      end if;
      return Positive (Total);
   end Max_Encoded_Bytes;

   procedure Encode
     (Pixels  : Pixel_Buffer;
      W, H    : Positive;
      Out_Buf : out Byte_Array;
      Out_Len : out Natural;
      Status  : out Decode_Status)
   is
      Pos      : Natural := Out_Buf'First;
      Overflow : Boolean := False;

      procedure Put_Byte (B : Unsigned_8) is
      begin
         if Pos <= Out_Buf'Last then
            Out_Buf (Pos) := B;
            Pos := Pos + 1;
         else
            Overflow := True;
         end if;
      end Put_Byte;

      procedure Put_BE32 (V : Unsigned_32) is
      begin
         Put_Byte (Unsigned_8 (Shift_Right (V, 24) and 16#FF#));
         Put_Byte (Unsigned_8 (Shift_Right (V, 16) and 16#FF#));
         Put_Byte (Unsigned_8 (Shift_Right (V, 8) and 16#FF#));
         Put_Byte (Unsigned_8 (V and 16#FF#));
      end Put_BE32;

      procedure Put_LE16 (V : Unsigned_16) is
      begin
         Put_Byte (Unsigned_8 (V and 16#FF#));
         Put_Byte (Unsigned_8 (Shift_Right (V, 8) and 16#FF#));
      end Put_LE16;

      procedure Write_Chunk_CRC (Start_Pos : Positive) is
         CRC : Unsigned_32 := 16#FFFF_FFFF#;
      begin
         if not Overflow and then Pos > Start_Pos then
            for I in Start_Pos .. Pos - 1 loop
               CRC := Update_CRC (CRC, Out_Buf (I));
            end loop;
         end if;
         Put_BE32 (CRC xor 16#FFFF_FFFF#);
      end Write_Chunk_CRC;

      Row_Raw_Len : constant Positive := 1 + W * 4;
      Total_Raw   : constant Unsigned_64 := Unsigned_64 (H) * Unsigned_64 (Row_Raw_Len);
      Max_Blk     : constant Positive := 65_535;
      Num_Blocks  : constant Positive := Positive ((Total_Raw + Unsigned_64 (Max_Blk) - 1) / Unsigned_64 (Max_Blk));
      IDAT_Len    : constant Unsigned_64 := 2 + Total_Raw + Unsigned_64 (Num_Blocks) * 5 + 4;
      Adler_S1    : Unsigned_32 := 1;
      Adler_S2    : Unsigned_32 := 0;
   begin
      Init_CRC;
      Out_Len := 0;
      if Pixels'Length < W * H then
         Status := Buffer_Too_Small;
         return;
      end if;
      if IDAT_Len + 64 > Unsigned_64 (Out_Buf'Length) then
         Status := Buffer_Too_Small;
         return;
      end if;

      --  1. PNG 8-byte signature
      Put_Byte (16#89#); Put_Byte (16#50#); Put_Byte (16#4E#); Put_Byte (16#47#);
      Put_Byte (16#0D#); Put_Byte (16#0A#); Put_Byte (16#1A#); Put_Byte (16#0A#);

      --  2. IHDR chunk (13 bytes, 8-bit RGBA)
      Put_BE32 (13);
      declare
         CStart : constant Positive := Pos;
      begin
         Put_Byte (Character'Pos ('I')); Put_Byte (Character'Pos ('H'));
         Put_Byte (Character'Pos ('D')); Put_Byte (Character'Pos ('R'));
         Put_BE32 (Unsigned_32 (W));
         Put_BE32 (Unsigned_32 (H));
         Put_Byte (8);  --  bit depth
         Put_Byte (6);  --  RGBA
         Put_Byte (0);  --  deflate
         Put_Byte (0);  --  adaptive filter
         Put_Byte (0);  --  non-interlaced
         Write_Chunk_CRC (CStart);
      end;

      --  3. IDAT chunk (zlib header + stored deflate blocks + Adler-32)
      Put_BE32 (Unsigned_32 (IDAT_Len));
      declare
         CStart : constant Positive := Pos;
         Rem_Bytes : Unsigned_64 := Total_Raw;
         Blk_Left  : Natural := 0;

         procedure Emit_Raw_Byte (B : Unsigned_8) is
         begin
            if Blk_Left = 0 then
               declare
                  Take : constant Unsigned_16 :=
                    Unsigned_16 (Unsigned_64'Min (Unsigned_64 (Max_Blk), Rem_Bytes));
                  Is_Last : constant Unsigned_8 :=
                    (if Unsigned_64 (Take) = Rem_Bytes then 1 else 0);
               begin
                  Put_Byte (Is_Last); -- BFINAL + BTYPE=00 (stored)
                  Put_LE16 (Take);
                  Put_LE16 (not Take);
                  Blk_Left := Natural (Take);
               end;
            end if;
            Put_Byte (B);
            Blk_Left := Blk_Left - 1;
            Rem_Bytes := Rem_Bytes - 1;
            Adler_S1 := (Adler_S1 + Unsigned_32 (B)) mod 65_521;
            Adler_S2 := (Adler_S2 + Adler_S1) mod 65_521;
         end Emit_Raw_Byte;
      begin
         Put_Byte (Character'Pos ('I')); Put_Byte (Character'Pos ('D'));
         Put_Byte (Character'Pos ('A')); Put_Byte (Character'Pos ('T'));
         --  RFC 1950 zlib header: CMF=0x78 (deflate, 32K), FLG=0x01 (check passes)
         Put_Byte (16#78#);
         Put_Byte (16#01#);

         for Y in 0 .. H - 1 loop
            Emit_Raw_Byte (0); -- Filter type 0 (None)
            declare
               PF : constant Natural := Pixels'First + Y * W;
            begin
               for X in 0 .. W - 1 loop
                  declare
                     P : constant Unsigned_32 := Pixels (PF + X);
                  begin
                     Emit_Raw_Byte (Unsigned_8 (Shift_Right (P, 16) and 16#FF#)); -- R
                     Emit_Raw_Byte (Unsigned_8 (Shift_Right (P, 8) and 16#FF#));  -- G
                     Emit_Raw_Byte (Unsigned_8 (P and 16#FF#));                   -- B
                     Emit_Raw_Byte (Unsigned_8 (Shift_Right (P, 24) and 16#FF#)); -- A
                  end;
               end loop;
            end;
         end loop;

         Put_BE32 (Shift_Left (Adler_S2, 16) or Adler_S1);
         Write_Chunk_CRC (CStart);
      end;

      --  4. IEND chunk
      Put_BE32 (0);
      declare
         CStart : constant Positive := Pos;
      begin
         Put_Byte (Character'Pos ('I')); Put_Byte (Character'Pos ('E'));
         Put_Byte (Character'Pos ('N')); Put_Byte (Character'Pos ('D'));
         Write_Chunk_CRC (CStart);
      end;

      if Overflow then
         Status := Buffer_Too_Small;
         Out_Len := 0;
      else
         Status := OK;
         Out_Len := Pos - Out_Buf'First;
      end if;
   end Encode;
end CuBit.Image.PNG;
