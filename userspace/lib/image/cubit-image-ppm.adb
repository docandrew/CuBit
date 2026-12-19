------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Bounded binary Netpbm PPM (P6) decoder.
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.Image.PPM is
   function Is_Space (B : Unsigned_8) return Boolean is
     (B = 32 or else B = 9 or else B = 10 or else B = 13);

   procedure Parse_Header
     (Data       : Byte_Array;
      Info       : out Image_Info;
      Payload_At : out Positive)
   is
      P : Positive := Data'First;

      procedure Skip_WS is
      begin
         while P <= Data'Last loop
            if Is_Space (Data (P)) then
               P := P + 1;
            elsif Data (P) = Character'Pos ('#') then
               while P <= Data'Last and then Data (P) /= 10 loop
                  P := P + 1;
               end loop;
            else
               exit;
            end if;
         end loop;
      end Skip_WS;

      procedure Read_Int (Val : out Natural; OK : out Boolean) is
         V : Natural := 0;
      begin
         OK := False;
         Skip_WS;
         while P <= Data'Last and then Data (P) in Character'Pos ('0') .. Character'Pos ('9') loop
            OK := True;
            if V < 1_000_000 then
               V := V * 10 + Natural (Data (P) - Character'Pos ('0'));
            end if;
            P := P + 1;
         end loop;
         Val := V;
      end Read_Int;

      W, H, Max_V : Natural := 0;
      OK1, OK2, OK3 : Boolean := False;
   begin
      Info := (Format => Fmt_PPM, others => <>);
      Payload_At := Data'First;
      if Data'Length < 11
        or else Data (P) /= Character'Pos ('P')
        or else Data (P + 1) /= Character'Pos ('6')
      then
         Info.Status := Unknown_Format;
         return;
      end if;
      P := P + 2;
      Read_Int (W, OK1);
      Read_Int (H, OK2);
      Read_Int (Max_V, OK3);
      if not (OK1 and then OK2 and then OK3) or else W = 0 or else H = 0 or else Max_V /= 255 then
         Info.Status := Corrupt_Data;
         return;
      end if;
      if P > Data'Last or else not Is_Space (Data (P)) then
         Info.Status := Truncated;
         return;
      end if;
      P := P + 1; -- single whitespace byte before raw RGB payload
      if W > Max_Side or else H > Max_Side
        or else Unsigned_64 (W) * Unsigned_64 (H) > Unsigned_64 (Max_Pixels)
      then
         Info.Status := Too_Large;
         return;
      end if;
      Info.Width := W;
      Info.Height := H;
      Info.Bits_Per_Pixel := 24;
      Info.Has_Alpha := False;
      Info.Status := OK;
      Payload_At := P;
   end Parse_Header;

   procedure Inspect (Data : Byte_Array; Info : out Image_Info) is
      Dummy : Positive;
   begin
      Parse_Header (Data, Info, Dummy);
   end Inspect;

   procedure Decode
     (Data   : Byte_Array;
      Pixels : in out Pixel_Buffer;
      Info   : out Image_Info)
   is
      P : Positive;
   begin
      Parse_Header (Data, Info, P);
      if Info.Status /= OK then
         return;
      end if;
      if Pixels'Length < Info.Width * Info.Height then
         Info.Status := Buffer_Too_Small;
         return;
      end if;
      declare
         Total : constant Natural := Info.Width * Info.Height;
      begin
         if Unsigned_64 (P) + Unsigned_64 (Total) * 3 - 1 > Unsigned_64 (Data'Last) then
            Info.Status := Truncated;
            return;
         end if;
         for I in 0 .. Total - 1 loop
            declare
               O : constant Positive := P + I * 3;
            begin
               Pixels (Pixels'First + I) :=
                 16#FF00_0000#
                 or Shift_Left (Unsigned_32 (Data (O)), 16)
                 or Shift_Left (Unsigned_32 (Data (O + 1)), 8)
                 or Unsigned_32 (Data (O + 2));
            end;
         end loop;
      end;
      Info.Status := OK;
   end Decode;
end CuBit.Image.PPM;
