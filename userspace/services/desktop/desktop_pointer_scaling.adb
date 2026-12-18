------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  SPARK implementation of HiDPI hardware cursor coordinate and sprite scaling.
------------------------------------------------------------------------------
pragma Ada_2022;

package body Desktop_Pointer_Scaling with SPARK_Mode is
   function Scale_Coord
     (Value : Integer; Num, Den : Scale_Part) return Integer
   is
      Product : constant Integer := Value * Num;
   begin
      return Product / Den;
   end Scale_Coord;

   function Scaled_Dim
     (Extent : Cursor_Dim; Num, Den : Scale_Part; Limit : Cursor_Dim) return Natural
   is
      Result : constant Natural := (Extent * Num + Den / 2) / Den;
   begin
      if Result = 0 or else Result > Limit then
         return 0;
      end if;
      return Result;
   end Scaled_Dim;

   function Scaled_Hotspot
     (Hot : Natural; Src_Extent, Dst_Extent : Cursor_Dim) return Natural
   is
      Scaled : constant Natural := (Hot * Dst_Extent) / Src_Extent;
   begin
      if Scaled >= Dst_Extent then
         return Dst_Extent - 1;
      end if;
      return Scaled;
   end Scaled_Hotspot;

   function Blend_Channel
     (C00, C10, C01, C11 : Unsigned_32; FX, FY : Unsigned_32) return Unsigned_32
     with Pre  => C00 <= 255 and then C10 <= 255 and then
                  C01 <= 255 and then C11 <= 255 and then
                  FX <= 256 and then FY <= 256,
          Post => Blend_Channel'Result <= 255
   is
      IFX : constant Unsigned_32 := 256 - FX;
      IFY : constant Unsigned_32 := 256 - FY;
      Top : constant Unsigned_32 := C00 * IFX + C10 * FX;
      Bot : constant Unsigned_32 := C01 * IFX + C11 * FX;
      Val : constant Unsigned_32 := (Top * IFY + Bot * FY + 32_768) / 65_536;
   begin
      return (if Val > 255 then 255 else Val);
   end Blend_Channel;

   function Blend_ARGB
     (P00, P10, P01, P11 : Unsigned_32; FX, FY : Unsigned_32) return Unsigned_32
     with Pre => FX <= 256 and then FY <= 256
   is
      B : constant Unsigned_32 := Blend_Channel
        (P00 and 16#FF#, P10 and 16#FF#, P01 and 16#FF#, P11 and 16#FF#, FX, FY);
      G : constant Unsigned_32 := Blend_Channel
        (Shift_Right (P00, 8) and 16#FF#, Shift_Right (P10, 8) and 16#FF#,
         Shift_Right (P01, 8) and 16#FF#, Shift_Right (P11, 8) and 16#FF#, FX, FY);
      R : constant Unsigned_32 := Blend_Channel
        (Shift_Right (P00, 16) and 16#FF#, Shift_Right (P10, 16) and 16#FF#,
         Shift_Right (P01, 16) and 16#FF#, Shift_Right (P11, 16) and 16#FF#, FX, FY);
      A : constant Unsigned_32 := Blend_Channel
        (Shift_Right (P00, 24) and 16#FF#, Shift_Right (P10, 24) and 16#FF#,
         Shift_Right (P01, 24) and 16#FF#, Shift_Right (P11, 24) and 16#FF#, FX, FY);
   begin
      return B or Shift_Left (G, 8) or Shift_Left (R, 16) or Shift_Left (A, 24);
   end Blend_ARGB;

   procedure Scale_Sprite
     (Src        : Pixel_Buffer;
      Src_W      : Cursor_Dim;
      Src_H      : Cursor_Dim;
      Dst        : out Pixel_Buffer;
      Dst_W      : Cursor_Dim;
      Dst_H      : Cursor_Dim)
   is
      Exact_Integer : constant Boolean :=
        (Dst_W mod Src_W = 0) and then (Dst_H mod Src_H = 0);
   begin
      Dst := [others => 0];
      if Exact_Integer then
         for DY in 0 .. Dst_H - 1 loop
            declare
               SY : constant Natural := (DY * Src_H) / Dst_H;
            begin
               for DX in 0 .. Dst_W - 1 loop
                  declare
                     SX : constant Natural := (DX * Src_W) / Dst_W;
                  begin
                     Dst (DY * Dst_W + DX) := Src (SY * Src_W + SX);
                  end;
               end loop;
            end;
         end loop;
      else
         for DY in 0 .. Dst_H - 1 loop
            declare
               Y_256 : constant Natural := (DY * Src_H * 256) / Dst_H;
               Y0    : constant Natural := Natural'Min (Y_256 / 256, Src_H - 1);
               Y1    : constant Natural := Natural'Min (Y0 + 1, Src_H - 1);
               FY    : constant Unsigned_32 := Unsigned_32 (Y_256 mod 256);
            begin
               for DX in 0 .. Dst_W - 1 loop
                  declare
                     X_256 : constant Natural := (DX * Src_W * 256) / Dst_W;
                     X0    : constant Natural := Natural'Min (X_256 / 256, Src_W - 1);
                     X1    : constant Natural := Natural'Min (X0 + 1, Src_W - 1);
                     FX    : constant Unsigned_32 := Unsigned_32 (X_256 mod 256);
                  begin
                     Dst (DY * Dst_W + DX) := Blend_ARGB
                       (Src (Y0 * Src_W + X0), Src (Y0 * Src_W + X1),
                        Src (Y1 * Src_W + X0), Src (Y1 * Src_W + X1),
                        FX, FY);
                  end;
               end loop;
            end;
         end loop;
      end if;
   end Scale_Sprite;
end Desktop_Pointer_Scaling;
