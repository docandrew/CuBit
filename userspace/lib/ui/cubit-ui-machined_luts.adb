------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
package body CuBit.UI.Machined_LUTs with SPARK_Mode => Off is
   type Corner_Tile is array (Corner_Coord, Corner_Coord) of Corner_Sample;
   type Corner_Table is array (Corner_Radius) of Corner_Tile;
   type Glyph_Mask is array (Glyph_Mask_Coord, Glyph_Mask_Coord) of Unsigned_8;
   type Micro_Glyph_Table is array (Micro_Glyph) of Glyph_Mask;
   type Shadow_Edge_Ramp is array (Shadow_Edge_Index) of Unsigned_8;
   type Shadow_Corner_Tile is array (Shadow_Edge_Index, Shadow_Edge_Index) of Unsigned_8;

   function Build_Corners return Corner_Table is
      Result : Corner_Table := [others => [others => [others => (0, 0)]]];
      R_Out, R_In : Integer;
      C_Out, C_In : Natural;
      DX, DY, D2 : Integer;
   begin
      for R in Corner_Radius loop
         R_Out := 8 * R;
         R_In  := 8 * (R - 1);
         for Y in 0 .. R - 1 loop
            for X in 0 .. R - 1 loop
               C_Out := 0;
               C_In  := 0;
               for SY in 0 .. 3 loop
                  DY := 8 * Y + 2 * SY + 1 - R_Out;
                  for SX in 0 .. 3 loop
                     DX := 8 * X + 2 * SX + 1 - R_Out;
                     D2 := DX * DX + DY * DY;
                     if D2 <= R_Out * R_Out then
                        C_Out := C_Out + 1;
                     end if;
                     if R > 1 and then D2 <= R_In * R_In then
                        C_In := C_In + 1;
                     end if;
                  end loop;
               end loop;
               Result (R) (Y, X) :=
                 (Outer => Unsigned_8 ((C_Out * 255 + 8) / 16),
                  Inner => Unsigned_8 ((C_In * 255 + 8) / 16));
            end loop;
         end loop;
      end loop;
      return Result;
   end Build_Corners;

   function Near_Segment
     (PX, PY, X0, Y0, X1, Y1, Half_Width : Integer) return Boolean
   is
      VX : constant Integer := X1 - X0;
      VY : constant Integer := Y1 - Y0;
      L2 : constant Integer := VX * VX + VY * VY;
      WX : constant Integer := PX - X0;
      WY : constant Integer := PY - Y0;
      Dot : constant Integer := WX * VX + WY * VY;
      HW2 : constant Integer := Half_Width * Half_Width;
   begin
      if L2 = 0 then
         return WX * WX + WY * WY <= HW2;
      elsif Dot <= 0 then
         return WX * WX + WY * WY <= HW2;
      elsif Dot >= L2 then
         declare
            EX : constant Integer := PX - X1;
            EY : constant Integer := PY - Y1;
         begin
            return EX * EX + EY * EY <= HW2;
         end;
      else
         declare
            Cross : constant Integer_64 :=
              Integer_64 (WX) * Integer_64 (VY) - Integer_64 (WY) * Integer_64 (VX);
         begin
            return Cross * Cross <= Integer_64 (HW2) * Integer_64 (L2);
         end;
      end if;
   end Near_Segment;

   function Sample_Segment
     (X0, Y0, X1, Y1, Half_Width : Integer;
      Base : Glyph_Mask) return Glyph_Mask
   is
      Result : Glyph_Mask := Base;
      Count : Natural;
      Cov : Unsigned_8;
   begin
      for Y in Glyph_Mask_Coord loop
         for X in Glyph_Mask_Coord loop
            Count := 0;
            for SY in 0 .. 3 loop
               for SX in 0 .. 3 loop
                  if Near_Segment (8 * X + 2 * SX + 1, 8 * Y + 2 * SY + 1,
                                   X0, Y0, X1, Y1, Half_Width)
                  then
                     Count := Count + 1;
                  end if;
               end loop;
            end loop;
            Cov := Unsigned_8 ((Count * 255 + 8) / 16);
            if Cov > Result (Y, X) then
               Result (Y, X) := Cov;
            end if;
         end loop;
      end loop;
      return Result;
   end Sample_Segment;

   function Build_Glyphs return Micro_Glyph_Table is
      Empty : constant Glyph_Mask := [others => [others => 0]];
      Result : Micro_Glyph_Table := [others => Empty];
      M : Glyph_Mask;
   begin
      --  Checkmark: crisp asymmetric stroke centered in 11x11.
      M := Empty;
      M := Sample_Segment (15, 47, 35, 67, 7, M);
      M := Sample_Segment (35, 67, 73, 23, 7, M);
      Result (Glyph_Checkmark) := M;

      --  Chevrons (odd-size containers): precision arrows centered at (44, 44).
      M := Empty;
      M := Sample_Segment (22, 54, 44, 32, 6, M);
      M := Sample_Segment (44, 32, 66, 54, 6, M);
      Result (Glyph_Chevron_Up) := M;

      M := Empty;
      M := Sample_Segment (22, 34, 44, 56, 6, M);
      M := Sample_Segment (44, 56, 66, 34, 6, M);
      Result (Glyph_Chevron_Down) := M;

      M := Empty;
      M := Sample_Segment (54, 22, 32, 44, 6, M);
      M := Sample_Segment (32, 44, 54, 66, 6, M);
      Result (Glyph_Chevron_Left) := M;

      M := Empty;
      M := Sample_Segment (34, 22, 56, 44, 6, M);
      M := Sample_Segment (56, 44, 34, 66, 6, M);
      Result (Glyph_Chevron_Right) := M;

      --  Chevrons (even-size containers like 14x14 / 16x16 scrollbars):
      --  centered at (48, 48) = exact pixel boundary (5.5, 5.5) for mirror
      --  left/right and top/bottom symmetry on even-width buttons.
      M := Empty;
      M := Sample_Segment (26, 58, 48, 36, 6, M);
      M := Sample_Segment (48, 36, 70, 58, 6, M);
      Result (Glyph_Chevron_Up_Even) := M;

      M := Empty;
      M := Sample_Segment (26, 38, 48, 60, 6, M);
      M := Sample_Segment (48, 60, 70, 38, 6, M);
      Result (Glyph_Chevron_Down_Even) := M;

      M := Empty;
      M := Sample_Segment (58, 26, 36, 48, 6, M);
      M := Sample_Segment (36, 48, 58, 70, 6, M);
      Result (Glyph_Chevron_Left_Even) := M;

      M := Empty;
      M := Sample_Segment (38, 26, 60, 48, 6, M);
      M := Sample_Segment (60, 48, 38, 70, 6, M);
      Result (Glyph_Chevron_Right_Even) := M;

      --  Window Close X: crisp anti-aliased diagonals.
      M := Empty;
      M := Sample_Segment (18, 18, 70, 70, 6, M);
      M := Sample_Segment (70, 18, 18, 70, 6, M);
      Result (Glyph_Close) := M;

      --  Window Minimize bar.
      M := Empty;
      for X in 2 .. 8 loop
         M (7, X) := 255;
      end loop;
      Result (Glyph_Minimize) := M;

      --  Window Maximize: crisp hollow window icon with thicker top bar.
      M := Empty;
      for X in 2 .. 8 loop
         M (2, X) := 255;
         M (3, X) := 210;
         M (8, X) := 255;
      end loop;
      for Y in 3 .. 7 loop
         M (Y, 2) := 255;
         M (Y, 8) := 255;
      end loop;
      Result (Glyph_Maximize) := M;

      --  Window Restore: crisp overlapping twin frames.
      M := Empty;
      for X in 4 .. 9 loop
         M (1, X) := 255;
      end loop;
      for Y in 2 .. 6 loop
         M (Y, 9) := 255;
      end loop;
      M (2, 4) := 255;
      M (6, 8) := 255;
      for X in 1 .. 7 loop
         M (3, X) := 255;
         M (4, X) := 190;
         M (9, X) := 255;
      end loop;
      for Y in 4 .. 8 loop
         M (Y, 1) := 255;
         M (Y, 7) := 255;
      end loop;
      Result (Glyph_Restore) := M;

      return Result;
   end Build_Glyphs;

   function Penumbra_Curve (Dist_Scaled, Spread_Scaled : Natural) return Unsigned_8 is
      T : Unsigned_32;
      Sq, Val : Unsigned_32;
   begin
      if Dist_Scaled >= Spread_Scaled then
         return 0;
      end if;
      T := Unsigned_32 (((Spread_Scaled - Dist_Scaled) * 255) / Spread_Scaled);
      Sq := (T * T + 127) / 255;
      Val := (Sq * (166 + (89 * T + 127) / 255) + 127) / 255;
      return Unsigned_8 (Unsigned_32'Min (255, Val));
   end Penumbra_Curve;

   function Integer_Sqrt (N : Natural) return Natural is
      Lo : Natural := 0;
      Hi : Natural := (if N > 4096 then 4096 else N);
      Mid : Natural;
   begin
      while Lo < Hi loop
         Mid := (Lo + Hi + 1) / 2;
         if Mid * Mid <= N then
            Lo := Mid;
         else
            Hi := Mid - 1;
         end if;
      end loop;
      return Lo;
   end Integer_Sqrt;

   function Build_Shadow_Edge (Spread : Positive) return Shadow_Edge_Ramp is
      Result : Shadow_Edge_Ramp := [others => 0];
   begin
      for I in 0 .. Natural'Min (Spread, Active_Shadow_Spread) - 1 loop
         Result (I) := Penumbra_Curve (I * 8 + 4, Spread * 8);
      end loop;
      return Result;
   end Build_Shadow_Edge;

   function Build_Shadow_Corner (Spread : Positive) return Shadow_Corner_Tile is
      Result : Shadow_Corner_Tile := [others => [others => 0]];
      DX, DY, Dist : Natural;
      Limit : constant Natural := Natural'Min (Spread, Active_Shadow_Spread);
   begin
      for Y in 0 .. Limit - 1 loop
         DY := Y * 8 + 4;
         for X in 0 .. Limit - 1 loop
            DX := X * 8 + 4;
            Dist := Integer_Sqrt (DX * DX + DY * DY);
            Result (Y, X) := Penumbra_Curve (Dist, Spread * 8);
         end loop;
      end loop;
      return Result;
   end Build_Shadow_Corner;

   Corners                : constant Corner_Table := Build_Corners;
   Glyphs                 : constant Micro_Glyph_Table := Build_Glyphs;
   Active_Shadow_Edge     : constant Shadow_Edge_Ramp := Build_Shadow_Edge (Active_Shadow_Spread);
   Active_Shadow_Corner   : constant Shadow_Corner_Tile := Build_Shadow_Corner (Active_Shadow_Spread);
   Inactive_Shadow_Edge   : constant Shadow_Edge_Ramp := Build_Shadow_Edge (Inactive_Shadow_Spread);
   Inactive_Shadow_Corner : constant Shadow_Corner_Tile := Build_Shadow_Corner (Inactive_Shadow_Spread);

   function Corner (Radius : Corner_Radius; Y, X : Corner_Coord) return Corner_Sample is
     (Corners (Radius) (Y, X));

   function Glyph_Alpha
     (Glyph : Micro_Glyph; Y, X : Glyph_Mask_Coord) return Unsigned_8 is
     (Glyphs (Glyph) (Y, X));

   function Shadow_Edge_Alpha (Active : Boolean; Index : Shadow_Edge_Index) return Unsigned_8 is
     (if Active then Active_Shadow_Edge (Index) else Inactive_Shadow_Edge (Index));

   function Shadow_Corner_Alpha (Active : Boolean; Y, X : Shadow_Edge_Index) return Unsigned_8 is
     (if Active then Active_Shadow_Corner (Y, X) else Inactive_Shadow_Corner (Y, X));
end CuBit.UI.Machined_LUTs;
