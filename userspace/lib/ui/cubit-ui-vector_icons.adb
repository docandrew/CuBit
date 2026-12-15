------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
package body CuBit.UI.Vector_Icons with SPARK_Mode is

   --  Straight-alpha source-over composite (both colors packed 0xAARRGGBB).
   function Composite_ARGB (Src_RGB : Color; Src_A : Unsigned_8; Dst : Color) return Color is
      SA : constant Unsigned_32 := Unsigned_32 (Src_A);
      DA : constant Unsigned_32 := Shift_Right (Dst, 24) and 16#FF#;
      SR : constant Unsigned_32 := Shift_Right (Src_RGB, 16) and 16#FF#;
      SG : constant Unsigned_32 := Shift_Right (Src_RGB, 8) and 16#FF#;
      SB : constant Unsigned_32 := Src_RGB and 16#FF#;
      DR : constant Unsigned_32 := Shift_Right (Dst, 16) and 16#FF#;
      DG : constant Unsigned_32 := Shift_Right (Dst, 8) and 16#FF#;
      DB : constant Unsigned_32 := Dst and 16#FF#;
      Inv_SA : constant Unsigned_32 := 255 - SA;
      Out_A : constant Unsigned_32 := SA + (DA * Inv_SA + 127) / 255;
   begin
      if SA = 0 then
         return Dst;
      elsif SA = 255 or else DA = 0 then
         return Shift_Left (SA, 24) or (Src_RGB and 16#00FF_FFFF#);
      elsif Out_A = 0 then
         return 0;
      else
         declare
            D_Term : constant Unsigned_32 := (DA * Inv_SA + 127) / 255;
            OR_C : constant Unsigned_32 := (SR * SA + DR * D_Term + Out_A / 2) / Out_A;
            OG_C : constant Unsigned_32 := (SG * SA + DG * D_Term + Out_A / 2) / Out_A;
            OB_C : constant Unsigned_32 := (SB * SA + DB * D_Term + Out_A / 2) / Out_A;
         begin
            return Shift_Left (Unsigned_32'Min (255, Out_A), 24)
              or Shift_Left (Unsigned_32'Min (255, OR_C), 16)
              or Shift_Left (Unsigned_32'Min (255, OG_C), 8)
              or Unsigned_32'Min (255, OB_C);
         end;
      end if;
   end Composite_ARGB;

   --  Exact integer point-to-segment distance check (all units in fixed-point).
   function Near_Segment (PX, PY, X0, Y0, X1, Y1, Half_W : Integer) return Boolean is
      VX : constant Integer_64 := Integer_64 (X1 - X0);
      VY : constant Integer_64 := Integer_64 (Y1 - Y0);
      L2 : constant Integer_64 := VX * VX + VY * VY;
      WX : constant Integer_64 := Integer_64 (PX - X0);
      WY : constant Integer_64 := Integer_64 (PY - Y0);
      HW2 : constant Integer_64 := Integer_64 (Half_W) * Integer_64 (Half_W);
      Dot : constant Integer_64 := WX * VX + WY * VY;
   begin
      if L2 = 0 or else Dot <= 0 then
         return WX * WX + WY * WY <= HW2;
      elsif Dot >= L2 then
         declare
            EX : constant Integer_64 := Integer_64 (PX - X1);
            EY : constant Integer_64 := Integer_64 (PY - Y1);
         begin
            return EX * EX + EY * EY <= HW2;
         end;
      else
         declare
            Cross : constant Integer_64 := WX * VY - WY * VX;
         begin
            return Cross * Cross <= HW2 * L2;
         end;
      end if;
   end Near_Segment;

   --  Even-odd point-in-polygon test (integer cross product, zero floats).
   function Inside_Polygon (PX, PY : Integer; Cmd : Command) return Boolean is
      Inside : Boolean := False;
      J : Vertex_Index := Cmd.Count;
      XI, YI, XJ, YJ : Integer;
   begin
      if Cmd.Count < 3 then
         return False;
      end if;
      for I in 1 .. Cmd.Count loop
         XI := Cmd.Verts (I).X;
         YI := Cmd.Verts (I).Y;
         XJ := Cmd.Verts (J).X;
         YJ := Cmd.Verts (J).Y;
         if (YI > PY) /= (YJ > PY) then
            declare
               DY : constant Integer_64 := Integer_64 (YJ - YI);
               LHS : constant Integer_64 := Integer_64 (PX - XI) * DY;
               RHS : constant Integer_64 := Integer_64 (XJ - XI) * Integer_64 (PY - YI);
            begin
               if (DY > 0 and then LHS < RHS) or else (DY < 0 and then LHS > RHS) then
                  Inside := not Inside;
               end if;
            end;
         end if;
         J := I;
      end loop;
      return Inside;
   end Inside_Polygon;

   function Inside_RRect (PX, PY : Integer; Cmd : Command; Expand : Integer := 0) return Boolean is
      X0 : constant Integer := Cmd.X - Expand;
      Y0 : constant Integer := Cmd.Y - Expand;
      X1 : constant Integer := Cmd.X + Cmd.W + Expand;
      Y1 : constant Integer := Cmd.Y + Cmd.H + Expand;
      R  : constant Integer := Integer'Min (Integer (Cmd.Radius) + Expand, Integer'Min ((X1 - X0) / 2, (Y1 - Y0) / 2));
      CX, CY : Integer;
   begin
      if PX < X0 or else PX > X1 or else PY < Y0 or else PY > Y1 then
         return False;
      end if;
      if R <= 0 then
         return True;
      end if;
      if PX < X0 + R and then PY < Y0 + R then
         CX := X0 + R; CY := Y0 + R;
      elsif PX > X1 - R and then PY < Y0 + R then
         CX := X1 - R; CY := Y0 + R;
      elsif PX < X0 + R and then PY > Y1 - R then
         CX := X0 + R; CY := Y1 - R;
      elsif PX > X1 - R and then PY > Y1 - R then
         CX := X1 - R; CY := Y1 - R;
      else
         return True;
      end if;
      return Integer_64 (PX - CX) * Integer_64 (PX - CX)
           + Integer_64 (PY - CY) * Integer_64 (PY - CY)
           <= Integer_64 (R) * Integer_64 (R);
   end Inside_RRect;

   function Inside_Circle (PX, PY : Integer; Cmd : Command; Expand : Integer := 0) return Boolean is
      R : constant Integer_64 := Integer_64 (Integer (Cmd.Radius) + Expand);
      DX : constant Integer_64 := Integer_64 (PX - Cmd.X);
      DY : constant Integer_64 := Integer_64 (PY - Cmd.Y);
   begin
      return R > 0 and then DX * DX + DY * DY <= R * R;
   end Inside_Circle;

   function Hit_Polyline (PX, PY : Integer; Cmd : Command; Half_W : Integer) return Boolean is
   begin
      if Cmd.Count < 2 or else Half_W <= 0 then
         return False;
      end if;
      for I in 1 .. Cmd.Count - 1 loop
         if Near_Segment (PX, PY,
                          Cmd.Verts (I).X, Cmd.Verts (I).Y,
                          Cmd.Verts (I + 1).X, Cmd.Verts (I + 1).Y, Half_W)
         then
            return True;
         end if;
      end loop;
      return False;
   end Hit_Polyline;

   function Hit_Polygon_Outline (PX, PY : Integer; Cmd : Command; Half_W : Integer) return Boolean is
      J : Vertex_Index;
   begin
      if Inside_Polygon (PX, PY, Cmd) then
         return True;
      end if;
      if Cmd.Count < 3 or else Half_W <= 0 then
         return False;
      end if;
      J := Cmd.Count;
      for I in 1 .. Cmd.Count loop
         if Near_Segment (PX, PY,
                          Cmd.Verts (J).X, Cmd.Verts (J).Y,
                          Cmd.Verts (I).X, Cmd.Verts (I).Y, Half_W)
         then
            return True;
         end if;
         J := I;
      end loop;
      return False;
   end Hit_Polygon_Outline;

   procedure Command_Bounds
     (Cmd : Command; Pad : Integer; Min_X, Min_Y, Max_X, Max_Y : out Integer)
   is
   begin
      case Cmd.Kind is
         when Shape_Polygon | Shape_Polyline =>
            if Cmd.Count = 0 then
               Min_X := 0; Min_Y := 0; Max_X := -1; Max_Y := -1;
               return;
            end if;
            Min_X := Cmd.Verts (1).X;
            Max_X := Cmd.Verts (1).X;
            Min_Y := Cmd.Verts (1).Y;
            Max_Y := Cmd.Verts (1).Y;
            for I in 2 .. Cmd.Count loop
               Min_X := Integer'Min (Min_X, Cmd.Verts (I).X);
               Max_X := Integer'Max (Max_X, Cmd.Verts (I).X);
               Min_Y := Integer'Min (Min_Y, Cmd.Verts (I).Y);
               Max_Y := Integer'Max (Max_Y, Cmd.Verts (I).Y);
            end loop;
            Min_X := Min_X - Pad; Min_Y := Min_Y - Pad;
            Max_X := Max_X + Pad; Max_Y := Max_Y + Pad;
         when Shape_RRect =>
            Min_X := Cmd.X - Pad;
            Min_Y := Cmd.Y - Pad;
            Max_X := Cmd.X + Cmd.W + Pad;
            Max_Y := Cmd.Y + Cmd.H + Pad;
         when Shape_Circle =>
            Min_X := Cmd.X - Integer (Cmd.Radius) - Pad;
            Min_Y := Cmd.Y - Integer (Cmd.Radius) - Pad;
            Max_X := Cmd.X + Integer (Cmd.Radius) + Pad;
            Max_Y := Cmd.Y + Integer (Cmd.Radius) + Pad;
      end case;
   end Command_Bounds;

   function Sample_Color
     (Cmd : Command; FX, FY, Min_X, Min_Y, Max_X, Max_Y : Integer) return Color
   is
      Span, Pos, T : Integer;
   begin
      if Cmd.Axis = Solid or else Cmd.C0 = Cmd.C1 then
         return Cmd.C0;
      end if;
      case Cmd.Axis is
         when Solid =>
            return Cmd.C0;
         when Vertical =>
            Span := Integer'Max (1, Max_Y - Min_Y);
            Pos  := Integer'Max (0, Integer'Min (Span, FY - Min_Y));
         when Horizontal =>
            Span := Integer'Max (1, Max_X - Min_X);
            Pos  := Integer'Max (0, Integer'Min (Span, FX - Min_X));
         when Diagonal =>
            Span := Integer'Max (1, (Max_X - Min_X) + (Max_Y - Min_Y));
            Pos  := Integer'Max (0, Integer'Min (Span, (FX - Min_X) + (FY - Min_Y)));
      end case;
      T := (Pos * 255) / Span;
      return Blend (Cmd.C1, Cmd.C0, Unsigned_8 (T));
   end Sample_Color;

   procedure Rasterize
     (Commands : Command_Array;
      Edge     : Positive;
      Pixels   : out ARGB_Bitmap;
      Ink      : Color := Default_Ink)
   is
      --  4x4 subpixel fixed-point sample coordinates in 0 .. Design_Fixed.
      function Sub_Fixed (Pix : Natural; Sub : Natural) return Integer is
        (((Pix * 4 + Sub) * 2 + 1) * Design_Fixed / (Edge * 8));

      procedure Paint_Command (Cmd : Command; Underlay : Boolean) is
         Pad : constant Integer :=
           (if Underlay then Integer (Cmd.Silhouette) / 2
            elsif Cmd.Kind = Shape_Polyline then Integer (Cmd.Width) / 2
            else 0);
         Min_X, Min_Y, Max_X, Max_Y : Integer;
         P_X0, P_Y0, P_X1, P_Y1 : Natural;
         Count : Natural;
         FX, FY : Integer;
         Cov, Eff_A : Unsigned_8;
         Col : Color;
      begin
         if Underlay and then Cmd.Silhouette = 0 then
            return;
         end if;
         Command_Bounds (Cmd, Pad, Min_X, Min_Y, Max_X, Max_Y);
         if Max_X < 0 or else Max_Y < 0 or else Min_X > Design_Fixed or else Min_Y > Design_Fixed then
            return;
         end if;
         P_X0 := Natural (Integer'Max (0, (Min_X * Edge) / Design_Fixed - 1));
         P_Y0 := Natural (Integer'Max (0, (Min_Y * Edge) / Design_Fixed - 1));
         P_X1 := Natural (Integer'Min (Edge - 1, (Max_X * Edge + Design_Fixed - 1) / Design_Fixed + 1));
         P_Y1 := Natural (Integer'Min (Edge - 1, (Max_Y * Edge + Design_Fixed - 1) / Design_Fixed + 1));
         for PY in P_Y0 .. P_Y1 loop
            for PX in P_X0 .. P_X1 loop
               Count := 0;
               for SY in 0 .. 3 loop
                  FY := Sub_Fixed (PY, SY);
                  for SX in 0 .. 3 loop
                     FX := Sub_Fixed (PX, SX);
                     if Underlay then
                        case Cmd.Kind is
                           when Shape_Polygon =>
                              if Hit_Polygon_Outline (FX, FY, Cmd, Pad) then Count := Count + 1; end if;
                           when Shape_RRect =>
                              if Inside_RRect (FX, FY, Cmd, Pad) then Count := Count + 1; end if;
                           when Shape_Circle =>
                              if Inside_Circle (FX, FY, Cmd, Pad) then Count := Count + 1; end if;
                           when Shape_Polyline =>
                              if Hit_Polyline (FX, FY, Cmd, Pad) then Count := Count + 1; end if;
                        end case;
                     else
                        case Cmd.Kind is
                           when Shape_Polygon =>
                              if Inside_Polygon (FX, FY, Cmd) then Count := Count + 1; end if;
                           when Shape_RRect =>
                              if Inside_RRect (FX, FY, Cmd, 0) then Count := Count + 1; end if;
                           when Shape_Circle =>
                              if Inside_Circle (FX, FY, Cmd, 0) then Count := Count + 1; end if;
                           when Shape_Polyline =>
                              if Hit_Polyline (FX, FY, Cmd, Pad) then Count := Count + 1; end if;
                        end case;
                     end if;
                  end loop;
               end loop;
               if Count > 0 then
                  Cov := Unsigned_8 ((Count * 255 + 8) / 16);
                  if Underlay then
                     Pixels (PY, PX) := Composite_ARGB (Ink, Cov, Pixels (PY, PX));
                  else
                     Eff_A := Unsigned_8 ((Unsigned_32 (Cov) * Unsigned_32 (Cmd.Alpha) + 127) / 255);
                     Col := Sample_Color (Cmd, Sub_Fixed (PX, 1), Sub_Fixed (PY, 1), Min_X, Min_Y, Max_X, Max_Y);
                     Pixels (PY, PX) := Composite_ARGB (Col, Eff_A, Pixels (PY, PX));
                  end if;
               end if;
            end loop;
         end loop;
      end Paint_Command;
   begin
      Pixels := [others => [others => 0]];
      --  Pass 1: Deep-slate silhouette underlay strictly behind all fills.
      for Cmd of Commands loop
         Paint_Command (Cmd, Underlay => True);
      end loop;
      --  Pass 2: Ordered fills, linear gradients, and top-left specular ridges.
      for Cmd of Commands loop
         Paint_Command (Cmd, Underlay => False);
      end loop;
   end Rasterize;

   procedure Draw_Icon
     (C        : Canvas;
      R        : Rect;
      Commands : Command_Array;
      Enabled  : Boolean := True;
      Ink      : Color := Default_Ink)
   is
      Edge : constant Natural := Natural'Min (128, Natural'Min (R.w, R.h));
   begin
      if Edge = 0 then
         return;
      end if;
      declare
         Img : ARGB_Bitmap (0 .. Edge - 1, 0 .. Edge - 1);
      begin
         Rasterize (Commands, Edge, Img, Ink);
         Draw_Bitmap
           (C,
            R.x + (R.w - Edge) / 2,
            R.y + (R.h - Edge) / 2,
            Img,
            enabled => Enabled);
      end;
   end Draw_Icon;
end CuBit.UI.Vector_Icons;
