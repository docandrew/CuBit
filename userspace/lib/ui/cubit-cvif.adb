------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.CVIF with SPARK_Mode is

   Bezier_Steps    : constant := 8;
   Max_Flat_Points : constant := 260;
   Max_Subpaths    : constant := 8;

   subtype Flat_Count is Natural range 0 .. Max_Flat_Points;
   subtype Flat_Index is Positive range 1 .. Max_Flat_Points;
   subtype Subpath_Count is Natural range 0 .. Max_Subpaths;
   subtype Subpath_Index is Positive range 1 .. Max_Subpaths;
   subtype Bound_Coord is Integer range -1_024 .. 2_048;

   type Flat_Point_Array is array (Flat_Index) of Point;
   type Subpath_Index_Array is array (Subpath_Index) of Flat_Index;
   type Subpath_Bool_Array is array (Subpath_Index) of Boolean;

   type Flat_Path is record
      Points      : Flat_Point_Array    := [others => (0, 0)];
      Point_Count : Flat_Count          := 0;
      Sub_First   : Subpath_Index_Array := [others => 1];
      Sub_Last    : Subpath_Index_Array := [others => 1];
      Sub_Closed  : Subpath_Bool_Array  := [others => False];
      Sub_Count   : Subpath_Count       := 0;
   end record;

   function Valid_Flat_Path (F : Flat_Path) return Boolean is
     (for all S in 1 .. F.Sub_Count =>
        F.Sub_First (S) <= F.Sub_Last (S)
          and then F.Sub_Last (S) <= F.Point_Count);

   function Clamp_Coord (V : Integer_64) return Coord is
     (if V < Integer_64 (Coord'First) then Coord'First
      elsif V > Integer_64 (Coord'Last) then Coord'Last
      else Coord (V));

   function Round_Div (Num : Integer_64; Den : Positive) return Integer_64
     with Pre => Num in -1_000_000_000 .. 1_000_000_000
   is
      D    : constant Integer_64 := Integer_64 (Den);
      Half : constant Integer_64 := D / 2;
   begin
      if Num >= 0 then
         return (Num + Half) / D;
      else
         return (Num - Half) / D;
      end if;
   end Round_Div;

   function Eval_Quad (P0, P1, P2 : Coord; Step : Positive) return Coord
     with Pre => Step <= Bezier_Steps
   is
      subtype W_Range is Integer_64 range 0 .. 64;
      K   : constant Integer_64 := Integer_64 (Step);
      U   : constant Integer_64 := Integer_64 (Bezier_Steps - Step);
      W0  : constant W_Range := U * U;
      W1  : constant W_Range := 2 * U * K;
      W2  : constant W_Range := K * K;
      Num : constant Integer_64 :=
        W0 * Integer_64 (P0) + W1 * Integer_64 (P1) + W2 * Integer_64 (P2);
   begin
      return Clamp_Coord (Round_Div (Num, 64));
   end Eval_Quad;

   function Eval_Cubic (P0, P1, P2, P3 : Coord; Step : Positive) return Coord
     with Pre => Step <= Bezier_Steps
   is
      subtype W_Range is Integer_64 range 0 .. 512;
      K   : constant Integer_64 := Integer_64 (Step);
      U   : constant Integer_64 := Integer_64 (Bezier_Steps - Step);
      W0  : constant W_Range := U * U * U;
      W1  : constant W_Range := 3 * U * U * K;
      W2  : constant W_Range := 3 * U * K * K;
      W3  : constant W_Range := K * K * K;
      Num : constant Integer_64 :=
        W0 * Integer_64 (P0) + W1 * Integer_64 (P1)
        + W2 * Integer_64 (P2) + W3 * Integer_64 (P3);
   begin
      return Clamp_Coord (Round_Div (Num, 512));
   end Eval_Cubic;

   procedure Append_Point (F : in out Flat_Path; X, Y : Coord)
     with Pre  => Valid_Flat_Path (F) and then F.Sub_Count > 0,
          Post => Valid_Flat_Path (F) and then F.Sub_Count = F.Sub_Count'Old
   is
   begin
      if F.Point_Count < Max_Flat_Points then
         F.Point_Count := F.Point_Count + 1;
         F.Points (F.Point_Count) := (X => X, Y => Y);
         F.Sub_Last (F.Sub_Count) := F.Point_Count;
      end if;
   end Append_Point;

   procedure Start_Subpath (F : in out Flat_Path; X, Y : Coord)
     with Pre  => Valid_Flat_Path (F),
          Post => Valid_Flat_Path (F) and then F.Sub_Count >= F.Sub_Count'Old
   is
   begin
      if F.Sub_Count < Max_Subpaths and then F.Point_Count < Max_Flat_Points then
         F.Point_Count := F.Point_Count + 1;
         F.Points (F.Point_Count) := (X => X, Y => Y);
         F.Sub_Count := F.Sub_Count + 1;
         F.Sub_First (F.Sub_Count) := F.Point_Count;
         F.Sub_Last (F.Sub_Count) := F.Point_Count;
         F.Sub_Closed (F.Sub_Count) := False;
      end if;
   end Start_Subpath;

   procedure Flatten_Bezier
     (Cmd       : Command;
      Segs      : Path_Segment_Pool;
      Seg_Total : Pool_Segment_Count;
      F         : out Flat_Path)
     with Post => Valid_Flat_Path (F)
   is
      Cur_X   : Coord := Cmd.X;
      Cur_Y   : Coord := Cmd.Y;
      Start_X : Coord := Cmd.X;
      Start_Y : Coord := Cmd.Y;
   begin
      F := (others => <>);
      if Cmd.Seg_Count = 0
        or else Cmd.Seg_First > Seg_Total
        or else Cmd.Seg_Count > Seg_Total - Cmd.Seg_First + 1
      then
         return;
      end if;

      Start_Subpath (F, Cur_X, Cur_Y);
      if F.Sub_Count = 0 then
         return;
      end if;

      for Off in 0 .. Cmd.Seg_Count - 1 loop
         pragma Loop_Invariant (Valid_Flat_Path (F));
         pragma Loop_Invariant (F.Sub_Count >= 1);
         declare
            Idx    : constant Pool_Segment_Index := Cmd.Seg_First + Off;
            Seg    : constant Path_Segment := Segs (Idx);
            NX, NY : Coord;
         begin
            case Seg.Kind is
               when Seg_Move_To =>
                  Start_Subpath (F, Seg.X, Seg.Y);
                  Cur_X := Seg.X;
                  Cur_Y := Seg.Y;
                  Start_X := Seg.X;
                  Start_Y := Seg.Y;

               when Seg_Line_To =>
                  Append_Point (F, Seg.X, Seg.Y);
                  Cur_X := Seg.X;
                  Cur_Y := Seg.Y;

               when Seg_Quad_To =>
                  for K in 1 .. Bezier_Steps loop
                     pragma Loop_Invariant (Valid_Flat_Path (F));
                     pragma Loop_Invariant (F.Sub_Count >= 1);
                     NX := Eval_Quad (Cur_X, Seg.CX1, Seg.X, K);
                     NY := Eval_Quad (Cur_Y, Seg.CY1, Seg.Y, K);
                     Append_Point (F, NX, NY);
                  end loop;
                  Cur_X := Seg.X;
                  Cur_Y := Seg.Y;

               when Seg_Cubic_To =>
                  for K in 1 .. Bezier_Steps loop
                     pragma Loop_Invariant (Valid_Flat_Path (F));
                     pragma Loop_Invariant (F.Sub_Count >= 1);
                     NX := Eval_Cubic (Cur_X, Seg.CX1, Seg.CX2, Seg.X, K);
                     NY := Eval_Cubic (Cur_Y, Seg.CY1, Seg.CY2, Seg.Y, K);
                     Append_Point (F, NX, NY);
                  end loop;
                  Cur_X := Seg.X;
                  Cur_Y := Seg.Y;

               when Seg_Close =>
                  F.Sub_Closed (F.Sub_Count) := True;
                  Cur_X := Start_X;
                  Cur_Y := Start_Y;
            end case;
         end;
      end loop;
   end Flatten_Bezier;

   --  Pure-integer RGB linear interpolation (T = 0 -> B, T = 255 -> A).
   function Blend_RGB (A, B : Color; T : Unsigned_8) return Color is
      W   : constant Unsigned_32 := Unsigned_32 (T);
      Inv : constant Unsigned_32 := 255 - W;
      AR  : constant Unsigned_32 := Shift_Right (A, 16) and 16#FF#;
      AG  : constant Unsigned_32 := Shift_Right (A, 8) and 16#FF#;
      AB  : constant Unsigned_32 := A and 16#FF#;
      BR  : constant Unsigned_32 := Shift_Right (B, 16) and 16#FF#;
      BG  : constant Unsigned_32 := Shift_Right (B, 8) and 16#FF#;
      BB  : constant Unsigned_32 := B and 16#FF#;
      R   : constant Unsigned_32 := (AR * W + BR * Inv + 127) / 255;
      G   : constant Unsigned_32 := (AG * W + BG * Inv + 127) / 255;
      Bl  : constant Unsigned_32 := (AB * W + BB * Inv + 127) / 255;
   begin
      return Shift_Left (R, 16) or Shift_Left (G, 8) or Bl;
   end Blend_RGB;

   --  Straight-alpha source-over composite (0xAARRGGBB).
   function Composite_ARGB (Src_RGB : Color; Src_A : Unsigned_8; Dst : Color) return Color is
      SA     : constant Unsigned_32 := Unsigned_32 (Src_A);
      DA     : constant Unsigned_32 := Shift_Right (Dst, 24) and 16#FF#;
      SR     : constant Unsigned_32 := Shift_Right (Src_RGB, 16) and 16#FF#;
      SG     : constant Unsigned_32 := Shift_Right (Src_RGB, 8) and 16#FF#;
      SB     : constant Unsigned_32 := Src_RGB and 16#FF#;
      DR     : constant Unsigned_32 := Shift_Right (Dst, 16) and 16#FF#;
      DG     : constant Unsigned_32 := Shift_Right (Dst, 8) and 16#FF#;
      DB     : constant Unsigned_32 := Dst and 16#FF#;
      Inv_SA : constant Unsigned_32 := 255 - SA;
      Out_A  : constant Unsigned_32 := SA + (DA * Inv_SA + 127) / 255;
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
            OR_C   : constant Unsigned_32 := (SR * SA + DR * D_Term + Out_A / 2) / Out_A;
            OG_C   : constant Unsigned_32 := (SG * SA + DG * D_Term + Out_A / 2) / Out_A;
            OB_C   : constant Unsigned_32 := (SB * SA + DB * D_Term + Out_A / 2) / Out_A;
         begin
            return Shift_Left (Unsigned_32'Min (255, Out_A), 24)
              or Shift_Left (Unsigned_32'Min (255, OR_C), 16)
              or Shift_Left (Unsigned_32'Min (255, OG_C), 8)
              or Unsigned_32'Min (255, OB_C);
         end;
      end if;
   end Composite_ARGB;

   function Near_Segment (PX, PY, X0, Y0, X1, Y1 : Coord; Half_W : Stroke_Width) return Boolean
     with Pre => True
   is
      subtype Delta_I64 is Integer_64 range -1_024 .. 1_024;
      subtype Sq_I64 is Integer_64 range 0 .. 2_097_152;
      subtype Cross_I64 is Integer_64 range -4_194_304 .. 4_194_304;
      VX  : constant Delta_I64 := Integer_64 (X1) - Integer_64 (X0);
      VY  : constant Delta_I64 := Integer_64 (Y1) - Integer_64 (Y0);
      L2  : constant Sq_I64    := VX * VX + VY * VY;
      WX  : constant Delta_I64 := Integer_64 (PX) - Integer_64 (X0);
      WY  : constant Delta_I64 := Integer_64 (PY) - Integer_64 (Y0);
      HW2 : constant Sq_I64    := Integer_64 (Half_W) * Integer_64 (Half_W);
      Dot : constant Integer_64 := WX * VX + WY * VY;
   begin
      if L2 = 0 or else Dot <= 0 then
         return WX * WX + WY * WY <= HW2;
      elsif Dot >= L2 then
         declare
            EX : constant Delta_I64 := Integer_64 (PX) - Integer_64 (X1);
            EY : constant Delta_I64 := Integer_64 (PY) - Integer_64 (Y1);
         begin
            return EX * EX + EY * EY <= HW2;
         end;
      else
         declare
            Cross : constant Cross_I64 := WX * VY - WY * VX;
         begin
            return Cross * Cross <= HW2 * L2;
         end;
      end if;
   end Near_Segment;

   function Inside_Polygon (PX, PY : Coord; Cmd : Command) return Boolean
     with Pre => True
   is
      Inside         : Boolean := False;
      J              : Vertex_Index;
      XI, YI, XJ, YJ : Coord;
   begin
      if Cmd.Count < 3 then
         return False;
      end if;
      J := Cmd.Count;
      for I in 1 .. Cmd.Count loop
         XI := Cmd.Verts (I).X;
         YI := Cmd.Verts (I).Y;
         XJ := Cmd.Verts (J).X;
         YJ := Cmd.Verts (J).Y;
         if (YI > PY) /= (YJ > PY) then
            declare
               DY  : constant Integer_64 := Integer_64 (YJ) - Integer_64 (YI);
               LHS : constant Integer_64 := (Integer_64 (PX) - Integer_64 (XI)) * DY;
               RHS : constant Integer_64 :=
                 (Integer_64 (XJ) - Integer_64 (XI)) * (Integer_64 (PY) - Integer_64 (YI));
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

   function Inside_Flat_Path (PX, PY : Coord; F : Flat_Path) return Boolean
     with Pre => Valid_Flat_Path (F)
   is
      Inside : Boolean := False;
   begin
      for S in 1 .. F.Sub_Count loop
         declare
            First          : constant Flat_Index := F.Sub_First (S);
            Last           : constant Flat_Index := F.Sub_Last (S);
            J              : Flat_Index := Last;
            XI, YI, XJ, YJ : Coord;
         begin
            if Last - First >= 2 then
               for I in First .. Last loop
                  XI := F.Points (I).X;
                  YI := F.Points (I).Y;
                  XJ := F.Points (J).X;
                  YJ := F.Points (J).Y;
                  if (YI > PY) /= (YJ > PY) then
                     declare
                        DY  : constant Integer_64 := Integer_64 (YJ) - Integer_64 (YI);
                        LHS : constant Integer_64 := (Integer_64 (PX) - Integer_64 (XI)) * DY;
                        RHS : constant Integer_64 :=
                          (Integer_64 (XJ) - Integer_64 (XI)) * (Integer_64 (PY) - Integer_64 (YI));
                     begin
                        if (DY > 0 and then LHS < RHS) or else (DY < 0 and then LHS > RHS) then
                           Inside := not Inside;
                        end if;
                     end;
                  end if;
                  J := I;
               end loop;
            end if;
         end;
      end loop;
      return Inside;
   end Inside_Flat_Path;

   function Hit_Flat_Stroke
     (PX, PY      : Coord;
      F           : Flat_Path;
      Half_W      : Stroke_Width;
      Force_Close : Boolean) return Boolean
     with Pre => Valid_Flat_Path (F)
   is
   begin
      if Half_W = 0 then
         return False;
      end if;
      for S in 1 .. F.Sub_Count loop
         declare
            First : constant Flat_Index := F.Sub_First (S);
            Last  : constant Flat_Index := F.Sub_Last (S);
         begin
            if Last > First then
               for I in First .. Last - 1 loop
                  if Near_Segment (PX, PY,
                                   F.Points (I).X, F.Points (I).Y,
                                   F.Points (I + 1).X, F.Points (I + 1).Y, Half_W)
                  then
                     return True;
                  end if;
               end loop;
               if (Force_Close or else F.Sub_Closed (S))
                 and then Near_Segment (PX, PY,
                                        F.Points (Last).X, F.Points (Last).Y,
                                        F.Points (First).X, F.Points (First).Y, Half_W)
               then
                  return True;
               end if;
            end if;
         end;
      end loop;
      return False;
   end Hit_Flat_Stroke;

   function Hit_Flat_Outline (PX, PY : Coord; F : Flat_Path; Half_W : Stroke_Width) return Boolean
     with Pre => Valid_Flat_Path (F)
   is
   begin
      return Inside_Flat_Path (PX, PY, F)
        or else Hit_Flat_Stroke (PX, PY, F, Half_W, Force_Close => True);
   end Hit_Flat_Outline;

   function Inside_RRect (PX, PY : Coord; Cmd : Command; Expand : Stroke_Width := 0) return Boolean
     with Pre => True
   is
      X0     : constant Integer := Cmd.X - Expand;
      Y0     : constant Integer := Cmd.Y - Expand;
      X1     : constant Integer := Cmd.X + Cmd.W + Expand;
      Y1     : constant Integer := Cmd.Y + Cmd.H + Expand;
      Half_W : constant Integer := (if X1 >= X0 then (X1 - X0) / 2 else 0);
      Half_H : constant Integer := (if Y1 >= Y0 then (Y1 - Y0) / 2 else 0);
      R      : constant Integer :=
        Integer'Min (Integer (Cmd.Radius) + Integer (Expand), Integer'Min (Half_W, Half_H));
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
      return (Integer_64 (PX) - Integer_64 (CX)) * (Integer_64 (PX) - Integer_64 (CX))
           + (Integer_64 (PY) - Integer_64 (CY)) * (Integer_64 (PY) - Integer_64 (CY))
           <= Integer_64 (R) * Integer_64 (R);
   end Inside_RRect;

   function Inside_Circle (PX, PY : Coord; Cmd : Command; Expand : Stroke_Width := 0) return Boolean
     with Pre => True
   is
      R  : constant Integer_64 := Integer_64 (Cmd.Radius) + Integer_64 (Expand);
      DX : constant Integer_64 := Integer_64 (PX) - Integer_64 (Cmd.X);
      DY : constant Integer_64 := Integer_64 (PY) - Integer_64 (Cmd.Y);
   begin
      return R > 0 and then DX * DX + DY * DY <= R * R;
   end Inside_Circle;

   function Hit_Polyline (PX, PY : Coord; Cmd : Command; Half_W : Stroke_Width) return Boolean
     with Pre => True
   is
   begin
      if Cmd.Count < 2 or else Half_W = 0 then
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

   function Hit_Polygon_Outline (PX, PY : Coord; Cmd : Command; Half_W : Stroke_Width) return Boolean
     with Pre => True
   is
      J : Vertex_Index;
   begin
      if Inside_Polygon (PX, PY, Cmd) then
         return True;
      end if;
      if Cmd.Count < 3 or else Half_W = 0 then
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

   procedure Flat_Bounds
     (F                          : Flat_Path;
      Pad                        : Stroke_Width;
      Min_X, Min_Y, Max_X, Max_Y : out Bound_Coord)
     with Pre => Valid_Flat_Path (F)
   is
      Lo_X, Lo_Y, Hi_X, Hi_Y : Coord;
   begin
      if F.Point_Count = 0 then
         Min_X := 0; Min_Y := 0; Max_X := -1; Max_Y := -1;
         return;
      end if;
      Lo_X := F.Points (1).X;
      Hi_X := F.Points (1).X;
      Lo_Y := F.Points (1).Y;
      Hi_Y := F.Points (1).Y;
      for I in 2 .. F.Point_Count loop
         Lo_X := Coord'Min (Lo_X, F.Points (I).X);
         Hi_X := Coord'Max (Hi_X, F.Points (I).X);
         Lo_Y := Coord'Min (Lo_Y, F.Points (I).Y);
         Hi_Y := Coord'Max (Hi_Y, F.Points (I).Y);
      end loop;
      Min_X := Integer (Lo_X) - Integer (Pad);
      Min_Y := Integer (Lo_Y) - Integer (Pad);
      Max_X := Integer (Hi_X) + Integer (Pad);
      Max_Y := Integer (Hi_Y) + Integer (Pad);
   end Flat_Bounds;

   procedure Command_Bounds
     (Cmd                        : Command;
      Pad                        : Stroke_Width;
      Min_X, Min_Y, Max_X, Max_Y : out Bound_Coord)
   is
      Lo_X, Lo_Y, Hi_X, Hi_Y : Coord;
   begin
      case Cmd.Kind is
         when Shape_Polygon | Shape_Polyline =>
            if Cmd.Count = 0 then
               Min_X := 0; Min_Y := 0; Max_X := -1; Max_Y := -1;
               return;
            end if;
            Lo_X := Cmd.Verts (1).X;
            Hi_X := Cmd.Verts (1).X;
            Lo_Y := Cmd.Verts (1).Y;
            Hi_Y := Cmd.Verts (1).Y;
            for I in 2 .. Cmd.Count loop
               Lo_X := Coord'Min (Lo_X, Cmd.Verts (I).X);
               Hi_X := Coord'Max (Hi_X, Cmd.Verts (I).X);
               Lo_Y := Coord'Min (Lo_Y, Cmd.Verts (I).Y);
               Hi_Y := Coord'Max (Hi_Y, Cmd.Verts (I).Y);
            end loop;
            Min_X := Integer (Lo_X) - Integer (Pad);
            Min_Y := Integer (Lo_Y) - Integer (Pad);
            Max_X := Integer (Hi_X) + Integer (Pad);
            Max_Y := Integer (Hi_Y) + Integer (Pad);

         when Shape_RRect =>
            Min_X := Integer (Cmd.X) - Integer (Pad);
            Min_Y := Integer (Cmd.Y) - Integer (Pad);
            Max_X := Integer (Cmd.X) + Integer (Cmd.W) + Integer (Pad);
            Max_Y := Integer (Cmd.Y) + Integer (Cmd.H) + Integer (Pad);

         when Shape_Circle =>
            Min_X := Integer (Cmd.X) - Integer (Cmd.Radius) - Integer (Pad);
            Min_Y := Integer (Cmd.Y) - Integer (Cmd.Radius) - Integer (Pad);
            Max_X := Integer (Cmd.X) + Integer (Cmd.Radius) + Integer (Pad);
            Max_Y := Integer (Cmd.Y) + Integer (Cmd.Radius) + Integer (Pad);

         when Shape_Bezier_Fill | Shape_Bezier_Stroke =>
            Min_X := 0; Min_Y := 0; Max_X := -1; Max_Y := -1;
      end case;
   end Command_Bounds;

   function Sample_Color
     (Cmd                        : Command;
      FX, FY                     : Coord;
      Min_X, Min_Y, Max_X, Max_Y : Bound_Coord;
      Apply_Tint                 : Boolean;
      Tint                       : Color) return Color
   is
      Span, Pos, T : Integer;
   begin
      if Apply_Tint then
         return Tint;
      end if;
      if Cmd.Axis = Solid or else Cmd.C0 = Cmd.C1 then
         return Cmd.C0;
      end if;
      case Cmd.Axis is
         when Solid =>
            return Cmd.C0;
         when Vertical =>
            Span := Integer'Max (1, Max_Y - Min_Y);
            Pos  := Integer'Max (0, Integer'Min (Span, Integer (FY) - Min_Y));
         when Horizontal =>
            Span := Integer'Max (1, Max_X - Min_X);
            Pos  := Integer'Max (0, Integer'Min (Span, Integer (FX) - Min_X));
         when Diagonal =>
            Span := Integer'Max (1, (Max_X - Min_X) + (Max_Y - Min_Y));
            Pos  := Integer'Max (0, Integer'Min (Span, (Integer (FX) - Min_X) + (Integer (FY) - Min_Y)));
      end case;
      T := (Pos * 255) / Span;
      return Blend_RGB (Cmd.C1, Cmd.C0, Unsigned_8 (T));
   end Sample_Color;

   function Sub_Fixed (Pix : Natural; Sub : Natural; Edge : Positive) return Coord
     with Pre => Edge <= Max_Render_Edge and then Pix < Edge and then Sub <= 3
   is
      Val : constant Integer := (((Pix * 4 + Sub) * 2 + 1) * Design_Fixed) / (Edge * 8);
   begin
      return (if Val < Coord'First then Coord'First
              elsif Val > Coord'Last then Coord'Last
              else Coord (Val));
   end Sub_Fixed;

   function Eval_Pixel_Coverage
     (Cmd      : Command;
      F        : Flat_Path;
      Pad      : Stroke_Width;
      Underlay : Boolean;
      PX, PY   : Natural;
      Edge     : Positive) return Natural
     with Pre  => Valid_Flat_Path (F)
            and then Edge <= Max_Render_Edge
            and then PX < Edge
            and then PY < Edge,
          Post => Eval_Pixel_Coverage'Result <= 16
   is
      Count  : Natural := 0;
      FX, FY : Coord;
   begin
      for SY in 0 .. 3 loop
         pragma Loop_Invariant (Count <= SY * 4);
         FY := Sub_Fixed (PY, SY, Edge);
         for SX in 0 .. 3 loop
            pragma Loop_Invariant (Count <= SY * 4 + SX);
            FX := Sub_Fixed (PX, SX, Edge);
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
                  when Shape_Bezier_Fill =>
                     if Hit_Flat_Outline (FX, FY, F, Pad) then Count := Count + 1; end if;
                  when Shape_Bezier_Stroke =>
                     if Hit_Flat_Stroke (FX, FY, F, Pad, Force_Close => False) then Count := Count + 1; end if;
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
                  when Shape_Bezier_Fill =>
                     if Inside_Flat_Path (FX, FY, F) then Count := Count + 1; end if;
                  when Shape_Bezier_Stroke =>
                     if Hit_Flat_Stroke (FX, FY, F, Pad, Force_Close => False) then Count := Count + 1; end if;
               end case;
            end if;
         end loop;
      end loop;
      return Count;
   end Eval_Pixel_Coverage;

   procedure From_Commands
     (Commands : Command_Array;
      Program  : out Icon_Program;
      Ink      : Color   := Default_Ink;
      Tintable : Boolean := False)
   is
      N : Natural := 0;
   begin
      Program := Empty_Program;
      Program.Ink := Ink;
      Program.Tintable := Tintable;
      for I in Commands'Range loop
         pragma Loop_Invariant (N = I - Commands'First);
         pragma Loop_Invariant (N < Max_Commands);
         N := N + 1;
         Program.Cmds (N) := Commands (I);
      end loop;
      Program.Cmd_Count := N;
   end From_Commands;

   procedure Paint_Command_Flat
     (Cmd        : Command;
      Segs       : Path_Segment_Pool;
      Seg_Total  : Pool_Segment_Count;
      Edge       : Positive;
      Pixels     : in out Flat_Pixels;
      Ink        : Color;
      Apply_Tint : Boolean;
      Tint       : Color;
      Underlay   : Boolean)
     with Pre => Edge <= Max_Render_Edge
       and then Pixels'First = 0
       and then Pixels'Length >= Edge * Edge
   is
      Pad : constant Stroke_Width :=
        (if Underlay then Cmd.Silhouette / 2
         elsif Cmd.Kind in Shape_Polyline | Shape_Bezier_Stroke then Cmd.Width / 2
         else 0);
      Is_Bezier : constant Boolean :=
        Cmd.Kind in Shape_Bezier_Fill | Shape_Bezier_Stroke;
      F : Flat_Path := (others => <>);
      Min_X, Min_Y, Max_X, Max_Y : Bound_Coord;
      P_X0, P_Y0, P_X1, P_Y1 : Natural;
      Count : Natural;
      Cov, Eff_A : Unsigned_8;
      Col : Color;
      Idx : Natural;
   begin
      if Underlay and then Cmd.Silhouette = 0 then
         return;
      end if;
      if Is_Bezier then
         Flatten_Bezier (Cmd, Segs, Seg_Total, F);
         if F.Point_Count = 0 then
            return;
         end if;
         Flat_Bounds (F, Pad, Min_X, Min_Y, Max_X, Max_Y);
      else
         Command_Bounds (Cmd, Pad, Min_X, Min_Y, Max_X, Max_Y);
      end if;
      if Max_X < 0 or else Max_Y < 0
        or else Min_X > Design_Fixed or else Min_Y > Design_Fixed
        or else Max_X < Min_X or else Max_Y < Min_Y
      then
         return;
      end if;
      P_X0 := Natural (Integer'Max (0, Integer'Min (Edge - 1, (Min_X * Edge) / Design_Fixed - 1)));
      P_Y0 := Natural (Integer'Max (0, Integer'Min (Edge - 1, (Min_Y * Edge) / Design_Fixed - 1)));
      P_X1 := Natural (Integer'Max (0, Integer'Min (Edge - 1, (Max_X * Edge + Design_Fixed - 1) / Design_Fixed + 1)));
      P_Y1 := Natural (Integer'Max (0, Integer'Min (Edge - 1, (Max_Y * Edge + Design_Fixed - 1) / Design_Fixed + 1)));
      for PY in P_Y0 .. P_Y1 loop
         for PX in P_X0 .. P_X1 loop
            Count := Eval_Pixel_Coverage (Cmd, F, Pad, Underlay, PX, PY, Edge);
            if Count > 0 then
               Idx := PY * Edge + PX;
               Cov := Unsigned_8 ((Count * 255 + 8) / 16);
               if Underlay then
                  Pixels (Idx) := Composite_ARGB (Ink, Cov, Pixels (Idx));
               else
                  Eff_A := Unsigned_8 ((Unsigned_32 (Cov) * Unsigned_32 (Cmd.Alpha) + 127) / 255);
                  Col := Sample_Color
                    (Cmd, Sub_Fixed (PX, 1, Edge), Sub_Fixed (PY, 1, Edge),
                     Min_X, Min_Y, Max_X, Max_Y, Apply_Tint, Tint);
                  Pixels (Idx) := Composite_ARGB (Col, Eff_A, Pixels (Idx));
               end if;
            end if;
         end loop;
      end loop;
   end Paint_Command_Flat;

   procedure Rasterize_Core_Flat
     (Commands   : Command_Array;
      Segs       : Path_Segment_Pool;
      Seg_Total  : Pool_Segment_Count;
      Edge       : Positive;
      Pixels     : out Flat_Pixels;
      Ink        : Color;
      Apply_Tint : Boolean;
      Tint       : Color)
     with Pre => Edge <= Max_Render_Edge
       and then Pixels'First = 0
       and then Pixels'Length >= Edge * Edge
   is
   begin
      Pixels := [others => 0];
      for I in Commands'Range loop
         Paint_Command_Flat
           (Commands (I), Segs, Seg_Total, Edge, Pixels, Ink, Apply_Tint, Tint, Underlay => True);
      end loop;
      for I in Commands'Range loop
         Paint_Command_Flat
           (Commands (I), Segs, Seg_Total, Edge, Pixels, Ink, Apply_Tint, Tint, Underlay => False);
      end loop;
   end Rasterize_Core_Flat;

   procedure Rasterize_Flat
     (Program  : Icon_Program;
      Edge     : Positive;
      Pixels   : out Flat_Pixels;
      Use_Tint : Boolean := False;
      Tint     : Color   := 0)
   is
      Apply_Tint : constant Boolean := Use_Tint and then Program.Tintable;
   begin
      Rasterize_Core_Flat
        (Commands   => Program.Cmds (1 .. Program.Cmd_Count),
         Segs       => Program.Segs,
         Seg_Total  => Program.Seg_Total,
         Edge       => Edge,
         Pixels     => Pixels,
         Ink        => Program.Ink,
         Apply_Tint => Apply_Tint,
         Tint       => Tint);
   end Rasterize_Flat;

   procedure Rasterize_Grid
     (Program  : Icon_Program;
      Edge     : Positive;
      Pixels   : out Pixel_Grid;
      Use_Tint : Boolean := False;
      Tint     : Color   := 0)
   is
      Flat : Flat_Pixels (0 .. Edge * Edge - 1);
   begin
      Rasterize_Flat (Program, Edge, Flat, Use_Tint => Use_Tint, Tint => Tint);
      Pixels := [others => [others => 0]];
      for PY in 0 .. Edge - 1 loop
         for PX in 0 .. Edge - 1 loop
            Pixels (PY, PX) := Flat (PY * Edge + PX);
         end loop;
      end loop;
   end Rasterize_Grid;

   procedure Rasterize_Commands_Grid
     (Commands : Command_Array;
      Edge     : Positive;
      Pixels   : out Pixel_Grid;
      Ink      : Color := Default_Ink)
   is
      No_Segs : constant Path_Segment_Pool := [others => <>];
      Flat    : Flat_Pixels (0 .. Edge * Edge - 1);
   begin
      Rasterize_Core_Flat
        (Commands   => Commands,
         Segs       => No_Segs,
         Seg_Total  => 0,
         Edge       => Edge,
         Pixels     => Flat,
         Ink        => Ink,
         Apply_Tint => False,
         Tint       => 0);
      Pixels := [others => [others => 0]];
      for PY in 0 .. Edge - 1 loop
         for PX in 0 .. Edge - 1 loop
            Pixels (PY, PX) := Flat (PY * Edge + PX);
         end loop;
      end loop;
   end Rasterize_Commands_Grid;
end CuBit.CVIF;
