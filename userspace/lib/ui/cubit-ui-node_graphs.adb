------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  CuBit.UI.Node_Graphs - implementation
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces;
with System;
with CuBit.UI.Machined_LUTs;
with CuBit.UI.Vector_Icons;

package body CuBit.UI.Node_Graphs is
   use type System.Address;
   package LUT renames CuBit.UI.Machined_LUTs;
   package VI  renames CuBit.UI.Vector_Icons;

   function To_Screen (M : Node_Metrics; Local_R : Rect; Bounds : Rect) return Rect is
      SX1 : constant Integer := M.Screen_X + (Integer (Local_R.x) * Integer (M.Zoom_Num)) / Integer (M.Zoom_Den);
      SY1 : constant Integer := M.Screen_Y + (Integer (Local_R.y) * Integer (M.Zoom_Num)) / Integer (M.Zoom_Den);
      SX2 : constant Integer :=
        M.Screen_X + (Integer (Local_R.x + Local_R.w) * Integer (M.Zoom_Num) + Integer (M.Zoom_Den) - 1) / Integer (M.Zoom_Den);
      SY2 : constant Integer :=
        M.Screen_Y + (Integer (Local_R.y + Local_R.h) * Integer (M.Zoom_Num) + Integer (M.Zoom_Den) - 1) / Integer (M.Zoom_Den);
      CL  : constant Integer := Integer'Max (Integer (Bounds.x), SX1);
      CT  : constant Integer := Integer'Max (Integer (Bounds.y), SY1);
      CR  : constant Integer := Integer'Min (Integer (Bounds.x + Bounds.w), SX2);
      CB  : constant Integer := Integer'Min (Integer (Bounds.y + Bounds.h), SY2);
   begin
      if CL >= CR or else CT >= CB then
         return (others => 0);
      end if;
      return (x => Natural (CL), y => Natural (CT), w => Natural (CR - CL), h => Natural (CB - CT));
   end To_Screen;

   ---------------------------------------------------------------------------
   --  Color helpers
   ---------------------------------------------------------------------------
   function Is_Light (Colors : Theme) return Boolean is
      R : constant Interfaces.Unsigned_32 := (Interfaces.Unsigned_32 (Colors.panel) / 65536) mod 256;
   begin
      return R > 128;
   end Is_Light;

   function Tone_Accent (T : Node_Tone; Light : Boolean := False) return Color is
     (if Light then
        (case T is
            when Tone_Live    => 16#0C7D5A#,
            when Tone_Frozen  => 16#6C42BF#,
            when Tone_Input   => 16#09729B#,
            when Tone_Stale   => 16#B8640A#,
            when Tone_Stream  => 16#1D5FB8#,
            when Tone_Error   => 16#C0342D#,
            when Tone_Neutral => 16#495A6D#)
      else
        (case T is
            when Tone_Live    => 16#5FD6A8#,
            when Tone_Frozen  => 16#B189FA#,
            when Tone_Input   => 16#52C4E0#,
            when Tone_Stale   => 16#F5AE4E#,
            when Tone_Stream  => 16#64AAFA#,
            when Tone_Error   => 16#EC7D72#,
            when Tone_Neutral => 16#8A99AA#));

   function Tone_Header_Top (T : Node_Tone; Light : Boolean := False) return Color is
     (if Light then
        (case T is
            when Tone_Live    => 16#E2F4ED#,
            when Tone_Frozen  => 16#EFE8FA#,
            when Tone_Input   => 16#E0F1F8#,
            when Tone_Stale   => 16#FAF0DE#,
            when Tone_Stream  => 16#E3EEFA#,
            when Tone_Error   => 16#F9E4E5#,
            when Tone_Neutral => 16#E9EEF4#)
      else
        (case T is
            when Tone_Live    => 16#213837#,
            when Tone_Frozen  => 16#2E2642#,
            when Tone_Input   => 16#1B3345#,
            when Tone_Stale   => 16#3C2E1D#,
            when Tone_Stream  => 16#1E3046#,
            when Tone_Error   => 16#3D2227#,
            when Tone_Neutral => 16#26303D#));

   function Tone_Header_Bottom (T : Node_Tone; Light : Boolean := False) return Color is
     (if Light then
        (case T is
            when Tone_Live    => 16#CFE9DF#,
            when Tone_Frozen  => 16#E1D6F4#,
            when Tone_Input   => 16#CCE5F2#,
            when Tone_Stale   => 16#F2DFC2#,
            when Tone_Stream  => 16#D1E1F5#,
            when Tone_Error   => 16#F1D1D3#,
            when Tone_Neutral => 16#DBE3EC#)
      else
        (case T is
            when Tone_Live    => 16#192B2B#,
            when Tone_Frozen  => 16#221C32#,
            when Tone_Input   => 16#152736#,
            when Tone_Stale   => 16#2C2216#,
            when Tone_Stream  => 16#172436#,
            when Tone_Error   => 16#2D191D#,
            when Tone_Neutral => 16#1E2631#));

   function Tone_Body_Top (T : Node_Tone; Light : Boolean := False) return Color is
     (if Light then
        (case T is
            when Tone_Frozen  => 16#FAF9FE#,
            when Tone_Input   => 16#F8FCFE#,
            when Tone_Stale   => 16#FEFBF7#,
            when Tone_Error   => 16#FEF8F8#,
            when others       => 16#FAFBFD#)
      else
        (case T is
            when Tone_Frozen  => 16#1A1926#,
            when Tone_Input   => 16#16202A#,
            when Tone_Stale   => 16#1F1C18#,
            when Tone_Error   => 16#20181B#,
            when others       => 16#18202A#));

   function Tone_Body_Bottom (T : Node_Tone; Light : Boolean := False) return Color is
     (if Light then
        (case T is
            when Tone_Frozen  => 16#F2EFF9#,
            when Tone_Input   => 16#EFF6FA#,
            when Tone_Stale   => 16#F8F1E7#,
            when Tone_Error   => 16#F8EEEE#,
            when others       => 16#F2F5F9#)
      else
        (case T is
            when Tone_Frozen  => 16#151420#,
            when Tone_Input   => 16#121A23#,
            when Tone_Stale   => 16#191714#,
            when Tone_Error   => 16#191316#,
            when others       => 16#131A22#));

   ---------------------------------------------------------------------------
   --  Camera & coordinate transforms (unified on Zoom_To_Fraction rational)
   ---------------------------------------------------------------------------
   function World_To_Screen_X (V : Viewport; Bounds : Rect; WX : Integer) return Integer is
      N, D : Client_Canvas_Geometry.Component;
   begin
      Zoom_To_Fraction (V.Zoom, N, D);
      return Integer (Bounds.x) + V.Pan_X + (WX * Integer (N)) / Integer (D);
   end World_To_Screen_X;

   function World_To_Screen_Y (V : Viewport; Bounds : Rect; WY : Integer) return Integer is
      N, D : Client_Canvas_Geometry.Component;
   begin
      Zoom_To_Fraction (V.Zoom, N, D);
      return Integer (Bounds.y) + V.Pan_Y + (WY * Integer (N)) / Integer (D);
   end World_To_Screen_Y;

   function Screen_To_World_X (V : Viewport; Bounds : Rect; SX : Integer) return Integer is
      N, D : Client_Canvas_Geometry.Component;
   begin
      Zoom_To_Fraction (V.Zoom, N, D);
      return ((SX - Integer (Bounds.x) - V.Pan_X) * Integer (D)) / Integer (N);
   end Screen_To_World_X;

   function Screen_To_World_Y (V : Viewport; Bounds : Rect; SY : Integer) return Integer is
      N, D : Client_Canvas_Geometry.Component;
   begin
      Zoom_To_Fraction (V.Zoom, N, D);
      return ((SY - Integer (Bounds.y) - V.Pan_Y) * Integer (D)) / Integer (N);
   end Screen_To_World_Y;

   function Scale (V : Viewport; World_Size : Natural) return Natural is
      N, D : Client_Canvas_Geometry.Component;
   begin
      Zoom_To_Fraction (V.Zoom, N, D);
      return Natural'Max (1, (World_Size * Natural (N)) / Natural (D));
   end Scale;

   procedure Zoom_At
     (V             : in out Viewport;
      Bounds        : Rect;
      Cursor_X      : Natural;
      Cursor_Y      : Natural;
      Delta_Percent : Integer)
   is
      Old_Zoom : constant Integer := Integer (V.Zoom);
      Raw_New  : constant Integer := Old_Zoom + Delta_Percent;
      New_Zoom : constant Zoom_Percent :=
        Zoom_Percent (Integer'Max (Integer (Zoom_Percent'First),
                                   Integer'Min (Integer (Zoom_Percent'Last), Raw_New)));
      WX : constant Integer := Screen_To_World_X (V, Bounds, Integer (Cursor_X));
      WY : constant Integer := Screen_To_World_Y (V, Bounds, Integer (Cursor_Y));
      N, D : Client_Canvas_Geometry.Component;
   begin
      if Integer (New_Zoom) = Old_Zoom then
         return;
      end if;
      V.Zoom := New_Zoom;
      Zoom_To_Fraction (V.Zoom, N, D);
      V.Pan_X := Integer (Cursor_X) - Integer (Bounds.x) - (WX * Integer (N)) / Integer (D);
      V.Pan_Y := Integer (Cursor_Y) - Integer (Bounds.y) - (WY * Integer (N)) / Integer (D);
   end Zoom_At;

   procedure Fit_Bounds
     (V            : in out Viewport;
      Bounds       : Rect;
      Min_X, Min_Y : Integer;
      Max_X, Max_Y : Integer;
      Padding      : Natural := 32)
   is
      Span_W : constant Integer := Integer'Max (1, Max_X - Min_X);
      Span_H : constant Integer := Integer'Max (1, Max_Y - Min_Y);
      Avail_W : constant Integer := Integer'Max (64, Integer (Bounds.w) - 2 * Integer (Padding));
      Avail_H : constant Integer := Integer'Max (64, Integer (Bounds.h) - 2 * Integer (Padding));
      ZX : constant Integer := (Avail_W * 100) / Span_W;
      ZY : constant Integer := (Avail_H * 100) / Span_H;
      Chosen : constant Integer := Integer'Min (110, Integer'Min (ZX, ZY));
      Clamped : constant Zoom_Percent :=
        Zoom_Percent (Integer'Max (Integer (Zoom_Percent'First),
                                   Integer'Min (Integer (Zoom_Percent'Last), Chosen)));
      N, D : Client_Canvas_Geometry.Component;
      Scaled_W, Scaled_H : Integer;
   begin
      V.Zoom := Clamped;
      Zoom_To_Fraction (V.Zoom, N, D);
      Scaled_W := (Span_W * Integer (N)) / Integer (D);
      Scaled_H := (Span_H * Integer (N)) / Integer (D);
      V.Pan_X := (Integer (Bounds.w) - Scaled_W) / 2 - (Min_X * Integer (N)) / Integer (D);
      V.Pan_Y := (Integer (Bounds.h) - Scaled_H) / 2 - (Min_Y * Integer (N)) / Integer (D);
   end Fit_Bounds;

   ---------------------------------------------------------------------------
   --  Clipped fast antialiased pixel & subpixel Xiaolin Wu segment helpers
   ---------------------------------------------------------------------------
   FP_One : constant Integer := 256;

   procedure Blend_Clipped
     (C : Canvas; Bounds : Rect; X, Y : Integer; Col : Color; Alpha : Unsigned_8)
   is
   begin
      if Alpha > 0
        and then X >= Integer (Bounds.x) and then X < Integer (Bounds.x + Bounds.w)
        and then Y >= Integer (Bounds.y) and then Y < Integer (Bounds.y + Bounds.h)
      then
         Blend_Pixel (C, Natural (X), Natural (Y), Col, Alpha);
      end if;
   end Blend_Clipped;

   function Floor_Div_256 (V : Integer) return Integer is
     (if V >= 0 then V / 256 else -((-V + 255) / 256));

   function ISqrt (N : Integer_64) return Integer_64 is
      X, Y : Integer_64;
   begin
      if N <= 0 then
         return 0;
      end if;
      X := N;
      Y := (X + 1) / 2;
      while Y < X loop
         X := Y;
         Y := (X + N / X) / 2;
      end loop;
      return X;
   end ISqrt;

   --  Subpixel Xiaolin Wu antialiased segment in 1/256 px fixed-point coords.
   --  Slim (~1.15 px) by default; Wide = True renders a sleek ~1.7 px highlight wire.
   procedure Draw_AA_Segment
     (C           : Canvas;
      Bounds      : Rect;
      X0_FP       : Integer;
      Y0_FP       : Integer;
      X1_FP       : Integer;
      Y1_FP       : Integer;
      Col         : Color;
      Opacity     : Unsigned_8 := 255;
      Wide        : Boolean := False;
      Include_End : Boolean := False)
   is
      DX    : constant Integer := abs (X1_FP - X0_FP);
      DY    : constant Integer := abs (Y1_FP - Y0_FP);
      Min_X : constant Integer := Floor_Div_256 (Integer'Min (X0_FP, X1_FP)) - 2;
      Max_X : constant Integer := Floor_Div_256 (Integer'Max (X0_FP, X1_FP)) + 2;
      Min_Y : constant Integer := Floor_Div_256 (Integer'Min (Y0_FP, Y1_FP)) - 2;
      Max_Y : constant Integer := Floor_Div_256 (Integer'Max (Y0_FP, Y1_FP)) + 2;

      procedure Plot_Span (IX, IY, Frac : Integer; Horizontal : Boolean) is
         Op : constant Integer := Integer (Opacity);
         PX : constant Integer := (if Horizontal then 0 else 1);
         PY : constant Integer := (if Horizontal then 1 else 0);
      begin
         if not Wide then
            Blend_Clipped (C, Bounds, IX, IY, Col, Unsigned_8 ((Op * (255 - Frac)) / 255));
            Blend_Clipped (C, Bounds, IX + PX, IY + PY, Col, Unsigned_8 ((Op * Frac) / 255));
         else
            Blend_Clipped (C, Bounds, IX - PX, IY - PY, Col, Unsigned_8 ((Op * (255 - Frac)) / 640));
            Blend_Clipped (C, Bounds, IX, IY, Col, Unsigned_8 (Integer'Min (Op, (Op * (384 - Frac)) / 256)));
            Blend_Clipped (C, Bounds, IX + PX, IY + PY, Col, Unsigned_8 (Integer'Min (Op, (Op * (128 + Frac)) / 256)));
            Blend_Clipped (C, Bounds, IX + 2 * PX, IY + 2 * PY, Col, Unsigned_8 ((Op * Frac) / 640));
         end if;
      end Plot_Span;

      procedure Step_Axis (Maj0, Min0, Maj1, Min1 : Integer; Horizontal : Boolean) is
         A0 : constant Integer := (if Maj0 <= Maj1 then Maj0 else Maj1);
         B0 : constant Integer := (if Maj0 <= Maj1 then Min0 else Min1);
         A1 : constant Integer := (if Maj0 <= Maj1 then Maj1 else Maj0);
         B1 : constant Integer := (if Maj0 <= Maj1 then Min1 else Min0);
         DA : constant Integer_64 := Integer_64 (A1 - A0);
         DB : constant Integer_64 := Integer_64 (B1 - B0);
         S0 : constant Integer := Floor_Div_256 (A0 + 128);
         S1 : constant Integer := Floor_Div_256 (A1 + 128) - (if Include_End then 0 else 1);
      begin
         for Maj in S0 .. Integer'Max (S0, S1) loop
            declare
               M_FP : constant Integer := B0 + Integer ((Integer_64 (Maj * FP_One - A0) * DB) / DA);
               IM   : constant Integer := Floor_Div_256 (M_FP);
               Frac : constant Integer := M_FP - IM * FP_One;
            begin
               if Horizontal then Plot_Span (Maj, IM, Frac, True);
               else Plot_Span (IM, Maj, Frac, False); end if;
            end;
         end loop;
      end Step_Axis;
   begin
      if Max_X < Integer (Bounds.x) or else Min_X > Integer (Bounds.x + Bounds.w)
        or else Max_Y < Integer (Bounds.y) or else Min_Y > Integer (Bounds.y + Bounds.h)
      then
         return;
      end if;
      if DX = 0 and then DY = 0 then
         Blend_Clipped (C, Bounds, Floor_Div_256 (X0_FP), Floor_Div_256 (Y0_FP), Col, Opacity);
      elsif DX >= DY then
         Step_Axis (X0_FP, Y0_FP, X1_FP, Y1_FP, Horizontal => True);
      else
         Step_Axis (Y0_FP, X0_FP, Y1_FP, X1_FP, Horizontal => False);
      end if;
   end Draw_AA_Segment;

   ---------------------------------------------------------------------------
   --  Precision CAD drafting grid (minor dots + 5x5 major crosshairs, clipped)
   ---------------------------------------------------------------------------
   procedure Draw_Background (C : Canvas; Bounds : Rect; V : Viewport; Base, Grid, Major : Color) is
      Active     : constant Rect := Clamp_Rect (C, Bounds);
      Step_I     : constant Integer := Integer (Positive'Max (12, (24 * Natural (V.Zoom)) / 100));
      Major_Span : constant Integer := Step_I * 5;
      function Axis_Off (Pan : Integer) return Integer is (Pan mod Major_Span);
      function Axis_Start (B_Orig, A_Orig, Off : Integer) return Integer is
         Base_P : constant Integer := B_Orig + (Off mod Step_I);
      begin
         return (if Base_P < A_Orig - 2 then Base_P + ((A_Orig - 2 - Base_P + Step_I - 1) / Step_I) * Step_I else Base_P);
      end Axis_Start;
      Off_X   : constant Integer := Axis_Off (V.Pan_X);
      Off_Y   : constant Integer := Axis_Off (V.Pan_Y);
      Start_Y : constant Integer := Axis_Start (Integer (Bounds.y), Integer (Active.y), Off_Y);
      GX      : Integer := Axis_Start (Integer (Bounds.x), Integer (Active.x), Off_X);
      GY      : Integer;
   begin
      if Is_Empty (Active) then return; end if;
      Fill_Rect (C, Active, Base);
      while GX < Integer (Active.x + Active.w) + 2 loop
         declare
            Is_Major_X : constant Boolean := ((GX - Integer (Bounds.x) - Off_X) mod Major_Span) = 0;
         begin
            GY := Start_Y;
            while GY < Integer (Active.y + Active.h) + 2 loop
               if Is_Major_X and then ((GY - Integer (Bounds.y) - Off_Y) mod Major_Span) = 0 then
                  --  Precision CAD crosshair (+) at major intersections
                  Blend_Clipped (C, Active, GX, GY, Major, 225);
                  Blend_Clipped (C, Active, GX - 1, GY, Major, 145);
                  Blend_Clipped (C, Active, GX + 1, GY, Major, 145);
                  Blend_Clipped (C, Active, GX, GY - 1, Major, 145);
                  Blend_Clipped (C, Active, GX, GY + 1, Major, 145);
                  if V.Zoom >= 80 then
                     Blend_Clipped (C, Active, GX - 2, GY, Major, 64);
                     Blend_Clipped (C, Active, GX + 2, GY, Major, 64);
                     Blend_Clipped (C, Active, GX, GY - 2, Major, 64);
                     Blend_Clipped (C, Active, GX, GY + 2, Major, 64);
                  end if;
               elsif V.Zoom >= 70
                 and then GX >= Integer (Active.x) and then GX < Integer (Active.x + Active.w)
                 and then GY >= Integer (Active.y) and then GY < Integer (Active.y + Active.h)
               then
                  Set_Pixel (C, Natural (GX), Natural (GY), Grid);
               end if;
               GY := GY + Step_I;
            end loop;
         end;
         GX := GX + Step_I;
      end loop;
   end Draw_Background;

   ---------------------------------------------------------------------------
   --  Precomputed soft penumbra drop shadow (zero float, clipped, zero overdraw)
   ---------------------------------------------------------------------------
   procedure Draw_Soft_Node_Shadow
     (C        : Canvas;
      Active   : Rect;
      FX, FY   : Integer;
      FW, FH   : Natural;
      Light    : Boolean;
      Selected : Boolean)
   is
      Spread : constant Positive := LUT.Inactive_Shadow_Spread;
      DY     : constant Natural := (if Selected then 3 else LUT.Inactive_Shadow_Offset_Y);
      Peak   : constant Unsigned_8 :=
        (if Selected then (if Light then 68 else 132)
         else (if Light then 44 else 92));
      S_Col  : constant Color := 16#0A1018#;
      RX1    : constant Integer := FX + Integer (FW) - 1;
      BY1    : constant Integer := FY + Integer (FH) - 1;
      RY0    : constant Integer := FY + Integer (DY);
      RY1    : constant Integer := RY0 + Integer (FH) - 1;
      OX0    : constant Integer := Integer'Max (Integer (Active.x), FX - Spread);
      OY0    : constant Integer := Integer'Max (Integer (Active.y), RY0 - Spread);
      OX1    : constant Integer := Integer'Min (Integer (Active.x + Active.w) - 1, RX1 + Spread);
      OY1    : constant Integer := Integer'Min (Integer (Active.y + Active.h) - 1, RY1 + Spread);

      procedure Blend_Band (X0, Y0, X1, Y1 : Integer) is
         CX0 : constant Integer := Integer'Max (OX0, X0);
         CY0 : constant Integer := Integer'Max (OY0, Y0);
         CX1 : constant Integer := Integer'Min (OX1, X1);
         CY1 : constant Integer := Integer'Min (OY1, Y1);
         DX_Out, DY_Out : Integer;
         Norm, A : Unsigned_8;
      begin
         if CX0 > CX1 or else CY0 > CY1 then
            return;
         end if;
         for PY in CY0 .. CY1 loop
            if PY < RY0 then DY_Out := RY0 - PY;
            elsif PY > RY1 then DY_Out := PY - RY1;
            else DY_Out := 0; end if;
            for PX in CX0 .. CX1 loop
               if PX < FX then DX_Out := FX - PX;
               elsif PX > RX1 then DX_Out := PX - RX1;
               else DX_Out := 0; end if;
               if DX_Out = 0 and then DY_Out > 0 and then DY_Out <= Spread then
                  Norm := LUT.Shadow_Edge_Alpha (False, DY_Out - 1);
               elsif DY_Out = 0 and then DX_Out > 0 and then DX_Out <= Spread then
                  Norm := LUT.Shadow_Edge_Alpha (False, DX_Out - 1);
               elsif DX_Out > 0 and then DY_Out > 0 and then DX_Out <= Spread and then DY_Out <= Spread then
                  Norm := LUT.Shadow_Corner_Alpha (False, DY_Out - 1, DX_Out - 1);
               else
                  Norm := 0;
               end if;
               A := LUT.Scale_Alpha (Norm, Peak);
               if A > 0 then
                  Blend_Pixel (C, Natural (PX), Natural (PY), S_Col, A);
               end if;
            end loop;
         end loop;
      end Blend_Band;
   begin
      if Is_Empty (Active) or else FW = 0 or else FH = 0 or else OX0 > OX1 or else OY0 > OY1 then
         return;
      end if;
      --  4 disjoint exterior bands: zero interior pixels visited!
      Blend_Band (OX0, OY0, OX1, FY - 1);           --  top strip above node
      Blend_Band (OX0, BY1 + 1, OX1, OY1);          --  bottom strip below node
      Blend_Band (OX0, FY, FX - 1, BY1);            --  left strip beside node
      Blend_Band (RX1 + 1, FY, OX1, BY1);           --  right strip beside node
   end Draw_Soft_Node_Shadow;

   ---------------------------------------------------------------------------
   --  CVIF pure-Ada 4x4 supersampled vector icons for Node_Graphs headers & tools
   --  Cached by (Kind, Edge, Accent, Light) in a small fixed BSS table so
   --  repeated/subsequent frames blit in ~2 us with zero heap allocation.
   ---------------------------------------------------------------------------
   function Mix_Color (A, B : Color; Num_A, Den : Positive) return Color;

   Max_Cached_Edge : constant := 16;
   Cache_Slots     : constant := 64;
   subtype Cache_Index is Positive range 1 .. Cache_Slots;
   type Icon_Cache_Entry is record
      Valid  : Boolean := False;
      Kind   : Node_Icon := Icon_Live;
      Edge   : Positive range 4 .. Max_Cached_Edge := 12;
      Accent : Color := 0;
      Light  : Boolean := False;
      Pixels : ARGB_Bitmap (0 .. Max_Cached_Edge - 1, 0 .. Max_Cached_Edge - 1) :=
        [others => [others => 0]];
   end record;
   Icon_Cache : array (Cache_Index) of Icon_Cache_Entry;

   procedure Draw_Icon_CVIF
     (C      : Canvas;
      R      : Rect;
      Kind   : Node_Icon;
      Accent : Color;
      Light  : Boolean)
   is
      Edge : constant Natural := Natural'Min (R.w, R.h);
      X0   : constant Natural := R.x + (R.w - Edge) / 2;
      Y0   : constant Natural := R.y + (R.h - Edge) / 2;

      procedure Blit_Cached (Slot : Cache_Index) is
         P : Unsigned_32;
         A : Unsigned_8;
      begin
         for PY in 0 .. Edge - 1 loop
            for PX in 0 .. Edge - 1 loop
               P := Icon_Cache (Slot).Pixels (PY, PX);
               A := Unsigned_8 (Shift_Right (P, 24) and 16#FF#);
               if A = 255 then
                  Set_Pixel (C, X0 + PX, Y0 + PY, Color (P and 16#00FF_FFFF#));
               elsif A > 0 then
                  Blend_Pixel (C, X0 + PX, Y0 + PY, Color (P and 16#00FF_FFFF#), A);
               end if;
            end loop;
         end loop;
      end Blit_Cached;

      procedure Emit (Cmds : VI.Command_Array; Ink_Col : Color) is
      begin
         if Edge <= Max_Cached_Edge then
            declare
               Hash : constant Unsigned_32 :=
                 Unsigned_32 (Node_Icon'Pos (Kind)) * 31
                 + Unsigned_32 (Edge) * 7
                 + (if Light then 1 else 0)
                 + (Unsigned_32 (Accent) xor Shift_Right (Unsigned_32 (Accent), 8));
               Slot : constant Cache_Index := Cache_Index ((Hash mod Cache_Slots) + 1);
               Buf  : ARGB_Bitmap (0 .. Edge - 1, 0 .. Edge - 1);
            begin
               VI.Rasterize (Cmds, Edge, Buf, Ink => Ink_Col);
               Icon_Cache (Slot).Valid  := True;
               Icon_Cache (Slot).Kind   := Kind;
               Icon_Cache (Slot).Edge   := Edge;
               Icon_Cache (Slot).Accent := Accent;
               Icon_Cache (Slot).Light  := Light;
               for PY in 0 .. Edge - 1 loop
                  for PX in 0 .. Edge - 1 loop
                     Icon_Cache (Slot).Pixels (PY, PX) := Buf (PY, PX);
                  end loop;
               end loop;
               Blit_Cached (Slot);
            end;
         else
            VI.Draw_Icon (C, R, Cmds, Ink => Ink_Col);
         end if;
      end Emit;

      function U (V : Integer) return VI.Coord is (VI.Coord (V * VI.Unit_Scale));
      function Pt (X, Y : Integer) return VI.Point is ((X => U (X), Y => U (Y)));
      function Poly
        (Verts : VI.Vertex_Array; Count : VI.Vertex_Count;
         C0, C1 : Color; Axis : VI.Gradient_Axis := VI.Diagonal;
         Sil : VI.Stroke_Width := 12) return VI.Command
      is
        ((Kind => VI.Shape_Polygon, Count => Count, Verts => Verts,
          C0 => C0, C1 => C1, Axis => Axis, Alpha => 255, Silhouette => Sil, others => <>));
      function RRect
        (X, Y, W, H, Rad : Integer; C0, C1 : Color;
         Axis : VI.Gradient_Axis := VI.Vertical;
         Sil : VI.Stroke_Width := 10) return VI.Command
      is
        ((Kind => VI.Shape_RRect, X => U (X), Y => U (Y), W => U (W), H => U (H),
          Radius => Natural (Rad * VI.Unit_Scale), C0 => C0, C1 => C1,
          Axis => Axis, Alpha => 255, Silhouette => Sil, others => <>));
      function Circ
        (CX, CY, Rad : Integer; C0, C1 : Color;
         Axis : VI.Gradient_Axis := VI.Diagonal;
         Sil : VI.Stroke_Width := 10) return VI.Command
      is
        ((Kind => VI.Shape_Circle, X => U (CX), Y => U (CY),
          Radius => Natural (Rad * VI.Unit_Scale), C0 => C0, C1 => C1,
          Axis => Axis, Alpha => 255, Silhouette => Sil, others => <>));
      function Line
        (Verts : VI.Vertex_Array; Count : VI.Vertex_Count;
         W_Px : Positive; Col : Color; Sil : VI.Stroke_Width := 0) return VI.Command
      is
        ((Kind => VI.Shape_Polyline, Count => Count, Verts => Verts,
          Width => VI.Stroke_Width (W_Px * VI.Unit_Scale), C0 => Col, C1 => Col,
          Alpha => 255, Silhouette => Sil, others => <>));

      Hi        : constant Color := Mix_Color (16#FFFFFF#, Accent, (if Light then 35 else 42), 100);
      Lo        : constant Color := Mix_Color (16#101820#, Accent, (if Light then 16 else 24), 100);
      Metal_Top : constant Color := (if Light then 16#5C7088# else 16#EDF4FC#);
      Metal_Bot : constant Color := (if Light then 16#36475C# else 16#A9BDD2#);
      Track_C   : constant Color := (if Light then 16#8A9BB0# else 16#4F647B#);
      Bezel_Top : constant Color := (if Light then 16#3D4E63# else 16#263344#);
      Bezel_Bot : constant Color := (if Light then 16#253242# else 16#151D28#);
      Ink_Col   : constant Color := (if Light then 16#1B2734# else 16#0C131B#);
   begin
      if Edge < 4 then
         return;
      end if;
      --  Fast path: direct blit from fixed-size CVIF raster cache!
      if Edge <= Max_Cached_Edge then
         declare
            Hash : constant Unsigned_32 :=
              Unsigned_32 (Node_Icon'Pos (Kind)) * 31
              + Unsigned_32 (Edge) * 7
              + (if Light then 1 else 0)
              + (Unsigned_32 (Accent) xor Shift_Right (Unsigned_32 (Accent), 8));
            Slot : constant Cache_Index := Cache_Index ((Hash mod Cache_Slots) + 1);
         begin
            if Icon_Cache (Slot).Valid
              and then Icon_Cache (Slot).Kind = Kind
              and then Icon_Cache (Slot).Edge = Edge
              and then Icon_Cache (Slot).Accent = Accent
              and then Icon_Cache (Slot).Light = Light
            then
               Blit_Cached (Slot);
               return;
            end if;
         end;
      end if;
      case Kind is
         when Icon_Live =>
            --  Precision faceted lightning bolt (vertical energy gradient + slate silhouette)
            declare
               V : constant VI.Vertex_Array :=
                 (1 => Pt (27, 3),  2 => Pt (10, 26), 3 => Pt (23, 26),
                  4 => Pt (18, 45), 5 => Pt (38, 20), 6 => Pt (25, 20),
                  others => (0, 0));
               Cmds : constant VI.Command_Array := (1 => Poly (V, 6, Hi, Lo, VI.Vertical, Sil => 14));
            begin
               Emit (Cmds, Ink_Col);
            end;

         when Icon_Frozen =>
            --  Machined hexagonal crystal star with faceted center gem
            declare
               A1 : constant VI.Vertex_Array := (1 => Pt (24, 5),  2 => Pt (24, 43), others => (0, 0));
               A2 : constant VI.Vertex_Array := (1 => Pt (7, 15),  2 => Pt (41, 33), others => (0, 0));
               A3 : constant VI.Vertex_Array := (1 => Pt (41, 15), 2 => Pt (7, 33),  others => (0, 0));
               Gem : constant VI.Vertex_Array :=
                 (1 => Pt (24, 15), 2 => Pt (33, 24), 3 => Pt (24, 33), 4 => Pt (15, 24), others => (0, 0));
               Cmds : constant VI.Command_Array :=
                 (1 => Line (A1, 2, 5, Accent, Sil => 8),
                  2 => Line (A2, 2, 4, Metal_Top, Sil => 6),
                  3 => Line (A3, 2, 4, Metal_Top, Sil => 6),
                  4 => Poly (Gem, 4, Hi, Lo, VI.Diagonal, Sil => 10));
            begin
               Emit (Cmds, Ink_Col);
            end;

         when Icon_Stale | Icon_Run =>
            --  Beveled precision play triangle
            declare
               V : constant VI.Vertex_Array :=
                 (1 => Pt (11, 6), 2 => Pt (40, 24), 3 => Pt (11, 42), others => (0, 0));
               Cmds : constant VI.Command_Array := (1 => Poly (V, 3, Hi, Lo, VI.Vertical, Sil => 14));
            begin
               Emit (Cmds, Ink_Col);
            end;

         when Icon_Input =>
            --  Precision dual studio fader tracks with beveled machined sliders
            declare
               Cmds : constant VI.Command_Array :=
                 (1 => RRect (4, 11, 40, 6, 3, Track_C, Track_C, VI.Vertical, Sil => 6),
                  2 => RRect (4, 31, 40, 6, 3, Track_C, Track_C, VI.Vertical, Sil => 6),
                  3 => RRect (24, 5, 13, 18, 4, Hi, Lo, VI.Vertical, Sil => 12),
                  4 => RRect (10, 25, 13, 18, 4, Metal_Top, Metal_Bot, VI.Vertical, Sil => 12));
            begin
               Emit (Cmds, Ink_Col);
            end;

         when Icon_Table =>
            --  Machined data grid slab (accent header cap + clean cell rows)
            declare
               Cmds : constant VI.Command_Array :=
                 (1 => RRect (4, 5, 40, 38, 5, Bezel_Top, Bezel_Bot, VI.Vertical, Sil => 12),
                  2 => RRect (7, 8, 34, 10, 3, Hi, Lo, VI.Vertical, Sil => 0),
                  3 => RRect (7, 21, 15, 7, 2, Metal_Top, Metal_Bot, VI.Vertical, Sil => 0),
                  4 => RRect (25, 21, 16, 7, 2, Track_C, Track_C, VI.Vertical, Sil => 0),
                  5 => RRect (7, 31, 15, 7, 2, Metal_Top, Metal_Bot, VI.Vertical, Sil => 0),
                  6 => RRect (25, 31, 16, 7, 2, Track_C, Track_C, VI.Vertical, Sil => 0));
            begin
               Emit (Cmds, Ink_Col);
            end;

         when Icon_Edit =>
            --  Crisp diagonal drafting stylus with ferrule & sharp nib
            declare
               Body_V : constant VI.Vertex_Array :=
                 (1 => Pt (30, 8), 2 => Pt (40, 18), 3 => Pt (19, 39), 4 => Pt (9, 29), others => (0, 0));
               Cap_V : constant VI.Vertex_Array :=
                 (1 => Pt (34, 4), 2 => Pt (44, 14), 3 => Pt (39, 19), 4 => Pt (29, 9), others => (0, 0));
               Nib_V : constant VI.Vertex_Array :=
                 (1 => Pt (9, 29), 2 => Pt (19, 39), 3 => Pt (5, 43), others => (0, 0));
               Cmds : constant VI.Command_Array :=
                 (1 => Poly (Body_V, 4, Hi, Lo, VI.Diagonal, Sil => 12),
                  2 => Poly (Cap_V, 4, Metal_Top, Metal_Bot, VI.Diagonal, Sil => 10),
                  3 => Poly (Nib_V, 3, Metal_Top, Metal_Bot, VI.Diagonal, Sil => 10));
            begin
               Emit (Cmds, Ink_Col);
            end;

         when Icon_Filter =>
            --  Tapered machined funnel
            declare
               V : constant VI.Vertex_Array :=
                 (1 => Pt (5, 7),  2 => Pt (43, 7),  3 => Pt (43, 13),
                  4 => Pt (29, 27), 5 => Pt (29, 42), 6 => Pt (19, 38),
                  7 => Pt (19, 27), 8 => Pt (5, 13),  others => (0, 0));
               Cmds : constant VI.Command_Array := (1 => Poly (V, 8, Hi, Lo, VI.Vertical, Sil => 12));
            begin
               Emit (Cmds, Ink_Col);
            end;

         when Icon_Process =>
            --  Anodized mini console slab with crisp >_ prompt
            declare
               Chev : constant VI.Vertex_Array :=
                 (1 => Pt (12, 15), 2 => Pt (22, 24), 3 => Pt (12, 33), others => (0, 0));
               Cmds : constant VI.Command_Array :=
                 (1 => RRect (4, 6, 40, 36, 6, Bezel_Top, Bezel_Bot, VI.Vertical, Sil => 12),
                  2 => Line (Chev, 3, 5, Accent, Sil => 0),
                  3 => RRect (24, 30, 14, 5, 2, Metal_Top, Metal_Bot, VI.Vertical, Sil => 0));
            begin
               Emit (Cmds, Ink_Col);
            end;

         when Icon_Stream =>
            --  Twin smooth signal waveforms
            declare
               W1 : constant VI.Vertex_Array :=
                 (1 => Pt (5, 19), 2 => Pt (16, 10), 3 => Pt (30, 22), 4 => Pt (43, 12), others => (0, 0));
               W2 : constant VI.Vertex_Array :=
                 (1 => Pt (5, 36), 2 => Pt (16, 27), 3 => Pt (30, 39), 4 => Pt (43, 29), others => (0, 0));
               Cmds : constant VI.Command_Array :=
                 (1 => Line (W1, 4, 6, Accent, Sil => 8),
                  2 => Line (W2, 4, 5, Metal_Top, Sil => 6));
            begin
               Emit (Cmds, Ink_Col);
            end;

         when Icon_Error =>
            --  Faceted alert diamond with precision exclamation mark
            declare
               Dia : constant VI.Vertex_Array :=
                 (1 => Pt (24, 4), 2 => Pt (44, 24), 3 => Pt (24, 44), 4 => Pt (4, 24), others => (0, 0));
               Cmds : constant VI.Command_Array :=
                 (1 => Poly (Dia, 4, Hi, Lo, VI.Vertical, Sil => 12),
                  2 => RRect (21, 13, 6, 14, 2, 16#FFFFFF#, 16#E8F0F8#, VI.Vertical, Sil => 0),
                  3 => Circ (24, 34, 3, 16#FFFFFF#, 16#E8F0F8#, VI.Vertical, Sil => 0));
            begin
               Emit (Cmds, Ink_Col);
            end;

         when Icon_Tidy =>
            --  Aligned 3-node DAG schematic with connecting wire
            declare
               Wire : constant VI.Vertex_Array :=
                 (1 => Pt (17, 24), 2 => Pt (28, 14), others => (0, 0));
               Wire2 : constant VI.Vertex_Array :=
                 (1 => Pt (17, 24), 2 => Pt (28, 34), others => (0, 0));
               Cmds : constant VI.Command_Array :=
                 (1 => Line (Wire, 2, 4, Track_C, Sil => 0),
                  2 => Line (Wire2, 2, 4, Track_C, Sil => 0),
                  3 => RRect (4, 16, 14, 16, 4, Hi, Lo, VI.Vertical, Sil => 10),
                  4 => RRect (27, 6, 17, 14, 4, Metal_Top, Metal_Bot, VI.Vertical, Sil => 10),
                  5 => RRect (27, 28, 17, 14, 4, Metal_Top, Metal_Bot, VI.Vertical, Sil => 10));
            begin
               Emit (Cmds, Ink_Col);
            end;

         when Icon_Zoom_In | Icon_Add =>
            declare
               Cmds : constant VI.Command_Array :=
                 (1 => RRect (20, 7, 8, 34, 3, Hi, Lo, VI.Vertical, Sil => 8),
                  2 => RRect (7, 20, 34, 8, 3, Hi, Lo, VI.Vertical, Sil => 8));
            begin
               Emit (Cmds, Ink_Col);
            end;

         when Icon_Zoom_Out =>
            --  Bold 9-unit bar stays razor-crisp even at 50% zoom
            declare
               Cmds : constant VI.Command_Array :=
                 (1 => RRect (7, 19, 34, 10, 3, Hi, Lo, VI.Vertical, Sil => 8));
            begin
               Emit (Cmds, Ink_Col);
            end;

         when Icon_Fit =>
            --  Four CAD viewport reticle corners + center target
            declare
               TL : constant VI.Vertex_Array := (1 => Pt (7, 17), 2 => Pt (7, 7), 3 => Pt (17, 7), others => (0, 0));
               TR : constant VI.Vertex_Array := (1 => Pt (31, 7), 2 => Pt (41, 7), 3 => Pt (41, 17), others => (0, 0));
               BL : constant VI.Vertex_Array := (1 => Pt (7, 31), 2 => Pt (7, 41), 3 => Pt (17, 41), others => (0, 0));
               BR : constant VI.Vertex_Array := (1 => Pt (31, 41), 2 => Pt (41, 41), 3 => Pt (41, 31), others => (0, 0));
               Cmds : constant VI.Command_Array :=
                 (1 => Line (TL, 3, 5, Accent, Sil => 6),
                  2 => Line (TR, 3, 5, Accent, Sil => 6),
                  3 => Line (BL, 3, 5, Accent, Sil => 6),
                  4 => Line (BR, 3, 5, Accent, Sil => 6),
                  5 => RRect (17, 17, 14, 14, 3, Metal_Top, Metal_Bot, VI.Diagonal, Sil => 8));
            begin
               Emit (Cmds, Ink_Col);
            end;

         when Icon_Pin =>
            --  Machined pushpin (rounded head + metallic flange + tapered needle)
            declare
               Needle : constant VI.Vertex_Array :=
                 (1 => Pt (21, 27), 2 => Pt (27, 27), 3 => Pt (24, 44), others => (0, 0));
               Cmds : constant VI.Command_Array :=
                 (1 => Poly (Needle, 3, Metal_Top, Metal_Bot, VI.Vertical, Sil => 8),
                  2 => RRect (15, 6, 18, 15, 4, Hi, Lo, VI.Vertical, Sil => 10),
                  3 => RRect (10, 20, 28, 7, 3, Metal_Top, Metal_Bot, VI.Vertical, Sil => 10));
            begin
               Emit (Cmds, Ink_Col);
            end;

         when Icon_Sort_Asc =>
            declare
               V : constant VI.Vertex_Array :=
                 (1 => Pt (24, 12), 2 => Pt (40, 34), 3 => Pt (8, 34), others => (0, 0));
               Cmds : constant VI.Command_Array := (1 => Poly (V, 3, Hi, Lo, VI.Vertical, Sil => 8));
            begin
               Emit (Cmds, Ink_Col);
            end;

         when Icon_Sort_Desc =>
            declare
               V : constant VI.Vertex_Array :=
                 (1 => Pt (8, 14), 2 => Pt (40, 14), 3 => Pt (24, 36), others => (0, 0));
               Cmds : constant VI.Command_Array := (1 => Poly (V, 3, Hi, Lo, VI.Vertical, Sil => 8));
            begin
               Emit (Cmds, Ink_Col);
            end;

         when Icon_Expand =>
            --  Diagonal opposing expand arrows
            declare
               S1 : constant VI.Vertex_Array := (1 => Pt (38, 10), 2 => Pt (26, 22), others => (0, 0));
               S2 : constant VI.Vertex_Array := (1 => Pt (10, 38), 2 => Pt (22, 26), others => (0, 0));
               A1 : constant VI.Vertex_Array :=
                 (1 => Pt (24, 7), 2 => Pt (41, 7), 3 => Pt (41, 24), others => (0, 0));
               A2 : constant VI.Vertex_Array :=
                 (1 => Pt (7, 24), 2 => Pt (7, 41), 3 => Pt (24, 41), others => (0, 0));
               Cmds : constant VI.Command_Array :=
                 (1 => Line (S1, 2, 5, Metal_Top, Sil => 6),
                  2 => Line (S2, 2, 5, Metal_Top, Sil => 6),
                  3 => Poly (A1, 3, Hi, Lo, VI.Diagonal, Sil => 8),
                  4 => Poly (A2, 3, Hi, Lo, VI.Diagonal, Sil => 8));
            begin
               Emit (Cmds, Ink_Col);
            end;

         when Icon_Delete =>
            --  Crisp anti-aliased precision X
            declare
               D1 : constant VI.Vertex_Array := (1 => Pt (10, 10), 2 => Pt (38, 38), others => (0, 0));
               D2 : constant VI.Vertex_Array := (1 => Pt (38, 10), 2 => Pt (10, 38), others => (0, 0));
               Cmds : constant VI.Command_Array :=
                 (1 => Line (D1, 2, 7, Accent, Sil => 8),
                  2 => Line (D2, 2, 7, Accent, Sil => 8));
            begin
               Emit (Cmds, Ink_Col);
            end;

         when Icon_Undo =>
            --  Crisp curved return arrow
            declare
               Arc : constant VI.Vertex_Array :=
                 (1 => Pt (15, 17), 2 => Pt (34, 17), 3 => Pt (39, 23),
                  4 => Pt (39, 32), 5 => Pt (33, 37), 6 => Pt (18, 37), others => (0, 0));
               Head : constant VI.Vertex_Array :=
                 (1 => Pt (6, 17), 2 => Pt (20, 6), 3 => Pt (20, 28), others => (0, 0));
               Cmds : constant VI.Command_Array :=
                 (1 => Line (Arc, 6, 6, Accent, Sil => 8),
                  2 => Poly (Head, 3, Hi, Lo, VI.Vertical, Sil => 8));
            begin
               Emit (Cmds, Ink_Col);
            end;

         when Icon_Shield =>
            declare
               Sh : constant VI.Vertex_Array :=
                 (1 => Pt (24, 4), 2 => Pt (41, 11), 3 => Pt (39, 28),
                  4 => Pt (24, 44), 5 => Pt (9, 28), 6 => Pt (7, 11), others => (0, 0));
               Cmds : constant VI.Command_Array :=
                 (1 => Poly (Sh, 6, Hi, Lo, VI.Vertical, Sil => 12),
                  2 => RRect (21, 14, 6, 16, 2, Metal_Top, Metal_Bot, VI.Vertical, Sil => 0));
            begin
               Emit (Cmds, Ink_Col);
            end;

         when Icon_Lock =>
            declare
               Shackle : constant VI.Vertex_Array :=
                 (1 => Pt (15, 22), 2 => Pt (15, 11), 3 => Pt (24, 6),
                  4 => Pt (33, 11), 5 => Pt (33, 22), others => (0, 0));
               Cmds : constant VI.Command_Array :=
                 (1 => Line (Shackle, 5, 5, Metal_Top, Sil => 8),
                  2 => RRect (9, 21, 30, 22, 5, Hi, Lo, VI.Vertical, Sil => 12),
                  3 => Circ (24, 32, 4, Bezel_Bot, Bezel_Bot, VI.Solid, Sil => 0));
            begin
               Emit (Cmds, Ink_Col);
            end;

         when Icon_Globe =>
            declare
               Eq : constant VI.Vertex_Array := (1 => Pt (8, 24), 2 => Pt (40, 24), others => (0, 0));
               Me : constant VI.Vertex_Array := (1 => Pt (24, 8), 2 => Pt (24, 40), others => (0, 0));
               Cmds : constant VI.Command_Array :=
                 (1 => Circ (24, 24, 18, Hi, Lo, VI.Diagonal, Sil => 12),
                  2 => Line (Eq, 2, 4, Metal_Top, Sil => 0),
                  3 => Line (Me, 2, 4, Metal_Top, Sil => 0));
            begin
               Emit (Cmds, Ink_Col);
            end;

         when Icon_Key =>
            declare
               Cmds : constant VI.Command_Array :=
                 (1 => Circ (15, 24, 10, Hi, Lo, VI.Diagonal, Sil => 10),
                  2 => Circ (15, 24, 4, Bezel_Bot, Bezel_Bot, VI.Solid, Sil => 0),
                  3 => RRect (23, 21, 20, 6, 2, Hi, Lo, VI.Vertical, Sil => 8),
                  4 => RRect (36, 26, 5, 8, 2, Hi, Lo, VI.Vertical, Sil => 6),
                  5 => RRect (29, 26, 4, 6, 1, Hi, Lo, VI.Vertical, Sil => 6));
            begin
               Emit (Cmds, Ink_Col);
            end;
      end case;
   end Draw_Icon_CVIF;

   procedure Draw_Icon
     (C      : Canvas;
      X, Y   : Natural;
      Kind   : Node_Icon;
      Accent : Color)
   is
      R : constant Unsigned_32 := (Unsigned_32 (Accent) / 65536) mod 256;
      G : constant Unsigned_32 := (Unsigned_32 (Accent) / 256) mod 256;
      B : constant Unsigned_32 := Unsigned_32 (Accent) mod 256;
      Light_Surface : constant Boolean := (R * 3 + G * 6 + B) < 1250;
   begin
      Draw_Icon_CVIF (C, (X, Y, 12, 12), Kind, Accent, Light_Surface);
   end Draw_Icon;

   procedure Draw_Icon_Button
     (C       : Canvas;
      R       : Rect;
      Colors  : Theme;
      Kind    : Node_Icon;
      Accent  : Color;
      Hot     : Boolean;
      Active  : Boolean := False;
      Pressed : Boolean := False)
   is
      Style : constant Button_Style :=
        (if Pressed then Button_Pressed
         elsif Active then Button_Active
         elsif Hot then Button_Hot
         else Button_Normal);
      Light : constant Boolean := Is_Light (Colors);
      Edge  : constant Natural :=
        (if R.w >= 20 and then R.h >= 20 then 13 else 12);
      IX : constant Natural := R.x + (if R.w > Edge then (R.w - Edge) / 2 else 0);
      IY : constant Natural := R.y + (if R.h > Edge then (R.h - Edge) / 2 else 0);
   begin
      Draw_Button_Frame (C, R, Colors, Style);
      Draw_Icon_CVIF (C, (IX, IY, Edge, Edge), Kind, Accent, Light);
   end Draw_Icon_Button;

   ---------------------------------------------------------------------------
   --  Instrument-grade machined port socket (metallic bezel + luminous core)
   ---------------------------------------------------------------------------
   procedure Draw_Port
     (C      : Canvas;
      Bounds : Rect;
      CX, CY : Integer;
      Fill   : Color;
      Hot    : Boolean := False)
   is
      Bezel_Col  : constant Color := 16#121A24#;
      Collar_Col : constant Color := (if Hot then 16#FFFFFF# else 16#DCE8F4#);
      R_Glow     : constant Integer := 82;                      --  ~5.1px soft hover halo
      R_Outer    : constant Integer := (if Hot then 66 else 58); --  ~4.1px / ~3.6px
      R_Collar   : constant Integer := (if Hot then 52 else 44); --  ~3.25px / ~2.75px
      R_Core     : constant Integer := (if Hot then 38 else 32); --  ~2.4px / ~2.0px
   begin
      if CX < Integer (Bounds.x) + 6 or else CX + 6 > Integer (Bounds.x + Bounds.w)
        or else CY < Integer (Bounds.y) + 6 or else CY + 6 > Integer (Bounds.y + Bounds.h)
      then
         return;
      end if;
      for DY in -5 .. 5 loop
         for DX in -5 .. 5 loop
            declare
               Dist : constant Integer :=
                 Integer (ISqrt (Integer_64 ((DX * 16) * (DX * 16) + (DY * 16) * (DY * 16))));
               Glow_Cov : constant Integer :=
                 (if Hot then Integer'Max (0, Integer'Min (95, ((R_Glow - Dist) * 95) / 24)) else 0);
               Out_Cov : constant Integer :=
                 Integer'Max (0, Integer'Min (255, ((R_Outer + 8 - Dist) * 255) / 16));
               Col_Cov : constant Integer :=
                 Integer'Max (0, Integer'Min (255, ((R_Collar + 8 - Dist) * 255) / 16));
               In_Cov  : constant Integer :=
                 Integer'Max (0, Integer'Min (255, ((R_Core + 8 - Dist) * 255) / 16));
            begin
               if Glow_Cov > 0 and then Out_Cov < 255 then
                  Blend_Clipped (C, Bounds, CX + DX, CY + DY, Fill, Unsigned_8 (Glow_Cov));
               end if;
               if Out_Cov > 0 then
                  Blend_Clipped (C, Bounds, CX + DX, CY + DY, Bezel_Col, Unsigned_8 (Out_Cov));
               end if;
               if Col_Cov > 0 then
                  Blend_Clipped (C, Bounds, CX + DX, CY + DY, Collar_Col, Unsigned_8 (Col_Cov));
               end if;
               if In_Cov > 0 then
                  Blend_Clipped (C, Bounds, CX + DX, CY + DY, Fill, Unsigned_8 (In_Cov));
               end if;
            end;
         end loop;
      end loop;
      --  Crisp top-left specular pinpoint
      Blend_Clipped (C, Bounds, CX - 1, CY - 1, 16#FFFFFF#, (if Hot then 235 else 185));
   end Draw_Port;

   ---------------------------------------------------------------------------
   --  Sleek 40-segment antialiased cubic Bezier patch cord + tangent chevron
   ---------------------------------------------------------------------------
   procedure Draw_Bezier_Wire
     (C          : Canvas;
      Bounds     : Rect;
      X1, Y1     : Integer;
      X2, Y2     : Integer;
      Wire_Color : Color;
      Hot        : Boolean := False;
      Show_Ports : Boolean := True;
      Dip_Y      : Integer := 0)
   is
      Active     : constant Rect := Clamp_Rect (C, Bounds);
      Shadow_Col : constant Color := 16#060A10#;
      Core_Col   : constant Color := (if Hot then 16#FFFFFF# else Wire_Color);

      procedure Draw_Arc
        (AX, AY, BX, BY : Integer;
         C1X, C1Y, C2X, C2Y : Integer;
         Mid_Out_X, Mid_Out_Y : out Integer;
         Tan_Out_X, Tan_Out_Y : out Integer)
      is
         Steps  : constant Integer_64 := 36;
         Denom  : constant Integer_64 := Steps * Steps * Steps;
         P0X    : constant Integer_64 := Integer_64 (AX) * Integer_64 (FP_One);
         P0Y    : constant Integer_64 := Integer_64 (AY) * Integer_64 (FP_One);
         P1X    : constant Integer_64 := Integer_64 (C1X) * Integer_64 (FP_One);
         P1Y    : constant Integer_64 := Integer_64 (C1Y) * Integer_64 (FP_One);
         P2X    : constant Integer_64 := Integer_64 (C2X) * Integer_64 (FP_One);
         P2Y    : constant Integer_64 := Integer_64 (C2Y) * Integer_64 (FP_One);
         P3X    : constant Integer_64 := Integer_64 (BX) * Integer_64 (FP_One);
         P3Y    : constant Integer_64 := Integer_64 (BY) * Integer_64 (FP_One);
         Hull_Min_X : constant Integer := Integer'Min (Integer'Min (AX, BX), Integer'Min (C1X, C2X)) - 6;
         Hull_Max_X : constant Integer := Integer'Max (Integer'Max (AX, BX), Integer'Max (C1X, C2X)) + 6;
         Hull_Min_Y : constant Integer := Integer'Min (Integer'Min (AY, BY), Integer'Min (C1Y, C2Y)) - 6;
         Hull_Max_Y : constant Integer := Integer'Max (Integer'Max (AY, BY), Integer'Max (C1Y, C2Y)) + 8;
         Prev_X : Integer := Integer (P0X);
         Prev_Y : Integer := Integer (P0Y);
      begin
         Mid_Out_X := Integer ((P0X + P3X) / 2);
         Mid_Out_Y := Integer ((P0Y + P3Y) / 2);
         Tan_Out_X := FP_One;
         Tan_Out_Y := 0;
         if Hull_Max_X < Integer (Active.x)
           or else Hull_Min_X > Integer (Active.x + Active.w)
           or else Hull_Max_Y < Integer (Active.y)
           or else Hull_Min_Y > Integer (Active.y + Active.h)
         then
            return;
         end if;
         for S in 1 .. Steps loop
            declare
               T  : constant Integer_64 := S;
               U  : constant Integer_64 := Steps - T;
               B0 : constant Integer_64 := U * U * U;
               B1 : constant Integer_64 := 3 * U * U * T;
               B2 : constant Integer_64 := 3 * U * T * T;
               B3 : constant Integer_64 := T * T * T;
               NX : constant Integer := Integer ((B0 * P0X + B1 * P1X + B2 * P2X + B3 * P3X) / Denom);
               NY : constant Integer := Integer ((B0 * P0Y + B1 * P1Y + B2 * P2Y + B3 * P3Y) / Denom);
               Last_Seg : constant Boolean := S = Steps;
            begin
               --  Soft drop shadow (+1.5 px)
               Draw_AA_Segment
                 (C, Active, Prev_X, Prev_Y + 384, NX, NY + 384,
                  Shadow_Col, Opacity => 80, Wide => False, Include_End => Last_Seg);
               --  Luminous outer patch-cord halo
               Draw_AA_Segment
                 (C, Active, Prev_X, Prev_Y, NX, NY,
                  Wire_Color, Opacity => (if Hot then 120 else 50), Wide => True, Include_End => Last_Seg);
               --  Crisp primary wire core
               Draw_AA_Segment
                 (C, Active, Prev_X, Prev_Y, NX, NY,
                  Core_Col, Opacity => 245, Wide => False, Include_End => Last_Seg);
               if S = Steps / 2 then
                  Mid_Out_X := NX;
                  Mid_Out_Y := NY;
                  Tan_Out_X := NX - Prev_X;
                  Tan_Out_Y := NY - Prev_Y;
               end if;
               Prev_X := NX;
               Prev_Y := NY;
            end;
         end loop;
      end Draw_Arc;

      Mid_X : Integer := ((X1 + X2) / 2) * FP_One;
      Mid_Y : Integer := ((Y1 + Y2) / 2) * FP_One;
      Tan_X : Integer := FP_One;
      Tan_Y : Integer := 0;
   begin
      if Is_Empty (Active) then
         return;
      end if;
      if Dip_Y /= 0 then
         --  Graceful Eurorack-style draped C1-smooth double Bezier passing cleanly
         --  through bottom apex (Apex_X, Dip_Y) with horizontal tangent!
         declare
            Apex_X : constant Integer := (X1 + X2) / 2;
            Span_1 : constant Integer := Integer'Max (24, abs (Apex_X - X1) * 45 / 100);
            Span_2 : constant Integer := Integer'Max (24, abs (X2 - Apex_X) * 45 / 100);
            Stub   : constant Integer := 22;
            Dir    : constant Integer := (if X2 >= X1 then 1 else -1);
            Dummy_X, Dummy_Y, Dummy_TX, Dummy_TY : Integer;
         begin
            Draw_Arc
              (AX => X1, AY => Y1, BX => Apex_X, BY => Dip_Y,
               C1X => X1 + Stub, C1Y => Y1,
               C2X => Apex_X - Dir * Span_1, C2Y => Dip_Y,
               Mid_Out_X => Dummy_X, Mid_Out_Y => Dummy_Y,
               Tan_Out_X => Dummy_TX, Tan_Out_Y => Dummy_TY);
            Draw_Arc
              (AX => Apex_X, AY => Dip_Y, BX => X2, BY => Y2,
               C1X => Apex_X + Dir * Span_2, C1Y => Dip_Y,
               C2X => X2 - Stub, C2Y => Y2,
               Mid_Out_X => Dummy_X, Mid_Out_Y => Dummy_Y,
               Tan_Out_X => Dummy_TX, Tan_Out_Y => Dummy_TY);
            Mid_X := Apex_X * FP_One;
            Mid_Y := Dip_Y * FP_One;
            Tan_X := Dir * FP_One;
            Tan_Y := 0;
         end;
      else
         declare
            DX : constant Integer :=
              (if X2 >= X1 then Integer'Max (22, Integer'Min (160, (X2 - X1) * 48 / 100))
               else Integer'Max (48, Integer'Min (180, (X1 - X2) / 3 + 36)));
         begin
            Draw_Arc
              (AX => X1, AY => Y1, BX => X2, BY => Y2,
               C1X => X1 + DX, C1Y => Y1,
               C2X => X2 - DX, C2Y => Y2,
               Mid_Out_X => Mid_X, Mid_Out_Y => Mid_Y,
               Tan_Out_X => Tan_X, Tan_Out_Y => Tan_Y);
         end;
      end if;

      --  Precision tangent-aligned filled AA directional chevron arrowhead
      declare
         Len : constant Integer_64 :=
           ISqrt (Integer_64 (Tan_X) * Integer_64 (Tan_X) + Integer_64 (Tan_Y) * Integer_64 (Tan_Y));
      begin
         if Len > 8 then
            declare
               UX : constant Integer := Integer ((Integer_64 (Tan_X) * 256) / Len);
               UY : constant Integer := Integer ((Integer_64 (Tan_Y) * 256) / Len);
               PX : constant Integer := -UY;
               PY : constant Integer := UX;
               Tip_X  : constant Integer := Mid_X + (UX * 5) / 2;
               Tip_Y  : constant Integer := Mid_Y + (UY * 5) / 2;
               Tail_X : constant Integer := Mid_X - (UX * 5) / 2;
               Tail_Y : constant Integer := Mid_Y - (UY * 5) / 2;
               W1_X   : constant Integer := Tail_X + (PX * 13) / 4;
               W1_Y   : constant Integer := Tail_Y + (PY * 13) / 4;
               W2_X   : constant Integer := Tail_X - (PX * 13) / 4;
               W2_Y   : constant Integer := Tail_Y - (PY * 13) / 4;
               --  Mid-wing fill line for a solid precision chevron arrowhead
               M1_X   : constant Integer := Mid_X - UX + (PX * 7) / 4;
               M1_Y   : constant Integer := Mid_Y - UY + (PY * 7) / 4;
               M2_X   : constant Integer := Mid_X - UX - (PX * 7) / 4;
               M2_Y   : constant Integer := Mid_Y - UY - (PY * 7) / 4;
            begin
               Draw_AA_Segment (C, Active, W1_X, W1_Y, Tip_X, Tip_Y, Core_Col, Opacity => 255, Wide => False, Include_End => True);
               Draw_AA_Segment (C, Active, W2_X, W2_Y, Tip_X, Tip_Y, Core_Col, Opacity => 255, Wide => False, Include_End => True);
               Draw_AA_Segment (C, Active, M1_X, M1_Y, Tip_X, Tip_Y, Core_Col, Opacity => 235, Wide => False, Include_End => True);
               Draw_AA_Segment (C, Active, M2_X, M2_Y, Tip_X, Tip_Y, Core_Col, Opacity => 235, Wide => False, Include_End => True);
               Draw_AA_Segment (C, Active, W1_X, W1_Y, W2_X, W2_Y, Core_Col, Opacity => 220, Wide => False, Include_End => True);
            end;
         end if;
      end;

      if Show_Ports then
         Draw_Port (C, Bounds, X1, Y1, Wire_Color, Hot);
         Draw_Port (C, Bounds, X2, Y2, Wire_Color, Hot);
      end if;
   end Draw_Bezier_Wire;

   function Mix_Color (A, B : Color; Num_A, Den : Positive) return Color is
      AR : constant Natural := Natural ((Unsigned_32 (A) / 65536) mod 256);
      AG : constant Natural := Natural ((Unsigned_32 (A) / 256) mod 256);
      AB : constant Natural := Natural (Unsigned_32 (A) mod 256);
      BR : constant Natural := Natural ((Unsigned_32 (B) / 65536) mod 256);
      BG : constant Natural := Natural ((Unsigned_32 (B) / 256) mod 256);
      BB : constant Natural := Natural (Unsigned_32 (B) mod 256);
      Num_B : constant Natural := (if Den > Num_A then Den - Num_A else 0);
      R  : constant Natural := Natural'Min (255, (AR * Num_A + BR * Num_B) / Den);
      G  : constant Natural := Natural'Min (255, (AG * Num_A + BG * Num_B) / Den);
      Bl : constant Natural := Natural'Min (255, (AB * Num_A + BB * Num_B) / Den);
   begin
      return Color (Unsigned_32 (R) * 65536 + Unsigned_32 (G) * 256 + Unsigned_32 (Bl));
   end Mix_Color;

   ---------------------------------------------------------------------------
   --  Translucent world-space Boundary / Membrane / Venn-Diagram region
   ---------------------------------------------------------------------------
   procedure Draw_Boundary_Region
     (C        : Canvas;
      Bounds   : Rect;
      V        : Viewport;
      World_X  : Integer;
      World_Y  : Integer;
      World_W  : Positive;
      World_H  : Positive;
      Accent   : Color;
      Style    : Boundary_Style;
      Label    : String;
      Subtitle : String := "";
      Colors   : Theme;
      Selected : Boolean := False)
   is
      Z_Num, Z_Den : Client_Canvas_Geometry.Component;
      SX     : constant Integer := World_To_Screen_X (V, Bounds, World_X);
      SY     : constant Integer := World_To_Screen_Y (V, Bounds, World_Y);
      SW, SH : Natural;
      Active : constant Rect := Clamp_Rect (C, Bounds);
      Light  : constant Boolean := Is_Light (Colors);
   begin
      if Is_Empty (Active) then
         return;
      end if;
      Zoom_To_Fraction (V.Zoom, Z_Num, Z_Den);
      SW := Client_Canvas_Geometry.Relative (4, World_W, Z_Num, Z_Den);
      SH := Client_Canvas_Geometry.Relative (4, World_H, Z_Num, Z_Den);
      if SW < 12 or else SH < 12 then
         return;
      end if;

      declare
         X0 : constant Integer := SX;
         Y0 : constant Integer := SY;
         X1 : constant Integer := SX + Integer (SW) - 1;
         Y1 : constant Integer := SY + Integer (SH) - 1;
         CX0 : constant Integer := Integer'Max (Integer (Active.x), X0);
         CY0 : constant Integer := Integer'Max (Integer (Active.y), Y0);
         CX1 : constant Integer := Integer'Min (Integer (Active.x + Active.w) - 1, X1);
         CY1 : constant Integer := Integer'Min (Integer (Active.y + Active.h) - 1, Y1);
         Wash_Alpha : constant Unsigned_8 :=
           (case Style is
               when Boundary_Venn     => (if Light then 22 else 30),
               when Boundary_Membrane => (if Light then 16 else 24),
               when Boundary_Group    => (if Light then 10 else 16));
         Edge_Alpha : constant Unsigned_8 :=
           (if Selected then 255
            elsif Style = Boundary_Membrane then 235
            elsif Style = Boundary_Venn then 210
            else 165);
      begin
         if CX0 > CX1 or else CY0 > CY1 then
            return;
         end if;

         --  1. Translucent tinted wash (overlapping Venn regions naturally
         --     blend colors in their intersections!).
         for PY in CY0 .. CY1 loop
            for PX in CX0 .. CX1 loop
               Blend_Pixel (C, Natural (PX), Natural (PY), Accent, Wash_Alpha);
            end loop;
         end loop;

         --  2. Perimeter stroke (solid double-walled membrane vs dashed Venn).
         declare
            procedure Draw_Border (BX0, BY0, BX1, BY1 : Integer; Alpha_Out, Alpha_In : Unsigned_8; Dashed : Boolean) is
               LX0 : constant Integer := Integer'Max (Integer (Active.x), BX0);
               LY0 : constant Integer := Integer'Max (Integer (Active.y), BY0);
               LX1 : constant Integer := Integer'Min (Integer (Active.x + Active.w) - 1, BX1);
               LY1 : constant Integer := Integer'Min (Integer (Active.y + Active.h) - 1, BY1);
            begin
               for PX in LX0 .. LX1 loop
                  if not Dashed or else ((PX - BX0) mod 11) < 7 then
                     Blend_Clipped (C, Active, PX, BY0, Accent, Alpha_Out);
                     Blend_Clipped (C, Active, PX, BY1, Accent, Alpha_Out);
                     if Alpha_In > 0 then
                        Blend_Clipped (C, Active, PX, BY0 + 1, Accent, Alpha_In);
                        Blend_Clipped (C, Active, PX, BY1 - 1, Accent, Alpha_In);
                     end if;
                  end if;
               end loop;
               for PY in LY0 .. LY1 loop
                  if not Dashed or else ((PY - BY0) mod 11) < 7 then
                     Blend_Clipped (C, Active, BX0, PY, Accent, Alpha_Out);
                     Blend_Clipped (C, Active, BX1, PY, Accent, Alpha_Out);
                     if Alpha_In > 0 then
                        Blend_Clipped (C, Active, BX0 + 1, PY, Accent, Alpha_In);
                        Blend_Clipped (C, Active, BX1 - 1, PY, Accent, Alpha_In);
                     end if;
                  end if;
               end loop;
            end Draw_Border;
         begin
            if Style = Boundary_Membrane then
               Draw_Border (X0, Y0, X1, Y1, Edge_Alpha, Edge_Alpha, Dashed => False);
               if SW > 14 and then SH > 14 then
                  Draw_Border (X0 + 4, Y0 + 4, X1 - 4, Y1 - 4, 110, 0, Dashed => False);
               end if;
            else
               Draw_Border (X0, Y0, X1, Y1, Edge_Alpha, Edge_Alpha / 2, Dashed => True);
            end if;
         end;

         --  3. Compact 3D beveled caption pill anchored astride the top-left border.
         if Label'Length > 0 then
            declare
               Full_Lbl : constant String :=
                 (if Subtitle'Length > 0 then Label & " - " & Subtitle else Label);
               Line_H : constant Natural :=
                 Natural'Max (10, Styled_Line_Height (Emphasis_Face, Superscript_Size));
               Text_W : constant Natural :=
                 Styled_Text_Width (Full_Lbl, Emphasis_Face, Superscript_Size);
               Max_W  : constant Natural := (if Active.w > 8 then Active.w - 8 else 48);
               Pill_W : constant Natural := Natural'Min (Text_W + 16, Max_W);
               Pill_H : constant Natural := Line_H + 4;
               Raw_X  : constant Integer := Integer'Max (Integer (Active.x) + 2, X0 + 10);
               Right_Limit : constant Integer := Integer (Active.x + Active.w) - Integer (Pill_W) - 2;
               PX0    : constant Integer :=
                 Integer'Max (Integer (Active.x) + 2, Integer'Min (Raw_X, Right_Limit));
               PY0    : constant Integer := Integer'Max (Integer (Active.y) + 2, Y0 - Integer (Pill_H) / 2);
            begin
               if PX0 + Integer (Pill_W) <= Integer (Active.x + Active.w)
                 and then PY0 + Integer (Pill_H) <= Integer (Active.y + Active.h)
               then
                  declare
                     PR      : constant Rect := (Natural (PX0), Natural (PY0), Pill_W, Pill_H);
                     Top_C   : constant Color :=
                       (if Light then Mix_Color (Accent, 16#FFFFFF#, 14, 100)
                        else Mix_Color (Accent, 16#1B2430#, 26, 100));
                     Bot_C   : constant Color :=
                       (if Light then Mix_Color (Accent, 16#EEF2F7#, 20, 100)
                        else Mix_Color (Accent, 16#141B24#, 20, 100));
                     PC      : constant Canvas := With_Clip (C, PR);
                     Text_Y  : constant Natural := PR.y + (PR.h - Line_H) / 2;
                     Rim_C   : constant Color :=
                       (if Light then Mix_Color (Accent, 16#94A3B4#, 42, 100)
                        else Mix_Color (Accent, 16#4B5B6E#, 55, 100));
                     Hi_C    : constant Color :=
                       (if Light then 16#FFFFFF# else Mix_Color (16#FFFFFF#, Top_C, 18, 100));
                  begin
                     Draw_Soft_Node_Shadow (C, Active, PX0, PY0, Pill_W, Pill_H, Light, Selected => False);
                     Draw_Machined_Box
                       (PC, PR,
                        topFill => Top_C, bottomFill => Bot_C,
                        borderTop => Rim_C, borderBottom => Rim_C,
                        innerTop => Hi_C, hasInnerTop => True,
                        radius => 2);
                     Fill_Rect (PC, (PR.x + 2, PR.y + 3, 3, (if PR.h > 6 then PR.h - 6 else 1)), Accent);
                     Draw_Styled_Text_Transparent
                       (PC, PR.x + 9, Text_Y, Full_Lbl,
                        (if Light then Colors.text else Colors.selectionText),
                        Emphasis_Face, Superscript_Size);
                  end;
               end if;
            end;
         end if;
      end;
   end Draw_Boundary_Region;

   ---------------------------------------------------------------------------
   --  3D beveled toolkit node container with gradient title bar & accent rail
   ---------------------------------------------------------------------------
   procedure Draw_Node_Container
     (C               : Canvas;
      Bounds          : Rect;
      V               : Viewport;
      World_X         : Integer;
      World_Y         : Integer;
      World_W         : Positive;
      World_H         : Positive;
      Tone            : Node_Tone;
      Icon            : Node_Icon;
      Badge           : String;
      Title           : String;
      Type_Tag        : String;
      Colors          : Theme;
      Selected        : Boolean := False;
      Hovered         : Boolean := False;
      Right_Reserve   : Natural := 0;
      Metrics         : out Node_Metrics;
      Accent_Override : Color := 0;
      Custom_Icon     : access CuBit.UI.Icons.Icon_Object := null)
   is
      Z_Num, Z_Den : Client_Canvas_Geometry.Component;
      SX : constant Integer := World_To_Screen_X (V, Bounds, World_X);
      SY : constant Integer := World_To_Screen_Y (V, Bounds, World_Y);
      SW, SH : Natural;
      Header_H : constant Natural := 30;
      Light  : constant Boolean := Is_Light (Colors);
      Accent : constant Color :=
        (if Accent_Override /= 0 then Accent_Override else Tone_Accent (Tone, Light));
      Hdr_Top : constant Color :=
        (if Accent_Override /= 0 then
           (if Light then Mix_Color (Accent_Override, 16#FFFFFF#, 20, 100)
            else Mix_Color (Accent_Override, 16#1B2430#, 34, 100))
         else Tone_Header_Top (Tone, Light));
      Hdr_Bot : constant Color :=
        (if Accent_Override /= 0 then
           (if Light then Mix_Color (Accent_Override, 16#EEF2F7#, 30, 100)
            else Mix_Color (Accent_Override, 16#141B24#, 24, 100))
         else Tone_Header_Bottom (Tone, Light));
      NC     : Canvas;
   begin
      Metrics := (others => <>);
      Zoom_To_Fraction (V.Zoom, Z_Num, Z_Den);
      SW := Client_Canvas_Geometry.Relative (4, World_W, Z_Num, Z_Den);
      SH := Client_Canvas_Geometry.Relative (4, World_H, Z_Num, Z_Den);
      Metrics.Screen_X   := SX;
      Metrics.Screen_Y   := SY;
      Metrics.Zoom_Num   := Z_Num;
      Metrics.Zoom_Den   := Z_Den;
      Metrics.In_Port_X  := SX;
      Metrics.In_Port_Y  := SY + ((Header_H + 18) * Integer (Z_Num)) / Integer (Z_Den);
      Metrics.Out_Port_X := SX + Integer (SW);
      Metrics.Out_Port_Y := SY + Integer (SH) / 2;

      if SX + Integer (SW) + 3 <= Integer (Bounds.x)
        or else SX >= Integer (Bounds.x + Bounds.w)
        or else SY + Integer (SH) + 4 <= Integer (Bounds.y)
        or else SY >= Integer (Bounds.y + Bounds.h)
        or else SW < 16 or else SH < 16
      then
         return;
      end if;

      --  Screen-space visible frame for soft penumbra drop shadow and metrics.
      declare
         Active : constant Rect := Clamp_Rect (C, Bounds);
         FX : constant Natural := Natural (Integer'Max (Integer (Bounds.x), SX));
         FY : constant Natural := Natural (Integer'Max (Integer (Bounds.y), SY));
         RX : constant Integer := Integer'Min (Integer (Bounds.x + Bounds.w), SX + Integer (SW));
         BY : constant Integer := Integer'Min (Integer (Bounds.y + Bounds.h), SY + Integer (SH));
      begin
         if Is_Empty (Active)
           or else RX <= Integer (FX) + 4 or else BY <= Integer (FY) + 4
           or else SX + Integer (SW) + 7 <= Integer (Active.x)
           or else SX - 7 >= Integer (Active.x + Active.w)
           or else SY + Integer (SH) + 10 <= Integer (Active.y)
           or else SY - 6 >= Integer (Active.y + Active.h)
         then
            return;
         end if;
         Metrics.Frame := (x => FX, y => FY, w => Natural (RX - Integer (FX)), h => Natural (BY - Integer (FY)));

         --  Precomputed soft penumbra shadow in screen space (zero floats, zero overdraw).
         Draw_Soft_Node_Shadow (C, Active, SX, SY, SW, SH, Light, Selected => Selected);
      end;

      NC := Scaled_Sub_Canvas (C, Bounds, SX, SY, World_W, World_H, Z_Num, Z_Den);
      if NC.addr = System.Null_Address then
         return;
      end if;
      Metrics.Node_Canvas := NC;
      Metrics.Visible := True;

      --  Machined Alloy precision module drawn at 100% logical scale onto NC!
      declare
         FR : constant Rect := (x => 0, y => 0, w => World_W, h => World_H);
         Head_H : constant Natural := Natural'Min (Header_H, World_H);
         Header_R : constant Rect := (x => 2, y => 2,
                                      w => (if World_W > 4 then World_W - 4 else 1),
                                      h => (if Head_H > 2 then Head_H - 2 else 1));
         Body_Top_Y : constant Natural := Head_H;
         Body_H : constant Natural := (if World_H > Head_H + 4 then World_H - Head_H - 4 else 0);
         Outer_Rim : constant Color :=
           (if Selected then Accent
            elsif Hovered then (if Light then 16#7A8CA2# else 16#52657D#)
            elsif Light then 16#AEBBD0#
            else 16#344254#);
         Top_Spec : constant Color :=
           (if Light then 16#FFFFFF# else Mix_Color (16#FFFFFF#, Hdr_Top, 18, 100));
         Header_Rule : constant Color :=
           (if Light then 16#C8D3E0# else 16#2C394A#);
         Body_Inner_R : constant Rect :=
           (x => 1, y => Body_Top_Y + 1,
            w => (if World_W > 2 then World_W - 2 else 1),
            h => (if World_H > Body_Top_Y + 2 then World_H - Body_Top_Y - 2 else 0));
      begin
         --  Outer machined rounded shell (3px AA corners, satin body fill, crisp hairline rim)
         Draw_Machined_Box
           (NC, FR,
            topFill => Tone_Body_Top (Tone, Light),
            bottomFill => Tone_Body_Bottom (Tone, Light),
            borderTop => Outer_Rim,
            borderBottom => Outer_Rim,
            innerTop => Top_Spec,
            hasInnerTop => True,
            radius => 3);

         --  Machined satin header cap (preserves the 3px AA rounded top corners!)
         if Head_H > 4 and then World_W > 8 then
            Fill_Rect (NC, (3, 1, World_W - 6, 1), Top_Spec);
            Fill_Rect (NC, (2, 2, World_W - 4, 1),
                       (if Light then Mix_Color (16#FFFFFF#, Hdr_Top, 55, 100)
                        else Mix_Color (16#FFFFFF#, Hdr_Top, 12, 100)));
            Fill_Vertical_Gradient (NC, (1, 3, World_W - 2, Head_H - 3), Hdr_Top, Hdr_Bot);
         end if;

         --  Subtle 1px header separator rule
         if Body_Top_Y < World_H and then World_W > 2 then
            Fill_Rect (NC, (1, Body_Top_Y, World_W - 2, 1), Header_Rule);
            if Body_Inner_R.h > 0 then
               Fill_Rect (NC, (1, Body_Top_Y + 1, World_W - 2, 1),
                          (if Light then 16#FFFFFF# else Mix_Color (16#FFFFFF#, Tone_Body_Top (Tone, Light), 5, 100)));
            end if;
         end if;

         --  Inset precision semantic status rail (3px wide, tucked neatly inside the rounded corners)
         if World_H > 8 then
            Fill_Rect (NC, (2, 3, 3, World_H - 6), Accent);
         end if;

         --  Crisp inner accent halo on selection (clean machined ring instead of heavy neon block)
         if Selected and then World_W > 6 and then World_H > 6 then
            declare
               Halo : constant Color :=
                 (if Light then Mix_Color (Accent, Hdr_Top, 45, 100)
                  else Mix_Color (Accent, Hdr_Top, 65, 100));
            begin
               Fill_Rect (NC, (3, 1, World_W - 6, 1), Halo);
               Fill_Rect (NC, (3, World_H - 2, World_W - 6, 1), Halo);
               Fill_Rect (NC, (1, 3, 1, World_H - 6), Halo);
               Fill_Rect (NC, (World_W - 2, 3, 1, World_H - 6), Halo);
            end;
         end if;

         --  Header contents: 14x14 CVIF vector icon + compact [%N] badge + title + type tag
         declare
            HC : constant Canvas := With_Clip (NC, Header_R);
            Cursor_X : Natural := Header_R.x + 8;
            Text_Right : constant Natural :=
              (if Header_R.w > Right_Reserve + 10
               then Header_R.x + Header_R.w - Right_Reserve
               else Header_R.x + Header_R.w);
            Use_Custom : constant Boolean :=
              Custom_Icon /= null and then CuBit.UI.Icons.Is_Loaded (Custom_Icon.all);
            Icon_Edge : constant Natural :=
              (if Use_Custom then Natural'Min (18, Custom_Icon.Max_Edge) else 14);
            Icon_Y : constant Natural :=
              Header_R.y + (if Header_R.h > Icon_Edge then (Header_R.h - Icon_Edge) / 2 else 0);
            Badge_LH : constant Natural :=
              Natural'Max (10, Styled_Line_Height (Emphasis_Face, Superscript_Size));
            Title_LH : constant Natural :=
              Natural'Max (12, Styled_Line_Height (Emphasis_Face, Body_Size));
            Tag_LH : constant Natural :=
              Natural'Max (10, Styled_Line_Height (Interface_Face, Superscript_Size));
         begin
            if Header_R.w >= 30 then
               if Use_Custom then
                  CuBit.UI.Icons.Draw_Icon
                    (HC, (Cursor_X, Icon_Y, Icon_Edge, Icon_Edge), Custom_Icon.all,
                     Use_Tint => False);
                  Cursor_X := Cursor_X + Icon_Edge + 6;
               else
                  Draw_Icon_CVIF (HC, (Cursor_X, Icon_Y, Icon_Edge, Icon_Edge), Icon, Accent, Light);
                  Cursor_X := Cursor_X + Icon_Edge + 7;
               end if;
            end if;

            if Badge'Length > 0 and then Cursor_X + 24 < Text_Right then
               declare
                  Txt_W : constant Natural :=
                    Styled_Text_Width (Badge, Emphasis_Face, Superscript_Size);
                  BW : constant Natural := Natural'Min (Txt_W + 12, Header_R.w / 2);
                  BH : constant Natural :=
                    Natural'Min (Natural'Max (16, Badge_LH + 4),
                                 (if Header_R.h > 6 then Header_R.h - 6 else Header_R.h));
                  BY_Pos : constant Natural :=
                    Header_R.y + (if Header_R.h > BH then (Header_R.h - BH) / 2 else 0);
                  BR : constant Rect := (Cursor_X, BY_Pos, BW, BH);
                  B_Top : constant Color := (if Light then 16#FFFFFF# else 16#2D3A4C#);
                  B_Bot : constant Color := (if Light then 16#E6EDF5# else 16#212C3B#);
                  B_Rim : constant Color := (if Light then 16#AEBAC8# else 16#465870#);
                  B_Hi  : constant Color := (if Light then 16#FFFFFF# else 16#4E6178#);
                  TX : constant Natural := BR.x + (if BW > Txt_W then (BW - Txt_W) / 2 else 0);
                  TY : constant Natural := BR.y + (if BH > Badge_LH then (BH - Badge_LH) / 2 else 0);
               begin
                  Draw_Machined_Box
                    (HC, BR,
                     topFill => B_Top, bottomFill => B_Bot,
                     borderTop => B_Rim, borderBottom => B_Rim,
                     innerTop => B_Hi, hasInnerTop => True,
                     radius => 2);
                  Draw_Styled_Text_Transparent
                    (HC, TX, TY, Badge, Accent, Emphasis_Face, Superscript_Size);
                  Cursor_X := Cursor_X + BW + 7;
               end;
            end if;

            if Title'Length > 0 and then Cursor_X + 16 < Text_Right then
               declare
                  Avail : constant Natural := Text_Right - Cursor_X - 4;
                  Fitted : constant String := Fit_UI_Text (Title, Avail);
                  TY : constant Natural :=
                    Header_R.y + (if Header_R.h > Title_LH then (Header_R.h - Title_LH) / 2 else 0);
               begin
                  Draw_Styled_Text_Transparent
                    (HC, Cursor_X, TY, Fitted, Colors.text, Emphasis_Face, Body_Size);
                  Cursor_X := Cursor_X + Emphasis_Text_Width (Fitted) + 7;
               end;
            end if;

            if Type_Tag'Length > 0 and then Cursor_X + 20 < Text_Right then
               declare
                  Avail : constant Natural := Text_Right - Cursor_X - 4;
                  Fitted : constant String := Fit_UI_Text (Type_Tag, Avail);
                  TY : constant Natural :=
                    Header_R.y + (if Header_R.h > Tag_LH then (Header_R.h - Tag_LH) / 2 + 1 else 0);
               begin
                  Draw_Styled_Text_Transparent
                    (HC, Cursor_X, TY, Fitted, Colors.muted, Interface_Face, Superscript_Size);
               end;
            end if;
         end;

         Metrics.Header := Header_R;
         if Body_H >= 12 and then World_W > 24 then
            Metrics.Body_Area := (x => 12, y => Body_Top_Y + 6,
                                  w => World_W - 22, h => Body_H - 8);
         end if;

         --  Classic 3D beveled bottom-right resize grip (logical 14x14 corner handle).
         if World_W >= 48 and then World_H >= 40 then
            declare
               GX : constant Natural := World_W - 14;
               GY : constant Natural := World_H - 14;
               Grip_Hi : constant Color := (if Light then 16#FFFFFF# else 16#5C738E#);
               Grip_Sh : constant Color := (if Light then 16#8FA2B8# else 16#0F151E#);
            begin
               Metrics.Resize_Grip := (x => GX, y => GY, w => 14, h => 14);
               for K in 0 .. 2 loop
                  declare
                     Off : constant Natural := K * 4;
                  begin
                     for Step in 0 .. 9 - Off loop
                        Set_Pixel (NC, GX + 2 + Off + Step, GY + 11 - Step, Grip_Sh);
                        if GY + 10 - Step >= GY then
                           Set_Pixel (NC, GX + 2 + Off + Step, GY + 10 - Step, Grip_Hi);
                        end if;
                     end loop;
                  end;
               end loop;
            end;
         end if;
      end;
   end Draw_Node_Container;

   ---------------------------------------------------------------------------
   --  Layered topological DAG Auto_Layout (longest-path layers + barycenter)
   ---------------------------------------------------------------------------
   procedure Auto_Layout
     (Nodes : in out Layout_Array; Count : Layout_Count;
      Col_Gap : Positive := 76; Row_Gap : Positive := 26; Margin : Natural := 28)
   is
      Max_Layers : constant := Maximum_Layout_Nodes;
      Layer      : array (Layout_Index) of Natural := [others => 0];
      Col_Width  : array (0 .. Max_Layers) of Natural := [others => 0];
      Col_X      : array (0 .. Max_Layers) of Integer := [others => 0];
      Max_Layer  : Natural := 0;
      Cur_X      : Integer := Integer (Margin);
   begin
      if Count = 0 then return; end if;
      for Pass in 1 .. Count loop
         pragma Unreferenced (Pass);
         for I in 1 .. Count loop
            if Nodes (I).Active then
               for D in 1 .. Nodes (I).Dep_Count loop
                  declare
                     U : constant Layout_Count := Nodes (I).Deps (D);
                  begin
                     if U in 1 .. Count and then Nodes (U).Active and then Layer (U) + 1 > Layer (I) then
                        Layer (I) := Natural'Min (Max_Layers, Layer (U) + 1);
                     end if;
                  end;
               end loop;
               Max_Layer := Natural'Max (Max_Layer, Layer (I));
            end if;
         end loop;
      end loop;
      for I in 1 .. Count loop
         if Nodes (I).Active then Col_Width (Layer (I)) := Natural'Max (Col_Width (Layer (I)), Nodes (I).Width); end if;
      end loop;
      for L in 0 .. Max_Layer loop
         Col_X (L) := Cur_X;
         if Col_Width (L) > 0 then Cur_X := Cur_X + Integer (Col_Width (L)) + Integer (Col_Gap); end if;
      end loop;
      for L in 0 .. Max_Layer loop
         declare
            Order : array (Layout_Index) of Layout_Count := [others => 0];
            Score : array (Layout_Index) of Integer := [others => 0];
            N_In  : Layout_Count := 0;
            Cur_Y : Integer := Integer (Margin);
         begin
            for I in 1 .. Count loop
               if Nodes (I).Active and then Layer (I) = L then
                  N_In := N_In + 1; Order (N_In) := I;
                  declare
                     Sum_Y : Integer := 0;
                     Hits  : Natural := 0;
                  begin
                     for D in 1 .. Nodes (I).Dep_Count loop
                        declare
                           U : constant Layout_Count := Nodes (I).Deps (D);
                        begin
                           if U in 1 .. Count and then Nodes (U).Active and then Layer (U) < L then
                              Sum_Y := Sum_Y + Nodes (U).Y + Integer (Nodes (U).Height) / 2;
                              Hits := Hits + 1;
                           end if;
                        end;
                     end loop;
                     Score (N_In) := (if Hits > 0 then Sum_Y / Integer (Hits) else I * 100);
                  end;
               end if;
            end loop;
            for A in 2 .. N_In loop
               declare
                  KN : constant Layout_Count := Order (A);
                  KS : constant Integer := Score (A);
                  B  : Natural := A - 1;
               begin
                  while B >= 1 and then Score (B) > KS loop
                     Order (B + 1) := Order (B); Score (B + 1) := Score (B); B := B - 1;
                  end loop;
                  Order (B + 1) := KN; Score (B + 1) := KS;
               end;
            end loop;
            for K in 1 .. N_In loop
               Nodes (Order (K)).X := Col_X (L);
               Nodes (Order (K)).Y := Cur_Y;
               Cur_Y := Cur_Y + Integer (Nodes (Order (K)).Height) + Integer (Row_Gap);
            end loop;
         end;
      end loop;
   end Auto_Layout;

end CuBit.UI.Node_Graphs;
