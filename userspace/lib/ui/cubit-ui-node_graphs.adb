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

package body CuBit.UI.Node_Graphs is
   use type System.Address;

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
            when Tone_Live    => 16#0E8A63#,
            when Tone_Frozen  => 16#7548C9#,
            when Tone_Input   => 16#0B7EA8#,
            when Tone_Stale   => 16#C26F0E#,
            when Tone_Stream  => 16#2168C4#,
            when Tone_Error   => 16#C93B32#,
            when Tone_Neutral => 16#4F6072#)
      else
        (case T is
            when Tone_Live    => 16#7CE0B8#,
            when Tone_Frozen  => 16#B58EFF#,
            when Tone_Input   => 16#5CCFE6#,
            when Tone_Stale   => 16#FFB454#,
            when Tone_Stream  => 16#69B2FF#,
            when Tone_Error   => 16#F28779#,
            when Tone_Neutral => 16#8A99A8#));

   function Tone_Header_Top (T : Node_Tone; Light : Boolean := False) return Color is
     (if Light then
        (case T is
            when Tone_Live    => 16#DCF5EC#,
            when Tone_Frozen  => 16#ECE4FA#,
            when Tone_Input   => 16#DCF1F9#,
            when Tone_Stale   => 16#FCEFD9#,
            when Tone_Stream  => 16#DFECFB#,
            when Tone_Error   => 16#FADFE0#,
            when Tone_Neutral => 16#E5EBF2#)
      else
        (case T is
            when Tone_Live    => 16#233D3B#,
            when Tone_Frozen  => 16#342A4A#,
            when Tone_Input   => 16#1D394C#,
            when Tone_Stale   => 16#45341F#,
            when Tone_Stream  => 16#1F344D#,
            when Tone_Error   => 16#452429#,
            when Tone_Neutral => 16#2A3442#));

   function Tone_Header_Bottom (T : Node_Tone; Light : Boolean := False) return Color is
     (if Light then
        (case T is
            when Tone_Live    => 16#C8EBDF#,
            when Tone_Frozen  => 16#DDD1F4#,
            when Tone_Input   => 16#C7E6F4#,
            when Tone_Stale   => 16#F5DFBC#,
            when Tone_Stream  => 16#CCE0F7#,
            when Tone_Error   => 16#F4CACD#,
            when Tone_Neutral => 16#D6DFEA#)
      else
        (case T is
            when Tone_Live    => 16#1A2E2E#,
            when Tone_Frozen  => 16#251E37#,
            when Tone_Input   => 16#162A39#,
            when Tone_Stale   => 16#312517#,
            when Tone_Stream  => 16#17273B#,
            when Tone_Error   => 16#311A1E#,
            when Tone_Neutral => 16#202833#));

   function Tone_Body_Top (T : Node_Tone; Light : Boolean := False) return Color is
     (if Light then
        (case T is
            when Tone_Frozen  => 16#FAF8FE#,
            when Tone_Input   => 16#F6FBFE#,
            when Tone_Stale   => 16#FEFBF5#,
            when Tone_Error   => 16#FEF7F7#,
            when others       => 16#FAFCFE#)
      else
        (case T is
            when Tone_Frozen  => 16#1C1B28#,
            when Tone_Input   => 16#17222D#,
            when Tone_Stale   => 16#221E1A#,
            when Tone_Error   => 16#231A1D#,
            when others       => 16#1B222D#));

   function Tone_Body_Bottom (T : Node_Tone; Light : Boolean := False) return Color is
     (if Light then
        (case T is
            when Tone_Frozen  => 16#F2EEFA#,
            when Tone_Input   => 16#EEF6FA#,
            when Tone_Stale   => 16#F9F2E6#,
            when Tone_Error   => 16#F9EDED#,
            when others       => 16#F1F5FA#)
      else
        (case T is
            when Tone_Frozen  => 16#161522#,
            when Tone_Input   => 16#131C26#,
            when Tone_Stale   => 16#1B1815#,
            when Tone_Error   => 16#1B1417#,
            when others       => 16#151B24#));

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
   --  Background dot grid (major + minor, zoom-aware, clipped to repair rect)
   ---------------------------------------------------------------------------
   procedure Draw_Background (C : Canvas; Bounds : Rect; V : Viewport; Base, Grid, Major : Color) is
      Active     : constant Rect := Clamp_Rect (C, Bounds);
      Step_I     : constant Integer := Integer (Positive'Max (12, (24 * Natural (V.Zoom)) / 100));
      Major_Span : constant Integer := Step_I * 5;
      function Axis_Off (Pan : Integer) return Integer is (Pan mod Major_Span);
      function Axis_Start (B_Orig, A_Orig, Off : Integer) return Integer is
         Base_P : constant Integer := B_Orig + (Off mod Step_I);
      begin
         return (if Base_P < A_Orig - 1 then Base_P + ((A_Orig - 1 - Base_P + Step_I - 1) / Step_I) * Step_I else Base_P);
      end Axis_Start;
      Off_X   : constant Integer := Axis_Off (V.Pan_X);
      Off_Y   : constant Integer := Axis_Off (V.Pan_Y);
      Start_Y : constant Integer := Axis_Start (Integer (Bounds.y), Integer (Active.y), Off_Y);
      GX      : Integer := Axis_Start (Integer (Bounds.x), Integer (Active.x), Off_X);
      GY      : Integer;
   begin
      if Is_Empty (Active) then return; end if;
      Fill_Rect (C, Active, Base);
      while GX < Integer (Active.x + Active.w) loop
         declare
            Is_Major_X : constant Boolean := ((GX - Integer (Bounds.x) - Off_X) mod Major_Span) = 0;
         begin
            GY := Start_Y;
            while GY < Integer (Active.y + Active.h) loop
               if Is_Major_X and then ((GY - Integer (Bounds.y) - Off_Y) mod Major_Span) = 0 then
                  if GX >= Integer (Bounds.x) and then GY >= Integer (Bounds.y)
                    and then GX + 3 <= Integer (Bounds.x + Bounds.w)
                    and then GY + 3 <= Integer (Bounds.y + Bounds.h)
                  then
                     Fill_Rect (C, (Natural (GX), Natural (GY), 2, 2), Major);
                  end if;
               elsif V.Zoom >= 70 and then GX >= Integer (Active.x) and then GY >= Integer (Active.y) then
                  Set_Pixel (C, Natural (GX), Natural (GY), Grid);
               end if;
               GY := GY + Step_I;
            end loop;
         end;
         GX := GX + Step_I;
      end loop;
   end Draw_Background;

   ---------------------------------------------------------------------------
   --  Crisp colorful 12x12 procedural vector icons
   ---------------------------------------------------------------------------
   procedure Draw_Icon
     (C      : Canvas;
      X, Y   : Natural;
      Kind   : Node_Icon;
      Accent : Color)
   is
      procedure Dot (DX, DY : Natural; W, H : Positive; Col : Color := Accent) is
      begin
         Fill_Rect (C, (X + DX, Y + DY, W, H), Col);
      end Dot;
      Light : constant Color := 16#E8F0F8#;
   begin
      case Kind is
         when Icon_Live =>
            --  Glowing lightning bolt
            Dot (6, 0, 3, 2);
            Dot (5, 2, 3, 2);
            Dot (3, 4, 7, 2);
            Dot (5, 6, 3, 2);
            Dot (4, 8, 3, 2);
            Dot (3, 10, 2, 2);
         when Icon_Frozen =>
            --  Crisp snowflake / crystal star
            Dot (5, 0, 2, 12);
            Dot (0, 5, 12, 2);
            Dot (2, 2, 2, 2, Light);
            Dot (8, 2, 2, 2, Light);
            Dot (2, 8, 2, 2, Light);
            Dot (8, 8, 2, 2, Light);
            Dot (4, 4, 4, 4);
         when Icon_Stale | Icon_Run =>
            --  Solid play triangle
            Dot (2, 1, 2, 10);
            Dot (4, 2, 2, 8);
            Dot (6, 3, 2, 6);
            Dot (8, 4, 2, 4);
            Dot (10, 5, 1, 2);
         when Icon_Input =>
            --  Two horizontal slider tracks with bright thumbs
            Dot (0, 3, 12, 2, 16#4A6075#);
            Dot (6, 1, 4, 6, Accent);
            Dot (0, 8, 12, 2, 16#4A6075#);
            Dot (2, 6, 4, 6, Light);
         when Icon_Table =>
            --  Crisp 3-row data grid
            Dot (0, 1, 12, 3, Accent);
            Dot (0, 5, 5, 2, Light);
            Dot (6, 5, 6, 2, 16#7D94AA#);
            Dot (0, 8, 5, 2, Light);
            Dot (6, 8, 6, 2, 16#7D94AA#);
            Dot (0, 11, 12, 1, 16#4A6075#);
         when Icon_Edit =>
            --  Diagonal golden pencil
            Dot (8, 1, 3, 3, Light);
            Dot (6, 3, 3, 3, Accent);
            Dot (4, 5, 3, 3, Accent);
            Dot (2, 7, 3, 3, Accent);
            Dot (1, 9, 2, 2, 16#E0A860#);
         when Icon_Filter =>
            --  Funnel glyph
            Dot (0, 1, 12, 2);
            Dot (2, 3, 8, 2);
            Dot (4, 5, 4, 3);
            Dot (5, 8, 2, 4);
         when Icon_Process =>
            --  Terminal prompt >_
            Dot (1, 2, 2, 2);
            Dot (3, 4, 2, 2);
            Dot (5, 5, 2, 2);
            Dot (3, 7, 2, 2);
            Dot (1, 9, 2, 2);
            Dot (6, 9, 5, 2, Light);
         when Icon_Stream =>
            --  Flowing parallel wave chevrons
            Dot (1, 2, 4, 2);
            Dot (5, 4, 4, 2);
            Dot (9, 2, 2, 2);
            Dot (1, 7, 4, 2, Light);
            Dot (5, 9, 4, 2, Light);
            Dot (9, 7, 2, 2, Light);
         when Icon_Error =>
            --  Alert diamond with !
            Dot (4, 1, 4, 2);
            Dot (2, 3, 8, 6);
            Dot (4, 9, 4, 2);
            Dot (5, 3, 2, 4, 16#1B1417#);
            Dot (5, 8, 2, 2, 16#1B1417#);
         when Icon_Tidy =>
            --  Aligned 3-node DAG layout icon
            Dot (0, 4, 4, 4, Accent);
            Dot (4, 5, 3, 2, 16#7D94AA#);
            Dot (7, 1, 5, 4, Light);
            Dot (7, 7, 5, 4, Light);
         when Icon_Zoom_In =>
            Dot (5, 1, 2, 10);
            Dot (1, 5, 10, 2);
         when Icon_Zoom_Out =>
            Dot (1, 5, 10, 2);
         when Icon_Fit =>
            --  Four corner brackets
            Dot (0, 0, 4, 2); Dot (0, 0, 2, 4);
            Dot (8, 0, 4, 2); Dot (10, 0, 2, 4);
            Dot (0, 10, 4, 2); Dot (0, 8, 2, 4);
            Dot (8, 10, 4, 2); Dot (10, 8, 2, 4);
            Dot (4, 4, 4, 4, Light);
         when Icon_Add =>
            Dot (5, 1, 2, 10);
            Dot (1, 5, 10, 2);
         when Icon_Pin =>
            --  Thumbtack / pin diamond
            Dot (4, 1, 4, 4);
            Dot (2, 5, 8, 2, Light);
            Dot (5, 7, 2, 4);
         when Icon_Sort_Asc =>
            Dot (5, 2, 2, 2);
            Dot (3, 4, 6, 2);
            Dot (1, 6, 10, 2);
         when Icon_Sort_Desc =>
            Dot (1, 3, 10, 2);
            Dot (3, 5, 6, 2);
            Dot (5, 7, 2, 2);
         when Icon_Expand =>
            --  Diagonal expand corners (top-right + bottom-left arrows)
            Dot (6, 1, 5, 2); Dot (9, 1, 2, 5);
            Dot (7, 4, 2, 2, Light);
            Dot (1, 9, 5, 2); Dot (1, 6, 2, 5);
            Dot (3, 7, 2, 2, Light);
         when Icon_Delete =>
            --  Crisp 10x10 X mark
            for K in 0 .. 7 loop
               Dot (2 + K, 2 + K, 2, 2);
               Dot (9 - K, 2 + K, 2, 2);
            end loop;
         when Icon_Undo =>
            --  Curved left-pointing undo arrow
            Dot (3, 1, 2, 2);
            Dot (1, 3, 4, 2);
            Dot (3, 5, 2, 2);
            Dot (4, 3, 6, 2);
            Dot (9, 4, 2, 5);
            Dot (5, 8, 5, 2);
         when Icon_Shield =>
            --  Protective shield glyph (trust membrane / isolated zone)
            Dot (2, 1, 8, 2);
            Dot (1, 3, 10, 4);
            Dot (2, 7, 8, 2);
            Dot (4, 9, 4, 2);
            Dot (5, 11, 2, 1);
            Dot (5, 4, 2, 3, Light);
         when Icon_Lock =>
            --  Padlock glyph (offline / key-locked vault)
            Dot (3, 1, 6, 2, Light);
            Dot (3, 3, 2, 2, Light);
            Dot (7, 3, 2, 2, Light);
            Dot (2, 5, 8, 6);
            Dot (5, 7, 2, 2, Light);
         when Icon_Globe =>
            --  Network globe glyph (online / web compartment)
            Dot (3, 1, 6, 2);
            Dot (1, 3, 10, 6);
            Dot (3, 9, 6, 2);
            Dot (2, 5, 8, 2, Light);
            Dot (5, 2, 2, 8, Light);
         when Icon_Key =>
            --  Hardware / passphrase key glyph
            Dot (1, 3, 5, 5);
            Dot (2, 4, 3, 3, Light);
            Dot (6, 5, 5, 2);
            Dot (9, 7, 2, 2);
            Dot (7, 7, 1, 2);
      end case;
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
      IX : constant Natural := R.x + (if R.w > 12 then (R.w - 12) / 2 else 0);
      IY : constant Natural := R.y + (if R.h > 12 then (R.h - 12) / 2 else 0);
   begin
      Draw_Button_Frame (C, R, Colors, Style);
      Draw_Icon (C, IX, IY, Kind, Accent);
   end Draw_Icon_Button;

   ---------------------------------------------------------------------------
   --  Antialiased circular 3D beveled metallic port socket (9px diameter)
   ---------------------------------------------------------------------------
   procedure Draw_Port
     (C      : Canvas;
      Bounds : Rect;
      CX, CY : Integer;
      Fill   : Color;
      Hot    : Boolean := False)
   is
      Ring_Dark  : constant Color := 16#0A0F16#;
      Ring_Metal : constant Color := (if Hot then 16#DCE8F5# else 16#4F637A#);
      Ring_Hi    : constant Color := 16#FFFFFF#;
      --  Radii in 1/16 px units (1.0 px = 16).
      R_Outer : constant Integer := (if Hot then 82 else 72);  --  5.1 px / 4.5 px
      R_Metal : constant Integer := (if Hot then 68 else 58);  --  4.25 px / 3.6 px
      R_Inner : constant Integer := (if Hot then 52 else 42);  --  3.25 px / 2.6 px
   begin
      if CX < Integer (Bounds.x) + 6 or else CX + 6 > Integer (Bounds.x + Bounds.w)
        or else CY < Integer (Bounds.y) + 6 or else CY + 6 > Integer (Bounds.y + Bounds.h)
      then
         return;
      end if;
      for DY in -5 .. 5 loop
         for DX in -5 .. 5 loop
            declare
               Dist    : constant Integer := Integer (ISqrt (Integer_64 ((DX * 16) * (DX * 16) + (DY * 16) * (DY * 16))));
               Out_Cov : constant Integer :=
                 Integer'Max (0, Integer'Min (255, ((R_Outer + 8 - Dist) * 255) / 16));
               Met_Cov : constant Integer :=
                 Integer'Max (0, Integer'Min (255, ((R_Metal + 8 - Dist) * 255) / 16));
               In_Cov  : constant Integer :=
                 Integer'Max (0, Integer'Min (255, ((R_Inner + 8 - Dist) * 255) / 16));
            begin
               if Out_Cov > 0 then
                  Blend_Clipped (C, Bounds, CX + DX, CY + DY, Ring_Dark, Unsigned_8 (Out_Cov));
               end if;
               if Met_Cov > 0 then
                  Blend_Clipped (C, Bounds, CX + DX, CY + DY, Ring_Metal, Unsigned_8 (Met_Cov));
               end if;
               if In_Cov > 0 then
                  Blend_Clipped (C, Bounds, CX + DX, CY + DY, Fill, Unsigned_8 (In_Cov));
               end if;
            end;
         end loop;
      end loop;
      --  Soft specular glint top-left of jack LED core
      Blend_Clipped (C, Bounds, CX - 1, CY - 1, Ring_Hi, (if Hot then 235 else 185));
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

      --  Tangent-aligned sleek antialiased directional flow chevron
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
               Tip_X : constant Integer := Mid_X + (UX * 3) / 2;
               Tip_Y : constant Integer := Mid_Y + (UY * 3) / 2;
               W1_X  : constant Integer := Mid_X - (UX * 5) / 2 + (PX * 11) / 4;
               W1_Y  : constant Integer := Mid_Y - (UY * 5) / 2 + (PY * 11) / 4;
               W2_X  : constant Integer := Mid_X - (UX * 5) / 2 - (PX * 11) / 4;
               W2_Y  : constant Integer := Mid_Y - (UY * 5) / 2 - (PY * 11) / 4;
            begin
               Draw_AA_Segment (C, Active, W1_X, W1_Y, Tip_X, Tip_Y, Core_Col, Opacity => 250, Wide => Hot, Include_End => True);
               Draw_AA_Segment (C, Active, W2_X, W2_Y, Tip_X, Tip_Y, Core_Col, Opacity => 250, Wide => Hot, Include_End => True);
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
                  begin
                     Fill_Vertical_Gradient (PC, PR, Top_C, Bot_C);
                     Stroke_Rect (PC, PR, Colors.highlight, Colors.darkShadow);
                     Fill_Rect (PC, (PR.x + 1, PR.y + 1, 3, PR.h - 2), Accent);
                     Draw_Styled_Text_Transparent
                       (PC, PR.x + 8, Text_Y, Full_Lbl,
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
      Accent_Override : Color := 0)
   is
      Z_Num, Z_Den : Client_Canvas_Geometry.Component;
      SX : constant Integer := World_To_Screen_X (V, Bounds, World_X);
      SY : constant Integer := World_To_Screen_Y (V, Bounds, World_Y);
      SW, SH : Natural;
      Header_H : constant Natural := 28;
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

      --  Screen-space visible frame for drop shadow and exterior metrics.
      declare
         Active : constant Rect := Clamp_Rect (C, Bounds);
         FX : constant Natural := Natural (Integer'Max (Integer (Bounds.x), SX));
         FY : constant Natural := Natural (Integer'Max (Integer (Bounds.y), SY));
         RX : constant Integer := Integer'Min (Integer (Bounds.x + Bounds.w), SX + Integer (SW));
         BY : constant Integer := Integer'Min (Integer (Bounds.y + Bounds.h), SY + Integer (SH));
      begin
         if Is_Empty (Active)
           or else RX <= Integer (FX) + 4 or else BY <= Integer (FY) + 4
           or else SX + Integer (SW) + 5 <= Integer (Active.x)
           or else SX - 4 >= Integer (Active.x + Active.w)
           or else SY + Integer (SH) + 5 <= Integer (Active.y)
           or else SY - 4 >= Integer (Active.y + Active.h)
         then
            return;
         end if;
         Metrics.Frame := (x => FX, y => FY, w => Natural (RX - Integer (FX)), h => Natural (BY - Integer (FY)));

         --  Soft 3D drop shadow offset (+3, +4) in screen space inside viewport
         --  (drawn even when only the shadow strip intersects the repair clip).
         if FX + Metrics.Frame.w + 3 <= Bounds.x + Bounds.w
           and then FY + Metrics.Frame.h + 4 <= Bounds.y + Bounds.h
         then
            declare
               Shadow : constant Color := (if Light then 16#C5D0DC# else 16#0C1018#);
            begin
               Fill_Rect (C, (FX + 3, FY + Metrics.Frame.h, Metrics.Frame.w, 4), Shadow);
               Fill_Rect (C, (FX + Metrics.Frame.w, FY + 3, 3, Metrics.Frame.h + 1), Shadow);
            end;
         end if;
      end;

      NC := Scaled_Sub_Canvas (C, Bounds, SX, SY, World_W, World_H, Z_Num, Z_Den);
      if NC.addr = System.Null_Address then
         return;
      end if;
      Metrics.Node_Canvas := NC;
      Metrics.Visible := True;

      --  Everything inside the node draws at clean 100% logical scale onto NC!
      declare
         FR : constant Rect := (x => 0, y => 0, w => World_W, h => World_H);
         Head_H : constant Natural := Natural'Min (Header_H, World_H);
         Header_R : constant Rect := (x => 2, y => 2,
                                      w => (if World_W > 4 then World_W - 4 else 1),
                                      h => (if Head_H > 2 then Head_H - 2 else 1));
         Body_Top_Y : constant Natural := Head_H;
         Body_H : constant Natural := (if World_H > Head_H + 4 then World_H - Head_H - 4 else 0);
         Border_Light : constant Color :=
           (if Selected then Accent elsif Hovered then Colors.highlight else Colors.edge);
         Border_Dark : constant Color :=
           (if Selected then Accent else Colors.darkShadow);
      begin
         --  Body mild vertical gradient
         Fill_Vertical_Gradient (NC, FR, Tone_Body_Top (Tone, Light), Tone_Body_Bottom (Tone, Light));

         --  Header mild vertical gradient
         Fill_Vertical_Gradient (NC, Header_R, Hdr_Top, Hdr_Bot);

         --  Subtle 1px header separator rule
         if Body_Top_Y < World_H then
            Fill_Rect (NC, (1, Body_Top_Y, (if World_W > 2 then World_W - 2 else 1), 1),
                       (if Light then 16#C2CEDB# else 16#334254#));
         end if;

         --  Left colored accent rail (3px wide, full height)
         Fill_Rect (NC, (1, 1, 3, (if World_H > 2 then World_H - 2 else 1)), Accent);

         --  3D raised beveled outer border
         Stroke_Rect (NC, FR, Border_Light, Border_Dark);
         if Selected and then World_W > 4 and then World_H > 4 then
            Stroke_Rect (NC, (1, 1, World_W - 2, World_H - 2), Accent, Accent);
         end if;

         --  Header contents: colorful icon + [%N] pill + bold title + small type tag
         declare
            HC : constant Canvas := With_Clip (NC, Header_R);
            Cursor_X : Natural := Header_R.x + 6;
            Text_Right : constant Natural :=
              (if Header_R.w > Right_Reserve + 8
               then Header_R.x + Header_R.w - Right_Reserve
               else Header_R.x + Header_R.w);
            Mid_Y : constant Natural :=
              Header_R.y + (if Header_R.h > 12 then (Header_R.h - 12) / 2 else 0);
         begin
            if Header_R.w >= 28 then
               Draw_Icon (HC, Cursor_X, Mid_Y, Icon, Accent);
               Cursor_X := Cursor_X + 16;
            end if;

            if Badge'Length > 0 and then Cursor_X + 24 < Text_Right then
               declare
                  BW : constant Natural := Natural'Min (UI_Text_Width (Badge) + 10, Header_R.w / 2);
                  BH : constant Natural := Natural'Min (18, (if Header_R.h > 2 then Header_R.h - 2 else Header_R.h));
                  BY_Pos : constant Natural := Header_R.y + (if Header_R.h > BH then (Header_R.h - BH) / 2 else 0);
                  BR : constant Rect := (Cursor_X, BY_Pos, BW, BH);
               begin
                  Fill_Vertical_Gradient
                    (HC, BR,
                     (if Light then 16#FFFFFF# else 16#35455C#),
                     (if Light then 16#E3EBF3# else 16#263345#));
                  Stroke_Rect
                    (HC, BR,
                     (if Light then 16#FFFFFF# else 16#657B96#),
                     (if Light then 16#A8B7C7# else 16#121822#));
                  Draw_Styled_Text_Transparent
                    (HC, BR.x + 5, BR.y + (if BH > 14 then (BH - 14) / 2 else 0),
                     Badge, Accent, Emphasis_Face, Body_Size);
                  Cursor_X := Cursor_X + BW + 6;
               end;
            end if;

            if Title'Length > 0 and then Cursor_X + 16 < Text_Right then
               declare
                  Avail : constant Natural := Text_Right - Cursor_X - 4;
                  Fitted : constant String := Fit_UI_Text (Title, Avail);
                  TY : constant Natural :=
                    Header_R.y + (if Header_R.h > 15 then (Header_R.h - 15) / 2 else 0);
               begin
                  Draw_Styled_Text_Transparent
                    (HC, Cursor_X, TY, Fitted, Colors.text, Emphasis_Face, Body_Size);
                  Cursor_X := Cursor_X + Emphasis_Text_Width (Fitted) + 6;
               end;
            end if;

            if Type_Tag'Length > 0 and then Cursor_X + 20 < Text_Right then
               declare
                  Avail : constant Natural := Text_Right - Cursor_X - 4;
                  Fitted : constant String := Fit_UI_Text (Type_Tag, Avail);
                  TY : constant Natural :=
                    Header_R.y + (if Header_R.h > 12 then (Header_R.h - 12) / 2 else 0);
               begin
                  Draw_Styled_Text_Transparent
                    (HC, Cursor_X, TY, Fitted, Colors.muted, Interface_Face, Superscript_Size);
               end;
            end if;
         end;

         Metrics.Header := Header_R;
         if Body_H >= 6 and then World_W > 12 then
            Metrics.Body_Area := (x => 7, y => Body_Top_Y + 3,
                                  w => World_W - 11, h => Body_H - 2);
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
