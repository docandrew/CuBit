------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body Desktop_Screensaver with SPARK_Mode => On is

   function Triangle_Wave (Step : Unsigned_64; Span : Screen_Coord) return Screen_Coord
     with Post => Triangle_Wave'Result <= Span
   is
      Period_N : Natural;
      Period_U : Unsigned_64;
      Phase_U  : Unsigned_64;
      Phase_N  : Natural;
   begin
      if Span = 0 then
         return 0;
      end if;
      Period_N := Natural (Span) * 2;
      Period_U := Unsigned_64 (Period_N);
      Phase_U  := Step mod Period_U;
      if Phase_U >= Period_U then
         return 0;
      end if;
      Phase_N := Natural (Phase_U);
      if Phase_N <= Span then
         return Screen_Coord (Phase_N);
      elsif Phase_N <= Period_N then
         return Screen_Coord (Period_N - Phase_N);
      else
         return 0;
      end if;
   end Triangle_Wave;

   procedure Bounce_Position
     (Elapsed_Ms : Unsigned_64;
      View_X     : Screen_Coord;
      View_Y     : Screen_Coord;
      View_W     : Screen_Coord;
      View_H     : Screen_Coord;
      Box_W      : Plaque_Extent;
      Box_H      : Plaque_Extent;
      Speed_X    : Bounce_Speed;
      Speed_Y    : Bounce_Speed;
      Out_X      : out Natural;
      Out_Y      : out Natural)
   is
      Margin : constant Screen_Coord := 24;
      Span_X : constant Screen_Coord :=
        (if View_W > Box_W + 2 * Margin then View_W - Box_W - 2 * Margin else 0);
      Span_Y : constant Screen_Coord :=
        (if View_H > Box_H + 2 * Margin then View_H - Box_H - 2 * Margin else 0);
      Step_X : constant Unsigned_64 := (Elapsed_Ms * Unsigned_64 (Speed_X)) / 1_000;
      Step_Y : constant Unsigned_64 := (Elapsed_Ms * Unsigned_64 (Speed_Y)) / 1_000;
      Off_X  : constant Screen_Coord :=
        (if View_W > Box_W then (if Span_X > 0 then Margin + Triangle_Wave (Step_X + 73, Span_X)
                                 else (View_W - Box_W) / 2)
         else 0);
      Off_Y  : constant Screen_Coord :=
        (if View_H > Box_H then (if Span_Y > 0 then Margin + Triangle_Wave (Step_Y + 41, Span_Y)
                                 else (View_H - Box_H) / 2)
         else 0);
   begin
      Out_X := View_X + Off_X;
      Out_Y := View_Y + Off_Y;
   end Bounce_Position;

   --  Deterministic star seed table (96 stars, zero runtime RNG allocation).
   Star_Count : constant := 96;
   subtype Star_Index is Positive range 1 .. Star_Count;

   procedure Draw_Starfield
     (Elapsed_Ms : Unsigned_64;
      View_X     : Screen_Coord;
      View_Y     : Screen_Coord;
      View_W     : Screen_Coord;
      View_H     : Screen_Coord)
   is
      Center_X : constant Integer range 0 .. 49_152 := Integer (View_X) + Integer (View_W / 2);
      Center_Y : constant Integer range 0 .. 49_152 := Integer (View_Y) + Integer (View_H / 2);
      Focal    : constant Integer range 200 .. 16_384 :=
        Integer'Max (200, Integer'Min (Integer (View_W), Integer (View_H)) / 2);
      Travel   : constant Unsigned_64 := (Elapsed_Ms * 180) / 1_000;
   begin
      if View_W < 16 or else View_H < 16 then
         return;
      end if;

      for I in Star_Index loop
         declare
            --  Deterministic LCG hash per star index for stable 3D coordinates.
            Seed : constant Unsigned_32 :=
              Unsigned_32 (I) * 2_654_435_761 + 16#9E37_79B9#;
            H1   : constant Unsigned_32 := Seed xor Shift_Right (Seed, 13);
            H2   : constant Unsigned_32 := (H1 * 1_597_334_677) xor Shift_Right (H1, 15);
            SX   : constant Integer range -512 .. 511 := Integer (H1 and 16#3FF#) - 512;
            SY   : constant Integer range -512 .. 511 := Integer (H2 and 16#3FF#) - 512;
            Z0   : constant Unsigned_64 := Unsigned_64 ((Shift_Right (H2, 10) and 16#3FF#) + 1);
            Z_Off_U : constant Unsigned_64 := (1024 + Z0 - (Travel mod 1000)) mod 1000;
            Z_Off   : constant Integer range 0 .. 999 :=
              (if Z_Off_U < 1000 then Integer (Z_Off_U) else 0);
            --  Depth wraps smoothly from 1023 down to 24.
            Z    : constant Integer range 24 .. 1_023 := 24 + Z_Off;
            PX   : constant Integer := Center_X + (SX * Focal) / Z;
            PY   : constant Integer := Center_Y + (SY * Focal) / Z;
            Size : constant Natural :=
              (if Z < 180 then 3 elsif Z < 480 then 2 else 1);
            Lum  : constant Unsigned_32 :=
              Unsigned_32 (Integer'Max (50, Integer'Min (255, 275 - (Z / 4))));
            Tint : constant Unsigned_32 := Shift_Right (H1, 28) and 3;
            R, G, B : Unsigned_32;
            Col  : Unsigned_32;
         begin
            if PX >= Integer (View_X)
              and then PY >= Integer (View_Y)
              and then PX <= Integer (View_X) + Integer (View_W) - Integer (Size)
              and then PY <= Integer (View_Y) + Integer (View_H) - Integer (Size)
            then
               case Tint is
                  when 0 =>
                     --  Cool blue-white star
                     R := (Lum * 210) / 255;
                     G := (Lum * 232) / 255;
                     B := Lum;
                  when 1 =>
                     --  Warm amber-white star
                     R := Lum;
                     G := (Lum * 235) / 255;
                     B := (Lum * 195) / 255;
                  when others =>
                     --  Crisp neutral star
                     R := Lum;
                     G := Lum;
                     B := Lum;
               end case;
               Col := Shift_Left (R, 16) or Shift_Left (G, 8) or B;
               Fill_Rect (Natural (PX), Natural (PY), Size, Size, Col);
            end if;
         end;
      end loop;
   end Draw_Starfield;

   procedure Draw_Clock_Plaque
     (C         : CuBit.UI.Canvas;
      Time_Text : String;
      Date_Text : String;
      Theme     : CuBit.UI.Theme)
     with SPARK_Mode => Off
   is
      W      : constant Natural := C.Width;
      H      : constant Natural := C.Height;
      Frame  : constant CuBit.UI.Rect := (0, 0, W, H);
      Inner  : constant CuBit.UI.Rect :=
        (if W > 12 and then H > 12 then (6, 6, W - 12, H - 12) else Frame);
      Face_Top    : constant CuBit.UI.Color := 16#001B_2230#;
      Face_Bottom : constant CuBit.UI.Color := 16#0011_1620#;
      Bevel_Hi    : constant CuBit.UI.Color := 16#0038_4660#;
      Bevel_Lo    : constant CuBit.UI.Color := 16#0008_0B11#;
      Text_Main   : constant CuBit.UI.Color := 16#00EB_F2FF#;
      Text_Sub    : constant CuBit.UI.Color := 16#008E_A4C8#;
      Time_Display : constant String :=
        (if Time_Text'Length > 0 then Time_Text else "CuBit");
      Time_W : constant Natural := CuBit.UI.Emphasis_Text_Width (Time_Display);
      Date_W : constant Natural :=
        (if Date_Text'Length > 0 then CuBit.UI.UI_Text_Width (Date_Text) else 0);
      Hint   : constant String := "Move mouse or press any key";
      Hint_W : constant Natural := CuBit.UI.UI_Text_Width (Hint);
      TX, DX, HX : Natural;
   begin
      if W < 40 or else H < 40 then
         return;
      end if;

      --  3D beveled outer shell
      CuBit.UI.Fill_Vertical_Gradient (C, Frame, Face_Top, Face_Bottom);
      CuBit.UI.Fill_Rect (C, (0, 0, W, 2), Bevel_Hi);
      CuBit.UI.Fill_Rect (C, (0, 0, 2, H), Bevel_Hi);
      CuBit.UI.Fill_Rect (C, (0, H - 2, W, 2), Bevel_Lo);
      CuBit.UI.Fill_Rect (C, (W - 2, 0, 2, H), Bevel_Lo);

      --  Subtle top accent stripe matching current CuBit theme accent
      CuBit.UI.Fill_Rect (C, (2, 2, W - 4, 3), Theme.accent);

      --  Sunken inner display well
      CuBit.UI.Fill_Rect (C, Inner, 16#000B_0F17#);
      CuBit.UI.Fill_Rect (C, (Inner.x, Inner.y, Inner.w, 1), Bevel_Lo);
      CuBit.UI.Fill_Rect (C, (Inner.x, Inner.y, 1, Inner.h), Bevel_Lo);
      CuBit.UI.Fill_Rect (C, (Inner.x, Inner.y + Inner.h - 1, Inner.w, 1), Bevel_Hi);
      CuBit.UI.Fill_Rect (C, (Inner.x + Inner.w - 1, Inner.y, 1, Inner.h), Bevel_Hi);

      TX := (if W > Time_W then (W - Time_W) / 2 else 8);
      CuBit.UI.Draw_Emphasis_Text_Transparent (C, TX, 24, Time_Display, Text_Main);

      if Date_Text'Length > 0 then
         DX := (if W > Date_W then (W - Date_W) / 2 else 8);
         CuBit.UI.Draw_UI_Text_Transparent (C, DX, 52, Date_Text, Text_Sub);
      end if;

      HX := (if W > Hint_W then (W - Hint_W) / 2 else 8);
      CuBit.UI.Draw_UI_Text_Transparent (C, HX, H - 26, Hint, 16#005B_6E8C#);
   end Draw_Clock_Plaque;

   procedure Draw_Emblem_Plaque
     (C          : CuBit.UI.Canvas;
      Elapsed_Ms : Unsigned_64;
      Theme      : CuBit.UI.Theme)
     with SPARK_Mode => Off
   is
      W : constant Natural := C.Width;
      H : constant Natural := C.Height;
      Cycle : constant Natural := Natural ((Elapsed_Ms / 4_000) mod 4);
      Accent_Top : constant CuBit.UI.Color :=
        (case Cycle is
           when 0      => Theme.accent,
           when 1      => 16#0038_98EC#,
           when 2      => 16#002D_B39A#,
           when others => 16#008B_6CE8#);
      Accent_Mid : constant CuBit.UI.Color :=
        (case Cycle is
           when 0      => 16#0024_5E96#,
           when 1      => 16#001F_65A8#,
           when 2      => 16#001C_7A69#,
           when others => 16#005A_44A6#);
      Accent_Dark : constant CuBit.UI.Color :=
        (case Cycle is
           when 0      => 16#0015_3A5E#,
           when 1      => 16#0012_3F6B#,
           when 2      => 16#0011_4C42#,
           when others => 16#0037_296B#);
      Title   : constant String := "CuBit OS";
      Sub     : constant String := "SPARK-Verified Microkernel";
      Title_W : constant Natural := CuBit.UI.Emphasis_Text_Width (Title);
      Sub_W   : constant Natural := CuBit.UI.UI_Text_Width (Sub);
      CX      : constant Natural := W / 2;
      Cube_Y  : constant Natural := 18;
      TX, SX  : Natural;
   begin
      if W < 76 or else H < 128 then
         return;
      end if;

      --  3D beveled badge frame
      CuBit.UI.Fill_Vertical_Gradient (C, (0, 0, W, H), 16#0019_202D#, 16#000E_131C#);
      CuBit.UI.Fill_Rect (C, (0, 0, W, 2), 16#0036_455E#);
      CuBit.UI.Fill_Rect (C, (0, 0, 2, H), 16#0036_455E#);
      CuBit.UI.Fill_Rect (C, (0, H - 2, W, 2), 16#0007_0A0F#);
      CuBit.UI.Fill_Rect (C, (W - 2, 0, 2, H), 16#0007_0A0F#);

      --  Geometric 3D beveled CuBit cube emblem (layered stepped bevels)
      --  Outer shadow base
      CuBit.UI.Fill_Rect (C, (CX - 34, Cube_Y + 4, 68, 68), 16#0009_0D14#);
      --  Main cube body (top light face, left mid face, right deep face)
      CuBit.UI.Fill_Rect (C, (CX - 32, Cube_Y, 64, 22), Accent_Top);
      CuBit.UI.Fill_Rect (C, (CX - 32, Cube_Y + 22, 32, 42), Accent_Mid);
      CuBit.UI.Fill_Rect (C, (CX, Cube_Y + 22, 32, 42), Accent_Dark);
      --  Crisp 3D specular highlight & inner inset core
      CuBit.UI.Fill_Rect (C, (CX - 32, Cube_Y, 64, 2), 16#00C8_E4FF#);
      CuBit.UI.Fill_Rect (C, (CX - 32, Cube_Y, 2, 64), 16#0084_B8E8#);
      CuBit.UI.Fill_Rect (C, (CX - 14, Cube_Y + 18, 28, 28), 16#000E_141E#);
      CuBit.UI.Fill_Rect (C, (CX - 10, Cube_Y + 22, 20, 20), Accent_Top);
      CuBit.UI.Fill_Rect (C, (CX - 10, Cube_Y + 22, 20, 2), 16#00E6_F3FF#);

      TX := (if W > Title_W then (W - Title_W) / 2 else 8);
      CuBit.UI.Draw_Emphasis_Text_Transparent (C, TX, Cube_Y + 78, Title, 16#00ED_F4FF#);

      SX := (if W > Sub_W then (W - Sub_W) / 2 else 8);
      CuBit.UI.Draw_UI_Text_Transparent (C, SX, Cube_Y + 104, Sub, 16#007B_92B5#);
   end Draw_Emblem_Plaque;
end Desktop_Screensaver;
