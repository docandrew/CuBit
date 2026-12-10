------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Pure integer 3D-beveled RGB/HSV Color Wheel widget implementation.
------------------------------------------------------------------------------
with Interfaces; use Interfaces;

package body CuBit.UI.Color_Wheel is

   function ISqrt (N : Natural) return Natural is
      X, Y : Natural;
   begin
      if N = 0 then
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

   --  Quarter-wave sine table (0..90 degrees, scaled by 1024) for placing the
   --  reticle accurately with pure integer arithmetic.
   Sin_Table : constant array (0 .. 90) of Natural :=
     [0,   18,  36,  54,  71,  89, 107, 125, 143, 160,
      178, 195, 213, 230, 248, 265, 282, 299, 316, 333,
      350, 367, 384, 400, 416, 433, 449, 465, 481, 496,
      512, 527, 543, 558, 573, 587, 602, 616, 630, 644,
      658, 672, 685, 698, 711, 724, 737, 749, 761, 773,
      784, 796, 807, 818, 828, 839, 849, 859, 868, 878,
      887, 896, 904, 912, 920, 928, 935, 943, 949, 956,
      962, 968, 974, 979, 984, 989, 994, 998, 1002, 1005,
      1008, 1011, 1014, 1016, 1018, 1020, 1021, 1022, 1023, 1024,
      1024];

   function Sin_1024 (Deg : Hue_Degree) return Integer is
   begin
      if Deg <= 90 then
         return Integer (Sin_Table (Deg));
      elsif Deg <= 180 then
         return Integer (Sin_Table (180 - Deg));
      elsif Deg <= 270 then
         return -Integer (Sin_Table (Deg - 180));
      else
         return -Integer (Sin_Table (360 - Deg));
      end if;
   end Sin_1024;

   function Cos_1024 (Deg : Hue_Degree) return Integer is
   begin
      return Sin_1024 ((Deg + 90) mod 360);
   end Cos_1024;

   --  Fast octant integer atan2 returning 0..359 degrees (< 0.35 deg max error).
   --  Angle 0 is +X (3 o'clock = Red), increasing clockwise on screen (+Y down)
   --  for intuitive visual mapping around the circle.
   function Atan2_Deg (DY, DX : Integer) return Hue_Degree is
      AX : constant Integer := abs DX;
      AY : constant Integer := abs DY;
      Oct : Integer;
      Raw : Integer;
   begin
      if AX = 0 and then AY = 0 then
         return 0;
      end if;
      --  For 0 <= r = min/max <= 1, atan(r) ≈ 45*r + 15.6*r*(1-r) degrees.
      if AX >= AY then
         declare
            R_Num : constant Integer := (AY * 1024) / AX;
            Corr  : constant Integer := (16 * R_Num * (1024 - R_Num)) / (1024 * 1024);
         begin
            Oct := (45 * R_Num) / 1024 + Corr;
         end;
         if DX >= 0 and then DY >= 0 then
            Raw := Oct;
         elsif DX < 0 and then DY >= 0 then
            Raw := 180 - Oct;
         elsif DX < 0 and then DY < 0 then
            Raw := 180 + Oct;
         else
            Raw := 360 - Oct;
         end if;
      else
         declare
            R_Num : constant Integer := (AX * 1024) / AY;
            Corr  : constant Integer := (16 * R_Num * (1024 - R_Num)) / (1024 * 1024);
         begin
            Oct := (45 * R_Num) / 1024 + Corr;
         end;
         if DX >= 0 and then DY >= 0 then
            Raw := 90 - Oct;
         elsif DX < 0 and then DY >= 0 then
            Raw := 90 + Oct;
         elsif DX < 0 and then DY < 0 then
            Raw := 270 - Oct;
         else
            Raw := 270 + Oct;
         end if;
      end if;
      return Hue_Degree (Raw mod 360);
   end Atan2_Deg;

   function HSV_To_RGB
     (H : Hue_Degree;
      S : Byte_Level;
      V : Byte_Level) return Color
   is
      Region : constant Natural := H / 60;
      Rem_H  : constant Natural := H mod 60;
      P      : constant Natural := (V * (255 - S)) / 255;
      Q      : constant Natural := (V * (255 - (S * Rem_H) / 60)) / 255;
      T      : constant Natural := (V * (255 - (S * (60 - Rem_H)) / 60)) / 255;
      R, G, B : Natural;
   begin
      if S = 0 then
         R := V;
         G := V;
         B := V;
      else
         case Region is
            when 0      => R := V; G := T; B := P;
            when 1      => R := Q; G := V; B := P;
            when 2      => R := P; G := V; B := T;
            when 3      => R := P; G := Q; B := V;
            when 4      => R := T; G := P; B := V;
            when others => R := V; G := P; B := Q;
         end case;
      end if;
      return Color
        (Shift_Left (Unsigned_32 (Natural'Min (255, R)), 16)
         or Shift_Left (Unsigned_32 (Natural'Min (255, G)), 8)
         or Unsigned_32 (Natural'Min (255, B)));
   end HSV_To_RGB;

   procedure RGB_To_HSV
     (C : Color;
      H : out Hue_Degree;
      S : out Byte_Level;
      V : out Byte_Level)
   is
      R   : constant Natural := Natural (Shift_Right (Unsigned_32 (C), 16) and 16#FF#);
      G   : constant Natural := Natural (Shift_Right (Unsigned_32 (C), 8) and 16#FF#);
      B   : constant Natural := Natural (Unsigned_32 (C) and 16#FF#);
      Max_C : constant Natural := Natural'Max (R, Natural'Max (G, B));
      Min_C : constant Natural := Natural'Min (R, Natural'Min (G, B));
      Delta_C : constant Natural := Max_C - Min_C;
      Raw_H : Integer := 0;
   begin
      V := Byte_Level (Max_C);
      if Max_C = 0 or else Delta_C = 0 then
         S := 0;
         H := 0;
         return;
      end if;
      S := Byte_Level ((Delta_C * 255) / Max_C);
      if Max_C = R then
         Raw_H := (60 * (Integer (G) - Integer (B))) / Integer (Delta_C);
      elsif Max_C = G then
         Raw_H := 120 + (60 * (Integer (B) - Integer (R))) / Integer (Delta_C);
      else
         Raw_H := 240 + (60 * (Integer (R) - Integer (G))) / Integer (Delta_C);
      end if;
      while Raw_H < 0 loop
         Raw_H := Raw_H + 360;
      end loop;
      H := Hue_Degree (Raw_H mod 360);
   end RGB_To_HSV;

   function Format_Hex (C : Color) return String is
      Digits_Str : constant String (1 .. 16) := "0123456789ABCDEF";
      Res        : String (1 .. 7) := "#000000";
      Val        : Unsigned_32 := Unsigned_32 (C);
   begin
      for I in reverse 2 .. 7 loop
         Res (I) := Digits_Str (Natural (Val and 16#F#) + 1);
         Val := Shift_Right (Val, 4);
      end loop;
      return Res;
   end Format_Hex;

   function Compute_Layout (Bounds : Rect) return Picker_Layout is
      L        : Picker_Layout;
      Wheel_D  : constant Natural :=
        Natural'Max (56, Natural'Min (Bounds.h - 4, 112));
      Rad      : constant Natural := (if Wheel_D > 8 then (Wheel_D - 8) / 2 else 24);
      Bar_X    : constant Natural := Bounds.x + Wheel_D + 12;
      Bar_W    : constant Natural := 20;
      Right_X  : constant Natural := Bar_X + Bar_W + 14;
      Right_W  : constant Natural :=
        (if Bounds.x + Bounds.w > Right_X + 4
         then Bounds.x + Bounds.w - Right_X - 4 else 88);
   begin
      L.Wheel_R := (Bounds.x, Bounds.y + (Bounds.h - Wheel_D) / 2, Wheel_D, Wheel_D);
      L.Center_X := L.Wheel_R.x + Wheel_D / 2;
      L.Center_Y := L.Wheel_R.y + Wheel_D / 2;
      L.Radius := Rad;
      L.Val_Bar_R := (Bar_X, L.Wheel_R.y + 4, Bar_W, (if Wheel_D > 8 then Wheel_D - 8 else 48));
      L.Preview_R := (Right_X, L.Wheel_R.y + 4, Natural'Min (Right_W, 132), 34);
      L.Hex_R := (Right_X, L.Preview_R.y + L.Preview_R.h + 6, Natural'Min (Right_W, 132), 20);

      declare
         SW_Y : constant Natural := L.Hex_R.y + L.Hex_R.h + 8;
         Cell : constant Natural := 18;
         Gap  : constant Natural := 4;
      begin
         for I in 1 .. 6 loop
            L.Swatches (I) :=
              (Right_X + (I - 1) * (Cell + Gap), SW_Y, Cell, Cell);
         end loop;
      end;
      return L;
   end Compute_Layout;

   function Point_In (R : Rect; PX, PY : Natural) return Boolean is
     (PX >= R.x and then PX < R.x + R.w
      and then PY >= R.y and then PY < R.y + R.h);

   procedure Hit_Test
     (Bounds     : Rect;
      PX, PY     : Natural;
      Part       : out Picker_Part;
      Swatch_Idx : out Natural)
   is
      L : constant Picker_Layout := Compute_Layout (Bounds);
   begin
      Part := Part_None;
      Swatch_Idx := 0;

      if Point_In (L.Wheel_R, PX, PY) then
         declare
            DX : constant Integer := Integer (PX) - Integer (L.Center_X);
            DY : constant Integer := Integer (PY) - Integer (L.Center_Y);
            R2 : constant Integer := Integer (L.Radius + 4) * Integer (L.Radius + 4);
         begin
            if DX * DX + DY * DY <= R2 then
               Part := Part_Wheel;
               return;
            end if;
         end;
      end if;

      if Point_In (L.Val_Bar_R, PX, PY) then
         Part := Part_Value_Bar;
         return;
      end if;

      for I in 1 .. 6 loop
         if Point_In (L.Swatches (I), PX, PY) then
            Part := Part_Swatch;
            Swatch_Idx := I;
            return;
         end if;
      end loop;
   end Hit_Test;

   procedure Apply_Pointer
     (Bounds  : Rect;
      Part    : Picker_Part;
      PX, PY  : Natural;
      H       : in out Hue_Degree;
      S       : in out Byte_Level;
      V       : in out Byte_Level;
      Changed : out Boolean)
   is
      L : constant Picker_Layout := Compute_Layout (Bounds);
   begin
      Changed := False;
      if Part = Part_Wheel and then L.Radius > 0 then
         declare
            DX   : constant Integer := Integer (PX) - Integer (L.Center_X);
            DY   : constant Integer := Integer (PY) - Integer (L.Center_Y);
            Dist : constant Natural := ISqrt (Natural (DX * DX + DY * DY));
            New_S : constant Byte_Level :=
              Byte_Level (Natural'Min (255, (Dist * 255) / L.Radius));
            New_H : constant Hue_Degree :=
              (if Dist <= 2 then H else Atan2_Deg (DY, DX));
         begin
            if New_H /= H or else New_S /= S then
               H := New_H;
               S := New_S;
               Changed := True;
            end if;
         end;
      elsif Part = Part_Value_Bar and then L.Val_Bar_R.h > 4 then
         declare
            Top_Y : constant Integer := Integer (L.Val_Bar_R.y) + 2;
            Span  : constant Integer := Integer (L.Val_Bar_R.h) - 4;
            Rel   : constant Integer :=
              Integer'Max (0, Integer'Min (Span, Integer (PY) - Top_Y));
            New_V : constant Byte_Level :=
              Byte_Level (Integer'Max (24, 255 - (Rel * 255) / Span));
         begin
            if New_V /= V then
               V := New_V;
               Changed := True;
            end if;
         end;
      end if;
   end Apply_Pointer;

   procedure Draw
     (C       : Canvas;
      Bounds  : Rect;
      Colors  : Theme;
      H       : Hue_Degree;
      S       : Byte_Level;
      V       : Byte_Level;
      Presets : Preset_Array := Default_Presets)
   is
      L       : constant Picker_Layout := Compute_Layout (Bounds);
      Cur_Col : constant Color := HSV_To_RGB (H, S, V);
      Rad     : constant Integer := Integer (L.Radius);
      CX      : constant Integer := Integer (L.Center_X);
      CY      : constant Integer := Integer (L.Center_Y);
      Outer_R : constant Integer := Rad + 3;
   begin
      --  1. Circular 3D recessed HSV color wheel.
      if Rad >= 8 then
         declare
            Y0 : constant Integer := Integer'Max (Integer (Bounds.y), CY - Outer_R);
            Y1 : constant Integer := Integer'Min (Integer (Bounds.y + Bounds.h) - 1, CY + Outer_R);
            X0 : constant Integer := Integer'Max (Integer (Bounds.x), CX - Outer_R);
            X1 : constant Integer := Integer'Min (Integer (Bounds.x + Bounds.w) - 1, CX + Outer_R);
         begin
            for PY in Y0 .. Y1 loop
               for PX in X0 .. X1 loop
                  declare
                     DX : constant Integer := PX - CX;
                     DY : constant Integer := PY - CY;
                     D2 : constant Natural := Natural (DX * DX + DY * DY);
                     D  : constant Natural := ISqrt (D2);
                  begin
                     if Integer (D) <= Rad then
                        declare
                           Hue  : constant Hue_Degree := Atan2_Deg (DY, DX);
                           Sat  : constant Byte_Level :=
                             Byte_Level (Natural'Min (255, (D * 255) / Natural (Rad)));
                           Pix  : constant Color := HSV_To_RGB (Hue, Sat, V);
                        begin
                           if Integer (D) = Rad then
                              --  Antialias outer disc edge cleanly into sunken rim.
                              Blend_Pixel (C, Natural (PX), Natural (PY), Pix, 190);
                           else
                              Blend_Pixel (C, Natural (PX), Natural (PY), Pix, 255);
                           end if;
                        end;
                     elsif Integer (D) <= Outer_R then
                        --  3D sunken circular bezel (top-left shadow, bottom-right highlight).
                        if DX + DY < 0 then
                           if Integer (D) = Rad + 1 then
                              Blend_Pixel (C, Natural (PX), Natural (PY), Colors.darkShadow, 255);
                           else
                              Blend_Pixel (C, Natural (PX), Natural (PY), Colors.shadow, 255);
                           end if;
                        else
                           if Integer (D) = Rad + 1 then
                              Blend_Pixel (C, Natural (PX), Natural (PY), Colors.edge, 255);
                           else
                              Blend_Pixel (C, Natural (PX), Natural (PY), Colors.highlight, 255);
                           end if;
                        end if;
                     end if;
                  end;
               end loop;
            end loop;
         end;

         --  Draw high-contrast 3D selection reticle on the wheel.
         declare
            Dist : constant Integer := (Integer (S) * Rad) / 255;
            RX   : constant Integer := CX + (Dist * Cos_1024 (H)) / 1024;
            RY   : constant Integer := CY + (Dist * Sin_1024 (H)) / 1024;
         begin
            for DY in -5 .. 5 loop
               for DX in -5 .. 5 loop
                  declare
                     D2 : constant Integer := DX * DX + DY * DY;
                     PX : constant Integer := RX + DX;
                     PY : constant Integer := RY + DY;
                  begin
                     if PX >= Integer (Bounds.x) and then PX < Integer (Bounds.x + Bounds.w)
                       and then PY >= Integer (Bounds.y) and then PY < Integer (Bounds.y + Bounds.h)
                     then
                        if D2 in 16 .. 25 then
                           Blend_Pixel (C, Natural (PX), Natural (PY), 16#111827#, 255);
                        elsif D2 in 9 .. 15 then
                           Blend_Pixel (C, Natural (PX), Natural (PY), 16#FFFFFF#, 255);
                        elsif D2 <= 4 then
                           Blend_Pixel (C, Natural (PX), Natural (PY), Cur_Col, 255);
                        end if;
                     end if;
                  end;
               end loop;
            end loop;
         end;
      end if;

      --  2. Vertical 3D beveled Brightness (Value) gradient bar.
      if L.Val_Bar_R.w > 6 and then L.Val_Bar_R.h > 8 then
         Draw_Sunken_Box (C, L.Val_Bar_R, Colors.field, Colors);
         declare
            Top_C : constant Color := HSV_To_RGB (H, S, 255);
            Bot_C : constant Color := HSV_To_RGB (H, S, 24);
            In_R  : constant Rect :=
              (L.Val_Bar_R.x + 2, L.Val_Bar_R.y + 2, L.Val_Bar_R.w - 4, L.Val_Bar_R.h - 4);
            Thumb_Y : constant Natural :=
              In_R.y + ((255 - V) * (if In_R.h > 6 then In_R.h - 6 else 1)) / 255;
         begin
            Fill_Vertical_Gradient (C, In_R, Top_C, Bot_C);
            Draw_Raised_Box (C, (L.Val_Bar_R.x - 2, Thumb_Y, L.Val_Bar_R.w + 4, 7), Colors);
         end;
      end if;

      --  3. Live 3D beveled preview swatch + hex readout + quick-pick presets.
      if L.Preview_R.w > 12 and then L.Preview_R.h > 8 then
         Draw_Sunken_Box (C, L.Preview_R, Cur_Col, Colors);
         declare
            Light_C : constant Color := HSV_To_RGB (H, Byte_Level'Max (0, S - 20), Byte_Level'Min (255, V + 22));
            Dark_C  : constant Color := HSV_To_RGB (H, S, Byte_Level'Max (0, (V * 82) / 100));
            In_P    : constant Rect :=
              (L.Preview_R.x + 2, L.Preview_R.y + 2, L.Preview_R.w - 4, L.Preview_R.h - 4);
         begin
            Fill_Vertical_Gradient (C, In_P, Light_C, Dark_C);
         end;

         Draw_Code_Text_Fitted
           (C, L.Hex_R, L.Hex_R.x + 2, L.Hex_R.y + 2,
            Format_Hex (Cur_Col), Colors.text, Colors.face);

         for I in 1 .. 6 loop
            declare
               SR     : constant Rect := L.Swatches (I);
               Is_Cur : constant Boolean := Presets (I) = Cur_Col;
            begin
               if SR.x + SR.w <= Bounds.x + Bounds.w and then SR.y + SR.h <= Bounds.y + Bounds.h then
                  if Is_Cur then
                     Stroke_Rect (C, (SR.x - 1, SR.y - 1, SR.w + 2, SR.h + 2), Colors.selection, Colors.selection);
                  end if;
                  Draw_Sunken_Box (C, SR, Presets (I), Colors);
               end if;
            end;
         end loop;
      end if;
   end Draw;

end CuBit.UI.Color_Wheel;
