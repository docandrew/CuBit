pragma Ada_2022;
with Desktop_Wallpaper_Store;
with Compositor_Backdrop_Strips;
with Compositor_Image_Sampling;
with Compositor_Sampling;
with Compositor_Text;
with Interfaces; use Interfaces;
with System.Storage_Elements; use System.Storage_Elements;

package body Desktop_Wallpaper is
   package Style_Of renames Desktop_Backdrop_Style;
   subtype Preferences is Style_Of.Backdrop;
   package Store renames Desktop_Wallpaper_Store;
   use type Style_Of.Procedural_Kind;

   type Pixels is array (Natural range <>) of Unsigned_32
     with Convention => C;

   --  A decoded raster is only drawn once it is Ready and is the size the
   --  style was resolved with; until then (or if its file is unavailable)
   --  the backdrop is its flat colour.
   function Image_Ready (Style : Preferences) return Boolean is
     (Style_Of.Has_Image (Style) and then Store.Ready (Style.Image) and then
      Store.Width (Style.Image) = Style.Width and then Store.Height (Style.Image) = Style.Height);
   --  The address of Style's raster, or a null address when it has none.
   function Raster (Style : Preferences) return System.Address is
     (if Image_Ready (Style) then Store.Pixels (Style.Image)
      else System.Null_Address);
   --  The sampled image's size (1 x 1 when there is none: never read).
   function Image_Width (Style : Preferences) return Positive is
     (if Image_Ready (Style) then Style.Width else 1);
   function Image_Height (Style : Preferences) return Positive is
     (if Image_Ready (Style) then Style.Height else 1);

   --  Integer bilinear filtering of the three colour channels:
   --  (A * (256 - Fraction) + B * Fraction + 128) / 256 each, alpha opaque.
   --  Red and blue share one multiply in 16-bit lanes (each lane's sum is at
   --  most 255 * 256 + 128 < 2**16, so no carry crosses lanes), green takes
   --  another: the same pixels as a per-channel loop, two multiplies fewer.
   function Blend (A, B : Unsigned_32; Fraction : Natural)
     return Unsigned_32
   is
      F : constant Unsigned_32 := Unsigned_32 (Fraction);
      G : constant Unsigned_32 := 256 - F;
      Red_Blue : constant Unsigned_32 :=
        (A and 16#00FF_00FF#) * G + (B and 16#00FF_00FF#) * F + 16#0080_0080#;
      Green : constant Unsigned_32 :=
        (A and 16#0000_FF00#) * G + (B and 16#0000_FF00#) * F + 16#0000_8000#;
   begin
      return 16#FF00_0000# or (Shift_Right (Red_Blue, 8) and 16#00FF_00FF#) or
        (Shift_Right (Green, 8) and 16#0000_FF00#);
   end Blend;
   pragma Inline (Blend);

   ---------------------------------------------------------------------------
   --  Resolution-independent Procedural & Smart Vector Wallpaper Engine
   --  Pure integer / fixed-point math (zero libm/FPU dependency, zero heap).
   ---------------------------------------------------------------------------

   function RGB (R, G, B : Integer) return Unsigned_32 is
      CR : constant Unsigned_32 := Unsigned_32 (Integer'Max (0, Integer'Min (255, R)));
      CG : constant Unsigned_32 := Unsigned_32 (Integer'Max (0, Integer'Min (255, G)));
      CB : constant Unsigned_32 := Unsigned_32 (Integer'Max (0, Integer'Min (255, B)));
   begin
      return 16#FF00_0000# or Shift_Left (CR, 16) or Shift_Left (CG, 8) or CB;
   end RGB;
   pragma Inline (RGB);

   function Lerp (A, B : Unsigned_32; T256 : Integer) return Unsigned_32 is
      F : constant Natural := Natural (Integer'Max (0, Integer'Min (256, T256)));
   begin
      return Blend (A, B, F);
   end Lerp;
   pragma Inline (Lerp);

   function Add_Dither (Col : Unsigned_32; Delta_V : Integer) return Unsigned_32 is
      R : constant Integer := Integer (Shift_Right (Col, 16) and 255) + Delta_V;
      G : constant Integer := Integer (Shift_Right (Col, 8) and 255) + Delta_V;
      B : constant Integer := Integer (Col and 255) + Delta_V;
   begin
      return RGB (R, G, B);
   end Add_Dither;
   pragma Inline (Add_Dither);

   Sin_Quarter : constant array (0 .. 64) of Integer :=
     [0, 804, 1608, 2410, 3212, 4011, 4808, 5602,
      6393, 7179, 7962, 8739, 9512, 10278, 11039, 11793,
      12539, 13279, 14010, 14732, 15446, 16151, 16846, 17530,
      18204, 18868, 19519, 20159, 20787, 21403, 22005, 22594,
      23170, 23731, 24279, 24811, 25329, 25832, 26319, 26790,
      27245, 27683, 28105, 28510, 28898, 29268, 29621, 29956,
      30273, 30571, 30852, 31113, 31356, 31580, 31785, 31971,
      32137, 32285, 32412, 32521, 32609, 32678, 32728, 32757,
      32768];

   --  Angle in 0 .. 4095 => 0 .. 2*pi; returns Q15 (-32768 .. 32768).
   function Sin_Q15 (Angle : Integer) return Integer is
      A : constant Natural := Natural (Angle mod 4096);
      Q : constant Natural := A / 1024;
      R : constant Natural := A mod 1024;
      M : Natural;
      Idx, Frac, V0, V1, Val : Integer;
   begin
      if Q = 0 or else Q = 2 then
         M := R;
      else
         M := 1024 - R;
      end if;
      if M = 1024 then
         Val := 32768;
      else
         Idx := M / 16;
         Frac := M mod 16;
         V0 := Sin_Quarter (Idx);
         V1 := Sin_Quarter (Idx + 1);
         Val := V0 + ((V1 - V0) * Frac) / 16;
      end if;
      return (if Q >= 2 then -Val else Val);
   end Sin_Q15;
   pragma Inline (Sin_Q15);

   function Cos_Q15 (Angle : Integer) return Integer is (Sin_Q15 (Angle + 1024));
   pragma Inline (Cos_Q15);

   function ISqrt64 (N : Unsigned_64) return Unsigned_32 is
      X : Unsigned_64 := N;
      Res : Unsigned_64 := 0;
      Bit : Unsigned_64 := Shift_Left (Unsigned_64 (1), 62);
   begin
      while Bit > X loop
         Bit := Shift_Right (Bit, 2);
      end loop;
      while Bit /= 0 loop
         if X >= Res + Bit then
            X := X - (Res + Bit);
            Res := Shift_Right (Res, 1) + Bit;
         else
            Res := Shift_Right (Res, 1);
         end if;
         Bit := Shift_Right (Bit, 2);
      end loop;
      return Unsigned_32 (Res);
   end ISqrt64;

   --  Returns angle in 0 .. 4095 (0 = +X, 1024 = +Y, 2048 = -X, 3072 = -Y).
   function Atan2_4096 (DY, DX : Integer_64) return Natural is
      AX : constant Integer_64 := abs DX;
      AY : constant Integer_64 := abs DY;
      U, V, T, Oct : Integer_64;
      Ang : Integer;
   begin
      if AX = 0 and then AY = 0 then
         return 0;
      end if;
      if AX >= AY then
         U := AY;
         V := AX;
      else
         U := AX;
         V := AY;
      end if;
      T := (U * 1024) / V;
      Oct := (T * (1304 - (T * 280) / 1024)) / 2048;
      if AX >= AY then
         Ang := Integer (Oct);
      else
         Ang := 1024 - Integer (Oct);
      end if;
      if DX < 0 then
         Ang := 2048 - Ang;
      end if;
      if DY < 0 then
         Ang := (4096 - Ang) mod 4096;
      end if;
      return Natural (Ang mod 4096);
   end Atan2_4096;

   function Hash32 (Seed : Unsigned_32) return Unsigned_32 is
      X : Unsigned_32 := Seed xor 16#9E37_79B9#;
   begin
      X := (X xor Shift_Right (X, 16)) * 16#45D9_F3B#;
      X := (X xor Shift_Right (X, 16)) * 16#45D9_F3B#;
      return X xor Shift_Right (X, 16);
   end Hash32;
   pragma Inline (Hash32);

   --  Procedural drawing context bound to a target buffer and clip rectangle.
   --  All logical canvas coordinates are in [0 .. CW - 1] x [0 .. CH - 1],
   --  offset by (OX, OY) inside the target buffer; writes are clipped strictly
   --  to [Clip_X .. Clip_X + Clip_W - 1] x [Clip_Y .. Clip_Y + Clip_H - 1]
   --  in canvas coordinates.
   procedure Render_Procedural_Rect
     (Target : System.Address; Pitch : Positive;
      Origin_X, Origin_Y : Natural;
      CW, CH : Positive;
      Clip_X, Clip_Y, Clip_W, Clip_H : Natural;
      Style : Style_Of.Backdrop)
   is
      CX0 : constant Natural := Clip_X;
      CY0 : constant Natural := Clip_Y;
      CX1 : constant Natural := Clip_X + Clip_W;
      CY1 : constant Natural := Clip_Y + Clip_H;
      Min_Dim : constant Positive := Positive'Min (CW, CH);
      Clock : constant Style_Of.Procedural_Clock :=
        Style_Of.Effective_Clock (Style.Procedural, Style.Clock);

      procedure Put_Pixel (X, Y : Integer; Col : Unsigned_32) is
      begin
         if X >= Integer (CX0) and then X < Integer (CX1) and then
           Y >= Integer (CY0) and then Y < Integer (CY1)
         then
            declare
               P : Unsigned_32 with Import, Address => Target +
                 Storage_Offset ((Origin_Y + Natural (Y)) * Pitch + (Origin_X + Natural (X)) * 4);
            begin
               P := Col;
            end;
         end if;
      end Put_Pixel;
      pragma Inline (Put_Pixel);

      procedure Mix_Pixel (X, Y : Integer; Col : Unsigned_32; Alpha255 : Integer) is
      begin
         if Alpha255 <= 0 then
            return;
         end if;
         if X >= Integer (CX0) and then X < Integer (CX1) and then
           Y >= Integer (CY0) and then Y < Integer (CY1)
         then
            declare
               P : Unsigned_32 with Import, Address => Target +
                 Storage_Offset ((Origin_Y + Natural (Y)) * Pitch + (Origin_X + Natural (X)) * 4);
            begin
               if Alpha255 >= 255 then
                  P := Col;
               else
                  P := Blend (P, Col, Natural (Alpha255 + (if Alpha255 >= 128 then 1 else 0)));
               end if;
            end;
         end if;
      end Mix_Pixel;
      pragma Inline (Mix_Pixel);

      procedure Fill_Gradient_Base
        (Top_Col, Bot_Col, Lift_Col : Unsigned_32;
         Lift_CX, Lift_CY, Lift_R : Integer; Lift_Alpha : Integer)
      is
         R2 : constant Integer_64 := Integer_64 (Integer'Max (1, Lift_R)) * Integer_64 (Integer'Max (1, Lift_R));
      begin
         for Y in CY0 .. CY1 - 1 loop
            declare
               T : constant Integer := (if CH > 1 then (Y * 256) / (CH - 1) else 0);
               Row_Base : constant Unsigned_32 := Lerp (Top_Col, Bot_Col, T);
               DY : constant Integer_64 := Integer_64 (Y) - Integer_64 (Lift_CY);
               DY2 : constant Integer_64 := DY * DY;
               Row_Pixels : Pixels (0 .. Clip_W - 1) with Import, Address => Target +
                 Storage_Offset ((Origin_Y + Y) * Pitch + (Origin_X + CX0) * 4);
            begin
               for I in 0 .. Clip_W - 1 loop
                  declare
                     X : constant Integer := Integer (CX0 + I);
                     Col : Unsigned_32 := Row_Base;
                     DX : constant Integer_64 := Integer_64 (X) - Integer_64 (Lift_CX);
                     D2 : constant Integer_64 := DX * DX + DY2;
                  begin
                     if Lift_Alpha > 0 and then D2 < R2 then
                        declare
                           Inv : constant Integer_64 := ((R2 - D2) * 256) / R2;
                           W : constant Integer := Integer ((Inv * Inv * Integer_64 (Lift_Alpha)) / (256 * 256));
                        begin
                           Col := Lerp (Col, Lift_Col, W);
                        end;
                     end if;
                     --  Subtle 1-bit spatial dither prevents 8-bit gradient banding on 4K displays.
                     if (((X + Integer (Y)) mod 2) = 0) and then ((X mod 4) = 0) then
                        Col := Add_Dither (Col, 1);
                     end if;
                     Row_Pixels (I) := Col;
                  end;
               end loop;
            end;
         end loop;
      end Fill_Gradient_Base;

      --  Smooth anti-aliased line segment in 1/16th-pixel coordinates (FP4).
      procedure Draw_AA_Line_FP4
        (X0, Y0, X1, Y1 : Integer; Half_Thick_FP4 : Integer;
         Col : Unsigned_32; Alpha255 : Integer)
      is
         Pad : constant Integer := (Half_Thick_FP4 + 31) / 16 + 1;
         Min_X : constant Integer := Integer'Max (Integer (CX0), Integer'Min (X0, X1) / 16 - Pad);
         Max_X : constant Integer := Integer'Min (Integer (CX1) - 1, Integer'Max (X0, X1) / 16 + Pad);
         Min_Y : constant Integer := Integer'Max (Integer (CY0), Integer'Min (Y0, Y1) / 16 - Pad);
         Max_Y : constant Integer := Integer'Min (Integer (CY1) - 1, Integer'Max (Y0, Y1) / 16 + Pad);
         DX : constant Integer_64 := Integer_64 (X1 - X0);
         DY : constant Integer_64 := Integer_64 (Y1 - Y0);
         Len2 : constant Integer_64 := DX * DX + DY * DY;
         Inner : constant Integer_64 := Integer_64 (Integer'Max (0, Half_Thick_FP4 - 8));
         Outer : constant Integer_64 := Integer_64 (Half_Thick_FP4 + 12);
         Span  : constant Integer_64 := Integer_64'Max (1, Outer - Inner);
      begin
         if Min_X > Max_X or else Min_Y > Max_Y or else Len2 = 0 then
            return;
         end if;
         for PY in Min_Y .. Max_Y loop
            declare
               PFY : constant Integer_64 := Integer_64 (PY) * 16 + 8;
               VY  : constant Integer_64 := PFY - Integer_64 (Y0);
            begin
               for PX in Min_X .. Max_X loop
                  declare
                     PFX : constant Integer_64 := Integer_64 (PX) * 16 + 8;
                     VX  : constant Integer_64 := PFX - Integer_64 (X0);
                     Dot : constant Integer_64 := VX * DX + VY * DY;
                     PX_Near, PY_Near : Integer_64;
                     DDX, DDY, Dist : Integer_64;
                  begin
                     if Dot <= 0 then
                        PX_Near := Integer_64 (X0);
                        PY_Near := Integer_64 (Y0);
                     elsif Dot >= Len2 then
                        PX_Near := Integer_64 (X1);
                        PY_Near := Integer_64 (Y1);
                     else
                        PX_Near := Integer_64 (X0) + (DX * Dot) / Len2;
                        PY_Near := Integer_64 (Y0) + (DY * Dot) / Len2;
                     end if;
                     DDX := PFX - PX_Near;
                     DDY := PFY - PY_Near;
                     Dist := Integer_64 (ISqrt64 (Unsigned_64 (DDX * DDX + DDY * DDY)));
                     if Dist < Outer then
                        if Dist <= Inner then
                           Mix_Pixel (PX, PY, Col, Alpha255);
                        else
                           Mix_Pixel (PX, PY, Col, Integer (((Outer - Dist) * Integer_64 (Alpha255)) / Span));
                        end if;
                     end if;
                  end;
               end loop;
            end;
         end loop;
      end Draw_AA_Line_FP4;

      procedure Draw_AA_Disc_FP4
        (CX, CY, Radius_FP4 : Integer; Col : Unsigned_32; Alpha255 : Integer)
      is
         Pad : constant Integer := (Radius_FP4 + 31) / 16 + 1;
         Min_X : constant Integer := Integer'Max (Integer (CX0), CX / 16 - Pad);
         Max_X : constant Integer := Integer'Min (Integer (CX1) - 1, CX / 16 + Pad);
         Min_Y : constant Integer := Integer'Max (Integer (CY0), CY / 16 - Pad);
         Max_Y : constant Integer := Integer'Min (Integer (CY1) - 1, CY / 16 + Pad);
         Inner : constant Integer_64 := Integer_64 (Integer'Max (0, Radius_FP4 - 10));
         Outer : constant Integer_64 := Integer_64 (Radius_FP4 + 10);
         Span  : constant Integer_64 := Integer_64'Max (1, Outer - Inner);
      begin
         if Min_X > Max_X or else Min_Y > Max_Y or else Radius_FP4 <= 0 then
            return;
         end if;
         for PY in Min_Y .. Max_Y loop
            declare
               DY : constant Integer_64 := Integer_64 (PY) * 16 + 8 - Integer_64 (CY);
               DY2 : constant Integer_64 := DY * DY;
            begin
               for PX in Min_X .. Max_X loop
                  declare
                     DX : constant Integer_64 := Integer_64 (PX) * 16 + 8 - Integer_64 (CX);
                     Dist : constant Integer_64 := Integer_64 (ISqrt64 (Unsigned_64 (DX * DX + DY2)));
                  begin
                     if Dist < Outer then
                        if Dist <= Inner then
                           Mix_Pixel (PX, PY, Col, Alpha255);
                        else
                           Mix_Pixel (PX, PY, Col, Integer (((Outer - Dist) * Integer_64 (Alpha255)) / Span));
                        end if;
                     end if;
                  end;
               end loop;
            end;
         end loop;
      end Draw_AA_Disc_FP4;

      procedure Draw_Radial_Glow
        (CX, CY, Radius : Integer; Col : Unsigned_32; Peak_Alpha : Integer)
      is
         Min_X : constant Integer := Integer'Max (Integer (CX0), CX - Radius);
         Max_X : constant Integer := Integer'Min (Integer (CX1) - 1, CX + Radius);
         Min_Y : constant Integer := Integer'Max (Integer (CY0), CY - Radius);
         Max_Y : constant Integer := Integer'Min (Integer (CY1) - 1, CY + Radius);
         R2 : constant Integer_64 := Integer_64 (Integer'Max (1, Radius)) * Integer_64 (Integer'Max (1, Radius));
      begin
         if Min_X > Max_X or else Min_Y > Max_Y or else Radius <= 0 or else Peak_Alpha <= 0 then
            return;
         end if;
         for PY in Min_Y .. Max_Y loop
            declare
               DY : constant Integer_64 := Integer_64 (PY - CY);
               DY2 : constant Integer_64 := DY * DY;
            begin
               for PX in Min_X .. Max_X loop
                  declare
                     DX : constant Integer_64 := Integer_64 (PX - CX);
                     D2 : constant Integer_64 := DX * DX + DY2;
                  begin
                     if D2 < R2 then
                        declare
                           Inv : constant Integer_64 := ((R2 - D2) * 256) / R2;
                           --  Cubic falloff ensures smooth invisible extinction before Radius
                           Inv3 : constant Integer_64 := (Inv * Inv * Inv) / (256 * 256);
                           A : constant Integer := Integer ((Inv3 * Integer_64 (Peak_Alpha)) / 256);
                        begin
                           if A > 0 then
                              Mix_Pixel (PX, PY, Col, A);
                           end if;
                        end;
                     end if;
                  end;
               end loop;
            end;
         end loop;
      end Draw_Radial_Glow;

      --  Anti-aliased circle or arc (angles in 0 .. 4095, 0 = +X, 1024 = +Y, 3072 = -Y).
      --  When Full_Circle = True, draws complete 360 deg ring; Dash_Period > 0 enables dashes.
      procedure Draw_AA_Circle
        (CX, CY, Radius : Integer; Half_Thick_FP4 : Integer;
         Col : Unsigned_32; Alpha255 : Integer;
         Full_Circle : Boolean := True;
         Start_Ang : Natural := 0; End_Ang : Natural := 4095;
         Dash_Period : Natural := 0)
      is
         Pad : constant Integer := (Half_Thick_FP4 + 31) / 16 + 2;
         Min_X : constant Integer := Integer'Max (Integer (CX0), CX - Radius - Pad);
         Max_X : constant Integer := Integer'Min (Integer (CX1) - 1, CX + Radius + Pad);
         Min_Y : constant Integer := Integer'Max (Integer (CY0), CY - Radius - Pad);
         Max_Y : constant Integer := Integer'Min (Integer (CY1) - 1, CY + Radius + Pad);
         R_FP4 : constant Integer_64 := Integer_64 (Radius) * 16;
         Inner : constant Integer_64 := Integer_64 (Integer'Max (0, Half_Thick_FP4 - 8));
         Outer : constant Integer_64 := Integer_64 (Half_Thick_FP4 + 12);
         Span  : constant Integer_64 := Integer_64'Max (1, Outer - Inner);
         Min_R2 : constant Integer_64 :=
           Integer_64 (Integer'Max (0, Radius - Pad)) * Integer_64 (Integer'Max (0, Radius - Pad)) * 256;
         Max_R2 : constant Integer_64 :=
           Integer_64 (Radius + Pad) * Integer_64 (Radius + Pad) * 256;
      begin
         if Min_X > Max_X or else Min_Y > Max_Y or else Radius <= 1 then
            return;
         end if;
         for PY in Min_Y .. Max_Y loop
            declare
               DY : constant Integer_64 := Integer_64 (PY - CY) * 16;
               DY2 : constant Integer_64 := DY * DY;
            begin
               for PX in Min_X .. Max_X loop
                  declare
                     DX : constant Integer_64 := Integer_64 (PX - CX) * 16;
                     D2 : constant Integer_64 := DX * DX + DY2;
                  begin
                     if D2 >= Min_R2 and then D2 <= Max_R2 then
                        declare
                           Dist : constant Integer_64 := abs (Integer_64 (ISqrt64 (Unsigned_64 (D2))) - R_FP4);
                           Keep : Boolean := True;
                           Ang  : Natural;
                        begin
                           if Dist < Outer then
                              if not Full_Circle or else Dash_Period > 0 then
                                 Ang := Atan2_4096 (DY, DX);
                                 if not Full_Circle then
                                    if Start_Ang <= End_Ang then
                                       Keep := Ang >= Start_Ang and then Ang <= End_Ang;
                                    else
                                       Keep := Ang >= Start_Ang or else Ang <= End_Ang;
                                    end if;
                                 end if;
                                 if Keep and then Dash_Period > 0 then
                                    Keep := ((Ang mod Dash_Period) * 10) < (Dash_Period * 5);
                                 end if;
                              end if;
                              if Keep then
                                 if Dist <= Inner then
                                    Mix_Pixel (PX, PY, Col, Alpha255);
                                 else
                                    Mix_Pixel (PX, PY, Col, Integer (((Outer - Dist) * Integer_64 (Alpha255)) / Span));
                                 end if;
                              end if;
                           end if;
                        end;
                     end if;
                  end;
               end loop;
            end;
         end loop;
      end Draw_AA_Circle;

      --  Anti-aliased rotated ellipse stroke (gradient-normalized implicit distance).
      procedure Draw_AA_Ellipse
        (CX, CY, RX, RY : Integer; Rot_Ang : Integer;
         Half_Thick_FP4 : Integer; Col : Unsigned_32; Alpha255 : Integer)
      is
         Max_R : constant Integer := Integer'Max (RX, RY) + 4;
         Min_X : constant Integer := Integer'Max (Integer (CX0), CX - Max_R);
         Max_X : constant Integer := Integer'Min (Integer (CX1) - 1, CX + Max_R);
         Min_Y : constant Integer := Integer'Max (Integer (CY0), CY - Max_R);
         Max_Y : constant Integer := Integer'Min (Integer (CY1) - 1, CY + Max_R);
         CA : constant Integer_64 := Integer_64 (Cos_Q15 (Rot_Ang));
         SA : constant Integer_64 := Integer_64 (Sin_Q15 (Rot_Ang));
         RX64 : constant Integer_64 := Integer_64 (Integer'Max (1, RX));
         RY64 : constant Integer_64 := Integer_64 (Integer'Max (1, RY));
         RX2 : constant Integer_64 := RX64 * RX64;
         RY2 : constant Integer_64 := RY64 * RY64;
         Inner : constant Integer_64 := Integer_64 (Integer'Max (0, Half_Thick_FP4 - 8));
         Outer : constant Integer_64 := Integer_64 (Half_Thick_FP4 + 12);
         Span  : constant Integer_64 := Integer_64'Max (1, Outer - Inner);
      begin
         if Min_X > Max_X or else Min_Y > Max_Y or else RX <= 2 or else RY <= 2 then
            return;
         end if;
         for PY in Min_Y .. Max_Y loop
            declare
               DY : constant Integer_64 := Integer_64 (PY - CY);
            begin
               for PX in Min_X .. Max_X loop
                  declare
                     DX : constant Integer_64 := Integer_64 (PX - CX);
                     --  Rotate into ellipse local frame (Q8 subpixels)
                     U : constant Integer_64 := (DX * CA + DY * SA) / 128;
                     V : constant Integer_64 := ((-DX) * SA + DY * CA) / 128;
                     --  f = (U/256)^2/RX^2 + (V/256)^2/RY^2 - 1, scaled by 65536
                     U_Term : constant Integer_64 := (U * U) / RX2;
                     V_Term : constant Integer_64 := (V * V) / RY2;
                     F_Val  : constant Integer_64 := abs (U_Term + V_Term - 65536);
                  begin
                     if F_Val < 22000 then
                        declare
                           --  |grad f| * 65536 in pixel units = 2 * sqrt((U*256/RX^2)^2 + (V*256/RY^2)^2)
                           GX : constant Integer_64 := (abs U * 512) / RX2;
                           GY : constant Integer_64 := (abs V * 512) / RY2;
                           G_Mag : constant Integer_64 :=
                             Integer_64'Max (1, Integer_64 (ISqrt64 (Unsigned_64 (GX * GX + GY * GY))));
                           --  Distance in FP4 (1/16th pixel): (F_Val * 16) / G_Mag
                           Dist_FP4 : constant Integer_64 := (F_Val * 16) / G_Mag;
                        begin
                           if Dist_FP4 < Outer then
                              if Dist_FP4 <= Inner then
                                 Mix_Pixel (PX, PY, Col, Alpha255);
                              else
                                 Mix_Pixel (PX, PY, Col, Integer (((Outer - Dist_FP4) * Integer_64 (Alpha255)) / Span));
                              end if;
                           end if;
                        end;
                     end if;
                  end;
               end loop;
            end;
         end loop;
      end Draw_AA_Ellipse;

      procedure Draw_Drafting_Grid
        (Minor_Step, Major_Step : Positive;
         Minor_Col, Major_Col : Unsigned_32;
         Minor_Alpha, Major_Alpha : Integer)
      is
      begin
         for Y in CY0 .. CY1 - 1 loop
            declare
               Y_Maj : constant Boolean := (Y mod Major_Step) = 0;
               Y_Min : constant Boolean := (Y mod Minor_Step) = 0;
            begin
               if Y_Maj or else Y_Min then
                  for X in CX0 .. CX1 - 1 loop
                     if Y_Maj then
                        Mix_Pixel (Integer (X), Integer (Y), Major_Col, Major_Alpha);
                     else
                        Mix_Pixel (Integer (X), Integer (Y), Minor_Col, Minor_Alpha);
                     end if;
                  end loop;
               else
                  declare
                     X : Natural := CX0 + ((Minor_Step - (CX0 mod Minor_Step)) mod Minor_Step);
                  begin
                     while X < CX1 loop
                        if (X mod Major_Step) = 0 then
                           Mix_Pixel (Integer (X), Integer (Y), Major_Col, Major_Alpha);
                        else
                           Mix_Pixel (Integer (X), Integer (Y), Minor_Col, Minor_Alpha);
                        end if;
                        X := X + Minor_Step;
                     end loop;
                  end;
               end if;
            end;
         end loop;
      end Draw_Drafting_Grid;

      -----------------------------------------------------------------------
      --  1. Alloy Blueprint (Dark anodized technical drafting & datum arcs)
      -----------------------------------------------------------------------
      procedure Render_Alloy_Blueprint is
         Grid_Minor : constant Positive := Positive'Max (12, Min_Dim / 40);
         Grid_Major : constant Positive := Grid_Minor * 4;
         CX : constant Integer := (Integer (CW) * 58) / 100;
         CY : constant Integer := (Integer (CH) * 50) / 100;
         R1 : constant Integer := (Integer (Min_Dim) * 20) / 100;
         R2 : constant Integer := (Integer (Min_Dim) * 34) / 100;
         R3 : constant Integer := (Integer (Min_Dim) * 48) / 100;
         R4 : constant Integer := (Integer (Min_Dim) * 66) / 100;
         Teal_Bright : constant Unsigned_32 := RGB (78, 178, 198);
         Steel_Line  : constant Unsigned_32 := RGB (105, 138, 168);
         Grid_Min_C  : constant Unsigned_32 := RGB (66, 98, 128);
         Grid_Maj_C  : constant Unsigned_32 := RGB (92, 134, 168);
         Tick_In, Tick_Out : Integer;
      begin
         Fill_Gradient_Base
           (RGB (22, 32, 44), RGB (13, 19, 28), RGB (38, 66, 86),
            CX, CY, (Integer (Min_Dim) * 62) / 100, 96);
         Draw_Drafting_Grid (Grid_Minor, Grid_Major, Grid_Min_C, Grid_Maj_C, 22, 44);
         --  Datum crosshairs
         Draw_AA_Line_FP4 (0, CY * 16, Integer (CW) * 16, CY * 16, 8, Steel_Line, 42);
         Draw_AA_Line_FP4 (CX * 16, 0, CX * 16, Integer (CH) * 16, 8, Steel_Line, 42);
         --  Diagonal 45-deg construction axis
         declare
            Span : constant Integer := (Integer (Min_Dim) * 42) / 100;
         begin
            Draw_AA_Line_FP4 ((CX - Span) * 16, (CY + Span) * 16,
                              (CX + Span) * 16, (CY - Span) * 16, 8, Teal_Bright, 30);
         end;
         --  Calibrated concentric blueprint rings & arcs
         Draw_AA_Circle (CX, CY, R1, 10, Teal_Bright, 95);
         Draw_AA_Circle (CX, CY, R2, 8, Steel_Line, 70, Dash_Period => 96);
         Draw_AA_Circle (CX, CY, R3, 10, Teal_Bright, 68);
         Draw_AA_Circle (CX, CY, R4, 8, Steel_Line, 45, Full_Circle => False,
                         Start_Ang => 2350, End_Ang => 3850);
         --  Degree vernier ticks around R3
         for K in 0 .. 23 loop
            declare
               Ang : constant Integer := (K * 4096) / 24;
               C_A : constant Integer := Cos_Q15 (Ang);
               S_A : constant Integer := Sin_Q15 (Ang);
               Len : constant Integer := (if (K mod 6) = 0 then Integer'Max (6, Min_Dim / 60)
                                          else Integer'Max (3, Min_Dim / 110));
            begin
               Tick_In := R3 - Len;
               Tick_Out := R3 + Len / 2;
               Draw_AA_Line_FP4
                 (CX * 16 + (Tick_In * 16 * C_A) / 32768,
                  CY * 16 + (Tick_In * 16 * S_A) / 32768,
                  CX * 16 + (Tick_Out * 16 * C_A) / 32768,
                  CY * 16 + (Tick_Out * 16 * S_A) / 32768,
                  8, Teal_Bright, (if (K mod 6) = 0 then 120 else 64));
            end;
         end loop;
         --  Central reticle pip
         Draw_AA_Disc_FP4 (CX * 16, CY * 16, Integer'Max (24, Min_Dim / 20), Teal_Bright, 150);
      end Render_Alloy_Blueprint;

      -----------------------------------------------------------------------
      --  2. Orbital Astrolabe (Observatory star-chart + ACTUAL LIVE LUNAR PHASE)
      -----------------------------------------------------------------------
      procedure Render_Orbital_Astrolabe is
         CX : constant Integer := (Integer (CW) * 61) / 100;
         CY : constant Integer := (Integer (CH) * 50) / 100;
         R_Outer : constant Integer := (Integer (Min_Dim) * 40) / 100;
         R_Mid   : constant Integer := (Integer (Min_Dim) * 28) / 100;
         R_Inner : constant Integer := (Integer (Min_Dim) * 16) / 100;
         R_Halo  : constant Integer := (Integer (Min_Dim) * 46) / 100;
         Brass_Hi   : constant Unsigned_32 := RGB (216, 178, 108);
         Brass_Mid  : constant Unsigned_32 := RGB (164, 132, 78);
         Steel_Ring : constant Unsigned_32 := RGB (86, 114, 146);
         Star_Warm  : constant Unsigned_32 := RGB (235, 224, 198);
         Star_Cool  : constant Unsigned_32 := RGB (188, 214, 242);
         --  Lunar orbital angle & spherical phase from live Clock.Lunar_Step (0 .. 59)
         Phase_Ang  : constant Integer := (Clock.Lunar_Step * 4096) / 60;
         --  Place Moon prominently along upper-right ecliptic arc (subtle shift with phase)
         Orb_Ang    : constant Integer := (3520 + (Clock.Lunar_Step * 4096) / 60) mod 4096;
         El_RX      : constant Integer := (R_Outer * 92) / 100;
         El_RY      : constant Integer := (R_Outer * 72) / 100;
         El_Rot     : constant Integer := 3760; --  ~ -30 deg tilt
         CA_Rot     : constant Integer := Cos_Q15 (El_Rot);
         SA_Rot     : constant Integer := Sin_Q15 (El_Rot);
         Loc_X      : constant Integer := (El_RX * Cos_Q15 (Orb_Ang)) / 32768;
         Loc_Y      : constant Integer := (El_RY * Sin_Q15 (Orb_Ang)) / 32768;
         Moon_X     : constant Integer := CX + (Loc_X * CA_Rot - Loc_Y * SA_Rot) / 32768;
         Moon_Y     : constant Integer := CY + (Loc_X * SA_Rot + Loc_Y * CA_Rot) / 32768;
         Moon_R     : constant Integer := Integer'Max (5, (Integer (Min_Dim) * 38) / 1000);
         Star_Count : constant Natural := Natural'Min (160, Natural'Max (36, (CW * CH) / 12000));
      begin
         Fill_Gradient_Base
           (RGB (12, 18, 30), RGB (7, 11, 19), RGB (24, 38, 58),
            CX, CY, (Integer (Min_Dim) * 58) / 100, 120);

         --  Deterministic crisp starfield across full width (including 21:9 ultrawide wings)
         for S in 1 .. Star_Count loop
            declare
               H1 : constant Unsigned_32 := Hash32 (Unsigned_32 (S) * 2654435761);
               H2 : constant Unsigned_32 := Hash32 (H1 xor 16#5A3C_91E7#);
               SX : constant Integer := Integer ((H1 mod Unsigned_32 (CW)) * 16 + ((H2 mod 16)));
               SY : constant Integer := Integer (((Shift_Right (H1, 12) mod Unsigned_32 (CH)) * 16) +
                                                 ((Shift_Right (H2, 4) mod 16)));
               Bright : constant Integer := 85 + Integer (H2 mod 165);
               Rad : constant Integer := (if (H2 mod 13) = 0 then 22 elsif (H2 mod 4) = 0 then 15 else 10);
               Col : constant Unsigned_32 := (if (H2 mod 3) = 0 then Star_Warm else Star_Cool);
            begin
               Draw_AA_Disc_FP4 (SX, SY, Rad, Col, Bright);
            end;
         end loop;

         --  Declination spokes (every 30 deg)
         for K in 0 .. 11 loop
            declare
               Ang : constant Integer := (K * 4096) / 12;
               C_A : constant Integer := Cos_Q15 (Ang);
               S_A : constant Integer := Sin_Q15 (Ang);
               R_Start : constant Integer := (if (K mod 3) = 0 then R_Inner / 2 else R_Inner);
               R_End   : constant Integer := (if (K mod 3) = 0 then R_Halo else R_Outer);
            begin
               Draw_AA_Line_FP4
                 (CX * 16 + (R_Start * 16 * C_A) / 32768,
                  CY * 16 + (R_Start * 16 * S_A) / 32768,
                  CX * 16 + (R_End * 16 * C_A) / 32768,
                  CY * 16 + (R_End * 16 * S_A) / 32768,
                  7, Steel_Ring, (if (K mod 3) = 0 then 74 else 42));
            end;
         end loop;

         --  Concentric astrolabe rings
         Draw_AA_Circle (CX, CY, R_Halo, 7, Steel_Ring, 38);
         Draw_AA_Circle (CX, CY, R_Outer, 11, Brass_Hi, 145);
         Draw_AA_Circle (CX, CY, (R_Outer * 94) / 100, 7, Steel_Ring, 58, Dash_Period => 85);
         Draw_AA_Circle (CX, CY, R_Mid, 8, Steel_Ring, 76);
         Draw_AA_Circle (CX, CY, R_Inner, 9, Steel_Ring, 92);

         --  Azimuth bezel degree ticks around R_Outer
         for K in 0 .. 71 loop
            declare
               Ang : constant Integer := (K * 4096) / 72;
               C_A : constant Integer := Cos_Q15 (Ang);
               S_A : constant Integer := Sin_Q15 (Ang);
               Major : constant Boolean := (K mod 6) = 0;
               T_Len : constant Integer := (if Major then Integer'Max (4, Min_Dim / 75)
                                            else Integer'Max (2, Min_Dim / 150));
            begin
               Draw_AA_Line_FP4
                 (CX * 16 + ((R_Outer - T_Len) * 16 * C_A) / 32768,
                  CY * 16 + ((R_Outer - T_Len) * 16 * S_A) / 32768,
                  CX * 16 + (R_Outer * 16 * C_A) / 32768,
                  CY * 16 + (R_Outer * 16 * S_A) / 32768,
                  7, (if Major then Brass_Hi else Brass_Mid), (if Major then 135 else 72));
            end;
         end loop;

         --  Dual tilted brass ecliptic & lunar orbital ellipses
         Draw_AA_Ellipse (CX, CY, El_RX, El_RY, El_Rot, 10, Brass_Hi, 130);
         Draw_AA_Ellipse (CX, CY, (R_Outer * 84) / 100, (R_Outer * 64) / 100, 320, 8, Brass_Mid, 85);

         --  Central 4-point brass star reticle
         declare
            Arm : constant Integer := Integer'Max (5, Min_Dim / 55);
         begin
            Draw_Radial_Glow (CX, CY, Arm * 2, Brass_Hi, 70);
            Draw_AA_Line_FP4 ((CX - Arm) * 16, CY * 16, (CX + Arm) * 16, CY * 16, 9, Brass_Hi, 200);
            Draw_AA_Line_FP4 (CX * 16, (CY - Arm) * 16, CX * 16, (CY + Arm) * 16, 9, Brass_Hi, 200);
            Draw_AA_Disc_FP4 (CX * 16, CY * 16, Integer'Max (22, Arm * 4), RGB (242, 214, 152), 235);
         end;

         --  LIVE ASTRONOMICAL LUNAR PHASE SPHERE
         Draw_Radial_Glow (Moon_X, Moon_Y, Moon_R * 2 + 4, RGB (196, 186, 156), 54);
         declare
            Sun_X : constant Integer_64 := Integer_64 (Sin_Q15 (Phase_Ang));
            Sun_Z : constant Integer_64 := -(Integer_64 (Cos_Q15 (Phase_Ang)));
            R_FP4 : constant Integer_64 := Integer_64 (Moon_R) * 16;
            R2_FP4 : constant Integer_64 := R_FP4 * R_FP4;
            Min_X : constant Integer := Integer'Max (Integer (CX0), Moon_X - Moon_R - 2);
            Max_X : constant Integer := Integer'Min (Integer (CX1) - 1, Moon_X + Moon_R + 2);
            Min_Y : constant Integer := Integer'Max (Integer (CY0), Moon_Y - Moon_R - 2);
            Max_Y : constant Integer := Integer'Min (Integer (CY1) - 1, Moon_Y + Moon_R + 2);
            Lit_Hi   : constant Unsigned_32 := RGB (244, 236, 216);
            Lit_Lo   : constant Unsigned_32 := RGB (176, 166, 146);
            Dark_Col : constant Unsigned_32 := RGB (18, 24, 38);
         begin
            for PY in Min_Y .. Max_Y loop
               declare
                  DY : constant Integer_64 := Integer_64 (PY - Moon_Y) * 16;
                  DY2 : constant Integer_64 := DY * DY;
               begin
                  for PX in Min_X .. Max_X loop
                     declare
                        DX : constant Integer_64 := Integer_64 (PX - Moon_X) * 16;
                        D2 : constant Integer_64 := DX * DX + DY2;
                        Dist : constant Integer_64 := Integer_64 (ISqrt64 (Unsigned_64 (D2)));
                     begin
                        if Dist < R_FP4 + 12 then
                           declare
                              Cov : constant Integer :=
                                (if Dist <= R_FP4 - 8 then 255
                                 else Integer (((R_FP4 + 12 - Dist) * 255) / 20));
                              NZ : constant Integer_64 :=
                                (if D2 < R2_FP4 then Integer_64 (ISqrt64 (Unsigned_64 (R2_FP4 - D2))) else 0);
                              --  Spherical dot product with Sun vector (-32768 .. 32768)
                              Dot : constant Integer_64 := (DX * Sun_X + NZ * Sun_Z) / Integer_64'Max (1, R_FP4);
                              Shade : Unsigned_32;
                           begin
                              if Dot > -1800 then
                                 --  Smooth terminator + gentle limb darkening
                                 declare
                                    Term : constant Integer := Integer'Min (256, Integer (((Dot + 1800) * 256) / 6400));
                                    Limb : constant Integer := Integer'Min (256, Integer ((NZ * 256) / Integer_64'Max (1, R_FP4)));
                                    Lit  : constant Unsigned_32 := Lerp (Lit_Lo, Lit_Hi, (Limb * 200) / 256 + 56);
                                 begin
                                    Shade := Lerp (Dark_Col, Lit, Term);
                                 end;
                              else
                                 --  Subtle cool earthshine on unlit lunar hemisphere
                                 declare
                                    Limb : constant Integer := Integer'Min (256, Integer ((NZ * 90) / Integer_64'Max (1, R_FP4)));
                                 begin
                                    Shade := Lerp (Dark_Col, RGB (36, 48, 70), Limb);
                                 end;
                              end if;
                              Mix_Pixel (PX, PY, Shade, Cov);
                           end;
                        end if;
                     end;
                  end loop;
               end;
            end loop;
         end;
         --  Crisp machined brass bezel around the live moon
         Draw_AA_Circle (Moon_X, Moon_Y, Moon_R + 2, 8, Brass_Hi, 165);
      end Render_Orbital_Astrolabe;

      -----------------------------------------------------------------------
      --  3. Solar Horizon (Live 24-hour Dawn -> Midday -> Dusk -> Night)
      -----------------------------------------------------------------------
      procedure Render_Solar_Horizon is
         --  Minute_Slot: 0..95 (0 = 00:00, 24 = 06:00 Dawn, 48 = 12:00 Noon, 72 = 18:00 Dusk)
         Slot : constant Integer := Clock.Minute_Slot;
         Hor_Y : constant Integer := (Integer (CH) * 72) / 100;
         Arc_CX : constant Integer := Integer (CW) / 2;
         Arc_R  : constant Integer := Integer'Min ((Integer (CW) * 38) / 100, (Integer (CH) * 52) / 100);
         Zenith, Horizon, Glow_Col, Sun_Col, Rule_Col : Unsigned_32;
         Is_Day : Boolean := False;
         --  Solar angle along upper semicircle: LEFT (2048) = Dawn, TOP (3072) = Noon, RIGHT (4095) = Dusk
         Sun_Ang : Integer := 3072;
         Sun_X, Sun_Y : Integer;
         Glow_Alpha : Integer := 130;
      begin
         if Slot >= 20 and then Slot <= 33 then
            --  Dawn (05:00 - 08:15)
            Zenith := RGB (18, 24, 44);
            Horizon := RGB (82, 54, 52);
            Glow_Col := RGB (228, 148, 86);
            Sun_Col := RGB (248, 198, 128);
            Rule_Col := RGB (196, 152, 114);
            Is_Day := True;
            Glow_Alpha := 155;
         elsif Slot > 33 and then Slot <= 65 then
            --  Midday (08:30 - 16:15)
            Zenith := RGB (15, 28, 44);
            Horizon := RGB (36, 72, 92);
            Glow_Col := RGB (108, 192, 212);
            Sun_Col := RGB (232, 244, 248);
            Rule_Col := RGB (124, 178, 198);
            Is_Day := True;
            Glow_Alpha := 125;
         elsif Slot > 65 and then Slot <= 81 then
            --  Dusk (16:30 - 20:15)
            Zenith := RGB (18, 20, 38);
            Horizon := RGB (76, 44, 52);
            Glow_Col := RGB (214, 118, 76);
            Sun_Col := RGB (242, 174, 112);
            Rule_Col := RGB (188, 134, 108);
            Is_Day := True;
            Glow_Alpha := 155;
         else
            --  Night (20:30 - 04:45)
            Zenith := RGB (9, 13, 24);
            Horizon := RGB (18, 30, 44);
            Glow_Col := RGB (88, 134, 176);
            Sun_Col := RGB (206, 224, 242);
            Rule_Col := RGB (92, 124, 154);
            Is_Day := False;
            Glow_Alpha := 88;
         end if;

         if Is_Day then
            --  Map Slot 20..81 smoothly Left (2120) -> Top (3072) -> Right (4024)
            Sun_Ang := 2120 + ((Slot - 20) * (4024 - 2120)) / (81 - 20);
         else
            --  Night moon arc across sky
            declare
               Night_Pos : constant Integer := (if Slot > 81 then Slot - 81 else Slot + (96 - 81));
            begin
               Sun_Ang := 2240 + (Night_Pos * (3904 - 2240)) / 35;
            end;
         end if;

         Sun_X := Arc_CX + (Arc_R * Cos_Q15 (Sun_Ang)) / 32768;
         Sun_Y := Hor_Y + (Arc_R * Sin_Q15 (Sun_Ang)) / 32768;

         --  Sky gradient above horizon, darkened anodized slate below horizon
         for Y in CY0 .. CY1 - 1 loop
            declare
               Row_Col : Unsigned_32;
               Row_Pixels : Pixels (0 .. Clip_W - 1) with Import, Address => Target +
                 Storage_Offset ((Origin_Y + Y) * Pitch + (Origin_X + CX0) * 4);
            begin
               if Integer (Y) <= Hor_Y then
                  declare
                     T : constant Integer := (if Hor_Y > 0 then (Integer (Y) * 256) / Hor_Y else 0);
                     --  Ease-in curve concentrates horizon warmth cleanly near the horizon rule
                     TE : constant Integer := (T * T) / 256;
                  begin
                     Row_Col := Lerp (Zenith, Horizon, TE);
                  end;
               else
                  declare
                     Below_H : constant Integer := Integer'Max (1, Integer (CH) - Hor_Y);
                     T : constant Integer := ((Integer (Y) - Hor_Y) * 256) / Below_H;
                  begin
                     Row_Col := Lerp (Lerp (Zenith, Horizon, 96), RGB (10, 14, 20), T);
                  end;
               end if;
               for I in 0 .. Clip_W - 1 loop
                  declare
                     X : constant Integer := Integer (CX0 + I);
                  begin
                     Row_Pixels (I) :=
                       (if (((X + Integer (Y)) mod 2) = 0) and then ((X mod 4) = 0)
                        then Add_Dither (Row_Col, 1) else Row_Col);
                  end;
               end loop;
            end;
         end loop;

         --  Subtle stars at Night / Dawn / Dusk
         if not Is_Day or else Slot <= 26 or else Slot >= 75 then
            declare
               Star_N : constant Natural := Natural'Min (90, Natural'Max (24, (CW * CH) / 18000));
               Star_Alpha : constant Integer := (if not Is_Day then 140 else 65);
            begin
               for S in 1 .. Star_N loop
                  declare
                     H1 : constant Unsigned_32 := Hash32 (Unsigned_32 (S) * 16#27D4_EB2D#);
                     SX : constant Integer := Integer (H1 mod Unsigned_32 (CW));
                     SY : constant Integer := Integer (Shift_Right (H1, 13) mod Unsigned_32 (Integer'Max (1, Hor_Y - 8)));
                  begin
                     Draw_AA_Disc_FP4 (SX * 16 + 8, SY * 16 + 8, 10, RGB (214, 228, 246),
                                       (Star_Alpha * Integer (40 + (H1 mod 60))) / 100);
                  end;
               end loop;
            end;
         end if;

         --  Atmospheric glow around solar body + subtle horizontal shimmer along horizon
         Draw_Radial_Glow (Sun_X, Sun_Y, (Integer (Min_Dim) * 44) / 100, Glow_Col, (Glow_Alpha * 70) / 100);
         declare
            Ref_RX : constant Integer := (Integer (Min_Dim) * 32) / 100;
            Ref_RY : constant Integer := Integer'Max (6, (Integer (CH) - Hor_Y) / 2);
            Min_X  : constant Integer := Integer'Max (Integer (CX0), Sun_X - Ref_RX);
            Max_X  : constant Integer := Integer'Min (Integer (CX1) - 1, Sun_X + Ref_RX);
            Min_Y  : constant Integer := Integer'Max (Integer (CY0), Hor_Y);
            Max_Y  : constant Integer := Integer'Min (Integer (CY1) - 1, Hor_Y + Ref_RY);
            RX2    : constant Integer_64 := Integer_64 (Integer'Max (1, Ref_RX)) * Integer_64 (Integer'Max (1, Ref_RX));
            RY2    : constant Integer_64 := Integer_64 (Integer'Max (1, Ref_RY)) * Integer_64 (Integer'Max (1, Ref_RY));
         begin
            for PY in Min_Y .. Max_Y loop
               declare
                  DY : constant Integer_64 := Integer_64 (PY - Hor_Y);
                  TY : constant Integer_64 := (DY * DY * 256) / RY2;
               begin
                  for PX in Min_X .. Max_X loop
                     declare
                        DX : constant Integer_64 := Integer_64 (PX - Sun_X);
                        T  : constant Integer_64 := (DX * DX * 256) / RX2 + TY;
                     begin
                        if T < 256 then
                           declare
                              Inv : constant Integer_64 := 256 - T;
                              A : constant Integer :=
                                Integer ((Inv * Inv * Inv * Integer_64 (Glow_Alpha / 2)) / (256 * 256 * 256));
                           begin
                              if A > 0 then
                                 Mix_Pixel (PX, PY, Glow_Col, A);
                              end if;
                           end;
                        end if;
                     end;
                  end loop;
               end;
            end loop;
         end;

         --  Dashed precision solar trajectory arc (upper semicircle 2048..4095)
         Draw_AA_Circle (Arc_CX, Hor_Y, Arc_R, 8, Rule_Col, 86,
                         Full_Circle => False, Start_Ang => 2048, End_Ang => 4095, Dash_Period => 92);
         Draw_AA_Circle (Arc_CX, Hor_Y, (Arc_R * 78) / 100, 7, Rule_Col, 34,
                         Full_Circle => False, Start_Ang => 2048, End_Ang => 4095);

         --  Horizon datum line + calibrated scale ticks
         Draw_AA_Line_FP4 ((Integer (CW) * 8) / 100 * 16, Hor_Y * 16,
                           (Integer (CW) * 92) / 100 * 16, Hor_Y * 16, 9, Rule_Col, 135);
         for K in -6 .. 6 loop
            declare
               TX : constant Integer := Arc_CX + (K * Arc_R) / 6;
               TL : constant Integer := (if (K mod 3) = 0 then Integer'Max (5, Min_Dim / 70)
                                         else Integer'Max (3, Min_Dim / 130));
            begin
               Draw_AA_Line_FP4 (TX * 16, Hor_Y * 16, TX * 16, (Hor_Y + TL) * 16,
                                 8, Rule_Col, (if (K mod 3) = 0 then 140 else 80));
            end;
         end loop;

         --  Solar / Lunar precision reticle
         declare
            Body_R : constant Integer := Integer'Max (4, (Integer (Min_Dim) * 14) / 1000);
         begin
            Draw_AA_Disc_FP4 (Sun_X * 16, Sun_Y * 16, Body_R * 16, Sun_Col, 240);
            Draw_AA_Circle (Sun_X, Sun_Y, Body_R + Integer'Max (3, Body_R / 2), 8, Sun_Col, 120);
         end;
      end Render_Solar_Horizon;

      -----------------------------------------------------------------------
      --  4 & 7. Topographic Contour Renderer (Machined Topo Dark + Drafting Topo Light)
      -----------------------------------------------------------------------
      procedure Render_Topography (Light_Mode : Boolean) is
         Bg_Top, Bg_Bot, Minor_Col, Major_Col : Unsigned_32;
         Minor_Alpha, Major_Alpha : Integer;
         --  Normalize coordinates to Min_Dim so 21:9 ultrawide expands terrain without stretching
         Scale : constant Integer_64 := Integer_64 (Min_Dim);
         OX_C  : constant Integer_64 := (Integer_64 (CW) * 56) / 100;
         OY_C  : constant Integer_64 := (Integer_64 (CH) * 52) / 100;
         --  Contour band spacing (~18 rich crisp hairline contours across the elevation range)
         Band_Scale : constant Integer_64 := 2400;
      begin
         if Light_Mode then
            Bg_Top := RGB (235, 239, 244);
            Bg_Bot := RGB (218, 226, 234);
            Minor_Col := RGB (92, 134, 152);
            Major_Col := RGB (52, 102, 124);
            Minor_Alpha := 118;
            Major_Alpha := 185;
         else
            case Clock.Season is
               when Style_Of.Winter =>
                  Bg_Top := RGB (21, 28, 38);
                  Bg_Bot := RGB (13, 18, 26);
                  Minor_Col := RGB (78, 128, 154);
                  Major_Col := RGB (120, 182, 206);
               when Style_Of.Spring =>
                  Bg_Top := RGB (19, 30, 29);
                  Bg_Bot := RGB (12, 20, 20);
                  Minor_Col := RGB (74, 146, 132);
                  Major_Col := RGB (114, 198, 174);
               when Style_Of.Summer =>
                  Bg_Top := RGB (17, 28, 40);
                  Bg_Bot := RGB (11, 18, 28);
                  Minor_Col := RGB (66, 148, 176);
                  Major_Col := RGB (102, 204, 224);
               when Style_Of.Autumn =>
                  Bg_Top := RGB (29, 25, 22);
                  Bg_Bot := RGB (18, 15, 13);
                  Minor_Col := RGB (158, 118, 72);
                  Major_Col := RGB (212, 166, 102);
            end case;
            Minor_Alpha := 105;
            Major_Alpha := 178;
         end if;

         for Y in CY0 .. CY1 - 1 loop
            declare
               T : constant Integer := (if CH > 1 then (Y * 256) / (CH - 1) else 0);
               Row_Bg : constant Unsigned_32 := Lerp (Bg_Top, Bg_Bot, T);
               --  Normalized V in Q10 (-1024 .. 1024 approx)
               V : constant Integer_64 := ((Integer_64 (Y) - OY_C) * 1024) / Scale;
               Row_Pixels : Pixels (0 .. Clip_W - 1) with Import, Address => Target +
                 Storage_Offset ((Origin_Y + Y) * Pitch + (Origin_X + CX0) * 4);
            begin
               for I in 0 .. Clip_W - 1 loop
                  declare
                     X : constant Integer_64 := Integer_64 (CX0 + I);
                     U : constant Integer_64 := ((X - OX_C) * 1024) / Scale;
                     --  Smooth multi-peak analytic terrain elevation field E(U, V) + exact gradient (dE/dU, dE/dV)
                     A1 : constant Integer := Integer ((U * 1180 + V * 640) / 1024 + 420);
                     A2 : constant Integer := Integer (((-U) * 860 + V * 1420) / 1024 + 1150);
                     A3 : constant Integer := Integer ((U * 1960 - V * 1120) / 1024 + 2100);
                     --  Primary peak near (U=75, V=-15) and secondary ridge peak near (U=-290, V=145)
                     DU1 : constant Integer_64 := U - 75;
                     DV1 : constant Integer_64 := V + 15;
                     R2_1 : constant Integer_64 := (DU1 * DU1 + DV1 * DV1) / 1024;
                     Den1 : constant Integer_64 := 1024 + R2_1 * 3;
                     Dome1 : constant Integer_64 := (44000 * 1024) / Den1;
                     DU2 : constant Integer_64 := U + 290;
                     DV2 : constant Integer_64 := V - 145;
                     R2_2 : constant Integer_64 := (DU2 * DU2 + DV2 * DV2) / 1024;
                     Den2 : constant Integer_64 := 1024 + R2_2 * 4;
                     Dome2 : constant Integer_64 := (28000 * 1024) / Den2;
                     S1 : constant Integer_64 := Integer_64 (Sin_Q15 (A1));
                     C1 : constant Integer_64 := Integer_64 (Cos_Q15 (A1));
                     S2 : constant Integer_64 := Integer_64 (Sin_Q15 (A2));
                     C2 : constant Integer_64 := Integer_64 (Cos_Q15 (A2));
                     S3 : constant Integer_64 := Integer_64 (Sin_Q15 (A3));
                     C3 : constant Integer_64 := Integer_64 (Cos_Q15 (A3));
                     --  Elevation value
                     E  : constant Integer_64 :=
                       Dome1 + Dome2 + (S1 * 26) / 100 + (S2 * 22) / 100 + (S3 * 10) / 100 + 65536;
                     --  Exact analytical derivatives dE/dU and dE/dV (per 1 unit of U or V)
                     --  For Dome = K*1024 / (1024 + M*R2): dDome/dU = -(2*M*K*DU) / Den^2
                     --  For (S*P/100) with freq F/1024: d/dU = C * (P/100) * (F/1024) * (2*pi/4096) ~= C*P*F / 66_700_000
                     D1_U : constant Integer_64 := -((264_000 * DU1) / (Den1 * Den1));
                     D1_V : constant Integer_64 := -((264_000 * DV1) / (Den1 * Den1));
                     D2_U : constant Integer_64 := -((224_000 * DU2) / (Den2 * Den2));
                     D2_V : constant Integer_64 := -((224_000 * DV2) / (Den2 * Den2));
                     GU : constant Integer_64 :=
                       D1_U + D2_U +
                       (C1 * 46 + C2 * (-28) + C3 * 29) / 100_000;
                     GV : constant Integer_64 :=
                       D1_V + D2_V +
                       (C1 * 25 + C2 * 47 + C3 * (-17)) / 100_000;
                     --  Pixel-space gradient magnitude: |grad_E| * (1024 / Scale)
                     --  Keep in Q8 (multiply by 256 before dividing by Scale) for exact subpixel precision
                     --  Clamp floor suppresses flat-apex speckle right at the exact summit
                     G_Mag_Q8 : constant Integer_64 :=
                       Integer_64'Max (512, (Integer_64 (ISqrt64 (Unsigned_64 (GU * GU + GV * GV))) * 256 * 1024) / Scale);
                     Band_Idx : constant Integer_64 := E / Band_Scale;
                     Band_Rem : constant Integer_64 := E mod Band_Scale;
                     Dist_E   : constant Integer_64 := Integer_64'Min (Band_Rem, Band_Scale - Band_Rem);
                     --  Exact Euclidean distance in 1/16th pixels to nearest contour line
                     Dist_FP4 : constant Integer_64 := (Dist_E * 16 * 256) / G_Mag_Q8;
                     Is_Major : constant Boolean :=
                       (((if Band_Rem > Band_Scale / 2 then Band_Idx + 1 else Band_Idx) mod 4) = 0);
                     Outer    : constant Integer_64 := (if Is_Major then 20 else 14);
                     Inner    : constant Integer_64 := (if Is_Major then 6 else 2);
                     Col      : Unsigned_32 := Row_Bg;
                  begin
                     if Dist_FP4 < Outer then
                        declare
                           Peak_A : constant Integer := (if Is_Major then Major_Alpha else Minor_Alpha);
                           Line_C : constant Unsigned_32 := (if Is_Major then Major_Col else Minor_Col);
                           A : constant Integer :=
                             (if Dist_FP4 <= Inner then Peak_A
                              else Integer (((Outer - Dist_FP4) * Integer_64 (Peak_A)) /
                                            Integer_64'Max (1, Outer - Inner)));
                        begin
                           Col := Lerp (Col, Line_C, A);
                        end;
                     end if;
                     Row_Pixels (I) := Col;
                  end;
               end loop;
            end;
         end loop;

         --  In Alloy Light Drafting Topo, place two crisp surveyed peak benchmark triangles
         if Light_Mode then
            declare
               procedure Draw_Benchmark (BX, BY : Integer) is
                  S : constant Integer := Integer'Max (4, Min_Dim / 85);
               begin
                  Draw_AA_Line_FP4 (BX * 16, (BY - S) * 16, (BX - S) * 16, (BY + S) * 16, 9, Major_Col, 210);
                  Draw_AA_Line_FP4 ((BX - S) * 16, (BY + S) * 16, (BX + S) * 16, (BY + S) * 16, 9, Major_Col, 210);
                  Draw_AA_Line_FP4 ((BX + S) * 16, (BY + S) * 16, BX * 16, (BY - S) * 16, 9, Major_Col, 210);
                  Draw_AA_Disc_FP4 (BX * 16, (BY + S / 3) * 16, 18, Major_Col, 220);
               end Draw_Benchmark;
            begin
               Draw_Benchmark (Integer (OX_C + (75 * Scale) / 1024), Integer (OY_C - (15 * Scale) / 1024));
               Draw_Benchmark (Integer (OX_C - (290 * Scale) / 1024), Integer (OY_C + (145 * Scale) / 1024));
            end;
         end if;
      end Render_Topography;

      -----------------------------------------------------------------------
      --  5. Harmonic Wavefield (Precision Oscilloscope Standing-Wave Ribbons)
      -----------------------------------------------------------------------
      procedure Render_Harmonic_Wavefield is
         Ribbons : constant Natural := 22;
         Cyan_Front  : constant Unsigned_32 := RGB (76, 196, 218);
         Indigo_Mid  : constant Unsigned_32 := RGB (96, 110, 214);
         Deep_Back   : constant Unsigned_32 := RGB (56, 74, 132);
         Grid_Col    : constant Unsigned_32 := RGB (64, 92, 118);
         Amp_Base    : constant Integer_64 := (Integer_64 (CH) * 23) / 100;
         Mid_Y       : constant Integer_64 := (Integer_64 (CH) * 51) / 100;
      begin
         Fill_Gradient_Base
           (RGB (14, 21, 32), RGB (10, 15, 24), RGB (24, 38, 56),
            Integer (CW) / 2, Integer (CH) / 2, (Integer (CW) * 52) / 100, 110);

         --  Subtle horizontal oscilloscope reference graticule lines
         for G in 1 .. 3 loop
            declare
               GY : constant Integer := (Integer (CH) * (20 + G * 16)) / 100;
            begin
               Draw_AA_Line_FP4 (0, GY * 16, Integer (CW) * 16, GY * 16, 7, Grid_Col, 24);
            end;
         end loop;

         --  22 phase-shifted standing-wave ribbons (back to front)
         for K in reverse 0 .. Ribbons - 1 loop
            declare
               KF : constant Integer := (K * 256) / (Ribbons - 1);
               Col : constant Unsigned_32 :=
                 (if KF < 128 then Lerp (Cyan_Front, Indigo_Mid, KF * 2)
                  else Lerp (Indigo_Mid, Deep_Back, (KF - 128) * 2));
               Alpha : constant Integer := 175 - (KF * 115) / 256;
               Phase1 : constant Integer := K * 62;
               Phase2 : constant Integer := K * 118 + 640;
               Y_Shift : constant Integer_64 := ((Integer_64 (K) - Integer_64 (Ribbons) / 2) * Integer_64 (CH) * 11) / 1000;
               Amp_K : constant Integer_64 := (Amp_Base * Integer_64 (100 - K * 2)) / 100;
            begin
               for X in CX0 .. CX1 - 1 loop
                  declare
                     --  Normalized X in 0 .. 4096 across canvas width
                     NX : constant Integer := (X * 4096) / Integer'Max (1, Integer (CW) - 1);
                     --  Smooth standing-wave envelope: 0.35 + 0.65 * sin^2(pi * x)
                     Env_S : constant Integer_64 := Integer_64 (Sin_Q15 (NX / 2));
                     Env : constant Integer_64 := 11500 + (Env_S * Env_S * 21268) / (32768 * 32768);
                     W1 : constant Integer_64 := Integer_64 (Sin_Q15 (NX + Phase1));
                     W2 : constant Integer_64 := Integer_64 (Sin_Q15 ((NX * 17) / 10 + Phase2));
                     Wave : constant Integer_64 := (W1 * 68 + W2 * 32) / 100;
                     --  Y in 1/16th pixel precision
                     Y_FP4 : constant Integer :=
                       Integer ((Mid_Y + Y_Shift) * 16 + (Wave * Env * Amp_K * 16) / (32768 * 32768));
                     Y_Int : constant Integer := Y_FP4 / 16;
                     Y_Frac : constant Integer := Y_FP4 mod 16;
                  begin
                     --  Smooth 2-pixel subpixel AA ribbon stroke
                     Mix_Pixel (Integer (X), Y_Int, Col, (Alpha * (16 - Y_Frac)) / 16);
                     Mix_Pixel (Integer (X), Y_Int + 1, Col, (Alpha * Y_Frac) / 16);
                     if K < 4 then
                        --  Slightly richer presence on foremost crest ribbons
                        Mix_Pixel (Integer (X), Y_Int - 1, Col, (Alpha * (16 - Y_Frac)) / 48);
                     end if;
                  end;
               end loop;
            end;
         end loop;
      end Render_Harmonic_Wavefield;

      -----------------------------------------------------------------------
      --  6. Anodized Lattice (Precision Isometric Machined Alloy Tessellation)
      -----------------------------------------------------------------------
      procedure Render_Anodized_Lattice is
         --  Isometric rhombus cell dimensions (proportional to Min_Dim)
         Cell_H : constant Integer := Integer'Max (18, Integer'Min (84, Integer (Min_Dim) / 14));
         Cell_W : constant Integer := (Cell_H * 1732) / 1000; --  sqrt(3) * Cell_H
         Half_W : constant Integer := Integer'Max (8, Cell_W / 2);
         Half_H : constant Integer := Integer'Max (6, Cell_H / 2);
         Top_Face   : constant Unsigned_32 := RGB (32, 42, 54);
         Left_Face  : constant Unsigned_32 := RGB (23, 31, 41);
         Right_Face : constant Unsigned_32 := RGB (18, 24, 33);
         Edge_Hi    : constant Unsigned_32 := RGB (72, 108, 128);
         Teal_Node  : constant Unsigned_32 := RGB (72, 184, 202);
      begin
         for Y in CY0 .. CY1 - 1 loop
            declare
               T_V : constant Integer := (if CH > 1 then (Y * 256) / (CH - 1) else 0);
               Row_Pixels : Pixels (0 .. Clip_W - 1) with Import, Address => Target +
                 Storage_Offset ((Origin_Y + Y) * Pitch + (Origin_X + CX0) * 4);
               --  Tiled isometric block height = 3 * Half_H
               Block_H : constant Integer := 3 * Half_H;
               Band_Y  : constant Integer := Integer (Y) / Block_H;
               LY      : constant Integer := Integer (Y) mod Block_H;
            begin
               for I in 0 .. Clip_W - 1 loop
                  declare
                     X : constant Integer := Integer (CX0 + I);
                     Shift_X : constant Integer := (if (Band_Y mod 2) = 1 then Half_W else 0);
                     SX : constant Integer := X + Shift_X;
                     Cell_X : constant Integer := SX / Cell_W;
                     LX : constant Integer := SX mod Cell_W;
                     --  Distance from vertical centerline of hex cell
                     DX : constant Integer := LX - Half_W;
                     ADX : constant Integer := abs DX;
                     --  Slanted upper roof boundary at y = Half_H * ADX / Half_W
                     Roof_Y : constant Integer := (Half_H * ADX) / Half_W;
                     --  Lower V-seam boundary at y = Half_H + (Half_H * (Half_W - ADX)) / Half_W
                     Mid_Y  : constant Integer := 2 * Half_H - Roof_Y;
                     Face_Col : Unsigned_32;
                     On_Edge : Boolean := False;
                     Near_Vertex : Boolean := False;
                  begin
                     if LY < Roof_Y then
                        --  Belongs to upper-adjacent row's lower left/right facet
                        Face_Col := (if DX < 0 then Right_Face else Left_Face);
                        On_Edge := abs (LY - Roof_Y) <= 1;
                     elsif LY < Mid_Y then
                        --  Upper diamond (top facet of cube)
                        Face_Col := Top_Face;
                        On_Edge := (abs (LY - Roof_Y) <= 1) or else (abs (LY - Mid_Y) <= 1);
                     else
                        --  Lower left / right vertical cube facets
                        Face_Col := (if DX < 0 then Left_Face else Right_Face);
                        On_Edge := (ADX <= 1) or else (abs (LY - Mid_Y) <= 1);
                     end if;
                     --  Subtle studio vignette across the lattice
                     declare
                        Dist_X : constant Integer := abs (X - Integer (CW) / 2);
                        Vig : constant Integer := Integer'Min (256, (Dist_X * 140) / Integer'Max (1, Integer (CW) / 2) + (T_V * 90) / 256);
                     begin
                        Face_Col := Lerp (Face_Col, RGB (11, 16, 23), Vig / 2);
                     end;
                     if On_Edge then
                        Face_Col := Lerp (Face_Col, Edge_Hi, 52);
                     end if;
                     --  Sparse precision teal accent pins at deterministic lattice hubs
                     Near_Vertex := (ADX <= 1 and then abs (LY - 2 * Half_H) <= 1);
                     if Near_Vertex then
                        declare
                           H : constant Unsigned_32 := Hash32 (Unsigned_32 (Cell_X * 37 + Band_Y * 131 + 17));
                        begin
                           if (H mod 7) = 0 then
                              Face_Col := Lerp (Face_Col, Teal_Node, 145);
                           end if;
                        end;
                     end if;
                     Row_Pixels (I) := Face_Col;
                  end;
               end loop;
            end;
         end loop;
      end Render_Anodized_Lattice;

      -----------------------------------------------------------------------
      --  8. Brushed Titanium (Minimalist CNC Unibody Plates + Datum Bar)
      -----------------------------------------------------------------------
      procedure Render_Brushed_Titanium is
         Seam_X1 : constant Integer := (Integer (CW) * 382) / 1000; --  Golden ratio
         Seam_X2 : constant Integer := (Integer (CW) * 764) / 1000;
         Seam_Y1 : constant Integer := (Integer (CH) * 618) / 1000;
         Datum_Y0 : constant Integer := (Seam_Y1 * 28) / 100;
         Datum_Y1 : constant Integer := (Seam_Y1 * 56) / 100;
         Datum_W  : constant Integer := Integer'Max (2, Min_Dim / 240);
         Base_Top : constant Unsigned_32 := RGB (32, 38, 46);
         Base_Bot : constant Unsigned_32 := RGB (21, 26, 33);
         Groove_C : constant Unsigned_32 := RGB (10, 13, 18);
         Bevel_Hi : constant Unsigned_32 := RGB (64, 76, 90);
         Teal_Bar : constant Unsigned_32 := RGB (68, 178, 196);
         Fastener_Inset : constant Integer := Integer'Max (10, Min_Dim / 26);
         Fastener_R     : constant Integer := Integer'Max (3, Min_Dim / 130);

         procedure Draw_Fastener (FX, FY : Integer) is
         begin
            Draw_AA_Disc_FP4 (FX * 16, FY * 16, (Fastener_R + 1) * 16, RGB (14, 18, 24), 210);
            Draw_AA_Circle (FX, FY, Fastener_R + 1, 7, Bevel_Hi, 95);
            Draw_AA_Disc_FP4 (FX * 16, FY * 16, Integer'Max (16, Fastener_R * 8), RGB (8, 11, 16), 230);
         end Draw_Fastener;
      begin
         for Y in CY0 .. CY1 - 1 loop
            declare
               T : constant Integer := (if CH > 1 then (Y * 256) / (CH - 1) else 0);
               Row_Base : constant Unsigned_32 := Lerp (Base_Top, Base_Bot, T);
               Row_H : constant Unsigned_32 := Hash32 (Unsigned_32 (Y) * 16#45D9_F3B# + 11);
               --  Anisotropic horizontal brushed titanium streak (-3 .. +3)
               Streak : constant Integer := Integer (Row_H mod 7) - 3;
               Row_Pixels : Pixels (0 .. Clip_W - 1) with Import, Address => Target +
                 Storage_Offset ((Origin_Y + Y) * Pitch + (Origin_X + CX0) * 4);
            begin
               for I in 0 .. Clip_W - 1 loop
                  declare
                     X : constant Integer := Integer (CX0 + I);
                     --  Subtle plate-to-plate sheen difference
                     Plate_Lift : constant Integer :=
                       (if X < Seam_X1 and then Integer (Y) < Seam_Y1 then 2
                        elsif X >= Seam_X2 then -2
                        elsif Integer (Y) >= Seam_Y1 then -1
                        else 1);
                     --  Slow horizontal sheen gradient + fine brushed grain
                     Sheen : constant Integer :=
                       ((Cos_Q15 ((X * 2048) / Integer'Max (1, Integer (CW))) * 4) / 32768);
                     Micro : constant Integer :=
                       Integer (Hash32 (Unsigned_32 (Y * 73 + X / 12)) mod 3) - 1;
                     Col : Unsigned_32 := Add_Dither (Row_Base, Streak + Plate_Lift + Sheen + Micro);
                  begin
                     --  CNC machined vertical & horizontal seam grooves with chamfer highlight
                     if X = Seam_X1 or else X = Seam_X2 or else Integer (Y) = Seam_Y1 then
                        Col := Groove_C;
                     elsif X = Seam_X1 + 1 or else X = Seam_X2 + 1 or else Integer (Y) = Seam_Y1 + 1 then
                        Col := Lerp (Col, Bevel_Hi, 115);
                     end if;
                     --  Signature recessed machined teal datum bar on upper-left vertical seam
                     if Integer (Y) >= Datum_Y0 and then Integer (Y) <= Datum_Y1 and then
                       X >= Seam_X1 - Datum_W and then X < Seam_X1
                     then
                        Col := Teal_Bar;
                     end if;
                     Row_Pixels (I) := Col;
                  end;
               end loop;
            end;
         end loop;

         --  Subtle recessed CNC hex fasteners in panel corners
         Draw_Fastener (Fastener_Inset, Fastener_Inset);
         Draw_Fastener (Integer (CW) - Fastener_Inset, Fastener_Inset);
         Draw_Fastener (Fastener_Inset, Integer (CH) - Fastener_Inset);
         Draw_Fastener (Integer (CW) - Fastener_Inset, Integer (CH) - Fastener_Inset);
         Draw_Fastener (Seam_X1 - Fastener_Inset, Seam_Y1 - Fastener_Inset);
      end Render_Brushed_Titanium;

      -----------------------------------------------------------------------
      --  9. Drafting Mist (Alloy Light Architectural Vellum & Compass Arcs)
      -----------------------------------------------------------------------
      procedure Render_Drafting_Mist is
         Grid_Minor : constant Positive := Positive'Max (12, Min_Dim / 40);
         Grid_Major : constant Positive := Grid_Minor * 4;
         CX : constant Integer := (Integer (CW) * 60) / 100;
         CY : constant Integer := (Integer (CH) * 48) / 100;
         R1 : constant Integer := (Integer (Min_Dim) * 22) / 100;
         R2 : constant Integer := (Integer (Min_Dim) * 38) / 100;
         R3 : constant Integer := (Integer (Min_Dim) * 56) / 100;
         Grid_Min_C : constant Unsigned_32 := RGB (158, 174, 190);
         Grid_Maj_C : constant Unsigned_32 := RGB (126, 146, 166);
         Teal_Ink   : constant Unsigned_32 := RGB (44, 126, 144);
         Slate_Ink  : constant Unsigned_32 := RGB (96, 118, 138);
      begin
         Fill_Gradient_Base
           (RGB (236, 240, 245), RGB (214, 222, 232), RGB (248, 250, 252),
            CX, CY, (Integer (Min_Dim) * 60) / 100, 120);
         Draw_Drafting_Grid (Grid_Minor, Grid_Major, Grid_Min_C, Grid_Maj_C, 42, 76);
         Draw_AA_Line_FP4 (0, CY * 16, Integer (CW) * 16, CY * 16, 7, Slate_Ink, 46);
         Draw_AA_Line_FP4 (CX * 16, 0, CX * 16, Integer (CH) * 16, 7, Slate_Ink, 46);
         Draw_AA_Circle (CX, CY, R1, 9, Teal_Ink, 110);
         Draw_AA_Circle (CX, CY, R2, 8, Slate_Ink, 82, Dash_Period => 104);
         Draw_AA_Circle (CX, CY, R3, 9, Teal_Ink, 72, Full_Circle => False,
                         Start_Ang => 2200, End_Ang => 3950);
         Draw_AA_Disc_FP4 (CX * 16, CY * 16, Integer'Max (20, Min_Dim / 24), Teal_Ink, 160);
      end Render_Drafting_Mist;

      -----------------------------------------------------------------------
      --  10. Daylight Meridian (Alloy Light Sun-Path & Live Solstice Altitude Dial)
      -----------------------------------------------------------------------
      procedure Render_Daylight_Meridian is
         Hor_Y  : constant Integer := (Integer (CH) * 76) / 100;
         CX     : constant Integer := Integer (CW) / 2;
         R_Sum  : constant Integer := Integer'Min ((Integer (CW) * 34) / 100, (Integer (CH) * 56) / 100);
         R_Win  : constant Integer := (R_Sum * 54) / 100;
         --  Live seasonal solar arc radius from Day_Of_Year (172 = Summer Solstice, 355 = Winter Solstice)
         Year_Ang : constant Integer := ((Clock.Day_Of_Year - 172) * 4096) / 365;
         Season_F : constant Integer := (Cos_Q15 (Year_Ang) + 32768) / 256; --  0 (Winter) .. 256 (Summer)
         R_Today  : constant Integer := R_Win + ((R_Sum - R_Win) * Season_F) / 256;
         --  Live sun angle left-to-right: Dawn (2048 = 06:00) -> Noon (3072 = 12:00) -> Dusk (4095 = 18:00)
         Slot_Clamped : constant Integer := Integer'Max (24, Integer'Min (72, Clock.Minute_Slot));
         Sun_Ang : constant Integer := 2048 + ((Slot_Clamped - 24) * 2047) / 48;
         Sun_X   : constant Integer := CX + (R_Today * Cos_Q15 (Sun_Ang)) / 32768;
         Sun_Y   : constant Integer := Hor_Y + (R_Today * Sin_Q15 (Sun_Ang)) / 32768;
         Rule_C  : constant Unsigned_32 := RGB (134, 142, 148);
         Win_C   : constant Unsigned_32 := RGB (114, 148, 154);
         Amber_C : constant Unsigned_32 := RGB (198, 134, 42);
         Amber_L : constant Unsigned_32 := RGB (216, 168, 92);
         Pivot_C : constant Unsigned_32 := RGB (92, 104, 114);
         Sun_R   : constant Integer := Integer'Max (4, Min_Dim / 48);
      begin
         Fill_Gradient_Base
           (RGB (236, 236, 230), RGB (218, 219, 214), RGB (246, 245, 240),
            CX, Hor_Y - R_Today / 2, (Integer (Min_Dim) * 65) / 100, 110);

         --  Horizon baseline & vertical solar noon meridian
         Draw_AA_Line_FP4 ((CX - R_Sum - R_Sum / 3) * 16, Hor_Y * 16,
                           (CX + R_Sum + R_Sum / 3) * 16, Hor_Y * 16, 9, Rule_C, 165);
         Draw_AA_Line_FP4 (CX * 16, (Hor_Y - R_Sum - Integer'Max (10, R_Sum / 6)) * 16,
                           CX * 16, (Hor_Y + Integer'Max (14, R_Sum / 4)) * 16, 8, Rule_C, 115);

         --  Summer Solstice (outer solid), Winter Solstice (inner dashed), Current Day (live amber)
         Draw_AA_Circle (CX, Hor_Y, R_Sum, 10, Rule_C, 165,
                         Full_Circle => False, Start_Ang => 2048, End_Ang => 4095);
         Draw_AA_Circle (CX, Hor_Y, R_Win, 9, Win_C, 135,
                         Full_Circle => False, Start_Ang => 2048, End_Ang => 4095, Dash_Period => 128);
         Draw_AA_Circle (CX, Hor_Y, R_Today, 11, Amber_L, 195,
                         Full_Circle => False, Start_Ang => 2048, End_Ang => 4095);

         --  12 hourly calibration ticks around the Summer Solstice dial
         for K in 0 .. 12 loop
            declare
               Ang : constant Integer := 2048 + (K * 2048) / 12;
               C_A : constant Integer := Cos_Q15 (Ang);
               S_A : constant Integer := Sin_Q15 (Ang);
               Major : constant Boolean := (K mod 3) = 0;
               TL : constant Integer := (if Major then Integer'Max (5, Min_Dim / 65)
                                         else Integer'Max (3, Min_Dim / 125));
            begin
               Draw_AA_Line_FP4
                 (CX * 16 + ((R_Sum - TL) * 16 * C_A) / 32768,
                  Hor_Y * 16 + ((R_Sum - TL) * 16 * S_A) / 32768,
                  CX * 16 + (R_Sum * 16 * C_A) / 32768,
                  Hor_Y * 16 + (R_Sum * 16 * S_A) / 32768,
                  8, Pivot_C, (if Major then 180 else 110));
            end;
         end loop;

         --  Meridian sight-line from pivot to live sun position
         Draw_AA_Line_FP4 (CX * 16, Hor_Y * 16, Sun_X * 16, Sun_Y * 16, 8, Amber_L, 155);
         Draw_AA_Disc_FP4 (CX * 16, Hor_Y * 16, Integer'Max (24, Sun_R * 5), Pivot_C, 230);

         --  Live sun marker disc + precision outer ring
         Draw_Radial_Glow (Sun_X, Sun_Y, Sun_R * 4, Amber_L, 70);
         Draw_AA_Circle (Sun_X, Sun_Y, Sun_R + Integer'Max (3, Sun_R / 2), 9, Amber_L, 190);
         Draw_AA_Disc_FP4 (Sun_X * 16, Sun_Y * 16, Sun_R * 16, Amber_C, 250);
      end Render_Daylight_Meridian;

      pragma Unreferenced (Put_Pixel);
   begin
      if Clip_W = 0 or else Clip_H = 0 then
         return;
      end if;
      case Style.Procedural is
         when Style_Of.None =>
            null;
         when Style_Of.Alloy_Blueprint =>
            Render_Alloy_Blueprint;
         when Style_Of.Orbital_Astrolabe =>
            Render_Orbital_Astrolabe;
         when Style_Of.Solar_Horizon =>
            Render_Solar_Horizon;
         when Style_Of.Machined_Topo =>
            Render_Topography (Light_Mode => False);
         when Style_Of.Harmonic_Wavefield =>
            Render_Harmonic_Wavefield;
         when Style_Of.Anodized_Lattice =>
            Render_Anodized_Lattice;
         when Style_Of.Brushed_Titanium =>
            Render_Brushed_Titanium;
         when Style_Of.Drafting_Mist =>
            Render_Drafting_Mist;
         when Style_Of.Drafting_Topo =>
            Render_Topography (Light_Mode => True);
         when Style_Of.Daylight_Meridian =>
            Render_Daylight_Meridian;
      end case;
   end Render_Procedural_Rect;

   procedure Render
     (Target : System.Address;
      Width, Height, Pitch : Positive)
   is
   begin
      Paint (Target, Width, Height, Pitch, 0, 0, Width, Height);
   end Render;

   procedure Paint
     (Target : System.Address;
      Width, Height, Pitch : Positive;
      X, Y, W, H : Natural;
      Style : Desktop_Backdrop_Style.Backdrop := Desktop_Backdrop_Style.Flat)
   is
      package S renames Compositor_Image_Sampling;
      package Strips renames Compositor_Backdrop_Strips;
      Source_Width : constant S.Extent := Image_Width (Style);
      Source_Height : constant S.Extent := Image_Height (Style);
      Has_Image : constant Boolean := Image_Ready (Style);
      Background : constant Unsigned_32 :=
        Desktop_Backdrop_Style.Color (Style);
      Source : constant Pixels (0 .. Source_Width * Source_Height - 1)
        with Import, Address => Raster (Style);
      Plan : S.Layout;
      First : Natural := X;
      function Sample (X, Y : S.Index) return Unsigned_32 is
        (Source (Y * Source_Width + X)) with Inline;
   begin
      -- Output extents and clipping belong to the validated display geometry.
      -- Reject invalid callers before computing offsets or touching memory.
      if Width > S.Extent'Last or else Height > S.Extent'Last or else
        Pitch / 4 < Width or else Pitch > Natural'Last / Height or else
        X >= Width or else Y >= Height or else W = 0 or else H = 0 or else
        W > Width - X or else H > Height - Y
      then return; end if;

      if Style_Of.Has_Procedural (Style) then
         Render_Procedural_Rect (Target, Pitch, 0, 0, Width, Height, X, Y, W, H, Style);
         return;
      end if;

      Plan := S.Prepare (S.Extent (Width), S.Extent (Height), Source_Width, Source_Height,
        Desktop_Backdrop_Style.Placement (Style.Position));
      --  Strip by strip (Strips.Width columns), row by row. A source row's
      --  horizontal pass is kept (two rows, Row_Pass) and reused while the
      --  output rows below still sample it, so each pixel costs one
      --  vertical blend and, amortized, at most one horizontal one: the
      --  pixels are the same as blending all four neighbours per pixel.
      while First < X + W loop
         declare
            Length : constant Strips.Count := Natural'Min (Strips.Width, X + W - First);
            Columns : constant Strips.Samples :=
              (if Has_Image then Strips.Prepare (Plan, S.Index (First), Length)
               else [others => (Valid => False)]);
            type Row_Pass is array (Strips.Slot) of Unsigned_32;
            Passes : array (0 .. 1) of Row_Pass := [others => [others => 0]];
            --  The source row each pass holds (none yet: -1).
            Held : array (0 .. 1) of Integer := [-1, -1];
            AY : S.Axis_Sample;
            --  The pass holding source row R, computed into the slot that
            --  Keep does not hold when it is missing.
            function Pass_For (R : S.Index; Keep : Integer) return Natural is
               Slot : Natural;
            begin
               if Held (0) = R then return 0; elsif Held (1) = R then return 1; end if;
               Slot := (if Held (0) = Keep then 1 else 0);
               for I in 0 .. Length - 1 loop
                  declare
                     AX : S.Axis_Sample renames Columns (I);
                  begin
                     if AX.Valid then
                        Passes (Slot) (I) := Blend (Sample (AX.First, R), Sample (AX.Last, R), AX.Weight);
                     end if;
                  end;
               end loop;
               Held (Slot) := R;
               return Slot;
            end Pass_For;
         begin
            for Row in Y .. Y + H - 1 loop
               AY := (if Has_Image then S.Vertical (Plan, S.Position (Row * 256))
                      else (Valid => False));
               if AY.Valid then
                  declare
                     Top : constant Natural := Pass_For (AY.First, AY.Last);
                     Bottom : constant Natural := Pass_For (AY.Last, AY.First);
                     --  SEC-025: own: the caller's private target (a wallpaper layer or the frame
                     --  Desktop draws); no peer writes it.
                     Target_Row : Pixels (0 .. Length - 1) with Import, Address => Target +
                       Storage_Offset (Row * Pitch + First * 4);
                  begin
                     for I in 0 .. Length - 1 loop
                        Target_Row (I) :=
                          (if Columns (I).Valid
                           then Blend (Passes (Top) (I), Passes (Bottom) (I), AY.Weight)
                           else Background);
                     end loop;
                  end;
               else
                  declare
                     --  SEC-025: own: the caller's private target (a wallpaper layer or the frame
                     --  Desktop draws); no peer writes it.
                     Target_Row : Pixels (0 .. Length - 1) with Import, Address => Target +
                       Storage_Offset (Row * Pitch + First * 4);
                  begin
                     Target_Row := [others => Background];
                  end;
               end if;
            end loop;
            First := First + Length;
         end;
      end loop;
   end Paint;

   procedure Paint_Output
     (Target : System.Address; Pitch : Positive;
      Screen : CuBit.Display_Geometry.Output;
      Bounds : CuBit.Display_Geometry.Logical_Rectangle;
      Damage : CuBit.Display_Geometry.Physical_Rectangle;
      Style : Desktop_Backdrop_Style.Backdrop := Desktop_Backdrop_Style.Flat)
   is
      package G renames CuBit.Display_Geometry;
      package S renames Compositor_Image_Sampling;
      use type G.Pixel_Edge;
      W : constant S.Wide := S.Wide (Bounds.Right) - S.Wide (Bounds.Left);
      H : constant S.Wide := S.Wide (Bounds.Bottom) - S.Wide (Bounds.Top);
      Area : constant G.Physical_Rectangle := Compositor_Text.Clip (Screen, Bounds, Damage);
      IW : constant S.Extent := Image_Width (Style);
      IH : constant S.Extent := Image_Height (Style);
      Background : constant Unsigned_32 :=
        Desktop_Backdrop_Style.Color (Style);
      Has_Image : constant Boolean := Image_Ready (Style);
      Source : constant Pixels (0 .. IW * IH - 1)
        with Import, Address => Raster (Style);
      Plan : S.Layout;
      Point : Compositor_Sampling.Fine_Sample;
      Q : S.Sample;
      Color : Unsigned_32;
      function Read_Source (X, Y : S.Index) return Unsigned_32 is
        (Source (Y * IW + X));
   begin
      if W not in 1 .. S.Wide (S.Extent'Last) or else
        H not in 1 .. S.Wide (S.Extent'Last) or else
        Area.Left >= Area.Right or else Area.Top >= Area.Bottom
      then return; end if;

      --  Direct native-resolution procedural render into the physical preview/output rect.
      if Style_Of.Has_Procedural (Style) then
         declare
            Full_Box : constant G.Physical_Rectangle :=
              Compositor_Text.Clip (Screen, Bounds, (0, 0, Screen.Width, Screen.Height));
            Box_W : constant Natural :=
              (if Full_Box.Right > Full_Box.Left then Natural (Full_Box.Right - Full_Box.Left) else 0);
            Box_H : constant Natural :=
              (if Full_Box.Bottom > Full_Box.Top then Natural (Full_Box.Bottom - Full_Box.Top) else 0);
         begin
            if Box_W > 0 and then Box_H > 0 and then
              Area.Left >= Full_Box.Left and then Area.Top >= Full_Box.Top and then
              Area.Right <= Full_Box.Right and then Area.Bottom <= Full_Box.Bottom
            then
               Render_Procedural_Rect
                 (Target, Pitch,
                  Origin_X => Natural (Full_Box.Left),
                  Origin_Y => Natural (Full_Box.Top),
                  CW => Box_W, CH => Box_H,
                  Clip_X => Natural (Area.Left - Full_Box.Left),
                  Clip_Y => Natural (Area.Top - Full_Box.Top),
                  Clip_W => Natural (Area.Right - Area.Left),
                  Clip_H => Natural (Area.Bottom - Area.Top),
                  Style => Style);
               return;
            end if;
         end;
      end if;

      Plan := S.Prepare (S.Extent (W), S.Extent (H), IW, IH,
        Desktop_Backdrop_Style.Placement (Style.Position));
      for Y in Area.Top .. Area.Bottom - 1 loop
         for X in Area.Left .. Area.Right - 1 loop
            Point := Compositor_Sampling.Fine_Map (Screen, (X, Y), Bounds,
              Compositor_Sampling.Fine_Extent (W * 256), Compositor_Sampling.Fine_Extent (H * 256));
            if Point.Valid then
               Color := Background;
               if Has_Image then
                  Q := S.At_Point (Plan, S.From_Centre (Point.X, S.Extent (W)),
                                        S.From_Centre (Point.Y, S.Extent (H)));
                  if Q.Valid then
                     Color := Blend
                       (Blend (Read_Source (Q.X0, Q.Y0), Read_Source (Q.X1, Q.Y0), Q.FX),
                        Blend (Read_Source (Q.X0, Q.Y1), Read_Source (Q.X1, Q.Y1), Q.FX), Q.FY);
                  end if;
               end if;
               declare
                  Pixel : Unsigned_32 with Import, Address => Target +
                    Storage_Offset (Natural (Y) * Pitch + Natural (X) * 4);
               begin Pixel := Color; end;
            end if;
         end loop;
      end loop;
   end Paint_Output;
end Desktop_Wallpaper;
