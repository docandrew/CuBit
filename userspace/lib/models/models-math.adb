-------------------------------------------------------------------------------
--  CuBit Models Library — Freestanding Pure-Ada IEEE-754 Math
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
-------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Unchecked_Conversion;

package body Models.Math is

   function Float_To_U32 is new Ada.Unchecked_Conversion (Float, Unsigned_32);
   function U32_To_Float is new Ada.Unchecked_Conversion (Unsigned_32, Float);

   Pi      : constant Float := 3.14159265358979323846;
   Two_Pi  : constant Float := 6.28318530717958647692;
   Half_Pi : constant Float := 1.57079632679489661923;
   Inv_Ln2 : constant Float := 1.44269504088896340736;
   Ln2     : constant Float := 0.69314718055994530942;

   --  IEEE-754 initial guess + 4 Newton-Raphson iterations -> full 24-bit Float32 accuracy.
   function Sqrt (X : Float) return Float is
      Bits : Unsigned_32;
      G    : Float;
   begin
      if X <= 0.0 then
         return 0.0;
      end if;
      Bits := Float_To_U32 (X);
      Bits := Shift_Right (Bits, 1) + 16#1FC0_0000#;
      G := U32_To_Float (Bits);
      for I in 1 .. 4 loop
         G := 0.5 * (G + X / G);
      end loop;
      return G;
   end Sqrt;

   --  Range-reduced exp(x) = 2^k * exp(r), |r| <= ln(2)/2, degree-6 minimax polynomial.
   function Exp (X : Float) return Float is
      Clamped : Float := X;
      K       : Integer;
      R       : Float;
      Poly    : Float;
      Pow2_U  : Unsigned_32;
   begin
      if Clamped < -87.0 then
         return 0.0;
      elsif Clamped > 88.0 then
         Clamped := 88.0;
      end if;

      K := Integer (Float'Rounding (Clamped * Inv_Ln2));
      R := Clamped - Float (K) * Ln2;

      Poly := 1.0 + R * (1.0 + R * (0.5 + R * (0.16666667 + R * (0.041666668
              + R * (0.008333334 + R * 0.001388889)))));

      if K < -126 then
         return 0.0;
      elsif K > 127 then
         return 3.4e38;
      end if;
      Pow2_U := Shift_Left (Unsigned_32 (K + 127), 23);
      return Poly * U32_To_Float (Pow2_U);
   end Exp;

   --  IEEE-754 natural log: X = 2^e * m, m in [sqrt(0.5), sqrt(2)],
   --  ln(m) = 2 * (y + y^3/3 + y^5/5 + y^7/7 + y^9/9), y = (m - 1)/(m + 1).
   function Ln (X : Float) return Float is
      Sqrt_Half : constant Float := 0.7071067811865475;
      Bits      : Unsigned_32;
      E         : Integer;
      M         : Float;
      Y, Y2     : Float;
   begin
      if X <= 0.0 then
         return -87.0;
      end if;
      Bits := Float_To_U32 (X);
      E    := Integer (Shift_Right (Bits, 23) and 16#FF#) - 127;
      M    := U32_To_Float ((Bits and 16#007F_FFFF#) or 16#3F80_0000#);
      if M > 1.4142135623730951 then
         M := M * 0.5;
         E := E + 1;
      elsif M < Sqrt_Half then
         M := M * 2.0;
         E := E - 1;
      end if;
      Y  := (M - 1.0) / (M + 1.0);
      Y2 := Y * Y;
      return Float (E) * Ln2
        + 2.0 * Y * (1.0 + Y2 * (0.33333334 + Y2 * (0.2 + Y2 * (0.14285715 + Y2 * 0.11111111))));
   end Ln;

   function Pow_Pos (Base, Exponent : Float) return Float is
     (Exp (Exponent * Ln (Base)));

   --  Range-reduced sin(x) using degree-7 minimax on [-pi/2, pi/2].
   function Sin (X : Float) return Float is
      T  : Float := X;
      K  : Integer;
      X2 : Float;
   begin
      K := Integer (Float'Rounding (T / Two_Pi));
      T := T - Float (K) * Two_Pi;
      if T > Half_Pi then
         T := Pi - T;
      elsif T < -Half_Pi then
         T := -Pi - T;
      end if;
      X2 := T * T;
      return T * (1.0 + X2 * (-0.16666667 + X2 * (0.0083333315
                  + X2 * (-0.0001984090 + X2 * 2.7526e-6))));
   end Sin;

   function Cos (X : Float) return Float is
     (Sin (X + Half_Pi));

end Models.Math;
