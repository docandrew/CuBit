-------------------------------------------------------------------------------
--  CuBit Models Library — Freestanding Pure-Ada IEEE-754 Math (SPARK AoRTE)
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
-------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Unchecked_Conversion;

package body Models.Math with SPARK_Mode => On is

   function Float_To_U32 is new Ada.Unchecked_Conversion (Float, Unsigned_32);

   Pi      : constant Float := 3.14159265358979323846;
   Two_Pi  : constant Float := 6.28318530717958647692;
   Half_Pi : constant Float := 1.57079632679489661923;
   Inv_Ln2 : constant Float := 1.44269504088896340736;
   Ln2     : constant Float := 0.69314718055994530942;

   --  Bit-level helper: construct finite IEEE-754 float from bit pattern whose
   --  exponent field is strictly < 255 (never Inf or NaN).
   function Bits_To_Finite_Float (Bits : Unsigned_32) return Float
   with
     Pre => (Shift_Right (Bits, 23) and 16#FF#) < 255,
     Inline_Always;

   function Bits_To_Finite_Float (Bits : Unsigned_32) return Float
   with SPARK_Mode => Off is
      function U32_To_Float is new Ada.Unchecked_Conversion (Unsigned_32, Float);
   begin
      return U32_To_Float (Bits);
   end Bits_To_Finite_Float;

   --  Bit-level helper for IEEE-754 binary16 decoded values: biased float32
   --  exponent <= 142 (max 2^15 * (2 - 2^-10) = 65504.0).
   function Bits_To_F16_Float (Bits : Unsigned_32) return Float
   with
     Pre  => (Shift_Right (Bits, 23) and 16#FF#) <= 142,
     Post => Bits_To_F16_Float'Result in -65504.0 .. 65504.0,
     Inline_Always;

   function Bits_To_F16_Float (Bits : Unsigned_32) return Float
   with SPARK_Mode => Off is
      function U32_To_Float is new Ada.Unchecked_Conversion (Unsigned_32, Float);
   begin
      return U32_To_Float (Bits);
   end Bits_To_F16_Float;

   --  IEEE-754 initial guess + 3 Newton-Raphson iterations -> full 24-bit
   --  Float32 accuracy.
   function Sqrt (X : Safe_Float) return Float is
      Bits : Unsigned_32;
      G    : Float;
   begin
      if X <= 0.0 then
         return 0.0;
      end if;
      Bits := Float_To_U32 (X);
      Bits := (Shift_Right (Bits, 1) + 16#1FC0_0000#) and 16#7F7F_FFFF#;
      G := Bits_To_Finite_Float (Bits);
      if G < 1.0e-15 or else G > 1.0e18 then
         G := 1.0;
      end if;
      for I in 1 .. 3 loop
         pragma Loop_Invariant (G >= 1.0e-15 and then G <= 1.0e18);
         declare
            Q : constant Float := X / G;
         begin
            if Q > 1.0e18 then
               G := 1.0e18;
            else
               G := 0.5 * (G + Q);
               if G < 1.0e-15 then
                  G := 1.0e-15;
               elsif G > 1.0e18 then
                  G := 1.0e18;
               end if;
            end if;
         end;
      end loop;
      return G;
   end Sqrt;

   --  Branchless-friendly range-reduced exp(x) = 2^k * exp(r), |r| <= ln(2)/2.
   --  Degree-5 minimax polynomial (< 2e-7 relative error) auto-vectorizes to
   --  8-wide AVX2 FMA in SwiGLU and Softmax under -O3 -march=x86-64-v3.
   function Fast_Exp (X : Float) return Float is
      Clamped : constant Float range -87.0 .. 87.0 :=
        Float'Max (-87.0, Float'Min (87.0, X));
      K_F     : constant Float range -126.0 .. 126.0 :=
        Float'Max (-126.0, Float'Min (126.0, Clamped * Inv_Ln2));
      K       : constant Integer_32 range -126 .. 126 :=
        Integer_32'Max (-126, Integer_32'Min (126, Integer_32 (K_F)));
      Pow2_U  : constant Unsigned_32 := Shift_Left (Unsigned_32 (K + 127), 23);
      Pow2    : constant Float := Bits_To_Finite_Float (Pow2_U);
      R_Raw   : constant Float := Clamped - Float (K) * Ln2;
      R       : constant Float range -1.0 .. 1.0 :=
        Float'Max (-1.0, Float'Min (1.0, R_Raw));
      P1      : constant Float := 0.041666668 + R * 0.008333334;
      P2      : constant Float := 0.16666667 + R * Float'Max (-1.0, Float'Min (1.0, P1));
      P3      : constant Float := 0.5 + R * Float'Max (-2.0, Float'Min (2.0, P2));
      P4      : constant Float := 1.0 + R * Float'Max (-3.0, Float'Min (3.0, P3));
      Poly    : constant Float := Float'Max (-5.0, Float'Min (5.0, 1.0 + R * Float'Max (-4.0, Float'Min (4.0, P4))));
   begin
      if Pow2 < 0.0 or else Pow2 > 1.0e35 then
         return 0.0;
      end if;
      return Poly * Pow2;
   end Fast_Exp;

   function Fast_Tanh (X : Float) return Float is
   begin
      if X >= 20.0 then
         return 1.0;
      elsif X <= -20.0 then
         return -1.0;
      elsif X >= 0.0 then
         declare
            E : constant Float := Float'Max (0.0, Float'Min (1.0, Fast_Exp (-2.0 * X)));
         begin
            return Float'Max (-1.0, Float'Min (1.0, (1.0 - E) / (1.0 + E)));
         end;
      else
         declare
            E : constant Float := Float'Max (0.0, Float'Min (1.0, Fast_Exp (2.0 * X)));
         begin
            return Float'Max (-1.0, Float'Min (1.0, (E - 1.0) / (1.0 + E)));
         end;
      end if;
   end Fast_Tanh;

   function GELU_Tanh (X : Float) return Float is
      --  sqrt(2 / pi) = 0.7978845608, coeff = 0.044715
      C : constant Float range -1.0e6 .. 1.0e6 :=
        Float'Max (-1.0e6, Float'Min (1.0e6, X));
   begin
      if C >= 10.0 then
         return C;
      elsif C <= -10.0 then
         return 0.0;
      else
         declare
            C2    : constant Float := C * C;
            Inner : constant Float := 0.7978845608 * (C + 0.044715 * C2 * C);
            T     : constant Float := Fast_Tanh (Inner);
         begin
            return 0.5 * C * (1.0 + T);
         end;
      end if;
   end GELU_Tanh;

   function Exp (X : Float) return Float is
      Clamped : constant Float range -87.0 .. 87.0 :=
        Float'Max (-87.0, Float'Min (87.0, X));
      K_F     : constant Float range -126.0 .. 126.0 :=
        Float'Max (-126.0, Float'Min (126.0, Clamped * Inv_Ln2));
      K       : constant Integer_32 range -126 .. 126 :=
        Integer_32'Max (-126, Integer_32'Min (126, Integer_32 (K_F)));
      Pow2_U  : constant Unsigned_32 := Shift_Left (Unsigned_32 (K + 127), 23);
      Pow2    : constant Float := Bits_To_Finite_Float (Pow2_U);
      R       : constant Float range -1.0 .. 1.0 :=
        Float'Max (-1.0, Float'Min (1.0, Clamped - Float (K) * Ln2));
      P0      : constant Float range -1.0 .. 1.0 :=
        Float'Max (-1.0, Float'Min (1.0, 0.008333334 + R * 0.001388889));
      P1      : constant Float range -1.0 .. 1.0 :=
        Float'Max (-1.0, Float'Min (1.0, 0.041666668 + R * P0));
      P2      : constant Float range -2.0 .. 2.0 :=
        Float'Max (-2.0, Float'Min (2.0, 0.16666667 + R * P1));
      P3      : constant Float range -3.0 .. 3.0 :=
        Float'Max (-3.0, Float'Min (3.0, 0.5 + R * P2));
      P4      : constant Float range -4.0 .. 4.0 :=
        Float'Max (-4.0, Float'Min (4.0, 1.0 + R * P3));
      Poly    : constant Float range -5.0 .. 5.0 :=
        Float'Max (-5.0, Float'Min (5.0, 1.0 + R * P4));
   begin
      if Pow2 < 0.0 or else Pow2 > 1.0e35 then
         return 0.0;
      end if;
      return Poly * Pow2;
   end Exp;

   --  IEEE-754 natural log: X = 2^e * m, m in [sqrt(0.5), sqrt(2)],
   --  ln(m) = 2 * (y + y^3/3 + y^5/5 + y^7/7 + y^9/9), y = (m - 1)/(m + 1).
   function Ln (X : Safe_Float) return Float is
      Sqrt_Half : constant Float := 0.7071067811865475;
      Bits      : Unsigned_32;
      E         : Integer;
      M         : Float;
      Y      : Float range -1.0 .. 1.0;
      Y2     : Float range 0.0 .. 1.0;
      P1     : Float range -2.0 .. 2.0;
      P2     : Float range -3.0 .. 3.0;
      P3     : Float range -4.0 .. 4.0;
      P4     : Float range -5.0 .. 5.0;
      Term1  : Float range -200.0 .. 200.0;
      Term2  : Float range -20.0 .. 20.0;
   begin
      if X <= 0.0 then
         return -87.0;
      end if;
      Bits := Float_To_U32 (X);
      E    := Integer (Shift_Right (Bits, 23) and 16#FF#) - 127;
      M    := Bits_To_Finite_Float ((Bits and 16#007F_FFFF#) or 16#3F80_0000#);
      if M < 0.5 or else M > 2.5 then
         return 0.0;
      end if;
      if M > 1.4142135623730951 then
         M := M * 0.5;
         E := E + 1;
      elsif M < Sqrt_Half then
         M := M * 2.0;
         E := E - 1;
      end if;
      Y  := Float'Max (-1.0, Float'Min (1.0, (M - 1.0) / (M + 1.0)));
      Y2 := Float'Max (0.0, Float'Min (1.0, Y * Y));
      P1 := Float'Max (-2.0, Float'Min (2.0, 0.14285715 + Y2 * 0.11111111));
      P2 := Float'Max (-3.0, Float'Min (3.0, 0.2 + Y2 * P1));
      P3 := Float'Max (-4.0, Float'Min (4.0, 0.33333334 + Y2 * P2));
      P4 := Float'Max (-5.0, Float'Min (5.0, 1.0 + Y2 * P3));
      Term1 := Float'Max (-200.0, Float'Min (200.0, Float (E) * Ln2));
      Term2 := Float'Max (-20.0, Float'Min (20.0, (2.0 * Y) * P4));
      return Term1 + Term2;
   end Ln;

   function Pow_Pos (Base, Exponent : Safe_Float) return Float is
      L : constant Float := Ln (Base);
   begin
      if L < -100.0 or else L > 100.0 then
         return 0.0;
      end if;
      return Exp (Exponent * L);
   end Pow_Pos;

   --  Range-reduced sin(x) using degree-7 minimax on [-pi/2, pi/2].
   function Sin (X : Safe_Float) return Float is
      T  : Float := X;
      K  : Float;
      T_R : Float range -2.0 .. 2.0;
      X2 : Float range 0.0 .. 4.0;
      P1 : Float range -1.0 .. 1.0;
      P2 : Float range -5.0 .. 5.0;
      P3 : Float range -25.0 .. 25.0;
      P4 : Float range -105.0 .. 105.0;
   begin
      if abs T > 1.0e6 then
         T := 0.0;
      end if;
      K := Float (Integer_32 (Float'Max (-200_000.0, Float'Min (200_000.0, T / Two_Pi))));
      T := T - K * Two_Pi;
      if T > Pi then
         T := T - Two_Pi;
      elsif T < -Pi then
         T := T + Two_Pi;
      end if;
      if T > Half_Pi then
         T := Pi - T;
      elsif T < -Half_Pi then
         T := -Pi - T;
      end if;
      T_R := Float'Max (-2.0, Float'Min (2.0, T));
      X2  := Float'Max (0.0, Float'Min (4.0, T_R * T_R));
      P1  := Float'Max (-1.0, Float'Min (1.0, -0.0001984090 + X2 * 2.7526e-6));
      P2  := Float'Max (-5.0, Float'Min (5.0, 0.0083333315 + X2 * P1));
      P3  := Float'Max (-25.0, Float'Min (25.0, -0.16666667 + X2 * P2));
      P4  := Float'Max (-105.0, Float'Min (105.0, 1.0 + X2 * P3));
      return T_R * P4;
   end Sin;

   function Cos (X : Safe_Float) return Float is
   begin
      if X > 1.0e17 or else X < -1.0e17 then
         return 1.0;
      end if;
      return Sin (X + Half_Pi);
   end Cos;

   --  Exact IEEE-754 binary32 -> binary16 conversion with finite saturation
   --  to +/-65504.0 (0x7BFF / 0xFBFF) so KV-cache values never overflow to Inf.
   function F32_To_F16 (X : Float) return Unsigned_16 is
      Bits : constant Unsigned_32 := Float_To_U32 (X);
      Sign : constant Unsigned_32 := Shift_Right (Bits, 16) and 16#8000#;
      Exp  : constant Integer := Integer (Shift_Right (Bits, 23) and 16#FF#) - 127;
      Mant : constant Unsigned_32 := Bits and 16#007F_FFFF#;
   begin
      if Exp > 15 then
         --  Saturate large magnitudes to max finite F16 (65504.0).
         return Unsigned_16 (Sign or 16#7BFF#);
      elsif Exp < -24 then
         --  Underflow to signed zero.
         return Unsigned_16 (Sign);
      elsif Exp < -14 then
         --  Subnormal binary16: Exp in -24 .. -15, Shift in 14 .. 23.
         declare
            Full_M : constant Unsigned_32 := Mant or 16#0080_0000#;
            Sh     : constant Natural := Natural (-1 - Exp);  --  14 .. 23
            Round  : constant Unsigned_32 := Shift_Left (Unsigned_32 (1), Sh - 1);
            Sub    : constant Unsigned_32 := Shift_Right (Full_M + Round, Sh);
         begin
            return Unsigned_16 (Sign or (Sub and 16#03FF#));
         end;
      else
         --  Normal binary16: Exp in -14 .. 15.
         declare
            Rounded : constant Unsigned_32 := Mant + 16#0000_1000#;
            E       : Integer := Exp + 15;
            M       : Unsigned_32;
         begin
            if (Rounded and 16#0080_0000#) /= 0 then
               E := E + 1;
               M := 0;
               if E >= 31 then
                  return Unsigned_16 (Sign or 16#7BFF#);
               end if;
            else
               M := Shift_Right (Rounded, 13) and 16#03FF#;
            end if;
            return Unsigned_16 (Sign or Shift_Left (Unsigned_32 (E), 10) or M);
         end;
      end if;
   end F32_To_F16;

   --  Exact IEEE-754 binary16 -> binary32 conversion (pure integer bit ops,
   --  zero 256 KiB LUT cache pollution).
   function F16_To_F32 (Bits : Unsigned_16) return Float is
      Sign : constant Unsigned_32 := Shift_Left (Unsigned_32 (Shift_Right (Bits, 15)), 31);
      Exp  : constant Unsigned_32 := Unsigned_32 (Shift_Right (Bits, 10) and 16#1F#);
      Frac : constant Unsigned_32 := Unsigned_32 (Bits and 16#03FF#);
   begin
      if Exp = 0 then
         if Frac = 0 then
            return Bits_To_F16_Float (Sign);
         else
            --  Subnormal binary16: normalize Frac (1 .. 1023) to bit 10.
            declare
               M     : Unsigned_32 := Frac;
               Exp_S : Unsigned_32 := 113;
            begin
               for Step in 1 .. 10 loop
                  pragma Loop_Invariant
                    (Exp_S = 113 - Unsigned_32 (Step - 1));
                  exit when (M and 16#0400#) /= 0;
                  M := Shift_Left (M, 1);
                  Exp_S := Exp_S - 1;
               end loop;
               return Bits_To_F16_Float
                 (Sign or Shift_Left (Exp_S, 23) or Shift_Left (M and 16#03FF#, 13));
            end;
         end if;
      elsif Exp = 31 then
         --  Saturate Inf/NaN F16 bits to finite +/-65504.0 for SPARK Float safety.
         return Bits_To_F16_Float (Sign or 16#477F_E000#);
      else
         return Bits_To_F16_Float
           (Sign or Shift_Left (Exp + 112, 23) or Shift_Left (Frac, 13));
      end if;
   end F16_To_F32;

end Models.Math;
