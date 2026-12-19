-------------------------------------------------------------------------------
--  CuBit Models Library — Freestanding Pure-Ada IEEE-754 Math
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Zero-dependency freestanding Float32 Sqrt, Exp, Sin, Cos, and Pow_Pos
--  so CuBit's Ada neural engine compiles on bare-metal CuBit userspace
--  without libm or Ada.Numerics.Elementary_Functions.
-------------------------------------------------------------------------------
pragma Ada_2022;

package Models.Math with Pure is

   function Sqrt    (X : Float) return Float;
   function Exp     (X : Float) return Float;
   function Ln      (X : Float) return Float;
   function Pow_Pos (Base, Exponent : Float) return Float;
   function Sin     (X : Float) return Float;
   function Cos     (X : Float) return Float;

end Models.Math;
