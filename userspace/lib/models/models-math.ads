-------------------------------------------------------------------------------
--  CuBit Models Library — Freestanding Pure-Ada IEEE-754 Math (SPARK AoRTE)
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Zero-dependency freestanding Float32 Sqrt, Exp, Fast_Exp, Ln, Pow_Pos,
--  Sin, Cos, and IEEE-754 F32 <-> F16 conversions with SPARK level-2 absence
--  of run-time error (AoRTE) proofs.
-------------------------------------------------------------------------------
pragma Ada_2022;

package Models.Math with Pure, SPARK_Mode => On is

   --  Finite bounded Float subtype for SPARK AoRTE contracts on hot math.
   subtype Safe_Float is Float range -1.0e18 .. 1.0e18;

   function Sqrt (X : Safe_Float) return Float
   with Inline;

   function Exp (X : Float) return Float
   with Inline;

   --  Branchless-friendly SIMD-vectorizable exp(x) for Softmax & SwiGLU.
   function Fast_Exp (X : Float) return Float
   with Inline_Always;

   --  Freestanding overflow-free tanh(x) in [-1.0, 1.0] for softcapping & GeGLU.
   function Fast_Tanh (X : Float) return Float
   with
     Post => Fast_Tanh'Result in -1.0 .. 1.0,
     Inline_Always;

   --  Freestanding tanh-approximated GELU(x) for Gemma 2 / Gemma 3 GeGLU FFN.
   function GELU_Tanh (X : Float) return Float
   with Inline_Always;

   function Ln (X : Safe_Float) return Float;

   function Pow_Pos (Base, Exponent : Safe_Float) return Float;

   function Sin (X : Safe_Float) return Float;

   function Cos (X : Safe_Float) return Float;

   --  Exact IEEE-754 binary32 <-> binary16 conversions (pure integer bit ops).
   function F32_To_F16 (X : Float) return Unsigned_16
   with Inline_Always;

   function F16_To_F32 (Bits : Unsigned_16) return Float
   with
     Post => F16_To_F32'Result in -65504.0 .. 65504.0,
     Inline_Always;

end Models.Math;
