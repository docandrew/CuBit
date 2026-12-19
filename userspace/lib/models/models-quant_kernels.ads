-------------------------------------------------------------------------------
--  CuBit Models Prototype
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Ada-generic quantization kernels supporting all 13 standard GGUF formats
--  (F32, F16, BF16, Q4_0, Q4_1, Q5_0, Q5_1, Q8_0, Q2_K, Q3_K, Q4_K, Q5_K, Q6_K).
--
--  @description
--  Uses Ada generics (Generic_Scalar_Quant and Generic_Block_Quant) so every
--  quantization format only defines its block dot-product and block dequant
--  primitive; GNAT monomorphizes and inlines the row-loop and 2-row unrolled
--  MatVec dispatch with zero runtime abstraction overhead.
--
--  All 10 block-quantized formats dot-product directly against Q8_0 quantized
--  activations with pre-summed BSum_Lo / BSum_Hi (16-elem half-block sums),
--  keeping all inner loops integer-pure and AVX2 auto-vectorizable.
-------------------------------------------------------------------------------
pragma Ada_2022;
with Models.GGUF;

package Models.Quant_Kernels is

   type Float_Array is array (Natural range <>) of Float;
   type Float_Array_Access is access all Float_Array;

   type I8_Block  is array (0 .. 31) of Integer_8;
   type I16_Block is array (0 .. 31) of Integer_16;
   type I16_256   is array (0 .. 255) of Integer_16;
   type I32_16    is array (0 .. 15) of Integer_32;
   type I32_8     is array (0 .. 7) of Integer_32;

   --  32-element quantized activation block (for Q4_0, Q4_1, Q5_0, Q5_1, Q8_0)
   --  with pre-widened I16_Block so inner loops auto-vectorize to AVX2 vpmaddwd.
   type Q8_Activation_Block is record
      Q16     : I16_Block  := [others => 0];
      Q       : I8_Block   := [others => 0];
      Scale   : Float      := 0.0;
      BSum_Lo : Integer_32 := 0; --  sum (Q (0 .. 15))
      BSum_Hi : Integer_32 := 0; --  sum (Q (16 .. 31))
      BSum    : Integer_32 := 0; --  BSum_Lo + BSum_Hi
   end record with Alignment => 64;

   type Q8_Act_Array is array (Natural range <>) of Q8_Activation_Block;
   type Q8_Act_Access is access Q8_Act_Array;

   --  256-element Q8_K super-block activation (for Q2_K, Q3_K, Q4_K, Q5_K, Q6_K).
   --  Q16 is placed first at 64-byte alignment so SIMD loads never split cache
   --  lines. Shares a single Float scale across 256 elements, keeping all
   --  K-quant inner loops 100% integer (1 float multiply per super-block).
   type Q8K_Activation_Block is record
      Q16    : I16_256 := [others => 0];
      BSum16 : I32_16  := [others => 0];
      BSum32 : I32_8   := [others => 0];
      Scale  : Float   := 0.0;
   end record with Alignment => 64;

   type Q8K_Act_Array is array (Natural range <>) of Q8K_Activation_Block;
   type Q8K_Act_Access is access Q8K_Act_Array;

   type Act_Kind is (Act_F32, Act_Q8_0, Act_Q8_K);

   --  Fast F16 -> F32 table lookup (65,536-entry precomputed LUT).
   function F16_To_F32 (Bits : Unsigned_16) return Float with Inline;

   --  BF16 -> F32 exact conversion (bits << 16).
   function BF16_To_F32 (Bits : Unsigned_16) return Float with Inline;

   --  Byte stride of one row of Cols elements in quantization Q.
   function Row_Byte_Stride
     (Q    : Models.GGUF.GGML_Quant_Type;
      Cols : Positive) return Natural
   with Inline;

   --  Returns which activation representation MatVec uses for weight format Q.
   function Activation_Kind_Of (Q : Models.GGUF.GGML_Quant_Type) return Act_Kind is
     (case Q is
        when Models.GGUF.Quant_F32 | Models.GGUF.Quant_F16 | Models.GGUF.Quant_BF16 =>
           Act_F32,
        when Models.GGUF.Quant_Q4_0 | Models.GGUF.Quant_Q4_1
           | Models.GGUF.Quant_Q5_0 | Models.GGUF.Quant_Q5_1
           | Models.GGUF.Quant_Q8_0 =>
           Act_Q8_0,
        when Models.GGUF.Quant_Q2_K | Models.GGUF.Quant_Q3_K
           | Models.GGUF.Quant_Q4_K | Models.GGUF.Quant_Q5_K
           | Models.GGUF.Quant_Q6_K =>
           Act_Q8_K)
   with Inline;

   --  Quantize float activation vector X (0 .. Cols - 1) into 32-elem Q8_0 blocks.
   procedure Quantize_Vector_Q8_0
     (X    : Float_Array;
      Cols : Positive;
      X_Q8 : in out Q8_Act_Array);

   --  Quantize float activation vector X (0 .. Cols - 1) into 256-elem Q8_K super-blocks.
   procedure Quantize_Vector_Q8_K
     (X     : Float_Array;
      Cols  : Positive;
      X_Q8K : in out Q8K_Act_Array);

   --  Decode one row of Cols elements from any of the 13 GGUF formats into F32.
   procedure Read_Row
     (Data    : Byte_Array;
      Row_Off : Natural;
      Quant   : Models.GGUF.GGML_Quant_Type;
      Cols    : Positive;
      Out_Vec : out Float_Array);

   --  Compute Y (Row_First .. Row_Last) := W (Row_First .. Row_Last, :) * X
   --  for any of the 13 GGUF formats!
   procedure Compute_MatVec_Range
     (Data      : Byte_Array;
      Base_Off  : Natural;
      Quant     : Models.GGUF.GGML_Quant_Type;
      Stride    : Natural;
      Cols      : Positive;
      Row_First : Natural;
      Row_Last  : Natural;
      X_F32     : Float_Array;
      X_Q8      : Q8_Act_Array;
      X_Q8K     : Q8K_Act_Array;
      Y         : in out Float_Array);

end Models.Quant_Kernels;
