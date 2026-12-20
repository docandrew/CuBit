-------------------------------------------------------------------------------
--  CuBit Models Library — SPARK-Proved Ada-Generic Quantization Kernels
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Portable pure-Ada 2022 quantization kernels supporting all 13 standard GGUF
--  formats (F32, F16, BF16, Q4_0, Q4_1, Q5_0, Q5_1, Q8_0, Q2_K, Q3_K, Q4_K,
--  Q5_K, Q6_K) for both single-token MatVec and batched-prefill MatMat, with
--  SPARK level-2 absence of run-time error (AoRTE) contracts.
-------------------------------------------------------------------------------
pragma Ada_2022;
with Models.GGUF;
with Models.Math;

package Models.Quant_Kernels with SPARK_Mode => On is

   Max_Cols         : constant := 65_536;
   Max_Rows         : constant := 262_144;
   Max_MatMat_Batch : constant := 32;

   subtype Batch_Count is Positive range 1 .. Max_MatMat_Batch;
   subtype Q8_I16      is Integer_16 range -127 .. 127;
   subtype Q8_Sum16    is Integer_32 range -2_032 .. 2_032;
   subtype Q8_Sum32    is Integer_32 range -4_064 .. 4_064;
   subtype Quant_Scale is Float range -1.0e10 .. 1.0e10;

   type Float_Array is array (Natural range <>) of Float;
   type Float_Array_Access is access Float_Array;

   type U16_Array is array (Natural range <>) of Unsigned_16;
   type U16_Array_Access is access U16_Array;

   type I16_Block is array (0 .. 31) of Q8_I16;
   type I16_256   is array (0 .. 255) of Q8_I16;
   type I32_16    is array (0 .. 15) of Q8_Sum16;
   type I32_8     is array (0 .. 7) of Q8_Sum32;

   --  32-element quantized activation block (for Q4_0, Q4_1, Q5_0, Q5_1, Q8_0).
   --  Q16 is 32-byte aligned at offset 0 for unsplit AVX2 vmovdqa / vpmaddwd.
   type Q8_Activation_Block is record
      Q16   : I16_Block   := [others => 0];
      Scale : Quant_Scale := 0.0;
      BSum  : Q8_Sum32    := 0;
   end record with Alignment => 32;

   type Q8_Act_Array is array (Natural range <>) of Q8_Activation_Block;
   type Q8_Act_Access is access Q8_Act_Array;

   --  256-element Q8_K super-block activation (for Q2_K, Q3_K, Q4_K, Q5_K, Q6_K).
   --  Q16 is 64-byte aligned at offset 0 for cache-line-aligned AVX2 loads.
   type Q8K_Activation_Block is record
      Q16    : I16_256     := [others => 0];
      BSum16 : I32_16      := [others => 0];
      BSum32 : I32_8       := [others => 0];
      Scale  : Quant_Scale := 0.0;
   end record with Alignment => 64;

   type Q8K_Act_Array is array (Natural range <>) of Q8K_Activation_Block;
   type Q8K_Act_Access is access Q8K_Act_Array;

   type Act_Kind is (Act_F32, Act_Q8_0, Act_Q8_K);

   --  Fast branchless F16 -> F32 table lookup (initialized via SPARK-proved
   --  Models.Math.F16_To_F32; zero branches in inner MatVec/Attention loops).
   subtype F16_Float is Float range -65504.0 .. 65504.0;
   type F16_Table is array (Unsigned_16) of F16_Float;

   function F16_To_F32 (Bits : Unsigned_16) return F16_Float
   with Inline_Always;

   function F32_To_F16 (X : Float) return Unsigned_16 is
     (Models.Math.F32_To_F16 (X))
   with Inline_Always;

   --  BF16 -> F32 conversion (saturates Inf/NaN exponent to finite bound).
   function BF16_To_F32 (Bits : Unsigned_16) return Float
   with
     Post => BF16_To_F32'Result in -1.0e10 .. 1.0e10,
     Inline_Always;

   --  Byte stride of one row of Cols elements in quantization Q.
   function Row_Byte_Stride
     (Q    : Models.GGUF.GGML_Quant_Type;
      Cols : Positive) return Natural
   with
     Pre  => Cols <= Max_Cols
             and then Cols mod Models.GGUF.Block_Elements_Of (Q) = 0,
     Post => Row_Byte_Stride'Result <= Max_Cols * 4,
     Inline;

   --  Returns which activation representation MatVec/MatMat uses for format Q.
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

   --  Quantize float activation vector X (X_Off .. X_Off + Cols - 1) into
   --  32-elem Q8_0 blocks starting at X_Q8 (Out_Off).
   procedure Quantize_Vector_Q8_0
     (X       : Float_Array;
      Cols    : Positive;
      X_Q8    : in out Q8_Act_Array;
      X_Off   : Natural := 0;
      Out_Off : Natural := 0)
   with
     Pre => Cols <= Max_Cols
            and then Cols mod 32 = 0
            and then X'First = 0 and then X'Last < Natural'Last
            and then X_Off <= X'Length
            and then Cols <= X'Length - X_Off
            and then X_Q8'First = 0 and then X_Q8'Last < Natural'Last
            and then Out_Off <= X_Q8'Length
            and then Cols / 32 <= X_Q8'Length - Out_Off;

   --  Quantize float activation vector X (X_Off .. X_Off + Cols - 1) into
   --  256-elem Q8_K super-blocks starting at X_Q8K (Out_Off).
   procedure Quantize_Vector_Q8_K
     (X       : Float_Array;
      Cols    : Positive;
      X_Q8K   : in out Q8K_Act_Array;
      X_Off   : Natural := 0;
      Out_Off : Natural := 0)
   with
     Pre => Cols <= Max_Cols
            and then Cols mod 256 = 0
            and then X'First = 0 and then X'Last < Natural'Last
            and then X_Off <= X'Length
            and then Cols <= X'Length - X_Off
            and then X_Q8K'First = 0 and then X_Q8K'Last < Natural'Last
            and then Out_Off <= X_Q8K'Length
            and then Cols / 256 <= X_Q8K'Length - Out_Off;

   --  Quantize B_Count float activation vectors (X (T * Cols ..)) into
   --  block-major Q8_0 blocks at X_Q8 (B * B_Count + T) for L1-contiguous MatMat.
   procedure Quantize_Batch_Q8_0
     (X       : Float_Array;
      Cols    : Positive;
      B_Count : Batch_Count;
      X_Q8    : in out Q8_Act_Array)
   with
     Pre => Cols <= Max_Cols
            and then Cols mod 32 = 0
            and then X'First = 0 and then X'Last < Natural'Last
            and then X'Length >= B_Count * Cols
            and then X_Q8'First = 0 and then X_Q8'Last < Natural'Last
            and then X_Q8'Length >= B_Count * (Cols / 32);

   --  Quantize B_Count float activation vectors (X (T * Cols ..)) into
   --  block-major Q8_K super-blocks at X_Q8K (B * B_Count + T) for L1-contiguous MatMat.
   procedure Quantize_Batch_Q8_K
     (X       : Float_Array;
      Cols    : Positive;
      B_Count : Batch_Count;
      X_Q8K   : in out Q8K_Act_Array)
   with
     Pre => Cols <= Max_Cols
            and then Cols mod 256 = 0
            and then X'First = 0 and then X'Last < Natural'Last
            and then X'Length >= B_Count * Cols
            and then X_Q8K'First = 0 and then X_Q8K'Last < Natural'Last
            and then X_Q8K'Length >= B_Count * (Cols / 256);

   --  Decode one row of Cols elements from any of the 13 GGUF formats into F32.
   procedure Read_Row
     (Data    : Byte_Array;
      Row_Off : Natural;
      Quant   : Models.GGUF.GGML_Quant_Type;
      Cols    : Positive;
      Out_Vec : in out Float_Array;
      Out_Off : Natural := 0)
   with
     Pre => Data'First = 0 and then Data'Last < Natural'Last
            and then Cols <= Max_Cols
            and then Cols mod Models.GGUF.Block_Elements_Of (Quant) = 0
            and then Row_Off <= Data'Length
            and then Row_Byte_Stride (Quant, Cols) <= Data'Length - Row_Off
            and then Out_Vec'First = 0 and then Out_Vec'Last < Natural'Last
            and then Out_Off <= Out_Vec'Length
            and then Cols <= Out_Vec'Length - Out_Off;

   --  Compute Y (Row_First .. Row_Last) := W (Row_First .. Row_Last, :) * X
   --  for any of the 13 GGUF formats.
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
      Y         : in out Float_Array)
   with
     Pre => Data'First = 0 and then Data'Last < Natural'Last
            and then Cols <= Max_Cols
            and then Cols mod Models.GGUF.Block_Elements_Of (Quant) = 0
            and then Stride = Row_Byte_Stride (Quant, Cols)
            and then Row_Last < Max_Rows
            and then Base_Off <= Data'Length
            and then Long_Long_Integer (Row_Last + 1) * Long_Long_Integer (Stride)
                       <= Long_Long_Integer (Data'Length - Base_Off)
            and then X_F32'First = 0 and then X_F32'Last < Natural'Last
            and then (if Activation_Kind_Of (Quant) = Act_F32 then X_F32'Length >= Cols)
            and then X_Q8'First = 0 and then X_Q8'Last < Natural'Last
            and then (if Activation_Kind_Of (Quant) = Act_Q8_0 then X_Q8'Length >= Cols / 32)
            and then X_Q8K'First = 0 and then X_Q8K'Last < Natural'Last
            and then (if Activation_Kind_Of (Quant) = Act_Q8_K then X_Q8K'Length >= Cols / 256)
            and then Y'First = 0 and then Y'Last < Natural'Last
            and then Y'Length > Row_Last;

   --  Batched prompt-prefill MatMat for B_Count tokens (1 .. Max_MatMat_Batch):
   --  Y (T * Y_Stride + R) := W (R, :) * X (T, :) for R in Row_First .. Row_Last
   --  and T in 0 .. B_Count - 1. Streams each weight block once from DRAM and
   --  unpacks it once across all B_Count tokens.
   procedure Compute_MatMat_Range
     (Data      : Byte_Array;
      Base_Off  : Natural;
      Quant     : Models.GGUF.GGML_Quant_Type;
      Stride    : Natural;
      Cols      : Positive;
      Row_First : Natural;
      Row_Last  : Natural;
      B_Count   : Batch_Count;
      X_F32     : Float_Array;
      X_Q8      : Q8_Act_Array;
      X_Q8K     : Q8K_Act_Array;
      Y_Stride  : Positive;
      Y         : in out Float_Array)
   with
     Pre => Data'First = 0 and then Data'Last < Natural'Last
            and then Cols <= Max_Cols
            and then Cols mod Models.GGUF.Block_Elements_Of (Quant) = 0
            and then Stride = Row_Byte_Stride (Quant, Cols)
            and then Row_Last < Max_Rows
            and then Y_Stride <= Max_Rows
            and then Row_Last < Y_Stride
            and then Base_Off <= Data'Length
            and then Long_Long_Integer (Row_Last + 1) * Long_Long_Integer (Stride)
                       <= Long_Long_Integer (Data'Length - Base_Off)
            and then X_F32'First = 0 and then X_F32'Last < Natural'Last
            and then (if Activation_Kind_Of (Quant) = Act_F32
                      then X_F32'Length >= B_Count * Cols)
            and then X_Q8'First = 0 and then X_Q8'Last < Natural'Last
            and then (if Activation_Kind_Of (Quant) = Act_Q8_0
                      then X_Q8'Length >= B_Count * (Cols / 32))
            and then X_Q8K'First = 0 and then X_Q8K'Last < Natural'Last
            and then (if Activation_Kind_Of (Quant) = Act_Q8_K
                      then X_Q8K'Length >= B_Count * (Cols / 256))
            and then Y'First = 0 and then Y'Last < Natural'Last
            and then Y'Length >= B_Count * Y_Stride;

end Models.Quant_Kernels;
