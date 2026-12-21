-------------------------------------------------------------------------------
--  CuBit Models Library — SPARK-Proved Ada-Generic Quantization Kernels
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  High-throughput, portable Ada 2022 MatVec & batched-prefill MatMat kernels
--  for all 13 GGUF quantization formats with SPARK AoRTE proofs.
-------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Unchecked_Conversion;

package body Models.Quant_Kernels with SPARK_Mode => On is
   package G renames Models.GGUF;

   function Byte_To_I8 is new Ada.Unchecked_Conversion (Byte, Integer_8);

   --  Branchless 65,536-entry F16 -> F32 table populated via SPARK-proved
   --  Models.Math.F16_To_F32 at package elaboration (zero inner-loop branches).
   F16_LUT : F16_Table;

   --  Exact IEEE-754 power-of-2 bounds for fast, rounding-exact SPARK proofs.
   subtype Scalar_Weight_Float is Float range -2.0 ** 34 .. 2.0 ** 34;
   subtype Block_Dot_Float     is Float range -2.0 ** 80 .. 2.0 ** 80;
   subtype Acc_Float           is Float range -2.0 ** 100 .. 2.0 ** 100;

   subtype W16_Q8      is Integer_16 range -128 .. 127;
   subtype W16_Scaled  is Integer_16 range -4_096 .. 4_096;
   type I16_32_Q8      is array (0 .. 31) of W16_Q8;
   type I16_256_Scaled is array (0 .. 255) of W16_Scaled;
   subtype Dot32_I32   is Integer_32 range -525_000 .. 525_000;
   subtype Dot256_I32  is Integer_32 range -140_000_000 .. 140_000_000;
   subtype Min8_I32    is Integer_32 range -4_000_000 .. 4_000_000;
   type Batch_Floats   is array (0 .. Max_MatMat_Batch - 1) of Acc_Float;

   function Scaled_Dot_Term
     (D  : F16_Float;
      XS : Quant_Scale;
      A  : Dot256_I32) return Block_Dot_Float
   with
     Post => Scaled_Dot_Term'Result in Block_Dot_Float,
     Inline_Always
   is
      DX : constant Float range -1.0e15 .. 1.0e15 := D * XS;
      AF : constant Float range -1.5e8 .. 1.5e8   := Float (A);
   begin
      return DX * AF;
   end Scaled_Dot_Term;

   function Scaled_Dot_Min_Term
     (D    : F16_Float;
      DMin : F16_Float;
      XS   : Quant_Scale;
      A    : Dot256_I32;
      M    : Min8_I32) return Block_Dot_Float
   with
     Post => Scaled_Dot_Min_Term'Result in Block_Dot_Float,
     Inline_Always
   is
      A_F  : constant Float range -1.5e8 .. 1.5e8   := Float (A);
      M_F  : constant Float range -4.5e6 .. 4.5e6   := Float (M);
      P1   : constant Float range -1.0e13 .. 1.0e13 := D * A_F;
      P2   : constant Float range -1.0e12 .. 1.0e12 := DMin * M_F;
      Diff : constant Float range -1.1e13 .. 1.1e13 := P1 - P2;
   begin
      return XS * Diff;
   end Scaled_Dot_Min_Term;

   function Scaled_Dot_Add_Term
     (D  : F16_Float;
      M  : F16_Float;
      XS : Quant_Scale;
      A  : Dot256_I32;
      B  : Q8_Sum32) return Block_Dot_Float
   with
     Post => Scaled_Dot_Add_Term'Result in Block_Dot_Float,
     Inline_Always
   is
      A_F : constant Float range -1.5e8 .. 1.5e8   := Float (A);
      B_F : constant Float range -5.0e3 .. 5.0e3   := Float (B);
      P1  : constant Float range -1.0e13 .. 1.0e13 := D * A_F;
      P2  : constant Float range -1.0e10 .. 1.0e10 := M * B_F;
      Sum : constant Float range -1.1e13 .. 1.1e13 := P1 + P2;
   begin
      return XS * Sum;
   end Scaled_Dot_Add_Term;

   --  Bounded float accumulation: |Acc_Float| <= 2^100, |Block_Dot_Float| <= 2^80
   --  so S + Term <= 2^101 << Float'Last. The clamp at +/- 2^100 (1.26e30) never
   --  triggers on finite neural activations (bit-exact) while guaranteeing AoRTE
   --  across all 13 GGUF formats with zero quantified SMT invariants.
   function Add_Block_Dot
     (S    : Acc_Float;
      Term : Block_Dot_Float) return Acc_Float
   with
     Post => Add_Block_Dot'Result in Acc_Float,
     Inline_Always
   is
      R : constant Float := S + Term;
   begin
      return Float'Max (-2.0 ** 100, Float'Min (2.0 ** 100, R));
   end Add_Block_Dot;

   function Add_Scalar_Dot
     (S  : Acc_Float;
      W  : Scalar_Weight_Float;
      XV : Float) return Acc_Float
   with
     Pre  => XV in -1.0e10 .. 1.0e10,
     Post => Add_Scalar_Dot'Result in Acc_Float,
     Inline_Always
   is
      P : constant Float range -2.0 ** 70 .. 2.0 ** 70 := W * XV;
      R : constant Float := S + P;
   begin
      return Float'Max (-2.0 ** 100, Float'Min (2.0 ** 100, R));
   end Add_Scalar_Dot;

   procedure Init_F16_LUT is
   begin
      for Bits in Unsigned_16 loop
         F16_LUT (Bits) := Models.Math.F16_To_F32 (Bits);
      end loop;
   end Init_F16_LUT;

   function F16_To_F32 (Bits : Unsigned_16) return F16_Float is
     (F16_LUT (Bits));

   --  Safe bit-cast for raw F32/BF16 weight words: clamps exponents >= 2^32
   --  (or Inf/NaN) to 0.0 so SPARK Float arithmetic is guaranteed finite.
   function Bits_To_Safe_Float (Bits : Unsigned_32) return Float
   with
     Post => Bits_To_Safe_Float'Result in -1.0e10 .. 1.0e10,
     Inline_Always;

   function Bits_To_Safe_Float (Bits : Unsigned_32) return Float
   with SPARK_Mode => Off is
      function U32_To_Float is new Ada.Unchecked_Conversion (Unsigned_32, Float);
      Exp : constant Unsigned_32 := Shift_Right (Bits, 23) and 16#FF#;
   begin
      if Exp >= 159 then
         return 0.0;
      end if;
      return U32_To_Float (Bits);
   end Bits_To_Safe_Float;

   function BF16_To_F32 (Bits : Unsigned_16) return Float is
     (Bits_To_Safe_Float (Shift_Left (Unsigned_32 (Bits), 16)));

   function Read_U16_LE (Data : Byte_Array; Off : Byte_Offset) return Unsigned_16 is
     (Unsigned_16 (Data (Off))
      or Shift_Left (Unsigned_16 (Data (Off + 1)), 8))
   with
     Pre => Data'First = 0 and then Data'Last < Byte_Offset'Last
            and then Data'Last >= 1 and then Off <= Data'Last - 1,
     Inline_Always;

   function Read_U32_LE (Data : Byte_Array; Off : Byte_Offset) return Unsigned_32 is
     (Unsigned_32 (Data (Off))
      or Shift_Left (Unsigned_32 (Data (Off + 1)), 8)
      or Shift_Left (Unsigned_32 (Data (Off + 2)), 16)
      or Shift_Left (Unsigned_32 (Data (Off + 3)), 24))
   with
     Pre => Data'First = 0 and then Data'Last < Byte_Offset'Last
            and then Data'Last >= 3 and then Off <= Data'Last - 3,
     Inline_Always;

   function Read_F32_LE (Data : Byte_Array; Off : Byte_Offset) return Scalar_Weight_Float is
     (Bits_To_Safe_Float (Read_U32_LE (Data, Off)))
   with
     Pre  => Data'First = 0 and then Data'Last < Byte_Offset'Last
             and then Data'Last >= 3 and then Off <= Data'Last - 3,
     Inline_Always;

   function Row_Byte_Stride (Q : G.GGML_Quant_Type; Cols : Positive) return Row_Stride_Bytes is
     (Row_Stride_Bytes ((Cols / G.Block_Elements_Of (Q)) * G.Block_Bytes_Of (Q)));

   --  Clamp & round a float scaled to [-127, 127] into Q8_I16 without overflow.
   function Clamp_Q8 (V : Float) return Q8_I16
   with Inline_Always is
      C : constant Float := Float'Max (-127.0, Float'Min (127.0, V));
   begin
      return Q8_I16 (Integer_16 (C));
   end Clamp_Q8;

   procedure Quantize_Vector_Q8_0
     (X       : Float_Array;
      Cols    : Positive;
      X_Q8    : in out Q8_Act_Array;
      X_Off   : Natural := 0;
      Out_Off : Natural := 0)
   is
      N_Blocks : constant Natural := Cols / 32;
   begin
      for B in 0 .. N_Blocks - 1 loop
         declare
            Base  : constant Natural := X_Off + B * 32;
            Amax  : Float := 0.0;
            Scale : Quant_Scale;
            Inv_S : Float;
            Sum   : Integer_32 := 0;
         begin
            for J in 0 .. 31 loop
               pragma Loop_Invariant (Amax in 0.0 .. 1.0e10);
               declare
                  A : constant Float := Float'Min (1.0e10, abs X (Base + J));
               begin
                  if A > Amax then
                     Amax := A;
                  end if;
               end;
            end loop;

            Scale := Amax / 127.0;
            X_Q8 (Out_Off + B).Scale := Scale;
            if Scale > 1.0e-30 then
               Inv_S := 1.0 / Scale;
               for J in 0 .. 31 loop
                  pragma Loop_Invariant
                    (Sum >= -127 * Integer_32 (J)
                     and then Sum <= 127 * Integer_32 (J));
                  declare
                     XC : constant Float := Float'Max (-1.0e10, Float'Min (1.0e10, X (Base + J)));
                     V  : constant Q8_I16 :=
                       (if Inv_S <= 1.0e25 then Clamp_Q8 (XC * Inv_S) else 0);
                  begin
                     X_Q8 (Out_Off + B).Q16 (J) := V;
                     Sum := Sum + Integer_32 (V);
                  end;
               end loop;
               X_Q8 (Out_Off + B).BSum := Sum;
            else
               X_Q8 (Out_Off + B).Q16  := [others => 0];
               X_Q8 (Out_Off + B).BSum := 0;
            end if;
         end;
      end loop;
   end Quantize_Vector_Q8_0;

   procedure Quantize_Vector_Q8_K
     (X       : Float_Array;
      Cols    : Positive;
      X_Q8K   : in out Q8K_Act_Array;
      X_Off   : Natural := 0;
      Out_Off : Natural := 0)
   is
      N_Blocks : constant Natural := Cols / 256;
   begin
      for B in 0 .. N_Blocks - 1 loop
         declare
            Base  : constant Natural := X_Off + B * 256;
            Amax  : Float := 0.0;
            Scale : Quant_Scale;
            Inv_S : Float;
         begin
            for J in 0 .. 255 loop
               pragma Loop_Invariant (Amax in 0.0 .. 1.0e10);
               declare
                  A : constant Float := Float'Min (1.0e10, abs X (Base + J));
               begin
                  if A > Amax then
                     Amax := A;
                  end if;
               end;
            end loop;

            Scale := Amax / 127.0;
            X_Q8K (Out_Off + B).Scale := Scale;
            if Scale > 1.0e-30 then
               Inv_S := 1.0 / Scale;
               for G_Idx in 0 .. 7 loop
                  declare
                     S_Lo : Integer_32 := 0;
                     S_Hi : Integer_32 := 0;
                     G32  : constant Natural := G_Idx * 32;
                  begin
                     for J in 0 .. 15 loop
                        pragma Loop_Invariant
                          (S_Lo >= -127 * Integer_32 (J)
                           and then S_Lo <= 127 * Integer_32 (J));
                        declare
                           XC : constant Float :=
                             Float'Max (-1.0e10, Float'Min (1.0e10, X (Base + G32 + J)));
                           V  : constant Q8_I16 :=
                             (if Inv_S <= 1.0e25 then Clamp_Q8 (XC * Inv_S) else 0);
                        begin
                           X_Q8K (Out_Off + B).Q16 (G32 + J) := V;
                           S_Lo := S_Lo + Integer_32 (V);
                        end;
                     end loop;
                     for J in 16 .. 31 loop
                        pragma Loop_Invariant
                          (S_Hi >= -127 * Integer_32 (J - 16)
                           and then S_Hi <= 127 * Integer_32 (J - 16));
                        declare
                           XC : constant Float :=
                             Float'Max (-1.0e10, Float'Min (1.0e10, X (Base + G32 + J)));
                           V  : constant Q8_I16 :=
                             (if Inv_S <= 1.0e25 then Clamp_Q8 (XC * Inv_S) else 0);
                        begin
                           X_Q8K (Out_Off + B).Q16 (G32 + J) := V;
                           S_Hi := S_Hi + Integer_32 (V);
                        end;
                     end loop;
                     X_Q8K (Out_Off + B).BSum16 (G_Idx * 2)     := S_Lo;
                     X_Q8K (Out_Off + B).BSum16 (G_Idx * 2 + 1) := S_Hi;
                     X_Q8K (Out_Off + B).BSum32 (G_Idx)         := S_Lo + S_Hi;
                  end;
               end loop;
            else
               X_Q8K (Out_Off + B).Q16    := [others => 0];
               X_Q8K (Out_Off + B).BSum16 := [others => 0];
               X_Q8K (Out_Off + B).BSum32 := [others => 0];
            end if;
         end;
      end loop;
   end Quantize_Vector_Q8_K;

   procedure Quantize_Batch_Q8_0
     (X       : Float_Array;
      Cols    : Positive;
      B_Count : Batch_Count;
      X_Q8    : in out Q8_Act_Array)
   is
      N_Blocks : constant Natural := Cols / 32;
   begin
      for B in 0 .. N_Blocks - 1 loop
         declare
            Blk_Base : constant Natural := B * B_Count;
         begin
            for T in 0 .. B_Count - 1 loop
               declare
                  Base  : constant Natural := T * Cols + B * 32;
                  Amax  : Float := 0.0;
                  Scale : Quant_Scale;
                  Inv_S : Float;
                  Sum   : Integer_32 := 0;
               begin
                  for J in 0 .. 31 loop
                     pragma Loop_Invariant (Amax in 0.0 .. 1.0e10);
                     declare
                        A : constant Float := Float'Min (1.0e10, abs X (Base + J));
                     begin
                        if A > Amax then
                           Amax := A;
                        end if;
                     end;
                  end loop;
                  Scale := Amax / 127.0;
                  X_Q8 (Blk_Base + T).Scale := Scale;
                  if Scale > 1.0e-30 then
                     Inv_S := 1.0 / Scale;
                     for J in 0 .. 31 loop
                        pragma Loop_Invariant
                          (Sum >= -127 * Integer_32 (J) and then Sum <= 127 * Integer_32 (J));
                        declare
                           XC : constant Float := Float'Max (-1.0e10, Float'Min (1.0e10, X (Base + J)));
                           V  : constant Q8_I16 :=
                             (if Inv_S <= 1.0e25 then Clamp_Q8 (XC * Inv_S) else 0);
                        begin
                           X_Q8 (Blk_Base + T).Q16 (J) := V;
                           Sum := Sum + Integer_32 (V);
                        end;
                     end loop;
                     X_Q8 (Blk_Base + T).BSum := Sum;
                  else
                     X_Q8 (Blk_Base + T).Q16  := [others => 0];
                     X_Q8 (Blk_Base + T).BSum := 0;
                  end if;
               end;
            end loop;
         end;
      end loop;
   end Quantize_Batch_Q8_0;

   procedure Quantize_Batch_Q8_K
     (X       : Float_Array;
      Cols    : Positive;
      B_Count : Batch_Count;
      X_Q8K   : in out Q8K_Act_Array)
   is
      N_Blocks : constant Natural := Cols / 256;
   begin
      for B in 0 .. N_Blocks - 1 loop
         declare
            Blk_Base : constant Natural := B * B_Count;
         begin
            for T in 0 .. B_Count - 1 loop
               declare
                  Base  : constant Natural := T * Cols + B * 256;
                  Amax  : Float := 0.0;
                  Scale : Quant_Scale;
                  Inv_S : Float;
               begin
                  for J in 0 .. 255 loop
                     pragma Loop_Invariant (Amax in 0.0 .. 1.0e10);
                     declare
                        A : constant Float := Float'Min (1.0e10, abs X (Base + J));
                     begin
                        if A > Amax then
                           Amax := A;
                        end if;
                     end;
                  end loop;
                  Scale := Amax / 127.0;
                  X_Q8K (Blk_Base + T).Scale := Scale;
                  if Scale > 1.0e-30 then
                     Inv_S := 1.0 / Scale;
                     for G_Idx in 0 .. 7 loop
                        declare
                           S_Lo : Integer_32 := 0;
                           S_Hi : Integer_32 := 0;
                           G32  : constant Natural := G_Idx * 32;
                        begin
                           for J in 0 .. 15 loop
                              pragma Loop_Invariant
                                (S_Lo >= -127 * Integer_32 (J) and then S_Lo <= 127 * Integer_32 (J));
                              declare
                                 XC : constant Float :=
                                   Float'Max (-1.0e10, Float'Min (1.0e10, X (Base + G32 + J)));
                                 V  : constant Q8_I16 :=
                                   (if Inv_S <= 1.0e25 then Clamp_Q8 (XC * Inv_S) else 0);
                              begin
                                 X_Q8K (Blk_Base + T).Q16 (G32 + J) := V;
                                 S_Lo := S_Lo + Integer_32 (V);
                              end;
                           end loop;
                           for J in 16 .. 31 loop
                              pragma Loop_Invariant
                                (S_Hi >= -127 * Integer_32 (J - 16) and then S_Hi <= 127 * Integer_32 (J - 16));
                              declare
                                 XC : constant Float :=
                                   Float'Max (-1.0e10, Float'Min (1.0e10, X (Base + G32 + J)));
                                 V  : constant Q8_I16 :=
                                   (if Inv_S <= 1.0e25 then Clamp_Q8 (XC * Inv_S) else 0);
                              begin
                                 X_Q8K (Blk_Base + T).Q16 (G32 + J) := V;
                                 S_Hi := S_Hi + Integer_32 (V);
                              end;
                           end loop;
                           X_Q8K (Blk_Base + T).BSum16 (G_Idx * 2)     := S_Lo;
                           X_Q8K (Blk_Base + T).BSum16 (G_Idx * 2 + 1) := S_Hi;
                           X_Q8K (Blk_Base + T).BSum32 (G_Idx)         := S_Lo + S_Hi;
                        end;
                     end loop;
                  else
                     X_Q8K (Blk_Base + T).Q16    := [others => 0];
                     X_Q8K (Blk_Base + T).BSum16 := [others => 0];
                     X_Q8K (Blk_Base + T).BSum32 := [others => 0];
                  end if;
               end;
            end loop;
         end;
      end loop;
   end Quantize_Batch_Q8_K;

   ---------------------------------------------------------------------------
   --  ADA GENERIC #1: Element-wise scalar formats (F32, F16, BF16)
   ---------------------------------------------------------------------------
   generic
      Elem_Bytes : Positive;
      with function Load_Elem (Data : Byte_Array; Off : Byte_Offset) return Scalar_Weight_Float;
   package Generic_Scalar_Quant is
      procedure Read_Row
        (Data    : Byte_Array;
         Row_Off : Byte_Offset;
         Cols    : Positive;
         Out_Vec : in out Float_Array;
         Out_Off : Natural)
      with
        Pre => Data'First = 0 and then Data'Last < Byte_Offset'Last
               and then Elem_Bytes <= 4
               and then Cols <= Max_Cols
               and then Row_Off <= Data'Length
               and then Byte_Offset (Cols * Elem_Bytes) <= Data'Length - Row_Off
               and then Out_Vec'First = 0 and then Out_Vec'Last < Natural'Last
               and then Out_Off <= Out_Vec'Length
               and then Cols <= Out_Vec'Length - Out_Off,
        Inline;

      procedure MatVec_Range
        (Data      : Byte_Array;
         Base_Off  : Byte_Offset;
         Stride    : Row_Stride_Bytes;
         Cols      : Positive;
         Row_First : Natural;
         Row_Last  : Natural;
         X         : Float_Array;
         Y         : in out Float_Array)
      with
        Pre => Data'First = 0 and then Data'Last < Byte_Offset'Last
               and then Elem_Bytes <= 4
               and then Cols <= Max_Cols
               and then Stride = Byte_Offset (Cols * Elem_Bytes)
               and then Row_Last < Max_Rows
               and then Base_Off <= Data'Length
               and then Byte_Offset (Row_Last + 1) * Stride <= Data'Length - Base_Off
               and then X'First = 0 and then X'Last < Natural'Last and then X'Length >= Cols
               and then Y'First = 0 and then Y'Last < Natural'Last and then Y'Length > Row_Last;

      procedure MatMat_Range
        (Data      : Byte_Array;
         Base_Off  : Byte_Offset;
         Stride    : Row_Stride_Bytes;
         Cols      : Positive;
         Row_First : Natural;
         Row_Last  : Natural;
         B_Count   : Batch_Count;
         X         : Float_Array;
         Y_Stride  : Positive;
         Y         : in out Float_Array)
      with
        Pre => Data'First = 0 and then Data'Last < Byte_Offset'Last
               and then Elem_Bytes <= 4
               and then Cols <= Max_Cols
               and then Stride = Byte_Offset (Cols * Elem_Bytes)
               and then Row_Last < Max_Rows
               and then Y_Stride <= Max_Rows
               and then Row_Last < Y_Stride
               and then Base_Off <= Data'Length
               and then Byte_Offset (Row_Last + 1) * Stride <= Data'Length - Base_Off
               and then X'First = 0 and then X'Last < Natural'Last and then X'Length >= B_Count * Cols
               and then Y'First = 0 and then Y'Last < Natural'Last and then Y'Length >= B_Count * Y_Stride;
   end Generic_Scalar_Quant;

   package body Generic_Scalar_Quant is
      procedure Read_Row
        (Data    : Byte_Array;
         Row_Off : Byte_Offset;
         Cols    : Positive;
         Out_Vec : in out Float_Array;
         Out_Off : Natural)
      is
      begin
         for C in 0 .. Cols - 1 loop
            Out_Vec (Out_Off + C) := Load_Elem (Data, Row_Off + Byte_Offset (C * Elem_Bytes));
         end loop;
      end Read_Row;

      procedure MatVec_Range
        (Data      : Byte_Array;
         Base_Off  : Byte_Offset;
         Stride    : Row_Stride_Bytes;
         Cols      : Positive;
         Row_First : Natural;
         Row_Last  : Natural;
         X         : Float_Array;
         Y         : in out Float_Array)
      is
         R : Natural := Row_First;
      begin
         while R <= Row_Last and then Row_Last - R >= 1 loop
            pragma Loop_Invariant (R <= Row_Last);
            declare
               Off0 : constant Byte_Offset := Base_Off + Byte_Offset (R) * Stride;
               Off1 : constant Byte_Offset := Off0 + Stride;
               Sum0 : Acc_Float := 0.0;
               Sum1 : Acc_Float := 0.0;
            begin
               for C in 0 .. Cols - 1 loop
                  declare
                     XV : constant Float range -1.0e10 .. 1.0e10 :=
                       Float'Max (-1.0e10, Float'Min (1.0e10, X (C)));
                     W0 : constant Scalar_Weight_Float := Load_Elem (Data, Off0 + Byte_Offset (C * Elem_Bytes));
                     W1 : constant Scalar_Weight_Float := Load_Elem (Data, Off1 + Byte_Offset (C * Elem_Bytes));
                  begin
                     Sum0 := Add_Scalar_Dot (Sum0, W0, XV);
                     Sum1 := Add_Scalar_Dot (Sum1, W1, XV);
                  end;
               end loop;
               Y (R)     := Sum0;
               Y (R + 1) := Sum1;
            end;
            R := R + 2;
         end loop;

         if R <= Row_Last then
            declare
               Off0 : constant Byte_Offset := Base_Off + Byte_Offset (R) * Stride;
               Sum0 : Acc_Float := 0.0;
            begin
               for C in 0 .. Cols - 1 loop
                  declare
                     XV : constant Float range -1.0e10 .. 1.0e10 :=
                       Float'Max (-1.0e10, Float'Min (1.0e10, X (C)));
                     W0 : constant Scalar_Weight_Float := Load_Elem (Data, Off0 + Byte_Offset (C * Elem_Bytes));
                  begin
                     Sum0 := Add_Scalar_Dot (Sum0, W0, XV);
                  end;
               end loop;
               Y (R) := Sum0;
            end;
         end if;
      end MatVec_Range;

      procedure MatMat_Range
        (Data      : Byte_Array;
         Base_Off  : Byte_Offset;
         Stride    : Row_Stride_Bytes;
         Cols      : Positive;
         Row_First : Natural;
         Row_Last  : Natural;
         B_Count   : Batch_Count;
         X         : Float_Array;
         Y_Stride  : Positive;
         Y         : in out Float_Array)
      is
      begin
         for R in Row_First .. Row_Last loop
            declare
               Off0 : constant Byte_Offset := Base_Off + Byte_Offset (R) * Stride;
               Sums : Batch_Floats := [others => 0.0];
            begin
               for C in 0 .. Cols - 1 loop
                  declare
                     W : constant Scalar_Weight_Float := Load_Elem (Data, Off0 + Byte_Offset (C * Elem_Bytes));
                  begin
                     for T in 0 .. B_Count - 1 loop
                        declare
                           XV : constant Float range -1.0e10 .. 1.0e10 :=
                             Float'Max (-1.0e10, Float'Min (1.0e10, X (T * Cols + C)));
                        begin
                           Sums (T) := Add_Scalar_Dot (Sums (T), W, XV);
                        end;
                     end loop;
                  end;
               end loop;
               for T in 0 .. B_Count - 1 loop
                  pragma Assert ((T + 1) * Y_Stride <= B_Count * Y_Stride);
                  Y (T * Y_Stride + R) := Sums (T);
               end loop;
            end;
         end loop;
      end MatMat_Range;
   end Generic_Scalar_Quant;

   ---------------------------------------------------------------------------
   --  ADA GENERIC #2: 32-element Block Quants (Q4_0, Q4_1, Q5_0, Q5_1, Q8_0)
   ---------------------------------------------------------------------------
   generic
      Block_Bytes : Positive;
      with function Block_Dot_Q8
        (Data  : Byte_Array;
         B_Off : Byte_Offset;
         XQ    : Q8_Activation_Block) return Block_Dot_Float;
      with procedure Block_Dequant
        (Data    : Byte_Array;
         B_Off   : Byte_Offset;
         Out_Vec : in out Float_Array;
         Out_Off : Natural);
   package Generic_Block_Quant is
      procedure Read_Row
        (Data    : Byte_Array;
         Row_Off : Byte_Offset;
         Cols    : Positive;
         Out_Vec : in out Float_Array;
         Out_Off : Natural)
      with
        Pre => Data'First = 0 and then Data'Last < Byte_Offset'Last
               and then Block_Bytes <= 64
               and then Cols <= Max_Cols and then Cols mod 32 = 0
               and then Row_Off <= Data'Length
               and then Byte_Offset ((Cols / 32) * Block_Bytes) <= Data'Length - Row_Off
               and then Out_Vec'First = 0 and then Out_Vec'Last < Natural'Last
               and then Out_Off <= Out_Vec'Length
               and then Cols <= Out_Vec'Length - Out_Off;

      procedure MatVec_Range
        (Data      : Byte_Array;
         Base_Off  : Byte_Offset;
         Stride    : Row_Stride_Bytes;
         Cols      : Positive;
         Row_First : Natural;
         Row_Last  : Natural;
         XQ        : Q8_Act_Array;
         Y         : in out Float_Array)
      with
        Pre => Data'First = 0 and then Data'Last < Byte_Offset'Last
               and then Block_Bytes <= 64
               and then Cols <= Max_Cols and then Cols mod 32 = 0
               and then Stride = Byte_Offset ((Cols / 32) * Block_Bytes)
               and then Row_Last < Max_Rows
               and then Base_Off <= Data'Length
               and then Byte_Offset (Row_Last + 1) * Stride <= Data'Length - Base_Off
               and then XQ'First = 0 and then XQ'Last < Natural'Last and then XQ'Length >= Cols / 32
               and then Y'First = 0 and then Y'Last < Natural'Last and then Y'Length > Row_Last;

      procedure MatMat_Range
        (Data      : Byte_Array;
         Base_Off  : Byte_Offset;
         Stride    : Row_Stride_Bytes;
         Cols      : Positive;
         Row_First : Natural;
         Row_Last  : Natural;
         B_Count   : Batch_Count;
         XQ        : Q8_Act_Array;
         Y_Stride  : Positive;
         Y         : in out Float_Array)
      with
        Pre => Data'First = 0 and then Data'Last < Byte_Offset'Last
               and then Block_Bytes <= 64
               and then Cols <= Max_Cols and then Cols mod 32 = 0
               and then Stride = Byte_Offset ((Cols / 32) * Block_Bytes)
               and then Row_Last < Max_Rows
               and then Y_Stride <= Max_Rows
               and then Row_Last < Y_Stride
               and then Base_Off <= Data'Length
               and then Byte_Offset (Row_Last + 1) * Stride <= Data'Length - Base_Off
               and then XQ'First = 0 and then XQ'Last < Natural'Last and then XQ'Length >= B_Count * (Cols / 32)
               and then Y'First = 0 and then Y'Last < Natural'Last and then Y'Length >= B_Count * Y_Stride;
   end Generic_Block_Quant;

   package body Generic_Block_Quant is
      procedure Read_Row
        (Data    : Byte_Array;
         Row_Off : Byte_Offset;
         Cols    : Positive;
         Out_Vec : in out Float_Array;
         Out_Off : Natural)
      is
         N_Blocks : constant Natural := Cols / 32;
      begin
         for B in 0 .. N_Blocks - 1 loop
            Block_Dequant
              (Data, Row_Off + Byte_Offset (B * Block_Bytes), Out_Vec, Out_Off + B * 32);
         end loop;
      end Read_Row;

      procedure MatVec_Range
        (Data      : Byte_Array;
         Base_Off  : Byte_Offset;
         Stride    : Row_Stride_Bytes;
         Cols      : Positive;
         Row_First : Natural;
         Row_Last  : Natural;
         XQ        : Q8_Act_Array;
         Y         : in out Float_Array)
      is
         N_Blocks : constant Natural := Cols / 32;
         R        : Natural := Row_First;
      begin
         while R <= Row_Last and then Row_Last - R >= 3 loop
            pragma Loop_Invariant (R <= Row_Last);
            declare
               Off0 : constant Byte_Offset := Base_Off + Byte_Offset (R) * Stride;
               Off1 : constant Byte_Offset := Off0 + Stride;
               Off2 : constant Byte_Offset := Off1 + Stride;
               Off3 : constant Byte_Offset := Off2 + Stride;
               Sum0, Sum1, Sum2, Sum3 : Acc_Float := 0.0;
            begin
               for B in 0 .. N_Blocks - 1 loop
                  declare
                     B_Off : constant Byte_Offset := Byte_Offset (B * Block_Bytes);
                  begin
                     Sum0 := Add_Block_Dot (Sum0, Block_Dot_Q8 (Data, Off0 + B_Off, XQ (B)));
                     Sum1 := Add_Block_Dot (Sum1, Block_Dot_Q8 (Data, Off1 + B_Off, XQ (B)));
                     Sum2 := Add_Block_Dot (Sum2, Block_Dot_Q8 (Data, Off2 + B_Off, XQ (B)));
                     Sum3 := Add_Block_Dot (Sum3, Block_Dot_Q8 (Data, Off3 + B_Off, XQ (B)));
                  end;
               end loop;
               Y (R)     := Sum0;
               Y (R + 1) := Sum1;
               Y (R + 2) := Sum2;
               Y (R + 3) := Sum3;
            end;
            R := R + 4;
         end loop;

         while R <= Row_Last and then Row_Last - R >= 1 loop
            pragma Loop_Invariant (R <= Row_Last);
            declare
               Off0 : constant Byte_Offset := Base_Off + Byte_Offset (R) * Stride;
               Off1 : constant Byte_Offset := Off0 + Stride;
               Sum0 : Acc_Float := 0.0;
               Sum1 : Acc_Float := 0.0;
            begin
               for B in 0 .. N_Blocks - 1 loop
                  declare
                     B_Off : constant Byte_Offset := Byte_Offset (B * Block_Bytes);
                  begin
                     Sum0 := Add_Block_Dot (Sum0, Block_Dot_Q8 (Data, Off0 + B_Off, XQ (B)));
                     Sum1 := Add_Block_Dot (Sum1, Block_Dot_Q8 (Data, Off1 + B_Off, XQ (B)));
                  end;
               end loop;
               Y (R)     := Sum0;
               Y (R + 1) := Sum1;
            end;
            R := R + 2;
         end loop;

         if R <= Row_Last then
            declare
               Off0 : constant Byte_Offset := Base_Off + Byte_Offset (R) * Stride;
               Sum0 : Acc_Float := 0.0;
            begin
               for B in 0 .. N_Blocks - 1 loop
                  Sum0 := Add_Block_Dot (Sum0, Block_Dot_Q8 (Data, Off0 + Byte_Offset (B * Block_Bytes), XQ (B)));
               end loop;
               Y (R) := Sum0;
            end;
         end if;
      end MatVec_Range;

      procedure MatMat_Range
        (Data      : Byte_Array;
         Base_Off  : Byte_Offset;
         Stride    : Row_Stride_Bytes;
         Cols      : Positive;
         Row_First : Natural;
         Row_Last  : Natural;
         B_Count   : Batch_Count;
         XQ        : Q8_Act_Array;
         Y_Stride  : Positive;
         Y         : in out Float_Array)
      is
         N_Blocks : constant Natural := Cols / 32;
      begin
         for R in Row_First .. Row_Last loop
            declare
               Off0 : constant Byte_Offset := Base_Off + Byte_Offset (R) * Stride;
               Sums : Batch_Floats := [others => 0.0];
            begin
               for B in 0 .. N_Blocks - 1 loop
                  declare
                     B_Off    : constant Byte_Offset := Off0 + Byte_Offset (B * Block_Bytes);
                     Blk_Base : constant Natural := B * B_Count;
                  begin
                     for T in 0 .. B_Count - 1 loop
                        Sums (T) := Add_Block_Dot (Sums (T), Block_Dot_Q8 (Data, B_Off, XQ (Blk_Base + T)));
                     end loop;
                  end;
               end loop;
               for T in 0 .. B_Count - 1 loop
                  pragma Assert ((T + 1) * Y_Stride <= B_Count * Y_Stride);
                  Y (T * Y_Stride + R) := Sums (T);
               end loop;
            end;
         end loop;
      end MatMat_Range;
   end Generic_Block_Quant;

   ---------------------------------------------------------------------------
   --  ADA GENERIC #3: 256-element K-quant super-blocks (Q2_K..Q6_K)
   ---------------------------------------------------------------------------
   generic
      Block_Bytes : Positive;
      with function SuperBlock_Dot_Q8K
        (Data  : Byte_Array;
         B_Off : Byte_Offset;
         XQ    : Q8K_Activation_Block) return Block_Dot_Float;
      with procedure SuperBlock_Dequant
        (Data    : Byte_Array;
         B_Off   : Byte_Offset;
         Out_Vec : in out Float_Array;
         Out_Off : Natural);
   package Generic_SuperBlock_Quant is
      procedure Read_Row
        (Data    : Byte_Array;
         Row_Off : Byte_Offset;
         Cols    : Positive;
         Out_Vec : in out Float_Array;
         Out_Off : Natural)
      with
        Pre => Data'First = 0 and then Data'Last < Byte_Offset'Last
               and then Block_Bytes <= 256
               and then Cols <= Max_Cols and then Cols mod 256 = 0
               and then Row_Off <= Data'Length
               and then Byte_Offset ((Cols / 256) * Block_Bytes) <= Data'Length - Row_Off
               and then Out_Vec'First = 0 and then Out_Vec'Last < Natural'Last
               and then Out_Off <= Out_Vec'Length
               and then Cols <= Out_Vec'Length - Out_Off;

      procedure MatVec_Range
        (Data      : Byte_Array;
         Base_Off  : Byte_Offset;
         Stride    : Row_Stride_Bytes;
         Cols      : Positive;
         Row_First : Natural;
         Row_Last  : Natural;
         XQK       : Q8K_Act_Array;
         Y         : in out Float_Array)
      with
        Pre => Data'First = 0 and then Data'Last < Byte_Offset'Last
               and then Block_Bytes <= 256
               and then Cols <= Max_Cols and then Cols mod 256 = 0
               and then Stride = Byte_Offset ((Cols / 256) * Block_Bytes)
               and then Row_Last < Max_Rows
               and then Base_Off <= Data'Length
               and then Byte_Offset (Row_Last + 1) * Stride <= Data'Length - Base_Off
               and then XQK'First = 0 and then XQK'Last < Natural'Last and then XQK'Length >= Cols / 256
               and then Y'First = 0 and then Y'Last < Natural'Last and then Y'Length > Row_Last;

      procedure MatMat_Range
        (Data      : Byte_Array;
         Base_Off  : Byte_Offset;
         Stride    : Row_Stride_Bytes;
         Cols      : Positive;
         Row_First : Natural;
         Row_Last  : Natural;
         B_Count   : Batch_Count;
         XQK       : Q8K_Act_Array;
         Y_Stride  : Positive;
         Y         : in out Float_Array)
      with
        Pre => Data'First = 0 and then Data'Last < Byte_Offset'Last
               and then Block_Bytes <= 256
               and then Cols <= Max_Cols and then Cols mod 256 = 0
               and then Stride = Byte_Offset ((Cols / 256) * Block_Bytes)
               and then Row_Last < Max_Rows
               and then Y_Stride <= Max_Rows
               and then Row_Last < Y_Stride
               and then Base_Off <= Data'Length
               and then Byte_Offset (Row_Last + 1) * Stride <= Data'Length - Base_Off
               and then XQK'First = 0 and then XQK'Last < Natural'Last and then XQK'Length >= B_Count * (Cols / 256)
               and then Y'First = 0 and then Y'Last < Natural'Last and then Y'Length >= B_Count * Y_Stride;
   end Generic_SuperBlock_Quant;

   package body Generic_SuperBlock_Quant is
      procedure Read_Row
        (Data    : Byte_Array;
         Row_Off : Byte_Offset;
         Cols    : Positive;
         Out_Vec : in out Float_Array;
         Out_Off : Natural)
      is
         N_Blocks : constant Natural := Cols / 256;
      begin
         for B in 0 .. N_Blocks - 1 loop
            SuperBlock_Dequant
              (Data, Row_Off + Byte_Offset (B * Block_Bytes), Out_Vec, Out_Off + B * 256);
         end loop;
      end Read_Row;

      procedure MatVec_Range
        (Data      : Byte_Array;
         Base_Off  : Byte_Offset;
         Stride    : Row_Stride_Bytes;
         Cols      : Positive;
         Row_First : Natural;
         Row_Last  : Natural;
         XQK       : Q8K_Act_Array;
         Y         : in out Float_Array)
      is
         N_Blocks : constant Natural := Cols / 256;
         R        : Natural := Row_First;
      begin
         --  2-row unrolled MatVec: shares XQK(B) in L1/registers across 2 rows
         --  without spilling SIMD registers on 16-register ISAs (x86-64 AVX2).
         while R <= Row_Last and then Row_Last - R >= 1 loop
            pragma Loop_Invariant (R <= Row_Last);
            declare
               Off0 : constant Byte_Offset := Base_Off + Byte_Offset (R) * Stride;
               Off1 : constant Byte_Offset := Off0 + Stride;
               Sum0 : Acc_Float := 0.0;
               Sum1 : Acc_Float := 0.0;
            begin
               for B in 0 .. N_Blocks - 1 loop
                  declare
                     B_Off : constant Byte_Offset := Byte_Offset (B * Block_Bytes);
                  begin
                     Sum0 := Add_Block_Dot (Sum0, SuperBlock_Dot_Q8K (Data, Off0 + B_Off, XQK (B)));
                     Sum1 := Add_Block_Dot (Sum1, SuperBlock_Dot_Q8K (Data, Off1 + B_Off, XQK (B)));
                  end;
               end loop;
               Y (R)     := Sum0;
               Y (R + 1) := Sum1;
            end;
            R := R + 2;
         end loop;

         if R <= Row_Last then
            declare
               Off0 : constant Byte_Offset := Base_Off + Byte_Offset (R) * Stride;
               Sum0 : Acc_Float := 0.0;
            begin
               for B in 0 .. N_Blocks - 1 loop
                  Sum0 := Add_Block_Dot (Sum0, SuperBlock_Dot_Q8K (Data, Off0 + Byte_Offset (B * Block_Bytes), XQK (B)));
               end loop;
               Y (R) := Sum0;
            end;
         end if;
      end MatVec_Range;

      procedure MatMat_Range
        (Data      : Byte_Array;
         Base_Off  : Byte_Offset;
         Stride    : Row_Stride_Bytes;
         Cols      : Positive;
         Row_First : Natural;
         Row_Last  : Natural;
         B_Count   : Batch_Count;
         XQK       : Q8K_Act_Array;
         Y_Stride  : Positive;
         Y         : in out Float_Array)
      is
         N_Blocks : constant Natural := Cols / 256;
      begin
         for R in Row_First .. Row_Last loop
            declare
               Off0 : constant Byte_Offset := Base_Off + Byte_Offset (R) * Stride;
               Sums : Batch_Floats := [others => 0.0];
            begin
               for B in 0 .. N_Blocks - 1 loop
                  declare
                     B_Off    : constant Byte_Offset := Off0 + Byte_Offset (B * Block_Bytes);
                     Blk_Base : constant Natural := B * B_Count;
                  begin
                     for T in 0 .. B_Count - 1 loop
                        Sums (T) := Add_Block_Dot (Sums (T), SuperBlock_Dot_Q8K (Data, B_Off, XQK (Blk_Base + T)));
                     end loop;
                  end;
               end loop;
               for T in 0 .. B_Count - 1 loop
                  pragma Assert ((T + 1) * Y_Stride <= B_Count * Y_Stride);
                  Y (T * Y_Stride + R) := Sums (T);
               end loop;
            end;
         end loop;
      end MatMat_Range;
   end Generic_SuperBlock_Quant;

   ---------------------------------------------------------------------------
   --  Scalar Instantiations: F32, F16, BF16
   ---------------------------------------------------------------------------
   function Load_F16 (Data : Byte_Array; Off : Byte_Offset) return Scalar_Weight_Float is
     (F16_To_F32 (Read_U16_LE (Data, Off)))
   with
     Pre => Data'First = 0 and then Data'Last < Byte_Offset'Last
            and then Data'Last >= 1 and then Off <= Data'Last - 1,
     Inline_Always;

   function Load_BF16 (Data : Byte_Array; Off : Byte_Offset) return Scalar_Weight_Float is
     (BF16_To_F32 (Read_U16_LE (Data, Off)))
   with
     Pre => Data'First = 0 and then Data'Last < Byte_Offset'Last
            and then Data'Last >= 1 and then Off <= Data'Last - 1,
     Inline_Always;

   package K_F32  is new Generic_Scalar_Quant (4, Read_F32_LE);
   package K_F16  is new Generic_Scalar_Quant (2, Load_F16);
   package K_BF16 is new Generic_Scalar_Quant (2, Load_BF16);

   ---------------------------------------------------------------------------
   --  Legacy 32-element Block Quants: Q4_0, Q4_1, Q5_0, Q5_1, Q8_0
   --  ALL upgraded to Q16 (I16 * I16 -> vpmaddwd) + hoisted BSum!
   ---------------------------------------------------------------------------

   --  Q4_0 (32 elems, 18 B): d:f16 (0..1), qs[16] (2..17)
   function Dot_Q4_0 (Data : Byte_Array; B_Off : Byte_Offset; XQ : Q8_Activation_Block) return Block_Dot_Float
   with
     Pre => Data'First = 0 and then Data'Last < Byte_Offset'Last
            and then Data'Last >= 17 and then B_Off <= Data'Last - 17,
     Inline_Always
   is
      D   : constant F16_Float := F16_To_F32 (Read_U16_LE (Data, B_Off));
      XS  : constant Quant_Scale := XQ.Scale;
      Acc : Integer_32 := 0;
   begin
      for J in 0 .. 15 loop
         pragma Loop_Invariant
           (Acc >= -3_810 * Integer_32 (J) and then Acc <= 3_810 * Integer_32 (J));
         declare
            P  : constant Byte := Data (B_Off + 2 + Byte_Offset (J));
            Lo : constant Integer_16 := Integer_16 (P and 16#0F#);
            Hi : constant Integer_16 := Integer_16 (Shift_Right (P, 4));
         begin
            Acc := Acc + Integer_32 (Lo * XQ.Q16 (J))
                       + Integer_32 (Hi * XQ.Q16 (16 + J));
         end;
      end loop;
      return Scaled_Dot_Term (D, XS, Acc - 8 * XQ.BSum);
   end Dot_Q4_0;

   procedure Dequant_Q4_0 (Data : Byte_Array; B_Off : Byte_Offset; Out_Vec : in out Float_Array; Out_Off : Natural)
   with
     Pre => Data'First = 0 and then Data'Last < Byte_Offset'Last
            and then Data'Last >= 17 and then B_Off <= Data'Last - 17
            and then Out_Vec'First = 0 and then Out_Vec'Last < Natural'Last
            and then Out_Vec'Last >= 31 and then Out_Off <= Out_Vec'Last - 31,
     Inline
   is
      D : constant F16_Float := F16_To_F32 (Read_U16_LE (Data, B_Off));
   begin
      for J in 0 .. 15 loop
         declare
            P : constant Byte := Data (B_Off + 2 + Byte_Offset (J));
         begin
            Out_Vec (Out_Off + J)      := D * Float (Integer (P and 16#0F#) - 8);
            Out_Vec (Out_Off + 16 + J) := D * Float (Integer (Shift_Right (P, 4)) - 8);
         end;
      end loop;
   end Dequant_Q4_0;

   --  Q4_1 (32 elems, 20 B): d:f16 (0..1), m:f16 (2..3), qs[16] (4..19)
   function Dot_Q4_1 (Data : Byte_Array; B_Off : Byte_Offset; XQ : Q8_Activation_Block) return Block_Dot_Float
   with
     Pre => Data'First = 0 and then Data'Last < Byte_Offset'Last
            and then Data'Last >= 19 and then B_Off <= Data'Last - 19,
     Inline_Always
   is
      D   : constant F16_Float := F16_To_F32 (Read_U16_LE (Data, B_Off));
      M   : constant F16_Float := F16_To_F32 (Read_U16_LE (Data, B_Off + 2));
      XS  : constant Quant_Scale := XQ.Scale;
      Acc : Integer_32 := 0;
   begin
      for J in 0 .. 15 loop
         pragma Loop_Invariant
           (Acc >= -3_810 * Integer_32 (J) and then Acc <= 3_810 * Integer_32 (J));
         declare
            P  : constant Byte := Data (B_Off + 4 + Byte_Offset (J));
            Lo : constant Integer_16 := Integer_16 (P and 16#0F#);
            Hi : constant Integer_16 := Integer_16 (Shift_Right (P, 4));
         begin
            Acc := Acc + Integer_32 (Lo * XQ.Q16 (J))
                       + Integer_32 (Hi * XQ.Q16 (16 + J));
         end;
      end loop;
      return Scaled_Dot_Add_Term (D, M, XS, Acc, XQ.BSum);
   end Dot_Q4_1;

   procedure Dequant_Q4_1 (Data : Byte_Array; B_Off : Byte_Offset; Out_Vec : in out Float_Array; Out_Off : Natural)
   with
     Pre => Data'First = 0 and then Data'Last < Byte_Offset'Last
            and then Data'Last >= 19 and then B_Off <= Data'Last - 19
            and then Out_Vec'First = 0 and then Out_Vec'Last < Natural'Last
            and then Out_Vec'Last >= 31 and then Out_Off <= Out_Vec'Last - 31,
     Inline
   is
      D : constant F16_Float := F16_To_F32 (Read_U16_LE (Data, B_Off));
      M : constant F16_Float := F16_To_F32 (Read_U16_LE (Data, B_Off + 2));
   begin
      for J in 0 .. 15 loop
         declare
            P : constant Byte := Data (B_Off + 4 + Byte_Offset (J));
         begin
            Out_Vec (Out_Off + J)      := D * Float (P and 16#0F#) + M;
            Out_Vec (Out_Off + 16 + J) := D * Float (Shift_Right (P, 4)) + M;
         end;
      end loop;
   end Dequant_Q4_1;

   --  Q5_0 (32 elems, 22 B): d:f16 (0..1), qh:u32 (2..5), qs[16] (6..21)
   function Dot_Q5_0 (Data : Byte_Array; B_Off : Byte_Offset; XQ : Q8_Activation_Block) return Block_Dot_Float
   with
     Pre => Data'First = 0 and then Data'Last < Byte_Offset'Last
            and then Data'Last >= 21 and then B_Off <= Data'Last - 21,
     Inline_Always
   is
      D   : constant F16_Float := F16_To_F32 (Read_U16_LE (Data, B_Off));
      QH  : constant Unsigned_32 := Read_U32_LE (Data, B_Off + 2);
      XS  : constant Quant_Scale := XQ.Scale;
      Acc : Integer_32 := 0;
   begin
      for J in 0 .. 15 loop
         pragma Loop_Invariant
           (Acc >= -7_874 * Integer_32 (J) and then Acc <= 7_874 * Integer_32 (J));
         declare
            P    : constant Byte := Data (B_Off + 6 + Byte_Offset (J));
            XH_0 : constant Unsigned_32 := Shift_Left (Shift_Right (QH, J) and 1, 4);
            XH_1 : constant Unsigned_32 := Shift_Right (QH, J + 12) and 16#10#;
            Lo   : constant Integer_16 := Integer_16 (Unsigned_32 (P and 16#0F#) or XH_0);
            Hi   : constant Integer_16 := Integer_16 (Unsigned_32 (Shift_Right (P, 4)) or XH_1);
         begin
            Acc := Acc + Integer_32 (Lo * XQ.Q16 (J))
                       + Integer_32 (Hi * XQ.Q16 (16 + J));
         end;
      end loop;
      return Scaled_Dot_Term (D, XS, Acc - 16 * XQ.BSum);
   end Dot_Q5_0;

   procedure Dequant_Q5_0 (Data : Byte_Array; B_Off : Byte_Offset; Out_Vec : in out Float_Array; Out_Off : Natural)
   with
     Pre => Data'First = 0 and then Data'Last < Byte_Offset'Last
            and then Data'Last >= 21 and then B_Off <= Data'Last - 21
            and then Out_Vec'First = 0 and then Out_Vec'Last < Natural'Last
            and then Out_Vec'Last >= 31 and then Out_Off <= Out_Vec'Last - 31,
     Inline
   is
      D  : constant F16_Float := F16_To_F32 (Read_U16_LE (Data, B_Off));
      QH : constant Unsigned_32 := Read_U32_LE (Data, B_Off + 2);
   begin
      for J in 0 .. 15 loop
         declare
            P    : constant Byte := Data (B_Off + 6 + Byte_Offset (J));
            XH_0 : constant Unsigned_32 := Shift_Left (Shift_Right (QH, J) and 1, 4);
            XH_1 : constant Unsigned_32 := Shift_Right (QH, J + 12) and 16#10#;
         begin
            Out_Vec (Out_Off + J)      := D * Float (Integer (Unsigned_32 (P and 16#0F#) or XH_0) - 16);
            Out_Vec (Out_Off + 16 + J) := D * Float (Integer (Unsigned_32 (Shift_Right (P, 4)) or XH_1) - 16);
         end;
      end loop;
   end Dequant_Q5_0;

   --  Q5_1 (32 elems, 24 B): d:f16 (0..1), m:f16 (2..3), qh:u32 (4..7), qs[16] (8..23)
   function Dot_Q5_1 (Data : Byte_Array; B_Off : Byte_Offset; XQ : Q8_Activation_Block) return Block_Dot_Float
   with
     Pre => Data'First = 0 and then Data'Last < Byte_Offset'Last
            and then Data'Last >= 23 and then B_Off <= Data'Last - 23,
     Inline_Always
   is
      D   : constant F16_Float := F16_To_F32 (Read_U16_LE (Data, B_Off));
      M   : constant F16_Float := F16_To_F32 (Read_U16_LE (Data, B_Off + 2));
      QH  : constant Unsigned_32 := Read_U32_LE (Data, B_Off + 4);
      XS  : constant Quant_Scale := XQ.Scale;
      Acc : Integer_32 := 0;
   begin
      for J in 0 .. 15 loop
         pragma Loop_Invariant
           (Acc >= -7_874 * Integer_32 (J) and then Acc <= 7_874 * Integer_32 (J));
         declare
            P    : constant Byte := Data (B_Off + 8 + Byte_Offset (J));
            XH_0 : constant Unsigned_32 := Shift_Left (Shift_Right (QH, J) and 1, 4);
            XH_1 : constant Unsigned_32 := Shift_Right (QH, J + 12) and 16#10#;
            Lo   : constant Integer_16 := Integer_16 (Unsigned_32 (P and 16#0F#) or XH_0);
            Hi   : constant Integer_16 := Integer_16 (Unsigned_32 (Shift_Right (P, 4)) or XH_1);
         begin
            Acc := Acc + Integer_32 (Lo * XQ.Q16 (J))
                       + Integer_32 (Hi * XQ.Q16 (16 + J));
         end;
      end loop;
      return Scaled_Dot_Add_Term (D, M, XS, Acc, XQ.BSum);
   end Dot_Q5_1;

   procedure Dequant_Q5_1 (Data : Byte_Array; B_Off : Byte_Offset; Out_Vec : in out Float_Array; Out_Off : Natural)
   with
     Pre => Data'First = 0 and then Data'Last < Byte_Offset'Last
            and then Data'Last >= 23 and then B_Off <= Data'Last - 23
            and then Out_Vec'First = 0 and then Out_Vec'Last < Natural'Last
            and then Out_Vec'Last >= 31 and then Out_Off <= Out_Vec'Last - 31,
     Inline
   is
      D  : constant F16_Float := F16_To_F32 (Read_U16_LE (Data, B_Off));
      M  : constant F16_Float := F16_To_F32 (Read_U16_LE (Data, B_Off + 2));
      QH : constant Unsigned_32 := Read_U32_LE (Data, B_Off + 4);
   begin
      for J in 0 .. 15 loop
         declare
            P    : constant Byte := Data (B_Off + 8 + Byte_Offset (J));
            XH_0 : constant Unsigned_32 := Shift_Left (Shift_Right (QH, J) and 1, 4);
            XH_1 : constant Unsigned_32 := Shift_Right (QH, J + 12) and 16#10#;
         begin
            Out_Vec (Out_Off + J)      := D * Float (Unsigned_32 (P and 16#0F#) or XH_0) + M;
            Out_Vec (Out_Off + 16 + J) := D * Float (Unsigned_32 (Shift_Right (P, 4)) or XH_1) + M;
         end;
      end loop;
   end Dequant_Q5_1;

   --  Q8_0 (32 elems, 34 B): d:f16 (0..1), qs[32]:i8 (2..33)
   function Dot_Q8_0 (Data : Byte_Array; B_Off : Byte_Offset; XQ : Q8_Activation_Block) return Block_Dot_Float
   with
     Pre => Data'First = 0 and then Data'Last < Byte_Offset'Last
            and then Data'Last >= 33 and then B_Off <= Data'Last - 33,
     Inline_Always
   is
      D   : constant F16_Float := F16_To_F32 (Read_U16_LE (Data, B_Off));
      XS  : constant Quant_Scale := XQ.Scale;
      Acc : Integer_32 := 0;
   begin
      for J in 0 .. 31 loop
         pragma Loop_Invariant
           (Acc >= -16_256 * Integer_32 (J) and then Acc <= 16_256 * Integer_32 (J));
         Acc := Acc + Integer_32 (Integer_16 (Byte_To_I8 (Data (B_Off + 2 + Byte_Offset (J))))
                                  * XQ.Q16 (J));
      end loop;
      return Scaled_Dot_Term (D, XS, Acc);
   end Dot_Q8_0;

   procedure Dequant_Q8_0 (Data : Byte_Array; B_Off : Byte_Offset; Out_Vec : in out Float_Array; Out_Off : Natural)
   with
     Pre => Data'First = 0 and then Data'Last < Byte_Offset'Last
            and then Data'Last >= 33 and then B_Off <= Data'Last - 33
            and then Out_Vec'First = 0 and then Out_Vec'Last < Natural'Last
            and then Out_Vec'Last >= 31 and then Out_Off <= Out_Vec'Last - 31,
     Inline
   is
      D : constant F16_Float := F16_To_F32 (Read_U16_LE (Data, B_Off));
   begin
      for J in 0 .. 31 loop
         Out_Vec (Out_Off + J) := D * Float (Byte_To_I8 (Data (B_Off + 2 + Byte_Offset (J))));
      end loop;
   end Dequant_Q8_0;

   ---------------------------------------------------------------------------
   --  256-element K-Quants: Q2_K, Q3_K, Q4_K, Q5_K, Q6_K
   ---------------------------------------------------------------------------

   --  Shared scale/min unpacker for Q4_K and Q5_K Dequant (j in 0 .. 7).
   procedure Get_Scale_Min_K4
     (J     : Natural;
      Data  : Byte_Array;
      S_Off : Byte_Offset;
      Sc    : out Unsigned_8;
      Mn    : out Unsigned_8)
   with
     Pre  => J <= 7 and then Data'First = 0 and then Data'Last < Byte_Offset'Last
             and then Data'Last >= 11 and then S_Off <= Data'Last - 11,
     Post => Sc <= 63 and then Mn <= 63,
     Inline
   is
   begin
      if J < 4 then
         Sc := Data (S_Off + Byte_Offset (J)) and 63;
         Mn := Data (S_Off + Byte_Offset (J) + 4) and 63;
      else
         Sc := (Data (S_Off + Byte_Offset (J) + 4) and 16#0F#)
               or Shift_Left (Shift_Right (Data (S_Off + Byte_Offset (J - 4)), 6), 4);
         Mn := Shift_Right (Data (S_Off + Byte_Offset (J) + 4), 4)
               or Shift_Left (Shift_Right (Data (S_Off + Byte_Offset (J)), 6), 4);
      end if;
   end Get_Scale_Min_K4;

   --  Q2_K (256 elems, 84 B): scales[16] (0..15), qs[64] (16..79), d:f16 (80..81), dmin:f16 (82..83)
   function Dot_Q2_K (Data : Byte_Array; B_Off : Byte_Offset; XQ : Q8K_Activation_Block) return Block_Dot_Float
   with
     Pre => Data'First = 0 and then Data'Last < Byte_Offset'Last
            and then Data'Last >= 83 and then B_Off <= Data'Last - 83,
     Inline_Always
   is
      D       : constant F16_Float := F16_To_F32 (Read_U16_LE (Data, B_Off + 80));
      DMin    : constant F16_Float := F16_To_F32 (Read_U16_LE (Data, B_Off + 82));
      Sum_I   : Integer_32 := 0;
      Sum_Min : Integer_32 := 0;
      Is_I    : Natural := 0;
      X_Off   : Natural := 0;
   begin
      for Half in 0 .. 1 loop
         pragma Loop_Invariant
           (Is_I = Half * 8 and then X_Off = Half * 128
            and then Sum_I in -2_000_000 * Integer_32 (Half) .. 2_000_000 * Integer_32 (Half)
            and then Sum_Min in -500_000 * Integer_32 (Half) .. 500_000 * Integer_32 (Half));
         declare
            Q_Base : constant Byte_Offset := B_Off + 16 + Byte_Offset (Half * 32);
         begin
            for G_Shift in 0 .. 3 loop
               pragma Loop_Invariant
                 (Is_I = Half * 8 + G_Shift * 2
                  and then X_Off = Half * 128 + G_Shift * 32
                  and then Sum_I in -2_000_000 * Integer_32 (Half) - 500_000 * Integer_32 (G_Shift)
                                 ..  2_000_000 * Integer_32 (Half) + 500_000 * Integer_32 (G_Shift)
                  and then Sum_Min in -500_000 * Integer_32 (Half) - 100_000 * Integer_32 (G_Shift)
                                   ..  500_000 * Integer_32 (Half) + 100_000 * Integer_32 (G_Shift));
               declare
                  Sh  : constant Natural := G_Shift * 2;
                  Sc0 : constant Byte := Data (B_Off + Byte_Offset (Is_I));
                  Sc1 : constant Byte := Data (B_Off + Byte_Offset (Is_I) + 1);
                  W0S : constant Integer_16 := Integer_16 (Sc0 and 16#0F#);
                  W1S : constant Integer_16 := Integer_16 (Sc1 and 16#0F#);
                  Acc : Integer_32 := 0;
               begin
                  for L in 0 .. 15 loop
                     pragma Loop_Invariant
                       (Acc in -12_000 * Integer_32 (L) .. 12_000 * Integer_32 (L));
                     declare
                        Q0 : constant Integer_16 :=
                          Integer_16 (Shift_Right (Data (Q_Base + Byte_Offset (L)), Sh) and 3) * W0S;
                        Q1 : constant Integer_16 :=
                          Integer_16 (Shift_Right (Data (Q_Base + 16 + Byte_Offset (L)), Sh) and 3) * W1S;
                     begin
                        Acc := Acc + Integer_32 (Q0 * XQ.Q16 (X_Off + L))
                                   + Integer_32 (Q1 * XQ.Q16 (X_Off + 16 + L));
                     end;
                  end loop;
                  Sum_I   := Sum_I + Acc;
                  Sum_Min := Sum_Min + Integer_32 (Shift_Right (Sc0, 4)) * XQ.BSum16 (Is_I)
                                     + Integer_32 (Shift_Right (Sc1, 4)) * XQ.BSum16 (Is_I + 1);
                  Is_I  := Is_I + 2;
                  X_Off := X_Off + 32;
               end;
            end loop;
         end;
      end loop;
      return Scaled_Dot_Min_Term (D, DMin, XQ.Scale, Sum_I, Sum_Min);
   end Dot_Q2_K;

   procedure Dequant_Q2_K (Data : Byte_Array; B_Off : Byte_Offset; Out_Vec : in out Float_Array; Out_Off : Natural)
   with
     Pre => Data'First = 0 and then Data'Last < Byte_Offset'Last
            and then Data'Last >= 83 and then B_Off <= Data'Last - 83
            and then Out_Vec'First = 0 and then Out_Vec'Last < Natural'Last
            and then Out_Vec'Last >= 255 and then Out_Off <= Out_Vec'Last - 255,
     Inline
   is
      D    : constant F16_Float := F16_To_F32 (Read_U16_LE (Data, B_Off + 80));
      DMin : constant F16_Float := F16_To_F32 (Read_U16_LE (Data, B_Off + 82));
      Is_I : Natural := 0;
      Y_I  : Natural := Out_Off;
   begin
      for Half in 0 .. 1 loop
         pragma Loop_Invariant (Is_I = Half * 8 and then Y_I = Out_Off + Half * 128);
         declare
            Q_Base : constant Byte_Offset := B_Off + 16 + Byte_Offset (Half * 32);
         begin
            for G_Shift in 0 .. 3 loop
               pragma Loop_Invariant
                 (Is_I = Half * 8 + G_Shift * 2
                  and then Y_I = Out_Off + Half * 128 + G_Shift * 32);
               declare
                  Sh  : constant Natural := G_Shift * 2;
                  Sc0 : constant Byte := Data (B_Off + Byte_Offset (Is_I));
                  Sc1 : constant Byte := Data (B_Off + Byte_Offset (Is_I) + 1);
                  DL0 : constant Float range -1.0e7 .. 1.0e7 := D * Float (Sc0 and 16#0F#);
                  ML0 : constant Float range -1.0e7 .. 1.0e7 := DMin * Float (Shift_Right (Sc0, 4));
                  DL1 : constant Float range -1.0e7 .. 1.0e7 := D * Float (Sc1 and 16#0F#);
                  ML1 : constant Float range -1.0e7 .. 1.0e7 := DMin * Float (Shift_Right (Sc1, 4));
               begin
                  for L in 0 .. 15 loop
                     Out_Vec (Y_I + L) :=
                       DL0 * Float (Shift_Right (Data (Q_Base + Byte_Offset (L)), Sh) and 3) - ML0;
                     Out_Vec (Y_I + 16 + L) :=
                       DL1 * Float (Shift_Right (Data (Q_Base + 16 + Byte_Offset (L)), Sh) and 3) - ML1;
                  end loop;
                  Is_I := Is_I + 2;
                  Y_I  := Y_I + 32;
               end;
            end loop;
         end;
      end loop;
   end Dequant_Q2_K;

   --  Q3_K (256 elems, 110 B): hmask[32] (0..31), qs[64] (32..95), scales[12] (96..107), d:f16 (108..109)
   subtype Q3_Scale_Val is Integer_16 range -32 .. 31;
   type Scale16_Array is array (0 .. 15) of Q3_Scale_Val;

   function Unpack_Q3_K_Scales (Data : Byte_Array; S_Off : Byte_Offset) return Scale16_Array
   with
     Pre => Data'First = 0 and then Data'Last < Byte_Offset'Last
            and then Data'Last >= 11 and then S_Off <= Data'Last - 11,
     Inline
   is
      KMask1 : constant Unsigned_32 := 16#0303_0303#;
      KMask2 : constant Unsigned_32 := 16#0F0F_0F0F#;
      A0     : constant Unsigned_32 := Read_U32_LE (Data, S_Off);
      A1     : constant Unsigned_32 := Read_U32_LE (Data, S_Off + 4);
      Tmp    : constant Unsigned_32 := Read_U32_LE (Data, S_Off + 8);
      U0     : constant Unsigned_32 := (A0 and KMask2) or Shift_Left (Tmp and KMask1, 4);
      U1     : constant Unsigned_32 := (A1 and KMask2) or Shift_Left (Shift_Right (Tmp, 2) and KMask1, 4);
      U2     : constant Unsigned_32 := (Shift_Right (A0, 4) and KMask2) or Shift_Left (Shift_Right (Tmp, 4) and KMask1, 4);
      U3     : constant Unsigned_32 := (Shift_Right (A1, 4) and KMask2) or Shift_Left (Shift_Right (Tmp, 6) and KMask1, 4);
      Res    : Scale16_Array := [others => 0];
   begin
      for B in 0 .. 3 loop
         declare
            Sh : constant Natural := B * 8;
         begin
            Res (B)      := Q3_Scale_Val (Integer_16 (Shift_Right (U0, Sh) and 16#3F#) - 32);
            Res (4 + B)  := Q3_Scale_Val (Integer_16 (Shift_Right (U1, Sh) and 16#3F#) - 32);
            Res (8 + B)  := Q3_Scale_Val (Integer_16 (Shift_Right (U2, Sh) and 16#3F#) - 32);
            Res (12 + B) := Q3_Scale_Val (Integer_16 (Shift_Right (U3, Sh) and 16#3F#) - 32);
         end;
      end loop;
      return Res;
   end Unpack_Q3_K_Scales;

   function Dot_Q3_K (Data : Byte_Array; B_Off : Byte_Offset; XQ : Q8K_Activation_Block) return Block_Dot_Float
   with
     Pre => Data'First = 0 and then Data'Last < Byte_Offset'Last
            and then Data'Last >= 109 and then B_Off <= Data'Last - 109,
     Inline_Always
   is
      D     : constant F16_Float := F16_To_F32 (Read_U16_LE (Data, B_Off + 108));
      Sc    : constant Scale16_Array := Unpack_Q3_K_Scales (Data, B_Off + 96);
      Sum_I : Integer_32 := 0;
      Is_I  : Natural := 0;
      M_Bit : Byte := 1;
      X_Off : Natural := 0;
   begin
      for Half in 0 .. 1 loop
         pragma Loop_Invariant
           (Is_I = Half * 8 and then X_Off = Half * 128
            and then Sum_I in -3_000_000 * Integer_32 (Half) .. 3_000_000 * Integer_32 (Half));
         declare
            Q_Base : constant Byte_Offset := B_Off + 32 + Byte_Offset (Half * 32);
         begin
            for G_Shift in 0 .. 3 loop
               pragma Loop_Invariant
                 (Is_I = Half * 8 + G_Shift * 2
                  and then X_Off = Half * 128 + G_Shift * 32
                  and then Sum_I in -3_000_000 * Integer_32 (Half) - 700_000 * Integer_32 (G_Shift)
                                 ..  3_000_000 * Integer_32 (Half) + 700_000 * Integer_32 (G_Shift));
               declare
                  Sh  : constant Natural := G_Shift * 2;
                  S0  : constant Integer_16 := Sc (Is_I);
                  S1  : constant Integer_16 := Sc (Is_I + 1);
                  Acc : Integer_32 := 0;
               begin
                  for L in 0 .. 15 loop
                     pragma Loop_Invariant
                       (Acc in -35_000 * Integer_32 (L) .. 35_000 * Integer_32 (L));
                     declare
                        Q0 : constant Integer_16 :=
                          (Integer_16 (Shift_Right (Data (Q_Base + Byte_Offset (L)), Sh) and 3)
                           - (if (Data (B_Off + Byte_Offset (L)) and M_Bit) = 0 then 4 else 0)) * S0;
                        Q1 : constant Integer_16 :=
                          (Integer_16 (Shift_Right (Data (Q_Base + 16 + Byte_Offset (L)), Sh) and 3)
                           - (if (Data (B_Off + 16 + Byte_Offset (L)) and M_Bit) = 0 then 4 else 0)) * S1;
                     begin
                        Acc := Acc + Integer_32 (Q0 * XQ.Q16 (X_Off + L))
                                   + Integer_32 (Q1 * XQ.Q16 (X_Off + 16 + L));
                     end;
                  end loop;
                  Sum_I := Sum_I + Acc;
                  M_Bit := Shift_Left (M_Bit, 1);
                  Is_I  := Is_I + 2;
                  X_Off := X_Off + 32;
               end;
            end loop;
         end;
      end loop;
      return Scaled_Dot_Term (D, XQ.Scale, Sum_I);
   end Dot_Q3_K;

   procedure Dequant_Q3_K (Data : Byte_Array; B_Off : Byte_Offset; Out_Vec : in out Float_Array; Out_Off : Natural)
   with
     Pre => Data'First = 0 and then Data'Last < Byte_Offset'Last
            and then Data'Last >= 109 and then B_Off <= Data'Last - 109
            and then Out_Vec'First = 0 and then Out_Vec'Last < Natural'Last
            and then Out_Vec'Last >= 255 and then Out_Off <= Out_Vec'Last - 255,
     Inline
   is
      D     : constant F16_Float := F16_To_F32 (Read_U16_LE (Data, B_Off + 108));
      Sc    : constant Scale16_Array := Unpack_Q3_K_Scales (Data, B_Off + 96);
      Is_I  : Natural := 0;
      M_Bit : Byte := 1;
      Y_I   : Natural := Out_Off;
   begin
      for Half in 0 .. 1 loop
         pragma Loop_Invariant (Is_I = Half * 8 and then Y_I = Out_Off + Half * 128);
         declare
            Q_Base : constant Byte_Offset := B_Off + 32 + Byte_Offset (Half * 32);
         begin
            for G_Shift in 0 .. 3 loop
               pragma Loop_Invariant
                 (Is_I = Half * 8 + G_Shift * 2
                  and then Y_I = Out_Off + Half * 128 + G_Shift * 32);
               declare
                  Sh  : constant Natural := G_Shift * 2;
                  DL0 : constant Float range -1.0e7 .. 1.0e7 := D * Float (Sc (Is_I));
                  DL1 : constant Float range -1.0e7 .. 1.0e7 := D * Float (Sc (Is_I + 1));
               begin
                  for L in 0 .. 15 loop
                     declare
                        Q0 : constant Integer :=
                          Integer (Shift_Right (Data (Q_Base + Byte_Offset (L)), Sh) and 3)
                          - (if (Data (B_Off + Byte_Offset (L)) and M_Bit) = 0 then 4 else 0);
                        Q1 : constant Integer :=
                          Integer (Shift_Right (Data (Q_Base + 16 + Byte_Offset (L)), Sh) and 3)
                          - (if (Data (B_Off + 16 + Byte_Offset (L)) and M_Bit) = 0 then 4 else 0);
                     begin
                        Out_Vec (Y_I + L)      := DL0 * Float (Q0);
                        Out_Vec (Y_I + 16 + L) := DL1 * Float (Q1);
                     end;
                  end loop;
                  M_Bit := Shift_Left (M_Bit, 1);
                  Is_I  := Is_I + 2;
                  Y_I   := Y_I + 32;
               end;
            end loop;
         end;
      end loop;
   end Dequant_Q3_K;

   --  Q4_K (256 elems, 144 B): d:f16 (0..1), dmin:f16 (2..3), scales[12] (4..15), qs[128] (16..143)
   --  Pre-scaled I16 (sc * q in 0..945) keeps ONE single Sum_I vector across
   --  all 256 elements (1 horizontal reduction instead of 8 per super-block!).
   function Dot_Q4_K (Data : Byte_Array; B_Off : Byte_Offset; XQ : Q8K_Activation_Block) return Block_Dot_Float
   with
     Pre => Data'First = 0 and then Data'Last < Byte_Offset'Last
            and then Data'Last >= 143 and then B_Off <= Data'Last - 143,
     Inline_Always
   is
      D    : constant F16_Float := F16_To_F32 (Read_U16_LE (Data, B_Off));
      DMin : constant F16_Float := F16_To_F32 (Read_U16_LE (Data, B_Off + 2));
      S0   : constant Byte := Data (B_Off + 4);
      S1   : constant Byte := Data (B_Off + 5);
      S2   : constant Byte := Data (B_Off + 6);
      S3   : constant Byte := Data (B_Off + 7);
      S4   : constant Byte := Data (B_Off + 8);
      S5   : constant Byte := Data (B_Off + 9);
      S6   : constant Byte := Data (B_Off + 10);
      S7   : constant Byte := Data (B_Off + 11);
      S8   : constant Byte := Data (B_Off + 12);
      S9   : constant Byte := Data (B_Off + 13);
      S10  : constant Byte := Data (B_Off + 14);
      S11  : constant Byte := Data (B_Off + 15);
      subtype K6_Val is Integer_16 range 0 .. 63;
      Sc   : constant array (0 .. 7) of K6_Val :=
        [0 => K6_Val (S0 and 63),
         1 => K6_Val (S1 and 63),
         2 => K6_Val (S2 and 63),
         3 => K6_Val (S3 and 63),
         4 => K6_Val ((S8  and 16#0F#) or Shift_Left (Shift_Right (S0, 6), 4)),
         5 => K6_Val ((S9  and 16#0F#) or Shift_Left (Shift_Right (S1, 6), 4)),
         6 => K6_Val ((S10 and 16#0F#) or Shift_Left (Shift_Right (S2, 6), 4)),
         7 => K6_Val ((S11 and 16#0F#) or Shift_Left (Shift_Right (S3, 6), 4))];
      Mn   : constant array (0 .. 7) of K6_Val :=
        [0 => K6_Val (S4 and 63),
         1 => K6_Val (S5 and 63),
         2 => K6_Val (S6 and 63),
         3 => K6_Val (S7 and 63),
         4 => K6_Val (Shift_Right (S8,  4) or Shift_Left (Shift_Right (S4, 6), 4)),
         5 => K6_Val (Shift_Right (S9,  4) or Shift_Left (Shift_Right (S5, 6), 4)),
         6 => K6_Val (Shift_Right (S10, 4) or Shift_Left (Shift_Right (S6, 6), 4)),
         7 => K6_Val (Shift_Right (S11, 4) or Shift_Left (Shift_Right (S7, 6), 4))];
      Sum_I   : Integer_32 := 0;
      Sum_Min : Integer_32 := 0;
   begin
      for G_Idx in 0 .. 3 loop
         pragma Loop_Invariant
           (Sum_I in -8_500_000 * Integer_32 (G_Idx) .. 8_500_000 * Integer_32 (G_Idx)
            and then Sum_Min in -600_000 * Integer_32 (G_Idx) .. 600_000 * Integer_32 (G_Idx));
         declare
            Is0    : constant Natural := G_Idx * 2;
            Is1    : constant Natural := Is0 + 1;
            Q_Base : constant Byte_Offset := B_Off + 16 + Byte_Offset (G_Idx * 32);
            X_Base : constant Natural := G_Idx * 64;
            Acc0   : Integer_32 := 0;
            Acc1   : Integer_32 := 0;
         begin
            for L in 0 .. 31 loop
               declare
                  P : constant Byte := Data (Q_Base + Byte_Offset (L));
               begin
                  Acc0 := Acc0 + Integer_32 (Integer_16 (P and 16#0F#) * XQ.Q16 (X_Base + L));
                  Acc1 := Acc1 + Integer_32 (Integer_16 (Shift_Right (P, 4)) * XQ.Q16 (X_Base + 32 + L));
               end;
               pragma Loop_Invariant
                 (Acc0 in -2_000 * Integer_32 (L + 1) .. 2_000 * Integer_32 (L + 1)
                  and then Acc1 in -2_000 * Integer_32 (L + 1) .. 2_000 * Integer_32 (L + 1));
            end loop;
            Sum_I   := Sum_I   + Integer_32 (Sc (Is0)) * Acc0
                               + Integer_32 (Sc (Is1)) * Acc1;
            Sum_Min := Sum_Min + Integer_32 (Mn (Is0)) * XQ.BSum32 (Is0)
                               + Integer_32 (Mn (Is1)) * XQ.BSum32 (Is1);
         end;
      end loop;
      return Scaled_Dot_Min_Term (D, DMin, XQ.Scale, Sum_I, Sum_Min);
   end Dot_Q4_K;

   procedure Dequant_Q4_K (Data : Byte_Array; B_Off : Byte_Offset; Out_Vec : in out Float_Array; Out_Off : Natural)
   with
     Pre => Data'First = 0 and then Data'Last < Byte_Offset'Last
            and then Data'Last >= 143 and then B_Off <= Data'Last - 143
            and then Out_Vec'First = 0 and then Out_Vec'Last < Natural'Last
            and then Out_Vec'Last >= 255 and then Out_Off <= Out_Vec'Last - 255,
     Inline
   is
      D    : constant F16_Float := F16_To_F32 (Read_U16_LE (Data, B_Off));
      DMin : constant F16_Float := F16_To_F32 (Read_U16_LE (Data, B_Off + 2));
   begin
      for G_Idx in 0 .. 3 loop
         declare
            Is0    : constant Natural := G_Idx * 2;
            Q_Base : constant Byte_Offset := B_Off + 16 + Byte_Offset (G_Idx * 32);
            Y_Base : constant Natural := Out_Off + G_Idx * 64;
            Sc0, Mn0, Sc1, Mn1 : Byte;
            D0, M0, D1, M1 : Float range -1.0e7 .. 1.0e7;
         begin
            Get_Scale_Min_K4 (Is0, Data, B_Off + 4, Sc0, Mn0);
            Get_Scale_Min_K4 (Is0 + 1, Data, B_Off + 4, Sc1, Mn1);
            D0 := D * Float (Sc0);     M0 := DMin * Float (Mn0);
            D1 := D * Float (Sc1);     M1 := DMin * Float (Mn1);
            for L in 0 .. 31 loop
               declare
                  P : constant Byte := Data (Q_Base + Byte_Offset (L));
               begin
                  Out_Vec (Y_Base + L)      := D0 * Float (P and 16#0F#) - M0;
                  Out_Vec (Y_Base + 32 + L) := D1 * Float (Shift_Right (P, 4)) - M1;
               end;
            end loop;
         end;
      end loop;
   end Dequant_Q4_K;

   --  Q5_K (256 elems, 176 B): d:f16 (0..1), dmin:f16 (2..3), scales[12] (4..15), qh[32] (16..47), qs[128] (48..175)
   function Dot_Q5_K (Data : Byte_Array; B_Off : Byte_Offset; XQ : Q8K_Activation_Block) return Block_Dot_Float
   with
     Pre => Data'First = 0 and then Data'Last < Byte_Offset'Last
            and then Data'Last >= 175 and then B_Off <= Data'Last - 175,
     Inline_Always
   is
      D    : constant F16_Float := F16_To_F32 (Read_U16_LE (Data, B_Off));
      DMin : constant F16_Float := F16_To_F32 (Read_U16_LE (Data, B_Off + 2));
      S0   : constant Byte := Data (B_Off + 4);
      S1   : constant Byte := Data (B_Off + 5);
      S2   : constant Byte := Data (B_Off + 6);
      S3   : constant Byte := Data (B_Off + 7);
      S4   : constant Byte := Data (B_Off + 8);
      S5   : constant Byte := Data (B_Off + 9);
      S6   : constant Byte := Data (B_Off + 10);
      S7   : constant Byte := Data (B_Off + 11);
      S8   : constant Byte := Data (B_Off + 12);
      S9   : constant Byte := Data (B_Off + 13);
      S10  : constant Byte := Data (B_Off + 14);
      S11  : constant Byte := Data (B_Off + 15);
      subtype K6_Val is Integer_16 range 0 .. 63;
      Sc   : constant array (0 .. 7) of K6_Val :=
        [0 => K6_Val (S0 and 63),
         1 => K6_Val (S1 and 63),
         2 => K6_Val (S2 and 63),
         3 => K6_Val (S3 and 63),
         4 => K6_Val ((S8  and 16#0F#) or Shift_Left (Shift_Right (S0, 6), 4)),
         5 => K6_Val ((S9  and 16#0F#) or Shift_Left (Shift_Right (S1, 6), 4)),
         6 => K6_Val ((S10 and 16#0F#) or Shift_Left (Shift_Right (S2, 6), 4)),
         7 => K6_Val ((S11 and 16#0F#) or Shift_Left (Shift_Right (S3, 6), 4))];
      Mn   : constant array (0 .. 7) of K6_Val :=
        [0 => K6_Val (S4 and 63),
         1 => K6_Val (S5 and 63),
         2 => K6_Val (S6 and 63),
         3 => K6_Val (S7 and 63),
         4 => K6_Val (Shift_Right (S8,  4) or Shift_Left (Shift_Right (S4, 6), 4)),
         5 => K6_Val (Shift_Right (S9,  4) or Shift_Left (Shift_Right (S5, 6), 4)),
         6 => K6_Val (Shift_Right (S10, 4) or Shift_Left (Shift_Right (S6, 6), 4)),
         7 => K6_Val (Shift_Right (S11, 4) or Shift_Left (Shift_Right (S7, 6), 4))];
      Sum_I   : Integer_32 := 0;
      Sum_Min : Integer_32 := 0;
   begin
      for G_Idx in 0 .. 3 loop
         pragma Loop_Invariant
           (Sum_I in -17_000_000 * Integer_32 (G_Idx) .. 17_000_000 * Integer_32 (G_Idx)
            and then Sum_Min in -600_000 * Integer_32 (G_Idx) .. 600_000 * Integer_32 (G_Idx));
         declare
            Is0    : constant Natural := G_Idx * 2;
            Is1    : constant Natural := Is0 + 1;
            Q_Base : constant Byte_Offset := B_Off + 48 + Byte_Offset (G_Idx * 32);
            X_Base : constant Natural := G_Idx * 64;
            U1     : constant Byte := Shift_Left (1, G_Idx * 2);
            U2     : constant Byte := Shift_Left (1, G_Idx * 2 + 1);
            Acc0   : Integer_32 := 0;
            Acc1   : Integer_32 := 0;
         begin
            for L in 0 .. 31 loop
               pragma Loop_Invariant
                 (Acc0 in -4_000 * Integer_32 (L) .. 4_000 * Integer_32 (L)
                  and then Acc1 in -4_000 * Integer_32 (L) .. 4_000 * Integer_32 (L));
               declare
                  P  : constant Byte := Data (Q_Base + Byte_Offset (L));
                  HM : constant Byte := Data (B_Off + 16 + Byte_Offset (L));
                  Q0 : constant Integer_16 :=
                    Integer_16 (P and 16#0F#) + (if (HM and U1) /= 0 then 16 else 0);
                  Q1 : constant Integer_16 :=
                    Integer_16 (Shift_Right (P, 4)) + (if (HM and U2) /= 0 then 16 else 0);
               begin
                  Acc0 := Acc0 + Integer_32 (Q0 * XQ.Q16 (X_Base + L));
                  Acc1 := Acc1 + Integer_32 (Q1 * XQ.Q16 (X_Base + 32 + L));
               end;
            end loop;
            pragma Assert
              (Acc0 in -128_000 .. 128_000 and then Acc1 in -128_000 .. 128_000);
            Sum_I   := Sum_I   + Integer_32 (Sc (Is0)) * Acc0
                               + Integer_32 (Sc (Is1)) * Acc1;
            Sum_Min := Sum_Min + Integer_32 (Mn (Is0)) * XQ.BSum32 (Is0)
                               + Integer_32 (Mn (Is1)) * XQ.BSum32 (Is1);
         end;
      end loop;
      return Scaled_Dot_Min_Term (D, DMin, XQ.Scale, Sum_I, Sum_Min);
   end Dot_Q5_K;

   procedure Dequant_Q5_K (Data : Byte_Array; B_Off : Byte_Offset; Out_Vec : in out Float_Array; Out_Off : Natural)
   with
     Pre => Data'First = 0 and then Data'Last < Byte_Offset'Last
            and then Data'Last >= 175 and then B_Off <= Data'Last - 175
            and then Out_Vec'First = 0 and then Out_Vec'Last < Natural'Last
            and then Out_Vec'Last >= 255 and then Out_Off <= Out_Vec'Last - 255,
     Inline
   is
      D    : constant F16_Float := F16_To_F32 (Read_U16_LE (Data, B_Off));
      DMin : constant F16_Float := F16_To_F32 (Read_U16_LE (Data, B_Off + 2));
   begin
      for G_Idx in 0 .. 3 loop
         declare
            Is0    : constant Natural := G_Idx * 2;
            Q_Base : constant Byte_Offset := B_Off + 48 + Byte_Offset (G_Idx * 32);
            Y_Base : constant Natural := Out_Off + G_Idx * 64;
            U1     : constant Byte := Shift_Left (1, G_Idx * 2);
            U2     : constant Byte := Shift_Left (1, G_Idx * 2 + 1);
            Sc0, Mn0, Sc1, Mn1 : Byte;
            D0, M0, D1, M1 : Float range -1.0e7 .. 1.0e7;
         begin
            Get_Scale_Min_K4 (Is0, Data, B_Off + 4, Sc0, Mn0);
            Get_Scale_Min_K4 (Is0 + 1, Data, B_Off + 4, Sc1, Mn1);
            D0 := D * Float (Sc0);     M0 := DMin * Float (Mn0);
            D1 := D * Float (Sc1);     M1 := DMin * Float (Mn1);
            for L in 0 .. 31 loop
               declare
                  P  : constant Byte := Data (Q_Base + Byte_Offset (L));
                  HM : constant Byte := Data (B_Off + 16 + Byte_Offset (L));
                  Q0 : constant Integer :=
                    Integer (P and 16#0F#) + (if (HM and U1) /= 0 then 16 else 0);
                  Q1 : constant Integer :=
                    Integer (Shift_Right (P, 4)) + (if (HM and U2) /= 0 then 16 else 0);
               begin
                  Out_Vec (Y_Base + L)      := D0 * Float (Q0) - M0;
                  Out_Vec (Y_Base + 32 + L) := D1 * Float (Q1) - M1;
               end;
            end loop;
         end;
      end loop;
   end Dequant_Q5_K;

   --  Q6_K (256 elems, 210 B): ql[128] (0..127), qh[64] (128..191), scales[16]:i8 (192..207), d:f16 (208..209)
   --  32-byte wide bit-unpack emits full 256-bit AVX2 shifts/masks & vpmaddwd!
   function Dot_Q6_K (Data : Byte_Array; B_Off : Byte_Offset; XQ : Q8K_Activation_Block) return Block_Dot_Float
   with
     Pre => Data'First = 0 and then Data'Last < Byte_Offset'Last
            and then Data'Last >= 209 and then B_Off <= Data'Last - 209,
     Inline_Always
   is
      subtype Q6_Val is Integer_16 range -32 .. 31;
      type Q6_32 is array (0 .. 31) of Q6_Val;
      D     : constant F16_Float := F16_To_F32 (Read_U16_LE (Data, B_Off + 208));
      Sum_I : Integer_32 := 0;
   begin
      for Half in 0 .. 1 loop
         pragma Loop_Invariant
           (Sum_I in -70_000_000 * Integer_32 (Half) .. 70_000_000 * Integer_32 (Half));
         declare
            QL_Off : constant Byte_Offset := B_Off + Byte_Offset (Half * 64);
            QH_Off : constant Byte_Offset := B_Off + 128 + Byte_Offset (Half * 32);
            SC_Off : constant Byte_Offset := B_Off + 192 + Byte_Offset (Half * 8);
            X_Half : constant Natural := Half * 128;
            W1, W2, W3, W4 : Q6_32;
         begin
            for L in 0 .. 31 loop
               declare
                  QL0 : constant Byte := Data (QL_Off + Byte_Offset (L));
                  QL1 : constant Byte := Data (QL_Off + Byte_Offset (L) + 32);
                  QH  : constant Byte := Data (QH_Off + Byte_Offset (L));
               begin
                  W1 (L) := Q6_Val (Integer_16 ((QL0 and 16#0F#) or Shift_Left (QH and 3, 4)) - 32);
                  W2 (L) := Q6_Val (Integer_16 ((QL1 and 16#0F#) or Shift_Left (Shift_Right (QH, 2) and 3, 4)) - 32);
                  W3 (L) := Q6_Val (Integer_16 (Shift_Right (QL0, 4) or Shift_Left (Shift_Right (QH, 4) and 3, 4)) - 32);
                  W4 (L) := Q6_Val (Integer_16 (Shift_Right (QL1, 4) or Shift_Left (Shift_Right (QH, 6) and 3, 4)) - 32);
               end;
            end loop;

            for Is_H in 0 .. 1 loop
               pragma Loop_Invariant
                 (Sum_I in -70_000_000 * Integer_32 (Half) - 35_000_000 * Integer_32 (Is_H)
                        ..  70_000_000 * Integer_32 (Half) + 35_000_000 * Integer_32 (Is_H));
               declare
                  L_Base : constant Natural := Is_H * 16;
                  X_Base : constant Natural := X_Half + L_Base;
                  S0     : constant Integer_32 := Integer_32 (Byte_To_I8 (Data (SC_Off + Byte_Offset (Is_H))));
                  S1     : constant Integer_32 := Integer_32 (Byte_To_I8 (Data (SC_Off + Byte_Offset (Is_H) + 2)));
                  S2     : constant Integer_32 := Integer_32 (Byte_To_I8 (Data (SC_Off + Byte_Offset (Is_H) + 4)));
                  S3     : constant Integer_32 := Integer_32 (Byte_To_I8 (Data (SC_Off + Byte_Offset (Is_H) + 6)));
                  A0, A1, A2, A3 : Integer_32 := 0;
               begin
                  for K in 0 .. 15 loop
                     A0 := A0 + Integer_32 (W1 (L_Base + K) * XQ.Q16 (X_Base + K));
                     A1 := A1 + Integer_32 (W2 (L_Base + K) * XQ.Q16 (X_Base + 32 + K));
                     A2 := A2 + Integer_32 (W3 (L_Base + K) * XQ.Q16 (X_Base + 64 + K));
                     A3 := A3 + Integer_32 (W4 (L_Base + K) * XQ.Q16 (X_Base + 96 + K));
                     pragma Loop_Invariant
                       (A0 in -4_100 * Integer_32 (K + 1) .. 4_100 * Integer_32 (K + 1)
                        and then A1 in -4_100 * Integer_32 (K + 1) .. 4_100 * Integer_32 (K + 1)
                        and then A2 in -4_100 * Integer_32 (K + 1) .. 4_100 * Integer_32 (K + 1)
                        and then A3 in -4_100 * Integer_32 (K + 1) .. 4_100 * Integer_32 (K + 1));
                  end loop;
                  Sum_I := Sum_I + (S0 * A0 + S1 * A1) + (S2 * A2 + S3 * A3);
               end;
            end loop;
         end;
      end loop;
      return Scaled_Dot_Term (D, XQ.Scale, Sum_I);
   end Dot_Q6_K;

   procedure Dequant_Q6_K (Data : Byte_Array; B_Off : Byte_Offset; Out_Vec : in out Float_Array; Out_Off : Natural)
   with
     Pre => Data'First = 0 and then Data'Last < Byte_Offset'Last
            and then Data'Last >= 209 and then B_Off <= Data'Last - 209
            and then Out_Vec'First = 0 and then Out_Vec'Last < Natural'Last
            and then Out_Vec'Last >= 255 and then Out_Off <= Out_Vec'Last - 255,
     Inline
   is
      D : constant F16_Float := F16_To_F32 (Read_U16_LE (Data, B_Off + 208));
   begin
      for Half in 0 .. 1 loop
         declare
            QL_Off : constant Byte_Offset := B_Off + Byte_Offset (Half * 64);
            QH_Off : constant Byte_Offset := B_Off + 128 + Byte_Offset (Half * 32);
            SC_Off : constant Byte_Offset := B_Off + 192 + Byte_Offset (Half * 8);
            Y_Base : constant Natural := Out_Off + Half * 128;
         begin
            for L in 0 .. 31 loop
               declare
                  Is_H : constant Natural := L / 16;
                  QL0  : constant Byte := Data (QL_Off + Byte_Offset (L));
                  QL1  : constant Byte := Data (QL_Off + Byte_Offset (L) + 32);
                  QH   : constant Byte := Data (QH_Off + Byte_Offset (L));
                  Q1   : constant Integer_32 range -32 .. 31 :=
                    Integer_32 ((QL0 and 16#0F#) or Shift_Left (QH and 3, 4)) - 32;
                  Q2   : constant Integer_32 range -32 .. 31 :=
                    Integer_32 ((QL1 and 16#0F#) or Shift_Left (Shift_Right (QH, 2) and 3, 4)) - 32;
                  Q3   : constant Integer_32 range -32 .. 31 :=
                    Integer_32 (Shift_Right (QL0, 4) or Shift_Left (Shift_Right (QH, 4) and 3, 4)) - 32;
                  Q4   : constant Integer_32 range -32 .. 31 :=
                    Integer_32 (Shift_Right (QL1, 4) or Shift_Left (Shift_Right (QH, 6) and 3, 4)) - 32;
               begin
                  Out_Vec (Y_Base + L)      := D * Float (Integer_32 (Byte_To_I8 (Data (SC_Off + Byte_Offset (Is_H))))     * Q1);
                  Out_Vec (Y_Base + L + 32) := D * Float (Integer_32 (Byte_To_I8 (Data (SC_Off + Byte_Offset (Is_H) + 2))) * Q2);
                  Out_Vec (Y_Base + L + 64) := D * Float (Integer_32 (Byte_To_I8 (Data (SC_Off + Byte_Offset (Is_H) + 4))) * Q3);
                  Out_Vec (Y_Base + L + 96) := D * Float (Integer_32 (Byte_To_I8 (Data (SC_Off + Byte_Offset (Is_H) + 6))) * Q4);
               end;
            end loop;
         end;
      end loop;
   end Dequant_Q6_K;

   ---------------------------------------------------------------------------
   --  Specialized Unpack-Once Batched Prefill MatMat Kernels (Q8_0, Q4_K, Q6_K)
   --  Unpack 4 weight rows ONCE into typed I16 L1 buffers, then run 4x2
   --  (4 rows x 2 tokens) AVX2 vpmaddwd microkernels across all B_Count tokens!
   ---------------------------------------------------------------------------

   --  4-row x 2-token simultaneous 256-elem dot product (6 L1 loads / 8 vpmaddwd,
   --  12 YMM regs = zero spills, 40% fewer L1 loads than 4x1!).
   procedure Dot_I16_256_4x2
     (W0, W1, W2, W3     : I16_256_Scaled;
      X0, X1             : I16_256;
      R00, R10, R20, R30 : out Dot256_I32;
      R01, R11, R21, R31 : out Dot256_I32)
   with
     Post => True,
     Inline_Always
   is
      A00, A10, A20, A30 : Integer_32 := 0;
      A01, A11, A21, A31 : Integer_32 := 0;
   begin
      for I in 0 .. 255 loop
         pragma Loop_Invariant
           (A00 in -521_000 * Integer_32 (I) .. 521_000 * Integer_32 (I)
            and then A10 in -521_000 * Integer_32 (I) .. 521_000 * Integer_32 (I)
            and then A20 in -521_000 * Integer_32 (I) .. 521_000 * Integer_32 (I)
            and then A30 in -521_000 * Integer_32 (I) .. 521_000 * Integer_32 (I)
            and then A01 in -521_000 * Integer_32 (I) .. 521_000 * Integer_32 (I)
            and then A11 in -521_000 * Integer_32 (I) .. 521_000 * Integer_32 (I)
            and then A21 in -521_000 * Integer_32 (I) .. 521_000 * Integer_32 (I)
            and then A31 in -521_000 * Integer_32 (I) .. 521_000 * Integer_32 (I));
         declare
            XV0 : constant Integer_32 := Integer_32 (X0 (I));
            XV1 : constant Integer_32 := Integer_32 (X1 (I));
            WV0 : constant Integer_32 := Integer_32 (W0 (I));
            WV1 : constant Integer_32 := Integer_32 (W1 (I));
            WV2 : constant Integer_32 := Integer_32 (W2 (I));
            WV3 : constant Integer_32 := Integer_32 (W3 (I));
         begin
            A00 := A00 + WV0 * XV0;  A01 := A01 + WV0 * XV1;
            A10 := A10 + WV1 * XV0;  A11 := A11 + WV1 * XV1;
            A20 := A20 + WV2 * XV0;  A21 := A21 + WV2 * XV1;
            A30 := A30 + WV3 * XV0;  A31 := A31 + WV3 * XV1;
         end;
      end loop;
      R00 := A00;  R10 := A10;  R20 := A20;  R30 := A30;
      R01 := A01;  R11 := A11;  R21 := A21;  R31 := A31;
   end Dot_I16_256_4x2;

   --  4-row x 1-token simultaneous 256-elem dot product (odd B_Count tail).
   procedure Dot_I16_256_4
     (W0, W1, W2, W3 : I16_256_Scaled;
      X              : I16_256;
      R0, R1, R2, R3 : out Dot256_I32)
   with
     Post => True,
     Inline_Always
   is
      A0, A1, A2, A3 : Integer_32 := 0;
   begin
      for I in 0 .. 255 loop
         pragma Loop_Invariant
           (A0 in -521_000 * Integer_32 (I) .. 521_000 * Integer_32 (I)
            and then A1 in -521_000 * Integer_32 (I) .. 521_000 * Integer_32 (I)
            and then A2 in -521_000 * Integer_32 (I) .. 521_000 * Integer_32 (I)
            and then A3 in -521_000 * Integer_32 (I) .. 521_000 * Integer_32 (I));
         declare
            XV : constant Integer_32 := Integer_32 (X (I));
         begin
            A0 := A0 + Integer_32 (W0 (I)) * XV;
            A1 := A1 + Integer_32 (W1 (I)) * XV;
            A2 := A2 + Integer_32 (W2 (I)) * XV;
            A3 := A3 + Integer_32 (W3 (I)) * XV;
         end;
      end loop;
      R0 := A0;
      R1 := A1;
      R2 := A2;
      R3 := A3;
   end Dot_I16_256_4;

   --  Flat 256-elem I16 * Q8_I16 -> I32 dot product (16 x vpmaddwd, 1 hsum!).
   function Dot_I16_256
     (W : I16_256_Scaled;
      X : I16_256) return Dot256_I32
   with
     Post => True,
     Inline_Always
   is
      Acc : Integer_32 := 0;
   begin
      for I in 0 .. 255 loop
         pragma Loop_Invariant
           (Acc in -521_000 * Integer_32 (I) .. 521_000 * Integer_32 (I));
         Acc := Acc + Integer_32 (W (I)) * Integer_32 (X (I));
      end loop;
      return Acc;
   end Dot_I16_256;

   --  4-row x 2-token simultaneous 32-elem dot product (Q8_0 MatMat microkernel).
   procedure Dot_I16_32_4x2
     (W0, W1, W2, W3     : I16_32_Q8;
      X0, X1             : I16_Block;
      R00, R10, R20, R30 : out Dot32_I32;
      R01, R11, R21, R31 : out Dot32_I32)
   with
     Post => True,
     Inline_Always
   is
      A00, A10, A20, A30 : Integer_32 := 0;
      A01, A11, A21, A31 : Integer_32 := 0;
   begin
      for I in 0 .. 31 loop
         pragma Loop_Invariant
           (A00 in -16_256 * Integer_32 (I) .. 16_256 * Integer_32 (I)
            and then A10 in -16_256 * Integer_32 (I) .. 16_256 * Integer_32 (I)
            and then A20 in -16_256 * Integer_32 (I) .. 16_256 * Integer_32 (I)
            and then A30 in -16_256 * Integer_32 (I) .. 16_256 * Integer_32 (I)
            and then A01 in -16_256 * Integer_32 (I) .. 16_256 * Integer_32 (I)
            and then A11 in -16_256 * Integer_32 (I) .. 16_256 * Integer_32 (I)
            and then A21 in -16_256 * Integer_32 (I) .. 16_256 * Integer_32 (I)
            and then A31 in -16_256 * Integer_32 (I) .. 16_256 * Integer_32 (I));
         declare
            XV0 : constant Integer_16 := X0 (I);
            XV1 : constant Integer_16 := X1 (I);
            WV0 : constant Integer_16 := W0 (I);
            WV1 : constant Integer_16 := W1 (I);
            WV2 : constant Integer_16 := W2 (I);
            WV3 : constant Integer_16 := W3 (I);
         begin
            A00 := A00 + Integer_32 (WV0 * XV0);  A01 := A01 + Integer_32 (WV0 * XV1);
            A10 := A10 + Integer_32 (WV1 * XV0);  A11 := A11 + Integer_32 (WV1 * XV1);
            A20 := A20 + Integer_32 (WV2 * XV0);  A21 := A21 + Integer_32 (WV2 * XV1);
            A30 := A30 + Integer_32 (WV3 * XV0);  A31 := A31 + Integer_32 (WV3 * XV1);
         end;
      end loop;
      R00 := A00;  R10 := A10;  R20 := A20;  R30 := A30;
      R01 := A01;  R11 := A11;  R21 := A21;  R31 := A31;
   end Dot_I16_32_4x2;

   --  4-row x 1-token simultaneous 32-elem dot product (odd B_Count tail).
   procedure Dot_I16_32_4
     (W0, W1, W2, W3 : I16_32_Q8;
      X              : I16_Block;
      R0, R1, R2, R3 : out Dot32_I32)
   with
     Post => True,
     Inline_Always
   is
      A0, A1, A2, A3 : Integer_32 := 0;
   begin
      for I in 0 .. 31 loop
         pragma Loop_Invariant
           (A0 in -16_256 * Integer_32 (I) .. 16_256 * Integer_32 (I)
            and then A1 in -16_256 * Integer_32 (I) .. 16_256 * Integer_32 (I)
            and then A2 in -16_256 * Integer_32 (I) .. 16_256 * Integer_32 (I)
            and then A3 in -16_256 * Integer_32 (I) .. 16_256 * Integer_32 (I));
         declare
            XV : constant Integer_16 := X (I);
         begin
            A0 := A0 + Integer_32 (W0 (I) * XV);
            A1 := A1 + Integer_32 (W1 (I) * XV);
            A2 := A2 + Integer_32 (W2 (I) * XV);
            A3 := A3 + Integer_32 (W3 (I) * XV);
         end;
      end loop;
      R0 := A0;
      R1 := A1;
      R2 := A2;
      R3 := A3;
   end Dot_I16_32_4;

   --  Flat 32-elem I16 * Q8_I16 -> I32 dot product (2 x vpmaddwd).
   function Dot_I16_32
     (W : I16_32_Q8;
      X : I16_Block) return Dot32_I32
   with
     Post => True,
     Inline_Always
   is
      Acc : Integer_32 := 0;
   begin
      for I in 0 .. 31 loop
         pragma Loop_Invariant
           (Acc in -16_256 * Integer_32 (I) .. 16_256 * Integer_32 (I));
         Acc := Acc + Integer_32 (W (I) * X (I));
      end loop;
      return Acc;
   end Dot_I16_32;

   --  Specialized Q8_0 MatMat: unpack 4 weight rows ONCE per block, run 4x2
   --  microkernel across block-major tokens (40% fewer L1 loads + 2x ILP!).
   procedure MatMat_Q8_0
     (Data      : Byte_Array;
      Base_Off  : Byte_Offset;
      Stride    : Row_Stride_Bytes;
      Cols      : Positive;
      Row_First : Natural;
      Row_Last  : Natural;
      B_Count   : Batch_Count;
      XQ        : Q8_Act_Array;
      Y_Stride  : Positive;
      Y         : in out Float_Array)
   with
     Pre => Data'First = 0 and then Data'Last < Byte_Offset'Last
            and then Cols <= Max_Cols and then Cols mod 32 = 0
            and then Stride = Byte_Offset ((Cols / 32) * 34)
            and then Row_Last < Max_Rows
            and then Y_Stride <= Max_Rows
            and then Row_Last < Y_Stride
            and then Base_Off <= Data'Length
            and then Byte_Offset (Row_Last + 1) * Stride <= Data'Length - Base_Off
            and then XQ'First = 0 and then XQ'Last < Natural'Last and then XQ'Length >= B_Count * (Cols / 32)
            and then Y'First = 0 and then Y'Last < Natural'Last and then Y'Length >= B_Count * Y_Stride
   is
      N_Blocks : constant Natural range 1 .. 2_048 := Cols / 32;
      R        : Natural := Row_First;
   begin
      while R <= Row_Last and then Row_Last - R >= 3 loop
         pragma Loop_Invariant (R <= Row_Last);
         declare
            Off0  : constant Byte_Offset := Base_Off + Byte_Offset (R) * Stride;
            Off1  : constant Byte_Offset := Off0 + Stride;
            Off2  : constant Byte_Offset := Off1 + Stride;
            Off3  : constant Byte_Offset := Off2 + Stride;
            Sums0, Sums1, Sums2, Sums3 : Batch_Floats := [others => 0.0];
            W0, W1, W2, W3 : I16_32_Q8;
         begin
            for B in 0 .. N_Blocks - 1 loop
               declare
                  B0       : constant Byte_Offset := Off0 + Byte_Offset (B * 34);
                  B1       : constant Byte_Offset := Off1 + Byte_Offset (B * 34);
                  B2       : constant Byte_Offset := Off2 + Byte_Offset (B * 34);
                  B3       : constant Byte_Offset := Off3 + Byte_Offset (B * 34);
                  D0       : constant F16_Float := F16_To_F32 (Read_U16_LE (Data, B0));
                  D1       : constant F16_Float := F16_To_F32 (Read_U16_LE (Data, B1));
                  D2       : constant F16_Float := F16_To_F32 (Read_U16_LE (Data, B2));
                  D3       : constant F16_Float := F16_To_F32 (Read_U16_LE (Data, B3));
                  Blk_Base : constant Natural := B * B_Count;
                  N_Pairs  : constant Natural := B_Count / 2;
               begin
                  for J in 0 .. 31 loop
                     W0 (J) := W16_Q8 (Byte_To_I8 (Data (B0 + 2 + Byte_Offset (J))));
                     W1 (J) := W16_Q8 (Byte_To_I8 (Data (B1 + 2 + Byte_Offset (J))));
                     W2 (J) := W16_Q8 (Byte_To_I8 (Data (B2 + 2 + Byte_Offset (J))));
                     W3 (J) := W16_Q8 (Byte_To_I8 (Data (B3 + 2 + Byte_Offset (J))));
                  end loop;
                  for Pair in 0 .. N_Pairs - 1 loop
                     declare
                        T   : constant Natural := Pair * 2;
                        XB0 : constant Natural := Blk_Base + T;
                        XB1 : constant Natural := XB0 + 1;
                        XS0 : constant Quant_Scale := XQ (XB0).Scale;
                        XS1 : constant Quant_Scale := XQ (XB1).Scale;
                        A00, A10, A20, A30 : Dot32_I32;
                        A01, A11, A21, A31 : Dot32_I32;
                     begin
                        Dot_I16_32_4x2
                          (W0, W1, W2, W3, XQ (XB0).Q16, XQ (XB1).Q16,
                           A00, A10, A20, A30, A01, A11, A21, A31);
                        Sums0 (T)     := Add_Block_Dot (Sums0 (T),     Scaled_Dot_Term (D0, XS0, A00));
                        Sums1 (T)     := Add_Block_Dot (Sums1 (T),     Scaled_Dot_Term (D1, XS0, A10));
                        Sums2 (T)     := Add_Block_Dot (Sums2 (T),     Scaled_Dot_Term (D2, XS0, A20));
                        Sums3 (T)     := Add_Block_Dot (Sums3 (T),     Scaled_Dot_Term (D3, XS0, A30));
                        Sums0 (T + 1) := Add_Block_Dot (Sums0 (T + 1), Scaled_Dot_Term (D0, XS1, A01));
                        Sums1 (T + 1) := Add_Block_Dot (Sums1 (T + 1), Scaled_Dot_Term (D1, XS1, A11));
                        Sums2 (T + 1) := Add_Block_Dot (Sums2 (T + 1), Scaled_Dot_Term (D2, XS1, A21));
                        Sums3 (T + 1) := Add_Block_Dot (Sums3 (T + 1), Scaled_Dot_Term (D3, XS1, A31));
                     end;
                  end loop;
                  if B_Count mod 2 = 1 then
                     declare
                        T  : constant Natural := B_Count - 1;
                        XB : constant Natural := Blk_Base + T;
                        XS : constant Quant_Scale := XQ (XB).Scale;
                        A0, A1, A2, A3 : Dot32_I32;
                     begin
                        Dot_I16_32_4 (W0, W1, W2, W3, XQ (XB).Q16, A0, A1, A2, A3);
                        Sums0 (T) := Add_Block_Dot (Sums0 (T), Scaled_Dot_Term (D0, XS, A0));
                        Sums1 (T) := Add_Block_Dot (Sums1 (T), Scaled_Dot_Term (D1, XS, A1));
                        Sums2 (T) := Add_Block_Dot (Sums2 (T), Scaled_Dot_Term (D2, XS, A2));
                        Sums3 (T) := Add_Block_Dot (Sums3 (T), Scaled_Dot_Term (D3, XS, A3));
                     end;
                  end if;
               end;
            end loop;
            for T in 0 .. B_Count - 1 loop
               pragma Assert ((T + 1) * Y_Stride <= B_Count * Y_Stride);
               Y (T * Y_Stride + R)     := Sums0 (T);
               Y (T * Y_Stride + R + 1) := Sums1 (T);
               Y (T * Y_Stride + R + 2) := Sums2 (T);
               Y (T * Y_Stride + R + 3) := Sums3 (T);
            end loop;
         end;
         R := R + 4;
      end loop;

      for R_Tail in R .. Row_Last loop
         declare
            Off0  : constant Byte_Offset := Base_Off + Byte_Offset (R_Tail) * Stride;
            Sums0 : Batch_Floats := [others => 0.0];
            W0    : I16_32_Q8;
         begin
            for B in 0 .. N_Blocks - 1 loop
               declare
                  B0       : constant Byte_Offset := Off0 + Byte_Offset (B * 34);
                  D0       : constant F16_Float := F16_To_F32 (Read_U16_LE (Data, B0));
                  Blk_Base : constant Natural := B * B_Count;
               begin
                  for J in 0 .. 31 loop
                     W0 (J) := W16_Q8 (Byte_To_I8 (Data (B0 + 2 + Byte_Offset (J))));
                  end loop;
                  for T in 0 .. B_Count - 1 loop
                     declare
                        XB : constant Natural := Blk_Base + T;
                     begin
                        Sums0 (T) := Add_Block_Dot
                          (Sums0 (T), Scaled_Dot_Term (D0, XQ (XB).Scale, Dot_I16_32 (W0, XQ (XB).Q16)));
                     end;
                  end loop;
               end;
            end loop;
            for T in 0 .. B_Count - 1 loop
               pragma Assert ((T + 1) * Y_Stride <= B_Count * Y_Stride);
               Y (T * Y_Stride + R_Tail) := Sums0 (T);
            end loop;
         end;
      end loop;
   end MatMat_Q8_0;

   --  Helper: unpack one Q4_K super-block into pre-scaled I16_256_Scaled + Mn(0..7) + D/DMin.
   subtype K6_U16 is Integer_16 range 0 .. 63;
   type K6_8 is array (0 .. 7) of K6_U16;

   procedure Unpack_Q4_K_Block
     (Data  : Byte_Array;
      B_Off : Byte_Offset;
      W16   : in out I16_256_Scaled;
      Mn    : out K6_8;
      D     : out F16_Float;
      DMin  : out F16_Float)
   with
     Pre  => Data'First = 0 and then Data'Last < Byte_Offset'Last
             and then Data'Last >= 143 and then B_Off <= Data'Last - 143,
     Post => True,
     Inline_Always
   is
      S0  : constant Byte := Data (B_Off + 4);
      S1  : constant Byte := Data (B_Off + 5);
      S2  : constant Byte := Data (B_Off + 6);
      S3  : constant Byte := Data (B_Off + 7);
      S4  : constant Byte := Data (B_Off + 8);
      S5  : constant Byte := Data (B_Off + 9);
      S6  : constant Byte := Data (B_Off + 10);
      S7  : constant Byte := Data (B_Off + 11);
      S8  : constant Byte := Data (B_Off + 12);
      S9  : constant Byte := Data (B_Off + 13);
      S10 : constant Byte := Data (B_Off + 14);
      S11 : constant Byte := Data (B_Off + 15);
      Sc  : constant K6_8 :=
        [0 => K6_U16 (S0 and 63),
         1 => K6_U16 (S1 and 63),
         2 => K6_U16 (S2 and 63),
         3 => K6_U16 (S3 and 63),
         4 => K6_U16 ((S8  and 16#0F#) or Shift_Left (Shift_Right (S0, 6), 4)),
         5 => K6_U16 ((S9  and 16#0F#) or Shift_Left (Shift_Right (S1, 6), 4)),
         6 => K6_U16 ((S10 and 16#0F#) or Shift_Left (Shift_Right (S2, 6), 4)),
         7 => K6_U16 ((S11 and 16#0F#) or Shift_Left (Shift_Right (S3, 6), 4))];
   begin
      D    := F16_To_F32 (Read_U16_LE (Data, B_Off));
      DMin := F16_To_F32 (Read_U16_LE (Data, B_Off + 2));
      Mn   :=
        [0 => K6_U16 (S4 and 63),
         1 => K6_U16 (S5 and 63),
         2 => K6_U16 (S6 and 63),
         3 => K6_U16 (S7 and 63),
         4 => K6_U16 (Shift_Right (S8,  4) or Shift_Left (Shift_Right (S4, 6), 4)),
         5 => K6_U16 (Shift_Right (S9,  4) or Shift_Left (Shift_Right (S5, 6), 4)),
         6 => K6_U16 (Shift_Right (S10, 4) or Shift_Left (Shift_Right (S6, 6), 4)),
         7 => K6_U16 (Shift_Right (S11, 4) or Shift_Left (Shift_Right (S7, 6), 4))];
      for G_Idx in 0 .. 3 loop
         declare
            Q_Base : constant Byte_Offset := B_Off + 16 + Byte_Offset (G_Idx * 32);
            W_Base : constant Natural := G_Idx * 64;
            Sc0    : constant Integer_16 := Sc (G_Idx * 2);
            Sc1    : constant Integer_16 := Sc (G_Idx * 2 + 1);
         begin
            for L in 0 .. 31 loop
               declare
                  P : constant Byte := Data (Q_Base + Byte_Offset (L));
               begin
                  W16 (W_Base + L)      := W16_Scaled (Integer_16 (P and 16#0F#) * Sc0);
                  W16 (W_Base + 32 + L) := W16_Scaled (Integer_16 (Shift_Right (P, 4)) * Sc1);
               end;
            end loop;
         end;
      end loop;
   end Unpack_Q4_K_Block;

   function Dot_Min8 (Mn : K6_8; BSum : I32_8) return Integer_32
   with
     Post => Dot_Min8'Result in -2_100_000 .. 2_100_000,
     Inline_Always
   is
      M : Integer_32 := 0;
   begin
      for G_I in 0 .. 7 loop
         pragma Loop_Invariant
           (M in -260_000 * Integer_32 (G_I) .. 260_000 * Integer_32 (G_I));
         M := M + Integer_32 (Mn (G_I)) * BSum (G_I);
      end loop;
      return M;
   end Dot_Min8;

   --  Specialized 4x2 Q4_K MatMat: unpack 4 rows ONCE per super-block, then
   --  run Dot_I16_256_4x2 across all B_Count L1-contiguous block-major tokens!
   procedure MatMat_Q4_K
     (Data      : Byte_Array;
      Base_Off  : Byte_Offset;
      Stride    : Row_Stride_Bytes;
      Cols      : Positive;
      Row_First : Natural;
      Row_Last  : Natural;
      B_Count   : Batch_Count;
      XQK       : Q8K_Act_Array;
      Y_Stride  : Positive;
      Y         : in out Float_Array)
   with
     Pre => Data'First = 0 and then Data'Last < Byte_Offset'Last
            and then Cols <= Max_Cols and then Cols mod 256 = 0
            and then Stride = Byte_Offset ((Cols / 256) * 144)
            and then Row_Last < Max_Rows
            and then Y_Stride <= Max_Rows
            and then Row_Last < Y_Stride
            and then Base_Off <= Data'Length
            and then Byte_Offset (Row_Last + 1) * Stride <= Data'Length - Base_Off
            and then XQK'First = 0 and then XQK'Last < Natural'Last and then XQK'Length >= B_Count * (Cols / 256)
            and then Y'First = 0 and then Y'Last < Natural'Last and then Y'Length >= B_Count * Y_Stride
   is
      N_Blocks : constant Natural range 1 .. 256 := Cols / 256;
      R        : Natural := Row_First;
   begin
      while R <= Row_Last and then Row_Last - R >= 3 loop
         pragma Loop_Invariant (R <= Row_Last);
         declare
            Off0 : constant Byte_Offset := Base_Off + Byte_Offset (R) * Stride;
            Off1 : constant Byte_Offset := Off0 + Stride;
            Off2 : constant Byte_Offset := Off1 + Stride;
            Off3 : constant Byte_Offset := Off2 + Stride;
            Sums0, Sums1, Sums2, Sums3 : Batch_Floats := [others => 0.0];
            W0, W1, W2, W3 : I16_256_Scaled := [others => 0];
            Mn0, Mn1, Mn2, Mn3 : K6_8;
            D0, D1, D2, D3 : F16_Float;
            DM0, DM1, DM2, DM3 : F16_Float;
         begin
            for B in 0 .. N_Blocks - 1 loop
               declare
                  B_Off    : constant Byte_Offset := Byte_Offset (B * 144);
                  Blk_Base : constant Natural := B * B_Count;
                  N_Pairs  : constant Natural := B_Count / 2;
               begin
                  Unpack_Q4_K_Block (Data, Off0 + B_Off, W0, Mn0, D0, DM0);
                  Unpack_Q4_K_Block (Data, Off1 + B_Off, W1, Mn1, D1, DM1);
                  Unpack_Q4_K_Block (Data, Off2 + B_Off, W2, Mn2, D2, DM2);
                  Unpack_Q4_K_Block (Data, Off3 + B_Off, W3, Mn3, D3, DM3);

                  for Pair in 0 .. N_Pairs - 1 loop
                     declare
                        T   : constant Natural := Pair * 2;
                        XB0 : constant Natural := Blk_Base + T;
                        XB1 : constant Natural := XB0 + 1;
                        XS0 : constant Quant_Scale := XQK (XB0).Scale;
                        XS1 : constant Quant_Scale := XQK (XB1).Scale;
                        A00, A10, A20, A30 : Dot256_I32;
                        A01, A11, A21, A31 : Dot256_I32;
                     begin
                        Dot_I16_256_4x2
                          (W0, W1, W2, W3, XQK (XB0).Q16, XQK (XB1).Q16,
                           A00, A10, A20, A30, A01, A11, A21, A31);
                        Sums0 (T)     := Add_Block_Dot (Sums0 (T),     Scaled_Dot_Min_Term (D0, DM0, XS0, A00, Dot_Min8 (Mn0, XQK (XB0).BSum32)));
                        Sums1 (T)     := Add_Block_Dot (Sums1 (T),     Scaled_Dot_Min_Term (D1, DM1, XS0, A10, Dot_Min8 (Mn1, XQK (XB0).BSum32)));
                        Sums2 (T)     := Add_Block_Dot (Sums2 (T),     Scaled_Dot_Min_Term (D2, DM2, XS0, A20, Dot_Min8 (Mn2, XQK (XB0).BSum32)));
                        Sums3 (T)     := Add_Block_Dot (Sums3 (T),     Scaled_Dot_Min_Term (D3, DM3, XS0, A30, Dot_Min8 (Mn3, XQK (XB0).BSum32)));
                        Sums0 (T + 1) := Add_Block_Dot (Sums0 (T + 1), Scaled_Dot_Min_Term (D0, DM0, XS1, A01, Dot_Min8 (Mn0, XQK (XB1).BSum32)));
                        Sums1 (T + 1) := Add_Block_Dot (Sums1 (T + 1), Scaled_Dot_Min_Term (D1, DM1, XS1, A11, Dot_Min8 (Mn1, XQK (XB1).BSum32)));
                        Sums2 (T + 1) := Add_Block_Dot (Sums2 (T + 1), Scaled_Dot_Min_Term (D2, DM2, XS1, A21, Dot_Min8 (Mn2, XQK (XB1).BSum32)));
                        Sums3 (T + 1) := Add_Block_Dot (Sums3 (T + 1), Scaled_Dot_Min_Term (D3, DM3, XS1, A31, Dot_Min8 (Mn3, XQK (XB1).BSum32)));
                     end;
                  end loop;
                  if B_Count mod 2 = 1 then
                     declare
                        T  : constant Natural := B_Count - 1;
                        XB : constant Natural := Blk_Base + T;
                        XS : constant Quant_Scale := XQK (XB).Scale;
                        A0, A1, A2, A3 : Dot256_I32;
                     begin
                        Dot_I16_256_4 (W0, W1, W2, W3, XQK (XB).Q16, A0, A1, A2, A3);
                        Sums0 (T) := Add_Block_Dot (Sums0 (T), Scaled_Dot_Min_Term (D0, DM0, XS, A0, Dot_Min8 (Mn0, XQK (XB).BSum32)));
                        Sums1 (T) := Add_Block_Dot (Sums1 (T), Scaled_Dot_Min_Term (D1, DM1, XS, A1, Dot_Min8 (Mn1, XQK (XB).BSum32)));
                        Sums2 (T) := Add_Block_Dot (Sums2 (T), Scaled_Dot_Min_Term (D2, DM2, XS, A2, Dot_Min8 (Mn2, XQK (XB).BSum32)));
                        Sums3 (T) := Add_Block_Dot (Sums3 (T), Scaled_Dot_Min_Term (D3, DM3, XS, A3, Dot_Min8 (Mn3, XQK (XB).BSum32)));
                     end;
                  end if;
               end;
            end loop;
            for T in 0 .. B_Count - 1 loop
               pragma Assert ((T + 1) * Y_Stride <= B_Count * Y_Stride);
               Y (T * Y_Stride + R)     := Sums0 (T);
               Y (T * Y_Stride + R + 1) := Sums1 (T);
               Y (T * Y_Stride + R + 2) := Sums2 (T);
               Y (T * Y_Stride + R + 3) := Sums3 (T);
            end loop;
         end;
         R := R + 4;
      end loop;

      for R_Tail in R .. Row_Last loop
         declare
            Off0 : constant Byte_Offset := Base_Off + Byte_Offset (R_Tail) * Stride;
            Sums : Batch_Floats := [others => 0.0];
            W16  : I16_256_Scaled := [others => 0];
            Mn   : K6_8;
            D    : F16_Float;
            DMin : F16_Float;
         begin
            for B in 0 .. N_Blocks - 1 loop
               declare
                  Blk_Base : constant Natural := B * B_Count;
               begin
                  Unpack_Q4_K_Block (Data, Off0 + Byte_Offset (B * 144), W16, Mn, D, DMin);
                  for T in 0 .. B_Count - 1 loop
                     declare
                        XB : constant Natural := Blk_Base + T;
                     begin
                        Sums (T) := Add_Block_Dot
                          (Sums (T),
                           Scaled_Dot_Min_Term
                             (D, DMin, XQK (XB).Scale,
                              Dot_I16_256 (W16, XQK (XB).Q16),
                              Dot_Min8 (Mn, XQK (XB).BSum32)));
                     end;
                  end loop;
               end;
            end loop;
            for T in 0 .. B_Count - 1 loop
               pragma Assert ((T + 1) * Y_Stride <= B_Count * Y_Stride);
               Y (T * Y_Stride + R_Tail) := Sums (T);
            end loop;
         end;
      end loop;
   end MatMat_Q4_K;

   --  Helper: unpack one Q6_K super-block into pre-scaled I16_256_Scaled + D.
   procedure Unpack_Q6_K_Block
     (Data  : Byte_Array;
      B_Off : Byte_Offset;
      W16   : in out I16_256_Scaled;
      D     : out F16_Float)
   with
     Pre  => Data'First = 0 and then Data'Last < Byte_Offset'Last
             and then Data'Last >= 209 and then B_Off <= Data'Last - 209,
     Post => True,
     Inline_Always
   is
      subtype Q6_Val is Integer_16 range -32 .. 31;
   begin
      D := F16_To_F32 (Read_U16_LE (Data, B_Off + 208));
      for Half in 0 .. 1 loop
         declare
            QL_Off : constant Byte_Offset := B_Off + Byte_Offset (Half * 64);
            QH_Off : constant Byte_Offset := B_Off + 128 + Byte_Offset (Half * 32);
            SC_Off : constant Byte_Offset := B_Off + 192 + Byte_Offset (Half * 8);
            W_Half : constant Natural := Half * 128;
         begin
            for Is_H in 0 .. 1 loop
               declare
                  L_Base : constant Natural := Is_H * 16;
                  W_Base : constant Natural := W_Half + L_Base;
                  S0     : constant W16_Q8 := W16_Q8 (Byte_To_I8 (Data (SC_Off + Byte_Offset (Is_H))));
                  S1     : constant W16_Q8 := W16_Q8 (Byte_To_I8 (Data (SC_Off + Byte_Offset (Is_H) + 2)));
                  S2     : constant W16_Q8 := W16_Q8 (Byte_To_I8 (Data (SC_Off + Byte_Offset (Is_H) + 4)));
                  S3     : constant W16_Q8 := W16_Q8 (Byte_To_I8 (Data (SC_Off + Byte_Offset (Is_H) + 6)));
               begin
                  for K in 0 .. 15 loop
                     pragma Loop_Invariant (True);
                     declare
                        L   : constant Natural := L_Base + K;
                        QL0 : constant Byte := Data (QL_Off + Byte_Offset (L));
                        QL1 : constant Byte := Data (QL_Off + Byte_Offset (L) + 32);
                        QH  : constant Byte := Data (QH_Off + Byte_Offset (L));
                        Q0  : constant Q6_Val := Q6_Val (Integer_16 ((QL0 and 16#0F#) or Shift_Left (QH and 3, 4)) - 32);
                        Q1  : constant Q6_Val := Q6_Val (Integer_16 ((QL1 and 16#0F#) or Shift_Left (Shift_Right (QH, 2) and 3, 4)) - 32);
                        Q2  : constant Q6_Val := Q6_Val (Integer_16 (Shift_Right (QL0, 4) or Shift_Left (Shift_Right (QH, 4) and 3, 4)) - 32);
                        Q3  : constant Q6_Val := Q6_Val (Integer_16 (Shift_Right (QL1, 4) or Shift_Left (Shift_Right (QH, 6) and 3, 4)) - 32);
                     begin
                        W16 (W_Base + K)      := W16_Scaled (Q0 * S0);
                        W16 (W_Base + 32 + K) := W16_Scaled (Q1 * S1);
                        W16 (W_Base + 64 + K) := W16_Scaled (Q2 * S2);
                        W16 (W_Base + 96 + K) := W16_Scaled (Q3 * S3);
                     end;
                  end loop;
               end;
            end loop;
         end;
      end loop;
   end Unpack_Q6_K_Block;

   --  Specialized 4x2 Q6_K MatMat: unpack 4 rows ONCE per super-block, then
   --  run Dot_I16_256_4x2 across all B_Count L1-contiguous block-major tokens!
   procedure MatMat_Q6_K
     (Data      : Byte_Array;
      Base_Off  : Byte_Offset;
      Stride    : Row_Stride_Bytes;
      Cols      : Positive;
      Row_First : Natural;
      Row_Last  : Natural;
      B_Count   : Batch_Count;
      XQK       : Q8K_Act_Array;
      Y_Stride  : Positive;
      Y         : in out Float_Array)
   with
     Pre => Data'First = 0 and then Data'Last < Byte_Offset'Last
            and then Cols <= Max_Cols and then Cols mod 256 = 0
            and then Stride = Byte_Offset ((Cols / 256) * 210)
            and then Row_Last < Max_Rows
            and then Y_Stride <= Max_Rows
            and then Row_Last < Y_Stride
            and then Base_Off <= Data'Length
            and then Byte_Offset (Row_Last + 1) * Stride <= Data'Length - Base_Off
            and then XQK'First = 0 and then XQK'Last < Natural'Last and then XQK'Length >= B_Count * (Cols / 256)
            and then Y'First = 0 and then Y'Last < Natural'Last and then Y'Length >= B_Count * Y_Stride
   is
      N_Blocks : constant Natural range 1 .. 256 := Cols / 256;
      R        : Natural := Row_First;
   begin
      while R <= Row_Last and then Row_Last - R >= 3 loop
         pragma Loop_Invariant (R <= Row_Last);
         declare
            Off0 : constant Byte_Offset := Base_Off + Byte_Offset (R) * Stride;
            Off1 : constant Byte_Offset := Off0 + Stride;
            Off2 : constant Byte_Offset := Off1 + Stride;
            Off3 : constant Byte_Offset := Off2 + Stride;
            Sums0, Sums1, Sums2, Sums3 : Batch_Floats := [others => 0.0];
            W0, W1, W2, W3 : I16_256_Scaled := [others => 0];
            D0, D1, D2, D3 : F16_Float;
         begin
            for B in 0 .. N_Blocks - 1 loop
               declare
                  B_Off    : constant Byte_Offset := Byte_Offset (B * 210);
                  Blk_Base : constant Natural := B * B_Count;
                  N_Pairs  : constant Natural := B_Count / 2;
               begin
                  Unpack_Q6_K_Block (Data, Off0 + B_Off, W0, D0);
                  Unpack_Q6_K_Block (Data, Off1 + B_Off, W1, D1);
                  Unpack_Q6_K_Block (Data, Off2 + B_Off, W2, D2);
                  Unpack_Q6_K_Block (Data, Off3 + B_Off, W3, D3);

                  for Pair in 0 .. N_Pairs - 1 loop
                     declare
                        T   : constant Natural := Pair * 2;
                        XB0 : constant Natural := Blk_Base + T;
                        XB1 : constant Natural := XB0 + 1;
                        XS0 : constant Quant_Scale := XQK (XB0).Scale;
                        XS1 : constant Quant_Scale := XQK (XB1).Scale;
                        A00, A10, A20, A30 : Dot256_I32;
                        A01, A11, A21, A31 : Dot256_I32;
                     begin
                        Dot_I16_256_4x2
                          (W0, W1, W2, W3, XQK (XB0).Q16, XQK (XB1).Q16,
                           A00, A10, A20, A30, A01, A11, A21, A31);
                        Sums0 (T)     := Add_Block_Dot (Sums0 (T),     Scaled_Dot_Term (D0, XS0, A00));
                        Sums1 (T)     := Add_Block_Dot (Sums1 (T),     Scaled_Dot_Term (D1, XS0, A10));
                        Sums2 (T)     := Add_Block_Dot (Sums2 (T),     Scaled_Dot_Term (D2, XS0, A20));
                        Sums3 (T)     := Add_Block_Dot (Sums3 (T),     Scaled_Dot_Term (D3, XS0, A30));
                        Sums0 (T + 1) := Add_Block_Dot (Sums0 (T + 1), Scaled_Dot_Term (D0, XS1, A01));
                        Sums1 (T + 1) := Add_Block_Dot (Sums1 (T + 1), Scaled_Dot_Term (D1, XS1, A11));
                        Sums2 (T + 1) := Add_Block_Dot (Sums2 (T + 1), Scaled_Dot_Term (D2, XS1, A21));
                        Sums3 (T + 1) := Add_Block_Dot (Sums3 (T + 1), Scaled_Dot_Term (D3, XS1, A31));
                     end;
                  end loop;
                  if B_Count mod 2 = 1 then
                     declare
                        T  : constant Natural := B_Count - 1;
                        XB : constant Natural := Blk_Base + T;
                        XS : constant Quant_Scale := XQK (XB).Scale;
                        A0, A1, A2, A3 : Dot256_I32;
                     begin
                        Dot_I16_256_4 (W0, W1, W2, W3, XQK (XB).Q16, A0, A1, A2, A3);
                        Sums0 (T) := Add_Block_Dot (Sums0 (T), Scaled_Dot_Term (D0, XS, A0));
                        Sums1 (T) := Add_Block_Dot (Sums1 (T), Scaled_Dot_Term (D1, XS, A1));
                        Sums2 (T) := Add_Block_Dot (Sums2 (T), Scaled_Dot_Term (D2, XS, A2));
                        Sums3 (T) := Add_Block_Dot (Sums3 (T), Scaled_Dot_Term (D3, XS, A3));
                     end;
                  end if;
               end;
            end loop;
            for T in 0 .. B_Count - 1 loop
               pragma Assert ((T + 1) * Y_Stride <= B_Count * Y_Stride);
               Y (T * Y_Stride + R)     := Sums0 (T);
               Y (T * Y_Stride + R + 1) := Sums1 (T);
               Y (T * Y_Stride + R + 2) := Sums2 (T);
               Y (T * Y_Stride + R + 3) := Sums3 (T);
            end loop;
         end;
         R := R + 4;
      end loop;

      for R_Tail in R .. Row_Last loop
         declare
            Off0 : constant Byte_Offset := Base_Off + Byte_Offset (R_Tail) * Stride;
            Sums : Batch_Floats := [others => 0.0];
            W16  : I16_256_Scaled := [others => 0];
            D    : F16_Float;
         begin
            for B in 0 .. N_Blocks - 1 loop
               declare
                  Blk_Base : constant Natural := B * B_Count;
               begin
                  Unpack_Q6_K_Block (Data, Off0 + Byte_Offset (B * 210), W16, D);
                  for T in 0 .. B_Count - 1 loop
                     declare
                        XB : constant Natural := Blk_Base + T;
                     begin
                        Sums (T) := Add_Block_Dot
                          (Sums (T), Scaled_Dot_Term (D, XQK (XB).Scale, Dot_I16_256 (W16, XQK (XB).Q16)));
                     end;
                  end loop;
               end;
            end loop;
            for T in 0 .. B_Count - 1 loop
               pragma Assert ((T + 1) * Y_Stride <= B_Count * Y_Stride);
               Y (T * Y_Stride + R_Tail) := Sums (T);
            end loop;
         end;
      end loop;
   end MatMat_Q6_K;

   ---------------------------------------------------------------------------
   --  Generic Instantiations for ALL 10 Block-Quantized Formats
   ---------------------------------------------------------------------------
   package K_Q4_0 is new Generic_Block_Quant      (18,  Dot_Q4_0, Dequant_Q4_0);
   package K_Q4_1 is new Generic_Block_Quant      (20,  Dot_Q4_1, Dequant_Q4_1);
   package K_Q5_0 is new Generic_Block_Quant      (22,  Dot_Q5_0, Dequant_Q5_0);
   package K_Q5_1 is new Generic_Block_Quant      (24,  Dot_Q5_1, Dequant_Q5_1);
   package K_Q8_0 is new Generic_Block_Quant      (34,  Dot_Q8_0, Dequant_Q8_0);
   package K_Q2_K is new Generic_SuperBlock_Quant (84,  Dot_Q2_K, Dequant_Q2_K);
   package K_Q3_K is new Generic_SuperBlock_Quant (110, Dot_Q3_K, Dequant_Q3_K);
   package K_Q4_K is new Generic_SuperBlock_Quant (144, Dot_Q4_K, Dequant_Q4_K);
   package K_Q5_K is new Generic_SuperBlock_Quant (176, Dot_Q5_K, Dequant_Q5_K);
   package K_Q6_K is new Generic_SuperBlock_Quant (210, Dot_Q6_K, Dequant_Q6_K);

   ---------------------------------------------------------------------------
   --  Public Unified Dispatchers
   ---------------------------------------------------------------------------
   procedure Read_Row
     (Data    : Byte_Array;
      Row_Off : Byte_Offset;
      Quant   : G.GGML_Quant_Type;
      Cols    : Positive;
      Out_Vec : in out Float_Array;
      Out_Off : Natural := 0)
   is
   begin
      case Quant is
         when G.Quant_F32  => K_F32.Read_Row  (Data, Row_Off, Cols, Out_Vec, Out_Off);
         when G.Quant_F16  => K_F16.Read_Row  (Data, Row_Off, Cols, Out_Vec, Out_Off);
         when G.Quant_BF16 => K_BF16.Read_Row (Data, Row_Off, Cols, Out_Vec, Out_Off);
         when G.Quant_Q4_0 => K_Q4_0.Read_Row (Data, Row_Off, Cols, Out_Vec, Out_Off);
         when G.Quant_Q4_1 => K_Q4_1.Read_Row (Data, Row_Off, Cols, Out_Vec, Out_Off);
         when G.Quant_Q5_0 => K_Q5_0.Read_Row (Data, Row_Off, Cols, Out_Vec, Out_Off);
         when G.Quant_Q5_1 => K_Q5_1.Read_Row (Data, Row_Off, Cols, Out_Vec, Out_Off);
         when G.Quant_Q8_0 => K_Q8_0.Read_Row (Data, Row_Off, Cols, Out_Vec, Out_Off);
         when G.Quant_Q2_K => K_Q2_K.Read_Row (Data, Row_Off, Cols, Out_Vec, Out_Off);
         when G.Quant_Q3_K => K_Q3_K.Read_Row (Data, Row_Off, Cols, Out_Vec, Out_Off);
         when G.Quant_Q4_K => K_Q4_K.Read_Row (Data, Row_Off, Cols, Out_Vec, Out_Off);
         when G.Quant_Q5_K => K_Q5_K.Read_Row (Data, Row_Off, Cols, Out_Vec, Out_Off);
         when G.Quant_Q6_K => K_Q6_K.Read_Row (Data, Row_Off, Cols, Out_Vec, Out_Off);
      end case;
   end Read_Row;

   procedure Compute_MatVec_Range
     (Data      : Byte_Array;
      Base_Off  : Byte_Offset;
      Quant     : G.GGML_Quant_Type;
      Stride    : Row_Stride_Bytes;
      Cols      : Positive;
      Row_First : Natural;
      Row_Last  : Natural;
      X_F32     : Float_Array;
      X_Q8      : Q8_Act_Array;
      X_Q8K     : Q8K_Act_Array;
      Y         : in out Float_Array)
   is
   begin
      if Row_First > Row_Last then
         return;
      end if;

      case Quant is
         when G.Quant_F32  => K_F32.MatVec_Range  (Data, Base_Off, Stride, Cols, Row_First, Row_Last, X_F32, Y);
         when G.Quant_F16  => K_F16.MatVec_Range  (Data, Base_Off, Stride, Cols, Row_First, Row_Last, X_F32, Y);
         when G.Quant_BF16 => K_BF16.MatVec_Range (Data, Base_Off, Stride, Cols, Row_First, Row_Last, X_F32, Y);
         when G.Quant_Q4_0 => K_Q4_0.MatVec_Range (Data, Base_Off, Stride, Cols, Row_First, Row_Last, X_Q8, Y);
         when G.Quant_Q4_1 => K_Q4_1.MatVec_Range (Data, Base_Off, Stride, Cols, Row_First, Row_Last, X_Q8, Y);
         when G.Quant_Q5_0 => K_Q5_0.MatVec_Range (Data, Base_Off, Stride, Cols, Row_First, Row_Last, X_Q8, Y);
         when G.Quant_Q5_1 => K_Q5_1.MatVec_Range (Data, Base_Off, Stride, Cols, Row_First, Row_Last, X_Q8, Y);
         when G.Quant_Q8_0 => K_Q8_0.MatVec_Range (Data, Base_Off, Stride, Cols, Row_First, Row_Last, X_Q8, Y);
         when G.Quant_Q2_K => K_Q2_K.MatVec_Range (Data, Base_Off, Stride, Cols, Row_First, Row_Last, X_Q8K, Y);
         when G.Quant_Q3_K => K_Q3_K.MatVec_Range (Data, Base_Off, Stride, Cols, Row_First, Row_Last, X_Q8K, Y);
         when G.Quant_Q4_K => K_Q4_K.MatVec_Range (Data, Base_Off, Stride, Cols, Row_First, Row_Last, X_Q8K, Y);
         when G.Quant_Q5_K => K_Q5_K.MatVec_Range (Data, Base_Off, Stride, Cols, Row_First, Row_Last, X_Q8K, Y);
         when G.Quant_Q6_K => K_Q6_K.MatVec_Range (Data, Base_Off, Stride, Cols, Row_First, Row_Last, X_Q8K, Y);
      end case;
   end Compute_MatVec_Range;

   procedure Compute_MatMat_Range
     (Data      : Byte_Array;
      Base_Off  : Byte_Offset;
      Quant     : G.GGML_Quant_Type;
      Stride    : Row_Stride_Bytes;
      Cols      : Positive;
      Row_First : Natural;
      Row_Last  : Natural;
      B_Count   : Batch_Count;
      X_F32     : Float_Array;
      X_Q8      : Q8_Act_Array;
      X_Q8K     : Q8K_Act_Array;
      Y_Stride  : Positive;
      Y         : in out Float_Array)
   is
   begin
      if Row_First > Row_Last then
         return;
      end if;

      case Quant is
         when G.Quant_F32  => K_F32.MatMat_Range  (Data, Base_Off, Stride, Cols, Row_First, Row_Last, B_Count, X_F32, Y_Stride, Y);
         when G.Quant_F16  => K_F16.MatMat_Range  (Data, Base_Off, Stride, Cols, Row_First, Row_Last, B_Count, X_F32, Y_Stride, Y);
         when G.Quant_BF16 => K_BF16.MatMat_Range (Data, Base_Off, Stride, Cols, Row_First, Row_Last, B_Count, X_F32, Y_Stride, Y);
         when G.Quant_Q4_0 => K_Q4_0.MatMat_Range (Data, Base_Off, Stride, Cols, Row_First, Row_Last, B_Count, X_Q8,  Y_Stride, Y);
         when G.Quant_Q4_1 => K_Q4_1.MatMat_Range (Data, Base_Off, Stride, Cols, Row_First, Row_Last, B_Count, X_Q8,  Y_Stride, Y);
         when G.Quant_Q5_0 => K_Q5_0.MatMat_Range (Data, Base_Off, Stride, Cols, Row_First, Row_Last, B_Count, X_Q8,  Y_Stride, Y);
         when G.Quant_Q5_1 => K_Q5_1.MatMat_Range (Data, Base_Off, Stride, Cols, Row_First, Row_Last, B_Count, X_Q8,  Y_Stride, Y);
         when G.Quant_Q8_0 => MatMat_Q8_0         (Data, Base_Off, Stride, Cols, Row_First, Row_Last, B_Count, X_Q8,  Y_Stride, Y);
         when G.Quant_Q2_K => K_Q2_K.MatMat_Range (Data, Base_Off, Stride, Cols, Row_First, Row_Last, B_Count, X_Q8K, Y_Stride, Y);
         when G.Quant_Q3_K => K_Q3_K.MatMat_Range (Data, Base_Off, Stride, Cols, Row_First, Row_Last, B_Count, X_Q8K, Y_Stride, Y);
         when G.Quant_Q4_K => MatMat_Q4_K         (Data, Base_Off, Stride, Cols, Row_First, Row_Last, B_Count, X_Q8K, Y_Stride, Y);
         when G.Quant_Q5_K => K_Q5_K.MatMat_Range (Data, Base_Off, Stride, Cols, Row_First, Row_Last, B_Count, X_Q8K, Y_Stride, Y);
         when G.Quant_Q6_K => MatMat_Q6_K         (Data, Base_Off, Stride, Cols, Row_First, Row_Last, B_Count, X_Q8K, Y_Stride, Y);
      end case;
   end Compute_MatMat_Range;

begin
   Init_F16_LUT;
end Models.Quant_Kernels;
