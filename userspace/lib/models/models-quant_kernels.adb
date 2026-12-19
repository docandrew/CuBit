-------------------------------------------------------------------------------
--  CuBit Models Prototype
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Ada-generic implementation of all 13 GGUF quantization formats.
-------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Unchecked_Conversion;

package body Models.Quant_Kernels is
   package G renames Models.GGUF;

   function U32_To_Float is new Ada.Unchecked_Conversion (Unsigned_32, Float);
   function Byte_To_I8   is new Ada.Unchecked_Conversion (Byte, Integer_8);

   --  Precomputed 65,536-entry IEEE-754 F16 -> F32 LUT (256 KiB).
   type F16_Table is array (Unsigned_16) of Float;
   F16_LUT : F16_Table;

   procedure Init_F16_LUT is
   begin
      for Bits in Unsigned_16 loop
         declare
            Sign : constant Unsigned_32 := Shift_Left (Unsigned_32 (Shift_Right (Bits, 15)), 31);
            Exp  : constant Unsigned_32 := Unsigned_32 (Shift_Right (Bits, 10) and 16#1F#);
            Frac : constant Unsigned_32 := Unsigned_32 (Bits and 16#3FF#);
            F32  : Unsigned_32;
         begin
            if Exp = 0 then
               if Frac = 0 then
                  F16_LUT (Bits) := U32_To_Float (Sign);
               else
                  declare
                     Val : constant Float := Float (Frac) * (2.0 ** (-24));
                  begin
                     F16_LUT (Bits) := (if Sign /= 0 then -Val else Val);
                  end;
               end if;
            elsif Exp = 31 then
               F32 := Sign or 16#7F80_0000# or Shift_Left (Frac, 13);
               F16_LUT (Bits) := U32_To_Float (F32);
            else
               F32 := Sign or Shift_Left (Exp + 112, 23) or Shift_Left (Frac, 13);
               F16_LUT (Bits) := U32_To_Float (F32);
            end if;
         end;
      end loop;
   end Init_F16_LUT;

   function F16_To_F32 (Bits : Unsigned_16) return Float is
     (F16_LUT (Bits));

   function BF16_To_F32 (Bits : Unsigned_16) return Float is
     (U32_To_Float (Shift_Left (Unsigned_32 (Bits), 16)));

   function Read_U16_LE (Data : Byte_Array; Off : Natural) return Unsigned_16 is
     (Unsigned_16 (Data (Off))
      or Shift_Left (Unsigned_16 (Data (Off + 1)), 8))
   with Inline;

   function Read_U32_LE (Data : Byte_Array; Off : Natural) return Unsigned_32 is
     (Unsigned_32 (Data (Off))
      or Shift_Left (Unsigned_32 (Data (Off + 1)), 8)
      or Shift_Left (Unsigned_32 (Data (Off + 2)), 16)
      or Shift_Left (Unsigned_32 (Data (Off + 3)), 24))
   with Inline;

   function Read_F32_LE (Data : Byte_Array; Off : Natural) return Float is
     (U32_To_Float (Read_U32_LE (Data, Off)))
   with Inline;

   function Row_Byte_Stride (Q : G.GGML_Quant_Type; Cols : Positive) return Natural is
     ((Cols / G.Block_Elements_Of (Q)) * G.Block_Bytes_Of (Q));

   procedure Quantize_Vector_Q8_0
     (X    : Float_Array;
      Cols : Positive;
      X_Q8 : in out Q8_Act_Array)
   is
      N_Blocks : constant Natural := Cols / 32;
   begin
      for B in 0 .. N_Blocks - 1 loop
         declare
            Base    : constant Natural := B * 32;
            Amax    : Float := 0.0;
            Scale   : Float;
            Inv_S   : Float;
            Sum_Lo  : Integer_32 := 0;
            Sum_Hi  : Integer_32 := 0;
         begin
            for J in 0 .. 31 loop
               declare
                  A : constant Float := abs X (Base + J);
               begin
                  if A > Amax then
                     Amax := A;
                  end if;
               end;
            end loop;

            Scale := Amax / 127.0;
            X_Q8 (B).Scale := Scale;
            if Scale > 0.0 then
               Inv_S := 1.0 / Scale;
               for J in 0 .. 15 loop
                  declare
                     V : constant Integer_8 :=
                       Integer_8 (Integer (Float'Rounding (X (Base + J) * Inv_S)));
                  begin
                     X_Q8 (B).Q (J)   := V;
                     X_Q8 (B).Q16 (J) := Integer_16 (V);
                     Sum_Lo := Sum_Lo + Integer_32 (V);
                  end;
               end loop;
               for J in 16 .. 31 loop
                  declare
                     V : constant Integer_8 :=
                       Integer_8 (Integer (Float'Rounding (X (Base + J) * Inv_S)));
                  begin
                     X_Q8 (B).Q (J)   := V;
                     X_Q8 (B).Q16 (J) := Integer_16 (V);
                     Sum_Hi := Sum_Hi + Integer_32 (V);
                  end;
               end loop;
               X_Q8 (B).BSum_Lo := Sum_Lo;
               X_Q8 (B).BSum_Hi := Sum_Hi;
               X_Q8 (B).BSum    := Sum_Lo + Sum_Hi;
            else
               X_Q8 (B).Q       := [others => 0];
               X_Q8 (B).Q16     := [others => 0];
               X_Q8 (B).BSum_Lo := 0;
               X_Q8 (B).BSum_Hi := 0;
               X_Q8 (B).BSum    := 0;
            end if;
         end;
      end loop;
   end Quantize_Vector_Q8_0;

   procedure Quantize_Vector_Q8_K
     (X     : Float_Array;
      Cols  : Positive;
      X_Q8K : in out Q8K_Act_Array)
   is
      N_Blocks : constant Natural := Cols / 256;
   begin
      for B in 0 .. N_Blocks - 1 loop
         declare
            Base  : constant Natural := B * 256;
            Amax  : Float := 0.0;
            Scale : Float;
            Inv_S : Float;
         begin
            for J in 0 .. 255 loop
               declare
                  A : constant Float := abs X (Base + J);
               begin
                  if A > Amax then
                     Amax := A;
                  end if;
               end;
            end loop;

            Scale := Amax / 127.0;
            X_Q8K (B).Scale := Scale;
            if Scale > 0.0 then
               Inv_S := 1.0 / Scale;
               for G in 0 .. 7 loop
                  declare
                     S_Lo : Integer_32 := 0;
                     S_Hi : Integer_32 := 0;
                     G32  : constant Natural := G * 32;
                  begin
                     for J in 0 .. 15 loop
                        declare
                           V : constant Integer_16 :=
                             Integer_16 (Integer (Float'Rounding (X (Base + G32 + J) * Inv_S)));
                        begin
                           X_Q8K (B).Q16 (G32 + J) := V;
                           S_Lo := S_Lo + Integer_32 (V);
                        end;
                     end loop;
                     for J in 16 .. 31 loop
                        declare
                           V : constant Integer_16 :=
                             Integer_16 (Integer (Float'Rounding (X (Base + G32 + J) * Inv_S)));
                        begin
                           X_Q8K (B).Q16 (G32 + J) := V;
                           S_Hi := S_Hi + Integer_32 (V);
                        end;
                     end loop;
                     X_Q8K (B).BSum16 (G * 2)     := S_Lo;
                     X_Q8K (B).BSum16 (G * 2 + 1) := S_Hi;
                     X_Q8K (B).BSum32 (G)         := S_Lo + S_Hi;
                  end;
               end loop;
            else
               X_Q8K (B).Q16    := [others => 0];
               X_Q8K (B).BSum16 := [others => 0];
               X_Q8K (B).BSum32 := [others => 0];
            end if;
         end;
      end loop;
   end Quantize_Vector_Q8_K;

   ---------------------------------------------------------------------------
   --  ADA GENERIC #1: Element-wise scalar formats (F32, F16, BF16)
   ---------------------------------------------------------------------------
   generic
      Elem_Bytes : Positive;
      with function Load_Elem (Data : Byte_Array; Off : Natural) return Float;
   package Generic_Scalar_Quant is
      procedure Read_Row
        (Data    : Byte_Array;
         Row_Off : Natural;
         Cols    : Positive;
         Out_Vec : out Float_Array) with Inline;

      procedure MatVec_Range
        (Data      : Byte_Array;
         Base_Off  : Natural;
         Stride    : Natural;
         Cols      : Positive;
         Row_First : Natural;
         Row_Last  : Natural;
         X         : Float_Array;
         Y         : in out Float_Array);
   end Generic_Scalar_Quant;

   package body Generic_Scalar_Quant is
      procedure Read_Row
        (Data    : Byte_Array;
         Row_Off : Natural;
         Cols    : Positive;
         Out_Vec : out Float_Array)
      is
      begin
         for C in 0 .. Cols - 1 loop
            Out_Vec (C) := Load_Elem (Data, Row_Off + C * Elem_Bytes);
         end loop;
      end Read_Row;

      procedure MatVec_Range
        (Data      : Byte_Array;
         Base_Off  : Natural;
         Stride    : Natural;
         Cols      : Positive;
         Row_First : Natural;
         Row_Last  : Natural;
         X         : Float_Array;
         Y         : in out Float_Array)
      is
         R : Natural := Row_First;
      begin
         while R + 1 <= Row_Last loop
            declare
               Off0 : constant Natural := Base_Off + R * Stride;
               Off1 : constant Natural := Off0 + Stride;
               Sum0 : Float := 0.0;
               Sum1 : Float := 0.0;
            begin
               for C in 0 .. Cols - 1 loop
                  declare
                     XV : constant Float := X (C);
                  begin
                     Sum0 := Sum0 + Load_Elem (Data, Off0 + C * Elem_Bytes) * XV;
                     Sum1 := Sum1 + Load_Elem (Data, Off1 + C * Elem_Bytes) * XV;
                  end;
               end loop;
               Y (R)     := Sum0;
               Y (R + 1) := Sum1;
            end;
            R := R + 2;
         end loop;

         if R <= Row_Last then
            declare
               Off0 : constant Natural := Base_Off + R * Stride;
               Sum0 : Float := 0.0;
            begin
               for C in 0 .. Cols - 1 loop
                  Sum0 := Sum0 + Load_Elem (Data, Off0 + C * Elem_Bytes) * X (C);
               end loop;
               Y (R) := Sum0;
            end;
         end if;
      end MatVec_Range;
   end Generic_Scalar_Quant;

   ---------------------------------------------------------------------------
   --  ADA GENERIC #2: Block-quantized formats (Q4_0..Q8_0, Q2_K..Q6_K)
   --  Every format implements ONLY Block_Dot_Q8 and Block_Dequant; GNAT
   --  monomorphizes 2-row-unrolled MatVec_Range + Read_Row for all 10 formats!
   ---------------------------------------------------------------------------
   generic
      Block_Elems : Positive;
      Block_Bytes : Positive;
      with function Block_Dot_Q8
        (Data  : Byte_Array;
         B_Off : Natural;
         XQ    : Q8_Act_Array;
         X_Blk : Natural) return Float;
      with procedure Block_Dequant
        (Data    : Byte_Array;
         B_Off   : Natural;
         Out_Vec : in out Float_Array;
         Out_Off : Natural);
   package Generic_Block_Quant is
      procedure Read_Row
        (Data    : Byte_Array;
         Row_Off : Natural;
         Cols    : Positive;
         Out_Vec : out Float_Array);

      procedure MatVec_Range
        (Data      : Byte_Array;
         Base_Off  : Natural;
         Stride    : Natural;
         Cols      : Positive;
         Row_First : Natural;
         Row_Last  : Natural;
         XQ        : Q8_Act_Array;
         Y         : in out Float_Array);
   end Generic_Block_Quant;

   package body Generic_Block_Quant is
      Q8_Blocks_Per_Block : constant Positive := Block_Elems / 32;

      procedure Read_Row
        (Data    : Byte_Array;
         Row_Off : Natural;
         Cols    : Positive;
         Out_Vec : out Float_Array)
      is
         N_Blocks : constant Natural := Cols / Block_Elems;
      begin
         for B in 0 .. N_Blocks - 1 loop
            Block_Dequant
              (Data, Row_Off + B * Block_Bytes, Out_Vec, B * Block_Elems);
         end loop;
      end Read_Row;

      procedure MatVec_Range
        (Data      : Byte_Array;
         Base_Off  : Natural;
         Stride    : Natural;
         Cols      : Positive;
         Row_First : Natural;
         Row_Last  : Natural;
         XQ        : Q8_Act_Array;
         Y         : in out Float_Array)
      is
         N_Blocks : constant Natural := Cols / Block_Elems;
         R        : Natural := Row_First;
      begin
         --  4-row unrolled MatVec: shares XQ(B) in L1/registers across 4 rows
         --  and exposes 4 independent accumulator chains to the OoO pipeline.
         while R + 3 <= Row_Last loop
            declare
               Off0 : constant Natural := Base_Off + R * Stride;
               Off1 : constant Natural := Off0 + Stride;
               Off2 : constant Natural := Off1 + Stride;
               Off3 : constant Natural := Off2 + Stride;
               Sum0, Sum1, Sum2, Sum3 : Float := 0.0;
            begin
               for B in 0 .. N_Blocks - 1 loop
                  declare
                     X_Blk : constant Natural := B * Q8_Blocks_Per_Block;
                     B_Off : constant Natural := B * Block_Bytes;
                  begin
                     Sum0 := Sum0 + Block_Dot_Q8 (Data, Off0 + B_Off, XQ, X_Blk);
                     Sum1 := Sum1 + Block_Dot_Q8 (Data, Off1 + B_Off, XQ, X_Blk);
                     Sum2 := Sum2 + Block_Dot_Q8 (Data, Off2 + B_Off, XQ, X_Blk);
                     Sum3 := Sum3 + Block_Dot_Q8 (Data, Off3 + B_Off, XQ, X_Blk);
                  end;
               end loop;
               Y (R)     := Sum0;
               Y (R + 1) := Sum1;
               Y (R + 2) := Sum2;
               Y (R + 3) := Sum3;
            end;
            R := R + 4;
         end loop;

         while R + 1 <= Row_Last loop
            declare
               Off0 : constant Natural := Base_Off + R * Stride;
               Off1 : constant Natural := Off0 + Stride;
               Sum0 : Float := 0.0;
               Sum1 : Float := 0.0;
            begin
               for B in 0 .. N_Blocks - 1 loop
                  declare
                     X_Blk : constant Natural := B * Q8_Blocks_Per_Block;
                     B_Off : constant Natural := B * Block_Bytes;
                  begin
                     Sum0 := Sum0 + Block_Dot_Q8 (Data, Off0 + B_Off, XQ, X_Blk);
                     Sum1 := Sum1 + Block_Dot_Q8 (Data, Off1 + B_Off, XQ, X_Blk);
                  end;
               end loop;
               Y (R)     := Sum0;
               Y (R + 1) := Sum1;
            end;
            R := R + 2;
         end loop;

         if R <= Row_Last then
            declare
               Off0 : constant Natural := Base_Off + R * Stride;
               Sum0 : Float := 0.0;
            begin
               for B in 0 .. N_Blocks - 1 loop
                  Sum0 := Sum0 + Block_Dot_Q8
                    (Data, Off0 + B * Block_Bytes, XQ, B * Q8_Blocks_Per_Block);
               end loop;
               Y (R) := Sum0;
            end;
         end if;
      end MatVec_Range;
   end Generic_Block_Quant;

   ---------------------------------------------------------------------------
   --  ADA GENERIC #3: 256-element K-quant super-blocks (Q2_K..Q6_K)
   --  Uses Q8_K super-block activations (1 Float scale / 256 elems) + 4-row
   --  output blocking for portable SIMD throughput without intrinsics.
   ---------------------------------------------------------------------------
   generic
      Block_Bytes : Positive;
      with function SuperBlock_Dot_Q8K
        (Data  : Byte_Array;
         B_Off : Natural;
         XQ    : Q8K_Activation_Block) return Float;
      with procedure SuperBlock_Dequant
        (Data    : Byte_Array;
         B_Off   : Natural;
         Out_Vec : in out Float_Array;
         Out_Off : Natural);
   package Generic_SuperBlock_Quant is
      procedure Read_Row
        (Data    : Byte_Array;
         Row_Off : Natural;
         Cols    : Positive;
         Out_Vec : out Float_Array);

      procedure MatVec_Range
        (Data      : Byte_Array;
         Base_Off  : Natural;
         Stride    : Natural;
         Cols      : Positive;
         Row_First : Natural;
         Row_Last  : Natural;
         XQK       : Q8K_Act_Array;
         Y         : in out Float_Array);
   end Generic_SuperBlock_Quant;

   package body Generic_SuperBlock_Quant is
      procedure Read_Row
        (Data    : Byte_Array;
         Row_Off : Natural;
         Cols    : Positive;
         Out_Vec : out Float_Array)
      is
         N_Blocks : constant Natural := Cols / 256;
      begin
         for B in 0 .. N_Blocks - 1 loop
            SuperBlock_Dequant
              (Data, Row_Off + B * Block_Bytes, Out_Vec, B * 256);
         end loop;
      end Read_Row;

      procedure MatVec_Range
        (Data      : Byte_Array;
         Base_Off  : Natural;
         Stride    : Natural;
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
         while R + 1 <= Row_Last loop
            declare
               Off0 : constant Natural := Base_Off + R * Stride;
               Off1 : constant Natural := Off0 + Stride;
               Sum0 : Float := 0.0;
               Sum1 : Float := 0.0;
            begin
               for B in 0 .. N_Blocks - 1 loop
                  declare
                     B_Off : constant Natural := B * Block_Bytes;
                  begin
                     Sum0 := Sum0 + SuperBlock_Dot_Q8K (Data, Off0 + B_Off, XQK (B));
                     Sum1 := Sum1 + SuperBlock_Dot_Q8K (Data, Off1 + B_Off, XQK (B));
                  end;
               end loop;
               Y (R)     := Sum0;
               Y (R + 1) := Sum1;
            end;
            R := R + 2;
         end loop;

         if R <= Row_Last then
            declare
               Off0 : constant Natural := Base_Off + R * Stride;
               Sum0 : Float := 0.0;
            begin
               for B in 0 .. N_Blocks - 1 loop
                  Sum0 := Sum0 + SuperBlock_Dot_Q8K (Data, Off0 + B * Block_Bytes, XQK (B));
               end loop;
               Y (R) := Sum0;
            end;
         end if;
      end MatVec_Range;
   end Generic_SuperBlock_Quant;

   ---------------------------------------------------------------------------
   --  Scalar Instantiations: F32, F16, BF16
   ---------------------------------------------------------------------------
   function Load_F16  (Data : Byte_Array; Off : Natural) return Float is
     (F16_LUT (Read_U16_LE (Data, Off))) with Inline;
   function Load_BF16 (Data : Byte_Array; Off : Natural) return Float is
     (BF16_To_F32 (Read_U16_LE (Data, Off))) with Inline;

   package K_F32  is new Generic_Scalar_Quant (4, Read_F32_LE);
   package K_F16  is new Generic_Scalar_Quant (2, Load_F16);
   package K_BF16 is new Generic_Scalar_Quant (2, Load_BF16);

   ---------------------------------------------------------------------------
   --  Legacy 32-element Block Quants: Q4_0, Q4_1, Q5_0, Q5_1, Q8_0
   ---------------------------------------------------------------------------

   --  Q4_0 (32 elems, 18 B): d:f16 (0..1), qs[16] (2..17)
   function Dot_Q4_0 (Data : Byte_Array; B_Off : Natural; XQ : Q8_Act_Array; X_Blk : Natural) return Float
   with Inline is
      D   : constant Float := F16_LUT (Read_U16_LE (Data, B_Off));
      XS  : constant Float := XQ (X_Blk).Scale;
      Acc : Integer_32 := 0;
   begin
      for J in 0 .. 15 loop
         declare
            P  : constant Byte := Data (B_Off + 2 + J);
            Lo : constant Integer_32 := Integer_32 (P and 16#0F#) - 8;
            Hi : constant Integer_32 := Integer_32 (Shift_Right (P, 4)) - 8;
         begin
            Acc := Acc + Lo * Integer_32 (XQ (X_Blk).Q (J))
                       + Hi * Integer_32 (XQ (X_Blk).Q (16 + J));
         end;
      end loop;
      return (D * XS) * Float (Acc);
   end Dot_Q4_0;

   procedure Dequant_Q4_0 (Data : Byte_Array; B_Off : Natural; Out_Vec : in out Float_Array; Out_Off : Natural)
   with Inline is
      D : constant Float := F16_LUT (Read_U16_LE (Data, B_Off));
   begin
      for J in 0 .. 15 loop
         declare
            P : constant Byte := Data (B_Off + 2 + J);
         begin
            Out_Vec (Out_Off + J)      := D * Float (Integer (P and 16#0F#) - 8);
            Out_Vec (Out_Off + 16 + J) := D * Float (Integer (Shift_Right (P, 4)) - 8);
         end;
      end loop;
   end Dequant_Q4_0;

   --  Q4_1 (32 elems, 20 B): d:f16 (0..1), m:f16 (2..3), qs[16] (4..19)
   function Dot_Q4_1 (Data : Byte_Array; B_Off : Natural; XQ : Q8_Act_Array; X_Blk : Natural) return Float
   with Inline is
      D   : constant Float := F16_LUT (Read_U16_LE (Data, B_Off));
      M   : constant Float := F16_LUT (Read_U16_LE (Data, B_Off + 2));
      XS  : constant Float := XQ (X_Blk).Scale;
      Acc : Integer_32 := 0;
   begin
      for J in 0 .. 15 loop
         declare
            P  : constant Byte := Data (B_Off + 4 + J);
            Lo : constant Integer_32 := Integer_32 (P and 16#0F#);
            Hi : constant Integer_32 := Integer_32 (Shift_Right (P, 4));
         begin
            Acc := Acc + Lo * Integer_32 (XQ (X_Blk).Q (J))
                       + Hi * Integer_32 (XQ (X_Blk).Q (16 + J));
         end;
      end loop;
      return XS * (D * Float (Acc) + M * Float (XQ (X_Blk).BSum));
   end Dot_Q4_1;

   procedure Dequant_Q4_1 (Data : Byte_Array; B_Off : Natural; Out_Vec : in out Float_Array; Out_Off : Natural)
   with Inline is
      D : constant Float := F16_LUT (Read_U16_LE (Data, B_Off));
      M : constant Float := F16_LUT (Read_U16_LE (Data, B_Off + 2));
   begin
      for J in 0 .. 15 loop
         declare
            P : constant Byte := Data (B_Off + 4 + J);
         begin
            Out_Vec (Out_Off + J)      := D * Float (P and 16#0F#) + M;
            Out_Vec (Out_Off + 16 + J) := D * Float (Shift_Right (P, 4)) + M;
         end;
      end loop;
   end Dequant_Q4_1;

   --  Q5_0 (32 elems, 22 B): d:f16 (0..1), qh:u32 (2..5), qs[16] (6..21)
   function Dot_Q5_0 (Data : Byte_Array; B_Off : Natural; XQ : Q8_Act_Array; X_Blk : Natural) return Float
   with Inline is
      D   : constant Float := F16_LUT (Read_U16_LE (Data, B_Off));
      QH  : constant Unsigned_32 := Read_U32_LE (Data, B_Off + 2);
      XS  : constant Float := XQ (X_Blk).Scale;
      Acc : Integer_32 := 0;
   begin
      for J in 0 .. 15 loop
         declare
            P    : constant Byte := Data (B_Off + 6 + J);
            XH_0 : constant Unsigned_32 := Shift_Left (Shift_Right (QH, J) and 1, 4);
            XH_1 : constant Unsigned_32 := Shift_Right (QH, J + 12) and 16#10#;
            Lo   : constant Integer_32 := Integer_32 ((Unsigned_32 (P and 16#0F#) or XH_0)) - 16;
            Hi   : constant Integer_32 := Integer_32 ((Unsigned_32 (Shift_Right (P, 4)) or XH_1)) - 16;
         begin
            Acc := Acc + Lo * Integer_32 (XQ (X_Blk).Q (J))
                       + Hi * Integer_32 (XQ (X_Blk).Q (16 + J));
         end;
      end loop;
      return (D * XS) * Float (Acc);
   end Dot_Q5_0;

   procedure Dequant_Q5_0 (Data : Byte_Array; B_Off : Natural; Out_Vec : in out Float_Array; Out_Off : Natural)
   with Inline is
      D  : constant Float := F16_LUT (Read_U16_LE (Data, B_Off));
      QH : constant Unsigned_32 := Read_U32_LE (Data, B_Off + 2);
   begin
      for J in 0 .. 15 loop
         declare
            P    : constant Byte := Data (B_Off + 6 + J);
            XH_0 : constant Unsigned_32 := Shift_Left (Shift_Right (QH, J) and 1, 4);
            XH_1 : constant Unsigned_32 := Shift_Right (QH, J + 12) and 16#10#;
         begin
            Out_Vec (Out_Off + J)      := D * Float (Integer (Unsigned_32 (P and 16#0F#) or XH_0) - 16);
            Out_Vec (Out_Off + 16 + J) := D * Float (Integer (Unsigned_32 (Shift_Right (P, 4)) or XH_1) - 16);
         end;
      end loop;
   end Dequant_Q5_0;

   --  Q5_1 (32 elems, 24 B): d:f16 (0..1), m:f16 (2..3), qh:u32 (4..7), qs[16] (8..23)
   function Dot_Q5_1 (Data : Byte_Array; B_Off : Natural; XQ : Q8_Act_Array; X_Blk : Natural) return Float
   with Inline is
      D   : constant Float := F16_LUT (Read_U16_LE (Data, B_Off));
      M   : constant Float := F16_LUT (Read_U16_LE (Data, B_Off + 2));
      QH  : constant Unsigned_32 := Read_U32_LE (Data, B_Off + 4);
      XS  : constant Float := XQ (X_Blk).Scale;
      Acc : Integer_32 := 0;
   begin
      for J in 0 .. 15 loop
         declare
            P    : constant Byte := Data (B_Off + 8 + J);
            XH_0 : constant Unsigned_32 := Shift_Left (Shift_Right (QH, J) and 1, 4);
            XH_1 : constant Unsigned_32 := Shift_Right (QH, J + 12) and 16#10#;
            Lo   : constant Integer_32 := Integer_32 (Unsigned_32 (P and 16#0F#) or XH_0);
            Hi   : constant Integer_32 := Integer_32 (Unsigned_32 (Shift_Right (P, 4)) or XH_1);
         begin
            Acc := Acc + Lo * Integer_32 (XQ (X_Blk).Q (J))
                       + Hi * Integer_32 (XQ (X_Blk).Q (16 + J));
         end;
      end loop;
      return XS * (D * Float (Acc) + M * Float (XQ (X_Blk).BSum));
   end Dot_Q5_1;

   procedure Dequant_Q5_1 (Data : Byte_Array; B_Off : Natural; Out_Vec : in out Float_Array; Out_Off : Natural)
   with Inline is
      D  : constant Float := F16_LUT (Read_U16_LE (Data, B_Off));
      M  : constant Float := F16_LUT (Read_U16_LE (Data, B_Off + 2));
      QH : constant Unsigned_32 := Read_U32_LE (Data, B_Off + 4);
   begin
      for J in 0 .. 15 loop
         declare
            P    : constant Byte := Data (B_Off + 8 + J);
            XH_0 : constant Unsigned_32 := Shift_Left (Shift_Right (QH, J) and 1, 4);
            XH_1 : constant Unsigned_32 := Shift_Right (QH, J + 12) and 16#10#;
         begin
            Out_Vec (Out_Off + J)      := D * Float (Unsigned_32 (P and 16#0F#) or XH_0) + M;
            Out_Vec (Out_Off + 16 + J) := D * Float (Unsigned_32 (Shift_Right (P, 4)) or XH_1) + M;
         end;
      end loop;
   end Dequant_Q5_1;

   --  Q8_0 (32 elems, 34 B): d:f16 (0..1), qs[32]:i8 (2..33)
   function Dot_Q8_0 (Data : Byte_Array; B_Off : Natural; XQ : Q8_Act_Array; X_Blk : Natural) return Float
   with Inline_Always is
      D   : constant Float := F16_LUT (Read_U16_LE (Data, B_Off));
      XS  : constant Float := XQ (X_Blk).Scale;
      Acc : Integer_32 := 0;
   begin
      for J in 0 .. 31 loop
         Acc := Acc + Integer_32 (Integer_16 (Byte_To_I8 (Data (B_Off + 2 + J)))
                                  * XQ (X_Blk).Q16 (J));
      end loop;
      return (D * XS) * Float (Acc);
   end Dot_Q8_0;

   procedure Dequant_Q8_0 (Data : Byte_Array; B_Off : Natural; Out_Vec : in out Float_Array; Out_Off : Natural)
   with Inline is
      D : constant Float := F16_LUT (Read_U16_LE (Data, B_Off));
   begin
      for J in 0 .. 31 loop
         Out_Vec (Out_Off + J) := D * Float (Byte_To_I8 (Data (B_Off + 2 + J)));
      end loop;
   end Dequant_Q8_0;

   ---------------------------------------------------------------------------
   --  256-element K-Quants: Q2_K, Q3_K, Q4_K, Q5_K, Q6_K
   ---------------------------------------------------------------------------

   --  Shared scale/min unpacker for Q4_K and Q5_K (j in 0 .. 7).
   procedure Get_Scale_Min_K4
     (J     : Natural;
      Data  : Byte_Array;
      S_Off : Natural;
      Sc    : out Unsigned_8;
      Mn    : out Unsigned_8)
   with Inline is
   begin
      if J < 4 then
         Sc := Data (S_Off + J) and 63;
         Mn := Data (S_Off + J + 4) and 63;
      else
         Sc := (Data (S_Off + J + 4) and 16#0F#)
               or Shift_Left (Shift_Right (Data (S_Off + J - 4), 6), 4);
         Mn := Shift_Right (Data (S_Off + J + 4), 4)
               or Shift_Left (Shift_Right (Data (S_Off + J), 6), 4);
      end if;
   end Get_Scale_Min_K4;

   --  Q2_K (256 elems, 84 B): scales[16] (0..15), qs[64] (16..79), d:f16 (80..81), dmin:f16 (82..83)
   function Dot_Q2_K (Data : Byte_Array; B_Off : Natural; XQ : Q8K_Activation_Block) return Float
   with Inline_Always is
      D       : constant Float := F16_LUT (Read_U16_LE (Data, B_Off + 80));
      DMin    : constant Float := F16_LUT (Read_U16_LE (Data, B_Off + 82));
      Sum_I   : Integer_32 := 0;
      Sum_Min : Integer_32 := 0;
      Is_I    : Natural := 0;
      X_Off   : Natural := 0;
   begin
      for Half in 0 .. 1 loop
         declare
            Q_Base : constant Natural := B_Off + 16 + Half * 32;
         begin
            for G_Shift in 0 .. 3 loop
               declare
                  Sh  : constant Natural := G_Shift * 2;
                  Sc0 : constant Byte := Data (B_Off + Is_I);
                  Sc1 : constant Byte := Data (B_Off + Is_I + 1);
                  A0  : Integer_32 := 0;
                  A1  : Integer_32 := 0;
               begin
                  for L in 0 .. 15 loop
                     A0 := A0 + Integer_32 (Integer_16 (Shift_Right (Data (Q_Base + L), Sh) and 3)
                                            * XQ.Q16 (X_Off + L));
                     A1 := A1 + Integer_32 (Integer_16 (Shift_Right (Data (Q_Base + 16 + L), Sh) and 3)
                                            * XQ.Q16 (X_Off + 16 + L));
                  end loop;
                  Sum_I   := Sum_I   + Integer_32 (Sc0 and 16#0F#) * A0
                                     + Integer_32 (Sc1 and 16#0F#) * A1;
                  Sum_Min := Sum_Min + Integer_32 (Shift_Right (Sc0, 4)) * XQ.BSum16 (Is_I)
                                     + Integer_32 (Shift_Right (Sc1, 4)) * XQ.BSum16 (Is_I + 1);
                  Is_I  := Is_I + 2;
                  X_Off := X_Off + 32;
               end;
            end loop;
         end;
      end loop;
      return XQ.Scale * (D * Float (Sum_I) - DMin * Float (Sum_Min));
   end Dot_Q2_K;

   procedure Dequant_Q2_K (Data : Byte_Array; B_Off : Natural; Out_Vec : in out Float_Array; Out_Off : Natural)
   with Inline is
      D    : constant Float := F16_LUT (Read_U16_LE (Data, B_Off + 80));
      DMin : constant Float := F16_LUT (Read_U16_LE (Data, B_Off + 82));
      Is_I : Natural := 0;
      Y_I  : Natural := Out_Off;
   begin
      for Half in 0 .. 1 loop
         declare
            Q_Base : constant Natural := B_Off + 16 + Half * 32;
         begin
            for G_Shift in 0 .. 3 loop
               declare
                  Sh  : constant Natural := G_Shift * 2;
                  Sc0 : constant Byte := Data (B_Off + Is_I);
                  Sc1 : constant Byte := Data (B_Off + Is_I + 1);
                  DL0 : constant Float := D * Float (Sc0 and 16#0F#);
                  ML0 : constant Float := DMin * Float (Shift_Right (Sc0, 4));
                  DL1 : constant Float := D * Float (Sc1 and 16#0F#);
                  ML1 : constant Float := DMin * Float (Shift_Right (Sc1, 4));
               begin
                  for L in 0 .. 15 loop
                     Out_Vec (Y_I + L) :=
                       DL0 * Float (Shift_Right (Data (Q_Base + L), Sh) and 3) - ML0;
                     Out_Vec (Y_I + 16 + L) :=
                       DL1 * Float (Shift_Right (Data (Q_Base + 16 + L), Sh) and 3) - ML1;
                  end loop;
                  Is_I := Is_I + 2;
                  Y_I  := Y_I + 32;
               end;
            end loop;
         end;
      end loop;
   end Dequant_Q2_K;

   --  Q3_K (256 elems, 110 B): hmask[32] (0..31), qs[64] (32..95), scales[12] (96..107), d:f16 (108..109)
   type Scale16_Array is array (0 .. 15) of Integer_32;

   function Unpack_Q3_K_Scales (Data : Byte_Array; S_Off : Natural) return Scale16_Array
   with Inline is
      KMask1 : constant Unsigned_32 := 16#0303_0303#;
      KMask2 : constant Unsigned_32 := 16#0F0F_0F0F#;
      A0     : constant Unsigned_32 := Read_U32_LE (Data, S_Off);
      A1     : constant Unsigned_32 := Read_U32_LE (Data, S_Off + 4);
      Tmp    : constant Unsigned_32 := Read_U32_LE (Data, S_Off + 8);
      U0     : constant Unsigned_32 := (A0 and KMask2) or Shift_Left (Tmp and KMask1, 4);
      U1     : constant Unsigned_32 := (A1 and KMask2) or Shift_Left (Shift_Right (Tmp, 2) and KMask1, 4);
      U2     : constant Unsigned_32 := (Shift_Right (A0, 4) and KMask2) or Shift_Left (Shift_Right (Tmp, 4) and KMask1, 4);
      U3     : constant Unsigned_32 := (Shift_Right (A1, 4) and KMask2) or Shift_Left (Shift_Right (Tmp, 6) and KMask1, 4);
      Res    : Scale16_Array;
   begin
      for B in 0 .. 3 loop
         declare
            Sh : constant Natural := B * 8;
         begin
            Res (B)      := Integer_32 (Shift_Right (U0, Sh) and 16#FF#) - 32;
            Res (4 + B)  := Integer_32 (Shift_Right (U1, Sh) and 16#FF#) - 32;
            Res (8 + B)  := Integer_32 (Shift_Right (U2, Sh) and 16#FF#) - 32;
            Res (12 + B) := Integer_32 (Shift_Right (U3, Sh) and 16#FF#) - 32;
         end;
      end loop;
      return Res;
   end Unpack_Q3_K_Scales;

   function Dot_Q3_K (Data : Byte_Array; B_Off : Natural; XQ : Q8K_Activation_Block) return Float
   with Inline_Always is
      D      : constant Float := F16_LUT (Read_U16_LE (Data, B_Off + 108));
      Sc     : constant Scale16_Array := Unpack_Q3_K_Scales (Data, B_Off + 96);
      Sum_I  : Integer_32 := 0;
      Is_I   : Natural := 0;
      M_Bit  : Byte := 1;
      X_Off  : Natural := 0;
   begin
      for Half in 0 .. 1 loop
         declare
            Q_Base : constant Natural := B_Off + 32 + Half * 32;
         begin
            for G_Shift in 0 .. 3 loop
               declare
                  Sh : constant Natural := G_Shift * 2;
                  A0 : Integer_32 := 0;
                  A1 : Integer_32 := 0;
               begin
                  for L in 0 .. 15 loop
                     declare
                        Q0 : constant Integer_16 :=
                          Integer_16 (Shift_Right (Data (Q_Base + L), Sh) and 3)
                          - (if (Data (B_Off + L) and M_Bit) = 0 then 4 else 0);
                        Q1 : constant Integer_16 :=
                          Integer_16 (Shift_Right (Data (Q_Base + 16 + L), Sh) and 3)
                          - (if (Data (B_Off + 16 + L) and M_Bit) = 0 then 4 else 0);
                     begin
                        A0 := A0 + Integer_32 (Q0 * XQ.Q16 (X_Off + L));
                        A1 := A1 + Integer_32 (Q1 * XQ.Q16 (X_Off + 16 + L));
                     end;
                  end loop;
                  Sum_I := Sum_I + Sc (Is_I) * A0 + Sc (Is_I + 1) * A1;
                  M_Bit := Shift_Left (M_Bit, 1);
                  Is_I  := Is_I + 2;
                  X_Off := X_Off + 32;
               end;
            end loop;
         end;
      end loop;
      return (D * XQ.Scale) * Float (Sum_I);
   end Dot_Q3_K;

   procedure Dequant_Q3_K (Data : Byte_Array; B_Off : Natural; Out_Vec : in out Float_Array; Out_Off : Natural)
   with Inline is
      D     : constant Float := F16_LUT (Read_U16_LE (Data, B_Off + 108));
      Sc    : constant Scale16_Array := Unpack_Q3_K_Scales (Data, B_Off + 96);
      Is_I  : Natural := 0;
      M_Bit : Byte := 1;
      Y_I   : Natural := Out_Off;
   begin
      for Half in 0 .. 1 loop
         declare
            Q_Base : constant Natural := B_Off + 32 + Half * 32;
         begin
            for G_Shift in 0 .. 3 loop
               declare
                  Sh  : constant Natural := G_Shift * 2;
                  DL0 : constant Float := D * Float (Sc (Is_I));
                  DL1 : constant Float := D * Float (Sc (Is_I + 1));
               begin
                  for L in 0 .. 15 loop
                     declare
                        Q0 : constant Integer :=
                          Integer (Shift_Right (Data (Q_Base + L), Sh) and 3)
                          - (if (Data (B_Off + L) and M_Bit) = 0 then 4 else 0);
                        Q1 : constant Integer :=
                          Integer (Shift_Right (Data (Q_Base + 16 + L), Sh) and 3)
                          - (if (Data (B_Off + 16 + L) and M_Bit) = 0 then 4 else 0);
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
   --  Branchless scale unpack + pure-integer Q8_K dot (1 float mul per 256 elems!)
   function Dot_Q4_K (Data : Byte_Array; B_Off : Natural; XQ : Q8K_Activation_Block) return Float
   with Inline_Always is
      D    : constant Float := F16_LUT (Read_U16_LE (Data, B_Off));
      DMin : constant Float := F16_LUT (Read_U16_LE (Data, B_Off + 2));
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
      Sc   : constant array (0 .. 7) of Byte :=
        [0 => S0 and 63,
         1 => S1 and 63,
         2 => S2 and 63,
         3 => S3 and 63,
         4 => (S8  and 16#0F#) or Shift_Left (Shift_Right (S0, 6), 4),
         5 => (S9  and 16#0F#) or Shift_Left (Shift_Right (S1, 6), 4),
         6 => (S10 and 16#0F#) or Shift_Left (Shift_Right (S2, 6), 4),
         7 => (S11 and 16#0F#) or Shift_Left (Shift_Right (S3, 6), 4)];
      Mn   : constant array (0 .. 7) of Byte :=
        [0 => S4 and 63,
         1 => S5 and 63,
         2 => S6 and 63,
         3 => S7 and 63,
         4 => Shift_Right (S8,  4) or Shift_Left (Shift_Right (S4, 6), 4),
         5 => Shift_Right (S9,  4) or Shift_Left (Shift_Right (S5, 6), 4),
         6 => Shift_Right (S10, 4) or Shift_Left (Shift_Right (S6, 6), 4),
         7 => Shift_Right (S11, 4) or Shift_Left (Shift_Right (S7, 6), 4)];
      Sum_I   : Integer_32 := 0;
      Sum_Min : Integer_32 := 0;
   begin
      for G_Idx in 0 .. 3 loop
         declare
            Is0    : constant Natural := G_Idx * 2;
            Is1    : constant Natural := Is0 + 1;
            Q_Base : constant Natural := B_Off + 16 + G_Idx * 32;
            X_Base : constant Natural := G_Idx * 64;
            Acc0   : Integer_32 := 0;
            Acc1   : Integer_32 := 0;
         begin
            for L in 0 .. 31 loop
               declare
                  P : constant Byte := Data (Q_Base + L);
               begin
                  Acc0 := Acc0 + Integer_32 (Integer_16 (P and 16#0F#) * XQ.Q16 (X_Base + L));
                  Acc1 := Acc1 + Integer_32 (Integer_16 (Shift_Right (P, 4)) * XQ.Q16 (X_Base + 32 + L));
               end;
            end loop;
            Sum_I   := Sum_I   + Integer_32 (Sc (Is0)) * Acc0
                               + Integer_32 (Sc (Is1)) * Acc1;
            Sum_Min := Sum_Min + Integer_32 (Mn (Is0)) * XQ.BSum32 (Is0)
                               + Integer_32 (Mn (Is1)) * XQ.BSum32 (Is1);
         end;
      end loop;
      return XQ.Scale * (D * Float (Sum_I) - DMin * Float (Sum_Min));
   end Dot_Q4_K;

   procedure Dequant_Q4_K (Data : Byte_Array; B_Off : Natural; Out_Vec : in out Float_Array; Out_Off : Natural)
   with Inline is
      D    : constant Float := F16_LUT (Read_U16_LE (Data, B_Off));
      DMin : constant Float := F16_LUT (Read_U16_LE (Data, B_Off + 2));
   begin
      for G_Idx in 0 .. 3 loop
         declare
            Is0    : constant Natural := G_Idx * 2;
            Q_Base : constant Natural := B_Off + 16 + G_Idx * 32;
            Y_Base : constant Natural := Out_Off + G_Idx * 64;
            Sc0, Mn0, Sc1, Mn1 : Byte;
            D0, M0, D1, M1 : Float;
         begin
            Get_Scale_Min_K4 (Is0, Data, B_Off + 4, Sc0, Mn0);
            Get_Scale_Min_K4 (Is0 + 1, Data, B_Off + 4, Sc1, Mn1);
            D0 := D * Float (Sc0);     M0 := DMin * Float (Mn0);
            D1 := D * Float (Sc1);     M1 := DMin * Float (Mn1);
            for L in 0 .. 31 loop
               declare
                  P : constant Byte := Data (Q_Base + L);
               begin
                  Out_Vec (Y_Base + L)      := D0 * Float (P and 16#0F#) - M0;
                  Out_Vec (Y_Base + 32 + L) := D1 * Float (Shift_Right (P, 4)) - M1;
               end;
            end loop;
         end;
      end loop;
   end Dequant_Q4_K;

   --  Q5_K (256 elems, 176 B): d:f16 (0..1), dmin:f16 (2..3), scales[12] (4..15), qh[32] (16..47), qs[128] (48..175)
   function Dot_Q5_K (Data : Byte_Array; B_Off : Natural; XQ : Q8K_Activation_Block) return Float
   with Inline_Always is
      D    : constant Float := F16_LUT (Read_U16_LE (Data, B_Off));
      DMin : constant Float := F16_LUT (Read_U16_LE (Data, B_Off + 2));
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
      Sc   : constant array (0 .. 7) of Byte :=
        [0 => S0 and 63,
         1 => S1 and 63,
         2 => S2 and 63,
         3 => S3 and 63,
         4 => (S8  and 16#0F#) or Shift_Left (Shift_Right (S0, 6), 4),
         5 => (S9  and 16#0F#) or Shift_Left (Shift_Right (S1, 6), 4),
         6 => (S10 and 16#0F#) or Shift_Left (Shift_Right (S2, 6), 4),
         7 => (S11 and 16#0F#) or Shift_Left (Shift_Right (S3, 6), 4)];
      Mn   : constant array (0 .. 7) of Byte :=
        [0 => S4 and 63,
         1 => S5 and 63,
         2 => S6 and 63,
         3 => S7 and 63,
         4 => Shift_Right (S8,  4) or Shift_Left (Shift_Right (S4, 6), 4),
         5 => Shift_Right (S9,  4) or Shift_Left (Shift_Right (S5, 6), 4),
         6 => Shift_Right (S10, 4) or Shift_Left (Shift_Right (S6, 6), 4),
         7 => Shift_Right (S11, 4) or Shift_Left (Shift_Right (S7, 6), 4)];
      Sum_I   : Integer_32 := 0;
      Sum_Min : Integer_32 := 0;
   begin
      for G_Idx in 0 .. 3 loop
         declare
            Is0    : constant Natural := G_Idx * 2;
            Is1    : constant Natural := Is0 + 1;
            Q_Base : constant Natural := B_Off + 48 + G_Idx * 32;
            X_Base : constant Natural := G_Idx * 64;
            U1     : constant Byte := Shift_Left (1, G_Idx * 2);
            U2     : constant Byte := Shift_Left (1, G_Idx * 2 + 1);
            Acc0   : Integer_32 := 0;
            Acc1   : Integer_32 := 0;
         begin
            for L in 0 .. 31 loop
               declare
                  P  : constant Byte := Data (Q_Base + L);
                  HM : constant Byte := Data (B_Off + 16 + L);
                  Q0 : constant Integer_16 :=
                    Integer_16 (P and 16#0F#) + (if (HM and U1) /= 0 then 16 else 0);
                  Q1 : constant Integer_16 :=
                    Integer_16 (Shift_Right (P, 4)) + (if (HM and U2) /= 0 then 16 else 0);
               begin
                  Acc0 := Acc0 + Integer_32 (Q0 * XQ.Q16 (X_Base + L));
                  Acc1 := Acc1 + Integer_32 (Q1 * XQ.Q16 (X_Base + 32 + L));
               end;
            end loop;
            Sum_I   := Sum_I   + Integer_32 (Sc (Is0)) * Acc0
                               + Integer_32 (Sc (Is1)) * Acc1;
            Sum_Min := Sum_Min + Integer_32 (Mn (Is0)) * XQ.BSum32 (Is0)
                               + Integer_32 (Mn (Is1)) * XQ.BSum32 (Is1);
         end;
      end loop;
      return XQ.Scale * (D * Float (Sum_I) - DMin * Float (Sum_Min));
   end Dot_Q5_K;

   procedure Dequant_Q5_K (Data : Byte_Array; B_Off : Natural; Out_Vec : in out Float_Array; Out_Off : Natural)
   with Inline is
      D    : constant Float := F16_LUT (Read_U16_LE (Data, B_Off));
      DMin : constant Float := F16_LUT (Read_U16_LE (Data, B_Off + 2));
   begin
      for G_Idx in 0 .. 3 loop
         declare
            Is0    : constant Natural := G_Idx * 2;
            Q_Base : constant Natural := B_Off + 48 + G_Idx * 32;
            Y_Base : constant Natural := Out_Off + G_Idx * 64;
            U1     : constant Byte := Shift_Left (1, G_Idx * 2);
            U2     : constant Byte := Shift_Left (1, G_Idx * 2 + 1);
            Sc0, Mn0, Sc1, Mn1 : Byte;
            D0, M0, D1, M1 : Float;
         begin
            Get_Scale_Min_K4 (Is0, Data, B_Off + 4, Sc0, Mn0);
            Get_Scale_Min_K4 (Is0 + 1, Data, B_Off + 4, Sc1, Mn1);
            D0 := D * Float (Sc0);     M0 := DMin * Float (Mn0);
            D1 := D * Float (Sc1);     M1 := DMin * Float (Mn1);
            for L in 0 .. 31 loop
               declare
                  P  : constant Byte := Data (Q_Base + L);
                  HM : constant Byte := Data (B_Off + 16 + L);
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
   function Dot_Q6_K (Data : Byte_Array; B_Off : Natural; XQ : Q8K_Activation_Block) return Float
   with Inline_Always is
      D     : constant Float := F16_LUT (Read_U16_LE (Data, B_Off + 208));
      Sum_I : Integer_32 := 0;
   begin
      for Half in 0 .. 1 loop
         declare
            QL_Off : constant Natural := B_Off + Half * 64;
            QH_Off : constant Natural := B_Off + 128 + Half * 32;
            SC_Off : constant Natural := B_Off + 192 + Half * 8;
            X_Half : constant Natural := Half * 128;
            W1, W2, W3, W4 : I16_Block;
         begin
            --  32-byte wide bit-unpack lets GCC emit full 256-bit SIMD shifts/masks.
            for L in 0 .. 31 loop
               declare
                  QL0 : constant Byte := Data (QL_Off + L);
                  QL1 : constant Byte := Data (QL_Off + L + 32);
                  QH  : constant Byte := Data (QH_Off + L);
               begin
                  W1 (L) := Integer_16 ((QL0 and 16#0F#) or Shift_Left (QH and 3, 4)) - 32;
                  W2 (L) := Integer_16 ((QL1 and 16#0F#) or Shift_Left (Shift_Right (QH, 2) and 3, 4)) - 32;
                  W3 (L) := Integer_16 (Shift_Right (QL0, 4) or Shift_Left (Shift_Right (QH, 4) and 3, 4)) - 32;
                  W4 (L) := Integer_16 (Shift_Right (QL1, 4) or Shift_Left (Shift_Right (QH, 6) and 3, 4)) - 32;
               end;
            end loop;

            for Is_H in 0 .. 1 loop
               declare
                  L_Base : constant Natural := Is_H * 16;
                  X_Base : constant Natural := X_Half + L_Base;
                  S0     : constant Integer_32 := Integer_32 (Byte_To_I8 (Data (SC_Off + Is_H)));
                  S1     : constant Integer_32 := Integer_32 (Byte_To_I8 (Data (SC_Off + Is_H + 2)));
                  S2     : constant Integer_32 := Integer_32 (Byte_To_I8 (Data (SC_Off + Is_H + 4)));
                  S3     : constant Integer_32 := Integer_32 (Byte_To_I8 (Data (SC_Off + Is_H + 6)));
                  A0, A1, A2, A3 : Integer_32 := 0;
               begin
                  for K in 0 .. 15 loop
                     A0 := A0 + Integer_32 (W1 (L_Base + K) * XQ.Q16 (X_Base + K));
                     A1 := A1 + Integer_32 (W2 (L_Base + K) * XQ.Q16 (X_Base + 32 + K));
                     A2 := A2 + Integer_32 (W3 (L_Base + K) * XQ.Q16 (X_Base + 64 + K));
                     A3 := A3 + Integer_32 (W4 (L_Base + K) * XQ.Q16 (X_Base + 96 + K));
                  end loop;
                  Sum_I := Sum_I + S0 * A0 + S1 * A1 + S2 * A2 + S3 * A3;
               end;
            end loop;
         end;
      end loop;
      return (D * XQ.Scale) * Float (Sum_I);
   end Dot_Q6_K;

   procedure Dequant_Q6_K (Data : Byte_Array; B_Off : Natural; Out_Vec : in out Float_Array; Out_Off : Natural)
   with Inline is
      D : constant Float := F16_LUT (Read_U16_LE (Data, B_Off + 208));
   begin
      for Half in 0 .. 1 loop
         declare
            QL_Off : constant Natural := B_Off + Half * 64;
            QH_Off : constant Natural := B_Off + 128 + Half * 32;
            SC_Off : constant Natural := B_Off + 192 + Half * 8;
            Y_Base : constant Natural := Out_Off + Half * 128;
         begin
            for L in 0 .. 31 loop
               declare
                  Is_H : constant Natural := L / 16;
                  QL0  : constant Byte := Data (QL_Off + L);
                  QL1  : constant Byte := Data (QL_Off + L + 32);
                  QH   : constant Byte := Data (QH_Off + L);
                  Q1   : constant Integer :=
                    Integer ((QL0 and 16#0F#) or Shift_Left (QH and 3, 4)) - 32;
                  Q2   : constant Integer :=
                    Integer ((QL1 and 16#0F#) or Shift_Left (Shift_Right (QH, 2) and 3, 4)) - 32;
                  Q3   : constant Integer :=
                    Integer (Shift_Right (QL0, 4) or Shift_Left (Shift_Right (QH, 4) and 3, 4)) - 32;
                  Q4   : constant Integer :=
                    Integer (Shift_Right (QL1, 4) or Shift_Left (Shift_Right (QH, 6) and 3, 4)) - 32;
               begin
                  Out_Vec (Y_Base + L)      := D * Float (Byte_To_I8 (Data (SC_Off + Is_H)))     * Float (Q1);
                  Out_Vec (Y_Base + L + 32) := D * Float (Byte_To_I8 (Data (SC_Off + Is_H + 2))) * Float (Q2);
                  Out_Vec (Y_Base + L + 64) := D * Float (Byte_To_I8 (Data (SC_Off + Is_H + 4))) * Float (Q3);
                  Out_Vec (Y_Base + L + 96) := D * Float (Byte_To_I8 (Data (SC_Off + Is_H + 6))) * Float (Q4);
               end;
            end loop;
         end;
      end loop;
   end Dequant_Q6_K;

   ---------------------------------------------------------------------------
   --  Generic Instantiations for ALL 10 Block-Quantized Formats!
   ---------------------------------------------------------------------------
   package K_Q4_0 is new Generic_Block_Quant      (32, 18,  Dot_Q4_0, Dequant_Q4_0);
   package K_Q4_1 is new Generic_Block_Quant      (32, 20,  Dot_Q4_1, Dequant_Q4_1);
   package K_Q5_0 is new Generic_Block_Quant      (32, 22,  Dot_Q5_0, Dequant_Q5_0);
   package K_Q5_1 is new Generic_Block_Quant      (32, 24,  Dot_Q5_1, Dequant_Q5_1);
   package K_Q8_0 is new Generic_Block_Quant      (32, 34,  Dot_Q8_0, Dequant_Q8_0);
   package K_Q2_K is new Generic_SuperBlock_Quant (84,      Dot_Q2_K, Dequant_Q2_K);
   package K_Q3_K is new Generic_SuperBlock_Quant (110,     Dot_Q3_K, Dequant_Q3_K);
   package K_Q4_K is new Generic_SuperBlock_Quant (144,     Dot_Q4_K, Dequant_Q4_K);
   package K_Q5_K is new Generic_SuperBlock_Quant (176,     Dot_Q5_K, Dequant_Q5_K);
   package K_Q6_K is new Generic_SuperBlock_Quant (210,     Dot_Q6_K, Dequant_Q6_K);

   ---------------------------------------------------------------------------
   --  Public Unified Dispatchers
   ---------------------------------------------------------------------------
   procedure Read_Row
     (Data    : Byte_Array;
      Row_Off : Natural;
      Quant   : G.GGML_Quant_Type;
      Cols    : Positive;
      Out_Vec : out Float_Array)
   is
   begin
      case Quant is
         when G.Quant_F32  => K_F32.Read_Row  (Data, Row_Off, Cols, Out_Vec);
         when G.Quant_F16  => K_F16.Read_Row  (Data, Row_Off, Cols, Out_Vec);
         when G.Quant_BF16 => K_BF16.Read_Row (Data, Row_Off, Cols, Out_Vec);
         when G.Quant_Q4_0 => K_Q4_0.Read_Row (Data, Row_Off, Cols, Out_Vec);
         when G.Quant_Q4_1 => K_Q4_1.Read_Row (Data, Row_Off, Cols, Out_Vec);
         when G.Quant_Q5_0 => K_Q5_0.Read_Row (Data, Row_Off, Cols, Out_Vec);
         when G.Quant_Q5_1 => K_Q5_1.Read_Row (Data, Row_Off, Cols, Out_Vec);
         when G.Quant_Q8_0 => K_Q8_0.Read_Row (Data, Row_Off, Cols, Out_Vec);
         when G.Quant_Q2_K => K_Q2_K.Read_Row (Data, Row_Off, Cols, Out_Vec);
         when G.Quant_Q3_K => K_Q3_K.Read_Row (Data, Row_Off, Cols, Out_Vec);
         when G.Quant_Q4_K => K_Q4_K.Read_Row (Data, Row_Off, Cols, Out_Vec);
         when G.Quant_Q5_K => K_Q5_K.Read_Row (Data, Row_Off, Cols, Out_Vec);
         when G.Quant_Q6_K => K_Q6_K.Read_Row (Data, Row_Off, Cols, Out_Vec);
      end case;
   end Read_Row;

   procedure Compute_MatVec_Range
     (Data      : Byte_Array;
      Base_Off  : Natural;
      Quant     : G.GGML_Quant_Type;
      Stride    : Natural;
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

begin
   Init_F16_LUT;
end Models.Quant_Kernels;
