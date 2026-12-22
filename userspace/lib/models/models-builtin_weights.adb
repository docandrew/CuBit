-------------------------------------------------------------------------------
--  CuBit Models Library — Built-in Freestanding GGUF v3 Weight Generator
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
-------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Unchecked_Conversion;
with Models.Engine_Ada;

package body Models.Builtin_Weights is
   package G renames Models.GGUF;
   package E renames Models.Engine_Ada;
   use type G.GGML_Quant_Type;

   function Float_To_U32 is new Ada.Unchecked_Conversion (Float, Unsigned_32);

   function Round_Int (V : Float) return Integer is
     (if V >= 0.0 then Integer (V + 0.5) else -Integer (-V + 0.5));

   function F32_To_F16 (Val : Float) return Unsigned_16 is
      Bits : constant Unsigned_32 := Float_To_U32 (Val);
      Sign : constant Unsigned_16 := Unsigned_16 (Shift_Right (Bits, 31) and 1);
      Exp  : constant Integer := Integer (Shift_Right (Bits, 23) and 16#FF#) - 127;
      Frac : constant Unsigned_32 := Bits and 16#7F_FFFF#;
   begin
      if Exp < -14 then
         return Shift_Left (Sign, 15);
      elsif Exp > 15 then
         return Shift_Left (Sign, 15) or 16#7BFF#;
      else
         declare
            H_Exp  : constant Unsigned_16 := Unsigned_16 (Exp + 15);
            H_Frac : constant Unsigned_16 := Unsigned_16 (Shift_Right (Frac, 13) and 16#3FF#);
         begin
            return Shift_Left (Sign, 15) or Shift_Left (H_Exp, 10) or H_Frac;
         end;
      end if;
   end F32_To_F16;

   type Mut_Byte_Access is access Byte_Array;

   type Buffer_Builder is record
      Data : Mut_Byte_Access := null;
      Len  : Byte_Offset     := 0;
   end record;

   procedure Put_Byte (B : in out Buffer_Builder; V : Byte) is
   begin
      B.Data (B.Len) := V;
      B.Len := B.Len + 1;
   end Put_Byte;

   procedure Put_U16 (B : in out Buffer_Builder; V : Unsigned_16) is
   begin
      Put_Byte (B, Byte (V and 16#FF#));
      Put_Byte (B, Byte (Shift_Right (V, 8) and 16#FF#));
   end Put_U16;

   procedure Put_U32 (B : in out Buffer_Builder; V : Unsigned_32) is
   begin
      Put_Byte (B, Byte (V and 16#FF#));
      Put_Byte (B, Byte (Shift_Right (V, 8) and 16#FF#));
      Put_Byte (B, Byte (Shift_Right (V, 16) and 16#FF#));
      Put_Byte (B, Byte (Shift_Right (V, 24) and 16#FF#));
   end Put_U32;

   procedure Put_U64 (B : in out Buffer_Builder; V : Unsigned_64) is
   begin
      Put_U32 (B, Unsigned_32 (V and 16#FFFF_FFFF#));
      Put_U32 (B, Unsigned_32 (Shift_Right (V, 32) and 16#FFFF_FFFF#));
   end Put_U64;

   procedure Put_F32 (B : in out Buffer_Builder; V : Float) is
   begin
      Put_U32 (B, Float_To_U32 (V));
   end Put_F32;

   procedure Put_String (B : in out Buffer_Builder; S : String) is
   begin
      Put_U64 (B, Unsigned_64 (S'Length));
      for C of S loop
         Put_Byte (B, Byte (Character'Pos (C)));
      end loop;
   end Put_String;

   procedure Put_KV_String (B : in out Buffer_Builder; Key, Val : String) is
   begin
      Put_String (B, Key);
      Put_U32 (B, 8);
      Put_String (B, Val);
   end Put_KV_String;

   procedure Put_KV_U32 (B : in out Buffer_Builder; Key : String; Val : Unsigned_32) is
   begin
      Put_String (B, Key);
      Put_U32 (B, 4);
      Put_U32 (B, Val);
   end Put_KV_U32;

   procedure Align_To (B : in out Buffer_Builder; Alignment : Positive) is
   begin
      while B.Len mod Byte_Offset (Alignment) /= 0 loop
         Put_Byte (B, 0);
      end loop;
   end Align_To;

   function Quant_Code (Q : G.GGML_Quant_Type) return Unsigned_32 is
     (case Q is
         when G.Quant_F32  => 0,
         when G.Quant_F16  => 1,
         when G.Quant_Q4_0 => 2,
         when G.Quant_Q4_1 => 3,
         when G.Quant_Q5_0 => 6,
         when G.Quant_Q5_1 => 7,
         when G.Quant_Q8_0 => 8,
         when G.Quant_Q2_K => 10,
         when G.Quant_Q3_K => 11,
         when G.Quant_Q4_K => 12,
         when G.Quant_Q5_K => 13,
         when G.Quant_Q6_K => 14,
         when G.Quant_BF16 => 30);

   function Quant_Bytes (Elems : Positive; Q : G.GGML_Quant_Type) return Unsigned_64 is
     (Unsigned_64 (Elems / G.Block_Elements_Of (Q)) * Unsigned_64 (G.Block_Bytes_Of (Q)));

   procedure Put_Tensor_Desc_1D
     (B : in out Buffer_Builder; Name : String; Dim0 : Positive;
      Q : G.GGML_Quant_Type; Rel_Off : Unsigned_64)
   is
   begin
      Put_String (B, Name);
      Put_U32 (B, 1);
      Put_U64 (B, Unsigned_64 (Dim0));
      Put_U32 (B, Quant_Code (Q));
      Put_U64 (B, Rel_Off);
   end Put_Tensor_Desc_1D;

   procedure Put_Tensor_Desc_2D
     (B : in out Buffer_Builder; Name : String; Cols, Rows : Positive;
      Q : G.GGML_Quant_Type; Rel_Off : Unsigned_64)
   is
   begin
      Put_String (B, Name);
      Put_U32 (B, 2);
      Put_U64 (B, Unsigned_64 (Cols));
      Put_U64 (B, Unsigned_64 (Rows));
      Put_U32 (B, Quant_Code (Q));
      Put_U64 (B, Rel_Off);
   end Put_Tensor_Desc_2D;

   procedure Put_Quantized_Vec
     (B : in out Buffer_Builder; Vec : E.Float_Array; Q : G.GGML_Quant_Type)
   is
   begin
      case Q is
         when G.Quant_F32 =>
            for V of Vec loop Put_F32 (B, V); end loop;
         when G.Quant_F16 =>
            for V of Vec loop Put_U16 (B, F32_To_F16 (V)); end loop;
         when G.Quant_Q8_0 =>
            for Blk in 0 .. (Vec'Length / 32) - 1 loop
               declare
                  Base  : constant Natural := Vec'First + Blk * 32;
                  Amax  : Float := 0.0;
                  Scale : Float;
               begin
                  for J in 0 .. 31 loop
                     if abs Vec (Base + J) > Amax then Amax := abs Vec (Base + J); end if;
                  end loop;
                  Scale := (if Amax > 0.0 then Amax / 127.0 else 0.0);
                  Put_U16 (B, F32_To_F16 (Scale));
                  for J in 0 .. 31 loop
                     declare
                        Q_Val : Integer := 0;
                        U8    : Byte;
                     begin
                        if Scale > 0.0 then
                           Q_Val := Integer'Min (127, Integer'Max (-127, Round_Int (Vec (Base + J) / Scale)));
                        end if;
                        U8 := (if Q_Val < 0 then Byte (Q_Val + 256) else Byte (Q_Val));
                        Put_Byte (B, U8);
                     end;
                  end loop;
               end;
            end loop;
         when G.Quant_Q4_0 =>
            for Blk in 0 .. (Vec'Length / 32) - 1 loop
               declare
                  Base  : constant Natural := Vec'First + Blk * 32;
                  Amax  : Float := 0.0;
                  Scale : Float;
               begin
                  for J in 0 .. 31 loop
                     if abs Vec (Base + J) > Amax then Amax := abs Vec (Base + J); end if;
                  end loop;
                  Scale := (if Amax > 0.0 then Amax / 7.0 else 0.0);
                  Put_U16 (B, F32_To_F16 (Scale));
                  for J in 0 .. 15 loop
                     declare
                        function Quant4 (V : Float) return Byte is
                           Q_Val : Integer := 0;
                        begin
                           if Scale > 0.0 then
                              Q_Val := Integer'Min (7, Integer'Max (-8, Round_Int (V / Scale)));
                           end if;
                           return Byte (Q_Val + 8);
                        end Quant4;
                        Lo : constant Byte := Quant4 (Vec (Base + J));
                        Hi : constant Byte := Quant4 (Vec (Base + 16 + J));
                     begin
                        Put_Byte (B, (Lo and 16#0F#) or Shift_Left (Hi and 16#0F#, 4));
                     end;
                  end loop;
               end;
            end loop;
         when others =>
            null;
      end case;
   end Put_Quantized_Vec;

   function Finalize (B : Buffer_Builder) return Models.Broker.Byte_Array_Const_Access is
      Out_Buf : constant Mut_Byte_Access := new Byte_Array (0 .. B.Len - 1);
   begin
      Out_Buf.all := B.Data (0 .. B.Len - 1);
      return Models.Broker.Byte_Array_Const_Access (Out_Buf);
   end Finalize;

   function Build_Linear_Spam_GGUF
     (Quant : G.GGML_Quant_Type := G.Quant_F32)
      return Models.Broker.Byte_Array_Const_Access
   is
      B       : Buffer_Builder := (Data => new Byte_Array (0 .. 2047), Len => 0);
      W_Bytes : constant Unsigned_64 := Quant_Bytes (2 * E.Linear_Feat_N, Quant);
      W_Spam  : E.Float_Array (0 .. E.Linear_Feat_N - 1) := [others => 0.0];
      W_Ham   : E.Float_Array (0 .. E.Linear_Feat_N - 1) := [others => 0.0];
   begin
      W_Spam (0) := 1.8;  W_Ham (0) := -1.2;
      W_Spam (1) := 2.4;  W_Ham (1) := -1.8;
      W_Spam (2) := 2.6;  W_Ham (2) := -2.0;
      W_Spam (3) := 2.2;  W_Ham (3) := -1.6;
      W_Spam (4) := 1.6;  W_Ham (4) := -1.1;
      W_Spam (5) := 2.8;  W_Ham (5) := -2.2;
      W_Spam (6) := 1.2;  W_Ham (6) := -0.6;
      W_Spam (7) := 1.0;  W_Ham (7) := -0.5;
      W_Spam (8) := 1.4;  W_Ham (8) := -0.9;
      W_Spam (9) := 2.5;  W_Ham (9) := -2.0;
      W_Spam (10) := -2.4; W_Ham (10) := 2.4;
      W_Spam (11) := -1.5; W_Ham (11) := 1.6;
      W_Spam (12) := -1.4; W_Ham (12) := 1.5;
      W_Spam (13) := -1.0; W_Ham (13) := 1.2;

      Put_U32 (B, G.GGUF_Magic);
      Put_U32 (B, 3);
      Put_U64 (B, 2);
      Put_U64 (B, 2);
      Put_KV_String (B, "general.architecture", "cubit.linear");
      Put_KV_U32    (B, "general.alignment", 32);
      Put_Tensor_Desc_2D (B, "linear.weights", E.Linear_Feat_N, 2, Quant, 0);
      Put_Tensor_Desc_1D (B, "linear.bias", 2, G.Quant_F32, W_Bytes);
      Align_To (B, 32);
      Put_Quantized_Vec (B, W_Spam, Quant);
      Put_Quantized_Vec (B, W_Ham, Quant);
      Put_F32 (B, -0.3);
      Put_F32 (B, 0.3);
      return Finalize (B);
   end Build_Linear_Spam_GGUF;

   function Build_Transformer_Spam_GGUF
     (Quant : G.GGML_Quant_Type := G.Quant_Q8_0)
      return Models.Broker.Byte_Array_Const_Access
   is
      Dim        : constant Positive := 32;
      N_Layers   : constant Positive := 2;
      N_Heads    : constant Positive := 4;
      N_KV_Heads : constant Positive := 2;
      KV_Dim     : constant Positive := 16;
      Hidden     : constant Positive := 64;
      Vocab      : constant Positive := 64;
      Ctx_Len    : constant Positive := 32;
      N_Tensors  : constant Unsigned_64 := Unsigned_64 (3 + N_Layers * 9);
      B          : Buffer_Builder := (Data => new Byte_Array (0 .. 32_767), Len => 0);
      Off        : Unsigned_64 := 0;

      function Layer_Name (L : Natural; Suffix : String) return String is
         Img : constant String := Natural'Image (L);
      begin
         return "blk." & Img (Img'First + 1 .. Img'Last) & "." & Suffix;
      end Layer_Name;

      procedure Add_2D (Name : String; Cols, Rows : Positive; Q : G.GGML_Quant_Type) is
      begin
         Put_Tensor_Desc_2D (B, Name, Cols, Rows, Q, Off);
         Off := Off + Quant_Bytes (Cols * Rows, Q);
      end Add_2D;

      procedure Add_1D (Name : String; N : Positive; Q : G.GGML_Quant_Type) is
      begin
         Put_Tensor_Desc_1D (B, Name, N, Q, Off);
         Off := Off + Quant_Bytes (N, Q);
      end Add_1D;
   begin
      Put_U32 (B, G.GGUF_Magic);
      Put_U32 (B, 3);
      Put_U64 (B, N_Tensors);
      Put_U64 (B, 9);
      Put_KV_String (B, "general.architecture", "cubit.transformer");
      Put_KV_U32    (B, "general.alignment", 32);
      Put_KV_U32    (B, "cubit.transformer.embedding_length", Unsigned_32 (Dim));
      Put_KV_U32    (B, "cubit.transformer.block_count", Unsigned_32 (N_Layers));
      Put_KV_U32    (B, "cubit.transformer.attention.head_count", Unsigned_32 (N_Heads));
      Put_KV_U32    (B, "cubit.transformer.attention.head_count_kv", Unsigned_32 (N_KV_Heads));
      Put_KV_U32    (B, "cubit.transformer.feed_forward_length", Unsigned_32 (Hidden));
      Put_KV_U32    (B, "cubit.transformer.vocab_size", Unsigned_32 (Vocab));
      Put_KV_U32    (B, "cubit.transformer.context_length", Unsigned_32 (Ctx_Len));

      Add_2D ("token_embd.weight", Dim, Vocab, Quant);
      for L in 0 .. N_Layers - 1 loop
         Add_1D (Layer_Name (L, "attn_norm.weight"), Dim, G.Quant_F32);
         Add_2D (Layer_Name (L, "attn_q.weight"), Dim, Dim, Quant);
         Add_2D (Layer_Name (L, "attn_k.weight"), Dim, KV_Dim, Quant);
         Add_2D (Layer_Name (L, "attn_v.weight"), Dim, KV_Dim, Quant);
         Add_2D (Layer_Name (L, "attn_output.weight"), Dim, Dim, Quant);
         Add_1D (Layer_Name (L, "ffn_norm.weight"), Dim, G.Quant_F32);
         Add_2D (Layer_Name (L, "ffn_gate.weight"), Dim, Hidden, Quant);
         Add_2D (Layer_Name (L, "ffn_up.weight"), Dim, Hidden, Quant);
         Add_2D (Layer_Name (L, "ffn_down.weight"), Hidden, Dim, Quant);
      end loop;
      Add_1D ("output_norm.weight", Dim, G.Quant_F32);
      Add_2D ("output.weight", Dim, Vocab, Quant);
      Align_To (B, 32);

      for T in 0 .. Vocab - 1 loop
         declare
            Row : E.Float_Array (0 .. Dim - 1) := [others => 0.05];
         begin
            if T in 5 .. 14 then
               for D in 0 .. 7 loop Row (D) := 1.2; end loop;
               for D in 8 .. 15 loop Row (D) := -0.6; end loop;
            elsif T in 15 .. 21 then
               for D in 0 .. 7 loop Row (D) := -0.6; end loop;
               for D in 8 .. 15 loop Row (D) := 1.2; end loop;
            end if;
            Put_Quantized_Vec (B, Row, Quant);
         end;
      end loop;

      for L in 0 .. N_Layers - 1 loop
         declare
            Ones : constant E.Float_Array (0 .. Dim - 1) := [others => 1.0];
         begin
            Put_Quantized_Vec (B, Ones, G.Quant_F32);
         end;
         for R in 0 .. Dim - 1 loop
            declare Row : E.Float_Array (0 .. Dim - 1) := [others => 0.0]; begin
               Row (R) := 0.5; Put_Quantized_Vec (B, Row, Quant);
            end;
         end loop;
         for K_Or_V in 1 .. 2 loop
            for R in 0 .. KV_Dim - 1 loop
               declare Row : E.Float_Array (0 .. Dim - 1) := [others => 0.0]; begin
                  Row (R) := (if K_Or_V = 1 then 0.5 else 0.6); Put_Quantized_Vec (B, Row, Quant);
               end;
            end loop;
         end loop;
         for R in 0 .. Dim - 1 loop
            declare Row : E.Float_Array (0 .. Dim - 1) := [others => 0.0]; begin
               Row (R) := 0.35; Put_Quantized_Vec (B, Row, Quant);
            end;
         end loop;
         declare
            Ones : constant E.Float_Array (0 .. Dim - 1) := [others => 1.0];
         begin
            Put_Quantized_Vec (B, Ones, G.Quant_F32);
         end;
         for G_Or_U in 1 .. 2 loop
            for R in 0 .. Hidden - 1 loop
               declare Row : E.Float_Array (0 .. Dim - 1) := [others => 0.0]; begin
                  Row (R mod Dim) := 0.4; Put_Quantized_Vec (B, Row, Quant);
               end;
            end loop;
         end loop;
         for R in 0 .. Dim - 1 loop
            declare Row : E.Float_Array (0 .. Hidden - 1) := [others => 0.0]; begin
               Row (R) := 0.25; Put_Quantized_Vec (B, Row, Quant);
            end;
         end loop;
      end loop;

      declare
         Ones : constant E.Float_Array (0 .. Dim - 1) := [others => 1.0];
      begin
         Put_Quantized_Vec (B, Ones, G.Quant_F32);
      end;

      for V in 0 .. Vocab - 1 loop
         declare
            Row : E.Float_Array (0 .. Dim - 1) := [others => 0.0];
         begin
            if V = E.Tok_Probably_Spam then
               for D in 0 .. 7 loop Row (D) := 1.0; end loop;
               for D in 8 .. 15 loop Row (D) := -1.0; end loop;
            elsif V = E.Tok_Probably_Not_Spam then
               for D in 0 .. 7 loop Row (D) := -1.0; end loop;
               for D in 8 .. 15 loop Row (D) := 1.0; end loop;
            end if;
            Put_Quantized_Vec (B, Row, Quant);
         end;
      end loop;

      return Finalize (B);
   end Build_Transformer_Spam_GGUF;

end Models.Builtin_Weights;
