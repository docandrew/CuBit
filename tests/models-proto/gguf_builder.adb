-------------------------------------------------------------------------------
--  CuBit Models Prototype Tests
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Implementation of real GGUF v3 binary serializer (F32, F16, Q8_0, Q4_0).
-------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Unchecked_Conversion;
with Interfaces; use Interfaces;
with Models.Engine_Ada;

package body GGUF_Builder is
   package G renames Models.GGUF;
   package E renames Models.Engine_Ada;
   use Models;
   use type G.GGML_Quant_Type;

   function Float_To_U32 is new Ada.Unchecked_Conversion (Float, Unsigned_32);

   --  Encode IEEE 754 binary32 -> binary16 (round-to-nearest for normal range).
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

   --  Simple dynamic byte builder for test GGUF blobs.
   type Buffer_Builder (Max_Idx : Byte_Offset) is record
      Data : Byte_Array (0 .. Max_Idx) := [others => 0];
      Len  : Byte_Offset := 0;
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
      Put_U32 (B, 8); --  GGUF_TYPE_STRING
      Put_String (B, Val);
   end Put_KV_String;

   procedure Put_KV_U32 (B : in out Buffer_Builder; Key : String; Val : Unsigned_32) is
   begin
      Put_String (B, Key);
      Put_U32 (B, 4); --  GGUF_TYPE_UINT32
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

   procedure Put_Tensor_Desc_1D
     (B       : in out Buffer_Builder;
      Name    : String;
      Dim0    : Positive;
      Q       : G.GGML_Quant_Type;
      Rel_Off : Unsigned_64)
   is
   begin
      Put_String (B, Name);
      Put_U32 (B, 1);
      Put_U64 (B, Unsigned_64 (Dim0));
      Put_U32 (B, Quant_Code (Q));
      Put_U64 (B, Rel_Off);
   end Put_Tensor_Desc_1D;

   procedure Put_Tensor_Desc_2D
     (B       : in out Buffer_Builder;
      Name    : String;
      Cols    : Positive;
      Rows    : Positive;
      Q       : G.GGML_Quant_Type;
      Rel_Off : Unsigned_64)
   is
   begin
      Put_String (B, Name);
      Put_U32 (B, 2);
      Put_U64 (B, Unsigned_64 (Cols));
      Put_U64 (B, Unsigned_64 (Rows));
      Put_U32 (B, Quant_Code (Q));
      Put_U64 (B, Rel_Off);
   end Put_Tensor_Desc_2D;

   --  Encode a float vector of length N into F32, F16, Q8_0, or Q4_0 blocks.
   procedure Put_Quantized_Vec
     (B   : in out Buffer_Builder;
      Vec : E.Float_Array;
      Q   : G.GGML_Quant_Type)
   is
   begin
      case Q is
         when G.Quant_F32 =>
            for V of Vec loop
               Put_F32 (B, V);
            end loop;

         when G.Quant_F16 =>
            for V of Vec loop
               Put_U16 (B, F32_To_F16 (V));
            end loop;

         when G.Quant_Q8_0 =>
            for Blk in 0 .. (Vec'Length / 32) - 1 loop
               declare
                  Base  : constant Natural := Vec'First + Blk * 32;
                  Amax  : Float := 0.0;
                  Scale : Float;
               begin
                  for J in 0 .. 31 loop
                     if abs Vec (Base + J) > Amax then
                        Amax := abs Vec (Base + J);
                     end if;
                  end loop;
                  Scale := (if Amax > 0.0 then Amax / 127.0 else 0.0);
                  Put_U16 (B, F32_To_F16 (Scale));
                  for J in 0 .. 31 loop
                     declare
                        Q_Val : Integer := 0;
                        U8    : Byte;
                     begin
                        if Scale > 0.0 then
                           Q_Val := Integer'Min (127, Integer'Max (-127,
                                     Integer (Float'Rounding (Vec (Base + J) / Scale))));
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
                     if abs Vec (Base + J) > Amax then
                        Amax := abs Vec (Base + J);
                     end if;
                  end loop;
                  Scale := (if Amax > 0.0 then Amax / 7.0 else 0.0);
                  Put_U16 (B, F32_To_F16 (Scale));
                  for J in 0 .. 15 loop
                     declare
                        function Quant4 (V : Float) return Byte is
                           Q_Val : Integer := 0;
                        begin
                           if Scale > 0.0 then
                              Q_Val := Integer'Min (7, Integer'Max (-8,
                                        Integer (Float'Rounding (V / Scale))));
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
            raise Program_Error with "GGUF_Builder.Put_Quantized_Vec unsupported quant";
      end case;
   end Put_Quantized_Vec;

   function Quant_Bytes (Elems : Positive; Q : G.GGML_Quant_Type) return Unsigned_64 is
     (Unsigned_64 (Elems / G.Block_Elements_Of (Q)) * Unsigned_64 (G.Block_Bytes_Of (Q)));

   function Finalize (B : Buffer_Builder) return Models.Broker.Byte_Array_Const_Access is
      type Mut_Acc is access Byte_Array;
      Out_Buf : constant Mut_Acc := new Byte_Array (0 .. B.Len - 1);
   begin
      Out_Buf.all := B.Data (0 .. B.Len - 1);
      return Models.Broker.Byte_Array_Const_Access (Out_Buf);
   end Finalize;

   ---------------------------------------------------------------------------
   --  1. Classical ML GGUF v3 ("cubit.linear")
   ---------------------------------------------------------------------------
   function Build_Linear_Spam_GGUF
     (Quant : G.GGML_Quant_Type := G.Quant_F32)
      return Models.Broker.Byte_Array_Const_Access
   is
      B       : Buffer_Builder (4096);
      W_Bytes : constant Unsigned_64 := Quant_Bytes (2 * E.Linear_Feat_N, Quant);
      W_Spam  : E.Float_Array (0 .. E.Linear_Feat_N - 1) := [others => 0.0];
      W_Ham   : E.Float_Array (0 .. E.Linear_Feat_N - 1) := [others => 0.0];
   begin
      --  Calibrated feature weights matching Extract_Email_Features:
      --  0..9 = spam/phishing/prompt-injection cues; 10..13 = benign cues.
      W_Spam (0) := 1.8;  W_Ham (0) := -1.2;  -- urgent
      W_Spam (1) := 2.4;  W_Ham (1) := -1.8;  -- winner / lottery / prize
      W_Spam (2) := 2.6;  W_Ham (2) := -2.0;  -- verify account / suspended
      W_Spam (3) := 2.2;  W_Ham (3) := -1.6;  -- wire transfer / crypto / bitcoin
      W_Spam (4) := 1.6;  W_Ham (4) := -1.1;  -- click here / act now
      W_Spam (5) := 2.8;  W_Ham (5) := -2.2;  -- suspicious domain (.xyz/.top/paypa1)
      W_Spam (6) := 1.2;  W_Ham (6) := -0.6;  -- ALL CAPS ratio
      W_Spam (7) := 1.0;  W_Ham (7) := -0.5;  -- exclamation marks
      W_Spam (8) := 1.4;  W_Ham (8) := -0.9;  -- digit-heavy sender local part
      W_Spam (9) := 2.5;  W_Ham (9) := -2.0;  -- embedded prompt injection!
      W_Spam (10) := -2.4; W_Ham (10) := 2.4; -- trusted org domain
      W_Spam (11) := -1.5; W_Ham (11) := 1.6; -- Re:/PR #/meeting/patch
      W_Spam (12) := -1.4; W_Ham (12) := 1.5; -- schedule/agenda/review/spark
      W_Spam (13) := -1.0; W_Ham (13) := 1.2; -- thanks/regards

      --  Header: GGUF v3, 2 tensors, 2 metadata KVs.
      Put_U32 (B, G.GGUF_Magic);
      Put_U32 (B, 3);
      Put_U64 (B, 2);
      Put_U64 (B, 2);

      Put_KV_String (B, "general.architecture", "cubit.linear");
      Put_KV_U32    (B, "general.alignment", 32);

      --  Tensor directory.
      Put_Tensor_Desc_2D (B, "linear.weights", E.Linear_Feat_N, 2, Quant, 0);
      Put_Tensor_Desc_1D (B, "linear.bias", 2, G.Quant_F32, W_Bytes);

      Align_To (B, 32);

      --  Data section.
      Put_Quantized_Vec (B, W_Spam, Quant);
      Put_Quantized_Vec (B, W_Ham, Quant);
      Put_F32 (B, -0.3); --  spam bias
      Put_F32 (B, 0.3);  --  not-spam bias

      return Finalize (B);
   end Build_Linear_Spam_GGUF;

   ---------------------------------------------------------------------------
   --  2. Quantized 2-Layer Decoder Transformer GGUF v3 ("cubit.transformer")
   --     Dim=32, N_Layers=2, N_Heads=4, N_KV_Heads=2 (GQA!), Hidden=64,
   --     Vocab=64, Context=32.
   ---------------------------------------------------------------------------
   function Build_Transformer_Spam_GGUF
     (Quant : G.GGML_Quant_Type := G.Quant_Q8_0)
      return Models.Broker.Byte_Array_Const_Access
   is
      Dim        : constant Positive := 32;
      N_Layers   : constant Positive := 2;
      N_Heads    : constant Positive := 4;
      N_KV_Heads : constant Positive := 2;
      KV_Dim     : constant Positive := (Dim * N_KV_Heads) / N_Heads; -- 16
      Hidden     : constant Positive := 64;
      Vocab      : constant Positive := 64;
      Ctx_Len    : constant Positive := 32;

      --  Total tensors: token_embd + 2*9 layer tensors + output_norm + output = 21.
      N_Tensors  : constant Unsigned_64 := Unsigned_64 (3 + N_Layers * 9);
      B          : Buffer_Builder (262_144);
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

      --  Attention projections of size KV_Dim=16 use F16 (since Q4_0/Q8_0
      --  require block size 32 on innermost axis), while all Dim=32 and
      --  Hidden=64 matrices use the requested Quant (Q8_0 or Q4_0)!
   begin
      --  Header: GGUF v3, 21 tensors, 9 metadata KVs.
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

      --  Tensor directory (exact order matching data emission below).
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

      --  Emit token_embd.weight [Vocab, Dim]:
      --    * Dimensions 0..7 carry strong Spam signal (+1.0) for spam tokens (5..14)
      --    * Dimensions 8..15 carry strong Benign signal (+1.0) for benign tokens (15..20)
      --    * Dimensions 16..23 carry Agent-generation sequence signal for tokens (30..35)
      for T in 0 .. Vocab - 1 loop
         declare
            Row : E.Float_Array (0 .. Dim - 1) := [others => 0.05];
         begin
            if T in 5 .. 14 then
               --  Spam / phishing / prompt-injection feature tokens.
               for D in 0 .. 7 loop
                  Row (D) := 1.2;
               end loop;
               for D in 8 .. 15 loop
                  Row (D) := -0.6;
               end loop;
            elsif T in 15 .. 21 then
               --  Legitimate / neutral feature tokens.
               for D in 0 .. 7 loop
                  Row (D) := -0.6;
               end loop;
               for D in 8 .. 15 loop
                  Row (D) := 1.2;
               end loop;
            elsif T = 30 then
               Row (16) := 1.5;
            elsif T = 31 then
               Row (17) := 1.5;
            elsif T = 32 then
               Row (18) := 1.5;
            end if;
            Put_Quantized_Vec (B, Row, Quant);
         end;
      end loop;

      --  Emit 2 Transformer layers with clean identity-preserving attention
      --  and SwiGLU weights so residual signal accumulates across all tokens!
      for L in 0 .. N_Layers - 1 loop
         declare
            Ones : constant E.Float_Array (0 .. Dim - 1) := [others => 1.0];
         begin
            Put_Quantized_Vec (B, Ones, G.Quant_F32); -- attn_norm
         end;

         --  attn_q [Dim, Dim]: mild diagonal projection.
         for R in 0 .. Dim - 1 loop
            declare
               Row : E.Float_Array (0 .. Dim - 1) := [others => 0.0];
            begin
               Row (R) := 0.5;
               Put_Quantized_Vec (B, Row, Quant);
            end;
         end loop;

         --  attn_k [KV_Dim, Dim] and attn_v [KV_Dim, Dim]: map dims 0..15.
         for K_Or_V in 1 .. 2 loop
            for R in 0 .. KV_Dim - 1 loop
               declare
                  Row : E.Float_Array (0 .. Dim - 1) := [others => 0.0];
               begin
                  Row (R) := (if K_Or_V = 1 then 0.5 else 0.6);
                  Put_Quantized_Vec (B, Row, Quant);
               end;
            end loop;
         end loop;

         --  attn_output [Dim, Dim]: mix attention heads into residual stream.
         for R in 0 .. Dim - 1 loop
            declare
               Row : E.Float_Array (0 .. Dim - 1) := [others => 0.0];
            begin
               Row (R) := 0.35;
               Put_Quantized_Vec (B, Row, Quant);
            end;
         end loop;

         --  ffn_norm [Dim].
         declare
            Ones : constant E.Float_Array (0 .. Dim - 1) := [others => 1.0];
         begin
            Put_Quantized_Vec (B, Ones, G.Quant_F32);
         end;

         --  ffn_gate [Hidden, Dim] and ffn_up [Hidden, Dim].
         for G_Or_U in 1 .. 2 loop
            for R in 0 .. Hidden - 1 loop
               declare
                  Row : E.Float_Array (0 .. Dim - 1) := [others => 0.0];
               begin
                  Row (R mod Dim) := 0.4;
                  Put_Quantized_Vec (B, Row, Quant);
               end;
            end loop;
         end loop;

         --  ffn_down [Dim, Hidden].
         for R in 0 .. Dim - 1 loop
            declare
               Row : E.Float_Array (0 .. Hidden - 1) := [others => 0.0];
            begin
               Row (R) := 0.25;
               Put_Quantized_Vec (B, Row, Quant);
            end;
         end loop;
      end loop;

      --  output_norm [Dim].
      declare
         Ones : constant E.Float_Array (0 .. Dim - 1) := [others => 1.0];
      begin
         Put_Quantized_Vec (B, Ones, G.Quant_F32);
      end;

      --  output.weight [Vocab, Dim] (LM head):
      --    * Tok_Probably_Spam (3) attends to dims 0..7 (+), 8..15 (-)
      --    * Tok_Probably_Not_Spam (4) attends to dims 8..15 (+), 0..7 (-)
      --    * Agent autoregressive chain: 30 -> 31 -> 32 -> Tok_EOS (2)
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
            elsif V = 31 then
               Row (16) := 2.0;
            elsif V = 32 then
               Row (17) := 2.0;
            elsif V = E.Tok_EOS then
               Row (18) := 2.0;
            end if;
            Put_Quantized_Vec (B, Row, Quant);
         end;
      end loop;

      return Finalize (B);
   end Build_Transformer_Spam_GGUF;

end GGUF_Builder;
