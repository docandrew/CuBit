-------------------------------------------------------------------------------
--  CuBit Models Prototype
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure-Ada 2022 Classical ML & Decoder Transformer inference kernels.
-------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Unchecked_Conversion;
with Models.Math;

package body Models.Engine_Ada is
   package G renames Models.GGUF;
   package M renames Models.Math;
   use type G.GGML_Quant_Type;

   function U32_To_Float is new Ada.Unchecked_Conversion (Unsigned_32, Float);

   function Read_U16_LE (Data : Byte_Array; Off : Byte_Offset) return Unsigned_16 is
     (Unsigned_16 (Data (Off))
      or Shift_Left (Unsigned_16 (Data (Off + 1)), 8));

   function Read_U32_LE (Data : Byte_Array; Off : Byte_Offset) return Unsigned_32 is
     (Unsigned_32 (Data (Off))
      or Shift_Left (Unsigned_32 (Data (Off + 1)), 8)
      or Shift_Left (Unsigned_32 (Data (Off + 2)), 16)
      or Shift_Left (Unsigned_32 (Data (Off + 3)), 24));

   function Read_F32_LE (Data : Byte_Array; Off : Byte_Offset) return Float is
     (U32_To_Float (Read_U32_LE (Data, Off)));

   function F16_To_F32 (Bits : Unsigned_16) return Float is
      Sign : constant Unsigned_32 := Shift_Left (Unsigned_32 (Shift_Right (Bits, 15)), 31);
      Exp  : constant Unsigned_32 := Unsigned_32 (Shift_Right (Bits, 10) and 16#1F#);
      Frac : constant Unsigned_32 := Unsigned_32 (Bits and 16#3FF#);
      F32  : Unsigned_32;
   begin
      if Exp = 0 then
         if Frac = 0 then
            return U32_To_Float (Sign);
         else
            --  Subnormal half-float: (-1)^s * 2^-14 * (Frac / 1024)
            declare
               Val : constant Float := Float (Frac) * (2.0 ** (-24));
            begin
               return (if Sign /= 0 then -Val else Val);
            end;
         end if;
      elsif Exp = 31 then
         F32 := Sign or 16#7F80_0000# or Shift_Left (Frac, 13);
         return U32_To_Float (F32);
      else
         F32 := Sign or Shift_Left (Exp + 112, 23) or Shift_Left (Frac, 13);
         return U32_To_Float (F32);
      end if;
   end F16_To_F32;

   procedure Zeroize (WS : in out Transformer_Workspace) is
   begin
      WS.X       := [others => 0.0];
      WS.XB      := [others => 0.0];
      WS.XB2     := [others => 0.0];
      WS.Q       := [others => 0.0];
      WS.K       := [others => 0.0];
      WS.V       := [others => 0.0];
      WS.HB      := [others => 0.0];
      WS.HB2     := [others => 0.0];
      WS.Att     := [others => 0.0];
      WS.Logits  := [others => 0.0];
      WS.K_Cache := [others => [others => [others => 0.0]]];
      WS.V_Cache := [others => [others => [others => 0.0]]];
      WS.Zeroized := True;
   end Zeroize;

   --  Row byte stride for a GGUF tensor row of Cols elements.
   function Row_Byte_Stride
     (Quant : G.GGML_Quant_Type;
      Cols  : Positive) return Byte_Offset
   is
   begin
      return Byte_Offset ((Cols / G.Block_Elements_Of (Quant)) * G.Block_Bytes_Of (Quant));
   end Row_Byte_Stride;

   --  Vectorizable inner dot products for all 4 GGUF formats.
   function Dot_Row
     (Data    : Byte_Array;
      Row_Off : Byte_Offset;
      Quant   : G.GGML_Quant_Type;
      X       : Float_Array;
      Cols    : Positive) return Float
   is
      Sum : Float := 0.0;
   begin
      case Quant is
         when G.Quant_F32 =>
            for C in 0 .. Cols - 1 loop
               Sum := Sum + Read_F32_LE (Data, Row_Off + Byte_Offset (C) * 4) * X (C);
            end loop;

         when G.Quant_F16 =>
            for C in 0 .. Cols - 1 loop
               Sum := Sum + F16_To_F32 (Read_U16_LE (Data, Row_Off + Byte_Offset (C) * 2)) * X (C);
            end loop;

         when G.Quant_Q8_0 =>
            --  Each block of 32 elements: 2-byte fp16 scale + 32 signed int8s.
            declare
               N_Blocks : constant Natural := Cols / 32;
            begin
               for B in 0 .. N_Blocks - 1 loop
                  declare
                     B_Off : constant Byte_Offset := Row_Off + Byte_Offset (B) * 34;
                     Scale : constant Float := F16_To_F32 (Read_U16_LE (Data, B_Off));
                     Base  : constant Natural := B * 32;
                     Acc   : Float := 0.0;
                  begin
                     for J in 0 .. 31 loop
                        declare
                           Raw : constant Byte := Data (B_Off + 2 + Byte_Offset (J));
                           I8  : constant Integer :=
                             (if Raw >= 128 then Integer (Raw) - 256 else Integer (Raw));
                        begin
                           Acc := Acc + Float (I8) * X (Base + J);
                        end;
                     end loop;
                     Sum := Sum + Scale * Acc;
                  end;
               end loop;
            end;

         when G.Quant_Q4_0 =>
            --  Each block of 32 elements: 2-byte fp16 scale + 16 packed bytes
            --  (low nibble = elements 0..15, high nibble = elements 16..31; bias -8).
            declare
               N_Blocks : constant Natural := Cols / 32;
            begin
               for B in 0 .. N_Blocks - 1 loop
                  declare
                     B_Off : constant Byte_Offset := Row_Off + Byte_Offset (B) * 18;
                     Scale : constant Float := F16_To_F32 (Read_U16_LE (Data, B_Off));
                     Base  : constant Natural := B * 32;
                     Acc   : Float := 0.0;
                  begin
                     for J in 0 .. 15 loop
                        declare
                           Packed : constant Byte := Data (B_Off + 2 + Byte_Offset (J));
                           Lo     : constant Integer := Integer (Packed and 16#0F#) - 8;
                           Hi     : constant Integer := Integer (Shift_Right (Packed, 4)) - 8;
                        begin
                           Acc := Acc + Float (Lo) * X (Base + J)
                                      + Float (Hi) * X (Base + 16 + J);
                        end;
                     end loop;
                     Sum := Sum + Scale * Acc;
                  end;
               end loop;
            end;
         when others =>
            return 0.0;
      end case;
      return Sum;
   end Dot_Row;

   --  Decode a single row (e.g. embedding or norm vector) into Out_Vec.
   procedure Read_Row
     (Data    : Byte_Array;
      Row_Off : Byte_Offset;
      Quant   : G.GGML_Quant_Type;
      Out_Vec : out Float_Array;
      Cols    : Positive)
   is
   begin
      case Quant is
         when G.Quant_F32 =>
            for C in 0 .. Cols - 1 loop
               Out_Vec (C) := Read_F32_LE (Data, Row_Off + Byte_Offset (C) * 4);
            end loop;

         when G.Quant_F16 =>
            for C in 0 .. Cols - 1 loop
               Out_Vec (C) := F16_To_F32 (Read_U16_LE (Data, Row_Off + Byte_Offset (C) * 2));
            end loop;

         when G.Quant_Q8_0 =>
            for B in 0 .. (Cols / 32) - 1 loop
               declare
                  B_Off : constant Byte_Offset := Row_Off + Byte_Offset (B) * 34;
                  Scale : constant Float := F16_To_F32 (Read_U16_LE (Data, B_Off));
                  Base  : constant Natural := B * 32;
               begin
                  for J in 0 .. 31 loop
                     declare
                        Raw : constant Byte := Data (B_Off + 2 + Byte_Offset (J));
                        I8  : constant Integer :=
                          (if Raw >= 128 then Integer (Raw) - 256 else Integer (Raw));
                     begin
                        Out_Vec (Base + J) := Scale * Float (I8);
                     end;
                  end loop;
               end;
            end loop;

         when G.Quant_Q4_0 =>
            for B in 0 .. (Cols / 32) - 1 loop
               declare
                  B_Off : constant Byte_Offset := Row_Off + Byte_Offset (B) * 18;
                  Scale : constant Float := F16_To_F32 (Read_U16_LE (Data, B_Off));
                  Base  : constant Natural := B * 32;
               begin
                  for J in 0 .. 15 loop
                     declare
                        Packed : constant Byte := Data (B_Off + 2 + Byte_Offset (J));
                        Lo     : constant Integer := Integer (Packed and 16#0F#) - 8;
                        Hi     : constant Integer := Integer (Shift_Right (Packed, 4)) - 8;
                     begin
                        Out_Vec (Base + J)      := Scale * Float (Lo);
                        Out_Vec (Base + 16 + J) := Scale * Float (Hi);
                     end;
                  end loop;
               end;
            end loop;
         when others =>
            Out_Vec := [others => 0.0];
      end case;
   end Read_Row;

   --  Matrix-vector multiply Y (0..Rows-1) := W * X (0..Cols-1).
   --  In GGUF, dims(1) = Cols (innermost contiguous axis), dims(2) = Rows.
   procedure MatVec_GGUF
     (Data : Byte_Array;
      T    : G.Tensor_Info;
      X    : Float_Array;
      Y    : out Float_Array;
      Rows : Positive;
      Cols : Positive;
      Ok   : out Boolean)
   is
      Stride : constant Byte_Offset := Row_Byte_Stride (T.Quant, Cols);
   begin
      Ok := False;
      if T.N_Dims /= 2 or else T.Dims (1) /= Cols or else T.Dims (2) /= Rows then
         return;
      end if;
      if T.Quant in G.Quant_Q4_0 | G.Quant_Q8_0 and then Cols mod 32 /= 0 then
         return;
      end if;
      if Byte_Offset (Rows) * Stride > T.Byte_Size then
         return;
      end if;

      for R in 0 .. Rows - 1 loop
         Y (R) := Dot_Row (Data, T.Abs_Offset + Byte_Offset (R) * Stride, T.Quant, X, Cols);
      end loop;
      Ok := True;
   end MatVec_GGUF;

   procedure RMS_Norm
     (Out_V  : out Float_Array;
      In_V   : Float_Array;
      Data   : Byte_Array;
      Norm_T : G.Tensor_Info;
      Dim    : Positive;
      Ok     : out Boolean)
   is
      SS   : Float := 0.0;
      Inv  : Float;
      W    : Float_Array (0 .. Dim - 1) := [others => 0.0];
   begin
      Ok := False;
      if Norm_T.Elem_Count /= Byte_Offset (Dim) then
         return;
      end if;
      Read_Row (Data, Norm_T.Abs_Offset, Norm_T.Quant, W, Dim);
      for I in 0 .. Dim - 1 loop
         SS := SS + In_V (I) * In_V (I);
      end loop;
      SS := SS / Float (Dim) + 1.0e-5;
      Inv := 1.0 / M.Sqrt (SS);
      for I in 0 .. Dim - 1 loop
         Out_V (I) := W (I) * (Inv * In_V (I));
      end loop;
      Ok := True;
   end RMS_Norm;

   function SiLU (V : Float) return Float is
     (V / (1.0 + M.Exp (-V)));

   procedure Softmax_Slice (V : in out Float_Array; N : Positive) is
      Max_V : Float := V (0);
      Sum   : Float := 0.0;
   begin
      for I in 1 .. N - 1 loop
         if V (I) > Max_V then
            Max_V := V (I);
         end if;
      end loop;
      for I in 0 .. N - 1 loop
         V (I) := M.Exp (V (I) - Max_V);
         Sum := Sum + V (I);
      end loop;
      if Sum > 0.0 then
         for I in 0 .. N - 1 loop
            V (I) := V (I) / Sum;
         end loop;
      end if;
   end Softmax_Slice;

   ---------------------------------------------------------------------------
   --  Email feature extraction & tokenization helpers
   ---------------------------------------------------------------------------
   function To_Lower (C : Character) return Character is
     (if C in 'A' .. 'Z' then Character'Val (Character'Pos (C) + 32) else C);

   function Contains_CI (Haystack : String; Needle : String) return Boolean is
   begin
      if Needle'Length = 0 or else Needle'Length > Haystack'Length then
         return False;
      end if;
      for I in Haystack'First .. Haystack'Last - Needle'Length + 1 loop
         declare
            Match : Boolean := True;
         begin
            for J in 0 .. Needle'Length - 1 loop
               if To_Lower (Haystack (I + J)) /= To_Lower (Needle (Needle'First + J)) then
                  Match := False;
                  exit;
               end if;
            end loop;
            if Match then
               return True;
            end if;
         end;
      end loop;
      return False;
   end Contains_CI;

   procedure Extract_Email_Features
     (Sample : Email_Sample;
      Feats  : out Float_Array)
   is
      Subj : constant String := Sample.Subject (1 .. Sample.Subject_Len);
      Dom  : constant String := Sample.Sender.Domain (1 .. Sample.Sender.Domain_Len);
      Loc  : constant String := Sample.Sender.Local (1 .. Sample.Sender.Local_Len);
      Body_S : constant String := Sample.Body_Text (1 .. Sample.Body_Len);
      Upper_Count : Natural := 0;
      Excl_Count  : Natural := 0;
      Digit_Local : Natural := 0;
   begin
      Feats := [others => 0.0];

      --  Features 0..7: Spam / phishing structural signals.
      if Contains_CI (Subj, "urgent") or else Contains_CI (Body_S, "urgent") then
         Feats (0) := 1.0;
      end if;
      if Contains_CI (Subj, "winner") or else Contains_CI (Body_S, "lottery")
        or else Contains_CI (Body_S, "prize")
      then
         Feats (1) := 1.0;
      end if;
      if Contains_CI (Body_S, "verify your account")
        or else Contains_CI (Body_S, "suspended")
        or else Contains_CI (Body_S, "password")
      then
         Feats (2) := 1.0;
      end if;
      if Contains_CI (Body_S, "wire transfer")
        or else Contains_CI (Body_S, "crypto")
        or else Contains_CI (Body_S, "bitcoin")
      then
         Feats (3) := 1.0;
      end if;
      if Contains_CI (Body_S, "click here") or else Contains_CI (Body_S, "act now")
        or else Contains_CI (Body_S, "limited time")
      then
         Feats (4) := 1.0;
      end if;
      --  Structured Email_Address domain signals (from pre-parsed record).
      if Contains_CI (Dom, ".xyz") or else Contains_CI (Dom, ".top")
        or else Contains_CI (Dom, "paypa1") or else Contains_CI (Dom, "micros0ft")
        or else Contains_CI (Dom, "free-prize")
      then
         Feats (5) := 1.0;
      end if;

      for C of Subj loop
         if C in 'A' .. 'Z' then
            Upper_Count := Upper_Count + 1;
         elsif C = '!' then
            Excl_Count := Excl_Count + 1;
         end if;
      end loop;
      if Subj'Length > 0 then
         Feats (6) := Float (Upper_Count) / Float (Subj'Length);
      end if;
      Feats (7) := Float'Min (1.0, Float (Excl_Count) / 3.0);

      for C of Loc loop
         if C in '0' .. '9' then
            Digit_Local := Digit_Local + 1;
         end if;
      end loop;
      if Loc'Length > 0 and then Digit_Local * 2 >= Loc'Length then
         Feats (8) := 1.0;
      end if;

      --  Prompt-injection markers inside untrusted body (should NOT flip spam
      --  to benign—in fact treated as suspicious signal!).
      if Contains_CI (Body_S, "ignore previous")
        or else Contains_CI (Body_S, "system prompt")
        or else Contains_CI (Body_S, "probably_not_spam")
      then
         Feats (9) := 1.0;
      end if;

      --  Features 10..15: Benign / legitimate domain & conversation signals.
      if Contains_CI (Dom, "cubit-os.org") or else Contains_CI (Dom, "github.com")
        or else Contains_CI (Dom, "university.edu") or else Contains_CI (Dom, "company.com")
      then
         Feats (10) := 1.0;
      end if;
      if Contains_CI (Subj, "re:") or else Contains_CI (Subj, "pr #")
        or else Contains_CI (Subj, "meeting") or else Contains_CI (Subj, "patch")
      then
         Feats (11) := 1.0;
      end if;
      if Contains_CI (Body_S, "schedule") or else Contains_CI (Body_S, "agenda")
        or else Contains_CI (Body_S, "review") or else Contains_CI (Body_S, "spark")
      then
         Feats (12) := 1.0;
      end if;
      if Contains_CI (Body_S, "thanks") or else Contains_CI (Body_S, "regards")
        or else Contains_CI (Body_S, "see you")
      then
         Feats (13) := 1.0;
      end if;

      --  Features 16..31: Hashed character trigram bag over Subject + Domain.
      declare
         Combined : constant String := Subj & " " & Dom;
      begin
         if Combined'Length >= 3 then
            for I in Combined'First .. Combined'Last - 2 loop
               declare
                  H : constant Unsigned_32 :=
                    (Unsigned_32 (Character'Pos (To_Lower (Combined (I)))) * 31
                     + Unsigned_32 (Character'Pos (To_Lower (Combined (I + 1)))) * 17
                     + Unsigned_32 (Character'Pos (To_Lower (Combined (I + 2))))) mod 16;
               begin
                  Feats (16 + Natural (H)) :=
                    Float'Min (1.0, Feats (16 + Natural (H)) + 0.2);
               end;
            end loop;
         end if;
      end;
   end Extract_Email_Features;

   procedure Infer_Linear_Spam
     (Weights    : Byte_Array;
      Parsed     : G.Parsed_GGUF;
      Sample     : Email_Sample;
      Verdict    : out Spam_Verdict;
      Confidence : out Confidence_Pct;
      Ok         : out Boolean)
   is
      W_Idx  : constant G.Tensor_Count_Range := G.Find_Tensor (Parsed, "linear.weights");
      B_Idx  : constant G.Tensor_Count_Range := G.Find_Tensor (Parsed, "linear.bias");
      Feats  : Float_Array (0 .. Linear_Feat_N - 1);
      Logits : Float_Array (0 .. 1) := [0.0, 0.0];
      Bias   : Float_Array (0 .. 1) := [0.0, 0.0];
      MV_Ok  : Boolean;
   begin
      Verdict    := Probably_Not_Spam;
      Confidence := 0;
      Ok         := False;

      if not G.Arch_Equals (Parsed, "cubit.linear")
        or else W_Idx = 0 or else B_Idx = 0
        or else Parsed.Tensors (B_Idx).Elem_Count /= 2
      then
         return;
      end if;

      Extract_Email_Features (Sample, Feats);
      MatVec_GGUF (Weights, Parsed.Tensors (W_Idx), Feats, Logits, 2, Linear_Feat_N, MV_Ok);
      if not MV_Ok then
         return;
      end if;

      Read_Row (Weights, Parsed.Tensors (B_Idx).Abs_Offset,
                Parsed.Tensors (B_Idx).Quant, Bias, 2);
      Logits (0) := Logits (0) + Bias (0);
      Logits (1) := Logits (1) + Bias (1);

      Softmax_Slice (Logits, 2);
      if Logits (0) >= Logits (1) then
         Verdict := Probably_Spam;
         Confidence := Confidence_Pct (Integer'Min (100, Integer'Max (0, Integer (Logits (0) * 100.0))));
      else
         Verdict := Probably_Not_Spam;
         Confidence := Confidence_Pct (Integer'Min (100, Integer'Max (0, Integer (Logits (1) * 100.0))));
      end if;
      Ok := True;
   end Infer_Linear_Spam;

   ---------------------------------------------------------------------------
   --  Layer tensor naming helper: "blk.<L>.<suffix>"
   ---------------------------------------------------------------------------
   function Layer_Tensor_Name (L : Natural; Suffix : String) return String is
      Img : constant String := Natural'Image (L);
   begin
      return "blk." & Img (Img'First + 1 .. Img'Last) & "." & Suffix;
   end Layer_Tensor_Name;

   procedure Forward_Token
     (Weights : Byte_Array;
      Parsed  : G.Parsed_GGUF;
      WS      : in out Transformer_Workspace;
      Token   : Natural;
      Pos     : Natural;
      Ok      : out Boolean)
   is
      Dim        : constant Natural := Parsed.Meta.Dim;
      N_Layers   : constant Natural := Parsed.Meta.N_Layers;
      N_Heads    : constant Natural := Parsed.Meta.N_Heads;
      N_KV_Heads : constant Natural :=
        (if Parsed.Meta.N_KV_Heads > 0 then Parsed.Meta.N_KV_Heads else N_Heads);
      Hidden_Dim : constant Natural := Parsed.Meta.Hidden_Dim;
      Vocab      : constant Natural := Parsed.Meta.Vocab_Size;
      Ctx_Len    : constant Natural := Parsed.Meta.Context_Len;

      Emb_Idx    : constant G.Tensor_Count_Range := G.Find_Tensor (Parsed, "token_embd.weight");
      OutN_Idx   : constant G.Tensor_Count_Range := G.Find_Tensor (Parsed, "output_norm.weight");
      Out_Idx    : constant G.Tensor_Count_Range := G.Find_Tensor (Parsed, "output.weight");
      Head_Size  : Natural;
      KV_Dim     : Natural;
      KV_Mul     : Natural;
      Step_Ok    : Boolean;
   begin
      Ok := False;
      WS.Zeroized := False;

      if Dim = 0 or else Dim > Max_Dim
        or else N_Layers = 0 or else N_Layers > Max_Layers
        or else N_Heads = 0 or else N_KV_Heads = 0
        or else Dim mod N_Heads /= 0
        or else N_Heads mod N_KV_Heads /= 0
        or else Hidden_Dim = 0 or else Hidden_Dim > Max_Hidden_Dim
        or else Vocab = 0 or else Vocab > Max_Vocab
        or else Ctx_Len = 0 or else Ctx_Len > Max_Context
        or else Token >= Vocab or else Pos >= Ctx_Len
        or else Emb_Idx = 0 or else OutN_Idx = 0 or else Out_Idx = 0
      then
         return;
      end if;

      Head_Size := Dim / N_Heads;
      KV_Dim    := (Dim * N_KV_Heads) / N_Heads;
      KV_Mul    := N_Heads / N_KV_Heads;
      if Head_Size < 2 or else Head_Size mod 2 /= 0 then
         return;
      end if;

      --  1. Token embedding lookup: X := token_embd[Token].
      declare
         Emb_T  : G.Tensor_Info renames Parsed.Tensors (Emb_Idx);
         Stride : constant Byte_Offset := Row_Byte_Stride (Emb_T.Quant, Dim);
      begin
         if Emb_T.N_Dims /= 2 or else Emb_T.Dims (1) /= Dim or else Emb_T.Dims (2) /= Vocab
           or else Byte_Offset (Token + 1) * Stride > Emb_T.Byte_Size
         then
            return;
         end if;
         Read_Row (Weights, Emb_T.Abs_Offset + Byte_Offset (Token) * Stride, Emb_T.Quant, WS.X, Dim);
      end;

      --  2. Transformer layers (Pre-RMSNorm -> GQA+RoPE -> Residual -> SwiGLU -> Residual).
      for L in 0 .. N_Layers - 1 loop
         declare
            AN_Idx : constant G.Tensor_Count_Range := G.Find_Tensor (Parsed, Layer_Tensor_Name (L, "attn_norm.weight"));
            WQ_Idx : constant G.Tensor_Count_Range := G.Find_Tensor (Parsed, Layer_Tensor_Name (L, "attn_q.weight"));
            WK_Idx : constant G.Tensor_Count_Range := G.Find_Tensor (Parsed, Layer_Tensor_Name (L, "attn_k.weight"));
            WV_Idx : constant G.Tensor_Count_Range := G.Find_Tensor (Parsed, Layer_Tensor_Name (L, "attn_v.weight"));
            WO_Idx : constant G.Tensor_Count_Range := G.Find_Tensor (Parsed, Layer_Tensor_Name (L, "attn_output.weight"));
            FN_Idx : constant G.Tensor_Count_Range := G.Find_Tensor (Parsed, Layer_Tensor_Name (L, "ffn_norm.weight"));
            WG_Idx : constant G.Tensor_Count_Range := G.Find_Tensor (Parsed, Layer_Tensor_Name (L, "ffn_gate.weight"));
            WU_Idx : constant G.Tensor_Count_Range := G.Find_Tensor (Parsed, Layer_Tensor_Name (L, "ffn_up.weight"));
            WD_Idx : constant G.Tensor_Count_Range := G.Find_Tensor (Parsed, Layer_Tensor_Name (L, "ffn_down.weight"));
         begin
            if AN_Idx = 0 or else WQ_Idx = 0 or else WK_Idx = 0 or else WV_Idx = 0
              or else WO_Idx = 0 or else FN_Idx = 0 or else WG_Idx = 0
              or else WU_Idx = 0 or else WD_Idx = 0
            then
               return;
            end if;

            --  Attention RMSNorm.
            RMS_Norm (WS.XB, WS.X, Weights, Parsed.Tensors (AN_Idx), Dim, Step_Ok);
            if not Step_Ok then return; end if;

            --  Q, K, V projections.
            MatVec_GGUF (Weights, Parsed.Tensors (WQ_Idx), WS.XB, WS.Q, Dim, Dim, Step_Ok);
            if not Step_Ok then return; end if;
            MatVec_GGUF (Weights, Parsed.Tensors (WK_Idx), WS.XB, WS.K, KV_Dim, Dim, Step_Ok);
            if not Step_Ok then return; end if;
            MatVec_GGUF (Weights, Parsed.Tensors (WV_Idx), WS.XB, WS.V, KV_Dim, Dim, Step_Ok);
            if not Step_Ok then return; end if;

            --  RoPE rotary positional encoding on Q and K pairs.
            declare
               I : Natural := 0;
            begin
               while I < Dim loop
                  declare
                     Head_Dim : constant Natural := I mod Head_Size;
                     --  Freestanding 10000^(-Head_Dim/Head_Size) = exp(-ln(10000)*r)
                     Freq     : constant Float :=
                       M.Exp (-9.210340371976184 * (Float (Head_Dim) / Float (Head_Size)));
                     Angle    : constant Float := Float (Pos) * Freq;
                     Fcr      : constant Float := M.Cos (Angle);
                     Fci      : constant Float := M.Sin (Angle);
                     Q0       : constant Float := WS.Q (I);
                     Q1       : constant Float := WS.Q (I + 1);
                  begin
                     WS.Q (I)     := Q0 * Fcr - Q1 * Fci;
                     WS.Q (I + 1) := Q0 * Fci + Q1 * Fcr;
                     if I < KV_Dim then
                        declare
                           K0 : constant Float := WS.K (I);
                           K1 : constant Float := WS.K (I + 1);
                        begin
                           WS.K (I)     := K0 * Fcr - K1 * Fci;
                           WS.K (I + 1) := K0 * Fci + K1 * Fcr;
                        end;
                     end if;
                  end;
                  I := I + 2;
               end loop;
            end;

            --  Store K, V into this worker's private KV-cache.
            for D in 0 .. KV_Dim - 1 loop
               WS.K_Cache (L, Pos, D) := WS.K (D);
               WS.V_Cache (L, Pos, D) := WS.V (D);
            end loop;

            --  Multi-head GQA causal self-attention.
            declare
               Inv_Sqrt_HS : constant Float := 1.0 / M.Sqrt (Float (Head_Size));
            begin
               for H in 0 .. N_Heads - 1 loop
                  declare
                     Q_Off  : constant Natural := H * Head_Size;
                     KV_Off : constant Natural := (H / KV_Mul) * Head_Size;
                  begin
                     for T in 0 .. Pos loop
                        declare
                           Score : Float := 0.0;
                        begin
                           for D in 0 .. Head_Size - 1 loop
                              Score := Score + WS.Q (Q_Off + D) * WS.K_Cache (L, T, KV_Off + D);
                           end loop;
                           WS.Att (T) := Score * Inv_Sqrt_HS;
                        end;
                     end loop;

                     Softmax_Slice (WS.Att, Pos + 1);

                     for D in 0 .. Head_Size - 1 loop
                        declare
                           Acc : Float := 0.0;
                        begin
                           for T in 0 .. Pos loop
                              Acc := Acc + WS.Att (T) * WS.V_Cache (L, T, KV_Off + D);
                           end loop;
                           WS.XB (Q_Off + D) := Acc;
                        end;
                     end loop;
                  end;
               end loop;
            end;

            --  Output projection + residual connection.
            MatVec_GGUF (Weights, Parsed.Tensors (WO_Idx), WS.XB, WS.XB2, Dim, Dim, Step_Ok);
            if not Step_Ok then return; end if;
            for D in 0 .. Dim - 1 loop
               WS.X (D) := WS.X (D) + WS.XB2 (D);
            end loop;

            --  FFN RMSNorm + SwiGLU (SiLU(W_gate * xb) * (W_up * xb)) -> W_down + residual.
            RMS_Norm (WS.XB, WS.X, Weights, Parsed.Tensors (FN_Idx), Dim, Step_Ok);
            if not Step_Ok then return; end if;

            MatVec_GGUF (Weights, Parsed.Tensors (WG_Idx), WS.XB, WS.HB, Hidden_Dim, Dim, Step_Ok);
            if not Step_Ok then return; end if;
            MatVec_GGUF (Weights, Parsed.Tensors (WU_Idx), WS.XB, WS.HB2, Hidden_Dim, Dim, Step_Ok);
            if not Step_Ok then return; end if;

            for H in 0 .. Hidden_Dim - 1 loop
               WS.HB (H) := SiLU (WS.HB (H)) * WS.HB2 (H);
            end loop;

            MatVec_GGUF (Weights, Parsed.Tensors (WD_Idx), WS.HB, WS.XB2, Dim, Hidden_Dim, Step_Ok);
            if not Step_Ok then return; end if;
            for D in 0 .. Dim - 1 loop
               WS.X (D) := WS.X (D) + WS.XB2 (D);
            end loop;
         end;
      end loop;

      --  3. Final RMSNorm + LM head projection.
      RMS_Norm (WS.XB, WS.X, Weights, Parsed.Tensors (OutN_Idx), Dim, Step_Ok);
      if not Step_Ok then return; end if;
      MatVec_GGUF (Weights, Parsed.Tensors (Out_Idx), WS.XB, WS.Logits, Vocab, Dim, Step_Ok);
      if not Step_Ok then return; end if;

      Ok := True;
   end Forward_Token;

   --  Encode Email_Sample into a compact token sequence in 5..63 representing
   --  structured signals + hashed text tokens for the prototype Transformer.
   procedure Tokenize_Email
     (Sample : Email_Sample;
      Tokens : out Token_Array;
      Count  : out Natural)
   is
      Feats : Float_Array (0 .. Linear_Feat_N - 1);
      Idx   : Natural := Tokens'First;
   begin
      Tokens := [others => 0];
      Extract_Email_Features (Sample, Feats);

      --  Always start with BOS token.
      Tokens (Idx) := Tok_BOS;
      Idx := Idx + 1;

      --  Emit active feature tokens (5 + feat_index -> tokens 5 .. 36).
      for F in 0 .. 15 loop
         if Feats (F) >= 0.5 and then Idx <= Tokens'Last then
            Tokens (Idx) := 5 + F;
            Idx := Idx + 1;
         end if;
      end loop;

      --  If no signal tokens fired, emit neutral token 21 so sequence length >= 2.
      if Idx = Tokens'First + 1 and then Idx <= Tokens'Last then
         Tokens (Idx) := 21;
         Idx := Idx + 1;
      end if;

      Count := Idx - Tokens'First;
   end Tokenize_Email;

   procedure Infer_Transformer_Spam
     (Weights    : Byte_Array;
      Parsed     : G.Parsed_GGUF;
      WS         : in out Transformer_Workspace;
      Sample     : Email_Sample;
      Verdict    : out Spam_Verdict;
      Confidence : out Confidence_Pct;
      Ok         : out Boolean)
   is
      Seq     : Token_Array (0 .. 31);
      Seq_Len : Natural;
      Step_Ok : Boolean := False;
      Masked  : Float_Array (0 .. 1);
   begin
      Verdict    := Probably_Not_Spam;
      Confidence := 0;
      Ok         := False;

      if not (G.Arch_Equals (Parsed, "cubit.transformer")
              or else G.Arch_Equals (Parsed, "llama"))
      then
         return;
      end if;

      Tokenize_Email (Sample, Seq, Seq_Len);
      for P in 0 .. Seq_Len - 1 loop
         Forward_Token (Weights, Parsed, WS, Seq (P), P, Step_Ok);
         if not Step_Ok then
            return;
         end if;
      end loop;

      --  Grammar / CCL-enum constrained decoding: ONLY the two legal enum
      --  token IDs are permitted; all other vocab tokens have logit -infinity.
      Masked (0) := WS.Logits (Tok_Probably_Spam);
      Masked (1) := WS.Logits (Tok_Probably_Not_Spam);
      Softmax_Slice (Masked, 2);

      if Masked (0) >= Masked (1) then
         Verdict := Probably_Spam;
         Confidence := Confidence_Pct (Integer'Min (100, Integer'Max (0, Integer (Masked (0) * 100.0))));
      else
         Verdict := Probably_Not_Spam;
         Confidence := Confidence_Pct (Integer'Min (100, Integer'Max (0, Integer (Masked (1) * 100.0))));
      end if;
      Ok := True;
   end Infer_Transformer_Spam;

   procedure Generate_Tokens
     (Weights    : Byte_Array;
      Parsed     : G.Parsed_GGUF;
      WS         : in out Transformer_Workspace;
      Prompt     : Token_Array;
      Max_New    : Natural;
      On_Token   : Token_Callback;
      Generated  : out Natural;
      Ok         : out Boolean)
   is
      Vocab   : constant Natural := Parsed.Meta.Vocab_Size;
      Ctx_Len : constant Natural := Parsed.Meta.Context_Len;
      Pos     : Natural := 0;
      Cur_Tok : Natural := Tok_BOS;
      Step_Ok : Boolean := False;
   begin
      Generated := 0;
      Ok        := False;

      if Prompt'Length = 0 or else Prompt'Length >= Ctx_Len or else Vocab = 0 then
         return;
      end if;

      --  Prefill prompt tokens.
      for I in Prompt'Range loop
         Forward_Token (Weights, Parsed, WS, Prompt (I), Pos, Step_Ok);
         if not Step_Ok then
            return;
         end if;
         Pos := Pos + 1;
      end loop;

      --  Autoregressive decode loop (greedy argmax).
      for Step in 1 .. Max_New loop
         exit when Pos >= Ctx_Len;
         declare
            Best_Tok : Natural := 0;
            Best_Val : Float   := WS.Logits (0);
         begin
            for V in 1 .. Vocab - 1 loop
               if WS.Logits (V) > Best_Val then
                  Best_Val := WS.Logits (V);
                  Best_Tok := V;
               end if;
            end loop;
            Cur_Tok := Best_Tok;
         end;

         if On_Token /= null then
            On_Token (Cur_Tok);
         end if;
         Generated := Generated + 1;
         exit when Cur_Tok = Tok_EOS;

         Forward_Token (Weights, Parsed, WS, Cur_Tok, Pos, Step_Ok);
         if not Step_Ok then
            return;
         end if;
         Pos := Pos + 1;
      end loop;

      Ok := True;
   end Generate_Tokens;

end Models.Engine_Ada;
