-------------------------------------------------------------------------------
--  CuBit Models Prototype
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure-Ada 2022 Classical ML & Decoder Transformer inference engine reading
--  SPARK-verified GGUF v2/v3 weight buffers (F32, F16, Q8_0, Q4_0).
--
--  @description
--  Zero external libraries. Supports:
--    * Quantized & float matvec kernels (F32, F16, Q8_0, Q4_0)
--    * Classical ML ("cubit.linear") microsecond typed classifiers
--    * Decoder Transformer ("llama" / "cubit.transformer"): RMSNorm, RoPE,
--      GQA KV-cache attention, SwiGLU FFN, LM head
--    * Single-pass CCL enum logit masking (typed functions) AND streaming
--      autoregressive token generation (general agents)
--    * Explicit Zeroize of KV-cache and scratch activations for Shielded zones
-------------------------------------------------------------------------------
pragma Ada_2022;
with Models.GGUF;

package Models.Engine_Ada is

   --  Bounded static dimensions for the prototype's stack/arena-friendly
   --  Transformer worker (zero dynamic heap fragmentation inside worker).
   Max_Dim        : constant := 256;
   Max_Hidden_Dim : constant := 512;
   Max_Layers     : constant := 8;
   Max_Context    : constant := 128;
   Max_Vocab      : constant := 256;
   Linear_Feat_N  : constant := 32;

   type Float_Array is array (Natural range <>) of Float;

   --  Mutable per-worker state (NEVER shared across Trust Domains; scrubbed
   --  by Zeroize on return for Local_Shielded invocations).
   type KV_Matrix is array (0 .. Max_Layers - 1,
                            0 .. Max_Context - 1,
                            0 .. Max_Dim - 1) of Float;

   type Transformer_Workspace is record
      X         : Float_Array (0 .. Max_Dim - 1)        := [others => 0.0];
      XB        : Float_Array (0 .. Max_Dim - 1)        := [others => 0.0];
      XB2       : Float_Array (0 .. Max_Dim - 1)        := [others => 0.0];
      Q         : Float_Array (0 .. Max_Dim - 1)        := [others => 0.0];
      K         : Float_Array (0 .. Max_Dim - 1)        := [others => 0.0];
      V         : Float_Array (0 .. Max_Dim - 1)        := [others => 0.0];
      HB        : Float_Array (0 .. Max_Hidden_Dim - 1) := [others => 0.0];
      HB2       : Float_Array (0 .. Max_Hidden_Dim - 1) := [others => 0.0];
      Att       : Float_Array (0 .. Max_Context - 1)    := [others => 0.0];
      Logits    : Float_Array (0 .. Max_Vocab - 1)      := [others => 0.0];
      K_Cache   : KV_Matrix                             := [others => [others => [others => 0.0]]];
      V_Cache   : KV_Matrix                             := [others => [others => [others => 0.0]]];
      Zeroized  : Boolean                               := True;
   end record;

   type Transformer_Workspace_Access is access all Transformer_Workspace;

   --  Reserved token IDs for the prototype's tiny vocab (also used for
   --  CCL enum logit-masking demonstration).
   Tok_BOS               : constant Natural := 1;
   Tok_EOS               : constant Natural := 2;
   Tok_Probably_Spam     : constant Natural := 3;
   Tok_Probably_Not_Spam : constant Natural := 4;

   --  Scrub all mutable KV-cache and activation buffers to 0.0.
   procedure Zeroize (WS : in out Transformer_Workspace);

   --  IEEE 754 half-precision (binary16) -> Float32 conversion.
   function F16_To_F32 (Bits : Unsigned_16) return Float;

   --  Deterministic 32-dim feature extractor for validated Email_Sample.
   procedure Extract_Email_Features
     (Sample : Email_Sample;
      Feats  : out Float_Array)
   with
      Pre => Feats'First = 0 and then Feats'Length = Linear_Feat_N;

   --  Classical ML ("cubit.linear") GGUF inference for Email_Sample -> Spam_Verdict.
   procedure Infer_Linear_Spam
     (Weights    : Byte_Array;
      Parsed     : Models.GGUF.Parsed_GGUF;
      Sample     : Email_Sample;
      Verdict    : out Spam_Verdict;
      Confidence : out Confidence_Pct;
      Ok         : out Boolean)
   with
      Pre => Weights'First = 0
             and then Parsed.Valid
             and then Models.GGUF.Tensor_Bounds_Valid (Parsed, Weights'Length);

   --  Full Decoder Transformer ("cubit.transformer" / "llama") single-token
   --  forward step; writes logits (0 .. Vocab_Size - 1) into WS.Logits.
   procedure Forward_Token
     (Weights : Byte_Array;
      Parsed  : Models.GGUF.Parsed_GGUF;
      WS      : in out Transformer_Workspace;
      Token   : Natural;
      Pos     : Natural;
      Ok      : out Boolean)
   with
      Pre => Weights'First = 0
             and then Parsed.Valid
             and then Models.GGUF.Tensor_Bounds_Valid (Parsed, Weights'Length);

   --  Transformer typed classification with strict CCL enum logit masking
   --  over {Tok_Probably_Spam, Tok_Probably_Not_Spam}.
   procedure Infer_Transformer_Spam
     (Weights    : Byte_Array;
      Parsed     : Models.GGUF.Parsed_GGUF;
      WS         : in out Transformer_Workspace;
      Sample     : Email_Sample;
      Verdict    : out Spam_Verdict;
      Confidence : out Confidence_Pct;
      Ok         : out Boolean)
   with
      Pre => Weights'First = 0
             and then Parsed.Valid
             and then Models.GGUF.Tensor_Bounds_Valid (Parsed, Weights'Length);

   --  Autoregressive token generation for general agents (greedy top-1).
   type Token_Callback is access procedure (Token_Id : Natural);

   type Token_Array is array (Natural range <>) of Natural;

   procedure Generate_Tokens
     (Weights    : Byte_Array;
      Parsed     : Models.GGUF.Parsed_GGUF;
      WS         : in out Transformer_Workspace;
      Prompt     : Token_Array;
      Max_New    : Natural;
      On_Token   : Token_Callback;
      Generated  : out Natural;
      Ok         : out Boolean)
   with
      Pre => Weights'First = 0
             and then Parsed.Valid
             and then Models.GGUF.Tensor_Bounds_Valid (Parsed, Weights'Length);

end Models.Engine_Ada;
