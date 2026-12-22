-------------------------------------------------------------------------------
--  CuBit Models Prototype Tests
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Real GGUF v3 binary weight builder (F32, Q8_0, Q4_0) for classical linear
--  and multi-layer GQA+RoPE+SwiGLU Transformer prototype weights.
-------------------------------------------------------------------------------
pragma Ada_2022;
with Models;
with Models.Broker;
with Models.GGUF;

package GGUF_Builder is

   --  Build a real GGUF v3 "cubit.linear" binary weight artifact for email
   --  classification (32 features -> 2 logits: Spam / Not_Spam).
   function Build_Linear_Spam_GGUF
     (Quant : Models.GGUF.GGML_Quant_Type := Models.GGUF.Quant_F32)
      return Models.Broker.Byte_Array_Const_Access;

   --  Build a real GGUF v3 "cubit.transformer" binary weight artifact
   --  (2 layers, Dim=32, 4 Q heads, 2 KV heads (GQA), Hidden=64, Vocab=64,
   --  Ctx=32) quantized in Q8_0 or Q4_0!
   function Build_Transformer_Spam_GGUF
     (Quant : Models.GGUF.GGML_Quant_Type := Models.GGUF.Quant_Q8_0)
      return Models.Broker.Byte_Array_Const_Access;

   --  Synthetic Qwen 3 GGUF (per-head QK-RMSNorm + NeoX RoPE, Q8_0).
   function Build_Qwen3_Tiny_GGUF
      return Models.Broker.Byte_Array_Const_Access;

   --  Synthetic Gemma 3 GGUF (sqrt(dim) embed scale, GeGLU, QK-RMSNorm,
   --  post-attention & post-FFN RMSNorms, SWA + local/global RoPE, softcapping).
   function Build_Gemma3_Tiny_GGUF
      return Models.Broker.Byte_Array_Const_Access;

   --  Synthetic Inkling 2 Loop-MoE GGUF (4 phys layers, 2x loop -> 6 logical
   --  slots, 4 MoE experts top-2, ShortConv l_cache=4, RelAttn + Sinks + SWA).
   function Build_Inkling2_Tiny_GGUF
      return Models.Broker.Byte_Array_Const_Access;

end GGUF_Builder;
