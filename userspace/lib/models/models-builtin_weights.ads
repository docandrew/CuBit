-------------------------------------------------------------------------------
--  CuBit Models Library — Built-in Freestanding GGUF v3 Weight Generator
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Freestanding GGUF v3 binary weight builder (F32 classical linear + Q8_0 /
--  Q4_0 2-layer GQA+RoPE+SwiGLU Transformers) so models.svc boots with real,
--  SHA-256-verified, SPARK-GGUF-verified local models immediately on CuBit.
-------------------------------------------------------------------------------
pragma Ada_2022;
with Models.Broker;
with Models.GGUF;

package Models.Builtin_Weights is

   function Build_Linear_Spam_GGUF
     (Quant : Models.GGUF.GGML_Quant_Type := Models.GGUF.Quant_F32)
      return Models.Broker.Byte_Array_Const_Access;

   function Build_Transformer_Spam_GGUF
     (Quant : Models.GGUF.GGML_Quant_Type := Models.GGUF.Quant_Q8_0)
      return Models.Broker.Byte_Array_Const_Access;

end Models.Builtin_Weights;
