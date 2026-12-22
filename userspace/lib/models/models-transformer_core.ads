-------------------------------------------------------------------------------
--  CuBit Models Library — Freestanding Pure-Ada Decoder Transformer Core
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  100% freestanding, zero-libm, zero-Ada-tasking Decoder Transformer engine
--  for bare-metal CuBit OS (and hosted callers).
--
--  @description
--  Runs directly over a SPARK-verified Models.GGUF buffer (including read-only
--  mapped CuBit Memory_Objects) using:
--    * All 13 standard GGUF quant formats via SPARK-proved Models.Quant_Kernels
--    * Freestanding SPARK-proved Models.Math (zero libm dependency)
--    * Fused QKV & Gate+Up+SwiGLU parallel dispatches (4 barriers/layer)
--    * Batched prompt prefill (Forward_Tokens, B=32 MatMat GEMM)
--    * FP16 KV-cache (halves RAM & long-context Attention bandwidth)
--    * Parallel GQA Causal Self-Attention across query heads
--    * High-water-mark Zeroize_Session including quantized activation buffers
-------------------------------------------------------------------------------
pragma Ada_2022;
with System;
with Models.GGUF;
with Models.Quant_Kernels;

package Models.Transformer_Core is
   package QK renames Models.Quant_Kernels;

   subtype Float_Array        is QK.Float_Array;
   subtype Float_Array_Access is QK.Float_Array_Access;
   subtype U16_Array          is QK.U16_Array;
   subtype U16_Array_Access   is QK.U16_Array_Access;
   type Token_Id_Array is array (Natural range <>) of Natural;

   type Job_Kind is
     (Job_MatVec,
      Job_QKV,
      Job_Gate_Up_SwiGLU,
      Job_Attention,
      Job_MatMat,
      Job_QKV_Batch,
      Job_Gate_Up_SwiGLU_Batch,
      Job_Attention_Batch);

   --  Pure value descriptor for any parallelized Transformer stage.
   --  Dispatched by Cubit_MatVec_Pool across native CuBit.Threads workers.
   type Parallel_Job is record
      Kind         : Job_Kind             := Job_MatVec;
      Weights_Addr : System.Address       := System.Null_Address;
      Weights_Len  : Positive_Byte_Offset := 1;
      Tensor       : Models.GGUF.Tensor_Info;
      Tensor2      : Models.GGUF.Tensor_Info;
      Tensor3      : Models.GGUF.Tensor_Info;
      Row_Step     : QK.Row_Stride_Bytes  := 0;
      Row_Step2    : QK.Row_Stride_Bytes  := 0;
      Row_Step3    : QK.Row_Stride_Bytes  := 0;
      Cols         : Positive           := 1;
      Rows         : Positive           := 1;
      Rows2        : Positive           := 1;
      Rows3        : Positive           := 1;
      B_Count      : QK.Batch_Count     := 1;
      X_F32        : Float_Array_Access := null;
      X_Q8         : QK.Q8_Act_Access   := null;
      X_Q8K        : QK.Q8K_Act_Access  := null;
      Y_Out        : Float_Array_Access := null;
      Y_Out2       : Float_Array_Access := null;
      Y_Out3       : Float_Array_Access := null;
      K_Cache      : U16_Array_Access   := null;
      V_Cache      : U16_Array_Access   := null;
      Att_Buf      : Float_Array_Access := null;
      Layer_Base   : Natural            := 0;
      Start_Pos    : Natural            := 0;
      Max_Ctx      : Positive           := 1;
      N_Heads      : Positive           := 1;
      KV_Dim       : Positive           := 1;
      KV_Mul         : Positive           := 1;
      Head_Size      : Positive           := 1;
      Inv_Sqrt_H     : Float              := 1.0;
      Use_GeGLU      : Boolean            := False;
      SWA_Window     : Natural            := 0;
      Attn_Logit_Cap : Float              := 0.0;
   end record;

   --  Execute worker slice Id (0 .. N_Threads - 1) of a Parallel_Job.
   procedure Execute_Job_Slice
     (Job       : Parallel_Job;
      Id        : Natural;
      N_Threads : Positive);

   --  Optional parallel dispatcher callback (e.g. Cubit_MatVec_Pool.Dispatch).
   --  When null, jobs execute directly on the calling thread.
   type Parallel_Dispatch_Proc is access procedure (Job : Parallel_Job);

   type Layer_Tensors is record
      Attn_Norm   : Models.GGUF.Tensor_Info;
      Attn_Q      : Models.GGUF.Tensor_Info;
      Attn_K      : Models.GGUF.Tensor_Info;
      Attn_V      : Models.GGUF.Tensor_Info;
      Has_Q_Bias  : Boolean := False;
      Has_K_Bias  : Boolean := False;
      Has_V_Bias  : Boolean := False;
      Attn_Q_Bias : Models.GGUF.Tensor_Info;
      Attn_K_Bias : Models.GGUF.Tensor_Info;
      Attn_V_Bias : Models.GGUF.Tensor_Info;
      Has_Q_Norm  : Boolean := False;
      Has_K_Norm  : Boolean := False;
      Attn_Q_Norm : Models.GGUF.Tensor_Info;
      Attn_K_Norm : Models.GGUF.Tensor_Info;
      Attn_Output        : Models.GGUF.Tensor_Info;
      Has_Post_Attn_Norm : Boolean := False;
      Post_Attn_Norm     : Models.GGUF.Tensor_Info;
      FFN_Norm           : Models.GGUF.Tensor_Info;
      FFN_Gate           : Models.GGUF.Tensor_Info;
      FFN_Up             : Models.GGUF.Tensor_Info;
      FFN_Down           : Models.GGUF.Tensor_Info;
      Has_Post_FFN_Norm  : Boolean := False;
      Post_FFN_Norm      : Models.GGUF.Tensor_Info;
      Is_SWA             : Boolean := False;
   end record;

   type Layer_Array is array (Natural range <>) of Layer_Tensors;
   type Layer_Array_Access is access Layer_Array;

   type Compiled_Model is limited record
      Ready         : Boolean              := False;
      Weights_Addr  : System.Address       := System.Null_Address;
      Weights_Len   : Byte_Offset          := 0;
      Dim           : Natural              := 0;
      Q_Dim         : Natural              := 0;
      N_Layers      : Natural              := 0;
      N_Heads       : Natural              := 0;
      N_KV_Heads    : Natural              := 0;
      Head_Size     : Natural              := 0;
      KV_Dim        : Natural              := 0;
      KV_Mul        : Natural              := 1;
      Hidden_Dim    : Natural              := 0;
      Vocab_Size    : Natural              := 0;
      Max_Ctx       : Natural              := 0;
      RMS_Eps          : Float                := 1.0e-5;
      Rope_Base        : Float                := 10_000.0;
      Rope_Base_Local  : Float                := 0.0;
      Use_Neox_Rope    : Boolean              := False;
      Scale_Embeddings : Boolean              := False;
      Use_GeGLU        : Boolean              := False;
      SWA_Window       : Natural              := 0;
      Attn_Logit_Cap   : Float                := 0.0;
      Final_Logit_Cap  : Float                := 0.0;
      BOS_Id           : Natural              := 1;
      EOS_Id           : Natural              := 2;
      Token_Embd       : Models.GGUF.Tensor_Info;
      Output_Norm      : Models.GGUF.Tensor_Info;
      Output_Proj      : Models.GGUF.Tensor_Info;
      Layers           : Layer_Array_Access   := null;
      Rope_Cos         : Float_Array_Access   := null;
      Rope_Sin         : Float_Array_Access   := null;
      Rope_Cos_Local   : Float_Array_Access   := null;
      Rope_Sin_Local   : Float_Array_Access   := null;
   end record;

   type Runtime_Session is limited record
      Active         : Boolean                := False;
      Dim            : Natural                := 0;
      KV_Dim         : Natural                := 0;
      N_Layers       : Natural                := 0;
      N_Heads        : Natural                := 0;
      Max_Ctx        : Natural                := 0;
      Vocab          : Natural                := 0;
      High_Water_Pos : Natural                := 0;
      X              : Float_Array_Access     := null;
      XB             : Float_Array_Access     := null;
      XB2            : Float_Array_Access     := null;
      Q              : Float_Array_Access     := null;
      K              : Float_Array_Access     := null;
      V              : Float_Array_Access     := null;
      HB             : Float_Array_Access     := null;
      HB2            : Float_Array_Access     := null;
      Att            : Float_Array_Access     := null;
      Logits         : Float_Array_Access     := null;
      K_Cache        : U16_Array_Access       := null;
      V_Cache        : U16_Array_Access       := null;
      X_Q8           : QK.Q8_Act_Access       := null;
      X_Q8K          : QK.Q8K_Act_Access      := null;
      BX             : Float_Array_Access     := null;
      BXB            : Float_Array_Access     := null;
      BXB2           : Float_Array_Access     := null;
      BQ             : Float_Array_Access     := null;
      BK             : Float_Array_Access     := null;
      BV             : Float_Array_Access     := null;
      BHB            : Float_Array_Access     := null;
      BHB2           : Float_Array_Access     := null;
      Dispatch       : Parallel_Dispatch_Proc := null;
   end record;

   --  Compile a SPARK-verified GGUF model mapped at Weights_Addr (Weights_Len bytes).
   procedure Compile
     (Weights_Addr : System.Address;
      Weights_Len  : Positive_Byte_Offset;
      Parsed       : Models.GGUF.Parsed_GGUF;
      Max_Ctx      : Positive := 2048;
      Model        : out Compiled_Model;
      Ok           : out Boolean);

   procedure Free_Model (Model : in out Compiled_Model);

   --  Estimate total runtime session RAM (FP16 KV-cache + batch scratch) in MiB.
   function Session_Ram_MiB (Model : Compiled_Model) return Models.MiB_Count;

   procedure Create_Session
     (Model    : Compiled_Model;
      Sess     : in out Runtime_Session;
      Dispatch : Parallel_Dispatch_Proc := null);

   procedure Zeroize_Session (Sess : in out Runtime_Session);
   procedure Destroy_Session (Sess : in out Runtime_Session);

   procedure Forward_Token
     (Model          : Compiled_Model;
      Sess           : in out Runtime_Session;
      Token          : Natural;
      Pos            : Natural;
      Compute_Logits : Boolean := True);

   --  Batched prompt prefill (micro-batches of up to 32 tokens via MatMat).
   procedure Forward_Tokens
     (Model               : Compiled_Model;
      Sess                : in out Runtime_Session;
      Tokens              : Token_Id_Array;
      Start_Pos           : Natural;
      Compute_Last_Logits : Boolean := True);

   function Argmax_Logit
     (Model : Compiled_Model;
      Sess  : Runtime_Session) return Natural;

   procedure Score_Token_Choices
     (Model   : Compiled_Model;
      Sess    : in out Runtime_Session;
      Choices : Token_Id_Array;
      Probs   : out Float_Array);

end Models.Transformer_Core;
