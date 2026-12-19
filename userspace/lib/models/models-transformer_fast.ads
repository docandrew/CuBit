-------------------------------------------------------------------------------
--  CuBit Models Prototype
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  High-performance, multi-threaded, pure-Ada 2022 Decoder Transformer engine
--  for real GGUF v2/v3 LLMs (Llama 3, Qwen 2.5, SmolLM2, Gemma, Mistral).
--
--  @description
--  Zero C/C++/OpenMP dependencies. Reads SPARK-verified Models.GGUF buffers:
--    * All 13 standard GGUF quant formats via Ada-generic Models.Quant_Kernels
--    * Pre-resolved layer tensor table + optional QKV biases (Qwen2/2.5)
--    * Supports tied embeddings (output.weight -> token_embd.weight)
--    * Supports both NORM (Llama/SmolLM2) and NEOX (Qwen2/Gemma) RoPE
--    * Persistent Ada worker task pool (1..16 threads) with atomic spin barrier
--    * Full-vocab greedy decode AND ultra-fast constrained-enum LM head scoring
-------------------------------------------------------------------------------
pragma Ada_2022;
with Models.GGUF;
with Models.Quant_Kernels;

package Models.Transformer_Fast is
   package QK renames Models.Quant_Kernels;

   type Byte_Array_Const_Access is access constant Byte_Array;
   subtype Float_Array        is QK.Float_Array;
   subtype Float_Array_Access is QK.Float_Array_Access;
   type Token_Id_Array is array (Natural range <>) of Natural;

   Max_Threads : constant := 16;
   subtype Thread_Count is Positive range 1 .. Max_Threads;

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
      Attn_Output : Models.GGUF.Tensor_Info;
      FFN_Norm    : Models.GGUF.Tensor_Info;
      FFN_Gate    : Models.GGUF.Tensor_Info;
      FFN_Up      : Models.GGUF.Tensor_Info;
      FFN_Down    : Models.GGUF.Tensor_Info;
   end record;

   type Layer_Array is array (Natural range <>) of Layer_Tensors;
   type Layer_Array_Access is access Layer_Array;

   type Compiled_Model is limited record
      Ready         : Boolean                 := False;
      Weights       : Byte_Array_Const_Access := null;
      Dim           : Natural                 := 0;
      N_Layers      : Natural                 := 0;
      N_Heads       : Natural                 := 0;
      N_KV_Heads    : Natural                 := 0;
      Head_Size     : Natural                 := 0;
      KV_Dim        : Natural                 := 0;
      KV_Mul        : Natural                 := 1;
      Hidden_Dim    : Natural                 := 0;
      Vocab_Size    : Natural                 := 0;
      Max_Ctx       : Natural                 := 0;
      RMS_Eps       : Float                   := 1.0e-5;
      Rope_Base     : Float                   := 10_000.0;
      Use_Neox_Rope : Boolean                 := False;
      BOS_Id        : Natural                 := 1;
      EOS_Id        : Natural                 := 2;
      Token_Embd    : Models.GGUF.Tensor_Info;
      Output_Norm   : Models.GGUF.Tensor_Info;
      Output_Proj   : Models.GGUF.Tensor_Info;
      Layers        : Layer_Array_Access      := null;
      --  Precomputed RoPE tables: index = Pos * (Head_Size / 2) + Pair.
      Rope_Cos      : Float_Array_Access      := null;
      Rope_Sin      : Float_Array_Access      := null;
   end record;

   --  Heap-allocated per-domain runtime workspace (KV-cache + scratch + pool).
   type Runtime_Session is limited private;

   --  Compile a SPARK-verified GGUF model for fast inference up to Max_Ctx tokens.
   procedure Compile
     (Weights : Byte_Array_Const_Access;
      Parsed  : Models.GGUF.Parsed_GGUF;
      Max_Ctx : Positive := 512;
      Model   : out Compiled_Model;
      Ok      : out Boolean)
   with
      Pre => Weights /= null
             and then Weights'First = 0
             and then Parsed.Valid
             and then Models.GGUF.Tensor_Bounds_Valid (Parsed, Weights'Length);

   procedure Free_Model (Model : in out Compiled_Model);

   --  Initialize a per-domain inference session with N_Threads Ada worker tasks.
   procedure Create_Session
     (Model     : Compiled_Model;
      N_Threads : Thread_Count := 1;
      Sess      : in out Runtime_Session);

   --  Explicitly scrub all KV-cache & activation buffers (for Shielded zones).
   procedure Zeroize_Session (Sess : in out Runtime_Session);

   --  Shut down worker tasks and release session memory cleanly.
   procedure Destroy_Session (Sess : in out Runtime_Session);

   --  Run one token forward through all N_Layers.
   procedure Forward_Token
     (Model          : Compiled_Model;
      Sess           : in out Runtime_Session;
      Token          : Natural;
      Pos            : Natural;
      Compute_Logits : Boolean := True);

   --  Return argmax token ID from the last Forward_Token (with Compute_Logits=True).
   function Argmax_Logit
     (Model : Compiled_Model;
      Sess  : Runtime_Session) return Natural;

   --  Ultra-fast constrained-enum LM head scoring: runs Final RMSNorm + ONLY
   --  the specific rows in Choices, returning softmax probabilities in Probs.
   procedure Score_Token_Choices
     (Model   : Compiled_Model;
      Sess    : in out Runtime_Session;
      Choices : Token_Id_Array;
      Probs   : out Float_Array)
   with
      Pre => Choices'Length = Probs'Length and then Choices'Length > 0;

private
   type Job_Desc is record
      Weights  : Byte_Array_Const_Access := null;
      Tensor   : Models.GGUF.Tensor_Info;
      Row_Step : Natural                 := 0;
      Cols     : Natural                 := 0;
      Rows     : Natural                 := 0;
      X_F32    : Float_Array_Access      := null;
      X_Q8     : QK.Q8_Act_Access        := null;
      X_Q8K    : QK.Q8K_Act_Access       := null;
      Y_Out    : Float_Array_Access      := null;
   end record;

   --  Cache-line padded atomic slot (64 bytes) to eliminate MESI false sharing
   --  across worker cores during the ~200 MatVec barriers per generated token.
   type Pad_15 is array (1 .. 15) of Unsigned_32;
   type Cache_Line_Atomic is record
      Val : Unsigned_32 := 0 with Atomic;
      Pad : Pad_15      := [others => 0];
   end record with Alignment => 64;

   type Done_Array is array (1 .. Max_Threads - 1) of Cache_Line_Atomic;

   type Worker_Control is limited record
      N_Threads : Thread_Count := 1;
      Job       : Job_Desc;
      Epoch_CL  : Cache_Line_Atomic;
      Shutdown  : Boolean     := False with Atomic;
      Done      : Done_Array;
   end record;

   type Worker_Control_Access is access all Worker_Control;

   task type MatVec_Worker (Id : Positive; Ctrl : Worker_Control_Access);
   type MatVec_Worker_Access is access MatVec_Worker;
   type Worker_Pool_Array is array (1 .. Max_Threads - 1) of MatVec_Worker_Access;

   type Runtime_Session is limited record
      Active    : Boolean               := False;
      N_Threads : Thread_Count          := 1;
      Dim       : Natural               := 0;
      KV_Dim    : Natural               := 0;
      N_Layers  : Natural               := 0;
      Max_Ctx   : Natural               := 0;
      Vocab     : Natural               := 0;
      X         : Float_Array_Access    := null;
      XB        : Float_Array_Access    := null;
      XB2       : Float_Array_Access    := null;
      Q         : Float_Array_Access    := null;
      K         : Float_Array_Access    := null;
      V         : Float_Array_Access    := null;
      HB        : Float_Array_Access    := null;
      HB2       : Float_Array_Access    := null;
      Att       : Float_Array_Access    := null;
      Logits    : Float_Array_Access    := null;
      K_Cache   : Float_Array_Access    := null;
      V_Cache   : Float_Array_Access    := null;
      X_Q8      : QK.Q8_Act_Access      := null;
      X_Q8K     : QK.Q8K_Act_Access     := null;
      Ctrl      : Worker_Control_Access := null;
      Workers   : Worker_Pool_Array     := [others => null];
   end record;

end Models.Transformer_Fast;
