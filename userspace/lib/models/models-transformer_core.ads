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
--    * All 13 standard GGUF quant formats via Ada-generic Models.Quant_Kernels
--    * Freestanding Models.Math (zero libm / Ada.Numerics dependency)
--    * Tied embeddings, optional QKV biases, NORM & NEOX RoPE
--    * Pluggable MatVec_Dispatch_Proc hook so CuBit models.svc dispatches
--      parallel row slices across native CuBit.Threads multicore workers
--    * Full-vocab greedy decode + 2-row constrained-enum scoring + Zeroize
-------------------------------------------------------------------------------
pragma Ada_2022;
with System;
with Models.GGUF;
with Models.Quant_Kernels;

package Models.Transformer_Core is
   package QK renames Models.Quant_Kernels;

   subtype Float_Array        is QK.Float_Array;
   subtype Float_Array_Access is QK.Float_Array_Access;
   type Token_Id_Array is array (Natural range <>) of Natural;

   --  Optional parallel MatVec dispatcher callback (e.g. CuBit.Threads pool).
   --  When null, MatVec executes directly on the calling thread.
   type MatVec_Dispatch_Proc is access procedure
     (Weights_Addr : System.Address;
      Weights_Len  : Positive;
      Base_Off     : Natural;
      Quant        : Models.GGUF.GGML_Quant_Type;
      Stride       : Natural;
      Cols         : Positive;
      Rows         : Positive;
      X_F32        : Float_Array_Access;
      X_Q8         : QK.Q8_Act_Access;
      X_Q8K        : QK.Q8K_Act_Access;
      Y            : Float_Array_Access);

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
      Ready         : Boolean              := False;
      Weights_Addr  : System.Address       := System.Null_Address;
      Weights_Len   : Natural              := 0;
      Dim           : Natural              := 0;
      N_Layers      : Natural              := 0;
      N_Heads       : Natural              := 0;
      N_KV_Heads    : Natural              := 0;
      Head_Size     : Natural              := 0;
      KV_Dim        : Natural              := 0;
      KV_Mul        : Natural              := 1;
      Hidden_Dim    : Natural              := 0;
      Vocab_Size    : Natural              := 0;
      Max_Ctx       : Natural              := 0;
      RMS_Eps       : Float                := 1.0e-5;
      Rope_Base     : Float                := 10_000.0;
      Use_Neox_Rope : Boolean              := False;
      BOS_Id        : Natural              := 1;
      EOS_Id        : Natural              := 2;
      Token_Embd    : Models.GGUF.Tensor_Info;
      Output_Norm   : Models.GGUF.Tensor_Info;
      Output_Proj   : Models.GGUF.Tensor_Info;
      Layers        : Layer_Array_Access   := null;
      Rope_Cos      : Float_Array_Access   := null;
      Rope_Sin      : Float_Array_Access   := null;
   end record;

   type Runtime_Session is limited record
      Active   : Boolean            := False;
      Dim      : Natural            := 0;
      KV_Dim   : Natural            := 0;
      N_Layers : Natural            := 0;
      Max_Ctx  : Natural            := 0;
      Vocab    : Natural            := 0;
      X        : Float_Array_Access := null;
      XB       : Float_Array_Access := null;
      XB2      : Float_Array_Access := null;
      Q        : Float_Array_Access := null;
      K        : Float_Array_Access := null;
      V        : Float_Array_Access := null;
      HB       : Float_Array_Access := null;
      HB2      : Float_Array_Access := null;
      Att      : Float_Array_Access := null;
      Logits   : Float_Array_Access := null;
      K_Cache  : Float_Array_Access := null;
      V_Cache  : Float_Array_Access := null;
      X_Q8     : QK.Q8_Act_Access   := null;
      X_Q8K    : QK.Q8K_Act_Access  := null;
      Dispatch : MatVec_Dispatch_Proc := null;
   end record;

   --  Compile a SPARK-verified GGUF model mapped at Weights_Addr (Weights_Len bytes).
   procedure Compile
     (Weights_Addr : System.Address;
      Weights_Len  : Positive;
      Parsed       : Models.GGUF.Parsed_GGUF;
      Max_Ctx      : Positive := 256;
      Model        : out Compiled_Model;
      Ok           : out Boolean);

   procedure Free_Model (Model : in out Compiled_Model);

   procedure Create_Session
     (Model    : Compiled_Model;
      Sess     : in out Runtime_Session;
      Dispatch : MatVec_Dispatch_Proc := null);

   procedure Zeroize_Session (Sess : in out Runtime_Session);
   procedure Destroy_Session (Sess : in out Runtime_Session);

   procedure Forward_Token
     (Model          : Compiled_Model;
      Sess           : in out Runtime_Session;
      Token          : Natural;
      Pos            : Natural;
      Compute_Logits : Boolean := True);

   function Argmax_Logit
     (Model : Compiled_Model;
      Sess  : Runtime_Session) return Natural;

   procedure Score_Token_Choices
     (Model   : Compiled_Model;
      Sess    : in out Runtime_Session;
      Choices : Token_Id_Array;
      Probs   : out Float_Array);

end Models.Transformer_Core;
