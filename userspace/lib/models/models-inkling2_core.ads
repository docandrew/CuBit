-------------------------------------------------------------------------------
--  CuBit Models Library — Freestanding Pure-Ada Inkling 2 Loop-MoE Core
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  100% freestanding, zero-libm, zero-Ada-tasking Pure-Ada engine for
--  `inkling2_loop` / `inkling2` GGUF architectures (e.g., Inkling 2 Mini 26.4B
--  total / ~3.4B active Sparse MoE).
--
--  @description
--  Implements:
--    * Looped core layers (virtual KV/ShortConv slots per pass + gated loop
--      message controllers with rank-64 bottleneck)
--    * Block Attention Residuals (depth-wise RMS-normalized attention mixing)
--    * Causal ShortConv (l_cache = 4, static + input-dependent dynamic taps)
--    * Relative-position attention bias + per-head sink logit + QK/rel L2 clip
--      + log-position scaling + hybrid SWA / full-attention layers
--    * Sparse MoE FFN (128 experts, top-8 sigmoid router with bias, SiTU)
--    * Final logit softcapping and unpadded vocabulary slicing
--    * All 13 GGUF quant formats via SPARK-proved Models.Quant_Kernels
-------------------------------------------------------------------------------
pragma Ada_2022;
with System;
with Models.GGUF;
with Models.Quant_Kernels;

package Models.Inkling2_Core is
   package QK renames Models.Quant_Kernels;

   subtype Float_Array        is QK.Float_Array;
   subtype Float_Array_Access is QK.Float_Array_Access;
   subtype U16_Array          is QK.U16_Array;
   subtype U16_Array_Access   is QK.U16_Array_Access;
   type Token_Id_Array is array (Natural range <>) of Natural;

   Max_Blocks      : constant := 16;
   Max_Experts_Top : constant := 16;
   Max_Batch       : constant := QK.Max_MatMat_Batch;
   Max_MoE_Workers : constant := 16;

   --  Generic parallel slice callback (works with Ada.Tasking on host Linux
   --  or native CuBit.Threads inside models.svc).
   type Worker_Slice_Proc is access procedure
     (Ctx       : System.Address;
      Id        : Natural;
      N_Threads : Positive);

   type Parallel_Run_Proc is access procedure
     (Ctx : System.Address;
      Fn  : Worker_Slice_Proc);

   type Ctrl_Tensor_Triple is record
      Down   : Models.GGUF.Tensor_Info;
      Gain   : Models.GGUF.Tensor_Info;
      Forget : Models.GGUF.Tensor_Info;
   end record;

   type Ctrl_Array is array (0 .. 3) of Ctrl_Tensor_Triple;

   type Loop_Layer_Tensors is record
      Msg_Query : Models.GGUF.Tensor_Info;
      Ctrl      : Ctrl_Array;
   end record;

   type Loop_Layer_Array is array (Natural range <>) of Loop_Layer_Tensors;
   type Loop_Layer_Array_Access is access Loop_Layer_Array;

   type Layer_Tensors is record
      Is_SWA           : Boolean := False;
      Has_Attn_Res     : Boolean := False;
      Has_Exp_Probs_B  : Boolean := False;
      Attn_Norm        : Models.GGUF.Tensor_Info; -- SWA only
      Attn_Q_Inp_Norm  : Models.GGUF.Tensor_Info; -- Full attn only
      Attn_K_Inp_Norm  : Models.GGUF.Tensor_Info; -- Full attn only
      Attn_V_Inp_Norm  : Models.GGUF.Tensor_Info; -- Full attn only
      Attn_K_Conv_Proj : Models.GGUF.Tensor_Info; -- Full attn only
      Attn_V_Conv_Proj : Models.GGUF.Tensor_Info; -- Full attn only
      Attn_Res_Query   : Models.GGUF.Tensor_Info; -- ip > 0
      Attn_Q           : Models.GGUF.Tensor_Info;
      Attn_K           : Models.GGUF.Tensor_Info;
      Attn_V           : Models.GGUF.Tensor_Info;
      Attn_Output      : Models.GGUF.Tensor_Info;
      Attn_Gate        : Models.GGUF.Tensor_Info;
      Attn_Q_Clip      : Models.GGUF.Tensor_Info;
      Attn_Sink_Proj   : Models.GGUF.Tensor_Info;
      Attn_Rel         : Models.GGUF.Tensor_Info;
      Attn_Rel_Bias    : Models.GGUF.Tensor_Info;
      Attn_Rel_Clip    : Models.GGUF.Tensor_Info;
      Attn_K_Conv      : Models.GGUF.Tensor_Info;
      Attn_V_Conv      : Models.GGUF.Tensor_Info;
      Attn_Post_Conv   : Models.GGUF.Tensor_Info;
      FFN_Res_Query    : Models.GGUF.Tensor_Info;
      FFN_Norm         : Models.GGUF.Tensor_Info;
      FFN_Gate_Inp     : Models.GGUF.Tensor_Info;
      Exp_Probs_B      : Models.GGUF.Tensor_Info;
      FFN_Gate_Up_Exps : Models.GGUF.Tensor_Info;
      FFN_Down_Exps    : Models.GGUF.Tensor_Info;
      FFN_Post_Conv    : Models.GGUF.Tensor_Info;
   end record;

   type Layer_Array is array (Natural range <>) of Layer_Tensors;
   type Layer_Array_Access is access Layer_Array;

   type Compiled_Model is limited record
      Ready            : Boolean                 := False;
      Weights_Addr     : System.Address          := System.Null_Address;
      Weights_Len      : Byte_Offset             := 0;
      Dim              : Natural                 := 0;
      N_Phys           : Natural                 := 0;
      N_Slots          : Natural                 := 0;
      N_Heads          : Natural                 := 0;
      N_KV_Heads       : Natural                 := 0;
      Head_Size        : Natural                 := 0;
      Q_Dim            : Natural                 := 0;
      KV_Dim           : Natural                 := 0;
      KV_Mul           : Natural                 := 1;
      Vocab_Padded     : Natural                 := 0;
      Vocab_Unpadded   : Natural                 := 0;
      Max_Ctx          : Natural                 := 0;
      Expert_Count     : Natural                 := 0;
      Expert_Used      : Natural                 := 0;
      Expert_FFN       : Natural                 := 0;
      Expert_W_Scale   : Float                   := 1.0;
      Situ_Beta        : Float                   := 4.0;
      Situ_Linear_Beta : Float                   := 25.0;
      Final_Logit_Cap  : Float                   := 0.0;
      RMS_Eps          : Float                   := 1.0e-6;
      SWA_Window       : Natural                 := 1024;
      L_Cache          : Natural                 := 4;
      Block_Size       : Natural                 := 6;
      Rel_Length       : Natural                 := 16;
      Rel_Extent       : Natural                 := 1024;
      QK_Clip          : Float                   := 22.627417;
      Rel_Clip         : Float                   := 8.0;
      Log_Scale_Floor  : Natural                 := 8192;
      Log_Scale_Alpha  : Float                   := 0.1;
      Loop_Start       : Natural                 := 0;
      Loop_End         : Natural                 := 0;
      Loop_Count       : Natural                 := 1;
      Loop_Gate_Rank   : Natural                 := 0;
      BOS_Id           : Natural                 := 1;
      EOS_Id           : Natural                 := 2;
      SConv_Channels   : Natural                 := 0;
      Token_Embd       : Models.GGUF.Tensor_Info;
      Token_Embd_Norm  : Models.GGUF.Tensor_Info;
      Output_Norm      : Models.GGUF.Tensor_Info;
      Output_Res_Query : Models.GGUF.Tensor_Info;
      Output_Proj      : Models.GGUF.Tensor_Info;
      Layers           : Layer_Array_Access      := null;
      Loop_Layers      : Loop_Layer_Array_Access := null;
   end record;

   type Batch_Workspace is limited record
      Ready          : Boolean            := False;
      B_Cap          : Natural            := 0;
      Cur            : Float_Array_Access := null; -- B * Dim
      Inp_SA         : Float_Array_Access := null; -- B * Dim
      FFN_Inp        : Float_Array_Access := null; -- B * Dim
      Prelude_Cur    : Float_Array_Access := null; -- B * Dim
      Blocks_Raw     : Float_Array_Access := null; -- B * Max_Blocks * Dim
      Blocks_Norm    : Float_Array_Access := null; -- B * (Max_Blocks + 1) * Dim
      Bank_Norm      : Float_Array_Access := null; -- B * (Max_Blocks + 1) * Dim
      Inp_Q          : Float_Array_Access := null; -- B * Dim
      Inp_K          : Float_Array_Access := null; -- B * Dim
      Inp_V          : Float_Array_Access := null; -- B * Dim
      Msgs           : Float_Array_Access := null; -- B * 4 * Dim
      Gate_In        : Float_Array_Access := null; -- B * 2 * Dim
      Ctrl_H         : Float_Array_Access := null; -- B * Loop_Gate_Rank
      Ctrl_Gain      : Float_Array_Access := null; -- B * Dim
      Ctrl_Forget    : Float_Array_Access := null; -- B * Dim
      Q              : Float_Array_Access := null; -- B * Q_Dim
      K              : Float_Array_Access := null; -- B * KV_Dim
      V              : Float_Array_Access := null; -- B * KV_Dim
      R              : Float_Array_Access := null; -- B * N_Heads * Rel_Length
      Sinks          : Float_Array_Access := null; -- B * N_Heads
      Dyn_Taps       : Float_Array_Access := null; -- B * L_Cache * N_KV_Heads
      Attn_Out       : Float_Array_Access := null; -- B * Q_Dim
      Attn_Gate_Buf  : Float_Array_Access := null; -- B * Q_Dim
      Attn_Proj      : Float_Array_Access := null; -- B * Dim
      Att_Scores     : Float_Array_Access := null; -- B * N_Heads * Max_Ctx
      Router_Logits  : Float_Array_Access := null; -- B * Expert_Count
      X_Q8           : QK.Q8_Act_Access   := null; -- B * (Max_Col / 32)
      X_Q8K          : QK.Q8K_Act_Access  := null; -- B * (Max_Col / 256)
      --  Grouped MoE batch scratch (slot-indexed output + per-worker temp buffers)
      Exp_Slot_Out   : Float_Array_Access := null; -- B * Expert_Used * Dim
      W_Packed_X     : Float_Array_Access := null; -- Max_MoE_Workers * B * Dim
      W_Gate_Up      : Float_Array_Access := null; -- Max_MoE_Workers * B * 2 * Expert_FFN
      W_Act          : Float_Array_Access := null; -- Max_MoE_Workers * B * Expert_FFN
      W_Out          : Float_Array_Access := null; -- Max_MoE_Workers * B * Dim
      W_Q8           : QK.Q8_Act_Access   := null; -- Max_MoE_Workers * B * (Max_MoE_Col / 32)
      W_Q8K          : QK.Q8K_Act_Access  := null; -- Max_MoE_Workers * B * (Max_MoE_Col / 256)
   end record;

   type Batch_Workspace_Access is access Batch_Workspace;

   type Runtime_Session is limited record
      Active         : Boolean            := False;
      Dim            : Natural            := 0;
      KV_Dim         : Natural            := 0;
      N_Slots        : Natural            := 0;
      N_Heads        : Natural            := 0;
      Max_Ctx        : Natural            := 0;
      Vocab          : Natural            := 0;
      SConv_Channels : Natural            := 0;
      Hist_Len       : Natural            := 0;
      High_Water_Pos : Natural            := 0;
      --  Persistent per-slot sequence state
      K_Cache        : U16_Array_Access   := null; -- N_Slots * Max_Ctx * KV_Dim
      V_Cache        : U16_Array_Access   := null; -- N_Slots * Max_Ctx * KV_Dim
      Conv_Hist      : Float_Array_Access := null; -- N_Slots * Hist_Len * SConv_Channels
      --  Block attention residual buffers (max 16 blocks * Dim)
      Blocks_Raw     : Float_Array_Access := null; -- Max_Blocks * Dim
      Blocks_Norm    : Float_Array_Access := null; -- (Max_Blocks + 1) * Dim
      Bank_Norm      : Float_Array_Access := null; -- (Max_Blocks + 1) * Dim
      Prelude_Cur    : Float_Array_Access := null; -- Dim
      --  Per-token scratch buffers
      Cur            : Float_Array_Access := null; -- Dim
      Inp_SA         : Float_Array_Access := null; -- Dim
      FFN_Inp        : Float_Array_Access := null; -- Dim
      Inp_Q          : Float_Array_Access := null; -- Dim
      Inp_K          : Float_Array_Access := null; -- Dim
      Inp_V          : Float_Array_Access := null; -- Dim
      Msgs           : Float_Array_Access := null; -- 4 * Dim
      Gate_In        : Float_Array_Access := null; -- 2 * Dim
      Ctrl_H         : Float_Array_Access := null; -- Loop_Gate_Rank
      Ctrl_Gain      : Float_Array_Access := null; -- Dim
      Ctrl_Forget    : Float_Array_Access := null; -- Dim
      Q              : Float_Array_Access := null; -- Q_Dim
      K              : Float_Array_Access := null; -- KV_Dim
      V              : Float_Array_Access := null; -- KV_Dim
      R              : Float_Array_Access := null; -- N_Heads * Rel_Length
      Sinks          : Float_Array_Access := null; -- N_Heads
      Dyn_Taps       : Float_Array_Access := null; -- L_Cache * N_KV_Heads
      Attn_Out       : Float_Array_Access := null; -- Q_Dim
      Attn_Gate_Buf  : Float_Array_Access := null; -- Q_Dim
      Attn_Proj      : Float_Array_Access := null; -- Dim
      Att_Scores     : Float_Array_Access := null; -- N_Heads * Max_Ctx
      Router_Logits  : Float_Array_Access := null; -- Expert_Count
      --  Per-selected-expert MoE scratch (up to Expert_Used in parallel!)
      Exp_Gate_Up    : Float_Array_Access := null; -- Expert_Used * 2 * Expert_FFN
      Exp_Act        : Float_Array_Access := null; -- Expert_Used * Expert_FFN
      Exp_Out        : Float_Array_Access := null; -- Expert_Used * Dim
      Exp_Q8         : QK.Q8_Act_Access   := null; -- Expert_Used * (Expert_FFN / 32)
      Exp_Q8K        : QK.Q8K_Act_Access  := null; -- Expert_Used * (Expert_FFN / 256 + 1)
      --  Shared quantized activation scratch for main MatVecs
      X_Q8           : QK.Q8_Act_Access   := null;
      X_Q8K          : QK.Q8K_Act_Access  := null;
      Logits         : Float_Array_Access     := null; -- Vocab_Unpadded
      Batch          : Batch_Workspace_Access := null; -- Lazy prefill MatMat workspace
      Run_Parallel   : Parallel_Run_Proc      := null;
   end record;

   procedure Compile
     (Weights_Addr : System.Address;
      Weights_Len  : Positive_Byte_Offset;
      Parsed       : Models.GGUF.Parsed_GGUF;
      Max_Ctx      : Positive := 512;
      Model        : out Compiled_Model;
      Ok           : out Boolean);

   procedure Free_Model (Model : in out Compiled_Model);

   function Session_Ram_MiB (Model : Compiled_Model) return Models.MiB_Count;

   procedure Create_Session
     (Model        : Compiled_Model;
      Sess         : in out Runtime_Session;
      Run_Parallel : Parallel_Run_Proc := null);

   procedure Zeroize_Session (Sess : in out Runtime_Session);
   procedure Destroy_Session (Sess : in out Runtime_Session);

   procedure Forward_Token
     (Model          : Compiled_Model;
      Sess           : in out Runtime_Session;
      Token          : Natural;
      Pos            : Natural;
      Compute_Logits : Boolean := True);

   --  Batched prompt prefill using SPARK-proved MatMat for all dense
   --  projections and expert-grouped MatMat for Sparse MoE FFN.
   --  Produces identical KV-cache, ShortConv history, and final logits
   --  to calling Forward_Token sequentially for each token in Tokens.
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

end Models.Inkling2_Core;
