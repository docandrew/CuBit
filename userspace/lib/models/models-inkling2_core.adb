-------------------------------------------------------------------------------
--  CuBit Models Library — Freestanding Pure-Ada Inkling 2 Loop-MoE Core (Body)
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
-------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Unchecked_Conversion;
with Ada.Unchecked_Deallocation;
with Models.Math;

package body Models.Inkling2_Core is
   package G renames Models.GGUF;
   package M renames Models.Math;

   use type G.GGML_Quant_Type;
   use type QK.Act_Kind;
   use type System.Address;

   function U32_To_F32 is new Ada.Unchecked_Conversion (Unsigned_32, Float);
   procedure Free_Floats is new Ada.Unchecked_Deallocation (Float_Array, Float_Array_Access);
   procedure Free_U16    is new Ada.Unchecked_Deallocation (U16_Array, U16_Array_Access);
   procedure Free_Q8     is new Ada.Unchecked_Deallocation (QK.Q8_Act_Array, QK.Q8_Act_Access);
   procedure Free_Q8K    is new Ada.Unchecked_Deallocation (QK.Q8K_Act_Array, QK.Q8K_Act_Access);
   procedure Free_Layers is new Ada.Unchecked_Deallocation (Layer_Array, Layer_Array_Access);
   procedure Free_Loops  is new Ada.Unchecked_Deallocation (Loop_Layer_Array, Loop_Layer_Array_Access);
   procedure Free_Batch_Rec is new Ada.Unchecked_Deallocation (Batch_Workspace, Batch_Workspace_Access);

   function Trim_Nat (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      return (if S'Length > 0 and then S (S'First) = ' '
              then S (S'First + 1 .. S'Last) else S);
   end Trim_Nat;

   function Read_F32_LE (Data : Byte_Array; Off : Byte_Offset) return Float with Inline is
      U : constant Unsigned_32 :=
        Unsigned_32 (Data (Off))
        or Shift_Left (Unsigned_32 (Data (Off + 1)), 8)
        or Shift_Left (Unsigned_32 (Data (Off + 2)), 16)
        or Shift_Left (Unsigned_32 (Data (Off + 3)), 24);
   begin
      return U32_To_F32 (U);
   end Read_F32_LE;

   function Sigmoid (X : Float) return Float with Inline_Always is
   begin
      if X >= 0.0 then
         return 1.0 / (1.0 + M.Fast_Exp (-X));
      else
         declare
            E : constant Float := M.Fast_Exp (X);
         begin
            return E / (1.0 + E);
         end;
      end if;
   end Sigmoid;

   function Fast_Tanh (X : Float) return Float with Inline_Always is
   begin
      if X >= 20.0 then
         return 1.0;
      elsif X <= -20.0 then
         return -1.0;
      elsif X >= 0.0 then
         declare
            E : constant Float := M.Fast_Exp (-2.0 * X);
         begin
            return (1.0 - E) / (1.0 + E);
         end;
      else
         declare
            E : constant Float := M.Fast_Exp (2.0 * X);
         begin
            return (E - 1.0) / (E + 1.0);
         end;
      end if;
   end Fast_Tanh;

   --  RMSNorm without learned weight: dst[0..N-1] := src[0..N-1] / sqrt(mean(src^2) + eps).
   procedure RMS_Norm_No_Gamma
     (Src     : Float_Array;
      Src_Off : Natural;
      Dst     : in out Float_Array;
      Dst_Off : Natural;
      N       : Positive;
      Eps     : Float)
   is
      SS    : Float := 0.0;
      Scale : Float;
   begin
      for I in 0 .. N - 1 loop
         declare
            V : constant Float := Src (Src_Off + I);
         begin
            SS := SS + V * V;
         end;
      end loop;
      Scale := 1.0 / M.Sqrt (SS / Float (N) + Eps);
      for I in 0 .. N - 1 loop
         Dst (Dst_Off + I) := Src (Src_Off + I) * Scale;
      end loop;
   end RMS_Norm_No_Gamma;

   procedure RMS_Norm_No_Gamma_InPlace
     (Vec : in out Float_Array;
      Off : Natural;
      N   : Positive;
      Eps : Float)
   is
      SS    : Float := 0.0;
      Scale : Float;
   begin
      for I in 0 .. N - 1 loop
         declare
            V : constant Float := Vec (Off + I);
         begin
            SS := SS + V * V;
         end;
      end loop;
      Scale := 1.0 / M.Sqrt (SS / Float (N) + Eps);
      for I in 0 .. N - 1 loop
         Vec (Off + I) := Vec (Off + I) * Scale;
      end loop;
   end RMS_Norm_No_Gamma_InPlace;

   --  RMSNorm with F32/F16 weight tensor from GGUF buffer (in-place).
   procedure RMS_Norm_Weighted_InPlace
     (Data : Byte_Array;
      W_T  : G.Tensor_Info;
      Vec  : in out Float_Array;
      N    : Positive;
      Eps  : Float)
   is
      SS    : Float := 0.0;
      Scale : Float;
   begin
      for I in 0 .. N - 1 loop
         SS := SS + Vec (I) * Vec (I);
      end loop;
      Scale := 1.0 / M.Sqrt (SS / Float (N) + Eps);
      if W_T.Quant = G.Quant_F32 then
         for I in 0 .. N - 1 loop
            Vec (I) := (Vec (I) * Scale) * Read_F32_LE (Data, W_T.Abs_Offset + Byte_Offset (I) * 4);
         end loop;
      else
         for I in 0 .. N - 1 loop
            declare
               Off : constant Byte_Offset := W_T.Abs_Offset + Byte_Offset (I) * 2;
               U16 : constant Unsigned_16 :=
                 Unsigned_16 (Data (Off)) or Shift_Left (Unsigned_16 (Data (Off + 1)), 8);
            begin
               Vec (I) := (Vec (I) * Scale) * QK.F16_To_F32 (U16);
            end;
         end loop;
      end if;
   end RMS_Norm_Weighted_InPlace;

   ----------------------------------------------------------------------------
   --  Parallel MatVec helper using Models.Quant_Kernels
   ----------------------------------------------------------------------------
   type MatVec_Ctx is record
      Weights_Addr : System.Address;
      Weights_Len  : Positive_Byte_Offset;
      Base_Off     : Byte_Offset;
      Quant        : G.GGML_Quant_Type;
      Stride       : QK.Row_Stride_Bytes;
      Cols         : Positive;
      Rows         : Positive;
      X_F32        : Float_Array_Access;
      X_Q8         : QK.Q8_Act_Access;
      X_Q8K        : QK.Q8K_Act_Access;
      Y_Out        : Float_Array_Access;
   end record;

   procedure MatVec_Slice
     (Ctx_Addr  : System.Address;
      Id        : Natural;
      N_Threads : Positive)
   is
      C : MatVec_Ctx with Import, Address => Ctx_Addr;
      Data : Byte_Array (0 .. C.Weights_Len - 1) with Import, Address => C.Weights_Addr;
      First_R : constant Natural := (Id * C.Rows) / N_Threads;
      Next_R  : constant Natural := ((Id + 1) * C.Rows) / N_Threads;
   begin
      if First_R < Next_R then
         QK.Compute_MatVec_Range
           (Data      => Data,
            Base_Off  => C.Base_Off,
            Quant     => C.Quant,
            Stride    => C.Stride,
            Cols      => C.Cols,
            Row_First => First_R,
            Row_Last  => Next_R - 1,
            X_F32     => C.X_F32.all,
            X_Q8      => C.X_Q8.all,
            X_Q8K     => C.X_Q8K.all,
            Y         => C.Y_Out.all);
      end if;
   end MatVec_Slice;

   procedure Dispatch_Parallel
     (Sess : Runtime_Session;
      Ctx  : System.Address;
      Fn   : Worker_Slice_Proc)
   with Inline is
   begin
      if Sess.Run_Parallel /= null then
         Sess.Run_Parallel (Ctx, Fn);
      else
         Fn (Ctx, 0, 1);
      end if;
   end Dispatch_Parallel;

   procedure Quantize_If_Needed
     (Quant : G.GGML_Quant_Type;
      X     : Float_Array;
      Cols  : Positive;
      Sess  : in out Runtime_Session)
   with Inline is
   begin
      case QK.Activation_Kind_Of (Quant) is
         when QK.Act_F32  => null;
         when QK.Act_Q8_0 => QK.Quantize_Vector_Q8_0 (X, Cols, Sess.X_Q8.all);
         when QK.Act_Q8_K => QK.Quantize_Vector_Q8_K (X, Cols, Sess.X_Q8K.all);
      end case;
   end Quantize_If_Needed;

   procedure Run_MatVec
     (Model     : Compiled_Model;
      Sess      : in out Runtime_Session;
      Tensor    : G.Tensor_Info;
      Rows      : Positive;
      Cols      : Positive;
      X_Buf     : Float_Array_Access;
      Y_Buf     : Float_Array_Access;
      Pre_Quant : Boolean := False)
   is
      Ctx : aliased MatVec_Ctx :=
        (Weights_Addr => Model.Weights_Addr,
         Weights_Len  => Model.Weights_Len,
         Base_Off     => Tensor.Abs_Offset,
         Quant        => Tensor.Quant,
         Stride       => QK.Row_Byte_Stride (Tensor.Quant, Cols),
         Cols         => Cols,
         Rows         => Rows,
         X_F32        => X_Buf,
         X_Q8         => Sess.X_Q8,
         X_Q8K        => Sess.X_Q8K,
         Y_Out        => Y_Buf);
   begin
      if not Pre_Quant then
         Quantize_If_Needed (Tensor.Quant, X_Buf.all, Cols, Sess);
      end if;
      if Rows >= 128 and then Sess.Run_Parallel /= null then
         Dispatch_Parallel (Sess, Ctx'Address, MatVec_Slice'Access);
      else
         MatVec_Slice (Ctx'Address, 0, 1);
      end if;
   end Run_MatVec;

   ----------------------------------------------------------------------------
   --  Block Attention Residuals: Mix (States[0 .. N_States-1], Query[0..N_Q-1])
   --  States_Norm holds N_States RMS-normalized vectors of length Dim.
   ----------------------------------------------------------------------------
   procedure Mix_States
     (Data        : Byte_Array;
      States_Norm : Float_Array;
      N_States    : Positive;
      Query_T     : G.Tensor_Info;
      N_Queries   : Positive;
      Dim         : Positive;
      Out_Buf     : in out Float_Array;
      Out_Off     : Natural := 0)
   is
      Inv_Sqrt_D : constant Float := 1.0 / M.Sqrt (Float (Dim));
      Scores     : array (0 .. Max_Blocks) of Float;
   begin
      for Q_Idx in 0 .. N_Queries - 1 loop
         declare
            Q_Base : constant Byte_Offset :=
              Query_T.Abs_Offset + Byte_Offset (Q_Idx * Dim) * 4;
            Max_S  : Float := -1.0e30;
            Sum_E  : Float := 0.0;
            Dst_O  : constant Natural := Out_Off + Q_Idx * Dim;
         begin
            for S in 0 .. N_States - 1 loop
               declare
                  Dot   : Float := 0.0;
                  S_Off : constant Natural := S * Dim;
               begin
                  for I in 0 .. Dim - 1 loop
                     Dot := Dot + States_Norm (S_Off + I)
                       * Read_F32_LE (Data, Q_Base + Byte_Offset (I) * 4);
                  end loop;
                  Scores (S) := Dot * Inv_Sqrt_D;
                  if Scores (S) > Max_S then
                     Max_S := Scores (S);
                  end if;
               end;
            end loop;

            for S in 0 .. N_States - 1 loop
               Scores (S) := M.Fast_Exp (Scores (S) - Max_S);
               Sum_E := Sum_E + Scores (S);
            end loop;

            declare
               Inv_Sum : constant Float := 1.0 / Sum_E;
               W0      : constant Float := Scores (0) * Inv_Sum;
            begin
               for I in 0 .. Dim - 1 loop
                  Out_Buf (Dst_O + I) := W0 * States_Norm (I);
               end loop;
               for S in 1 .. N_States - 1 loop
                  declare
                     WS    : constant Float := Scores (S) * Inv_Sum;
                     S_Off : constant Natural := S * Dim;
                  begin
                     for I in 0 .. Dim - 1 loop
                        Out_Buf (Dst_O + I) :=
                          Out_Buf (Dst_O + I) + WS * States_Norm (S_Off + I);
                     end loop;
                  end;
               end loop;
            end;
         end;
      end loop;
   end Mix_States;

   ----------------------------------------------------------------------------
   --  Loop Controller: out = (1 - forget) * cur + gain * msg
   ----------------------------------------------------------------------------
   procedure Apply_Loop_Control
     (Model     : Compiled_Model;
      Sess      : in out Runtime_Session;
      Loop_L    : Loop_Layer_Tensors;
      Ctrl_Idx  : Natural;
      Vec       : in out Float_Array;
      Msg_Off   : Natural)
   is
      Dim  : constant Positive := Model.Dim;
      Rank : constant Positive := Model.Loop_Gate_Rank;
   begin
      --  gate_in = [rms_norm(cur); rms_norm(msg)]
      RMS_Norm_No_Gamma (Vec, 0, Sess.Gate_In.all, 0, Dim, 1.0e-6);
      RMS_Norm_No_Gamma (Sess.Msgs.all, Msg_Off, Sess.Gate_In.all, Dim, Dim, 1.0e-6);

      Run_MatVec (Model, Sess, Loop_L.Ctrl (Ctrl_Idx).Down, Rank, 2 * Dim,
                  Sess.Gate_In, Sess.Ctrl_H);
      Run_MatVec (Model, Sess, Loop_L.Ctrl (Ctrl_Idx).Gain, Dim, Rank,
                  Sess.Ctrl_H, Sess.Ctrl_Gain);
      Run_MatVec (Model, Sess, Loop_L.Ctrl (Ctrl_Idx).Forget, Dim, Rank,
                  Sess.Ctrl_H, Sess.Ctrl_Forget);

      for I in 0 .. Dim - 1 loop
         declare
            G_V : constant Float := Fast_Tanh (Sess.Ctrl_Gain (I));
            F_V : constant Float := Fast_Tanh (Sess.Ctrl_Forget (I));
         begin
            Vec (I) := (1.0 - F_V) * Vec (I) + G_V * Sess.Msgs (Msg_Off + I);
         end;
      end loop;
   end Apply_Loop_Control;

   ----------------------------------------------------------------------------
   --  ShortConv (l_cache = 4, static + optional input-dependent dynamic taps)
   ----------------------------------------------------------------------------
   procedure Apply_ShortConv
     (Data       : Byte_Array;
      Model      : Compiled_Model;
      Sess       : in out Runtime_Session;
      Slot       : Natural;
      Chan_Off   : Natural;
      N_Channels : Positive;
      Weight_T   : G.Tensor_Info;
      Has_Dyn    : Boolean;
      Dyn_Heads  : Natural;
      Vec        : in out Float_Array)
   is
      L_C       : constant Positive := Model.L_Cache;   -- 4
      H_Len     : constant Positive := L_C - 1;         -- 3
      Slot_Base : constant Natural  := Slot * H_Len * Model.SConv_Channels;
      Scale     : constant Float    :=
        1.0 / M.Sqrt (Float ((if Has_Dyn then 2 else 1) * L_C + 1));
      Head_Dim  : constant Natural := (if Has_Dyn and then Dyn_Heads > 0
                                       then N_Channels / Dyn_Heads else 1);
   begin
      for Ch in 0 .. N_Channels - 1 loop
         declare
            H0_Idx : constant Natural := Slot_Base + 0 * Model.SConv_Channels + Chan_Off + Ch;
            H1_Idx : constant Natural := Slot_Base + 1 * Model.SConv_Channels + Chan_Off + Ch;
            H2_Idx : constant Natural := Slot_Base + 2 * Model.SConv_Channels + Chan_Off + Ch;
            S0     : constant Float := Sess.Conv_Hist (H0_Idx);
            S1     : constant Float := Sess.Conv_Hist (H1_Idx);
            S2     : constant Float := Sess.Conv_Hist (H2_Idx);
            S3     : constant Float := Vec (Ch);
            W_Off  : constant Byte_Offset :=
              Weight_T.Abs_Offset + Byte_Offset (Ch * L_C) * 4;
            Acc    : Float :=
              S0 * Read_F32_LE (Data, W_Off)
              + S1 * Read_F32_LE (Data, W_Off + 4)
              + S2 * Read_F32_LE (Data, W_Off + 8)
              + S3 * Read_F32_LE (Data, W_Off + 12);
         begin
            if Has_Dyn then
               declare
                  H_Idx : constant Natural := Ch / Head_Dim;
                  D_Off : constant Natural := H_Idx * L_C;
               begin
                  --  Dynamic taps are indexed by lag 0..3: lag 0 -> newest (S3), lag 3 -> oldest (S0).
                  Acc := Acc
                    + Sess.Dyn_Taps (D_Off + 0) * S3
                    + Sess.Dyn_Taps (D_Off + 1) * S2
                    + Sess.Dyn_Taps (D_Off + 2) * S1
                    + Sess.Dyn_Taps (D_Off + 3) * S0;
               end;
            end if;

            --  Shift causal history buffer.
            Sess.Conv_Hist (H0_Idx) := S1;
            Sess.Conv_Hist (H1_Idx) := S2;
            Sess.Conv_Hist (H2_Idx) := S3;

            --  Residual + scale.
            Vec (Ch) := (S3 + Acc) * Scale;
         end;
      end loop;
   end Apply_ShortConv;

   ----------------------------------------------------------------------------
   --  Per-head optional scale + L2-norm clip to Threshold
   ----------------------------------------------------------------------------
   procedure Clip_Per_Head
     (Data      : Byte_Array;
      Has_Scale : Boolean;
      Scale_T   : G.Tensor_Info;
      N_Heads   : Positive;
      Head_Dim  : Positive;
      Threshold : Float;
      Vec       : in out Float_Array)
   is
   begin
      for H in 0 .. N_Heads - 1 loop
         declare
            Base : constant Natural := H * Head_Dim;
            SS   : Float := 0.0;
         begin
            if Has_Scale then
               declare
                  W_Base : constant Byte_Offset :=
                    Scale_T.Abs_Offset + Byte_Offset (Base) * 4;
               begin
                  for D in 0 .. Head_Dim - 1 loop
                     declare
                        V : constant Float :=
                          Vec (Base + D) * Read_F32_LE (Data, W_Base + Byte_Offset (D) * 4);
                     begin
                        Vec (Base + D) := V;
                        SS := SS + V * V;
                     end;
                  end loop;
               end;
            else
               for D in 0 .. Head_Dim - 1 loop
                  declare
                     V : constant Float := Vec (Base + D);
                  begin
                     SS := SS + V * V;
                  end;
               end loop;
            end if;

            declare
               Norm : constant Float := M.Sqrt (SS);
            begin
               if Norm > Threshold then
                  declare
                     S : constant Float := Threshold / Norm;
                  begin
                     for D in 0 .. Head_Dim - 1 loop
                        Vec (Base + D) := Vec (Base + D) * S;
                     end loop;
                  end;
               end if;
            end;
         end;
      end loop;
   end Clip_Per_Head;

   ----------------------------------------------------------------------------
   --  Parallel Relative-Bias + Sink + SWA Causal Self-Attention
   ----------------------------------------------------------------------------
   type Attn_Ctx is record
      Weights_Addr : System.Address;
      Weights_Len  : Positive_Byte_Offset;
      Rel_Bias_Off : Byte_Offset;
      Rel_Length   : Positive;
      Extent       : Positive;
      Slot_KV_Base : Natural;
      Pos          : Natural;
      T_Start      : Natural;
      Max_Ctx      : Positive;
      N_Heads      : Positive;
      KV_Dim       : Positive;
      KV_Mul       : Positive;
      Head_Size    : Positive;
      Inv_Sqrt_H   : Float;
      Q            : Float_Array_Access;
      R            : Float_Array_Access;
      Sinks        : Float_Array_Access;
      K_Cache      : U16_Array_Access;
      V_Cache      : U16_Array_Access;
      Att_Scores   : Float_Array_Access;
      Out_Buf      : Float_Array_Access;
   end record;

   procedure Attn_Slice
     (Ctx_Addr  : System.Address;
      Id        : Natural;
      N_Threads : Positive)
   is
      C    : Attn_Ctx with Import, Address => Ctx_Addr;
      Data : Byte_Array (0 .. C.Weights_Len - 1) with Import, Address => C.Weights_Addr;
      H_First : constant Natural := (Id * C.N_Heads) / N_Threads;
      H_Next  : constant Natural := ((Id + 1) * C.N_Heads) / N_Threads;
   begin
      for H in H_First .. H_Next - 1 loop
         declare
            Q_Off   : constant Natural := H * C.Head_Size;
            R_Off   : constant Natural := H * C.Rel_Length;
            KV_H    : constant Natural := (H / C.KV_Mul) * C.Head_Size;
            Att_Off : constant Natural := H * C.Max_Ctx;
            Sink_S  : constant Float   := C.Sinks (H);
            Max_S   : Float            := Sink_S;
            Denom   : Float;
         begin
            for T in C.T_Start .. C.Pos loop
               declare
                  K_Off : constant Natural := C.Slot_KV_Base + T * C.KV_Dim + KV_H;
                  Dot   : Float := 0.0;
                  Dist  : constant Natural := C.Pos - T;
                  Rel_B : Float := 0.0;
                  Score : Float;
               begin
                  for D in 0 .. C.Head_Size - 1 loop
                     Dot := Dot + C.Q (Q_Off + D) * QK.F16_To_F32 (C.K_Cache (K_Off + D));
                  end loop;
                  if Dist < C.Extent then
                     declare
                        B_Off : constant Byte_Offset :=
                          C.Rel_Bias_Off + Byte_Offset (Dist * C.Rel_Length) * 4;
                     begin
                        for K_R in 0 .. C.Rel_Length - 1 loop
                           Rel_B := Rel_B + C.R (R_Off + K_R)
                             * Read_F32_LE (Data, B_Off + Byte_Offset (K_R) * 4);
                        end loop;
                     end;
                  end if;
                  Score := Dot * C.Inv_Sqrt_H + Rel_B;
                  C.Att_Scores (Att_Off + T) := Score;
                  if Score > Max_S then
                     Max_S := Score;
                  end if;
               end;
            end loop;

            --  Softmax including zero-value attention sink.
            Denom := M.Fast_Exp (Sink_S - Max_S);
            for T in C.T_Start .. C.Pos loop
               declare
                  W : constant Float := M.Fast_Exp (C.Att_Scores (Att_Off + T) - Max_S);
               begin
                  C.Att_Scores (Att_Off + T) := W;
                  Denom := Denom + W;
               end;
            end loop;

            declare
               Inv_D : constant Float := 1.0 / Denom;
            begin
               for D in 0 .. C.Head_Size - 1 loop
                  C.Out_Buf (Q_Off + D) := 0.0;
               end loop;
               for T in C.T_Start .. C.Pos loop
                  declare
                     W     : constant Float := C.Att_Scores (Att_Off + T) * Inv_D;
                     V_Off : constant Natural := C.Slot_KV_Base + T * C.KV_Dim + KV_H;
                  begin
                     for D in 0 .. C.Head_Size - 1 loop
                        C.Out_Buf (Q_Off + D) :=
                          C.Out_Buf (Q_Off + D) + W * QK.F16_To_F32 (C.V_Cache (V_Off + D));
                     end loop;
                  end;
               end loop;
            end;
         end;
      end loop;
   end Attn_Slice;

   ----------------------------------------------------------------------------
   --  Parallel Sparse MoE Expert Execution (1 barrier for all 8 top experts!)
   ----------------------------------------------------------------------------
   type Top_Id_Array is array (0 .. Max_Experts_Top - 1) of Natural;

   type MoE_Ctx is record
      Weights_Addr  : System.Address;
      Weights_Len   : Positive_Byte_Offset;
      Gate_Up_Off   : Byte_Offset;
      Gate_Up_Quant : G.GGML_Quant_Type;
      Gate_Up_Row   : QK.Row_Stride_Bytes;
      Gate_Up_Exp   : Byte_Offset;
      Down_Off      : Byte_Offset;
      Down_Quant    : G.GGML_Quant_Type;
      Down_Row      : QK.Row_Stride_Bytes;
      Down_Exp      : Byte_Offset;
      Dim           : Positive;
      Expert_FFN    : Positive;
      N_Used        : Positive;
      Top_Ids       : Top_Id_Array;
      Situ_Beta     : Float;
      Situ_LB       : Float;
      X_F32         : Float_Array_Access;
      X_Q8          : QK.Q8_Act_Access;
      X_Q8K         : QK.Q8K_Act_Access;
      Exp_Gate_Up   : Float_Array_Access;
      Exp_Act       : Float_Array_Access;
      Exp_Out       : Float_Array_Access;
      Exp_Q8        : QK.Q8_Act_Access;
      Exp_Q8K       : QK.Q8K_Act_Access;
   end record;

   procedure MoE_Expert_Slice
     (Ctx_Addr  : System.Address;
      Id        : Natural;
      N_Threads : Positive)
   is
      C    : MoE_Ctx with Import, Address => Ctx_Addr;
      Data : Byte_Array (0 .. C.Weights_Len - 1) with Import, Address => C.Weights_Addr;
      K_First  : constant Natural := (Id * C.N_Used) / N_Threads;
      K_Next   : constant Natural := ((Id + 1) * C.N_Used) / N_Threads;
      Inv_Beta : constant Float   := 1.0 / C.Situ_Beta;
      Inv_LB   : constant Float   := (if C.Situ_LB > 0.0 then 1.0 / C.Situ_LB else 0.0);
      Q8_Per   : constant Natural := C.Expert_FFN / 32;
      Q8K_Per  : constant Natural := Natural'Max (1, C.Expert_FFN / 256);
   begin
      for K in K_First .. K_Next - 1 loop
         declare
            E_Id   : constant Natural := C.Top_Ids (K);
            GU_Off : constant Byte_Offset := C.Gate_Up_Off + Byte_Offset (E_Id) * C.Gate_Up_Exp;
            DN_Off : constant Byte_Offset := C.Down_Off + Byte_Offset (E_Id) * C.Down_Exp;
            GU_Y   : Float_Array (0 .. 2 * C.Expert_FFN - 1)
              with Import, Address => C.Exp_Gate_Up (K * 2 * C.Expert_FFN)'Address;
            Act_V  : Float_Array (0 .. C.Expert_FFN - 1)
              with Import, Address => C.Exp_Act (K * C.Expert_FFN)'Address;
            Out_V  : Float_Array (0 .. C.Dim - 1)
              with Import, Address => C.Exp_Out (K * C.Dim)'Address;
            EQ8_V  : QK.Q8_Act_Array (0 .. Q8_Per - 1)
              with Import, Address => C.Exp_Q8 (K * Q8_Per)'Address;
            EQ8K_V : QK.Q8K_Act_Array (0 .. Q8K_Per - 1)
              with Import, Address => C.Exp_Q8K (K * Q8K_Per)'Address;
         begin
            --  1. Gate+Up projection for expert E_Id
            QK.Compute_MatVec_Range
              (Data      => Data,
               Base_Off  => GU_Off,
               Quant     => C.Gate_Up_Quant,
               Stride    => C.Gate_Up_Row,
               Cols      => C.Dim,
               Row_First => 0,
               Row_Last  => 2 * C.Expert_FFN - 1,
               X_F32     => C.X_F32.all,
               X_Q8      => C.X_Q8.all,
               X_Q8K     => C.X_Q8K.all,
               Y         => GU_Y);

            --  2. SiTU activation: beta*tanh(g/beta)*sigmoid(g) * lb*tanh(u/lb)
            for J in 0 .. C.Expert_FFN - 1 loop
               declare
                  G_Val : constant Float := GU_Y (J);
                  U_Val : constant Float := GU_Y (C.Expert_FFN + J);
                  Act_G : constant Float :=
                    C.Situ_Beta * Fast_Tanh (G_Val * Inv_Beta) * Sigmoid (G_Val);
                  Act_U : constant Float :=
                    (if C.Situ_LB > 0.0
                     then C.Situ_LB * Fast_Tanh (U_Val * Inv_LB)
                     else U_Val);
               begin
                  Act_V (J) := Act_G * Act_U;
               end;
            end loop;

            --  3. Quantize expert activation & run Down projection
            case QK.Activation_Kind_Of (C.Down_Quant) is
               when QK.Act_F32  => null;
               when QK.Act_Q8_0 => QK.Quantize_Vector_Q8_0 (Act_V, C.Expert_FFN, EQ8_V);
               when QK.Act_Q8_K => QK.Quantize_Vector_Q8_K (Act_V, C.Expert_FFN, EQ8K_V);
            end case;

            QK.Compute_MatVec_Range
              (Data      => Data,
               Base_Off  => DN_Off,
               Quant     => C.Down_Quant,
               Stride    => C.Down_Row,
               Cols      => C.Expert_FFN,
               Row_First => 0,
               Row_Last  => C.Dim - 1,
               X_F32     => Act_V,
               X_Q8      => EQ8_V,
               X_Q8K     => EQ8K_V,
               Y         => Out_V);
         end;
      end loop;
   end MoE_Expert_Slice;

   ----------------------------------------------------------------------------
   --  Compile
   ----------------------------------------------------------------------------
   procedure Compile
     (Weights_Addr : System.Address;
      Weights_Len  : Positive_Byte_Offset;
      Parsed       : Models.GGUF.Parsed_GGUF;
      Max_Ctx      : Positive := 512;
      Model        : out Compiled_Model;
      Ok           : out Boolean)
   is
      function Need (Name : String; Out_T : out G.Tensor_Info) return Boolean is
         Idx : constant G.Tensor_Count_Range := G.Find_Tensor (Parsed, Name);
      begin
         if Idx = 0 then
            Out_T := (others => <>);
            return False;
         end if;
         Out_T := Parsed.Tensors (Idx);
         return True;
      end Need;

      Meta : G.Model_Meta renames Parsed.Meta;
   begin
      Ok := False;
      Model.Ready := False;
      if Weights_Addr = System.Null_Address or else not Parsed.Valid then
         return;
      end if;
      if not (G.Arch_Equals (Parsed, "inkling2_loop") or else G.Arch_Equals (Parsed, "inkling2")) then
         return;
      end if;
      if Meta.Dim = 0 or else Meta.N_Layers = 0 or else Meta.N_Heads = 0
        or else Meta.N_KV_Heads = 0 or else Meta.Head_Size = 0
        or else Meta.Expert_Count = 0 or else Meta.Expert_Used = 0
        or else Meta.Expert_Used > Max_Experts_Top
        or else Meta.Expert_FFN_Dim = 0
        or else Meta.N_Heads mod Meta.N_KV_Heads /= 0
        or else Meta.ShortConv_L_Cache /= 4
        or else Meta.Attn_Res_Block_Size = 0
        or else Meta.Rel_Length = 0
      then
         return;
      end if;

      Model.Weights_Addr     := Weights_Addr;
      Model.Weights_Len      := Weights_Len;
      Model.Dim              := Meta.Dim;
      Model.N_Phys           := Meta.N_Layers;
      Model.N_Heads          := Meta.N_Heads;
      Model.N_KV_Heads       := Meta.N_KV_Heads;
      Model.Head_Size        := Meta.Head_Size;
      Model.Q_Dim            := Meta.N_Heads * Meta.Head_Size;
      Model.KV_Dim           := Meta.N_KV_Heads * Meta.Head_Size;
      Model.KV_Mul           := Meta.N_Heads / Meta.N_KV_Heads;
      Model.Vocab_Padded     := Meta.Vocab_Size;
      Model.Vocab_Unpadded   := (if Meta.Vocab_Unpadded > 0 then Meta.Vocab_Unpadded else Meta.Vocab_Size);
      Model.Max_Ctx          := Max_Ctx;
      Model.Expert_Count     := Meta.Expert_Count;
      Model.Expert_Used      := Meta.Expert_Used;
      Model.Expert_FFN       := Meta.Expert_FFN_Dim;
      Model.Expert_W_Scale   := U32_To_F32 (Meta.Expert_Weight_Scale_Bits);
      Model.Situ_Beta        := U32_To_F32 (Meta.Situ_Beta_Bits);
      Model.Situ_Linear_Beta := U32_To_F32 (Meta.Situ_Linear_Beta_Bits);
      Model.Final_Logit_Cap  := U32_To_F32 (Meta.Final_Logit_Cap_Bits);
      Model.RMS_Eps          := U32_To_F32 (Meta.RMS_Eps_Bits);
      Model.SWA_Window       := (if Meta.SWA_Window > 0 then Meta.SWA_Window else 1024);
      Model.L_Cache          := Meta.ShortConv_L_Cache;
      Model.Block_Size       := Meta.Attn_Res_Block_Size;
      Model.Rel_Length       := Meta.Rel_Length;
      Model.Rel_Extent       := (if Meta.Rel_Extent > 0 then Meta.Rel_Extent else 1024);
      Model.QK_Clip          := U32_To_F32 (Meta.QK_Clip_Bits);
      Model.Rel_Clip         := U32_To_F32 (Meta.Rel_Clip_Bits);
      Model.Log_Scale_Floor  := (if Meta.Log_Scale_Floor > 0 then Meta.Log_Scale_Floor else 8192);
      Model.Log_Scale_Alpha  := U32_To_F32 (Meta.Log_Scale_Alpha_Bits);
      Model.BOS_Id           := Meta.BOS_Token_Id;
      Model.EOS_Id           := Meta.EOS_Token_Id;
      Model.SConv_Channels   := 2 * Model.KV_Dim + 2 * Model.Dim;

      if G.Arch_Equals (Parsed, "inkling2_loop") and then Meta.Loop_Count >= 2 then
         Model.Loop_Start     := Meta.Loop_Start;
         Model.Loop_End       := Meta.Loop_End;
         Model.Loop_Count     := Meta.Loop_Count;
         Model.Loop_Gate_Rank := Meta.Loop_Gate_Rank;
         if Model.Loop_Start >= Model.Loop_End or else Model.Loop_End > Model.N_Phys
           or else Model.Loop_Gate_Rank = 0
         then
            return;
         end if;
         Model.N_Slots := Model.N_Phys + (Model.Loop_Count - 1) * (Model.Loop_End - Model.Loop_Start);
      else
         Model.Loop_Start     := 0;
         Model.Loop_End       := 0;
         Model.Loop_Count     := 1;
         Model.Loop_Gate_Rank := 0;
         Model.N_Slots        := Model.N_Phys;
      end if;

      if not Need ("token_embd.weight", Model.Token_Embd)
        or else not Need ("token_embd_norm.weight", Model.Token_Embd_Norm)
        or else not Need ("output_norm.weight", Model.Output_Norm)
        or else not Need ("output_res_query.weight", Model.Output_Res_Query)
        or else not Need ("output.weight", Model.Output_Proj)
      then
         return;
      end if;

      Model.Layers := new Layer_Array (0 .. Model.N_Phys - 1);
      for I in 0 .. Model.N_Phys - 1 loop
         declare
            Pfx : constant String := "blk." & Trim_Nat (I) & ".";
            L   : Layer_Tensors renames Model.Layers (I);
         begin
            L.Is_SWA := (Shift_Right (Meta.SWA_Mask, I) and 1) /= 0;
            if not Need (Pfx & "attn_q.weight", L.Attn_Q)
              or else not Need (Pfx & "attn_k.weight", L.Attn_K)
              or else not Need (Pfx & "attn_v.weight", L.Attn_V)
              or else not Need (Pfx & "attn_output.weight", L.Attn_Output)
              or else not Need (Pfx & "attn_gate.weight", L.Attn_Gate)
              or else not Need (Pfx & "attn_q_clip.weight", L.Attn_Q_Clip)
              or else not Need (Pfx & "attn_sink_proj.weight", L.Attn_Sink_Proj)
              or else not Need (Pfx & "attn_rel.weight", L.Attn_Rel)
              or else not Need (Pfx & "attn_rel_bias.weight", L.Attn_Rel_Bias)
              or else not Need (Pfx & "attn_rel_clip.weight", L.Attn_Rel_Clip)
              or else not Need (Pfx & "attn_k_conv.weight", L.Attn_K_Conv)
              or else not Need (Pfx & "attn_v_conv.weight", L.Attn_V_Conv)
              or else not Need (Pfx & "attn_post_conv.weight", L.Attn_Post_Conv)
              or else not Need (Pfx & "ffn_res_query.weight", L.FFN_Res_Query)
              or else not Need (Pfx & "ffn_norm.weight", L.FFN_Norm)
              or else not Need (Pfx & "ffn_gate_inp.weight", L.FFN_Gate_Inp)
              or else not Need (Pfx & "ffn_gate_up_exps.weight", L.FFN_Gate_Up_Exps)
              or else not Need (Pfx & "ffn_down_exps.weight", L.FFN_Down_Exps)
              or else not Need (Pfx & "ffn_post_conv.weight", L.FFN_Post_Conv)
            then
               Free_Model (Model);
               return;
            end if;

            if L.Is_SWA then
               if not Need (Pfx & "attn_norm.weight", L.Attn_Norm) then
                  Free_Model (Model);
                  return;
               end if;
            else
               if not Need (Pfx & "attn_q_inp_norm.weight", L.Attn_Q_Inp_Norm)
                 or else not Need (Pfx & "attn_k_inp_norm.weight", L.Attn_K_Inp_Norm)
                 or else not Need (Pfx & "attn_v_inp_norm.weight", L.Attn_V_Inp_Norm)
                 or else not Need (Pfx & "attn_k_conv_proj.weight", L.Attn_K_Conv_Proj)
                 or else not Need (Pfx & "attn_v_conv_proj.weight", L.Attn_V_Conv_Proj)
               then
                  Free_Model (Model);
                  return;
               end if;
            end if;

            if I > 0 then
               if not Need (Pfx & "attn_res_query.weight", L.Attn_Res_Query) then
                  Free_Model (Model);
                  return;
               end if;
               L.Has_Attn_Res := True;
            end if;

            L.Has_Exp_Probs_B := Need (Pfx & "exp_probs_b.bias", L.Exp_Probs_B);
         end;
      end loop;

      if Model.Loop_Count >= 2 then
         declare
            N_Loop : constant Natural := Model.Loop_End - Model.Loop_Start;
            Ctrl_Names : constant array (0 .. 3) of Character := ['q', 'k', 'v', 'f'];
         begin
            Model.Loop_Layers := new Loop_Layer_Array (0 .. N_Loop - 1);
            for Lp in 0 .. N_Loop - 1 loop
               declare
                  Ip  : constant Natural := Model.Loop_Start + Lp;
                  Pfx : constant String := "blk." & Trim_Nat (Ip) & ".";
                  LL  : Loop_Layer_Tensors renames Model.Loop_Layers (Lp);
               begin
                  if not Need (Pfx & "loop_msg_query.weight", LL.Msg_Query) then
                     Free_Model (Model);
                     return;
                  end if;
                  for C in 0 .. 3 loop
                     declare
                        CN : constant String :=
                          (if Ctrl_Names (C) = 'f' then "ffn"
                           else [1 => Ctrl_Names (C)]);
                     begin
                        if not Need (Pfx & "loop_" & CN & "_ctrl_down.weight", LL.Ctrl (C).Down)
                          or else not Need (Pfx & "loop_" & CN & "_ctrl_gain.weight", LL.Ctrl (C).Gain)
                          or else not Need (Pfx & "loop_" & CN & "_ctrl_forget.weight", LL.Ctrl (C).Forget)
                        then
                           Free_Model (Model);
                           return;
                        end if;
                     end;
                  end loop;
               end;
            end loop;
         end;
      end if;

      Model.Ready := True;
      Ok := True;
   end Compile;

   procedure Free_Model (Model : in out Compiled_Model) is
   begin
      if Model.Layers /= null then
         Free_Layers (Model.Layers);
      end if;
      if Model.Loop_Layers /= null then
         Free_Loops (Model.Loop_Layers);
      end if;
      Model.Ready := False;
   end Free_Model;

   function Session_Ram_MiB (Model : Compiled_Model) return Models.MiB_Count is
      KV_Bytes   : constant Unsigned_64 :=
        Unsigned_64 (Model.N_Slots) * Unsigned_64 (Model.Max_Ctx)
        * Unsigned_64 (Model.KV_Dim) * 4;
      Conv_Bytes : constant Unsigned_64 :=
        Unsigned_64 (Model.N_Slots) * Unsigned_64 (Model.L_Cache - 1)
        * Unsigned_64 (Model.SConv_Channels) * 4;
      Total_MiB  : constant Unsigned_64 :=
        (KV_Bytes + Conv_Bytes + 8 * 1024 * 1024) / (1024 * 1024) + 1;
   begin
      return Models.MiB_Count (Unsigned_64'Min (Total_MiB, Unsigned_64 (Models.MiB_Count'Last)));
   end Session_Ram_MiB;

   procedure Create_Session
     (Model        : Compiled_Model;
      Sess         : in out Runtime_Session;
      Run_Parallel : Parallel_Run_Proc := null)
   is
      Max_Col  : constant Natural := Natural'Max (Natural'Max (Model.Q_Dim, 2 * Model.Dim), Model.Expert_FFN);
      KV_Elems : constant Natural := Model.N_Slots * Model.Max_Ctx * Model.KV_Dim;
      H_Len    : constant Natural := Model.L_Cache - 1;
      Q8_Per   : constant Natural := Model.Expert_FFN / 32;
      Q8K_Per  : constant Natural := Natural'Max (1, Model.Expert_FFN / 256);
   begin
      Sess.Active         := True;
      Sess.Dim            := Model.Dim;
      Sess.KV_Dim         := Model.KV_Dim;
      Sess.N_Slots        := Model.N_Slots;
      Sess.N_Heads        := Model.N_Heads;
      Sess.Max_Ctx        := Model.Max_Ctx;
      Sess.Vocab          := Model.Vocab_Unpadded;
      Sess.SConv_Channels := Model.SConv_Channels;
      Sess.Hist_Len       := H_Len;
      Sess.High_Water_Pos := 0;
      Sess.Run_Parallel   := Run_Parallel;

      Sess.K_Cache       := new U16_Array (0 .. KV_Elems - 1);
      Sess.V_Cache       := new U16_Array (0 .. KV_Elems - 1);
      Sess.Conv_Hist     := new Float_Array (0 .. Model.N_Slots * H_Len * Model.SConv_Channels - 1);
      Sess.Blocks_Raw    := new Float_Array (0 .. Max_Blocks * Model.Dim - 1);
      Sess.Blocks_Norm   := new Float_Array (0 .. (Max_Blocks + 1) * Model.Dim - 1);
      Sess.Bank_Norm     := new Float_Array (0 .. (Max_Blocks + 1) * Model.Dim - 1);
      Sess.Prelude_Cur   := new Float_Array (0 .. Model.Dim - 1);
      Sess.Cur           := new Float_Array (0 .. Model.Dim - 1);
      Sess.Inp_SA        := new Float_Array (0 .. Model.Dim - 1);
      Sess.FFN_Inp       := new Float_Array (0 .. Model.Dim - 1);
      Sess.Inp_Q         := new Float_Array (0 .. Model.Dim - 1);
      Sess.Inp_K         := new Float_Array (0 .. Model.Dim - 1);
      Sess.Inp_V         := new Float_Array (0 .. Model.Dim - 1);
      Sess.Msgs          := new Float_Array (0 .. 4 * Model.Dim - 1);
      Sess.Gate_In       := new Float_Array (0 .. 2 * Model.Dim - 1);
      Sess.Ctrl_H        := new Float_Array (0 .. Natural'Max (1, Model.Loop_Gate_Rank) - 1);
      Sess.Ctrl_Gain     := new Float_Array (0 .. Model.Dim - 1);
      Sess.Ctrl_Forget   := new Float_Array (0 .. Model.Dim - 1);
      Sess.Q             := new Float_Array (0 .. Model.Q_Dim - 1);
      Sess.K             := new Float_Array (0 .. Model.KV_Dim - 1);
      Sess.V             := new Float_Array (0 .. Model.KV_Dim - 1);
      Sess.R             := new Float_Array (0 .. Model.N_Heads * Model.Rel_Length - 1);
      Sess.Sinks         := new Float_Array (0 .. Model.N_Heads - 1);
      Sess.Dyn_Taps      := new Float_Array (0 .. Model.L_Cache * Model.N_KV_Heads - 1);
      Sess.Attn_Out      := new Float_Array (0 .. Model.Q_Dim - 1);
      Sess.Attn_Gate_Buf := new Float_Array (0 .. Model.Q_Dim - 1);
      Sess.Attn_Proj     := new Float_Array (0 .. Model.Dim - 1);
      Sess.Att_Scores    := new Float_Array (0 .. Model.N_Heads * Model.Max_Ctx - 1);
      Sess.Router_Logits := new Float_Array (0 .. Model.Expert_Count - 1);
      Sess.Exp_Gate_Up   := new Float_Array (0 .. Model.Expert_Used * 2 * Model.Expert_FFN - 1);
      Sess.Exp_Act       := new Float_Array (0 .. Model.Expert_Used * Model.Expert_FFN - 1);
      Sess.Exp_Out       := new Float_Array (0 .. Model.Expert_Used * Model.Dim - 1);
      Sess.Exp_Q8        := new QK.Q8_Act_Array (0 .. Model.Expert_Used * Q8_Per - 1);
      Sess.Exp_Q8K       := new QK.Q8K_Act_Array (0 .. Model.Expert_Used * Q8K_Per - 1);
      Sess.X_Q8          := new QK.Q8_Act_Array (0 .. Max_Col / 32);
      Sess.X_Q8K         := new QK.Q8K_Act_Array (0 .. Max_Col / 256);
      Sess.Logits        := new Float_Array (0 .. Model.Vocab_Unpadded - 1);

      Sess.K_Cache.all   := [others => 0];
      Sess.V_Cache.all   := [others => 0];
      Sess.Conv_Hist.all := [others => 0.0];
      Sess.Logits.all    := [others => 0.0];
   end Create_Session;

   procedure Zeroize_Session (Sess : in out Runtime_Session) is
      Limit : constant Natural := Natural'Min (Sess.High_Water_Pos, Sess.Max_Ctx);
   begin
      if not Sess.Active then
         return;
      end if;
      for S in 0 .. Sess.N_Slots - 1 loop
         declare
            Base : constant Natural := S * Sess.Max_Ctx * Sess.KV_Dim;
         begin
            for I in 0 .. Limit * Sess.KV_Dim - 1 loop
               Sess.K_Cache (Base + I) := 0;
               Sess.V_Cache (Base + I) := 0;
            end loop;
         end;
      end loop;
      Sess.Conv_Hist.all     := [others => 0.0];
      Sess.Blocks_Raw.all    := [others => 0.0];
      Sess.Blocks_Norm.all   := [others => 0.0];
      Sess.Bank_Norm.all     := [others => 0.0];
      Sess.Prelude_Cur.all   := [others => 0.0];
      Sess.Cur.all           := [others => 0.0];
      Sess.Inp_SA.all        := [others => 0.0];
      Sess.FFN_Inp.all       := [others => 0.0];
      Sess.Inp_Q.all         := [others => 0.0];
      Sess.Inp_K.all         := [others => 0.0];
      Sess.Inp_V.all         := [others => 0.0];
      Sess.Msgs.all          := [others => 0.0];
      Sess.Gate_In.all       := [others => 0.0];
      Sess.Ctrl_H.all        := [others => 0.0];
      Sess.Ctrl_Gain.all     := [others => 0.0];
      Sess.Ctrl_Forget.all   := [others => 0.0];
      Sess.Q.all             := [others => 0.0];
      Sess.K.all             := [others => 0.0];
      Sess.V.all             := [others => 0.0];
      Sess.R.all             := [others => 0.0];
      Sess.Sinks.all         := [others => 0.0];
      Sess.Dyn_Taps.all      := [others => 0.0];
      Sess.Attn_Out.all      := [others => 0.0];
      Sess.Attn_Gate_Buf.all := [others => 0.0];
      Sess.Attn_Proj.all     := [others => 0.0];
      Sess.Att_Scores.all    := [others => 0.0];
      Sess.Router_Logits.all := [others => 0.0];
      Sess.Exp_Gate_Up.all   := [others => 0.0];
      Sess.Exp_Act.all       := [others => 0.0];
      Sess.Exp_Out.all       := [others => 0.0];
      Sess.Logits.all        := [others => 0.0];
      Sess.Exp_Q8.all        := [others => (Q16 => [others => 0], Scale => 0.0, BSum => 0)];
      Sess.Exp_Q8K.all       := [others => (Q16 => [others => 0], BSum16 => [others => 0], BSum32 => [others => 0], Scale => 0.0)];
      Sess.X_Q8.all          := [others => (Q16 => [others => 0], Scale => 0.0, BSum => 0)];
      Sess.X_Q8K.all         := [others => (Q16 => [others => 0], BSum16 => [others => 0], BSum32 => [others => 0], Scale => 0.0)];
      if Sess.Batch /= null and then Sess.Batch.Ready then
         declare
            BW : Batch_Workspace renames Sess.Batch.all;
         begin
            BW.Cur.all           := [others => 0.0];
            BW.Inp_SA.all        := [others => 0.0];
            BW.FFN_Inp.all       := [others => 0.0];
            BW.Prelude_Cur.all   := [others => 0.0];
            BW.Blocks_Raw.all    := [others => 0.0];
            BW.Blocks_Norm.all   := [others => 0.0];
            BW.Bank_Norm.all     := [others => 0.0];
            BW.Inp_Q.all         := [others => 0.0];
            BW.Inp_K.all         := [others => 0.0];
            BW.Inp_V.all         := [others => 0.0];
            BW.Msgs.all          := [others => 0.0];
            BW.Gate_In.all       := [others => 0.0];
            BW.Ctrl_H.all        := [others => 0.0];
            BW.Ctrl_Gain.all     := [others => 0.0];
            BW.Ctrl_Forget.all   := [others => 0.0];
            BW.Q.all             := [others => 0.0];
            BW.K.all             := [others => 0.0];
            BW.V.all             := [others => 0.0];
            BW.R.all             := [others => 0.0];
            BW.Sinks.all         := [others => 0.0];
            BW.Dyn_Taps.all      := [others => 0.0];
            BW.Attn_Out.all      := [others => 0.0];
            BW.Attn_Gate_Buf.all := [others => 0.0];
            BW.Attn_Proj.all     := [others => 0.0];
            BW.Att_Scores.all    := [others => 0.0];
            BW.Router_Logits.all := [others => 0.0];
            BW.Exp_Slot_Out.all  := [others => 0.0];
            BW.W_Packed_X.all    := [others => 0.0];
            BW.W_Gate_Up.all     := [others => 0.0];
            BW.W_Act.all         := [others => 0.0];
            BW.W_Out.all         := [others => 0.0];
            BW.X_Q8.all          := [others => (Q16 => [others => 0], Scale => 0.0, BSum => 0)];
            BW.X_Q8K.all         := [others => (Q16 => [others => 0], BSum16 => [others => 0], BSum32 => [others => 0], Scale => 0.0)];
            BW.W_Q8.all          := [others => (Q16 => [others => 0], Scale => 0.0, BSum => 0)];
            BW.W_Q8K.all         := [others => (Q16 => [others => 0], BSum16 => [others => 0], BSum32 => [others => 0], Scale => 0.0)];
         end;
      end if;
      Sess.High_Water_Pos    := 0;
   end Zeroize_Session;

   procedure Destroy_Session (Sess : in out Runtime_Session) is
   begin
      if not Sess.Active then
         return;
      end if;
      Zeroize_Session (Sess);
      if Sess.Batch /= null then
         Free_Floats (Sess.Batch.Cur);
         Free_Floats (Sess.Batch.Inp_SA);
         Free_Floats (Sess.Batch.FFN_Inp);
         Free_Floats (Sess.Batch.Prelude_Cur);
         Free_Floats (Sess.Batch.Blocks_Raw);
         Free_Floats (Sess.Batch.Blocks_Norm);
         Free_Floats (Sess.Batch.Bank_Norm);
         Free_Floats (Sess.Batch.Inp_Q);
         Free_Floats (Sess.Batch.Inp_K);
         Free_Floats (Sess.Batch.Inp_V);
         Free_Floats (Sess.Batch.Msgs);
         Free_Floats (Sess.Batch.Gate_In);
         Free_Floats (Sess.Batch.Ctrl_H);
         Free_Floats (Sess.Batch.Ctrl_Gain);
         Free_Floats (Sess.Batch.Ctrl_Forget);
         Free_Floats (Sess.Batch.Q);
         Free_Floats (Sess.Batch.K);
         Free_Floats (Sess.Batch.V);
         Free_Floats (Sess.Batch.R);
         Free_Floats (Sess.Batch.Sinks);
         Free_Floats (Sess.Batch.Dyn_Taps);
         Free_Floats (Sess.Batch.Attn_Out);
         Free_Floats (Sess.Batch.Attn_Gate_Buf);
         Free_Floats (Sess.Batch.Attn_Proj);
         Free_Floats (Sess.Batch.Att_Scores);
         Free_Floats (Sess.Batch.Router_Logits);
         Free_Q8     (Sess.Batch.X_Q8);
         Free_Q8K    (Sess.Batch.X_Q8K);
         Free_Floats (Sess.Batch.Exp_Slot_Out);
         Free_Floats (Sess.Batch.W_Packed_X);
         Free_Floats (Sess.Batch.W_Gate_Up);
         Free_Floats (Sess.Batch.W_Act);
         Free_Floats (Sess.Batch.W_Out);
         Free_Q8     (Sess.Batch.W_Q8);
         Free_Q8K    (Sess.Batch.W_Q8K);
         Free_Batch_Rec (Sess.Batch);
      end if;
      Free_U16    (Sess.K_Cache);
      Free_U16    (Sess.V_Cache);
      Free_Floats (Sess.Conv_Hist);
      Free_Floats (Sess.Blocks_Raw);
      Free_Floats (Sess.Blocks_Norm);
      Free_Floats (Sess.Bank_Norm);
      Free_Floats (Sess.Prelude_Cur);
      Free_Floats (Sess.Cur);
      Free_Floats (Sess.Inp_SA);
      Free_Floats (Sess.FFN_Inp);
      Free_Floats (Sess.Inp_Q);
      Free_Floats (Sess.Inp_K);
      Free_Floats (Sess.Inp_V);
      Free_Floats (Sess.Msgs);
      Free_Floats (Sess.Gate_In);
      Free_Floats (Sess.Ctrl_H);
      Free_Floats (Sess.Ctrl_Gain);
      Free_Floats (Sess.Ctrl_Forget);
      Free_Floats (Sess.Q);
      Free_Floats (Sess.K);
      Free_Floats (Sess.V);
      Free_Floats (Sess.R);
      Free_Floats (Sess.Sinks);
      Free_Floats (Sess.Dyn_Taps);
      Free_Floats (Sess.Attn_Out);
      Free_Floats (Sess.Attn_Gate_Buf);
      Free_Floats (Sess.Attn_Proj);
      Free_Floats (Sess.Att_Scores);
      Free_Floats (Sess.Router_Logits);
      Free_Floats (Sess.Exp_Gate_Up);
      Free_Floats (Sess.Exp_Act);
      Free_Floats (Sess.Exp_Out);
      Free_Q8     (Sess.Exp_Q8);
      Free_Q8K    (Sess.Exp_Q8K);
      Free_Q8     (Sess.X_Q8);
      Free_Q8K    (Sess.X_Q8K);
      Free_Floats (Sess.Logits);
      Sess.Active := False;
   end Destroy_Session;

   ----------------------------------------------------------------------------
   --  Run one layer (virtual cache slot Il, physical weights Ip)
   ----------------------------------------------------------------------------
   procedure Run_Layer
     (Data      : Byte_Array;
      Model     : Compiled_Model;
      Sess      : in out Runtime_Session;
      Il        : Natural;
      Ip        : Natural;
      Pos       : Natural;
      Tau       : Float;
      N_Blocks  : in out Natural;
      Has_Loop  : Boolean;
      Loop_Idx  : Natural;
      Bank_Size : Natural)
   is
      L      : Layer_Tensors renames Model.Layers (Ip);
      Dim    : constant Positive := Model.Dim;
      Q_Dim  : constant Positive := Model.Q_Dim;
      KV_Dim : constant Positive := Model.KV_Dim;
      Is_SWA : constant Boolean  := L.Is_SWA;
   begin
      --  If looped pass > 0, compute 4 cross-pass messages from previous pass bank.
      if Has_Loop then
         Mix_States
           (Data        => Data,
            States_Norm => Sess.Bank_Norm.all,
            N_States    => Bank_Size,
            Query_T     => Model.Loop_Layers (Loop_Idx).Msg_Query,
            N_Queries   => 4,
            Dim         => Dim,
            Out_Buf     => Sess.Msgs.all);
      end if;

      --  Save residual input inpSA.
      Sess.Inp_SA.all := Sess.Cur.all;

      --  1. Attention inputs via Block Attention Residuals (if Ip > 0).
      if L.Has_Attn_Res then
         RMS_Norm_No_Gamma (Sess.Cur.all, 0, Sess.Blocks_Norm.all, N_Blocks * Dim, Dim, 1.0e-6);
         if Is_SWA then
            Mix_States (Data, Sess.Blocks_Norm.all, N_Blocks + 1, L.Attn_Res_Query, 1, Dim, Sess.Inp_Q.all);
            Sess.Inp_K.all := Sess.Inp_Q.all;
            Sess.Inp_V.all := Sess.Inp_Q.all;
         else
            declare
               Mix3 : Float_Array (0 .. 3 * Dim - 1);
            begin
               Mix_States (Data, Sess.Blocks_Norm.all, N_Blocks + 1, L.Attn_Res_Query, 3, Dim, Mix3);
               for I in 0 .. Dim - 1 loop
                  Sess.Inp_Q (I) := Mix3 (I);
                  Sess.Inp_K (I) := Mix3 (Dim + I);
                  Sess.Inp_V (I) := Mix3 (2 * Dim + I);
               end loop;
            end;
         end if;
      else
         Sess.Inp_Q.all := Sess.Cur.all;
         Sess.Inp_K.all := Sess.Cur.all;
         Sess.Inp_V.all := Sess.Cur.all;
      end if;

      --  2. Loop controllers on Q/K/V inputs (pass > 0).
      if Has_Loop then
         Apply_Loop_Control (Model, Sess, Model.Loop_Layers (Loop_Idx), 0, Sess.Inp_Q.all, 0);
         Apply_Loop_Control (Model, Sess, Model.Loop_Layers (Loop_Idx), 1, Sess.Inp_K.all, Dim);
         Apply_Loop_Control (Model, Sess, Model.Loop_Layers (Loop_Idx), 2, Sess.Inp_V.all, 2 * Dim);
      end if;

      --  3. Attention input RMSNorms.
      if Is_SWA and then Has_Loop then
         RMS_Norm_Weighted_InPlace (Data, L.Attn_Norm, Sess.Inp_Q.all, Dim, Model.RMS_Eps);
         RMS_Norm_Weighted_InPlace (Data, L.Attn_Norm, Sess.Inp_K.all, Dim, Model.RMS_Eps);
         RMS_Norm_Weighted_InPlace (Data, L.Attn_Norm, Sess.Inp_V.all, Dim, Model.RMS_Eps);
      elsif Is_SWA then
         RMS_Norm_Weighted_InPlace (Data, L.Attn_Norm, Sess.Inp_Q.all, Dim, Model.RMS_Eps);
         Sess.Inp_K.all := Sess.Inp_Q.all;
         Sess.Inp_V.all := Sess.Inp_Q.all;
      else
         RMS_Norm_Weighted_InPlace (Data, L.Attn_Q_Inp_Norm, Sess.Inp_Q.all, Dim, Model.RMS_Eps);
         RMS_Norm_Weighted_InPlace (Data, L.Attn_K_Inp_Norm, Sess.Inp_K.all, Dim, Model.RMS_Eps);
         RMS_Norm_Weighted_InPlace (Data, L.Attn_V_Inp_Norm, Sess.Inp_V.all, Dim, Model.RMS_Eps);
      end if;

      --  4. Projections driven by Inp_Q: Q, R, Sinks, Attn_Gate (share quantization!).
      Quantize_If_Needed (L.Attn_Q.Quant, Sess.Inp_Q.all, Dim, Sess);
      Run_MatVec (Model, Sess, L.Attn_Q, Q_Dim, Dim, Sess.Inp_Q, Sess.Q, Pre_Quant => True);
      Run_MatVec (Model, Sess, L.Attn_Rel, Model.N_Heads * Model.Rel_Length, Dim,
                  Sess.Inp_Q, Sess.R,
                  Pre_Quant => (QK.Activation_Kind_Of (L.Attn_Rel.Quant) = QK.Activation_Kind_Of (L.Attn_Q.Quant)));
      Run_MatVec (Model, Sess, L.Attn_Sink_Proj, Model.N_Heads, Dim,
                  Sess.Inp_Q, Sess.Sinks,
                  Pre_Quant => (QK.Activation_Kind_Of (L.Attn_Sink_Proj.Quant) = QK.Activation_Kind_Of (L.Attn_Q.Quant)));
      Run_MatVec (Model, Sess, L.Attn_Gate, Q_Dim, Dim,
                  Sess.Inp_Q, Sess.Attn_Gate_Buf,
                  Pre_Quant => (QK.Activation_Kind_Of (L.Attn_Gate.Quant) = QK.Activation_Kind_Of (L.Attn_Q.Quant)));

      --  5. K projection + ShortConv (with optional dynamic taps on full-attn layers).
      Run_MatVec (Model, Sess, L.Attn_K, KV_Dim, Dim, Sess.Inp_K, Sess.K);
      if not Is_SWA then
         Run_MatVec (Model, Sess, L.Attn_K_Conv_Proj, Model.L_Cache * Model.N_KV_Heads, Dim,
                     Sess.Inp_K, Sess.Dyn_Taps);
      end if;
      Apply_ShortConv (Data, Model, Sess, Il, 0, KV_Dim, L.Attn_K_Conv,
                       Has_Dyn => not Is_SWA, Dyn_Heads => Model.N_KV_Heads, Vec => Sess.K.all);

      --  6. V projection + ShortConv (with optional dynamic taps on full-attn layers).
      Run_MatVec (Model, Sess, L.Attn_V, KV_Dim, Dim, Sess.Inp_V, Sess.V);
      if not Is_SWA then
         Run_MatVec (Model, Sess, L.Attn_V_Conv_Proj, Model.L_Cache * Model.N_KV_Heads, Dim,
                     Sess.Inp_V, Sess.Dyn_Taps);
      end if;
      Apply_ShortConv (Data, Model, Sess, Il, KV_Dim, KV_Dim, L.Attn_V_Conv,
                       Has_Dyn => not Is_SWA, Dyn_Heads => Model.N_KV_Heads, Vec => Sess.V.all);

      --  7. Per-head Clip (Q, K, R), V RMSNorm, and full-attn log-position scaling Tau.
      Clip_Per_Head (Data, True,  L.Attn_Q_Clip,   Model.N_Heads,    Model.Head_Size,  Model.QK_Clip,  Sess.Q.all);
      Clip_Per_Head (Data, False, L.Attn_Q_Clip,   Model.N_KV_Heads, Model.Head_Size,  Model.QK_Clip,  Sess.K.all);
      for H in 0 .. Model.N_KV_Heads - 1 loop
         RMS_Norm_No_Gamma_InPlace (Sess.V.all, H * Model.Head_Size, Model.Head_Size, Model.RMS_Eps);
      end loop;
      Clip_Per_Head (Data, True,  L.Attn_Rel_Clip, Model.N_Heads,    Model.Rel_Length, Model.Rel_Clip, Sess.R.all);

      if not Is_SWA then
         for I in 0 .. Q_Dim - 1 loop
            Sess.Q (I) := Sess.Q (I) * Tau;
         end loop;
         for I in 0 .. Model.N_Heads * Model.Rel_Length - 1 loop
            Sess.R (I) := Sess.R (I) * Tau;
         end loop;
      end if;

      --  8. Store K, V into FP16 KV-cache for virtual slot Il at Pos.
      declare
         Slot_KV : constant Natural := Il * Model.Max_Ctx * KV_Dim;
         KV_Off  : constant Natural := Slot_KV + Pos * KV_Dim;
      begin
         for I in 0 .. KV_Dim - 1 loop
            Sess.K_Cache (KV_Off + I) := QK.F32_To_F16 (Sess.K (I));
            Sess.V_Cache (KV_Off + I) := QK.F32_To_F16 (Sess.V (I));
         end loop;

         --  9. Parallel Relative-Bias + Sink + SWA Self-Attention.
         declare
            T_Start : constant Natural :=
              (if Is_SWA and then Pos >= Model.SWA_Window
               then Pos - Model.SWA_Window + 1 else 0);
            Extent  : constant Positive :=
              (if Is_SWA then Model.SWA_Window else Model.Rel_Extent);
            ACtx    : aliased Attn_Ctx :=
              (Weights_Addr => Model.Weights_Addr,
               Weights_Len  => Model.Weights_Len,
               Rel_Bias_Off => L.Attn_Rel_Bias.Abs_Offset,
               Rel_Length   => Model.Rel_Length,
               Extent       => Extent,
               Slot_KV_Base => Slot_KV,
               Pos          => Pos,
               T_Start      => T_Start,
               Max_Ctx      => Model.Max_Ctx,
               N_Heads      => Model.N_Heads,
               KV_Dim       => KV_Dim,
               KV_Mul       => Model.KV_Mul,
               Head_Size    => Model.Head_Size,
               Inv_Sqrt_H   => 1.0 / M.Sqrt (Float (Model.Head_Size)),
               Q            => Sess.Q,
               R            => Sess.R,
               Sinks        => Sess.Sinks,
               K_Cache      => Sess.K_Cache,
               V_Cache      => Sess.V_Cache,
               Att_Scores   => Sess.Att_Scores,
               Out_Buf      => Sess.Attn_Out);
         begin
            Dispatch_Parallel (Sess, ACtx'Address, Attn_Slice'Access);
         end;
      end;

      --  10. Output gate, O projection, and post-attention ShortConv.
      for I in 0 .. Q_Dim - 1 loop
         Sess.Attn_Out (I) := Sess.Attn_Out (I) * Sigmoid (Sess.Attn_Gate_Buf (I));
      end loop;
      Run_MatVec (Model, Sess, L.Attn_Output, Dim, Q_Dim, Sess.Attn_Out, Sess.Attn_Proj);
      Apply_ShortConv (Data, Model, Sess, Il, 2 * KV_Dim, Dim, L.Attn_Post_Conv,
                       Has_Dyn => False, Dyn_Heads => 0, Vec => Sess.Attn_Proj.all);

      --  11. Block residual boundary vs intra-block residual add.
      if Ip mod Model.Block_Size = 0 then
         --  Push Inp_SA to blocks (both raw and normalized) and start fresh stream.
         declare
            B_Off : constant Natural := N_Blocks * Dim;
         begin
            for I in 0 .. Dim - 1 loop
               Sess.Blocks_Raw (B_Off + I) := Sess.Inp_SA (I);
            end loop;
            RMS_Norm_No_Gamma (Sess.Inp_SA.all, 0, Sess.Blocks_Norm.all, B_Off, Dim, 1.0e-6);
            N_Blocks := N_Blocks + 1;
         end;
         Sess.Cur.all := Sess.Attn_Proj.all;
      else
         for I in 0 .. Dim - 1 loop
            Sess.Cur (I) := Sess.Inp_SA (I) + Sess.Attn_Proj (I);
         end loop;
      end if;

      --  12. Sparse MoE FFN.
      Sess.FFN_Inp.all := Sess.Cur.all;
      RMS_Norm_No_Gamma (Sess.Cur.all, 0, Sess.Blocks_Norm.all, N_Blocks * Dim, Dim, 1.0e-6);
      Mix_States (Data, Sess.Blocks_Norm.all, N_Blocks + 1, L.FFN_Res_Query, 1, Dim, Sess.Inp_Q.all);
      if Has_Loop then
         Apply_Loop_Control (Model, Sess, Model.Loop_Layers (Loop_Idx), 3, Sess.Inp_Q.all, 3 * Dim);
      end if;
      RMS_Norm_Weighted_InPlace (Data, L.FFN_Norm, Sess.Inp_Q.all, Dim, Model.RMS_Eps);

      --  Router: logits = ffn_gate_inp * inp_q, probs = sigmoid(logits), sel = probs + bias.
      Run_MatVec (Model, Sess, L.FFN_Gate_Inp, Model.Expert_Count, Dim, Sess.Inp_Q, Sess.Router_Logits);
      declare
         N_Exp  : constant Positive := Model.Expert_Count;
         N_Used : constant Positive := Model.Expert_Used;
         Probs  : array (0 .. 255) of Float;
         Sel    : array (0 .. 255) of Float;
         Used   : array (0 .. 255) of Boolean := [others => False];
         Top_E  : Top_Id_Array := [others => 0];
         Top_W  : array (0 .. Max_Experts_Top - 1) of Float := [others => 0.0];
         W_Sum  : Float := 1.0e-20;
      begin
         for E in 0 .. N_Exp - 1 loop
            declare
               P : constant Float := Sigmoid (Sess.Router_Logits (E));
               B : constant Float :=
                 (if L.Has_Exp_Probs_B
                  then Read_F32_LE (Data, L.Exp_Probs_B.Abs_Offset + Byte_Offset (E) * 4)
                  else 0.0);
            begin
               Probs (E) := P;
               Sel (E)   := P + B;
            end;
         end loop;

         --  Select Top-N_Used experts by Sel score.
         for K in 0 .. N_Used - 1 loop
            declare
               Best_E : Natural := 0;
               Best_S : Float   := -1.0e30;
            begin
               for E in 0 .. N_Exp - 1 loop
                  if not Used (E) and then Sel (E) > Best_S then
                     Best_S := Sel (E);
                     Best_E := E;
                  end if;
               end loop;
               Used (Best_E) := True;
               Top_E (K)     := Best_E;
               Top_W (K)     := Probs (Best_E);
               W_Sum         := W_Sum + Probs (Best_E);
            end;
         end loop;

         declare
            Scale_W : constant Float := Model.Expert_W_Scale / W_Sum;
         begin
            for K in 0 .. N_Used - 1 loop
               Top_W (K) := Top_W (K) * Scale_W;
            end loop;
         end;

         --  Quantize router input ONCE for all 8 selected experts.
         Quantize_If_Needed (L.FFN_Gate_Up_Exps.Quant, Sess.Inp_Q.all, Dim, Sess);

         declare
            GU_Row : constant QK.Row_Stride_Bytes := QK.Row_Byte_Stride (L.FFN_Gate_Up_Exps.Quant, Dim);
            DN_Row : constant QK.Row_Stride_Bytes := QK.Row_Byte_Stride (L.FFN_Down_Exps.Quant, Model.Expert_FFN);
            MCtx   : aliased MoE_Ctx :=
              (Weights_Addr  => Model.Weights_Addr,
               Weights_Len   => Model.Weights_Len,
               Gate_Up_Off   => L.FFN_Gate_Up_Exps.Abs_Offset,
               Gate_Up_Quant => L.FFN_Gate_Up_Exps.Quant,
               Gate_Up_Row   => GU_Row,
               Gate_Up_Exp   => Byte_Offset (2 * Model.Expert_FFN) * GU_Row,
               Down_Off      => L.FFN_Down_Exps.Abs_Offset,
               Down_Quant    => L.FFN_Down_Exps.Quant,
               Down_Row      => DN_Row,
               Down_Exp      => Byte_Offset (Dim) * DN_Row,
               Dim           => Dim,
               Expert_FFN    => Model.Expert_FFN,
               N_Used        => N_Used,
               Top_Ids       => Top_E,
               Situ_Beta     => Model.Situ_Beta,
               Situ_LB       => Model.Situ_Linear_Beta,
               X_F32         => Sess.Inp_Q,
               X_Q8          => Sess.X_Q8,
               X_Q8K         => Sess.X_Q8K,
               Exp_Gate_Up   => Sess.Exp_Gate_Up,
               Exp_Act       => Sess.Exp_Act,
               Exp_Out       => Sess.Exp_Out,
               Exp_Q8        => Sess.Exp_Q8,
               Exp_Q8K       => Sess.Exp_Q8K);
         begin
            Dispatch_Parallel (Sess, MCtx'Address, MoE_Expert_Slice'Access);
         end;

         --  Weighted sum of top-K expert outputs.
         declare
            W0 : constant Float := Top_W (0);
         begin
            for I in 0 .. Dim - 1 loop
               Sess.Attn_Proj (I) := W0 * Sess.Exp_Out (I);
            end loop;
            for K in 1 .. N_Used - 1 loop
               declare
                  WK    : constant Float   := Top_W (K);
                  K_Off : constant Natural := K * Dim;
               begin
                  for I in 0 .. Dim - 1 loop
                     Sess.Attn_Proj (I) := Sess.Attn_Proj (I) + WK * Sess.Exp_Out (K_Off + I);
                  end loop;
               end;
            end loop;
         end;
      end;

      --  FFN post-conv + residual add.
      Apply_ShortConv (Data, Model, Sess, Il, 2 * KV_Dim + Dim, Dim, L.FFN_Post_Conv,
                       Has_Dyn => False, Dyn_Heads => 0, Vec => Sess.Attn_Proj.all);
      for I in 0 .. Dim - 1 loop
         Sess.Cur (I) := Sess.FFN_Inp (I) + Sess.Attn_Proj (I);
      end loop;
   end Run_Layer;

   ----------------------------------------------------------------------------
   --  Forward_Token
   ----------------------------------------------------------------------------
   procedure Forward_Token
     (Model          : Compiled_Model;
      Sess           : in out Runtime_Session;
      Token          : Natural;
      Pos            : Natural;
      Compute_Logits : Boolean := True)
   is
      Data       : Byte_Array (0 .. Model.Weights_Len - 1)
        with Import, Address => Model.Weights_Addr;
      Dim        : constant Positive := Model.Dim;
      Emb_Stride : constant QK.Row_Stride_Bytes := QK.Row_Byte_Stride (Model.Token_Embd.Quant, Dim);
      Ratio      : constant Float := Float (Pos + 1) / Float (Model.Log_Scale_Floor);
      Tau        : constant Float :=
        1.0 + Model.Log_Scale_Alpha * M.Ln (if Ratio > 1.0 then Ratio else 1.0);
      N_Blocks   : Natural := 0;
   begin
      if not Model.Ready or else not Sess.Active or else Pos >= Model.Max_Ctx then
         return;
      end if;
      if Pos + 1 > Sess.High_Water_Pos then
         Sess.High_Water_Pos := Pos + 1;
      end if;

      --  1. Embedding lookup + token_embd_norm.
      QK.Read_Row
        (Data,
         Model.Token_Embd.Abs_Offset + Byte_Offset (Token) * Emb_Stride,
         Model.Token_Embd.Quant,
         Dim,
         Sess.Cur.all);
      RMS_Norm_Weighted_InPlace (Data, Model.Token_Embd_Norm, Sess.Cur.all, Dim, Model.RMS_Eps);

      if Model.Loop_Count >= 2 then
         declare
            L_Start : constant Natural := Model.Loop_Start;
            L_End   : constant Natural := Model.Loop_End;
            Pre_Blk : Natural;
            Bank_Sz : Natural := 0;
         begin
            --  Prelude layers 0 .. Loop_Start - 1.
            for Il in 0 .. L_Start - 1 loop
               Run_Layer (Data, Model, Sess, Il, Il, Pos, Tau, N_Blocks, False, 0, 0);
            end loop;

            Sess.Prelude_Cur.all := Sess.Cur.all;
            Pre_Blk := N_Blocks;

            --  Looped core passes 0 .. Loop_Count - 1.
            for Pass in 0 .. Model.Loop_Count - 1 loop
               if Pass > 0 then
                  --  Bank = blocks[Pre_Blk + 1 .. N_Blocks - 1] + cur (all RMS-normalized).
                  Bank_Sz := 0;
                  for B in Pre_Blk + 1 .. N_Blocks - 1 loop
                     for I in 0 .. Dim - 1 loop
                        Sess.Bank_Norm (Bank_Sz * Dim + I) := Sess.Blocks_Norm (B * Dim + I);
                     end loop;
                     Bank_Sz := Bank_Sz + 1;
                  end loop;
                  RMS_Norm_No_Gamma (Sess.Cur.all, 0, Sess.Bank_Norm.all, Bank_Sz * Dim, Dim, 1.0e-6);
                  Bank_Sz := Bank_Sz + 1;

                  --  Reset stream back to prelude output & prelude blocks.
                  Sess.Cur.all := Sess.Prelude_Cur.all;
                  N_Blocks := Pre_Blk;
               end if;

               for Ip in L_Start .. L_End - 1 loop
                  declare
                     Il : constant Natural :=
                       (if Pass = 0 then Ip
                        else Model.N_Phys + (Pass - 1) * (L_End - L_Start) + (Ip - L_Start));
                  begin
                     Run_Layer (Data, Model, Sess, Il, Ip, Pos, Tau, N_Blocks,
                                Has_Loop  => (Pass > 0),
                                Loop_Idx  => Ip - L_Start,
                                Bank_Size => Bank_Sz);
                  end;
               end loop;
            end loop;

            --  Postlude layers Loop_End .. N_Phys - 1.
            for Il in L_End .. Model.N_Phys - 1 loop
               Run_Layer (Data, Model, Sess, Il, Il, Pos, Tau, N_Blocks, False, 0, 0);
            end loop;
         end;
      else
         for Il in 0 .. Model.N_Phys - 1 loop
            Run_Layer (Data, Model, Sess, Il, Il, Pos, Tau, N_Blocks, False, 0, 0);
         end loop;
      end if;

      --  Final output block mix + output_norm (always leave final hidden state in Sess.Inp_Q).
      RMS_Norm_No_Gamma (Sess.Cur.all, 0, Sess.Blocks_Norm.all, N_Blocks * Dim, Dim, 1.0e-6);
      Mix_States (Data, Sess.Blocks_Norm.all, N_Blocks + 1, Model.Output_Res_Query, 1, Dim, Sess.Inp_Q.all);
      RMS_Norm_Weighted_InPlace (Data, Model.Output_Norm, Sess.Inp_Q.all, Dim, Model.RMS_Eps);

      if Compute_Logits then
         Run_MatVec (Model, Sess, Model.Output_Proj, Model.Vocab_Unpadded, Dim,
                     Sess.Inp_Q, Sess.Logits);
         if Model.Final_Logit_Cap > 0.0 then
            declare
               Cap     : constant Float := Model.Final_Logit_Cap;
               Inv_Cap : constant Float := 1.0 / Cap;
            begin
               for V in 0 .. Model.Vocab_Unpadded - 1 loop
                  Sess.Logits (V) := Cap * Fast_Tanh (Sess.Logits (V) * Inv_Cap);
               end loop;
            end;
         end if;
      end if;
   end Forward_Token;

   ----------------------------------------------------------------------------
   --  Batched MatMat Prefill Infrastructure
   ----------------------------------------------------------------------------
   procedure Ensure_Batch_Workspace
     (Model : Compiled_Model;
      Sess  : in out Runtime_Session)
   is
      B_Max   : constant Positive := Max_Batch;
      Max_Col : constant Positive := Natural'Max (Natural'Max (Model.Q_Dim, 2 * Model.Dim), Model.Expert_FFN);
      MoE_Col : constant Positive := Natural'Max (Model.Dim, Model.Expert_FFN);
      Q8_Per  : constant Positive := Natural'Max (1, MoE_Col / 32);
      Q8K_Per : constant Positive := Natural'Max (1, MoE_Col / 256);
   begin
      if Sess.Batch /= null and then Sess.Batch.Ready then
         return;
      end if;
      Sess.Batch := new Batch_Workspace;
      declare
         BW : Batch_Workspace renames Sess.Batch.all;
      begin
         BW.B_Cap         := B_Max;
         BW.Cur           := new Float_Array (0 .. B_Max * Model.Dim - 1);
         BW.Inp_SA        := new Float_Array (0 .. B_Max * Model.Dim - 1);
         BW.FFN_Inp       := new Float_Array (0 .. B_Max * Model.Dim - 1);
         BW.Prelude_Cur   := new Float_Array (0 .. B_Max * Model.Dim - 1);
         BW.Blocks_Raw    := new Float_Array (0 .. B_Max * Max_Blocks * Model.Dim - 1);
         BW.Blocks_Norm   := new Float_Array (0 .. B_Max * (Max_Blocks + 1) * Model.Dim - 1);
         BW.Bank_Norm     := new Float_Array (0 .. B_Max * (Max_Blocks + 1) * Model.Dim - 1);
         BW.Inp_Q         := new Float_Array (0 .. B_Max * Model.Dim - 1);
         BW.Inp_K         := new Float_Array (0 .. B_Max * Model.Dim - 1);
         BW.Inp_V         := new Float_Array (0 .. B_Max * Model.Dim - 1);
         BW.Msgs          := new Float_Array (0 .. B_Max * 4 * Model.Dim - 1);
         BW.Gate_In       := new Float_Array (0 .. B_Max * 2 * Model.Dim - 1);
         BW.Ctrl_H        := new Float_Array (0 .. B_Max * Natural'Max (1, Model.Loop_Gate_Rank) - 1);
         BW.Ctrl_Gain     := new Float_Array (0 .. B_Max * Model.Dim - 1);
         BW.Ctrl_Forget   := new Float_Array (0 .. B_Max * Model.Dim - 1);
         BW.Q             := new Float_Array (0 .. B_Max * Model.Q_Dim - 1);
         BW.K             := new Float_Array (0 .. B_Max * Model.KV_Dim - 1);
         BW.V             := new Float_Array (0 .. B_Max * Model.KV_Dim - 1);
         BW.R             := new Float_Array (0 .. B_Max * Model.N_Heads * Model.Rel_Length - 1);
         BW.Sinks         := new Float_Array (0 .. B_Max * Model.N_Heads - 1);
         BW.Dyn_Taps      := new Float_Array (0 .. B_Max * Model.L_Cache * Model.N_KV_Heads - 1);
         BW.Attn_Out      := new Float_Array (0 .. B_Max * Model.Q_Dim - 1);
         BW.Attn_Gate_Buf := new Float_Array (0 .. B_Max * Model.Q_Dim - 1);
         BW.Attn_Proj     := new Float_Array (0 .. B_Max * Model.Dim - 1);
         BW.Att_Scores    := new Float_Array (0 .. B_Max * Model.N_Heads * Model.Max_Ctx - 1);
         BW.Router_Logits := new Float_Array (0 .. B_Max * Model.Expert_Count - 1);
         BW.X_Q8          := new QK.Q8_Act_Array (0 .. B_Max * Natural'Max (1, Max_Col / 32) - 1);
         BW.X_Q8K         := new QK.Q8K_Act_Array (0 .. B_Max * Natural'Max (1, Max_Col / 256) - 1);
         BW.Exp_Slot_Out  := new Float_Array (0 .. B_Max * Model.Expert_Used * Model.Dim - 1);
         BW.W_Packed_X    := new Float_Array (0 .. Max_MoE_Workers * B_Max * Model.Dim - 1);
         BW.W_Gate_Up     := new Float_Array (0 .. Max_MoE_Workers * B_Max * 2 * Model.Expert_FFN - 1);
         BW.W_Act         := new Float_Array (0 .. Max_MoE_Workers * B_Max * Model.Expert_FFN - 1);
         BW.W_Out         := new Float_Array (0 .. Max_MoE_Workers * B_Max * Model.Dim - 1);
         BW.W_Q8          := new QK.Q8_Act_Array (0 .. Max_MoE_Workers * B_Max * Q8_Per - 1);
         BW.W_Q8K         := new QK.Q8K_Act_Array (0 .. Max_MoE_Workers * B_Max * Q8K_Per - 1);
         BW.Ready         := True;
      end;
   end Ensure_Batch_Workspace;

   type MatMat_Ctx is record
      Weights_Addr : System.Address;
      Weights_Len  : Positive_Byte_Offset;
      Base_Off     : Byte_Offset;
      Quant        : G.GGML_Quant_Type;
      Stride       : QK.Row_Stride_Bytes;
      Cols         : Positive;
      Rows         : Positive;
      B_Count      : QK.Batch_Count;
      X_F32        : Float_Array_Access;
      X_Q8         : QK.Q8_Act_Access;
      X_Q8K        : QK.Q8K_Act_Access;
      Y_Out        : Float_Array_Access;
   end record;

   procedure MatMat_Slice
     (Ctx_Addr  : System.Address;
      Id        : Natural;
      N_Threads : Positive)
   is
      C : MatMat_Ctx with Import, Address => Ctx_Addr;
      Data : Byte_Array (0 .. C.Weights_Len - 1) with Import, Address => C.Weights_Addr;
      --  Align row partitions to 4 rows to match Compute_MatMat_Range's 4-row register tile.
      N_Tiles : constant Natural := (C.Rows + 3) / 4;
      T_First : constant Natural := (Id * N_Tiles) / N_Threads;
      T_Next  : constant Natural := ((Id + 1) * N_Tiles) / N_Threads;
      First_R : constant Natural := T_First * 4;
      Last_R  : constant Natural := Natural'Min (C.Rows, T_Next * 4);
   begin
      if First_R < Last_R then
         QK.Compute_MatMat_Range
           (Data      => Data,
            Base_Off  => C.Base_Off,
            Quant     => C.Quant,
            Stride    => C.Stride,
            Cols      => C.Cols,
            Row_First => First_R,
            Row_Last  => Last_R - 1,
            B_Count   => C.B_Count,
            X_F32     => C.X_F32.all,
            X_Q8      => C.X_Q8.all,
            X_Q8K     => C.X_Q8K.all,
            Y_Stride  => C.Rows,
            Y         => C.Y_Out.all);
      end if;
   end MatMat_Slice;

   procedure Quantize_Batch_If_Needed
     (Quant   : G.GGML_Quant_Type;
      X       : Float_Array;
      Cols    : Positive;
      B_Count : QK.Batch_Count;
      BW      : in out Batch_Workspace)
   with Inline is
   begin
      case QK.Activation_Kind_Of (Quant) is
         when QK.Act_F32  => null;
         when QK.Act_Q8_0 => QK.Quantize_Batch_Q8_0 (X, Cols, B_Count, BW.X_Q8.all);
         when QK.Act_Q8_K => QK.Quantize_Batch_Q8_K (X, Cols, B_Count, BW.X_Q8K.all);
      end case;
   end Quantize_Batch_If_Needed;

   procedure Run_MatMat
     (Model     : Compiled_Model;
      Sess      : in out Runtime_Session;
      Tensor    : G.Tensor_Info;
      Rows      : Positive;
      Cols      : Positive;
      B_Count   : QK.Batch_Count;
      X_Buf     : Float_Array_Access;
      Y_Buf     : Float_Array_Access;
      Pre_Quant : Boolean := False)
   is
      BW  : Batch_Workspace renames Sess.Batch.all;
      Ctx : aliased MatMat_Ctx :=
        (Weights_Addr => Model.Weights_Addr,
         Weights_Len  => Model.Weights_Len,
         Base_Off     => Tensor.Abs_Offset,
         Quant        => Tensor.Quant,
         Stride       => QK.Row_Byte_Stride (Tensor.Quant, Cols),
         Cols         => Cols,
         Rows         => Rows,
         B_Count      => B_Count,
         X_F32        => X_Buf,
         X_Q8         => BW.X_Q8,
         X_Q8K        => BW.X_Q8K,
         Y_Out        => Y_Buf);
   begin
      if not Pre_Quant then
         Quantize_Batch_If_Needed (Tensor.Quant, X_Buf.all, Cols, B_Count, BW);
      end if;
      if Rows >= 32 and then Sess.Run_Parallel /= null then
         Dispatch_Parallel (Sess, Ctx'Address, MatMat_Slice'Access);
      else
         MatMat_Slice (Ctx'Address, 0, 1);
      end if;
   end Run_MatMat;

   procedure RMS_Norm_Weighted_Slice
     (Data : Byte_Array;
      W_T  : G.Tensor_Info;
      Vec  : in out Float_Array;
      Off  : Natural;
      N    : Positive;
      Eps  : Float)
   is
      SS    : Float := 0.0;
      Scale : Float;
   begin
      for I in 0 .. N - 1 loop
         declare
            V : constant Float := Vec (Off + I);
         begin
            SS := SS + V * V;
         end;
      end loop;
      Scale := 1.0 / M.Sqrt (SS / Float (N) + Eps);
      if W_T.Quant = G.Quant_F32 then
         for I in 0 .. N - 1 loop
            Vec (Off + I) :=
              (Vec (Off + I) * Scale) * Read_F32_LE (Data, W_T.Abs_Offset + Byte_Offset (I) * 4);
         end loop;
      else
         for I in 0 .. N - 1 loop
            declare
               W_O : constant Byte_Offset := W_T.Abs_Offset + Byte_Offset (I) * 2;
               U16 : constant Unsigned_16 :=
                 Unsigned_16 (Data (W_O)) or Shift_Left (Unsigned_16 (Data (W_O + 1)), 8);
            begin
               Vec (Off + I) := (Vec (Off + I) * Scale) * QK.F16_To_F32 (U16);
            end;
         end loop;
      end if;
   end RMS_Norm_Weighted_Slice;

   procedure Apply_Loop_Control_Batch
     (Model    : Compiled_Model;
      Sess     : in out Runtime_Session;
      Loop_L   : Loop_Layer_Tensors;
      Ctrl_Idx : Natural;
      B_Count  : QK.Batch_Count;
      Vec      : in out Float_Array;
      Msg_Base : Natural)
   is
      BW   : Batch_Workspace renames Sess.Batch.all;
      Dim  : constant Positive := Model.Dim;
      Rank : constant Positive := Model.Loop_Gate_Rank;
   begin
      for T in 0 .. B_Count - 1 loop
         RMS_Norm_No_Gamma (Vec, T * Dim, BW.Gate_In.all, T * 2 * Dim, Dim, 1.0e-6);
         RMS_Norm_No_Gamma (BW.Msgs.all, T * 4 * Dim + Msg_Base, BW.Gate_In.all, T * 2 * Dim + Dim, Dim, 1.0e-6);
      end loop;

      Run_MatMat (Model, Sess, Loop_L.Ctrl (Ctrl_Idx).Down, Rank, 2 * Dim, B_Count,
                  BW.Gate_In, BW.Ctrl_H);
      Run_MatMat (Model, Sess, Loop_L.Ctrl (Ctrl_Idx).Gain, Dim, Rank, B_Count,
                  BW.Ctrl_H, BW.Ctrl_Gain);
      Run_MatMat (Model, Sess, Loop_L.Ctrl (Ctrl_Idx).Forget, Dim, Rank, B_Count,
                  BW.Ctrl_H, BW.Ctrl_Forget);

      for T in 0 .. B_Count - 1 loop
         declare
            V_Off : constant Natural := T * Dim;
            M_Off : constant Natural := T * 4 * Dim + Msg_Base;
         begin
            for I in 0 .. Dim - 1 loop
               declare
                  G_V : constant Float := Fast_Tanh (BW.Ctrl_Gain (V_Off + I));
                  F_V : constant Float := Fast_Tanh (BW.Ctrl_Forget (V_Off + I));
               begin
                  Vec (V_Off + I) := (1.0 - F_V) * Vec (V_Off + I) + G_V * BW.Msgs (M_Off + I);
               end;
            end loop;
         end;
      end loop;
   end Apply_Loop_Control_Batch;

   procedure Apply_ShortConv_Batch
     (Data       : Byte_Array;
      Model      : Compiled_Model;
      Sess       : in out Runtime_Session;
      Slot       : Natural;
      Chan_Off   : Natural;
      N_Channels : Positive;
      Weight_T   : G.Tensor_Info;
      Has_Dyn    : Boolean;
      Dyn_Heads  : Natural;
      B_Count    : QK.Batch_Count;
      Vec        : in out Float_Array;
      Dyn_Buf    : Float_Array)
   is
      L_C       : constant Positive := Model.L_Cache;
      H_Len     : constant Positive := L_C - 1;
      Slot_Base : constant Natural  := Slot * H_Len * Model.SConv_Channels;
      Scale     : constant Float    :=
        1.0 / M.Sqrt (Float ((if Has_Dyn then 2 else 1) * L_C + 1));
      Head_Dim  : constant Natural := (if Has_Dyn and then Dyn_Heads > 0
                                       then N_Channels / Dyn_Heads else 1);
      Dyn_Stride : constant Natural := L_C * Dyn_Heads;
   begin
      --  Causal across tokens: loop Ch outer (weights stay in registers!), T inner!
      for Ch in 0 .. N_Channels - 1 loop
         declare
            H0_Idx : constant Natural := Slot_Base + 0 * Model.SConv_Channels + Chan_Off + Ch;
            H1_Idx : constant Natural := Slot_Base + 1 * Model.SConv_Channels + Chan_Off + Ch;
            H2_Idx : constant Natural := Slot_Base + 2 * Model.SConv_Channels + Chan_Off + Ch;
            S0     : Float := Sess.Conv_Hist (H0_Idx);
            S1     : Float := Sess.Conv_Hist (H1_Idx);
            S2     : Float := Sess.Conv_Hist (H2_Idx);
            W_Off  : constant Byte_Offset := Weight_T.Abs_Offset + Byte_Offset (Ch * L_C) * 4;
            W0     : constant Float := Read_F32_LE (Data, W_Off);
            W1     : constant Float := Read_F32_LE (Data, W_Off + 4);
            W2     : constant Float := Read_F32_LE (Data, W_Off + 8);
            W3     : constant Float := Read_F32_LE (Data, W_Off + 12);
            H_Idx  : constant Natural := (if Has_Dyn then Ch / Head_Dim else 0);
         begin
            for T in 0 .. B_Count - 1 loop
               declare
                  V_Idx : constant Natural := T * N_Channels + Ch;
                  S3    : constant Float := Vec (V_Idx);
                  Acc   : Float := S0 * W0 + S1 * W1 + S2 * W2 + S3 * W3;
               begin
                  if Has_Dyn then
                     declare
                        D_Off : constant Natural := T * Dyn_Stride + H_Idx * L_C;
                     begin
                        Acc := Acc
                          + Dyn_Buf (D_Off + 0) * S3
                          + Dyn_Buf (D_Off + 1) * S2
                          + Dyn_Buf (D_Off + 2) * S1
                          + Dyn_Buf (D_Off + 3) * S0;
                     end;
                  end if;
                  S0 := S1;
                  S1 := S2;
                  S2 := S3;
                  Vec (V_Idx) := (S3 + Acc) * Scale;
               end;
            end loop;
            Sess.Conv_Hist (H0_Idx) := S0;
            Sess.Conv_Hist (H1_Idx) := S1;
            Sess.Conv_Hist (H2_Idx) := S2;
         end;
      end loop;
   end Apply_ShortConv_Batch;

   procedure Clip_Per_Head_Slice
     (Data      : Byte_Array;
      Has_Scale : Boolean;
      Scale_T   : G.Tensor_Info;
      N_Heads   : Positive;
      Head_Dim  : Positive;
      Threshold : Float;
      Vec       : in out Float_Array;
      Vec_Off   : Natural)
   is
   begin
      for H in 0 .. N_Heads - 1 loop
         declare
            Base : constant Natural := Vec_Off + H * Head_Dim;
            SS   : Float := 0.0;
         begin
            if Has_Scale then
               declare
                  W_Base : constant Byte_Offset :=
                    Scale_T.Abs_Offset + Byte_Offset (H * Head_Dim) * 4;
               begin
                  for D in 0 .. Head_Dim - 1 loop
                     declare
                        V : constant Float :=
                          Vec (Base + D) * Read_F32_LE (Data, W_Base + Byte_Offset (D) * 4);
                     begin
                        Vec (Base + D) := V;
                        SS := SS + V * V;
                     end;
                  end loop;
               end;
            else
               for D in 0 .. Head_Dim - 1 loop
                  declare
                     V : constant Float := Vec (Base + D);
                  begin
                     SS := SS + V * V;
                  end;
               end loop;
            end if;

            declare
               Norm : constant Float := M.Sqrt (SS);
            begin
               if Norm > Threshold then
                  declare
                     S : constant Float := Threshold / Norm;
                  begin
                     for D in 0 .. Head_Dim - 1 loop
                        Vec (Base + D) := Vec (Base + D) * S;
                     end loop;
                  end;
               end if;
            end;
         end;
      end loop;
   end Clip_Per_Head_Slice;

   type Batch_Attn_Ctx is record
      Weights_Addr : System.Address;
      Weights_Len  : Positive_Byte_Offset;
      Rel_Bias_Off : Byte_Offset;
      Rel_Length   : Positive;
      Extent       : Positive;
      Is_SWA       : Boolean;
      SWA_Window   : Positive;
      Slot_KV_Base : Natural;
      Start_Pos    : Natural;
      B_Count      : QK.Batch_Count;
      Max_Ctx      : Positive;
      N_Heads      : Positive;
      Q_Dim        : Positive;
      KV_Dim       : Positive;
      KV_Mul       : Positive;
      Head_Size    : Positive;
      Inv_Sqrt_H   : Float;
      Q            : Float_Array_Access;
      R            : Float_Array_Access;
      Sinks        : Float_Array_Access;
      K_Cache      : U16_Array_Access;
      V_Cache      : U16_Array_Access;
      Att_Scores   : Float_Array_Access;
      Out_Buf      : Float_Array_Access;
   end record;

   procedure Batch_Attn_Slice
     (Ctx_Addr  : System.Address;
      Id        : Natural;
      N_Threads : Positive)
   is
      C       : Batch_Attn_Ctx with Import, Address => Ctx_Addr;
      Data    : Byte_Array (0 .. C.Weights_Len - 1) with Import, Address => C.Weights_Addr;
      Total_W : constant Natural := C.B_Count * C.N_Heads;
      W_First : constant Natural := (Id * Total_W) / N_Threads;
      W_Next  : constant Natural := ((Id + 1) * Total_W) / N_Threads;
      R_Stride : constant Positive := C.N_Heads * C.Rel_Length;
   begin
      for W_Idx in W_First .. W_Next - 1 loop
         declare
            Tok     : constant Natural := W_Idx / C.N_Heads;
            H       : constant Natural := W_Idx mod C.N_Heads;
            Pos     : constant Natural := C.Start_Pos + Tok;
            T_Start : constant Natural :=
              (if C.Is_SWA and then Pos >= C.SWA_Window
               then Pos - C.SWA_Window + 1 else 0);
            Q_Off   : constant Natural := Tok * C.Q_Dim + H * C.Head_Size;
            R_Off   : constant Natural := Tok * R_Stride + H * C.Rel_Length;
            KV_H    : constant Natural := (H / C.KV_Mul) * C.Head_Size;
            Att_Off : constant Natural := W_Idx * C.Max_Ctx;
            Sink_S  : constant Float   := C.Sinks (Tok * C.N_Heads + H);
            Max_S   : Float            := Sink_S;
            Denom   : Float;
         begin
            for T in T_Start .. Pos loop
               declare
                  K_Off : constant Natural := C.Slot_KV_Base + T * C.KV_Dim + KV_H;
                  Dot   : Float := 0.0;
                  Dist  : constant Natural := Pos - T;
                  Rel_B : Float := 0.0;
                  Score : Float;
               begin
                  for D in 0 .. C.Head_Size - 1 loop
                     Dot := Dot + C.Q (Q_Off + D) * QK.F16_To_F32 (C.K_Cache (K_Off + D));
                  end loop;
                  if Dist < C.Extent then
                     declare
                        B_Off : constant Byte_Offset :=
                          C.Rel_Bias_Off + Byte_Offset (Dist * C.Rel_Length) * 4;
                     begin
                        for K_R in 0 .. C.Rel_Length - 1 loop
                           Rel_B := Rel_B + C.R (R_Off + K_R)
                             * Read_F32_LE (Data, B_Off + Byte_Offset (K_R) * 4);
                        end loop;
                     end;
                  end if;
                  Score := Dot * C.Inv_Sqrt_H + Rel_B;
                  C.Att_Scores (Att_Off + T) := Score;
                  if Score > Max_S then
                     Max_S := Score;
                  end if;
               end;
            end loop;

            Denom := M.Fast_Exp (Sink_S - Max_S);
            for T in T_Start .. Pos loop
               declare
                  W : constant Float := M.Fast_Exp (C.Att_Scores (Att_Off + T) - Max_S);
               begin
                  C.Att_Scores (Att_Off + T) := W;
                  Denom := Denom + W;
               end;
            end loop;

            declare
               Inv_D : constant Float := 1.0 / Denom;
            begin
               for D in 0 .. C.Head_Size - 1 loop
                  C.Out_Buf (Q_Off + D) := 0.0;
               end loop;
               for T in T_Start .. Pos loop
                  declare
                     W     : constant Float := C.Att_Scores (Att_Off + T) * Inv_D;
                     V_Off : constant Natural := C.Slot_KV_Base + T * C.KV_Dim + KV_H;
                  begin
                     for D in 0 .. C.Head_Size - 1 loop
                        C.Out_Buf (Q_Off + D) :=
                          C.Out_Buf (Q_Off + D) + W * QK.F16_To_F32 (C.V_Cache (V_Off + D));
                     end loop;
                  end;
               end loop;
            end;
         end;
      end loop;
   end Batch_Attn_Slice;

   --  Expert-grouped batched MoE execution: each active expert runs ONCE with
   --  Compute_MatMat_Range across all tokens routed to it in the batch!
   Max_Experts_Total : constant := 256;
   type Exp_Count_Array  is array (0 .. Max_Experts_Total - 1) of Natural;
   type Exp_Active_Array is array (0 .. Max_Experts_Total - 1) of Natural;
   type Exp_Tok_Table    is array (0 .. Max_Experts_Total - 1, 0 .. Max_Batch - 1) of Natural;
   type Exp_Slot_Table   is array (0 .. Max_Experts_Total - 1, 0 .. Max_Batch - 1) of Natural;

   type Batch_MoE_Ctx is record
      Weights_Addr  : System.Address;
      Weights_Len   : Positive_Byte_Offset;
      Gate_Up_Off   : Byte_Offset;
      Gate_Up_Quant : G.GGML_Quant_Type;
      Gate_Up_Row   : QK.Row_Stride_Bytes;
      Gate_Up_Exp   : Byte_Offset;
      Down_Off      : Byte_Offset;
      Down_Quant    : G.GGML_Quant_Type;
      Down_Row      : QK.Row_Stride_Bytes;
      Down_Exp      : Byte_Offset;
      Dim           : Positive;
      Expert_FFN    : Positive;
      Situ_Beta     : Float;
      Situ_LB       : Float;
      B_Max         : Positive;
      Q8_Per_Tok    : Positive;
      Q8K_Per_Tok   : Positive;
      N_Active      : Natural;
      Active_Ids    : Exp_Active_Array;
      Exp_Counts    : Exp_Count_Array;
      Exp_Toks      : Exp_Tok_Table;
      Exp_Slots     : Exp_Slot_Table;
      Inp_Q         : Float_Array_Access;
      Slot_Out      : Float_Array_Access;
      W_Packed_X    : Float_Array_Access;
      W_Gate_Up     : Float_Array_Access;
      W_Act         : Float_Array_Access;
      W_Out         : Float_Array_Access;
      W_Q8          : QK.Q8_Act_Access;
      W_Q8K         : QK.Q8K_Act_Access;
   end record;

   procedure Batch_MoE_Slice
     (Ctx_Addr  : System.Address;
      Id        : Natural;
      N_Threads : Positive)
   is
      C           : Batch_MoE_Ctx with Import, Address => Ctx_Addr;
      Data        : Byte_Array (0 .. C.Weights_Len - 1) with Import, Address => C.Weights_Addr;
      Eff_Threads : constant Positive := Positive'Min (N_Threads, Max_MoE_Workers);
      Inv_Beta    : constant Float := 1.0 / C.Situ_Beta;
      Inv_LB      : constant Float := (if C.Situ_LB > 0.0 then 1.0 / C.Situ_LB else 0.0);
   begin
      if Id >= Eff_Threads or else C.N_Active = 0 then
         return;
      end if;

      declare
         PX_Off  : constant Natural := Id * C.B_Max * C.Dim;
         GU_Off0 : constant Natural := Id * C.B_Max * 2 * C.Expert_FFN;
         AC_Off0 : constant Natural := Id * C.B_Max * C.Expert_FFN;
         OU_Off0 : constant Natural := Id * C.B_Max * C.Dim;
         Q8_Off0 : constant Natural := Id * C.B_Max * C.Q8_Per_Tok;
         QK_Off0 : constant Natural := Id * C.B_Max * C.Q8K_Per_Tok;

         Packed_X : Float_Array (0 .. C.B_Max * C.Dim - 1)
           with Import, Address => C.W_Packed_X (PX_Off)'Address;
         GU_Y     : Float_Array (0 .. C.B_Max * 2 * C.Expert_FFN - 1)
           with Import, Address => C.W_Gate_Up (GU_Off0)'Address;
         Act_V    : Float_Array (0 .. C.B_Max * C.Expert_FFN - 1)
           with Import, Address => C.W_Act (AC_Off0)'Address;
         Out_V    : Float_Array (0 .. C.B_Max * C.Dim - 1)
           with Import, Address => C.W_Out (OU_Off0)'Address;
         WQ8      : QK.Q8_Act_Array (0 .. C.B_Max * C.Q8_Per_Tok - 1)
           with Import, Address => C.W_Q8 (Q8_Off0)'Address;
         WQ8K     : QK.Q8K_Act_Array (0 .. C.B_Max * C.Q8K_Per_Tok - 1)
           with Import, Address => C.W_Q8K (QK_Off0)'Address;
         Idx      : Natural := Id;
      begin
         while Idx < C.N_Active loop
            declare
               E_Id   : constant Natural := C.Active_Ids (Idx);
               Cnt    : constant QK.Batch_Count := QK.Batch_Count (C.Exp_Counts (E_Id));
               GU_Off : constant Byte_Offset := C.Gate_Up_Off + Byte_Offset (E_Id) * C.Gate_Up_Exp;
               DN_Off : constant Byte_Offset := C.Down_Off + Byte_Offset (E_Id) * C.Down_Exp;
            begin
               --  1. Gather tokens routed to expert E_Id
               for M_I in 0 .. Cnt - 1 loop
                  declare
                     Src_O : constant Natural := C.Exp_Toks (E_Id, M_I) * C.Dim;
                     Dst_O : constant Natural := M_I * C.Dim;
                  begin
                     for D in 0 .. C.Dim - 1 loop
                        Packed_X (Dst_O + D) := C.Inp_Q (Src_O + D);
                     end loop;
                  end;
               end loop;

               --  2. Quantize gathered tokens & compute Gate+Up via MatVec (Cnt=1) or MatMat (Cnt>=2)
               if Cnt = 1 then
                  case QK.Activation_Kind_Of (C.Gate_Up_Quant) is
                     when QK.Act_F32  => null;
                     when QK.Act_Q8_0 => QK.Quantize_Vector_Q8_0 (Packed_X, C.Dim, WQ8);
                     when QK.Act_Q8_K => QK.Quantize_Vector_Q8_K (Packed_X, C.Dim, WQ8K);
                  end case;
                  QK.Compute_MatVec_Range
                    (Data      => Data,
                     Base_Off  => GU_Off,
                     Quant     => C.Gate_Up_Quant,
                     Stride    => C.Gate_Up_Row,
                     Cols      => C.Dim,
                     Row_First => 0,
                     Row_Last  => 2 * C.Expert_FFN - 1,
                     X_F32     => Packed_X,
                     X_Q8      => WQ8,
                     X_Q8K     => WQ8K,
                     Y         => GU_Y);
               else
                  case QK.Activation_Kind_Of (C.Gate_Up_Quant) is
                     when QK.Act_F32  => null;
                     when QK.Act_Q8_0 => QK.Quantize_Batch_Q8_0 (Packed_X, C.Dim, Cnt, WQ8);
                     when QK.Act_Q8_K => QK.Quantize_Batch_Q8_K (Packed_X, C.Dim, Cnt, WQ8K);
                  end case;
                  QK.Compute_MatMat_Range
                    (Data      => Data,
                     Base_Off  => GU_Off,
                     Quant     => C.Gate_Up_Quant,
                     Stride    => C.Gate_Up_Row,
                     Cols      => C.Dim,
                     Row_First => 0,
                     Row_Last  => 2 * C.Expert_FFN - 1,
                     B_Count   => Cnt,
                     X_F32     => Packed_X,
                     X_Q8      => WQ8,
                     X_Q8K     => WQ8K,
                     Y_Stride  => 2 * C.Expert_FFN,
                     Y         => GU_Y);
               end if;

               --  3. SiTU activation for all Cnt tokens
               for M_I in 0 .. Cnt - 1 loop
                  declare
                     G_Base : constant Natural := M_I * 2 * C.Expert_FFN;
                     A_Base : constant Natural := M_I * C.Expert_FFN;
                  begin
                     for J in 0 .. C.Expert_FFN - 1 loop
                        declare
                           G_Val : constant Float := GU_Y (G_Base + J);
                           U_Val : constant Float := GU_Y (G_Base + C.Expert_FFN + J);
                           Act_G : constant Float :=
                             C.Situ_Beta * Fast_Tanh (G_Val * Inv_Beta) * Sigmoid (G_Val);
                           Act_U : constant Float :=
                             (if C.Situ_LB > 0.0
                              then C.Situ_LB * Fast_Tanh (U_Val * Inv_LB)
                              else U_Val);
                        begin
                           Act_V (A_Base + J) := Act_G * Act_U;
                        end;
                     end loop;
                  end;
               end loop;

               --  4. Down projection via MatVec (Cnt=1) or MatMat (Cnt>=2)
               if Cnt = 1 then
                  case QK.Activation_Kind_Of (C.Down_Quant) is
                     when QK.Act_F32  => null;
                     when QK.Act_Q8_0 => QK.Quantize_Vector_Q8_0 (Act_V, C.Expert_FFN, WQ8);
                     when QK.Act_Q8_K => QK.Quantize_Vector_Q8_K (Act_V, C.Expert_FFN, WQ8K);
                  end case;
                  QK.Compute_MatVec_Range
                    (Data      => Data,
                     Base_Off  => DN_Off,
                     Quant     => C.Down_Quant,
                     Stride    => C.Down_Row,
                     Cols      => C.Expert_FFN,
                     Row_First => 0,
                     Row_Last  => C.Dim - 1,
                     X_F32     => Act_V,
                     X_Q8      => WQ8,
                     X_Q8K     => WQ8K,
                     Y         => Out_V);
               else
                  case QK.Activation_Kind_Of (C.Down_Quant) is
                     when QK.Act_F32  => null;
                     when QK.Act_Q8_0 => QK.Quantize_Batch_Q8_0 (Act_V, C.Expert_FFN, Cnt, WQ8);
                     when QK.Act_Q8_K => QK.Quantize_Batch_Q8_K (Act_V, C.Expert_FFN, Cnt, WQ8K);
                  end case;
                  QK.Compute_MatMat_Range
                    (Data      => Data,
                     Base_Off  => DN_Off,
                     Quant     => C.Down_Quant,
                     Stride    => C.Down_Row,
                     Cols      => C.Expert_FFN,
                     Row_First => 0,
                     Row_Last  => C.Dim - 1,
                     B_Count   => Cnt,
                     X_F32     => Act_V,
                     X_Q8      => WQ8,
                     X_Q8K     => WQ8K,
                     Y_Stride  => C.Dim,
                     Y         => Out_V);
               end if;

               --  5. Scatter expert outputs into unique per-(token, slot) rows (lock-free!)
               for M_I in 0 .. Cnt - 1 loop
                  declare
                     Src_O : constant Natural := M_I * C.Dim;
                     Dst_O : constant Natural := C.Exp_Slots (E_Id, M_I) * C.Dim;
                  begin
                     for D in 0 .. C.Dim - 1 loop
                        C.Slot_Out (Dst_O + D) := Out_V (Src_O + D);
                     end loop;
                  end;
               end loop;
            end;
            Idx := Idx + Eff_Threads;
         end loop;
      end;
   end Batch_MoE_Slice;

   type Tau_Array is array (0 .. Max_Batch - 1) of Float;

   procedure Run_Layer_Batch
     (Data      : Byte_Array;
      Model     : Compiled_Model;
      Sess      : in out Runtime_Session;
      Il        : Natural;
      Ip        : Natural;
      Start_Pos : Natural;
      B_Count   : QK.Batch_Count;
      Taus      : Tau_Array;
      N_Blocks  : in out Natural;
      Has_Loop  : Boolean;
      Loop_Idx  : Natural;
      Bank_Size : Natural)
   is
      BW        : Batch_Workspace renames Sess.Batch.all;
      L         : Layer_Tensors renames Model.Layers (Ip);
      Dim       : constant Positive := Model.Dim;
      Q_Dim     : constant Positive := Model.Q_Dim;
      KV_Dim    : constant Positive := Model.KV_Dim;
      Is_SWA    : constant Boolean  := L.Is_SWA;
      Blk_Stride : constant Positive := (Max_Blocks + 1) * Dim;
      Raw_Stride : constant Positive := Max_Blocks * Dim;
      R_Stride   : constant Positive := Model.N_Heads * Model.Rel_Length;
   begin
      --  Cross-pass loop messages from previous pass bank (if pass > 0).
      if Has_Loop then
         for T in 0 .. B_Count - 1 loop
            declare
               Bank_Slice : Float_Array (0 .. Bank_Size * Dim - 1)
                 with Import, Address => BW.Bank_Norm (T * Blk_Stride)'Address;
            begin
               Mix_States
                 (Data        => Data,
                  States_Norm => Bank_Slice,
                  N_States    => Bank_Size,
                  Query_T     => Model.Loop_Layers (Loop_Idx).Msg_Query,
                  N_Queries   => 4,
                  Dim         => Dim,
                  Out_Buf     => BW.Msgs.all,
                  Out_Off     => T * 4 * Dim);
            end;
         end loop;
      end if;

      --  Save residual input inpSA for all B tokens.
      for I in 0 .. B_Count * Dim - 1 loop
         BW.Inp_SA (I) := BW.Cur (I);
      end loop;

      --  1. Attention inputs via Block Attention Residuals.
      if L.Has_Attn_Res then
         for T in 0 .. B_Count - 1 loop
            declare
               BN_Base : constant Natural := T * Blk_Stride;
               BN_Slice : Float_Array (0 .. (N_Blocks + 1) * Dim - 1)
                 with Import, Address => BW.Blocks_Norm (BN_Base)'Address;
            begin
               RMS_Norm_No_Gamma (BW.Cur.all, T * Dim, BW.Blocks_Norm.all, BN_Base + N_Blocks * Dim, Dim, 1.0e-6);
               if Is_SWA then
                  Mix_States (Data, BN_Slice, N_Blocks + 1, L.Attn_Res_Query, 1, Dim, BW.Inp_Q.all, T * Dim);
                  for I in 0 .. Dim - 1 loop
                     BW.Inp_K (T * Dim + I) := BW.Inp_Q (T * Dim + I);
                     BW.Inp_V (T * Dim + I) := BW.Inp_Q (T * Dim + I);
                  end loop;
               else
                  declare
                     Mix3 : Float_Array (0 .. 3 * Dim - 1);
                  begin
                     Mix_States (Data, BN_Slice, N_Blocks + 1, L.Attn_Res_Query, 3, Dim, Mix3);
                     for I in 0 .. Dim - 1 loop
                        BW.Inp_Q (T * Dim + I) := Mix3 (I);
                        BW.Inp_K (T * Dim + I) := Mix3 (Dim + I);
                        BW.Inp_V (T * Dim + I) := Mix3 (2 * Dim + I);
                     end loop;
                  end;
               end if;
            end;
         end loop;
      else
         for I in 0 .. B_Count * Dim - 1 loop
            BW.Inp_Q (I) := BW.Cur (I);
            BW.Inp_K (I) := BW.Cur (I);
            BW.Inp_V (I) := BW.Cur (I);
         end loop;
      end if;

      --  2. Batched Loop controllers on Q/K/V inputs (pass > 0).
      if Has_Loop then
         Apply_Loop_Control_Batch (Model, Sess, Model.Loop_Layers (Loop_Idx), 0, B_Count, BW.Inp_Q.all, 0);
         Apply_Loop_Control_Batch (Model, Sess, Model.Loop_Layers (Loop_Idx), 1, B_Count, BW.Inp_K.all, Dim);
         Apply_Loop_Control_Batch (Model, Sess, Model.Loop_Layers (Loop_Idx), 2, B_Count, BW.Inp_V.all, 2 * Dim);
      end if;

      --  3. Attention input RMSNorms.
      if Is_SWA and then Has_Loop then
         for T in 0 .. B_Count - 1 loop
            RMS_Norm_Weighted_Slice (Data, L.Attn_Norm, BW.Inp_Q.all, T * Dim, Dim, Model.RMS_Eps);
            RMS_Norm_Weighted_Slice (Data, L.Attn_Norm, BW.Inp_K.all, T * Dim, Dim, Model.RMS_Eps);
            RMS_Norm_Weighted_Slice (Data, L.Attn_Norm, BW.Inp_V.all, T * Dim, Dim, Model.RMS_Eps);
         end loop;
      elsif Is_SWA then
         for T in 0 .. B_Count - 1 loop
            RMS_Norm_Weighted_Slice (Data, L.Attn_Norm, BW.Inp_Q.all, T * Dim, Dim, Model.RMS_Eps);
         end loop;
         for I in 0 .. B_Count * Dim - 1 loop
            BW.Inp_K (I) := BW.Inp_Q (I);
            BW.Inp_V (I) := BW.Inp_Q (I);
         end loop;
      else
         for T in 0 .. B_Count - 1 loop
            RMS_Norm_Weighted_Slice (Data, L.Attn_Q_Inp_Norm, BW.Inp_Q.all, T * Dim, Dim, Model.RMS_Eps);
            RMS_Norm_Weighted_Slice (Data, L.Attn_K_Inp_Norm, BW.Inp_K.all, T * Dim, Dim, Model.RMS_Eps);
            RMS_Norm_Weighted_Slice (Data, L.Attn_V_Inp_Norm, BW.Inp_V.all, T * Dim, Dim, Model.RMS_Eps);
         end loop;
      end if;

      --  4. Batched MatMat projections driven by Inp_Q: Q, R, Sinks, Attn_Gate (share quantization!).
      Quantize_Batch_If_Needed (L.Attn_Q.Quant, BW.Inp_Q.all, Dim, B_Count, BW);
      Run_MatMat (Model, Sess, L.Attn_Q, Q_Dim, Dim, B_Count, BW.Inp_Q, BW.Q, Pre_Quant => True);
      Run_MatMat (Model, Sess, L.Attn_Rel, R_Stride, Dim, B_Count, BW.Inp_Q, BW.R,
                  Pre_Quant => (QK.Activation_Kind_Of (L.Attn_Rel.Quant) = QK.Activation_Kind_Of (L.Attn_Q.Quant)));
      Run_MatMat (Model, Sess, L.Attn_Sink_Proj, Model.N_Heads, Dim, B_Count, BW.Inp_Q, BW.Sinks,
                  Pre_Quant => (QK.Activation_Kind_Of (L.Attn_Sink_Proj.Quant) = QK.Activation_Kind_Of (L.Attn_Q.Quant)));
      Run_MatMat (Model, Sess, L.Attn_Gate, Q_Dim, Dim, B_Count, BW.Inp_Q, BW.Attn_Gate_Buf,
                  Pre_Quant => (QK.Activation_Kind_Of (L.Attn_Gate.Quant) = QK.Activation_Kind_Of (L.Attn_Q.Quant)));

      --  5. Batched K projection + causal ShortConv.
      Quantize_Batch_If_Needed (L.Attn_K.Quant, BW.Inp_K.all, Dim, B_Count, BW);
      Run_MatMat (Model, Sess, L.Attn_K, KV_Dim, Dim, B_Count, BW.Inp_K, BW.K, Pre_Quant => True);
      if not Is_SWA then
         Run_MatMat (Model, Sess, L.Attn_K_Conv_Proj, Model.L_Cache * Model.N_KV_Heads, Dim, B_Count,
                     BW.Inp_K, BW.Dyn_Taps,
                     Pre_Quant => (QK.Activation_Kind_Of (L.Attn_K_Conv_Proj.Quant) = QK.Activation_Kind_Of (L.Attn_K.Quant)));
      end if;
      Apply_ShortConv_Batch (Data, Model, Sess, Il, 0, KV_Dim, L.Attn_K_Conv,
                             Has_Dyn => not Is_SWA, Dyn_Heads => Model.N_KV_Heads,
                             B_Count => B_Count, Vec => BW.K.all, Dyn_Buf => BW.Dyn_Taps.all);

      --  6. Batched V projection + causal ShortConv.
      Quantize_Batch_If_Needed (L.Attn_V.Quant, BW.Inp_V.all, Dim, B_Count, BW);
      Run_MatMat (Model, Sess, L.Attn_V, KV_Dim, Dim, B_Count, BW.Inp_V, BW.V, Pre_Quant => True);
      if not Is_SWA then
         Run_MatMat (Model, Sess, L.Attn_V_Conv_Proj, Model.L_Cache * Model.N_KV_Heads, Dim, B_Count,
                     BW.Inp_V, BW.Dyn_Taps,
                     Pre_Quant => (QK.Activation_Kind_Of (L.Attn_V_Conv_Proj.Quant) = QK.Activation_Kind_Of (L.Attn_V.Quant)));
      end if;
      Apply_ShortConv_Batch (Data, Model, Sess, Il, KV_Dim, KV_Dim, L.Attn_V_Conv,
                             Has_Dyn => not Is_SWA, Dyn_Heads => Model.N_KV_Heads,
                             B_Count => B_Count, Vec => BW.V.all, Dyn_Buf => BW.Dyn_Taps.all);

      --  7. Per-head Clip (Q, K, R), V RMSNorm, Tau scaling, and KV-cache store.
      declare
         Slot_KV : constant Natural := Il * Model.Max_Ctx * KV_Dim;
      begin
         for T in 0 .. B_Count - 1 loop
            Clip_Per_Head_Slice (Data, True,  L.Attn_Q_Clip,   Model.N_Heads,    Model.Head_Size,  Model.QK_Clip,  BW.Q.all, T * Q_Dim);
            Clip_Per_Head_Slice (Data, False, L.Attn_Q_Clip,   Model.N_KV_Heads, Model.Head_Size,  Model.QK_Clip,  BW.K.all, T * KV_Dim);
            for H in 0 .. Model.N_KV_Heads - 1 loop
               RMS_Norm_No_Gamma_InPlace (BW.V.all, T * KV_Dim + H * Model.Head_Size, Model.Head_Size, Model.RMS_Eps);
            end loop;
            Clip_Per_Head_Slice (Data, True,  L.Attn_Rel_Clip, Model.N_Heads,    Model.Rel_Length, Model.Rel_Clip, BW.R.all, T * R_Stride);

            if not Is_SWA then
               declare
                  Tau_T : constant Float := Taus (T);
               begin
                  for I in 0 .. Q_Dim - 1 loop
                     BW.Q (T * Q_Dim + I) := BW.Q (T * Q_Dim + I) * Tau_T;
                  end loop;
                  for I in 0 .. R_Stride - 1 loop
                     BW.R (T * R_Stride + I) := BW.R (T * R_Stride + I) * Tau_T;
                  end loop;
               end;
            end if;

            declare
               KV_Off : constant Natural := Slot_KV + (Start_Pos + T) * KV_Dim;
               Src_O  : constant Natural := T * KV_Dim;
            begin
               for I in 0 .. KV_Dim - 1 loop
                  Sess.K_Cache (KV_Off + I) := QK.F32_To_F16 (BW.K (Src_O + I));
                  Sess.V_Cache (KV_Off + I) := QK.F32_To_F16 (BW.V (Src_O + I));
               end loop;
            end;
         end loop;

         --  8. Parallel batched causal attention across all (Token, Head) pairs.
         declare
            Extent : constant Positive :=
              (if Is_SWA then Model.SWA_Window else Model.Rel_Extent);
            ACtx   : aliased Batch_Attn_Ctx :=
              (Weights_Addr => Model.Weights_Addr,
               Weights_Len  => Model.Weights_Len,
               Rel_Bias_Off => L.Attn_Rel_Bias.Abs_Offset,
               Rel_Length   => Model.Rel_Length,
               Extent       => Extent,
               Is_SWA       => Is_SWA,
               SWA_Window   => Model.SWA_Window,
               Slot_KV_Base => Slot_KV,
               Start_Pos    => Start_Pos,
               B_Count      => B_Count,
               Max_Ctx      => Model.Max_Ctx,
               N_Heads      => Model.N_Heads,
               Q_Dim        => Q_Dim,
               KV_Dim       => KV_Dim,
               KV_Mul       => Model.KV_Mul,
               Head_Size    => Model.Head_Size,
               Inv_Sqrt_H   => 1.0 / M.Sqrt (Float (Model.Head_Size)),
               Q            => BW.Q,
               R            => BW.R,
               Sinks        => BW.Sinks,
               K_Cache      => Sess.K_Cache,
               V_Cache      => Sess.V_Cache,
               Att_Scores   => BW.Att_Scores,
               Out_Buf      => BW.Attn_Out);
         begin
            Dispatch_Parallel (Sess, ACtx'Address, Batch_Attn_Slice'Access);
         end;
      end;

      --  9. Output gate, batched O projection, and post-attention ShortConv.
      for I in 0 .. B_Count * Q_Dim - 1 loop
         BW.Attn_Out (I) := BW.Attn_Out (I) * Sigmoid (BW.Attn_Gate_Buf (I));
      end loop;
      Run_MatMat (Model, Sess, L.Attn_Output, Dim, Q_Dim, B_Count, BW.Attn_Out, BW.Attn_Proj);
      Apply_ShortConv_Batch (Data, Model, Sess, Il, 2 * KV_Dim, Dim, L.Attn_Post_Conv,
                             Has_Dyn => False, Dyn_Heads => 0,
                             B_Count => B_Count, Vec => BW.Attn_Proj.all, Dyn_Buf => BW.Dyn_Taps.all);

      --  10. Block residual boundary vs intra-block residual add.
      if Ip mod Model.Block_Size = 0 then
         for T in 0 .. B_Count - 1 loop
            declare
               R_Base : constant Natural := T * Raw_Stride + N_Blocks * Dim;
               N_Base : constant Natural := T * Blk_Stride + N_Blocks * Dim;
               S_Base : constant Natural := T * Dim;
            begin
               for I in 0 .. Dim - 1 loop
                  BW.Blocks_Raw (R_Base + I) := BW.Inp_SA (S_Base + I);
                  BW.Cur (S_Base + I)        := BW.Attn_Proj (S_Base + I);
               end loop;
               RMS_Norm_No_Gamma (BW.Inp_SA.all, S_Base, BW.Blocks_Norm.all, N_Base, Dim, 1.0e-6);
            end;
         end loop;
         N_Blocks := N_Blocks + 1;
      else
         for I in 0 .. B_Count * Dim - 1 loop
            BW.Cur (I) := BW.Inp_SA (I) + BW.Attn_Proj (I);
         end loop;
      end if;

      --  11. Sparse MoE FFN (batched router + expert-grouped MatMat!).
      for I in 0 .. B_Count * Dim - 1 loop
         BW.FFN_Inp (I) := BW.Cur (I);
      end loop;
      for T in 0 .. B_Count - 1 loop
         declare
            BN_Base  : constant Natural := T * Blk_Stride;
            BN_Slice : Float_Array (0 .. (N_Blocks + 1) * Dim - 1)
              with Import, Address => BW.Blocks_Norm (BN_Base)'Address;
         begin
            RMS_Norm_No_Gamma (BW.Cur.all, T * Dim, BW.Blocks_Norm.all, BN_Base + N_Blocks * Dim, Dim, 1.0e-6);
            Mix_States (Data, BN_Slice, N_Blocks + 1, L.FFN_Res_Query, 1, Dim, BW.Inp_Q.all, T * Dim);
         end;
      end loop;
      if Has_Loop then
         Apply_Loop_Control_Batch (Model, Sess, Model.Loop_Layers (Loop_Idx), 3, B_Count, BW.Inp_Q.all, 3 * Dim);
      end if;
      for T in 0 .. B_Count - 1 loop
         RMS_Norm_Weighted_Slice (Data, L.FFN_Norm, BW.Inp_Q.all, T * Dim, Dim, Model.RMS_Eps);
      end loop;

      Run_MatMat (Model, Sess, L.FFN_Gate_Inp, Model.Expert_Count, Dim, B_Count, BW.Inp_Q, BW.Router_Logits);

      declare
         N_Exp      : constant Positive := Model.Expert_Count;
         N_Used     : constant Positive := Model.Expert_Used;
         MoE_Col    : constant Positive := Natural'Max (Dim, Model.Expert_FFN);
         GU_Row     : constant QK.Row_Stride_Bytes := QK.Row_Byte_Stride (L.FFN_Gate_Up_Exps.Quant, Dim);
         DN_Row     : constant QK.Row_Stride_Bytes := QK.Row_Byte_Stride (L.FFN_Down_Exps.Quant, Model.Expert_FFN);
         Top_W      : array (0 .. Max_Batch - 1, 0 .. Max_Experts_Top - 1) of Float := [others => [others => 0.0]];
         Exp_Bias   : array (0 .. Max_Experts_Total - 1) of Float := [others => 0.0];
         MCtx       : aliased Batch_MoE_Ctx :=
           (Weights_Addr  => Model.Weights_Addr,
            Weights_Len   => Model.Weights_Len,
            Gate_Up_Off   => L.FFN_Gate_Up_Exps.Abs_Offset,
            Gate_Up_Quant => L.FFN_Gate_Up_Exps.Quant,
            Gate_Up_Row   => GU_Row,
            Gate_Up_Exp   => Byte_Offset (2 * Model.Expert_FFN) * GU_Row,
            Down_Off      => L.FFN_Down_Exps.Abs_Offset,
            Down_Quant    => L.FFN_Down_Exps.Quant,
            Down_Row      => DN_Row,
            Down_Exp      => Byte_Offset (Dim) * DN_Row,
            Dim           => Dim,
            Expert_FFN    => Model.Expert_FFN,
            Situ_Beta     => Model.Situ_Beta,
            Situ_LB       => Model.Situ_Linear_Beta,
            B_Max         => BW.B_Cap,
            Q8_Per_Tok    => Natural'Max (1, MoE_Col / 32),
            Q8K_Per_Tok   => Natural'Max (1, MoE_Col / 256),
            N_Active      => 0,
            Active_Ids    => [others => 0],
            Exp_Counts    => [others => 0],
            Exp_Toks      => [others => [others => 0]],
            Exp_Slots     => [others => [others => 0]],
            Inp_Q         => BW.Inp_Q,
            Slot_Out      => BW.Exp_Slot_Out,
            W_Packed_X    => BW.W_Packed_X,
            W_Gate_Up     => BW.W_Gate_Up,
            W_Act         => BW.W_Act,
            W_Out         => BW.W_Out,
            W_Q8          => BW.W_Q8,
            W_Q8K         => BW.W_Q8K);
      begin
         if L.Has_Exp_Probs_B then
            for E in 0 .. N_Exp - 1 loop
               Exp_Bias (E) := Read_F32_LE (Data, L.Exp_Probs_B.Abs_Offset + Byte_Offset (E) * 4);
            end loop;
         end if;

         --  Route all B tokens & group assignments by expert ID.
         for T in 0 .. B_Count - 1 loop
            declare
               Probs : array (0 .. Max_Experts_Total - 1) of Float;
               Sel   : array (0 .. Max_Experts_Total - 1) of Float;
               Used  : array (0 .. Max_Experts_Total - 1) of Boolean := [others => False];
               R_Off : constant Natural := T * N_Exp;
               W_Sum : Float := 1.0e-20;
            begin
               for E in 0 .. N_Exp - 1 loop
                  declare
                     P : constant Float := Sigmoid (BW.Router_Logits (R_Off + E));
                  begin
                     Probs (E) := P;
                     Sel (E)   := P + Exp_Bias (E);
                  end;
               end loop;

               for K in 0 .. N_Used - 1 loop
                  declare
                     Best_E : Natural := 0;
                     Best_S : Float   := -1.0e30;
                     C_Pos  : Natural;
                  begin
                     for E in 0 .. N_Exp - 1 loop
                        if not Used (E) and then Sel (E) > Best_S then
                           Best_S := Sel (E);
                           Best_E := E;
                        end if;
                     end loop;
                     Used (Best_E) := True;
                     Top_W (T, K)  := Probs (Best_E);
                     W_Sum         := W_Sum + Probs (Best_E);
                     C_Pos         := MCtx.Exp_Counts (Best_E);
                     if C_Pos = 0 then
                        MCtx.Active_Ids (MCtx.N_Active) := Best_E;
                        MCtx.N_Active := MCtx.N_Active + 1;
                     end if;
                     MCtx.Exp_Toks (Best_E, C_Pos)  := T;
                     MCtx.Exp_Slots (Best_E, C_Pos) := T * N_Used + K;
                     MCtx.Exp_Counts (Best_E)       := C_Pos + 1;
                  end;
               end loop;

               declare
                  Scale_W : constant Float := Model.Expert_W_Scale / W_Sum;
               begin
                  for K in 0 .. N_Used - 1 loop
                     Top_W (T, K) := Top_W (T, K) * Scale_W;
                  end loop;
               end;
            end;
         end loop;

         --  Insertion-sort active experts by token count descending for balanced threads.
         for I in 1 .. MCtx.N_Active - 1 loop
            declare
               Key_E : constant Natural := MCtx.Active_Ids (I);
               Key_C : constant Natural := MCtx.Exp_Counts (Key_E);
               J     : Integer := I - 1;
            begin
               while J >= 0 and then MCtx.Exp_Counts (MCtx.Active_Ids (J)) < Key_C loop
                  MCtx.Active_Ids (J + 1) := MCtx.Active_Ids (J);
                  J := J - 1;
               end loop;
               MCtx.Active_Ids (J + 1) := Key_E;
            end;
         end loop;

         Dispatch_Parallel (Sess, MCtx'Address, Batch_MoE_Slice'Access);

         --  Weighted sum of top-K expert outputs for every token in the batch.
         for T in 0 .. B_Count - 1 loop
            declare
               Dst_O : constant Natural := T * Dim;
               W0    : constant Float   := Top_W (T, 0);
               S0_O  : constant Natural := (T * N_Used) * Dim;
            begin
               for I in 0 .. Dim - 1 loop
                  BW.Attn_Proj (Dst_O + I) := W0 * BW.Exp_Slot_Out (S0_O + I);
               end loop;
               for K in 1 .. N_Used - 1 loop
                  declare
                     WK   : constant Float   := Top_W (T, K);
                     SK_O : constant Natural := (T * N_Used + K) * Dim;
                  begin
                     for I in 0 .. Dim - 1 loop
                        BW.Attn_Proj (Dst_O + I) :=
                          BW.Attn_Proj (Dst_O + I) + WK * BW.Exp_Slot_Out (SK_O + I);
                     end loop;
                  end;
               end loop;
            end;
         end loop;
      end;

      --  FFN post-conv + residual add.
      Apply_ShortConv_Batch (Data, Model, Sess, Il, 2 * KV_Dim + Dim, Dim, L.FFN_Post_Conv,
                             Has_Dyn => False, Dyn_Heads => 0,
                             B_Count => B_Count, Vec => BW.Attn_Proj.all, Dyn_Buf => BW.Dyn_Taps.all);
      for I in 0 .. B_Count * Dim - 1 loop
         BW.Cur (I) := BW.FFN_Inp (I) + BW.Attn_Proj (I);
      end loop;
   end Run_Layer_Batch;

   procedure Forward_Tokens
     (Model               : Compiled_Model;
      Sess                : in out Runtime_Session;
      Tokens              : Token_Id_Array;
      Start_Pos           : Natural;
      Compute_Last_Logits : Boolean := True)
   is
      N_Toks : constant Natural := Tokens'Length;
   begin
      if not Model.Ready or else not Sess.Active or else N_Toks = 0 then
         return;
      end if;
      if N_Toks = 1 then
         Forward_Token (Model, Sess, Tokens (Tokens'First), Start_Pos, Compute_Last_Logits);
         return;
      end if;

      Ensure_Batch_Workspace (Model, Sess);

      declare
         Data       : Byte_Array (0 .. Model.Weights_Len - 1)
           with Import, Address => Model.Weights_Addr;
         BW         : Batch_Workspace renames Sess.Batch.all;
         Dim        : constant Positive := Model.Dim;
         Blk_Stride : constant Positive := (Max_Blocks + 1) * Dim;
         Emb_Stride : constant QK.Row_Stride_Bytes := QK.Row_Byte_Stride (Model.Token_Embd.Quant, Dim);
         Off        : Natural := 0;
      begin
         while Off < N_Toks loop
            declare
               Chunk_N   : constant QK.Batch_Count :=
                 QK.Batch_Count (Natural'Min (Max_Batch, N_Toks - Off));
               Chunk_Pos : constant Natural := Start_Pos + Off;
               Is_Last   : constant Boolean := (Off + Chunk_N = N_Toks);
               Taus      : Tau_Array := [others => 1.0];
               N_Blocks  : Natural := 0;
            begin
               if Chunk_Pos + Chunk_N > Model.Max_Ctx then
                  return;
               end if;
               if Chunk_Pos + Chunk_N > Sess.High_Water_Pos then
                  Sess.High_Water_Pos := Chunk_Pos + Chunk_N;
               end if;

               --  1. Embedding lookup + token_embd_norm + per-position Tau.
               for T in 0 .. Chunk_N - 1 loop
                  declare
                     Tok   : constant Natural := Tokens (Tokens'First + Off + T);
                     Ratio : constant Float :=
                       Float (Chunk_Pos + T + 1) / Float (Model.Log_Scale_Floor);
                  begin
                     Taus (T) :=
                       1.0 + Model.Log_Scale_Alpha * M.Ln (if Ratio > 1.0 then Ratio else 1.0);
                     QK.Read_Row
                       (Data,
                        Model.Token_Embd.Abs_Offset + Byte_Offset (Tok) * Emb_Stride,
                        Model.Token_Embd.Quant,
                        Dim,
                        BW.Cur.all,
                        Out_Off => T * Dim);
                     RMS_Norm_Weighted_Slice (Data, Model.Token_Embd_Norm, BW.Cur.all, T * Dim, Dim, Model.RMS_Eps);
                  end;
               end loop;

               --  2. Prelude / Looped Core / Postlude layers.
               if Model.Loop_Count >= 2 then
                  declare
                     L_Start : constant Natural := Model.Loop_Start;
                     L_End   : constant Natural := Model.Loop_End;
                     Pre_Blk : Natural;
                     Bank_Sz : Natural := 0;
                  begin
                     for Il in 0 .. L_Start - 1 loop
                        Run_Layer_Batch (Data, Model, Sess, Il, Il, Chunk_Pos, Chunk_N, Taus, N_Blocks, False, 0, 0);
                     end loop;

                     for I in 0 .. Chunk_N * Dim - 1 loop
                        BW.Prelude_Cur (I) := BW.Cur (I);
                     end loop;
                     Pre_Blk := N_Blocks;

                     for Pass in 0 .. Model.Loop_Count - 1 loop
                        if Pass > 0 then
                           Bank_Sz := (N_Blocks - (Pre_Blk + 1)) + 1;
                           for T in 0 .. Chunk_N - 1 loop
                              declare
                                 Dst_Slot : Natural := 0;
                                 BN_Base  : constant Natural := T * Blk_Stride;
                              begin
                                 for B in Pre_Blk + 1 .. N_Blocks - 1 loop
                                    for I in 0 .. Dim - 1 loop
                                       BW.Bank_Norm (BN_Base + Dst_Slot * Dim + I) :=
                                         BW.Blocks_Norm (BN_Base + B * Dim + I);
                                    end loop;
                                    Dst_Slot := Dst_Slot + 1;
                                 end loop;
                                 RMS_Norm_No_Gamma
                                   (BW.Cur.all, T * Dim, BW.Bank_Norm.all,
                                    BN_Base + Dst_Slot * Dim, Dim, 1.0e-6);
                              end;
                           end loop;

                           for I in 0 .. Chunk_N * Dim - 1 loop
                              BW.Cur (I) := BW.Prelude_Cur (I);
                           end loop;
                           N_Blocks := Pre_Blk;
                        end if;

                        for Ip in L_Start .. L_End - 1 loop
                           declare
                              Il : constant Natural :=
                                (if Pass = 0 then Ip
                                 else Model.N_Phys + (Pass - 1) * (L_End - L_Start) + (Ip - L_Start));
                           begin
                              Run_Layer_Batch
                                (Data, Model, Sess, Il, Ip, Chunk_Pos, Chunk_N, Taus, N_Blocks,
                                 Has_Loop  => (Pass > 0),
                                 Loop_Idx  => Ip - L_Start,
                                 Bank_Size => Bank_Sz);
                           end;
                        end loop;
                     end loop;

                     for Il in L_End .. Model.N_Phys - 1 loop
                        Run_Layer_Batch (Data, Model, Sess, Il, Il, Chunk_Pos, Chunk_N, Taus, N_Blocks, False, 0, 0);
                     end loop;
                  end;
               else
                  for Il in 0 .. Model.N_Phys - 1 loop
                     Run_Layer_Batch (Data, Model, Sess, Il, Il, Chunk_Pos, Chunk_N, Taus, N_Blocks, False, 0, 0);
                  end loop;
               end if;

               --  3. Final output mix & logits ONLY for the very last token of the prompt.
               if Is_Last then
                  declare
                     Last_T   : constant Natural := Chunk_N - 1;
                     BN_Base  : constant Natural := Last_T * Blk_Stride;
                     BN_Slice : Float_Array (0 .. (N_Blocks + 1) * Dim - 1)
                       with Import, Address => BW.Blocks_Norm (BN_Base)'Address;
                  begin
                     RMS_Norm_No_Gamma
                       (BW.Cur.all, Last_T * Dim, BW.Blocks_Norm.all,
                        BN_Base + N_Blocks * Dim, Dim, 1.0e-6);
                     Mix_States (Data, BN_Slice, N_Blocks + 1, Model.Output_Res_Query, 1, Dim, Sess.Inp_Q.all);
                     RMS_Norm_Weighted_InPlace (Data, Model.Output_Norm, Sess.Inp_Q.all, Dim, Model.RMS_Eps);

                     if Compute_Last_Logits then
                        Run_MatVec (Model, Sess, Model.Output_Proj, Model.Vocab_Unpadded, Dim,
                                    Sess.Inp_Q, Sess.Logits);
                        if Model.Final_Logit_Cap > 0.0 then
                           declare
                              Cap     : constant Float := Model.Final_Logit_Cap;
                              Inv_Cap : constant Float := 1.0 / Cap;
                           begin
                              for V in 0 .. Model.Vocab_Unpadded - 1 loop
                                 Sess.Logits (V) := Cap * Fast_Tanh (Sess.Logits (V) * Inv_Cap);
                              end loop;
                           end;
                        end if;
                     end if;
                  end;
               end if;

               Off := Off + Chunk_N;
            end;
         end loop;
      end;
   end Forward_Tokens;

   function Argmax_Logit
     (Model : Compiled_Model;
      Sess  : Runtime_Session) return Natural
   is
      Best_Id : Natural := 0;
      Best_V  : Float   := Sess.Logits (0);
   begin
      for I in 1 .. Model.Vocab_Unpadded - 1 loop
         if Sess.Logits (I) > Best_V then
            Best_V  := Sess.Logits (I);
            Best_Id := I;
         end if;
      end loop;
      return Best_Id;
   end Argmax_Logit;

   procedure Score_Token_Choices
     (Model   : Compiled_Model;
      Sess    : in out Runtime_Session;
      Choices : Token_Id_Array;
      Probs   : out Float_Array)
   is
      Data   : Byte_Array (0 .. Model.Weights_Len - 1)
        with Import, Address => Model.Weights_Addr;
      Dim    : constant Positive := Model.Dim;
      Stride : constant QK.Row_Stride_Bytes := QK.Row_Byte_Stride (Model.Output_Proj.Quant, Dim);
      Scores : Float_Array (0 .. Choices'Length - 1);
      Max_S  : Float := -1.0e30;
      Sum_E  : Float := 0.0;
   begin
      Quantize_If_Needed (Model.Output_Proj.Quant, Sess.Inp_Q.all, Dim, Sess);
      for I in 0 .. Choices'Length - 1 loop
         declare
            Tok : constant Natural := Choices (Choices'First + I);
            One : Float_Array (0 .. 0) := [0 => 0.0];
         begin
            QK.Compute_MatVec_Range
              (Data      => Data,
               Base_Off  => Model.Output_Proj.Abs_Offset + Byte_Offset (Tok) * Stride,
               Quant     => Model.Output_Proj.Quant,
               Stride    => Stride,
               Cols      => Dim,
               Row_First => 0,
               Row_Last  => 0,
               X_F32     => Sess.Inp_Q.all,
               X_Q8      => Sess.X_Q8.all,
               X_Q8K     => Sess.X_Q8K.all,
               Y         => One);
            if Model.Final_Logit_Cap > 0.0 then
               Scores (I) := Model.Final_Logit_Cap * Fast_Tanh (One (0) / Model.Final_Logit_Cap);
            else
               Scores (I) := One (0);
            end if;
            if Scores (I) > Max_S then
               Max_S := Scores (I);
            end if;
         end;
      end loop;
      for I in 0 .. Choices'Length - 1 loop
         Scores (I) := M.Fast_Exp (Scores (I) - Max_S);
         Sum_E := Sum_E + Scores (I);
      end loop;
      for I in 0 .. Choices'Length - 1 loop
         Probs (Probs'First + I) := Scores (I) / Sum_E;
      end loop;
   end Score_Token_Choices;

end Models.Inkling2_Core;
