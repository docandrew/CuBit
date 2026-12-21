-------------------------------------------------------------------------------
--  CuBit Models Prototype
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  High-speed multi-threaded pure-Ada Decoder Transformer implementation:
--    * Fused QKV & Gate+Up+SwiGLU parallel dispatches (4 barriers/layer)
--    * Batched prompt prefill (Forward_Tokens, B=16 MatMat GEMM)
--    * FP16 KV-cache with high-water-mark Zeroize_Session
--    * Parallel GQA Causal Self-Attention across heads with vectorized Fast_Exp
-------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Numerics.Elementary_Functions; use Ada.Numerics.Elementary_Functions;
with Ada.Unchecked_Conversion;
with Ada.Unchecked_Deallocation;
with Models.Math;

package body Models.Transformer_Fast is
   package G renames Models.GGUF;
   package M renames Models.Math;
   use type G.GGML_Quant_Type;
   use type QK.Act_Kind;
   use type QK.Float_Array_Access;
   use type QK.U16_Array_Access;

   function U32_To_Float is new Ada.Unchecked_Conversion (Unsigned_32, Float);

   procedure Free_Floats  is new Ada.Unchecked_Deallocation (QK.Float_Array, QK.Float_Array_Access);
   procedure Free_U16s    is new Ada.Unchecked_Deallocation (QK.U16_Array, QK.U16_Array_Access);
   procedure Free_Layers  is new Ada.Unchecked_Deallocation (Layer_Array, Layer_Array_Access);
   procedure Free_Q8_Act  is new Ada.Unchecked_Deallocation (QK.Q8_Act_Array, QK.Q8_Act_Access);
   procedure Free_Q8K_Act is new Ada.Unchecked_Deallocation (QK.Q8K_Act_Array, QK.Q8K_Act_Access);
   procedure Free_Control is new Ada.Unchecked_Deallocation (Worker_Control, Worker_Control_Access);
   procedure Free_Worker  is new Ada.Unchecked_Deallocation (MatVec_Worker, MatVec_Worker_Access);

   function Read_F32_LE (Data : Byte_Array; Off : Byte_Offset) return Float is
     (U32_To_Float
        (Unsigned_32 (Data (Off))
         or Shift_Left (Unsigned_32 (Data (Off + 1)), 8)
         or Shift_Left (Unsigned_32 (Data (Off + 2)), 16)
         or Shift_Left (Unsigned_32 (Data (Off + 3)), 24)))
   with Inline_Always;

   --  Compute aligned [My_First, My_Last] slice for thread Id in 0 .. N_T - 1.
   procedure Partition_Rows
     (Total     : Natural;
      N_T       : Thread_Count;
      Id        : Natural;
      Align     : Positive;
      My_First  : out Natural;
      My_Last   : out Natural;
      Has_Work  : out Boolean)
   with Inline_Always is
      Raw_Chunk : constant Natural := (Total + N_T - 1) / N_T;
      Chunk     : constant Natural := ((Raw_Chunk + Align - 1) / Align) * Align;
   begin
      My_First := Id * Chunk;
      if My_First < Total then
         My_Last  := Natural'Min (Total - 1, My_First + Chunk - 1);
         Has_Work := True;
      else
         My_Last  := 0;
         Has_Work := False;
      end if;
   end Partition_Rows;

   procedure Softmax_Slice
     (V     : in out Float_Array;
      Base  : Natural;
      N     : Positive)
   with Inline is
      Max_V : Float := V (Base);
      Sum   : Float := 0.0;
   begin
      for I in 1 .. N - 1 loop
         if V (Base + I) > Max_V then
            Max_V := V (Base + I);
         end if;
      end loop;
      for I in 0 .. N - 1 loop
         declare
            E : constant Float := M.Fast_Exp (V (Base + I) - Max_V);
         begin
            V (Base + I) := E;
            Sum := Sum + E;
         end;
      end loop;
      if Sum > 0.0 then
         declare
            Inv : constant Float := 1.0 / Sum;
         begin
            for I in 0 .. N - 1 loop
               V (Base + I) := V (Base + I) * Inv;
            end loop;
         end;
      end if;
   end Softmax_Slice;

   --  Execute one worker's slice (Id in 0 .. N_Threads - 1) of any Job_Desc.
   procedure Execute_Job_Slice
     (Job : Job_Desc;
      Id  : Natural;
      N_T : Thread_Count)
   is
      First, Last : Natural;
      Has_Work    : Boolean;
   begin
      case Job.Kind is
         when Job_MatVec =>
            Partition_Rows (Job.Rows, N_T, Id, 4, First, Last, Has_Work);
            if Has_Work then
               QK.Compute_MatVec_Range
                 (Data      => Job.Weights.all,
                  Base_Off  => Job.Tensor.Abs_Offset,
                  Quant     => Job.Tensor.Quant,
                  Stride    => Job.Row_Step,
                  Cols      => Job.Cols,
                  Row_First => First,
                  Row_Last  => Last,
                  X_F32     => Job.X_F32.all,
                  X_Q8      => Job.X_Q8.all,
                  X_Q8K     => Job.X_Q8K.all,
                  Y         => Job.Y_Out.all);
            end if;

         when Job_QKV =>
            --  Slice Q, K, and V proportionally across all workers in 1 barrier
            --  so mixed-quant layers (e.g. Q4_K Q/K + Q6_K V in Qwen2.5) have
            --  zero straggler imbalance.
            Partition_Rows (Job.Rows, N_T, Id, 4, First, Last, Has_Work);
            if Has_Work then
               QK.Compute_MatVec_Range
                 (Data      => Job.Weights.all,
                  Base_Off  => Job.Tensor.Abs_Offset,
                  Quant     => Job.Tensor.Quant,
                  Stride    => Job.Row_Step,
                  Cols      => Job.Cols,
                  Row_First => First,
                  Row_Last  => Last,
                  X_F32     => Job.X_F32.all,
                  X_Q8      => Job.X_Q8.all,
                  X_Q8K     => Job.X_Q8K.all,
                  Y         => Job.Y_Out.all);
            end if;
            Partition_Rows (Job.Rows2, N_T, Id, 4, First, Last, Has_Work);
            if Has_Work then
               QK.Compute_MatVec_Range
                 (Data      => Job.Weights.all,
                  Base_Off  => Job.Tensor2.Abs_Offset,
                  Quant     => Job.Tensor2.Quant,
                  Stride    => Job.Row_Step2,
                  Cols      => Job.Cols,
                  Row_First => First,
                  Row_Last  => Last,
                  X_F32     => Job.X_F32.all,
                  X_Q8      => Job.X_Q8.all,
                  X_Q8K     => Job.X_Q8K.all,
                  Y         => Job.Y_Out2.all);
            end if;
            Partition_Rows (Job.Rows3, N_T, Id, 4, First, Last, Has_Work);
            if Has_Work then
               QK.Compute_MatVec_Range
                 (Data      => Job.Weights.all,
                  Base_Off  => Job.Tensor3.Abs_Offset,
                  Quant     => Job.Tensor3.Quant,
                  Stride    => Job.Row_Step3,
                  Cols      => Job.Cols,
                  Row_First => First,
                  Row_Last  => Last,
                  X_F32     => Job.X_F32.all,
                  X_Q8      => Job.X_Q8.all,
                  X_Q8K     => Job.X_Q8K.all,
                  Y         => Job.Y_Out3.all);
            end if;

         when Job_Gate_Up_SwiGLU =>
            --  Fused Gate + Up + vectorized SiLU(Gate)*Up on each core's L1-hot slice!
            Partition_Rows (Job.Rows, N_T, Id, 4, First, Last, Has_Work);
            if Has_Work then
               QK.Compute_MatVec_Range
                 (Data      => Job.Weights.all,
                  Base_Off  => Job.Tensor.Abs_Offset,
                  Quant     => Job.Tensor.Quant,
                  Stride    => Job.Row_Step,
                  Cols      => Job.Cols,
                  Row_First => First,
                  Row_Last  => Last,
                  X_F32     => Job.X_F32.all,
                  X_Q8      => Job.X_Q8.all,
                  X_Q8K     => Job.X_Q8K.all,
                  Y         => Job.Y_Out.all);
               QK.Compute_MatVec_Range
                 (Data      => Job.Weights.all,
                  Base_Off  => Job.Tensor2.Abs_Offset,
                  Quant     => Job.Tensor2.Quant,
                  Stride    => Job.Row_Step2,
                  Cols      => Job.Cols,
                  Row_First => First,
                  Row_Last  => Last,
                  X_F32     => Job.X_F32.all,
                  X_Q8      => Job.X_Q8.all,
                  X_Q8K     => Job.X_Q8K.all,
                  Y         => Job.Y_Out2.all);
               for H in First .. Last loop
                  declare
                     G_Val : constant Float := Job.Y_Out (H);
                  begin
                     Job.Y_Out (H) := (G_Val / (1.0 + M.Fast_Exp (-G_Val))) * Job.Y_Out2 (H);
                  end;
               end loop;
            end if;

         when Job_Attention =>
            --  Parallel GQA Causal Self-Attention over FP16 KV-cache.
            Partition_Rows (Job.N_Heads, N_T, Id, 1, First, Last, Has_Work);
            if Has_Work then
               declare
                  Pos        : constant Natural := Job.Start_Pos;
                  Head_Size  : constant Positive := Job.Head_Size;
                  KV_Dim     : constant Positive := Job.KV_Dim;
                  KV_Mul     : constant Positive := Job.KV_Mul;
                  Layer_Base : constant Natural := Job.Layer_Base;
                  Inv_Sqrt_H : constant Float := Job.Inv_Sqrt_H;
               begin
                  for H in First .. Last loop
                     declare
                        Q_Off    : constant Natural := H * Head_Size;
                        KV_Off   : constant Natural := (H / KV_Mul) * Head_Size;
                        Att_Base : constant Natural := H * Job.Max_Ctx;
                     begin
                        for T in 0 .. Pos loop
                           declare
                              TK_Base : constant Natural := Layer_Base + T * KV_Dim + KV_Off;
                              Score   : Float := 0.0;
                           begin
                              for D in 0 .. Head_Size - 1 loop
                                 Score := Score
                                   + Job.X_F32 (Q_Off + D)
                                     * QK.F16_To_F32 (Job.K_Cache (TK_Base + D));
                              end loop;
                              Job.Att_Buf (Att_Base + T) := Score * Inv_Sqrt_H;
                           end;
                        end loop;

                        Softmax_Slice (Job.Att_Buf.all, Att_Base, Pos + 1);

                        for D in 0 .. Head_Size - 1 loop
                           Job.Y_Out (Q_Off + D) := 0.0;
                        end loop;
                        for T in 0 .. Pos loop
                           declare
                              TV_Base : constant Natural := Layer_Base + T * KV_Dim + KV_Off;
                              A       : constant Float := Job.Att_Buf (Att_Base + T);
                           begin
                              for D in 0 .. Head_Size - 1 loop
                                 Job.Y_Out (Q_Off + D) := Job.Y_Out (Q_Off + D)
                                   + A * QK.F16_To_F32 (Job.V_Cache (TV_Base + D));
                              end loop;
                           end;
                        end loop;
                     end;
                  end loop;
               end;
            end if;

         when Job_MatMat =>
            Partition_Rows (Job.Rows, N_T, Id, 4, First, Last, Has_Work);
            if Has_Work then
               QK.Compute_MatMat_Range
                 (Data      => Job.Weights.all,
                  Base_Off  => Job.Tensor.Abs_Offset,
                  Quant     => Job.Tensor.Quant,
                  Stride    => Job.Row_Step,
                  Cols      => Job.Cols,
                  Row_First => First,
                  Row_Last  => Last,
                  B_Count   => Job.B_Count,
                  X_F32     => Job.X_F32.all,
                  X_Q8      => Job.X_Q8.all,
                  X_Q8K     => Job.X_Q8K.all,
                  Y_Stride  => Job.Rows,
                  Y         => Job.Y_Out.all);
            end if;

         when Job_QKV_Batch =>
            Partition_Rows (Job.Rows, N_T, Id, 4, First, Last, Has_Work);
            if Has_Work then
               QK.Compute_MatMat_Range
                 (Data      => Job.Weights.all,
                  Base_Off  => Job.Tensor.Abs_Offset,
                  Quant     => Job.Tensor.Quant,
                  Stride    => Job.Row_Step,
                  Cols      => Job.Cols,
                  Row_First => First,
                  Row_Last  => Last,
                  B_Count   => Job.B_Count,
                  X_F32     => Job.X_F32.all,
                  X_Q8      => Job.X_Q8.all,
                  X_Q8K     => Job.X_Q8K.all,
                  Y_Stride  => Job.Rows,
                  Y         => Job.Y_Out.all);
            end if;
            Partition_Rows (Job.Rows2, N_T, Id, 4, First, Last, Has_Work);
            if Has_Work then
               QK.Compute_MatMat_Range
                 (Data      => Job.Weights.all,
                  Base_Off  => Job.Tensor2.Abs_Offset,
                  Quant     => Job.Tensor2.Quant,
                  Stride    => Job.Row_Step2,
                  Cols      => Job.Cols,
                  Row_First => First,
                  Row_Last  => Last,
                  B_Count   => Job.B_Count,
                  X_F32     => Job.X_F32.all,
                  X_Q8      => Job.X_Q8.all,
                  X_Q8K     => Job.X_Q8K.all,
                  Y_Stride  => Job.Rows2,
                  Y         => Job.Y_Out2.all);
            end if;
            Partition_Rows (Job.Rows3, N_T, Id, 4, First, Last, Has_Work);
            if Has_Work then
               QK.Compute_MatMat_Range
                 (Data      => Job.Weights.all,
                  Base_Off  => Job.Tensor3.Abs_Offset,
                  Quant     => Job.Tensor3.Quant,
                  Stride    => Job.Row_Step3,
                  Cols      => Job.Cols,
                  Row_First => First,
                  Row_Last  => Last,
                  B_Count   => Job.B_Count,
                  X_F32     => Job.X_F32.all,
                  X_Q8      => Job.X_Q8.all,
                  X_Q8K     => Job.X_Q8K.all,
                  Y_Stride  => Job.Rows3,
                  Y         => Job.Y_Out3.all);
            end if;

         when Job_Gate_Up_SwiGLU_Batch =>
            Partition_Rows (Job.Rows, N_T, Id, 4, First, Last, Has_Work);
            if Has_Work then
               QK.Compute_MatMat_Range
                 (Data      => Job.Weights.all,
                  Base_Off  => Job.Tensor.Abs_Offset,
                  Quant     => Job.Tensor.Quant,
                  Stride    => Job.Row_Step,
                  Cols      => Job.Cols,
                  Row_First => First,
                  Row_Last  => Last,
                  B_Count   => Job.B_Count,
                  X_F32     => Job.X_F32.all,
                  X_Q8      => Job.X_Q8.all,
                  X_Q8K     => Job.X_Q8K.all,
                  Y_Stride  => Job.Rows,
                  Y         => Job.Y_Out.all);
               QK.Compute_MatMat_Range
                 (Data      => Job.Weights.all,
                  Base_Off  => Job.Tensor2.Abs_Offset,
                  Quant     => Job.Tensor2.Quant,
                  Stride    => Job.Row_Step2,
                  Cols      => Job.Cols,
                  Row_First => First,
                  Row_Last  => Last,
                  B_Count   => Job.B_Count,
                  X_F32     => Job.X_F32.all,
                  X_Q8      => Job.X_Q8.all,
                  X_Q8K     => Job.X_Q8K.all,
                  Y_Stride  => Job.Rows,
                  Y         => Job.Y_Out2.all);
               for T in 0 .. Job.B_Count - 1 loop
                  declare
                     Base : constant Natural := T * Job.Rows;
                  begin
                     for H in First .. Last loop
                        declare
                           G_Val : constant Float := Job.Y_Out (Base + H);
                        begin
                           Job.Y_Out (Base + H) :=
                             (G_Val / (1.0 + M.Fast_Exp (-G_Val))) * Job.Y_Out2 (Base + H);
                        end;
                     end loop;
                  end;
               end loop;
            end if;

         when Job_Attention_Batch =>
            Partition_Rows (Job.N_Heads, N_T, Id, 1, First, Last, Has_Work);
            if Has_Work then
               declare
                  Dim        : constant Positive := Job.Cols;
                  Head_Size  : constant Positive := Job.Head_Size;
                  KV_Dim     : constant Positive := Job.KV_Dim;
                  KV_Mul     : constant Positive := Job.KV_Mul;
                  Layer_Base : constant Natural := Job.Layer_Base;
                  Inv_Sqrt_H : constant Float := Job.Inv_Sqrt_H;
               begin
                  for H in First .. Last loop
                     declare
                        KV_Off   : constant Natural := (H / KV_Mul) * Head_Size;
                        Att_Base : constant Natural := H * Job.Max_Ctx;
                     begin
                        for B in 0 .. Job.B_Count - 1 loop
                           declare
                              Pos   : constant Natural := Job.Start_Pos + B;
                              Q_Off : constant Natural := B * Dim + H * Head_Size;
                           begin
                              for T in 0 .. Pos loop
                                 declare
                                    TK_Base : constant Natural := Layer_Base + T * KV_Dim + KV_Off;
                                    Score   : Float := 0.0;
                                 begin
                                    for D in 0 .. Head_Size - 1 loop
                                       Score := Score
                                         + Job.X_F32 (Q_Off + D)
                                           * QK.F16_To_F32 (Job.K_Cache (TK_Base + D));
                                    end loop;
                                    Job.Att_Buf (Att_Base + T) := Score * Inv_Sqrt_H;
                                 end;
                              end loop;

                              Softmax_Slice (Job.Att_Buf.all, Att_Base, Pos + 1);

                              for D in 0 .. Head_Size - 1 loop
                                 Job.Y_Out (Q_Off + D) := 0.0;
                              end loop;
                              for T in 0 .. Pos loop
                                 declare
                                    TV_Base : constant Natural := Layer_Base + T * KV_Dim + KV_Off;
                                    A       : constant Float := Job.Att_Buf (Att_Base + T);
                                 begin
                                    for D in 0 .. Head_Size - 1 loop
                                       Job.Y_Out (Q_Off + D) := Job.Y_Out (Q_Off + D)
                                         + A * QK.F16_To_F32 (Job.V_Cache (TV_Base + D));
                                    end loop;
                                 end;
                              end loop;
                           end;
                        end loop;
                     end;
                  end loop;
               end;
            end if;
      end case;
   end Execute_Job_Slice;

   --  Persistent Ada worker task synchronized via atomic generation counter.
   task body MatVec_Worker is
      Last_Epoch : Unsigned_32 := 0;
      Cur_Epoch  : Unsigned_32;
   begin
      Main_Loop :
      loop
         loop
            exit Main_Loop when Ctrl.Shutdown;
            Cur_Epoch := Ctrl.Epoch_CL.Val;
            exit when Cur_Epoch /= Last_Epoch;
         end loop;

         Execute_Job_Slice (Ctrl.Job, Id, Ctrl.N_Threads);

         Last_Epoch         := Cur_Epoch;
         Ctrl.Done (Id).Val := Cur_Epoch;
      end loop Main_Loop;
   end MatVec_Worker;

   procedure Dispatch_Job
     (Sess : in out Runtime_Session;
      Job  : Job_Desc)
   is
   begin
      if Sess.N_Threads = 1 then
         Execute_Job_Slice (Job, 0, 1);
      else
         declare
            N_T     : constant Thread_Count := Sess.N_Threads;
            Next_Ep : constant Unsigned_32 := Sess.Ctrl.Epoch_CL.Val + 1;
         begin
            Sess.Ctrl.Job          := Job;
            Sess.Ctrl.Epoch_CL.Val := Next_Ep;

            Execute_Job_Slice (Job, 0, N_T);

            for W in 1 .. N_T - 1 loop
               while Sess.Ctrl.Done (W).Val /= Next_Ep loop
                  null;
               end loop;
            end loop;
         end;
      end if;
   end Dispatch_Job;

   procedure Quantize_For_Kind
     (Sess  : in out Runtime_Session;
      Kind  : QK.Act_Kind;
      X     : Float_Array;
      Cols  : Positive;
      B_Cnt : QK.Batch_Count := 1)
   with Inline is
   begin
      case Kind is
         when QK.Act_F32 =>
            null;
         when QK.Act_Q8_0 =>
            if B_Cnt = 1 then
               QK.Quantize_Vector_Q8_0 (X, Cols, Sess.X_Q8.all);
            else
               QK.Quantize_Batch_Q8_0 (X, Cols, B_Cnt, Sess.X_Q8.all);
            end if;
         when QK.Act_Q8_K =>
            if B_Cnt = 1 then
               QK.Quantize_Vector_Q8_K (X, Cols, Sess.X_Q8K.all);
            else
               QK.Quantize_Batch_Q8_K (X, Cols, B_Cnt, Sess.X_Q8K.all);
            end if;
      end case;
   end Quantize_For_Kind;

   procedure Run_MatVec
     (Model    : Compiled_Model;
      Sess     : in out Runtime_Session;
      Tensor   : G.Tensor_Info;
      X        : Float_Array_Access;
      Y        : Float_Array_Access;
      Rows     : Positive;
      Cols     : Positive;
      Reuse_Q8 : Boolean := False)
   is
      Stride : constant QK.Row_Stride_Bytes := QK.Row_Byte_Stride (Tensor.Quant, Cols);
   begin
      if not Reuse_Q8 then
         Quantize_For_Kind (Sess, QK.Activation_Kind_Of (Tensor.Quant), X.all, Cols);
      end if;

      if Sess.N_Threads = 1 or else Rows < 32 then
         QK.Compute_MatVec_Range
           (Data      => Model.Weights.all,
            Base_Off  => Tensor.Abs_Offset,
            Quant     => Tensor.Quant,
            Stride    => Stride,
            Cols      => Cols,
            Row_First => 0,
            Row_Last  => Rows - 1,
            X_F32     => X.all,
            X_Q8      => Sess.X_Q8.all,
            X_Q8K     => Sess.X_Q8K.all,
            Y         => Y.all);
      else
         Dispatch_Job
           (Sess,
            (Kind     => Job_MatVec,
             Weights  => Model.Weights,
             Tensor   => Tensor,
             Row_Step => Stride,
             Cols     => Cols,
             Rows     => Rows,
             X_F32    => X,
             X_Q8     => Sess.X_Q8,
             X_Q8K    => Sess.X_Q8K,
             Y_Out    => Y,
             others   => <>));
      end if;
   end Run_MatVec;

   procedure Add_Bias_At
     (Vec    : in out Float_Array;
      V_Off  : Natural;
      Data   : Byte_Array;
      Bias_T : G.Tensor_Info;
      Len    : Positive)
   with Inline is
   begin
      if Bias_T.Quant = G.Quant_F32 then
         declare
            Base : constant Byte_Offset := Bias_T.Abs_Offset;
         begin
            for I in 0 .. Len - 1 loop
               Vec (V_Off + I) := Vec (V_Off + I) + Read_F32_LE (Data, Base + Byte_Offset (I) * 4);
            end loop;
         end;
      else
         declare
            B_Tmp : Float_Array (0 .. Len - 1) := [others => 0.0];
         begin
            QK.Read_Row (Data, Bias_T.Abs_Offset, Bias_T.Quant, Len, B_Tmp);
            for I in 0 .. Len - 1 loop
               Vec (V_Off + I) := Vec (V_Off + I) + B_Tmp (I);
            end loop;
         end;
      end if;
   end Add_Bias_At;

   procedure RMS_Norm_At
     (Out_V  : in out Float_Array;
      O_Off  : Natural;
      In_V   : Float_Array;
      I_Off  : Natural;
      Data   : Byte_Array;
      Norm_T : G.Tensor_Info;
      Dim    : Positive;
      Eps    : Float)
   with Inline is
      SS  : Float := 0.0;
      Inv : Float;
   begin
      for I in 0 .. Dim - 1 loop
         SS := SS + In_V (I_Off + I) * In_V (I_Off + I);
      end loop;
      Inv := 1.0 / Sqrt (SS / Float (Dim) + Eps);

      if Norm_T.Quant = G.Quant_F32 then
         declare
            Base : constant Byte_Offset := Norm_T.Abs_Offset;
         begin
            for I in 0 .. Dim - 1 loop
               Out_V (O_Off + I) :=
                 Read_F32_LE (Data, Base + Byte_Offset (I) * 4) * (Inv * In_V (I_Off + I));
            end loop;
         end;
      else
         declare
            W : Float_Array (0 .. Dim - 1) := [others => 0.0];
         begin
            QK.Read_Row (Data, Norm_T.Abs_Offset, Norm_T.Quant, Dim, W);
            for I in 0 .. Dim - 1 loop
               Out_V (O_Off + I) := W (I) * (Inv * In_V (I_Off + I));
            end loop;
         end;
      end if;
   end RMS_Norm_At;

   procedure RMS_Norm_InPlace_At
     (Vec    : in out Float_Array;
      V_Off  : Natural;
      Data   : Byte_Array;
      Norm_T : G.Tensor_Info;
      Dim    : Positive;
      Eps    : Float)
   with Inline is
      SS  : Float := 0.0;
      Inv : Float;
   begin
      for I in 0 .. Dim - 1 loop
         SS := SS + Vec (V_Off + I) * Vec (V_Off + I);
      end loop;
      Inv := 1.0 / Sqrt (SS / Float (Dim) + Eps);

      if Norm_T.Quant = G.Quant_F32 then
         declare
            Base : constant Byte_Offset := Norm_T.Abs_Offset;
         begin
            for I in 0 .. Dim - 1 loop
               Vec (V_Off + I) :=
                 Read_F32_LE (Data, Base + Byte_Offset (I) * 4) * (Inv * Vec (V_Off + I));
            end loop;
         end;
      else
         declare
            W : Float_Array (0 .. Dim - 1) := [others => 0.0];
         begin
            QK.Read_Row (Data, Norm_T.Abs_Offset, Norm_T.Quant, Dim, W);
            for I in 0 .. Dim - 1 loop
               Vec (V_Off + I) := W (I) * (Inv * Vec (V_Off + I));
            end loop;
         end;
      end if;
   end RMS_Norm_InPlace_At;

   function Layer_Tensor_Name (L : Natural; Suffix : String) return String is
      Img : constant String := Natural'Image (L);
   begin
      return "blk." & Img (Img'First + 1 .. Img'Last) & "." & Suffix;
   end Layer_Tensor_Name;

   ---------------------------------------------------------------------------
   --  Compile / Free Model
   ---------------------------------------------------------------------------
   procedure Compile
     (Weights : Byte_Array_Const_Access;
      Parsed  : G.Parsed_GGUF;
      Max_Ctx : Positive := 512;
      Model   : out Compiled_Model;
      Ok      : out Boolean)
   is
      Meta      : G.Model_Meta renames Parsed.Meta;
      Emb_Idx   : constant G.Tensor_Count_Range := G.Find_Tensor (Parsed, "token_embd.weight");
      OutN_Idx  : constant G.Tensor_Count_Range := G.Find_Tensor (Parsed, "output_norm.weight");
      Out_Idx   : constant G.Tensor_Count_Range := G.Find_Tensor (Parsed, "output.weight");
      Eff_Ctx   : Natural;
      KV_Heads  : Natural;
      Head_Sz   : Natural;
      Half_Head : Natural;
   begin
      Model.Ready := False;
      Ok := False;

      if Meta.Dim = 0 or else Meta.N_Layers = 0 or else Meta.N_Heads = 0
        or else Meta.Hidden_Dim = 0
        or else Emb_Idx = 0 or else OutN_Idx = 0
      then
         return;
      end if;

      KV_Heads := (if Meta.N_KV_Heads > 0 then Meta.N_KV_Heads else Meta.N_Heads);
      if Meta.Head_Size > 0 then
         Head_Sz := Meta.Head_Size;
      else
         if Meta.Dim mod Meta.N_Heads /= 0 then
            return;
         end if;
         Head_Sz := Meta.Dim / Meta.N_Heads;
      end if;
      if Head_Sz < 2 or else Head_Sz mod 2 /= 0 or else Meta.N_Heads mod KV_Heads /= 0 then
         return;
      end if;

      Eff_Ctx := (if Meta.Context_Len > 0 then Natural'Min (Max_Ctx, Meta.Context_Len) else Max_Ctx);

      Model.Weights       := Weights;
      Model.Dim           := Meta.Dim;
      Model.Q_Dim         := Meta.N_Heads * Head_Sz;
      Model.N_Layers      := Meta.N_Layers;
      Model.N_Heads       := Meta.N_Heads;
      Model.N_KV_Heads    := KV_Heads;
      Model.Head_Size     := Head_Sz;
      Model.KV_Dim        := KV_Heads * Head_Sz;
      Model.KV_Mul        := Meta.N_Heads / KV_Heads;
      Model.Hidden_Dim    := Meta.Hidden_Dim;
      Model.Vocab_Size    :=
        (if Meta.Vocab_Size > 0 then Meta.Vocab_Size else Parsed.Tensors (Emb_Idx).Dims (2));
      Model.Max_Ctx       := Eff_Ctx;
      Model.RMS_Eps       := U32_To_Float (Meta.RMS_Eps_Bits);
      Model.Rope_Base     := U32_To_Float (Meta.Rope_Freq_Base_Bits);
      Model.Use_Neox_Rope := G.Arch_Equals (Parsed, "qwen2")
                             or else G.Arch_Equals (Parsed, "qwen3")
                             or else G.Arch_Equals (Parsed, "gemma")
                             or else G.Arch_Equals (Parsed, "gemma2")
                             or else G.Arch_Equals (Parsed, "gemma3")
                             or else G.Arch_Equals (Parsed, "phi3");
      Model.BOS_Id        := Meta.BOS_Token_Id;
      Model.EOS_Id        := Meta.EOS_Token_Id;
      Model.Token_Embd    := Parsed.Tensors (Emb_Idx);
      Model.Output_Norm   := Parsed.Tensors (OutN_Idx);
      Model.Output_Proj   := (if Out_Idx /= 0 then Parsed.Tensors (Out_Idx)
                              else Parsed.Tensors (Emb_Idx));

      Model.Layers := new Layer_Array (0 .. Model.N_Layers - 1);
      for L in 0 .. Model.N_Layers - 1 loop
         declare
            AN : constant G.Tensor_Count_Range := G.Find_Tensor (Parsed, Layer_Tensor_Name (L, "attn_norm.weight"));
            WQ : constant G.Tensor_Count_Range := G.Find_Tensor (Parsed, Layer_Tensor_Name (L, "attn_q.weight"));
            WK : constant G.Tensor_Count_Range := G.Find_Tensor (Parsed, Layer_Tensor_Name (L, "attn_k.weight"));
            WV : constant G.Tensor_Count_Range := G.Find_Tensor (Parsed, Layer_Tensor_Name (L, "attn_v.weight"));
            BQ : constant G.Tensor_Count_Range := G.Find_Tensor (Parsed, Layer_Tensor_Name (L, "attn_q.bias"));
            BK : constant G.Tensor_Count_Range := G.Find_Tensor (Parsed, Layer_Tensor_Name (L, "attn_k.bias"));
            BV : constant G.Tensor_Count_Range := G.Find_Tensor (Parsed, Layer_Tensor_Name (L, "attn_v.bias"));
            QN : constant G.Tensor_Count_Range := G.Find_Tensor (Parsed, Layer_Tensor_Name (L, "attn_q_norm.weight"));
            KN : constant G.Tensor_Count_Range := G.Find_Tensor (Parsed, Layer_Tensor_Name (L, "attn_k_norm.weight"));
            WO : constant G.Tensor_Count_Range := G.Find_Tensor (Parsed, Layer_Tensor_Name (L, "attn_output.weight"));
            FN : constant G.Tensor_Count_Range := G.Find_Tensor (Parsed, Layer_Tensor_Name (L, "ffn_norm.weight"));
            WG : constant G.Tensor_Count_Range := G.Find_Tensor (Parsed, Layer_Tensor_Name (L, "ffn_gate.weight"));
            WU : constant G.Tensor_Count_Range := G.Find_Tensor (Parsed, Layer_Tensor_Name (L, "ffn_up.weight"));
            WD : constant G.Tensor_Count_Range := G.Find_Tensor (Parsed, Layer_Tensor_Name (L, "ffn_down.weight"));
         begin
            if AN = 0 or else WQ = 0 or else WK = 0 or else WV = 0
              or else WO = 0 or else FN = 0 or else WG = 0 or else WU = 0 or else WD = 0
            then
               Free_Model (Model);
               return;
            end if;
            Model.Layers (L) :=
              (Attn_Norm   => Parsed.Tensors (AN),
               Attn_Q      => Parsed.Tensors (WQ),
               Attn_K      => Parsed.Tensors (WK),
               Attn_V      => Parsed.Tensors (WV),
               Has_Q_Bias  => BQ /= 0,
               Has_K_Bias  => BK /= 0,
               Has_V_Bias  => BV /= 0,
               Attn_Q_Bias => (if BQ /= 0 then Parsed.Tensors (BQ) else (others => <>)),
               Attn_K_Bias => (if BK /= 0 then Parsed.Tensors (BK) else (others => <>)),
               Attn_V_Bias => (if BV /= 0 then Parsed.Tensors (BV) else (others => <>)),
               Has_Q_Norm  => QN /= 0,
               Has_K_Norm  => KN /= 0,
               Attn_Q_Norm => (if QN /= 0 then Parsed.Tensors (QN) else (others => <>)),
               Attn_K_Norm => (if KN /= 0 then Parsed.Tensors (KN) else (others => <>)),
               Attn_Output => Parsed.Tensors (WO),
               FFN_Norm    => Parsed.Tensors (FN),
               FFN_Gate    => Parsed.Tensors (WG),
               FFN_Up      => Parsed.Tensors (WU),
               FFN_Down    => Parsed.Tensors (WD));
         end;
      end loop;

      Half_Head := Model.Head_Size / 2;
      Model.Rope_Cos := new Float_Array (0 .. Eff_Ctx * Half_Head - 1);
      Model.Rope_Sin := new Float_Array (0 .. Eff_Ctx * Half_Head - 1);
      for Pair in 0 .. Half_Head - 1 loop
         declare
            Freq : constant Float :=
              1.0 / (Model.Rope_Base ** (Float (Pair * 2) / Float (Model.Head_Size)));
         begin
            for Pos in 0 .. Eff_Ctx - 1 loop
               declare
                  Angle : constant Float := Float (Pos) * Freq;
                  Idx   : constant Natural := Pos * Half_Head + Pair;
               begin
                  Model.Rope_Cos (Idx) := Cos (Angle);
                  Model.Rope_Sin (Idx) := Sin (Angle);
               end;
            end loop;
         end;
      end loop;

      Model.Ready := True;
      Ok := True;
   end Compile;

   procedure Free_Model (Model : in out Compiled_Model) is
   begin
      if Model.Layers /= null then Free_Layers (Model.Layers); end if;
      if Model.Rope_Cos /= null then Free_Floats (Model.Rope_Cos); end if;
      if Model.Rope_Sin /= null then Free_Floats (Model.Rope_Sin); end if;
      Model.Ready := False;
   end Free_Model;

   ---------------------------------------------------------------------------
   --  Session Lifecycle & Complete Zeroization (High-Water-Mark + Q8 Scrub)
   ---------------------------------------------------------------------------
   procedure Create_Session
     (Model     : Compiled_Model;
      N_Threads : Thread_Count := 1;
      Sess      : in out Runtime_Session)
   is
      KV_Total : constant Natural := Model.N_Layers * Model.Max_Ctx * Model.KV_Dim;
      XB_Dim   : constant Natural := Natural'Max (Model.Dim, Model.Q_Dim);
      Max_Cols : constant Natural := Natural'Max (XB_Dim, Model.Hidden_Dim);
      B_Max    : constant Natural := QK.Max_MatMat_Batch;
   begin
      Destroy_Session (Sess);
      Sess.Active         := True;
      Sess.N_Threads      := N_Threads;
      Sess.Dim            := Model.Dim;
      Sess.KV_Dim         := Model.KV_Dim;
      Sess.N_Layers       := Model.N_Layers;
      Sess.N_Heads        := Model.N_Heads;
      Sess.Max_Ctx        := Model.Max_Ctx;
      Sess.Vocab          := Model.Vocab_Size;
      Sess.High_Water_Pos := Model.Max_Ctx;
      Sess.X              := new Float_Array (0 .. Model.Dim - 1);
      Sess.XB             := new Float_Array (0 .. XB_Dim - 1);
      Sess.XB2            := new Float_Array (0 .. Model.Dim - 1);
      Sess.Q              := new Float_Array (0 .. Model.Q_Dim - 1);
      Sess.K              := new Float_Array (0 .. Model.KV_Dim - 1);
      Sess.V              := new Float_Array (0 .. Model.KV_Dim - 1);
      Sess.HB             := new Float_Array (0 .. Model.Hidden_Dim - 1);
      Sess.HB2            := new Float_Array (0 .. Model.Hidden_Dim - 1);
      Sess.Att            := new Float_Array (0 .. Model.N_Heads * Model.Max_Ctx - 1);
      Sess.Logits         := new Float_Array (0 .. Model.Vocab_Size - 1);
      Sess.K_Cache        := new U16_Array (0 .. KV_Total - 1);
      Sess.V_Cache        := new U16_Array (0 .. KV_Total - 1);
      Sess.X_Q8           := new QK.Q8_Act_Array (0 .. B_Max * ((Max_Cols / 32) + 4) - 1);
      Sess.X_Q8K          := new QK.Q8K_Act_Array (0 .. B_Max * ((Max_Cols / 256) + 2) - 1);
      Sess.BX             := new Float_Array (0 .. B_Max * Model.Dim - 1);
      Sess.BXB            := new Float_Array (0 .. B_Max * XB_Dim - 1);
      Sess.BXB2           := new Float_Array (0 .. B_Max * Model.Dim - 1);
      Sess.BQ             := new Float_Array (0 .. B_Max * Model.Q_Dim - 1);
      Sess.BK             := new Float_Array (0 .. B_Max * Model.KV_Dim - 1);
      Sess.BV             := new Float_Array (0 .. B_Max * Model.KV_Dim - 1);
      Sess.BHB            := new Float_Array (0 .. B_Max * Model.Hidden_Dim - 1);
      Sess.BHB2           := new Float_Array (0 .. B_Max * Model.Hidden_Dim - 1);
      Zeroize_Session (Sess);

      if N_Threads > 1 then
         Sess.Ctrl := new Worker_Control;
         Sess.Ctrl.N_Threads := N_Threads;
         for W in 1 .. N_Threads - 1 loop
            Sess.Workers (W) := new MatVec_Worker (W, Sess.Ctrl);
         end loop;
      end if;
   end Create_Session;

   procedure Zeroize_Session (Sess : in out Runtime_Session) is
      Scrub_Pos : constant Natural := Natural'Min (Sess.High_Water_Pos, Sess.Max_Ctx);

      procedure Zero_Floats (A : Float_Array_Access) is
      begin
         if A /= null then
            for I in A'Range loop
               A (I) := 0.0;
            end loop;
         end if;
      end Zero_Floats;
   begin
      if not Sess.Active then return; end if;
      Zero_Floats (Sess.X);
      Zero_Floats (Sess.XB);
      Zero_Floats (Sess.XB2);
      Zero_Floats (Sess.Q);
      Zero_Floats (Sess.K);
      Zero_Floats (Sess.V);
      Zero_Floats (Sess.HB);
      Zero_Floats (Sess.HB2);
      Zero_Floats (Sess.Att);
      Zero_Floats (Sess.Logits);
      Zero_Floats (Sess.BX);
      Zero_Floats (Sess.BXB);
      Zero_Floats (Sess.BXB2);
      Zero_Floats (Sess.BQ);
      Zero_Floats (Sess.BK);
      Zero_Floats (Sess.BV);
      Zero_Floats (Sess.BHB);
      Zero_Floats (Sess.BHB2);

      if QK."/=" (Sess.X_Q8, null) then
         for I in Sess.X_Q8'Range loop
            Sess.X_Q8 (I).Scale := 0.0;
            Sess.X_Q8 (I).BSum  := 0;
            for J in Sess.X_Q8 (I).Q16'Range loop
               Sess.X_Q8 (I).Q16 (J) := 0;
            end loop;
         end loop;
      end if;
      if QK."/=" (Sess.X_Q8K, null) then
         for I in Sess.X_Q8K'Range loop
            Sess.X_Q8K (I).Scale := 0.0;
            for J in Sess.X_Q8K (I).Q16'Range loop
               Sess.X_Q8K (I).Q16 (J) := 0;
            end loop;
            for J in Sess.X_Q8K (I).BSum16'Range loop
               Sess.X_Q8K (I).BSum16 (J) := 0;
            end loop;
            for J in Sess.X_Q8K (I).BSum32'Range loop
               Sess.X_Q8K (I).BSum32 (J) := 0;
            end loop;
         end loop;
      end if;

      if Scrub_Pos > 0 then
         declare
            Span : constant Natural := Scrub_Pos * Sess.KV_Dim;
         begin
            for L in 0 .. Sess.N_Layers - 1 loop
               declare
                  Base : constant Natural := L * Sess.Max_Ctx * Sess.KV_Dim;
               begin
                  for I in Base .. Base + Span - 1 loop
                     Sess.K_Cache (I) := 0;
                     Sess.V_Cache (I) := 0;
                  end loop;
               end;
            end loop;
         end;
      end if;
      Sess.High_Water_Pos := 0;
   end Zeroize_Session;

   procedure Destroy_Session (Sess : in out Runtime_Session) is
   begin
      if not Sess.Active then return; end if;
      if Sess.Ctrl /= null then
         Sess.Ctrl.Shutdown := True;
         for W in 1 .. Sess.N_Threads - 1 loop
            if Sess.Workers (W) /= null then
               while not Sess.Workers (W)'Terminated loop
                  delay 0.0005;
               end loop;
               Free_Worker (Sess.Workers (W));
            end if;
         end loop;
         Free_Control (Sess.Ctrl);
      end if;
      Free_Floats (Sess.X);
      Free_Floats (Sess.XB);
      Free_Floats (Sess.XB2);
      Free_Floats (Sess.Q);
      Free_Floats (Sess.K);
      Free_Floats (Sess.V);
      Free_Floats (Sess.HB);
      Free_Floats (Sess.HB2);
      Free_Floats (Sess.Att);
      Free_Floats (Sess.Logits);
      Free_U16s   (Sess.K_Cache);
      Free_U16s   (Sess.V_Cache);
      Free_Q8_Act (Sess.X_Q8);
      Free_Q8K_Act (Sess.X_Q8K);
      Free_Floats (Sess.BX);
      Free_Floats (Sess.BXB);
      Free_Floats (Sess.BXB2);
      Free_Floats (Sess.BQ);
      Free_Floats (Sess.BK);
      Free_Floats (Sess.BV);
      Free_Floats (Sess.BHB);
      Free_Floats (Sess.BHB2);
      Sess.Active := False;
   end Destroy_Session;

   ---------------------------------------------------------------------------
   --  RoPE Rotation Helper
   ---------------------------------------------------------------------------
   procedure Apply_RoPE_Heads_At
     (Vec           : in out Float_Array;
      V_Off         : Natural;
      N_Heads       : Positive;
      Head_Size     : Positive;
      Half_Head     : Positive;
      Rope_Base     : Natural;
      Rope_Cos      : Float_Array;
      Rope_Sin      : Float_Array;
      Use_Neox_Rope : Boolean)
   with Inline is
   begin
      if Use_Neox_Rope then
         for H in 0 .. N_Heads - 1 loop
            declare
               Base : constant Natural := V_Off + H * Head_Size;
            begin
               for P in 0 .. Half_Head - 1 loop
                  declare
                     Fcr : constant Float := Rope_Cos (Rope_Base + P);
                     Fci : constant Float := Rope_Sin (Rope_Base + P);
                     I0  : constant Natural := Base + P;
                     I1  : constant Natural := Base + Half_Head + P;
                     V0  : constant Float := Vec (I0);
                     V1  : constant Float := Vec (I1);
                  begin
                     Vec (I0) := V0 * Fcr - V1 * Fci;
                     Vec (I1) := V0 * Fci + V1 * Fcr;
                  end;
               end loop;
            end;
         end loop;
      else
         for H in 0 .. N_Heads - 1 loop
            declare
               Base : constant Natural := V_Off + H * Head_Size;
            begin
               for P in 0 .. Half_Head - 1 loop
                  declare
                     Fcr : constant Float := Rope_Cos (Rope_Base + P);
                     Fci : constant Float := Rope_Sin (Rope_Base + P);
                     I0  : constant Natural := Base + P * 2;
                     V0  : constant Float := Vec (I0);
                     V1  : constant Float := Vec (I0 + 1);
                  begin
                     Vec (I0)     := V0 * Fcr - V1 * Fci;
                     Vec (I0 + 1) := V0 * Fci + V1 * Fcr;
                  end;
               end loop;
            end;
         end loop;
      end if;
   end Apply_RoPE_Heads_At;

   ---------------------------------------------------------------------------
   --  Single-Token Decode Forward Pass (Fused QKV + Parallel Attn + Fused FFN)
   ---------------------------------------------------------------------------
   procedure Forward_Token
     (Model          : Compiled_Model;
      Sess           : in out Runtime_Session;
      Token          : Natural;
      Pos            : Natural;
      Compute_Logits : Boolean := True)
   is
      Data       : Byte_Array renames Model.Weights.all;
      Dim        : constant Positive := Model.Dim;
      Q_Dim      : constant Positive := Model.Q_Dim;
      KV_Dim     : constant Positive := Model.KV_Dim;
      Hidden_Dim : constant Positive := Model.Hidden_Dim;
      Head_Size  : constant Positive := Model.Head_Size;
      Half_Head  : constant Positive := Head_Size / 2;
      N_Heads    : constant Positive := Model.N_Heads;
      KV_Mul     : constant Positive := Model.KV_Mul;
      Inv_Sqrt_H : constant Float := 1.0 / Sqrt (Float (Head_Size));
      Rope_Base  : constant Natural := Pos * Half_Head;
      Emb_Stride : constant QK.Row_Stride_Bytes := QK.Row_Byte_Stride (Model.Token_Embd.Quant, Dim);
   begin
      if Pos + 1 > Sess.High_Water_Pos then
         Sess.High_Water_Pos := Pos + 1;
      end if;

      QK.Read_Row (Data, Model.Token_Embd.Abs_Offset + Byte_Offset (Token) * Emb_Stride,
                   Model.Token_Embd.Quant, Dim, Sess.X.all);

      for L in 0 .. Model.N_Layers - 1 loop
         declare
            LT         : Layer_Tensors renames Model.Layers (L);
            Layer_Base : constant Natural := L * Model.Max_Ctx * KV_Dim;
            Pos_KV_Off : constant Natural := Layer_Base + Pos * KV_Dim;
            Q_Kind     : constant QK.Act_Kind := QK.Activation_Kind_Of (LT.Attn_Q.Quant);
            K_Kind     : constant QK.Act_Kind := QK.Activation_Kind_Of (LT.Attn_K.Quant);
            V_Kind     : constant QK.Act_Kind := QK.Activation_Kind_Of (LT.Attn_V.Quant);
            G_Kind     : constant QK.Act_Kind := QK.Activation_Kind_Of (LT.FFN_Gate.Quant);
            U_Kind     : constant QK.Act_Kind := QK.Activation_Kind_Of (LT.FFN_Up.Quant);
         begin
            RMS_Norm_At (Sess.XB.all, 0, Sess.X.all, 0, Data, LT.Attn_Norm, Dim, Model.RMS_Eps);

            --  1. Fused Q + K + V projection (1 barrier instead of 3!).
            Quantize_For_Kind (Sess, Q_Kind, Sess.XB.all, Dim);
            if K_Kind /= Q_Kind then
               Quantize_For_Kind (Sess, K_Kind, Sess.XB.all, Dim);
            end if;
            if V_Kind /= Q_Kind and then V_Kind /= K_Kind then
               Quantize_For_Kind (Sess, V_Kind, Sess.XB.all, Dim);
            end if;

            Dispatch_Job
              (Sess,
               (Kind      => Job_QKV,
                Weights   => Model.Weights,
                Tensor    => LT.Attn_Q,
                Tensor2   => LT.Attn_K,
                Tensor3   => LT.Attn_V,
                Row_Step  => QK.Row_Byte_Stride (LT.Attn_Q.Quant, Dim),
                Row_Step2 => QK.Row_Byte_Stride (LT.Attn_K.Quant, Dim),
                Row_Step3 => QK.Row_Byte_Stride (LT.Attn_V.Quant, Dim),
                Cols      => Dim,
                Rows      => Q_Dim,
                Rows2     => KV_Dim,
                Rows3     => KV_Dim,
                X_F32     => Sess.XB,
                X_Q8      => Sess.X_Q8,
                X_Q8K     => Sess.X_Q8K,
                Y_Out     => Sess.Q,
                Y_Out2    => Sess.K,
                Y_Out3    => Sess.V,
                others    => <>));

            if LT.Has_Q_Bias then Add_Bias_At (Sess.Q.all, 0, Data, LT.Attn_Q_Bias, Q_Dim); end if;
            if LT.Has_K_Bias then Add_Bias_At (Sess.K.all, 0, Data, LT.Attn_K_Bias, KV_Dim); end if;
            if LT.Has_V_Bias then Add_Bias_At (Sess.V.all, 0, Data, LT.Attn_V_Bias, KV_Dim); end if;

            if LT.Has_Q_Norm then
               for H in 0 .. N_Heads - 1 loop
                  RMS_Norm_InPlace_At
                    (Sess.Q.all, H * Head_Size, Data, LT.Attn_Q_Norm, Head_Size, Model.RMS_Eps);
               end loop;
            end if;
            if LT.Has_K_Norm then
               for H in 0 .. Model.N_KV_Heads - 1 loop
                  RMS_Norm_InPlace_At
                    (Sess.K.all, H * Head_Size, Data, LT.Attn_K_Norm, Head_Size, Model.RMS_Eps);
               end loop;
            end if;

            Apply_RoPE_Heads_At
              (Sess.Q.all, 0, N_Heads, Head_Size, Half_Head, Rope_Base,
               Model.Rope_Cos.all, Model.Rope_Sin.all, Model.Use_Neox_Rope);
            Apply_RoPE_Heads_At
              (Sess.K.all, 0, Model.N_KV_Heads, Head_Size, Half_Head, Rope_Base,
               Model.Rope_Cos.all, Model.Rope_Sin.all, Model.Use_Neox_Rope);

            --  Store K & V into FP16 KV-cache.
            for D in 0 .. KV_Dim - 1 loop
               Sess.K_Cache (Pos_KV_Off + D) := QK.F32_To_F16 (Sess.K (D));
               Sess.V_Cache (Pos_KV_Off + D) := QK.F32_To_F16 (Sess.V (D));
            end loop;

            --  2. Parallel GQA Causal Self-Attention (inline for tiny Pos, parallel otherwise).
            declare
               Attn_Job : constant Job_Desc :=
                 (Kind       => Job_Attention,
                  X_F32      => Sess.Q,
                  Y_Out      => Sess.XB,
                  K_Cache    => Sess.K_Cache,
                  V_Cache    => Sess.V_Cache,
                  Att_Buf    => Sess.Att,
                  Layer_Base => Layer_Base,
                  Start_Pos  => Pos,
                  Max_Ctx    => Model.Max_Ctx,
                  N_Heads    => N_Heads,
                  KV_Dim     => KV_Dim,
                  KV_Mul     => KV_Mul,
                  Head_Size  => Head_Size,
                  Inv_Sqrt_H => Inv_Sqrt_H,
                  others     => <>);
            begin
               if Sess.N_Threads > 1 and then Pos >= 32 then
                  Dispatch_Job (Sess, Attn_Job);
               else
                  Execute_Job_Slice (Attn_Job, 0, 1);
               end if;
            end;

            --  3. Attention output projection + residual.
            Run_MatVec (Model, Sess, LT.Attn_Output, Sess.XB, Sess.XB2, Dim, Q_Dim);
            for D in 0 .. Dim - 1 loop
               Sess.X (D) := Sess.X (D) + Sess.XB2 (D);
            end loop;

            --  4. FFN RMSNorm + Fused Gate + Up + parallel vectorized SwiGLU (1 barrier!).
            RMS_Norm_At (Sess.XB.all, 0, Sess.X.all, 0, Data, LT.FFN_Norm, Dim, Model.RMS_Eps);
            Quantize_For_Kind (Sess, G_Kind, Sess.XB.all, Dim);
            if U_Kind /= G_Kind then
               Quantize_For_Kind (Sess, U_Kind, Sess.XB.all, Dim);
            end if;

            Dispatch_Job
              (Sess,
               (Kind      => Job_Gate_Up_SwiGLU,
                Weights   => Model.Weights,
                Tensor    => LT.FFN_Gate,
                Tensor2   => LT.FFN_Up,
                Row_Step  => QK.Row_Byte_Stride (LT.FFN_Gate.Quant, Dim),
                Row_Step2 => QK.Row_Byte_Stride (LT.FFN_Up.Quant, Dim),
                Cols      => Dim,
                Rows      => Hidden_Dim,
                X_F32     => Sess.XB,
                X_Q8      => Sess.X_Q8,
                X_Q8K     => Sess.X_Q8K,
                Y_Out     => Sess.HB,
                Y_Out2    => Sess.HB2,
                others    => <>));

            --  5. FFN Down projection + residual.
            Run_MatVec (Model, Sess, LT.FFN_Down, Sess.HB, Sess.XB2, Dim, Hidden_Dim);
            for D in 0 .. Dim - 1 loop
               Sess.X (D) := Sess.X (D) + Sess.XB2 (D);
            end loop;
         end;
      end loop;

      if Compute_Logits then
         RMS_Norm_At (Sess.XB.all, 0, Sess.X.all, 0, Data, Model.Output_Norm, Dim, Model.RMS_Eps);
         Run_MatVec (Model, Sess, Model.Output_Proj, Sess.XB, Sess.Logits, Model.Vocab_Size, Dim);
      end if;
   end Forward_Token;

   ---------------------------------------------------------------------------
   --  Batched Prompt Prefill (Micro-Batches of up to 16 Tokens via MatMat!)
   ---------------------------------------------------------------------------
   procedure Forward_Tokens
     (Model               : Compiled_Model;
      Sess                : in out Runtime_Session;
      Tokens              : Token_Id_Array;
      Start_Pos           : Natural;
      Compute_Last_Logits : Boolean := True)
   is
      Data       : Byte_Array renames Model.Weights.all;
      Dim        : constant Positive := Model.Dim;
      Q_Dim      : constant Positive := Model.Q_Dim;
      KV_Dim     : constant Positive := Model.KV_Dim;
      Hidden_Dim : constant Positive := Model.Hidden_Dim;
      Head_Size  : constant Positive := Model.Head_Size;
      Half_Head  : constant Positive := Head_Size / 2;
      N_Heads    : constant Positive := Model.N_Heads;
      KV_Mul     : constant Positive := Model.KV_Mul;
      Inv_Sqrt_H : constant Float := 1.0 / Sqrt (Float (Head_Size));
      Emb_Stride : constant QK.Row_Stride_Bytes := QK.Row_Byte_Stride (Model.Token_Embd.Quant, Dim);
      Total      : constant Natural := Tokens'Length;
      Offset     : Natural := 0;
   begin
      if Total = 0 then
         return;
      end if;

      if Total = 1 then
         Forward_Token (Model, Sess, Tokens (Tokens'First), Start_Pos, Compute_Last_Logits);
         return;
      end if;

      while Offset < Total loop
         declare
            B_Cnt  : constant QK.Batch_Count :=
              QK.Batch_Count (Natural'Min (QK.Max_MatMat_Batch, Total - Offset));
            B_Pos  : constant Natural := Start_Pos + Offset;
            Is_End : constant Boolean := (Offset + B_Cnt = Total);
         begin
            if B_Pos + B_Cnt > Sess.High_Water_Pos then
               Sess.High_Water_Pos := B_Pos + B_Cnt;
            end if;

            --  1. Embedding lookups for B_Cnt tokens.
            for T in 0 .. B_Cnt - 1 loop
               QK.Read_Row
                 (Data,
                  Model.Token_Embd.Abs_Offset
                    + Byte_Offset (Tokens (Tokens'First + Offset + T)) * Emb_Stride,
                  Model.Token_Embd.Quant, Dim, Sess.BX.all, T * Dim);
            end loop;

            --  2. Transformer layers (4 barriers per layer for ALL B_Cnt tokens!).
            for L in 0 .. Model.N_Layers - 1 loop
               declare
                  LT         : Layer_Tensors renames Model.Layers (L);
                  Layer_Base : constant Natural := L * Model.Max_Ctx * KV_Dim;
                  Q_Kind     : constant QK.Act_Kind := QK.Activation_Kind_Of (LT.Attn_Q.Quant);
                  K_Kind     : constant QK.Act_Kind := QK.Activation_Kind_Of (LT.Attn_K.Quant);
                  V_Kind     : constant QK.Act_Kind := QK.Activation_Kind_Of (LT.Attn_V.Quant);
                  O_Kind     : constant QK.Act_Kind := QK.Activation_Kind_Of (LT.Attn_Output.Quant);
                  G_Kind     : constant QK.Act_Kind := QK.Activation_Kind_Of (LT.FFN_Gate.Quant);
                  U_Kind     : constant QK.Act_Kind := QK.Activation_Kind_Of (LT.FFN_Up.Quant);
                  D_Kind     : constant QK.Act_Kind := QK.Activation_Kind_Of (LT.FFN_Down.Quant);
               begin
                  for T in 0 .. B_Cnt - 1 loop
                     RMS_Norm_At
                       (Sess.BXB.all, T * Dim, Sess.BX.all, T * Dim,
                        Data, LT.Attn_Norm, Dim, Model.RMS_Eps);
                  end loop;

                  Quantize_For_Kind (Sess, Q_Kind, Sess.BXB.all, Dim, B_Cnt);
                  if K_Kind /= Q_Kind then
                     Quantize_For_Kind (Sess, K_Kind, Sess.BXB.all, Dim, B_Cnt);
                  end if;
                  if V_Kind /= Q_Kind and then V_Kind /= K_Kind then
                     Quantize_For_Kind (Sess, V_Kind, Sess.BXB.all, Dim, B_Cnt);
                  end if;

                  Dispatch_Job
                    (Sess,
                     (Kind      => Job_QKV_Batch,
                      Weights   => Model.Weights,
                      Tensor    => LT.Attn_Q,
                      Tensor2   => LT.Attn_K,
                      Tensor3   => LT.Attn_V,
                      Row_Step  => QK.Row_Byte_Stride (LT.Attn_Q.Quant, Dim),
                      Row_Step2 => QK.Row_Byte_Stride (LT.Attn_K.Quant, Dim),
                      Row_Step3 => QK.Row_Byte_Stride (LT.Attn_V.Quant, Dim),
                      Cols      => Dim,
                      Rows      => Q_Dim,
                      Rows2     => KV_Dim,
                      Rows3     => KV_Dim,
                      B_Count   => B_Cnt,
                      X_F32     => Sess.BXB,
                      X_Q8      => Sess.X_Q8,
                      X_Q8K     => Sess.X_Q8K,
                      Y_Out     => Sess.BQ,
                      Y_Out2    => Sess.BK,
                      Y_Out3    => Sess.BV,
                      others    => <>));

                  --  Biases + optional per-head QK-RMSNorm + RoPE + FP16 KV-cache stores.
                  for T in 0 .. B_Cnt - 1 loop
                     declare
                        Pos        : constant Natural := B_Pos + T;
                        Rope_Base  : constant Natural := Pos * Half_Head;
                        Pos_KV_Off : constant Natural := Layer_Base + Pos * KV_Dim;
                        Q_Base     : constant Natural := T * Q_Dim;
                        K_Base     : constant Natural := T * KV_Dim;
                     begin
                        if LT.Has_Q_Bias then Add_Bias_At (Sess.BQ.all, Q_Base, Data, LT.Attn_Q_Bias, Q_Dim); end if;
                        if LT.Has_K_Bias then Add_Bias_At (Sess.BK.all, K_Base, Data, LT.Attn_K_Bias, KV_Dim); end if;
                        if LT.Has_V_Bias then Add_Bias_At (Sess.BV.all, K_Base, Data, LT.Attn_V_Bias, KV_Dim); end if;

                        if LT.Has_Q_Norm then
                           for H in 0 .. N_Heads - 1 loop
                              RMS_Norm_InPlace_At
                                (Sess.BQ.all, Q_Base + H * Head_Size,
                                 Data, LT.Attn_Q_Norm, Head_Size, Model.RMS_Eps);
                           end loop;
                        end if;
                        if LT.Has_K_Norm then
                           for H in 0 .. Model.N_KV_Heads - 1 loop
                              RMS_Norm_InPlace_At
                                (Sess.BK.all, K_Base + H * Head_Size,
                                 Data, LT.Attn_K_Norm, Head_Size, Model.RMS_Eps);
                           end loop;
                        end if;

                        Apply_RoPE_Heads_At
                          (Sess.BQ.all, Q_Base, N_Heads, Head_Size, Half_Head, Rope_Base,
                           Model.Rope_Cos.all, Model.Rope_Sin.all, Model.Use_Neox_Rope);
                        Apply_RoPE_Heads_At
                          (Sess.BK.all, K_Base, Model.N_KV_Heads, Head_Size, Half_Head, Rope_Base,
                           Model.Rope_Cos.all, Model.Rope_Sin.all, Model.Use_Neox_Rope);

                        for D in 0 .. KV_Dim - 1 loop
                           Sess.K_Cache (Pos_KV_Off + D) := QK.F32_To_F16 (Sess.BK (K_Base + D));
                           Sess.V_Cache (Pos_KV_Off + D) := QK.F32_To_F16 (Sess.BV (K_Base + D));
                        end loop;
                     end;
                  end loop;

                  --  Parallel Batched Causal GQA Attention across heads.
                  Dispatch_Job
                    (Sess,
                     (Kind       => Job_Attention_Batch,
                      Cols       => Q_Dim,
                      B_Count    => B_Cnt,
                      X_F32      => Sess.BQ,
                      Y_Out      => Sess.BXB,
                      K_Cache    => Sess.K_Cache,
                      V_Cache    => Sess.V_Cache,
                      Att_Buf    => Sess.Att,
                      Layer_Base => Layer_Base,
                      Start_Pos  => B_Pos,
                      Max_Ctx    => Model.Max_Ctx,
                      N_Heads    => N_Heads,
                      KV_Dim     => KV_Dim,
                      KV_Mul     => KV_Mul,
                      Head_Size  => Head_Size,
                      Inv_Sqrt_H => Inv_Sqrt_H,
                      others     => <>));

                  --  Batched Attention Output projection + residual.
                  Quantize_For_Kind (Sess, O_Kind, Sess.BXB.all, Q_Dim, B_Cnt);
                  Dispatch_Job
                    (Sess,
                     (Kind     => Job_MatMat,
                      Weights  => Model.Weights,
                      Tensor   => LT.Attn_Output,
                      Row_Step => QK.Row_Byte_Stride (LT.Attn_Output.Quant, Q_Dim),
                      Cols     => Q_Dim,
                      Rows     => Dim,
                      B_Count  => B_Cnt,
                      X_F32    => Sess.BXB,
                      X_Q8     => Sess.X_Q8,
                      X_Q8K    => Sess.X_Q8K,
                      Y_Out    => Sess.BXB2,
                      others   => <>));

                  for I in 0 .. B_Cnt * Dim - 1 loop
                     Sess.BX (I) := Sess.BX (I) + Sess.BXB2 (I);
                  end loop;

                  --  Batched FFN RMSNorm + Fused Gate + Up + SwiGLU.
                  for T in 0 .. B_Cnt - 1 loop
                     RMS_Norm_At
                       (Sess.BXB.all, T * Dim, Sess.BX.all, T * Dim,
                        Data, LT.FFN_Norm, Dim, Model.RMS_Eps);
                  end loop;

                  Quantize_For_Kind (Sess, G_Kind, Sess.BXB.all, Dim, B_Cnt);
                  if U_Kind /= G_Kind then
                     Quantize_For_Kind (Sess, U_Kind, Sess.BXB.all, Dim, B_Cnt);
                  end if;

                  Dispatch_Job
                    (Sess,
                     (Kind      => Job_Gate_Up_SwiGLU_Batch,
                      Weights   => Model.Weights,
                      Tensor    => LT.FFN_Gate,
                      Tensor2   => LT.FFN_Up,
                      Row_Step  => QK.Row_Byte_Stride (LT.FFN_Gate.Quant, Dim),
                      Row_Step2 => QK.Row_Byte_Stride (LT.FFN_Up.Quant, Dim),
                      Cols      => Dim,
                      Rows      => Hidden_Dim,
                      B_Count   => B_Cnt,
                      X_F32     => Sess.BXB,
                      X_Q8      => Sess.X_Q8,
                      X_Q8K     => Sess.X_Q8K,
                      Y_Out     => Sess.BHB,
                      Y_Out2    => Sess.BHB2,
                      others    => <>));

                  --  Batched FFN Down projection + residual.
                  Quantize_For_Kind (Sess, D_Kind, Sess.BHB.all, Hidden_Dim, B_Cnt);
                  Dispatch_Job
                    (Sess,
                     (Kind     => Job_MatMat,
                      Weights  => Model.Weights,
                      Tensor   => LT.FFN_Down,
                      Row_Step => QK.Row_Byte_Stride (LT.FFN_Down.Quant, Hidden_Dim),
                      Cols     => Hidden_Dim,
                      Rows     => Dim,
                      B_Count  => B_Cnt,
                      X_F32    => Sess.BHB,
                      X_Q8     => Sess.X_Q8,
                      X_Q8K    => Sess.X_Q8K,
                      Y_Out    => Sess.BXB2,
                      others   => <>));

                  for I in 0 .. B_Cnt * Dim - 1 loop
                     Sess.BX (I) := Sess.BX (I) + Sess.BXB2 (I);
                  end loop;
               end;
            end loop;

            --  Copy final token hidden state into Sess.X so Score_Token_Choices
            --  or Final RMSNorm + LM head works seamlessly after Forward_Tokens.
            if Is_End then
               declare
                  Last_Base : constant Natural := (B_Cnt - 1) * Dim;
               begin
                  for D in 0 .. Dim - 1 loop
                     Sess.X (D) := Sess.BX (Last_Base + D);
                  end loop;
               end;
            end if;

            Offset := Offset + B_Cnt;
         end;
      end loop;

      if Compute_Last_Logits then
         RMS_Norm_At (Sess.XB.all, 0, Sess.X.all, 0, Data, Model.Output_Norm, Dim, Model.RMS_Eps);
         Run_MatVec (Model, Sess, Model.Output_Proj, Sess.XB, Sess.Logits, Model.Vocab_Size, Dim);
      end if;
   end Forward_Tokens;

   function Argmax_Logit
     (Model : Compiled_Model;
      Sess  : Runtime_Session) return Natural
   is
      Best_Id  : Natural := 0;
      Best_Val : Float   := Sess.Logits (0);
   begin
      for V in 1 .. Model.Vocab_Size - 1 loop
         if Sess.Logits (V) > Best_Val then
            Best_Val := Sess.Logits (V);
            Best_Id  := V;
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
      Data   : Byte_Array renames Model.Weights.all;
      Dim    : constant Positive := Model.Dim;
      Stride : constant QK.Row_Stride_Bytes := QK.Row_Byte_Stride (Model.Output_Proj.Quant, Dim);
      Raw    : Float_Array (0 .. Choices'Length - 1);
   begin
      RMS_Norm_At (Sess.XB.all, 0, Sess.X.all, 0, Data, Model.Output_Norm, Dim, Model.RMS_Eps);

      Quantize_For_Kind (Sess, QK.Activation_Kind_Of (Model.Output_Proj.Quant), Sess.XB.all, Dim);

      for I in 0 .. Choices'Length - 1 loop
         declare
            Row_Id : constant Natural := Choices (Choices'First + I);
         begin
            if Row_Id >= Model.Vocab_Size then
               raise Constraint_Error with "Score_Token_Choices: token ID out of vocab range";
            end if;
            QK.Compute_MatVec_Range
              (Data      => Data,
               Base_Off  => Model.Output_Proj.Abs_Offset + Byte_Offset (Row_Id) * Stride,
               Quant     => Model.Output_Proj.Quant,
               Stride    => Stride,
               Cols      => Dim,
               Row_First => 0,
               Row_Last  => 0,
               X_F32     => Sess.XB.all,
               X_Q8      => Sess.X_Q8.all,
               X_Q8K     => Sess.X_Q8K.all,
               Y         => Sess.Logits.all);
            Raw (I) := Sess.Logits (0);
         end;
      end loop;

      Softmax_Slice (Raw, 0, Choices'Length);
      for I in 0 .. Choices'Length - 1 loop
         Probs (Probs'First + I) := Raw (I);
      end loop;
   end Score_Token_Choices;

end Models.Transformer_Fast;
