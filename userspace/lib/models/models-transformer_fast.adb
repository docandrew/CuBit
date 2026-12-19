-------------------------------------------------------------------------------
--  CuBit Models Prototype
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  High-speed multi-threaded pure-Ada Decoder Transformer implementation
--  backed by Ada-generic Models.Quant_Kernels (all 13 GGUF quant formats).
-------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Numerics.Elementary_Functions; use Ada.Numerics.Elementary_Functions;
with Ada.Unchecked_Conversion;
with Ada.Unchecked_Deallocation;

package body Models.Transformer_Fast is
   package G renames Models.GGUF;
   use type G.GGML_Quant_Type;
   use type QK.Act_Kind;
   use type QK.Float_Array_Access;

   function U32_To_Float is new Ada.Unchecked_Conversion (Unsigned_32, Float);

   procedure Free_Floats  is new Ada.Unchecked_Deallocation (QK.Float_Array, QK.Float_Array_Access);
   procedure Free_Layers  is new Ada.Unchecked_Deallocation (Layer_Array, Layer_Array_Access);
   procedure Free_Q8_Act  is new Ada.Unchecked_Deallocation (QK.Q8_Act_Array, QK.Q8_Act_Access);
   procedure Free_Q8K_Act is new Ada.Unchecked_Deallocation (QK.Q8K_Act_Array, QK.Q8K_Act_Access);
   procedure Free_Control is new Ada.Unchecked_Deallocation (Worker_Control, Worker_Control_Access);
   procedure Free_Worker  is new Ada.Unchecked_Deallocation (MatVec_Worker, MatVec_Worker_Access);

   function Read_F32_LE (Data : Byte_Array; Off : Natural) return Float is
     (U32_To_Float
        (Unsigned_32 (Data (Off))
         or Shift_Left (Unsigned_32 (Data (Off + 1)), 8)
         or Shift_Left (Unsigned_32 (Data (Off + 2)), 16)
         or Shift_Left (Unsigned_32 (Data (Off + 3)), 24)))
   with Inline;

   --  Persistent Ada worker task synchronized via atomic generation counter.
   task body MatVec_Worker is
      Last_Epoch : Unsigned_32 := 0;
      Cur_Epoch  : Unsigned_32;
      My_First   : Natural;
      My_Last    : Natural;
      Chunk      : Natural;
   begin
      Main_Loop :
      loop
         loop
            exit Main_Loop when Ctrl.Shutdown;
            Cur_Epoch := Ctrl.Epoch_CL.Val;
            exit when Cur_Epoch /= Last_Epoch;
         end loop;

         Chunk    := (Ctrl.Job.Rows + Ctrl.N_Threads - 1) / Ctrl.N_Threads;
         My_First := Id * Chunk;
         if My_First < Ctrl.Job.Rows then
            My_Last := Natural'Min (Ctrl.Job.Rows - 1, My_First + Chunk - 1);
            QK.Compute_MatVec_Range
              (Data      => Ctrl.Job.Weights.all,
               Base_Off  => Ctrl.Job.Tensor.Abs_Offset,
               Quant     => Ctrl.Job.Tensor.Quant,
               Stride    => Ctrl.Job.Row_Step,
               Cols      => Ctrl.Job.Cols,
               Row_First => My_First,
               Row_Last  => My_Last,
               X_F32     => Ctrl.Job.X_F32.all,
               X_Q8      => Ctrl.Job.X_Q8.all,
               X_Q8K     => Ctrl.Job.X_Q8K.all,
               Y         => Ctrl.Job.Y_Out.all);
         end if;

         Last_Epoch            := Cur_Epoch;
         Ctrl.Done (Id).Val    := Cur_Epoch;
      end loop Main_Loop;
   end MatVec_Worker;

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
      Stride : constant Natural := QK.Row_Byte_Stride (Tensor.Quant, Cols);
      Job    : constant Job_Desc :=
        (Weights  => Model.Weights,
         Tensor   => Tensor,
         Row_Step => Stride,
         Cols     => Cols,
         Rows     => Rows,
         X_F32    => X,
         X_Q8     => Sess.X_Q8,
         X_Q8K    => Sess.X_Q8K,
         Y_Out    => Y);
   begin
      if not Reuse_Q8 then
         case QK.Activation_Kind_Of (Tensor.Quant) is
            when QK.Act_F32  => null;
            when QK.Act_Q8_0 => QK.Quantize_Vector_Q8_0 (X.all, Cols, Sess.X_Q8.all);
            when QK.Act_Q8_K => QK.Quantize_Vector_Q8_K (X.all, Cols, Sess.X_Q8K.all);
         end case;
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
         declare
            N_T       : constant Thread_Count := Sess.N_Threads;
            Chunk     : constant Natural := (Rows + N_T - 1) / N_T;
            Next_Ep   : constant Unsigned_32 := Sess.Ctrl.Epoch_CL.Val + 1;
            Main_Last : constant Natural := Natural'Min (Rows - 1, Chunk - 1);
         begin
            Sess.Ctrl.Job          := Job;
            Sess.Ctrl.Epoch_CL.Val := Next_Ep;

            QK.Compute_MatVec_Range
              (Data      => Model.Weights.all,
               Base_Off  => Tensor.Abs_Offset,
               Quant     => Tensor.Quant,
               Stride    => Stride,
               Cols      => Cols,
               Row_First => 0,
               Row_Last  => Main_Last,
               X_F32     => X.all,
               X_Q8      => Sess.X_Q8.all,
               X_Q8K     => Sess.X_Q8K.all,
               Y         => Y.all);

            for W in 1 .. N_T - 1 loop
               while Sess.Ctrl.Done (W).Val /= Next_Ep loop
                  null;
               end loop;
            end loop;
         end;
      end if;
   end Run_MatVec;

   procedure Add_Bias
     (Vec    : in out Float_Array;
      Data   : Byte_Array;
      Bias_T : G.Tensor_Info;
      Len    : Positive)
   is
   begin
      if Bias_T.Quant = G.Quant_F32 then
         declare
            Base : constant Natural := Bias_T.Abs_Offset;
         begin
            for I in 0 .. Len - 1 loop
               Vec (I) := Vec (I) + Read_F32_LE (Data, Base + I * 4);
            end loop;
         end;
      else
         declare
            B_Tmp : Float_Array (0 .. Len - 1);
         begin
            QK.Read_Row (Data, Bias_T.Abs_Offset, Bias_T.Quant, Len, B_Tmp);
            for I in 0 .. Len - 1 loop
               Vec (I) := Vec (I) + B_Tmp (I);
            end loop;
         end;
      end if;
   end Add_Bias;

   procedure RMS_Norm
     (Out_V  : out Float_Array;
      In_V   : Float_Array;
      Data   : Byte_Array;
      Norm_T : G.Tensor_Info;
      Dim    : Positive;
      Eps    : Float)
   is
      SS  : Float := 0.0;
      Inv : Float;
   begin
      for I in 0 .. Dim - 1 loop
         SS := SS + In_V (I) * In_V (I);
      end loop;
      Inv := 1.0 / Sqrt (SS / Float (Dim) + Eps);

      if Norm_T.Quant = G.Quant_F32 then
         declare
            Base : constant Natural := Norm_T.Abs_Offset;
         begin
            for I in 0 .. Dim - 1 loop
               Out_V (I) := Read_F32_LE (Data, Base + I * 4) * (Inv * In_V (I));
            end loop;
         end;
      else
         declare
            W : Float_Array (0 .. Dim - 1);
         begin
            QK.Read_Row (Data, Norm_T.Abs_Offset, Norm_T.Quant, Dim, W);
            for I in 0 .. Dim - 1 loop
               Out_V (I) := W (I) * (Inv * In_V (I));
            end loop;
         end;
      end if;
   end RMS_Norm;

   procedure Softmax (V : in out Float_Array; N : Positive) is
      Max_V : Float := V (0);
      Sum   : Float := 0.0;
   begin
      for I in 1 .. N - 1 loop
         if V (I) > Max_V then
            Max_V := V (I);
         end if;
      end loop;
      for I in 0 .. N - 1 loop
         V (I) := Exp (V (I) - Max_V);
         Sum := Sum + V (I);
      end loop;
      if Sum > 0.0 then
         declare
            Inv : constant Float := 1.0 / Sum;
         begin
            for I in 0 .. N - 1 loop
               V (I) := V (I) * Inv;
            end loop;
         end;
      end if;
   end Softmax;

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
      M         : G.Model_Meta renames Parsed.Meta;
      Emb_Idx   : constant G.Tensor_Count_Range := G.Find_Tensor (Parsed, "token_embd.weight");
      OutN_Idx  : constant G.Tensor_Count_Range := G.Find_Tensor (Parsed, "output_norm.weight");
      Out_Idx   : constant G.Tensor_Count_Range := G.Find_Tensor (Parsed, "output.weight");
      Eff_Ctx   : Natural;
      KV_Heads  : Natural;
      Half_Head : Natural;
   begin
      Model.Ready := False;
      Ok := False;

      if M.Dim = 0 or else M.N_Layers = 0 or else M.N_Heads = 0
        or else M.Hidden_Dim = 0
        or else Emb_Idx = 0 or else OutN_Idx = 0
      then
         return;
      end if;

      KV_Heads := (if M.N_KV_Heads > 0 then M.N_KV_Heads else M.N_Heads);
      if M.Dim mod M.N_Heads /= 0 or else M.N_Heads mod KV_Heads /= 0 then
         return;
      end if;

      Eff_Ctx := (if M.Context_Len > 0 then Natural'Min (Max_Ctx, M.Context_Len) else Max_Ctx);

      Model.Weights       := Weights;
      Model.Dim           := M.Dim;
      Model.N_Layers      := M.N_Layers;
      Model.N_Heads       := M.N_Heads;
      Model.N_KV_Heads    := KV_Heads;
      Model.Head_Size     := M.Dim / M.N_Heads;
      Model.KV_Dim        := (M.Dim * KV_Heads) / M.N_Heads;
      Model.KV_Mul        := M.N_Heads / KV_Heads;
      Model.Hidden_Dim    := M.Hidden_Dim;
      --  Qwen2 GGUFs omit *.vocab_size KV; derive from token_embd.weight Dims (2).
      Model.Vocab_Size    :=
        (if M.Vocab_Size > 0 then M.Vocab_Size else Parsed.Tensors (Emb_Idx).Dims (2));
      Model.Max_Ctx       := Eff_Ctx;
      Model.RMS_Eps       := U32_To_Float (M.RMS_Eps_Bits);
      Model.Rope_Base     := U32_To_Float (M.Rope_Freq_Base_Bits);
      --  GGUF RoPE convention: qwen2/qwen3/gemma/phi3 use split-half NEOX RoPE;
      --  llama/smollm2/mistral use interleaved NORM RoPE.
      Model.Use_Neox_Rope := G.Arch_Equals (Parsed, "qwen2")
                             or else G.Arch_Equals (Parsed, "qwen3")
                             or else G.Arch_Equals (Parsed, "gemma")
                             or else G.Arch_Equals (Parsed, "gemma2")
                             or else G.Arch_Equals (Parsed, "gemma3")
                             or else G.Arch_Equals (Parsed, "phi3");
      Model.BOS_Id        := M.BOS_Token_Id;
      Model.EOS_Id        := M.EOS_Token_Id;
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
   --  Session Lifecycle & Zeroization
   ---------------------------------------------------------------------------
   procedure Create_Session
     (Model     : Compiled_Model;
      N_Threads : Thread_Count := 1;
      Sess      : in out Runtime_Session)
   is
      KV_Total : constant Natural := Model.N_Layers * Model.Max_Ctx * Model.KV_Dim;
      Max_Cols : constant Natural := Natural'Max (Model.Dim, Model.Hidden_Dim);
   begin
      Destroy_Session (Sess);
      Sess.Active    := True;
      Sess.N_Threads := N_Threads;
      Sess.Dim       := Model.Dim;
      Sess.KV_Dim    := Model.KV_Dim;
      Sess.N_Layers  := Model.N_Layers;
      Sess.Max_Ctx   := Model.Max_Ctx;
      Sess.Vocab     := Model.Vocab_Size;
      Sess.X         := new Float_Array (0 .. Model.Dim - 1);
      Sess.XB        := new Float_Array (0 .. Model.Dim - 1);
      Sess.XB2       := new Float_Array (0 .. Model.Dim - 1);
      Sess.Q         := new Float_Array (0 .. Model.Dim - 1);
      Sess.K         := new Float_Array (0 .. Model.KV_Dim - 1);
      Sess.V         := new Float_Array (0 .. Model.KV_Dim - 1);
      Sess.HB        := new Float_Array (0 .. Model.Hidden_Dim - 1);
      Sess.HB2       := new Float_Array (0 .. Model.Hidden_Dim - 1);
      Sess.Att       := new Float_Array (0 .. Model.Max_Ctx - 1);
      Sess.Logits    := new Float_Array (0 .. Model.Vocab_Size - 1);
      Sess.K_Cache   := new Float_Array (0 .. KV_Total - 1);
      Sess.V_Cache   := new Float_Array (0 .. KV_Total - 1);
      Sess.X_Q8      := new QK.Q8_Act_Array (0 .. (Max_Cols / 32) + 8);
      Sess.X_Q8K     := new QK.Q8K_Act_Array (0 .. (Max_Cols / 256) + 2);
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
   begin
      if not Sess.Active then return; end if;
      Sess.X.all       := [others => 0.0];
      Sess.XB.all      := [others => 0.0];
      Sess.XB2.all     := [others => 0.0];
      Sess.Q.all       := [others => 0.0];
      Sess.K.all       := [others => 0.0];
      Sess.V.all       := [others => 0.0];
      Sess.HB.all      := [others => 0.0];
      Sess.HB2.all     := [others => 0.0];
      Sess.Att.all     := [others => 0.0];
      Sess.Logits.all  := [others => 0.0];
      Sess.K_Cache.all := [others => 0.0];
      Sess.V_Cache.all := [others => 0.0];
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
      Free_Floats (Sess.K_Cache);
      Free_Floats (Sess.V_Cache);
      Free_Q8_Act (Sess.X_Q8);
      Free_Q8K_Act (Sess.X_Q8K);
      Sess.Active := False;
   end Destroy_Session;

   ---------------------------------------------------------------------------
   --  Forward Pass
   ---------------------------------------------------------------------------
   procedure Apply_RoPE_Heads
     (Vec           : in out Float_Array;
      N_Heads       : Positive;
      Head_Size     : Positive;
      Half_Head     : Positive;
      Rope_Base     : Natural;
      Rope_Cos      : Float_Array;
      Rope_Sin      : Float_Array;
      Use_Neox_Rope : Boolean)
   is
   begin
      if Use_Neox_Rope then
         --  NEOX split-half layout: pair (i, i + Head_Size/2)
         for H in 0 .. N_Heads - 1 loop
            declare
               Base : constant Natural := H * Head_Size;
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
         --  NORM interleaved layout: pair (2*p, 2*p + 1)
         for H in 0 .. N_Heads - 1 loop
            declare
               Base : constant Natural := H * Head_Size;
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
   end Apply_RoPE_Heads;

   procedure Forward_Token
     (Model          : Compiled_Model;
      Sess           : in out Runtime_Session;
      Token          : Natural;
      Pos            : Natural;
      Compute_Logits : Boolean := True)
   is
      Data       : Byte_Array renames Model.Weights.all;
      Dim        : constant Positive := Model.Dim;
      KV_Dim     : constant Positive := Model.KV_Dim;
      Hidden_Dim : constant Positive := Model.Hidden_Dim;
      Head_Size  : constant Positive := Model.Head_Size;
      Half_Head  : constant Positive := Head_Size / 2;
      N_Heads    : constant Positive := Model.N_Heads;
      KV_Mul     : constant Positive := Model.KV_Mul;
      Inv_Sqrt_H : constant Float := 1.0 / Sqrt (Float (Head_Size));
      Rope_Base  : constant Natural := Pos * Half_Head;
      Emb_Stride : constant Natural := QK.Row_Byte_Stride (Model.Token_Embd.Quant, Dim);
   begin
      --  1. Token embedding lookup.
      QK.Read_Row (Data, Model.Token_Embd.Abs_Offset + Token * Emb_Stride,
                   Model.Token_Embd.Quant, Dim, Sess.X.all);

      --  2. Transformer layers.
      for L in 0 .. Model.N_Layers - 1 loop
         declare
            LT         : Layer_Tensors renames Model.Layers (L);
            Layer_Base : constant Natural := L * Model.Max_Ctx * KV_Dim;
            Pos_KV_Off : constant Natural := Layer_Base + Pos * KV_Dim;
            Q_Act_Kind : constant QK.Act_Kind := QK.Activation_Kind_Of (LT.Attn_Q.Quant);
            G_Act_Kind : constant QK.Act_Kind := QK.Activation_Kind_Of (LT.FFN_Gate.Quant);
         begin
            RMS_Norm (Sess.XB.all, Sess.X.all, Data, LT.Attn_Norm, Dim, Model.RMS_Eps);

            --  Q, K, V projections (reuse quantized XB when activation kind matches).
            Run_MatVec (Model, Sess, LT.Attn_Q, Sess.XB, Sess.Q, Dim, Dim, Reuse_Q8 => False);
            Run_MatVec (Model, Sess, LT.Attn_K, Sess.XB, Sess.K, KV_Dim, Dim,
                        Reuse_Q8 => (Q_Act_Kind = QK.Activation_Kind_Of (LT.Attn_K.Quant)));
            Run_MatVec (Model, Sess, LT.Attn_V, Sess.XB, Sess.V, KV_Dim, Dim,
                        Reuse_Q8 => (Q_Act_Kind = QK.Activation_Kind_Of (LT.Attn_V.Quant)));

            if LT.Has_Q_Bias then Add_Bias (Sess.Q.all, Data, LT.Attn_Q_Bias, Dim); end if;
            if LT.Has_K_Bias then Add_Bias (Sess.K.all, Data, LT.Attn_K_Bias, KV_Dim); end if;
            if LT.Has_V_Bias then Add_Bias (Sess.V.all, Data, LT.Attn_V_Bias, KV_Dim); end if;

            Apply_RoPE_Heads
              (Sess.Q.all, N_Heads, Head_Size, Half_Head, Rope_Base,
               Model.Rope_Cos.all, Model.Rope_Sin.all, Model.Use_Neox_Rope);
            Apply_RoPE_Heads
              (Sess.K.all, Model.N_KV_Heads, Head_Size, Half_Head, Rope_Base,
               Model.Rope_Cos.all, Model.Rope_Sin.all, Model.Use_Neox_Rope);

            Sess.K_Cache (Pos_KV_Off .. Pos_KV_Off + KV_Dim - 1) := Sess.K.all;
            Sess.V_Cache (Pos_KV_Off .. Pos_KV_Off + KV_Dim - 1) := Sess.V.all;

            --  GQA Causal Self-Attention.
            for H in 0 .. N_Heads - 1 loop
               declare
                  Q_Off  : constant Natural := H * Head_Size;
                  KV_Off : constant Natural := (H / KV_Mul) * Head_Size;
               begin
                  for T in 0 .. Pos loop
                     declare
                        TK_Base : constant Natural := Layer_Base + T * KV_Dim + KV_Off;
                        Score   : Float := 0.0;
                     begin
                        for D in 0 .. Head_Size - 1 loop
                           Score := Score + Sess.Q (Q_Off + D) * Sess.K_Cache (TK_Base + D);
                        end loop;
                        Sess.Att (T) := Score * Inv_Sqrt_H;
                     end;
                  end loop;

                  Softmax (Sess.Att.all, Pos + 1);

                  for D in 0 .. Head_Size - 1 loop
                     Sess.XB (Q_Off + D) := 0.0;
                  end loop;
                  for T in 0 .. Pos loop
                     declare
                        TV_Base : constant Natural := Layer_Base + T * KV_Dim + KV_Off;
                        A       : constant Float := Sess.Att (T);
                     begin
                        for D in 0 .. Head_Size - 1 loop
                           Sess.XB (Q_Off + D) := Sess.XB (Q_Off + D) + A * Sess.V_Cache (TV_Base + D);
                        end loop;
                     end;
                  end loop;
               end;
            end loop;

            Run_MatVec (Model, Sess, LT.Attn_Output, Sess.XB, Sess.XB2, Dim, Dim);
            for D in 0 .. Dim - 1 loop
               Sess.X (D) := Sess.X (D) + Sess.XB2 (D);
            end loop;

            --  FFN RMSNorm + SwiGLU.
            RMS_Norm (Sess.XB.all, Sess.X.all, Data, LT.FFN_Norm, Dim, Model.RMS_Eps);
            Run_MatVec (Model, Sess, LT.FFN_Gate, Sess.XB, Sess.HB, Hidden_Dim, Dim, Reuse_Q8 => False);
            Run_MatVec (Model, Sess, LT.FFN_Up,   Sess.XB, Sess.HB2, Hidden_Dim, Dim,
                        Reuse_Q8 => (G_Act_Kind = QK.Activation_Kind_Of (LT.FFN_Up.Quant)));

            for H in 0 .. Hidden_Dim - 1 loop
               declare
                  G_Val : constant Float := Sess.HB (H);
               begin
                  Sess.HB (H) := (G_Val / (1.0 + Exp (-G_Val))) * Sess.HB2 (H);
               end;
            end loop;

            Run_MatVec (Model, Sess, LT.FFN_Down, Sess.HB, Sess.XB2, Dim, Hidden_Dim);
            for D in 0 .. Dim - 1 loop
               Sess.X (D) := Sess.X (D) + Sess.XB2 (D);
            end loop;
         end;
      end loop;

      --  3. Final RMSNorm + optional full LM head.
      if Compute_Logits then
         RMS_Norm (Sess.XB.all, Sess.X.all, Data, Model.Output_Norm, Dim, Model.RMS_Eps);
         Run_MatVec (Model, Sess, Model.Output_Proj, Sess.XB, Sess.Logits, Model.Vocab_Size, Dim);
      end if;
   end Forward_Token;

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
      Stride : constant Natural := QK.Row_Byte_Stride (Model.Output_Proj.Quant, Dim);
      Raw    : Float_Array (0 .. Choices'Length - 1);
   begin
      RMS_Norm (Sess.XB.all, Sess.X.all, Data, Model.Output_Norm, Dim, Model.RMS_Eps);

      case QK.Activation_Kind_Of (Model.Output_Proj.Quant) is
         when QK.Act_F32  => null;
         when QK.Act_Q8_0 => QK.Quantize_Vector_Q8_0 (Sess.XB.all, Dim, Sess.X_Q8.all);
         when QK.Act_Q8_K => QK.Quantize_Vector_Q8_K (Sess.XB.all, Dim, Sess.X_Q8K.all);
      end case;

      for I in 0 .. Choices'Length - 1 loop
         declare
            Row_Id : constant Natural := Choices (Choices'First + I);
         begin
            if Row_Id >= Model.Vocab_Size then
               raise Constraint_Error with "Score_Token_Choices: token ID out of vocab range";
            end if;
            QK.Compute_MatVec_Range
              (Data      => Data,
               Base_Off  => Model.Output_Proj.Abs_Offset + Row_Id * Stride,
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

      Softmax (Raw, Choices'Length);
      for I in 0 .. Choices'Length - 1 loop
         Probs (Probs'First + I) := Raw (I);
      end loop;
   end Score_Token_Choices;

end Models.Transformer_Fast;
