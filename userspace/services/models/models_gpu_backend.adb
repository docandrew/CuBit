-------------------------------------------------------------------------------
--  CuBit models.svc — Vulkan GPU Compute & Exclusive Shielding Backend (Body)
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
-------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Interfaces.C;
with System;
with System.Storage_Elements; use System.Storage_Elements;
with CuBit.Deadlines.Clock;
with CuBit.Handles.C_ABI;
with CuBit.Handles.IPC;
with CuBit.Log;
with CuBit.Messages; use CuBit.Messages;
with Models;
with Models.GGUF;
with Models.Quant_Kernels;

package body Models_GPU_Backend is
   package G    renames Models.GGUF;
   package HIPC renames CuBit.Handles.IPC;
   package QK   renames Models.Quant_Kernels;

   use type GS.Exclusive_Lease_Token;
   use type GS.GPU_Access_Mode;
   use type GS.Shield_Phase;
   use type Interfaces.C.char;
   use type Models.Byte_Offset;

   --  CuBit GPU driver Exclusive Shielding Lease opcode (virtio-gpu / radeon-gpu).
   Op_Exclusive_Lease  : constant Unsigned_32 := 16#0A38#;
   Lease_Subop_Query   : constant Unsigned_64 := 0;
   Lease_Subop_Acquire : constant Unsigned_64 := 1;
   Lease_Subop_Release : constant Unsigned_64 := 2;

   MVK_OK : constant Integer_32 := 0;

   MVK_QT_F32  : constant Unsigned_32 := 0;
   MVK_QT_F16  : constant Unsigned_32 := 1;
   MVK_QT_Q4_0 : constant Unsigned_32 := 2;
   MVK_QT_Q5_0 : constant Unsigned_32 := 6;
   MVK_QT_Q8_0 : constant Unsigned_32 := 8;
   MVK_QT_Q4_K : constant Unsigned_32 := 12;
   MVK_QT_Q6_K : constant Unsigned_32 := 14;
   MVK_QT_UNSUP : constant Unsigned_32 := 999;

   type MVK_Tensor_Desc is record
      Data  : System.Address := System.Null_Address;
      Bytes : Unsigned_64    := 0;
      QType : Unsigned_32    := MVK_QT_UNSUP;
      Rows  : Unsigned_32    := 0;
      Cols  : Unsigned_32    := 0;
   end record with Convention => C;

   type MVK_Layer_Desc is record
      Attn_Norm   : MVK_Tensor_Desc;
      Attn_Q      : MVK_Tensor_Desc;
      Attn_K      : MVK_Tensor_Desc;
      Attn_V      : MVK_Tensor_Desc;
      Attn_Q_Bias : MVK_Tensor_Desc;
      Attn_K_Bias : MVK_Tensor_Desc;
      Attn_V_Bias : MVK_Tensor_Desc;
      Attn_Q_Norm : MVK_Tensor_Desc;
      Attn_K_Norm : MVK_Tensor_Desc;
      Attn_Output : MVK_Tensor_Desc;
      FFN_Norm    : MVK_Tensor_Desc;
      FFN_Gate    : MVK_Tensor_Desc;
      FFN_Up      : MVK_Tensor_Desc;
      FFN_Down    : MVK_Tensor_Desc;
   end record with Convention => C;

   type MVK_Layer_Array is array (0 .. 127) of aliased MVK_Layer_Desc with Convention => C;

   type MVK_Model_Desc is record
      Dim           : Unsigned_32    := 0;
      Q_Dim         : Unsigned_32    := 0;
      N_Layers      : Unsigned_32    := 0;
      N_Heads       : Unsigned_32    := 0;
      N_KV_Heads    : Unsigned_32    := 0;
      Head_Size     : Unsigned_32    := 0;
      KV_Dim        : Unsigned_32    := 0;
      KV_Mul        : Unsigned_32    := 0;
      Hidden_Dim    : Unsigned_32    := 0;
      Vocab_Size    : Unsigned_32    := 0;
      Max_Ctx       : Unsigned_32    := 0;
      RMS_Eps       : Float          := 1.0e-5;
      Use_Neox_Rope : Unsigned_32    := 0;
      Rope_Cos      : System.Address := System.Null_Address;
      Rope_Sin      : System.Address := System.Null_Address;
      Output_Norm   : MVK_Tensor_Desc;
      Output_Proj   : MVK_Tensor_Desc;
      Layers        : System.Address := System.Null_Address;
   end record with Convention => C;

   type MVK_Ink_Ctrl_Desc is record
      Down   : MVK_Tensor_Desc;
      Gain   : MVK_Tensor_Desc;
      Forget : MVK_Tensor_Desc;
   end record with Convention => C;

   type MVK_Ink_Ctrl_Array is array (0 .. 3) of MVK_Ink_Ctrl_Desc with Convention => C;

   type MVK_Ink_Loop_Desc is record
      Msg_Query : MVK_Tensor_Desc;
      Ctrl      : MVK_Ink_Ctrl_Array;
   end record with Convention => C;

   type MVK_Ink_Layer_Desc is record
      Is_SWA           : Unsigned_32 := 0;
      Has_Attn_Res     : Unsigned_32 := 0;
      Attn_Norm        : MVK_Tensor_Desc;
      Attn_Q_Inp_Norm  : MVK_Tensor_Desc;
      Attn_K_Inp_Norm  : MVK_Tensor_Desc;
      Attn_V_Inp_Norm  : MVK_Tensor_Desc;
      Attn_K_Conv_Proj : MVK_Tensor_Desc;
      Attn_V_Conv_Proj : MVK_Tensor_Desc;
      Attn_Res_Query   : MVK_Tensor_Desc;
      Attn_Q           : MVK_Tensor_Desc;
      Attn_K           : MVK_Tensor_Desc;
      Attn_V           : MVK_Tensor_Desc;
      Attn_Output      : MVK_Tensor_Desc;
      Attn_Gate        : MVK_Tensor_Desc;
      Attn_Q_Clip      : MVK_Tensor_Desc;
      Attn_Sink_Proj   : MVK_Tensor_Desc;
      Attn_Rel         : MVK_Tensor_Desc;
      Attn_Rel_Bias    : MVK_Tensor_Desc;
      Attn_Rel_Clip    : MVK_Tensor_Desc;
      Attn_K_Conv      : MVK_Tensor_Desc;
      Attn_V_Conv      : MVK_Tensor_Desc;
      Attn_Post_Conv   : MVK_Tensor_Desc;
      FFN_Res_Query    : MVK_Tensor_Desc;
      FFN_Norm         : MVK_Tensor_Desc;
      FFN_Gate_Inp     : MVK_Tensor_Desc;
      Exp_Probs_B      : MVK_Tensor_Desc;
      FFN_Gate_Up_Exps : MVK_Tensor_Desc;
      FFN_Down_Exps    : MVK_Tensor_Desc;
      FFN_Post_Conv    : MVK_Tensor_Desc;
   end record with Convention => C;

   type MVK_Ink_Layer_Array is array (0 .. 63) of aliased MVK_Ink_Layer_Desc with Convention => C;
   type MVK_Ink_Loop_Array  is array (0 .. 31) of aliased MVK_Ink_Loop_Desc with Convention => C;

   type MVK_Ink_Model_Desc is record
      Dim              : Unsigned_32    := 0;
      N_Phys           : Unsigned_32    := 0;
      N_Slots          : Unsigned_32    := 0;
      N_Heads          : Unsigned_32    := 0;
      N_KV_Heads       : Unsigned_32    := 0;
      Head_Size        : Unsigned_32    := 0;
      Q_Dim            : Unsigned_32    := 0;
      KV_Dim           : Unsigned_32    := 0;
      KV_Mul           : Unsigned_32    := 0;
      Vocab_Unpadded   : Unsigned_32    := 0;
      Max_Ctx          : Unsigned_32    := 0;
      Expert_Count     : Unsigned_32    := 0;
      Expert_Used      : Unsigned_32    := 0;
      Expert_FFN       : Unsigned_32    := 0;
      Expert_W_Scale   : Float          := 1.0;
      Situ_Beta        : Float          := 4.0;
      Situ_Linear_Beta : Float          := 25.0;
      Final_Logit_Cap  : Float          := 0.0;
      RMS_Eps          : Float          := 1.0e-6;
      SWA_Window       : Unsigned_32    := 1024;
      L_Cache          : Unsigned_32    := 4;
      Block_Size       : Unsigned_32    := 6;
      Rel_Length       : Unsigned_32    := 16;
      Rel_Extent       : Unsigned_32    := 1024;
      QK_Clip          : Float          := 22.627417;
      Rel_Clip         : Float          := 8.0;
      Log_Scale_Floor  : Unsigned_32    := 8192;
      Log_Scale_Alpha  : Float          := 0.1;
      Loop_Start       : Unsigned_32    := 0;
      Loop_End         : Unsigned_32    := 0;
      Loop_Count       : Unsigned_32    := 1;
      Loop_Gate_Rank   : Unsigned_32    := 0;
      Token_Embd_Norm  : MVK_Tensor_Desc;
      Output_Norm      : MVK_Tensor_Desc;
      Output_Res_Query : MVK_Tensor_Desc;
      Output_Proj      : MVK_Tensor_Desc;
      Layers           : System.Address := System.Null_Address;
      Loop_Layers      : System.Address := System.Null_Address;
   end record with Convention => C;

   function C_Init (Render_Handle : CuBit.Handles.C_ABI.C_Endpoint) return Integer_32
     with Import, Convention => C, External_Name => "models_vk_init";

   function C_Backend_Kind return Unsigned_32
     with Import, Convention => C, External_Name => "models_vk_backend_kind";

   procedure C_Device_Name (Out_Buf : System.Address; Max_Len : Unsigned_32)
     with Import, Convention => C, External_Name => "models_vk_device_name";

   function C_VRAM_Budget_MiB return Unsigned_64
     with Import, Convention => C, External_Name => "models_vk_vram_budget_mib";

   function C_Health return Integer_32
     with Import, Convention => C, External_Name => "models_vk_health";

   function C_Upload_Model (Desc : access constant MVK_Model_Desc) return Integer_32
     with Import, Convention => C, External_Name => "models_vk_upload_model";

   function C_Upload_Inkling2 (Desc : access constant MVK_Ink_Model_Desc) return Integer_32
     with Import, Convention => C, External_Name => "models_vk_upload_inkling2";

   function C_Forward_Inkling2_Token
     (X_Embed        : System.Address;
      Pos            : Unsigned_32;
      Compute_Logits : Unsigned_32;
      Out_Argmax     : access Unsigned_32) return Integer_32
     with Import, Convention => C, External_Name => "models_vk_forward_inkling2_token";

   function C_Forward_Inkling2_Tokens
     (X_Embeds            : System.Address;
      Count               : Unsigned_32;
      Start_Pos           : Unsigned_32;
      Compute_Last_Logits : Unsigned_32;
      Out_Argmax          : access Unsigned_32) return Integer_32
     with Import, Convention => C, External_Name => "models_vk_forward_inkling2_tokens";

   procedure C_Unload_Model
     with Import, Convention => C, External_Name => "models_vk_unload_model";

   function C_Forward_Token
     (X_Embed        : System.Address;
      Pos            : Unsigned_32;
      Compute_Logits : Unsigned_32;
      Out_Argmax     : access Unsigned_32) return Integer_32
     with Import, Convention => C, External_Name => "models_vk_forward_token";

   function C_Forward_Tokens
     (X_Embeds            : System.Address;
      Count               : Unsigned_32;
      Start_Pos           : Unsigned_32;
      Compute_Last_Logits : Unsigned_32;
      Out_Argmax          : access Unsigned_32) return Integer_32
     with Import, Convention => C, External_Name => "models_vk_forward_tokens";

   function C_Read_Logits
     (Out_Logits : System.Address;
      Vocab_Size : Unsigned_32) return Integer_32
     with Import, Convention => C, External_Name => "models_vk_read_logits";

   function C_Zeroize_And_Scrub return Integer_32
     with Import, Convention => C, External_Name => "models_vk_zeroize_and_scrub";

   function C_Start_Worker
     (Entry_Point : Worker_Entry_Proc;
      Arg         : Unsigned_64) return Integer_32
     with Import, Convention => C, External_Name => "models_vk_start_worker";

   procedure C_Shutdown
     with Import, Convention => C, External_Name => "models_vk_shutdown";

   --  Module state (serialized by Models_Async_Worker + main thread init).
   Render_Ep     : H.Endpoint := H.No_Endpoint;
   Dev_Ready     : Boolean := False;
   Mod_Ready     : Boolean := False;
   Quarantined   : Boolean := False;
   Lease_Capable : Boolean := False;
   Lease         : GS.Lease_State := GS.Initial_Lease;
   Dev_Name_Buf  : String (1 .. 128) := [others => ' '];
   Dev_Name_Len  : Natural := 0;
   Layer_Descs   : MVK_Layer_Array;
   Ink_Layers    : MVK_Ink_Layer_Array;
   Ink_Loops     : MVK_Ink_Loop_Array;

   function To_MVK_QType (Q : G.GGML_Quant_Type) return Unsigned_32 is
   begin
      case Q is
         when G.Quant_F32  => return MVK_QT_F32;
         when G.Quant_F16  => return MVK_QT_F16;
         when G.Quant_Q4_0 => return MVK_QT_Q4_0;
         when G.Quant_Q5_0 => return MVK_QT_Q5_0;
         when G.Quant_Q8_0 => return MVK_QT_Q8_0;
         when G.Quant_Q4_K => return MVK_QT_Q4_K;
         when G.Quant_Q6_K => return MVK_QT_Q6_K;
         when others       => return MVK_QT_UNSUP;
      end case;
   end To_MVK_QType;

   function Make_Tensor
     (Weights_Addr : System.Address;
      T            : G.Tensor_Info;
      Rows         : Natural;
      Cols         : Natural) return MVK_Tensor_Desc
   is
   begin
      return
        (Data  => Weights_Addr + Storage_Offset (T.Abs_Offset),
         Bytes => Unsigned_64 (T.Byte_Size),
         QType => To_MVK_QType (T.Quant),
         Rows  => Unsigned_32 (Rows),
         Cols  => Unsigned_32 (Cols));
   end Make_Tensor;

   procedure Call_Exclusive_Lease
     (Subop   : Unsigned_64;
      Flags   : Unsigned_64;
      OK      : out Boolean;
      Status  : out Unsigned_64;
      Word1   : out Unsigned_64)
   is
      Expected : constant MessageTag :=
        (label => Op_Exclusive_Lease, length => 4, protocol => 0, ipc => <>, reserved => 0);
      Msg : Message := NULL_MESSAGE;
      Ret : MessageTag;
   begin
      OK     := False;
      Status := 1;
      Word1  := 0;
      if not H.Valid (Render_Ep) then
         return;
      end if;
      Msg.tag   := Expected;
      Msg.words := [Subop, Flags, 0, 0];
      Ret := HIPC.Call
        (Render_Ep, Msg, CuBit.Deadlines.Kernel_Word (CuBit.Deadlines.Clock.After (2_500)));
      if Ret.label /= Op_Exclusive_Lease or else Ret.length < 2 then
         return;
      end if;
      Status := Msg.words (0);
      Word1  := Msg.words (1);
      OK     := (Status = 0);
   end Call_Exclusive_Lease;

   procedure Refresh_Device_Name is
      Raw : array (1 .. 128) of Interfaces.C.char := [others => Interfaces.C.nul];
   begin
      C_Device_Name (Raw (1)'Address, 128);
      Dev_Name_Len := 0;
      Dev_Name_Buf := [others => ' '];
      for I in Raw'Range loop
         exit when Raw (I) = Interfaces.C.nul;
         Dev_Name_Len := Dev_Name_Len + 1;
         Dev_Name_Buf (Dev_Name_Len) := Character'Val (Interfaces.C.char'Pos (Raw (I)));
      end loop;
   end Refresh_Device_Name;

   procedure Init (Render : H.Endpoint) is
      RC         : Integer_32;
      Q_OK       : Boolean;
      Q_St, Q_W1 : Unsigned_64;
   begin
      if Dev_Ready or else not H.Valid (Render) then
         return;
      end if;
      Render_Ep := Render;
      RC        := C_Init (CuBit.Handles.C_ABI.To_C (Render));
      if RC /= MVK_OK then
         CuBit.Log.Info
           ("models: Vulkan GPU init skipped/unavailable (rc=" & Integer_32'Image (RC) & "); using CPU");
         Render_Ep := H.No_Endpoint;
         return;
      end if;

      Dev_Ready   := True;
      Quarantined := False;
      Lease       := GS.Initial_Lease;
      Refresh_Device_Name;

      Call_Exclusive_Lease (Lease_Subop_Query, 0, Q_OK, Q_St, Q_W1);
      pragma Unreferenced (Q_St, Q_W1);
      Lease_Capable := Q_OK;

      CuBit.Log.Info
        ("models: Vulkan GPU ready: " & Device_Name &
         " backend=" & Backend_Tag &
         " budget=" & Natural'Image (VRAM_Budget_MiB) & " MiB" &
         " exclusive_lease=" & Boolean'Image (Lease_Capable));
   end Init;

   function Device_Ready return Boolean is
     (Dev_Ready and then not Quarantined);

   function Model_Ready return Boolean is
     (Dev_Ready and then Mod_Ready and then not Quarantined);

   function Exclusive_Lease_Capable return Boolean is
     (Lease_Capable);

   function Active_Backend return GPU_Backend_Kind is
   begin
      if not Device_Ready then
         return Backend_None;
      end if;
      case C_Backend_Kind is
         when 1 => return Backend_Vulkan_ANV;
         when 2 => return Backend_Vulkan_RADV;
         when 3 => return Backend_Vulkan_Venus;
         when others => return Backend_None;
      end case;
   end Active_Backend;

   function Backend_Tag return String is
   begin
      case Active_Backend is
         when Backend_Vulkan_ANV   => return "vulkan-anv";
         when Backend_Vulkan_RADV  => return "vulkan-radv";
         when Backend_Vulkan_Venus => return "vulkan-venus";
         when Backend_None         => return "cpu";
      end case;
   end Backend_Tag;

   function Device_Name return String is
     (if Dev_Name_Len > 0 then Dev_Name_Buf (1 .. Dev_Name_Len) else "none");

   function VRAM_Budget_MiB return Natural is
      B : constant Unsigned_64 := C_VRAM_Budget_MiB;
   begin
      return Natural (Unsigned_64'Min (B, Unsigned_64 (Natural'Last)));
   end VRAM_Budget_MiB;

   procedure Upload_Model
     (Model : TC.Compiled_Model;
      OK    : out Boolean)
   is
      Desc : aliased MVK_Model_Desc;
      RC   : Integer_32;
   begin
      OK := False;
      Mod_Ready := False;
      if not Device_Ready or else not Model.Ready then
         return;
      end if;
      if Model.N_Layers = 0 or else Model.N_Layers > 128 then
         return;
      end if;

      Desc :=
        (Dim           => Unsigned_32 (Model.Dim),
         Q_Dim         => Unsigned_32 (Model.Q_Dim),
         N_Layers      => Unsigned_32 (Model.N_Layers),
         N_Heads       => Unsigned_32 (Model.N_Heads),
         N_KV_Heads    => Unsigned_32 (Model.N_KV_Heads),
         Head_Size     => Unsigned_32 (Model.Head_Size),
         KV_Dim        => Unsigned_32 (Model.KV_Dim),
         KV_Mul        => Unsigned_32 (Model.KV_Mul),
         Hidden_Dim    => Unsigned_32 (Model.Hidden_Dim),
         Vocab_Size    => Unsigned_32 (Model.Vocab_Size),
         Max_Ctx       => Unsigned_32 (Model.Max_Ctx),
         RMS_Eps       => Model.RMS_Eps,
         Use_Neox_Rope => (if Model.Use_Neox_Rope then 1 else 0),
         Rope_Cos      => Model.Rope_Cos (0)'Address,
         Rope_Sin      => Model.Rope_Sin (0)'Address,
         Output_Norm   => Make_Tensor (Model.Weights_Addr, Model.Output_Norm, 1, Model.Dim),
         Output_Proj   => Make_Tensor (Model.Weights_Addr, Model.Output_Proj,
                                       Model.Vocab_Size, Model.Dim),
         Layers        => Layer_Descs (0)'Address);

      for L in 0 .. Model.N_Layers - 1 loop
         declare
            LT : TC.Layer_Tensors renames Model.Layers (L);
         begin
            Layer_Descs (L) :=
              (Attn_Norm   => Make_Tensor (Model.Weights_Addr, LT.Attn_Norm, 1, Model.Dim),
               Attn_Q      => Make_Tensor (Model.Weights_Addr, LT.Attn_Q, Model.Q_Dim, Model.Dim),
               Attn_K      => Make_Tensor (Model.Weights_Addr, LT.Attn_K, Model.KV_Dim, Model.Dim),
               Attn_V      => Make_Tensor (Model.Weights_Addr, LT.Attn_V, Model.KV_Dim, Model.Dim),
               Attn_Q_Bias => (if LT.Has_Q_Bias
                               then Make_Tensor (Model.Weights_Addr, LT.Attn_Q_Bias, 1, Model.Q_Dim)
                               else (others => <>)),
               Attn_K_Bias => (if LT.Has_K_Bias
                               then Make_Tensor (Model.Weights_Addr, LT.Attn_K_Bias, 1, Model.KV_Dim)
                               else (others => <>)),
               Attn_V_Bias => (if LT.Has_V_Bias
                               then Make_Tensor (Model.Weights_Addr, LT.Attn_V_Bias, 1, Model.KV_Dim)
                               else (others => <>)),
               Attn_Q_Norm => (if LT.Has_Q_Norm
                               then Make_Tensor (Model.Weights_Addr, LT.Attn_Q_Norm, 1, Model.Head_Size)
                               else (others => <>)),
               Attn_K_Norm => (if LT.Has_K_Norm
                               then Make_Tensor (Model.Weights_Addr, LT.Attn_K_Norm, 1, Model.Head_Size)
                               else (others => <>)),
               Attn_Output => Make_Tensor (Model.Weights_Addr, LT.Attn_Output, Model.Dim, Model.Q_Dim),
               FFN_Norm    => Make_Tensor (Model.Weights_Addr, LT.FFN_Norm, 1, Model.Dim),
               FFN_Gate    => Make_Tensor (Model.Weights_Addr, LT.FFN_Gate, Model.Hidden_Dim, Model.Dim),
               FFN_Up      => Make_Tensor (Model.Weights_Addr, LT.FFN_Up, Model.Hidden_Dim, Model.Dim),
               FFN_Down    => Make_Tensor (Model.Weights_Addr, LT.FFN_Down, Model.Dim, Model.Hidden_Dim));
         end;
      end loop;

      RC := C_Upload_Model (Desc'Unchecked_Access);
      if RC = MVK_OK then
         Mod_Ready := True;
         OK        := True;
         CuBit.Log.Info
           ("models: uploaded GGUF weights to Vulkan GPU (" & Backend_Tag &
            ", layers=" & Natural'Image (Model.N_Layers) &
            ", dim=" & Natural'Image (Model.Dim) & ")");
      else
         CuBit.Log.Info
           ("models: Vulkan GPU model upload skipped (rc=" & Integer_32'Image (RC) &
            "); falling back to CPU");
      end if;
   end Upload_Model;

   procedure Upload_Inkling2
     (Model : I2.Compiled_Model;
      OK    : out Boolean)
   is
      Desc : aliased MVK_Ink_Model_Desc;
      RC   : Integer_32;
   begin
      OK := False;
      Mod_Ready := False;
      if not Device_Ready or else not Model.Ready then
         return;
      end if;
      if Model.N_Phys = 0 or else Model.N_Phys > 64 then
         return;
      end if;

      Desc :=
        (Dim              => Unsigned_32 (Model.Dim),
         N_Phys           => Unsigned_32 (Model.N_Phys),
         N_Slots          => Unsigned_32 (Model.N_Slots),
         N_Heads          => Unsigned_32 (Model.N_Heads),
         N_KV_Heads       => Unsigned_32 (Model.N_KV_Heads),
         Head_Size        => Unsigned_32 (Model.Head_Size),
         Q_Dim            => Unsigned_32 (Model.Q_Dim),
         KV_Dim           => Unsigned_32 (Model.KV_Dim),
         KV_Mul           => Unsigned_32 (Model.KV_Mul),
         Vocab_Unpadded   => Unsigned_32 (Model.Vocab_Unpadded),
         Max_Ctx          => Unsigned_32 (Model.Max_Ctx),
         Expert_Count     => Unsigned_32 (Model.Expert_Count),
         Expert_Used      => Unsigned_32 (Model.Expert_Used),
         Expert_FFN       => Unsigned_32 (Model.Expert_FFN),
         Expert_W_Scale   => Model.Expert_W_Scale,
         Situ_Beta        => Model.Situ_Beta,
         Situ_Linear_Beta => Model.Situ_Linear_Beta,
         Final_Logit_Cap  => Model.Final_Logit_Cap,
         RMS_Eps          => Model.RMS_Eps,
         SWA_Window       => Unsigned_32 (Model.SWA_Window),
         L_Cache          => Unsigned_32 (Model.L_Cache),
         Block_Size       => Unsigned_32 (Model.Block_Size),
         Rel_Length       => Unsigned_32 (Model.Rel_Length),
         Rel_Extent       => Unsigned_32 (Model.Rel_Extent),
         QK_Clip          => Model.QK_Clip,
         Rel_Clip         => Model.Rel_Clip,
         Log_Scale_Floor  => Unsigned_32 (Model.Log_Scale_Floor),
         Log_Scale_Alpha  => Model.Log_Scale_Alpha,
         Loop_Start       => Unsigned_32 (Model.Loop_Start),
         Loop_End         => Unsigned_32 (Model.Loop_End),
         Loop_Count       => Unsigned_32 (Model.Loop_Count),
         Loop_Gate_Rank   => Unsigned_32 (Model.Loop_Gate_Rank),
         Token_Embd_Norm  => Make_Tensor (Model.Weights_Addr, Model.Token_Embd_Norm, 1, Model.Dim),
         Output_Norm      => Make_Tensor (Model.Weights_Addr, Model.Output_Norm, 1, Model.Dim),
         Output_Res_Query => Make_Tensor (Model.Weights_Addr, Model.Output_Res_Query, 1, Model.Dim),
         Output_Proj      => Make_Tensor (Model.Weights_Addr, Model.Output_Proj, Model.Vocab_Unpadded, Model.Dim),
         Layers           => Ink_Layers (0)'Address,
         Loop_Layers      => (if Model.Loop_Count >= 2 then Ink_Loops (0)'Address else System.Null_Address));

      for I in 0 .. Model.N_Phys - 1 loop
         declare
            L : I2.Layer_Tensors renames Model.Layers (I);
         begin
            Ink_Layers (I) :=
              (Is_SWA           => (if L.Is_SWA then 1 else 0),
               Has_Attn_Res     => (if L.Has_Attn_Res then 1 else 0),
               Attn_Norm        => (if L.Is_SWA then Make_Tensor (Model.Weights_Addr, L.Attn_Norm, 1, Model.Dim) else (others => <>)),
               Attn_Q_Inp_Norm  => (if not L.Is_SWA then Make_Tensor (Model.Weights_Addr, L.Attn_Q_Inp_Norm, 1, Model.Dim) else (others => <>)),
               Attn_K_Inp_Norm  => (if not L.Is_SWA then Make_Tensor (Model.Weights_Addr, L.Attn_K_Inp_Norm, 1, Model.Dim) else (others => <>)),
               Attn_V_Inp_Norm  => (if not L.Is_SWA then Make_Tensor (Model.Weights_Addr, L.Attn_V_Inp_Norm, 1, Model.Dim) else (others => <>)),
               Attn_K_Conv_Proj => (if not L.Is_SWA then Make_Tensor (Model.Weights_Addr, L.Attn_K_Conv_Proj, Model.L_Cache * Model.N_KV_Heads, Model.Dim) else (others => <>)),
               Attn_V_Conv_Proj => (if not L.Is_SWA then Make_Tensor (Model.Weights_Addr, L.Attn_V_Conv_Proj, Model.L_Cache * Model.N_KV_Heads, Model.Dim) else (others => <>)),
               Attn_Res_Query   => (if L.Has_Attn_Res then Make_Tensor (Model.Weights_Addr, L.Attn_Res_Query, (if L.Is_SWA then 1 else 3), Model.Dim) else (others => <>)),
               Attn_Q           => Make_Tensor (Model.Weights_Addr, L.Attn_Q, Model.Q_Dim, Model.Dim),
               Attn_K           => Make_Tensor (Model.Weights_Addr, L.Attn_K, Model.KV_Dim, Model.Dim),
               Attn_V           => Make_Tensor (Model.Weights_Addr, L.Attn_V, Model.KV_Dim, Model.Dim),
               Attn_Output      => Make_Tensor (Model.Weights_Addr, L.Attn_Output, Model.Dim, Model.Q_Dim),
               Attn_Gate        => Make_Tensor (Model.Weights_Addr, L.Attn_Gate, Model.Q_Dim, Model.Dim),
               Attn_Q_Clip      => Make_Tensor (Model.Weights_Addr, L.Attn_Q_Clip, Model.N_Heads, Model.Head_Size),
               Attn_Sink_Proj   => Make_Tensor (Model.Weights_Addr, L.Attn_Sink_Proj, Model.N_Heads, Model.Dim),
               Attn_Rel         => Make_Tensor (Model.Weights_Addr, L.Attn_Rel, Model.N_Heads * Model.Rel_Length, Model.Dim),
               Attn_Rel_Bias    => Make_Tensor (Model.Weights_Addr, L.Attn_Rel_Bias, (if L.Is_SWA then Model.SWA_Window else Model.Rel_Extent), Model.Rel_Length),
               Attn_Rel_Clip    => Make_Tensor (Model.Weights_Addr, L.Attn_Rel_Clip, Model.N_Heads, Model.Rel_Length),
               Attn_K_Conv      => Make_Tensor (Model.Weights_Addr, L.Attn_K_Conv, Model.KV_Dim, Model.L_Cache),
               Attn_V_Conv      => Make_Tensor (Model.Weights_Addr, L.Attn_V_Conv, Model.KV_Dim, Model.L_Cache),
               Attn_Post_Conv   => Make_Tensor (Model.Weights_Addr, L.Attn_Post_Conv, Model.Dim, Model.L_Cache),
               FFN_Res_Query    => Make_Tensor (Model.Weights_Addr, L.FFN_Res_Query, 1, Model.Dim),
               FFN_Norm         => Make_Tensor (Model.Weights_Addr, L.FFN_Norm, 1, Model.Dim),
               FFN_Gate_Inp     => Make_Tensor (Model.Weights_Addr, L.FFN_Gate_Inp, Model.Expert_Count, Model.Dim),
               Exp_Probs_B      => (if L.Has_Exp_Probs_B then Make_Tensor (Model.Weights_Addr, L.Exp_Probs_B, 1, Model.Expert_Count) else (others => <>)),
               FFN_Gate_Up_Exps => Make_Tensor (Model.Weights_Addr, L.FFN_Gate_Up_Exps, 2 * Model.Expert_FFN, Model.Dim),
               FFN_Down_Exps    => Make_Tensor (Model.Weights_Addr, L.FFN_Down_Exps, Model.Dim, Model.Expert_FFN),
               FFN_Post_Conv    => Make_Tensor (Model.Weights_Addr, L.FFN_Post_Conv, Model.Dim, Model.L_Cache));
         end;
      end loop;

      if Model.Loop_Count >= 2 then
         for Lp in 0 .. (Model.Loop_End - Model.Loop_Start) - 1 loop
            declare
               LL : I2.Loop_Layer_Tensors renames Model.Loop_Layers (Lp);
            begin
               Ink_Loops (Lp).Msg_Query := Make_Tensor (Model.Weights_Addr, LL.Msg_Query, 4, Model.Dim);
               for C in 0 .. 3 loop
                  Ink_Loops (Lp).Ctrl (C) :=
                    (Down   => Make_Tensor (Model.Weights_Addr, LL.Ctrl (C).Down, Model.Loop_Gate_Rank, 2 * Model.Dim),
                     Gain   => Make_Tensor (Model.Weights_Addr, LL.Ctrl (C).Gain, Model.Dim, Model.Loop_Gate_Rank),
                     Forget => Make_Tensor (Model.Weights_Addr, LL.Ctrl (C).Forget, Model.Dim, Model.Loop_Gate_Rank));
               end loop;
            end;
         end loop;
      end if;

      RC := C_Upload_Inkling2 (Desc'Unchecked_Access);
      if RC = MVK_OK then
         Mod_Ready := True;
         OK        := True;
         CuBit.Log.Info
           ("models: uploaded Inkling2 MoE weights to Vulkan GPU (" & Backend_Tag &
            ", phys=" & Natural'Image (Model.N_Phys) &
            ", slots=" & Natural'Image (Model.N_Slots) &
            ", experts=" & Natural'Image (Model.Expert_Count) & ")");
      else
         CuBit.Log.Info
           ("models: Vulkan GPU Inkling2 upload skipped (rc=" & Integer_32'Image (RC) &
            "); falling back to CPU");
      end if;
   end Upload_Inkling2;

   procedure Unload_Model is
   begin
      if Dev_Ready then
         C_Unload_Model;
      end if;
      Mod_Ready := False;
   end Unload_Model;

   procedure Begin_Inference
     (Mode_Shielded : Boolean;
      Mode_Out      : out GS.GPU_Access_Mode)
   is
      Plan : GS.Execution_Plan;
   begin
      if Dev_Ready and then not Quarantined then
         if C_Health /= MVK_OK then
            Quarantined := True;
            GS.Record_Fault (Lease);
         end if;
      end if;

      Plan := GS.Plan_Execution
        ((GPU_Device_Ready        => Dev_Ready,
          Model_On_GPU            => Mod_Ready,
          GPU_Quarantined         => Quarantined,
          Mode_Shielded           => Mode_Shielded,
          Exclusive_Lease_Capable => Lease_Capable));

      if Plan.Need_Exclusive_Lease and then Lease.Phase = GS.Phase_Idle then
         declare
            Acq_OK       : Boolean;
            Acq_St, TokW : Unsigned_64;
            Token        : GS.Exclusive_Lease_Token;
         begin
            Call_Exclusive_Lease (Lease_Subop_Acquire, 1, Acq_OK, Acq_St, TokW);
            pragma Unreferenced (Acq_St);
            Token := GS.Exclusive_Lease_Token (TokW);
            if Acq_OK and then Token /= GS.No_Lease_Token then
               GS.Record_Lease_Acquired (Lease, Token);
               CuBit.Log.Info
                 ("models: gpu-shield exclusive lease acquired token=" &
                  Unsigned_64'Image (Unsigned_64 (Token)));
            else
               CuBit.Log.Warning
                 ("models: gpu-shield exclusive lease refused; failing closed to CPU");
            end if;
         end;
      end if;

      Mode_Out := GS.Commit_Execution (Plan, Lease);
   end Begin_Inference;

   procedure Forward_Token
     (Model          : TC.Compiled_Model;
      Sess           : in out TC.Runtime_Session;
      Token          : Natural;
      Pos            : Natural;
      Compute_Logits : Boolean;
      Argmax_Token   : out Natural;
      OK             : out Boolean)
   is
      Data       : Models.Byte_Array (0 .. Model.Weights_Len - 1)
        with Import, Address => Model.Weights_Addr;
      Emb_Stride : constant QK.Row_Stride_Bytes := QK.Row_Byte_Stride (Model.Token_Embd.Quant, Model.Dim);
      Argmax_U32 : aliased Unsigned_32 := 0;
      RC         : Integer_32;
   begin
      Argmax_Token := 0;
      OK           := False;
      if not Model_Ready or else Pos >= Model.Max_Ctx then
         return;
      end if;
      if Pos + 1 > Sess.High_Water_Pos then
         Sess.High_Water_Pos := Pos + 1;
      end if;

      --  Dequantize single token embedding row on CPU into Sess.X.
      QK.Read_Row
        (Data,
         Model.Token_Embd.Abs_Offset + Models.Byte_Offset (Token) * Emb_Stride,
         Model.Token_Embd.Quant,
         Model.Dim,
         Sess.X.all);

      RC := C_Forward_Token
        (X_Embed        => Sess.X (0)'Address,
         Pos            => Unsigned_32 (Pos),
         Compute_Logits => (if Compute_Logits then 1 else 0),
         Out_Argmax     => Argmax_U32'Unchecked_Access);
      if RC /= MVK_OK then
         Quarantined := True;
         CuBit.Log.Warning
           ("models: Vulkan GPU forward failed (rc=" & Integer_32'Image (RC) &
            "); quarantining GPU and falling back to CPU");
         return;
      end if;

      if Compute_Logits then
         Argmax_Token := Natural (Argmax_U32);
      end if;
      OK := True;
   end Forward_Token;

   procedure Forward_Tokens
     (Model               : TC.Compiled_Model;
      Sess                : in out TC.Runtime_Session;
      Tokens              : TC.Token_Id_Array;
      Start_Pos           : Natural;
      Compute_Last_Logits : Boolean;
      Argmax_Token        : out Natural;
      OK                  : out Boolean)
   is
      Data       : Models.Byte_Array (0 .. Model.Weights_Len - 1)
        with Import, Address => Model.Weights_Addr;
      Dim        : constant Natural := Model.Dim;
      Emb_Stride : constant QK.Row_Stride_Bytes := QK.Row_Byte_Stride (Model.Token_Embd.Quant, Dim);
      Total      : constant Natural := Tokens'Length;
      Offset     : Natural := 0;
      Argmax_U32 : aliased Unsigned_32 := 0;
      RC         : Integer_32;
   begin
      Argmax_Token := 0;
      OK           := False;
      if not Model_Ready or else Total = 0 or else Start_Pos + Total > Model.Max_Ctx then
         return;
      end if;
      if Start_Pos + Total > Sess.High_Water_Pos then
         Sess.High_Water_Pos := Start_Pos + Total;
      end if;

      while Offset < Total loop
         declare
            Max_Chunk : constant Natural := Natural'Max (1, Sess.BX'Length / Dim);
            Chunk_N   : constant Natural := Natural'Min (Max_Chunk, Total - Offset);
            Is_Last   : constant Boolean := (Offset + Chunk_N = Total);
         begin
            for I in 0 .. Chunk_N - 1 loop
               declare
                  Tok_Id : constant Natural := Tokens (Tokens'First + Offset + I);
               begin
                  QK.Read_Row
                    (Data,
                     Model.Token_Embd.Abs_Offset + Models.Byte_Offset (Tok_Id) * Emb_Stride,
                     Model.Token_Embd.Quant,
                     Dim,
                     Sess.BX.all,
                     I * Dim);
               end;
            end loop;

            RC := C_Forward_Tokens
              (X_Embeds            => Sess.BX (0)'Address,
               Count               => Unsigned_32 (Chunk_N),
               Start_Pos           => Unsigned_32 (Start_Pos + Offset),
               Compute_Last_Logits => (if Is_Last and then Compute_Last_Logits then 1 else 0),
               Out_Argmax          => Argmax_U32'Unchecked_Access);
            if RC /= MVK_OK then
               Quarantined := True;
               CuBit.Log.Warning
                 ("models: Vulkan GPU batched prefill failed (rc=" & Integer_32'Image (RC) &
                  "); quarantining GPU and falling back to CPU");
               return;
            end if;
            Offset := Offset + Chunk_N;
         end;
      end loop;

      if Compute_Last_Logits then
         Argmax_Token := Natural (Argmax_U32);
      end if;
      OK := True;
   end Forward_Tokens;

   procedure Forward_Inkling2_Token
     (Model          : I2.Compiled_Model;
      Sess           : in out I2.Runtime_Session;
      Token          : Natural;
      Pos            : Natural;
      Compute_Logits : Boolean;
      Argmax_Token   : out Natural;
      OK             : out Boolean)
   is
      Data       : Models.Byte_Array (0 .. Model.Weights_Len - 1)
        with Import, Address => Model.Weights_Addr;
      Emb_Stride : constant QK.Row_Stride_Bytes := QK.Row_Byte_Stride (Model.Token_Embd.Quant, Model.Dim);
      Argmax_U32 : aliased Unsigned_32 := 0;
      RC         : Integer_32;
   begin
      Argmax_Token := 0;
      OK           := False;
      if not Model_Ready or else Pos >= Model.Max_Ctx then
         return;
      end if;
      if Pos + 1 > Sess.High_Water_Pos then
         Sess.High_Water_Pos := Pos + 1;
      end if;

      QK.Read_Row
        (Data,
         Model.Token_Embd.Abs_Offset + Models.Byte_Offset (Token) * Emb_Stride,
         Model.Token_Embd.Quant,
         Model.Dim,
         Sess.Cur.all);

      RC := C_Forward_Inkling2_Token
        (X_Embed        => Sess.Cur (0)'Address,
         Pos            => Unsigned_32 (Pos),
         Compute_Logits => (if Compute_Logits then 1 else 0),
         Out_Argmax     => Argmax_U32'Unchecked_Access);
      if RC /= MVK_OK then
         Quarantined := True;
         CuBit.Log.Warning
           ("models: Vulkan GPU Inkling2 forward failed (rc=" & Integer_32'Image (RC) &
            "); quarantining GPU");
         return;
      end if;

      if Compute_Logits then
         Argmax_Token := Natural (Argmax_U32);
      end if;
      OK := True;
   end Forward_Inkling2_Token;

   procedure Forward_Inkling2_Tokens
     (Model               : I2.Compiled_Model;
      Sess                : in out I2.Runtime_Session;
      Tokens              : I2.Token_Id_Array;
      Start_Pos           : Natural;
      Compute_Last_Logits : Boolean;
      Argmax_Token        : out Natural;
      OK                  : out Boolean)
   is
      N : constant Natural := Tokens'Length;
   begin
      Argmax_Token := 0;
      OK           := False;
      if not Model_Ready or else N = 0 or else Start_Pos + N > Model.Max_Ctx then
         return;
      end if;
      if N = 1 then
         Forward_Inkling2_Token
           (Model, Sess, Tokens (Tokens'First), Start_Pos, Compute_Last_Logits, Argmax_Token, OK);
         return;
      end if;
      if Start_Pos + N > Sess.High_Water_Pos then
         Sess.High_Water_Pos := Start_Pos + N;
      end if;

      declare
         Data       : Models.Byte_Array (0 .. Model.Weights_Len - 1)
           with Import, Address => Model.Weights_Addr;
         Dim        : constant Positive := Model.Dim;
         Emb_Stride : constant QK.Row_Stride_Bytes := QK.Row_Byte_Stride (Model.Token_Embd.Quant, Dim);
         Chunk_Max  : constant := 32;
         Embeds     : QK.Float_Array (0 .. Chunk_Max * Dim - 1);
         Argmax_U32 : aliased Unsigned_32 := 0;
         Off        : Natural := 0;
         RC         : Integer_32;
      begin
         while Off < N loop
            declare
               Chunk   : constant Positive := Natural'Min (Chunk_Max, N - Off);
               Is_Last : constant Boolean  := (Off + Chunk = N);
            begin
               for T in 0 .. Chunk - 1 loop
                  QK.Read_Row
                    (Data,
                     Model.Token_Embd.Abs_Offset
                       + Models.Byte_Offset (Tokens (Tokens'First + Off + T)) * Emb_Stride,
                     Model.Token_Embd.Quant,
                     Dim,
                     Embeds,
                     Out_Off => T * Dim);
               end loop;

               RC := C_Forward_Inkling2_Tokens
                 (X_Embeds            => Embeds (0)'Address,
                  Count               => Unsigned_32 (Chunk),
                  Start_Pos           => Unsigned_32 (Start_Pos + Off),
                  Compute_Last_Logits => (if Is_Last and then Compute_Last_Logits then 1 else 0),
                  Out_Argmax          => Argmax_U32'Unchecked_Access);
               if RC /= MVK_OK then
                  Quarantined := True;
                  CuBit.Log.Warning
                    ("models: Vulkan GPU Inkling2 batched prefill failed (rc=" &
                     Integer_32'Image (RC) & "); quarantining GPU");
                  return;
               end if;
               Off := Off + Chunk;
            end;
         end loop;

         if Compute_Last_Logits then
            Argmax_Token := Natural (Argmax_U32);
         end if;
         OK := True;
      end;
   end Forward_Inkling2_Tokens;

   procedure Read_Logits
     (Model : TC.Compiled_Model;
      Sess  : in out TC.Runtime_Session;
      OK    : out Boolean)
   is
      RC : Integer_32;
   begin
      OK := False;
      if not Model_Ready then
         return;
      end if;
      RC := C_Read_Logits (Sess.Logits (0)'Address, Unsigned_32 (Model.Vocab_Size));
      if RC /= MVK_OK then
         Quarantined := True;
         return;
      end if;
      OK := True;
   end Read_Logits;

   procedure Read_Inkling2_Logits
     (Model : I2.Compiled_Model;
      Sess  : in out I2.Runtime_Session;
      OK    : out Boolean)
   is
      RC : Integer_32;
   begin
      OK := False;
      if not Model_Ready then
         return;
      end if;
      RC := C_Read_Logits (Sess.Logits (0)'Address, Unsigned_32 (Model.Vocab_Unpadded));
      if RC /= MVK_OK then
         Quarantined := True;
         return;
      end if;
      OK := True;
   end Read_Inkling2_Logits;

   procedure End_Inference
     (Active_Mode   : GS.GPU_Access_Mode;
      Force_Zeroize : Boolean;
      Scrubbed      : out Boolean)
   is
      RC : Integer_32 := MVK_OK;
   begin
      Scrubbed := False;
      if Active_Mode = GS.Exclusive_Shielded_GPU then
         --  SPARK-enforced order: MUST complete LDS + VRAM/KV scrub before releasing lease!
         if Dev_Ready and then not Quarantined then
            RC := C_Zeroize_And_Scrub;
            if RC = MVK_OK then
               Scrubbed := True;
            else
               Quarantined := True;
            end if;
         end if;
         if Lease.Phase = GS.Phase_Lease_Held then
            GS.Record_Scrub_Completed (Lease);
            declare
               Rel_OK     : Boolean;
               Rel_St, W1 : Unsigned_64;
            begin
               Call_Exclusive_Lease (Lease_Subop_Release, 0, Rel_OK, Rel_St, W1);
               if not Rel_OK then
                  CuBit.Log.Warning
                    ("models: gpu-shield lease release status=" & Unsigned_64'Image (Rel_St) &
                     " tok=" & Unsigned_64'Image (W1));
               end if;
            end;
            GS.Record_Lease_Released (Lease);
            CuBit.Log.Info
              ("models: gpu-shield lds+vram scrubbed=" & Boolean'Image (Scrubbed) &
               " lease released");
         end if;
      elsif Active_Mode = GS.Shared_GPU and then Force_Zeroize then
         if Dev_Ready and then not Quarantined then
            RC := C_Zeroize_And_Scrub;
            if RC = MVK_OK then
               Scrubbed := True;
            else
               Quarantined := True;
            end if;
         end if;
      end if;
   end End_Inference;

   procedure Start_Worker_Thread
     (Entry_Point : Worker_Entry_Proc;
      Arg         : Interfaces.Unsigned_64;
      Started     : out Boolean)
   is
   begin
      Started := (C_Start_Worker (Entry_Point, Arg) = MVK_OK);
   end Start_Worker_Thread;

   procedure Shutdown is
   begin
      if Lease.Phase = GS.Phase_Lease_Held then
         declare
            Dummy : Boolean;
         begin
            End_Inference (GS.Exclusive_Shielded_GPU, True, Dummy);
            if not Dummy then
               CuBit.Log.Warning ("models: gpu-shield shutdown scrub incomplete");
            end if;
         end;
      end if;
      if Dev_Ready then
         C_Shutdown;
      end if;
      Dev_Ready     := False;
      Mod_Ready     := False;
      Lease_Capable := False;
      Render_Ep     := H.No_Endpoint;
   end Shutdown;

end Models_GPU_Backend;
