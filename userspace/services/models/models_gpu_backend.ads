-------------------------------------------------------------------------------
--  CuBit models.svc — Vulkan GPU Compute & Exclusive Shielding Backend
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Strongly-typed Ada bridge over models_vk_compute.c (Mesa Venus / RADV / ANV),
--  CuBit GPU driver Op_Exclusive_Lease (0x0A38) IPC, and SPARK-proved
--  Models.GPU_Shield.
-------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces;
with CuBit.Handles;
with Models.GPU_Shield;
with Models.Inkling2_Core;
with Models.Transformer_Core;

package Models_GPU_Backend is
   package GS renames Models.GPU_Shield;
   package H  renames CuBit.Handles;
   package I2 renames Models.Inkling2_Core;
   package TC renames Models.Transformer_Core;

   type Worker_Entry_Proc is access procedure (Arg : Interfaces.Unsigned_64)
     with Convention => C;

   --  Spawn a background worker thread with musl TLS initialized (so Mesa
   --  Vulkan calls from the async worker thread work safely). Returns
   --  Started = False on CPU-only/stub builds so caller uses CuBit.Threads.
   procedure Start_Worker_Thread
     (Entry_Point : Worker_Entry_Proc;
      Arg         : Interfaces.Unsigned_64;
      Started     : out Boolean);

   type GPU_Backend_Kind is
     (Backend_None,
      Backend_Vulkan_ANV,
      Backend_Vulkan_RADV,
      Backend_Vulkan_Venus);

   --  Initialize Vulkan compute from the admitted Startup.Render endpoint.
   --  Also probes Op_Exclusive_Lease (0x0A38) support on the GPU driver.
   procedure Init (Render : H.Endpoint);

   function Device_Ready return Boolean;
   function Model_Ready return Boolean;
   function Exclusive_Lease_Capable return Boolean;
   function Active_Backend return GPU_Backend_Kind;
   function Backend_Tag return String;
   function Device_Name return String;
   function VRAM_Budget_MiB return Natural;

   --  Upload compiled GGUF weights into <= 32 MiB DEVICE_LOCAL slabs.
   --  On unsupported quant format or OOM, unloads cleanly and leaves Model_Ready = False.
   procedure Upload_Model
     (Model : TC.Compiled_Model;
      OK    : out Boolean);

   --  Upload compiled Inkling 2 / Inkling 2 Loop MoE model weights to Vulkan GPU.
   procedure Upload_Inkling2
     (Model : I2.Compiled_Model;
      OK    : out Boolean);

   procedure Unload_Model;

   --  Consult SPARK-proved Models.GPU_Shield and, for Local_Shielded domains,
   --  acquire the driver-mediated Exclusive GPU Lease (0x0A38). Fails closed
   --  to CPU_Only if the lease cannot be acquired cleanly.
   procedure Begin_Inference
     (Mode_Shielded : Boolean;
      Mode_Out      : out GS.GPU_Access_Mode);

   --  Run one token forward pass on GPU (dequantizing Token_Embd[Token] on CPU).
   procedure Forward_Token
     (Model          : TC.Compiled_Model;
      Sess           : in out TC.Runtime_Session;
      Token          : Natural;
      Pos            : Natural;
      Compute_Logits : Boolean;
      Argmax_Token   : out Natural;
      OK             : out Boolean);

   --  Batched multi-token prompt prefill on GPU (packs up to 16 tokens per
   --  single command buffer submit on discrete GPUs).
   procedure Forward_Tokens
     (Model               : TC.Compiled_Model;
      Sess                : in out TC.Runtime_Session;
      Tokens              : TC.Token_Id_Array;
      Start_Pos           : Natural;
      Compute_Last_Logits : Boolean;
      Argmax_Token        : out Natural;
      OK                  : out Boolean);

   --  Run one token forward pass on GPU for an uploaded Inkling 2 MoE model.
   procedure Forward_Inkling2_Token
     (Model          : I2.Compiled_Model;
      Sess           : in out I2.Runtime_Session;
      Token          : Natural;
      Pos            : Natural;
      Compute_Logits : Boolean;
      Argmax_Token   : out Natural;
      OK             : out Boolean);

   --  Batched multi-token prompt prefill on GPU for an uploaded Inkling 2 MoE model.
   procedure Forward_Inkling2_Tokens
     (Model               : I2.Compiled_Model;
      Sess                : in out I2.Runtime_Session;
      Tokens              : I2.Token_Id_Array;
      Start_Pos           : Natural;
      Compute_Last_Logits : Boolean;
      Argmax_Token        : out Natural;
      OK                  : out Boolean);

   --  Read back computed logits into Sess.Logits (used by Score_Token_Choices).
   procedure Read_Logits
     (Model : TC.Compiled_Model;
      Sess  : in out TC.Runtime_Session;
      OK    : out Boolean);

   procedure Read_Inkling2_Logits
     (Model : I2.Compiled_Model;
      Sess  : in out I2.Runtime_Session;
      OK    : out Boolean);

   --  Complete GPU inference:
   --    * Exclusive_Shielded_GPU: ALWAYS executes LDS scrub + vkCmdFillBuffer(0)
   --      + vkQueueWaitIdle + host zeroize BEFORE releasing Op_Exclusive_Lease.
   --    * Shared_GPU: scrubs VRAM/KV when Aborted or Force_Zeroize is True.
   procedure End_Inference
     (Active_Mode   : GS.GPU_Access_Mode;
      Force_Zeroize : Boolean;
      Scrubbed      : out Boolean);

   procedure Shutdown;

end Models_GPU_Backend;
