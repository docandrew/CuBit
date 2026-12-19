------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure-SPARK AMD Radeon GPU family/IP capability classifier, DCN 3.x/4.01
--  version dispatch, ReBAR vs 256 MiB BAR0 VRAM aperture planner, and
--  UMA/dGPU buffer placement policy (Phase 2 D.1).
--  Preserves exact Granite Ridge (1002:13C0) / Raphael (1002:164E) behavior
--  while laying the formally proved foundation for RDNA 2/3/4 discrete GPUs.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Radeon_GPU_Boot;
with Radeon_GPU_Flip_Queue;
with Radeon_GPU_IP_Discovery;

package Radeon_GPU_Family with SPARK_Mode, Pure is
   package Boot renames Radeon_GPU_Boot;
   package FQ   renames Radeon_GPU_Flip_Queue;
   package IPD  renames Radeon_GPU_IP_Discovery;

   ---------------------------------------------------------------------------
   --  Known AMD PCI Device IDs (AM5 APUs + RDNA 2 / RDNA 3 / RDNA 4 dGPUs)
   ---------------------------------------------------------------------------
   --  RDNA 2 dGPUs (Sienna Cichlid / Navy Flounder / Dimgrey Cavefish / Beige Goby)
   Navi21_XTX_Device_ID   : constant Unsigned_16 := 16#73BF#;
   Navi21_XTXH_Device_ID  : constant Unsigned_16 := 16#73AF#;
   Navi22_XT_Device_ID    : constant Unsigned_16 := 16#73DF#;
   Navi23_XT_Device_ID    : constant Unsigned_16 := 16#73EF#;
   Navi23_M_Device_ID     : constant Unsigned_16 := 16#73FF#;
   Navi24_XT_Device_ID    : constant Unsigned_16 := 16#743F#;

   --  RDNA 3 dGPUs (Plum Bonito / Wheat Nas / Hotbeige)
   Navi31_XTX_Device_ID   : constant Unsigned_16 := 16#744C#;
   Navi32_XT_Device_ID    : constant Unsigned_16 := 16#747E#;
   Navi33_XT_Device_ID    : constant Unsigned_16 := 16#7480#;

   --  RDNA 4 dGPUs (Navi 48 / Navi 44)
   Navi48_XT_Device_ID    : constant Unsigned_16 := 16#7550#;
   Navi44_XT_Device_ID    : constant Unsigned_16 := 16#7590#;

   type GPU_Architecture is
     (Arch_Unknown,
      Arch_RDNA2_APU,
      Arch_RDNA2_dGPU,
      Arch_RDNA3_dGPU,
      Arch_RDNA4_dGPU);

   type DCN_Generation is
     (DCN_Unsupported,
      DCN_3_0,
      DCN_3_1_5,
      DCN_3_2,
      DCN_3_5,
      DCN_4_0_1);

   type DCN_Capabilities is record
      Gen                   : DCN_Generation := DCN_Unsupported;
      Max_Pipes             : Natural range 0 .. 6 := 0;
      Has_HPO_HDMI_FRL      : Boolean        := False;
      Has_DSC_1p2           : Boolean        := False;
      Max_DTBCLK_kHz        : Unsigned_32    := 0;
      Live_Driver_Supported : Boolean        := False;
   end record;

   type GPU_Profile is record
      Arch                  : GPU_Architecture := Arch_Unknown;
      Is_Discrete           : Boolean          := False;
      Requires_MES          : Boolean          := False; -- GC 11+/12+ MES scheduler
      GFX_Major             : Unsigned_8       := 0;
      GFX_Minor             : Unsigned_8       := 0;
      SDMA_Major            : Unsigned_8       := 0;
      DCN                   : DCN_Capabilities;
      Live_Driver_Supported : Boolean          := False;
   end record;

   function Classify_PCI_Arch
     (Vendor_ID : Unsigned_16;
      Device_ID : Unsigned_16) return GPU_Architecture;

   function Classify_DCN_IP
     (Major    : Unsigned_8;
      Minor    : Unsigned_8;
      Revision : Unsigned_8) return DCN_Capabilities;

   --  Build a full GPU_Profile combining PCI IDs and parsed IP Discovery table.
   function Identify_GPU
     (Vendor_ID : Unsigned_16;
      Device_ID : Unsigned_16;
      Table     : IPD.Discovery_Table) return GPU_Profile;

   ---------------------------------------------------------------------------
   --  VRAM Aperture & Resizeable BAR (ReBAR) vs 256 MiB Window Planner
   ---------------------------------------------------------------------------
   --  Cap modelled VRAM at 64 GiB so all 64-bit byte arithmetic is overflow-free.
   Max_Modelled_VRAM_Bytes : constant Unsigned_64 := 64 * 1_024 * 1_024 * 1_024;
   Min_Valid_VRAM_Bytes    : constant Unsigned_64 := 256 * 1_024 * 1_024;

   type VRAM_Aperture_Plan is record
      Valid                  : Boolean     := False;
      Total_VRAM_Bytes       : Unsigned_64 := 0;
      BAR0_Bytes             : Unsigned_64 := 0;
      CPU_Visible_VRAM_Bytes : Unsigned_64 := 0;
      Invisible_VRAM_Bytes   : Unsigned_64 := 0;
      Has_Full_ReBAR         : Boolean     := False;
      TMR_Needs_Indirect_IO  : Boolean     := False;
      Discovery_TMR_Offset   : Unsigned_64 := 0;
      Scanout_Base           : Unsigned_64 := 0;
      Visible_Heap_Base      : Unsigned_64 := 0;
      Visible_Heap_Bytes     : Unsigned_64 := 0;
      Invisible_Heap_Base    : Unsigned_64 := 0;
      Invisible_Heap_Bytes   : Unsigned_64 := 0;
   end record;

   function Plan_VRAM_Aperture
     (Total_VRAM_MiB : Unsigned_32;
      BAR0_Bytes     : Unsigned_64) return VRAM_Aperture_Plan
     with Post =>
       (if Plan_VRAM_Aperture'Result.Valid then
          Plan_VRAM_Aperture'Result.CPU_Visible_VRAM_Bytes
            + Plan_VRAM_Aperture'Result.Invisible_VRAM_Bytes
            = Plan_VRAM_Aperture'Result.Total_VRAM_Bytes
          and then Plan_VRAM_Aperture'Result.Discovery_TMR_Offset
            = Plan_VRAM_Aperture'Result.Total_VRAM_Bytes - IPD.TMR_From_Top_Bytes
          and then Plan_VRAM_Aperture'Result.TMR_Needs_Indirect_IO
            = (Plan_VRAM_Aperture'Result.Discovery_TMR_Offset
               >= Plan_VRAM_Aperture'Result.CPU_Visible_VRAM_Bytes));

   ---------------------------------------------------------------------------
   --  UMA vs dGPU Buffer Object Placement Policy
   ---------------------------------------------------------------------------
   type BO_Usage_Hint is
     (Usage_Scanout,
      Usage_Render_Target,
      Usage_Shader_Texture,
      Usage_CPU_Upload_Dynamic,
      Usage_CPU_Readback_Staging);

   type BO_Placement is
     (Place_VRAM_Visible,
      Place_VRAM_Invisible,
      Place_GTT_Coherent);

   function Choose_BO_Placement
     (Profile     : GPU_Profile;
      Aperture    : VRAM_Aperture_Plan;
      Bytes       : Unsigned_64;
      Usage       : BO_Usage_Hint;
      Frame_Bytes : Unsigned_64) return BO_Placement
     with Post =>
       (if not Aperture.Valid or else not Profile.Is_Discrete then
          Choose_BO_Placement'Result /= Place_VRAM_Invisible)
       and then
       (if Usage = Usage_CPU_Readback_Staging then
          Choose_BO_Placement'Result = Place_GTT_Coherent);
end Radeon_GPU_Family;
