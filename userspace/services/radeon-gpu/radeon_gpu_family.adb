------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure-SPARK implementation of AMD Radeon family/IP capability classification,
--  DCN 3.x/4.01 dispatch, ReBAR vs 256 MiB VRAM window planning, and UMA/dGPU
--  buffer placement policy.
------------------------------------------------------------------------------
pragma Ada_2022;

package body Radeon_GPU_Family with SPARK_Mode is
   function Classify_PCI_Arch
     (Vendor_ID : Unsigned_16;
      Device_ID : Unsigned_16) return GPU_Architecture
   is
   begin
      if Vendor_ID /= Boot.AMD_Vendor_ID then
         return Arch_Unknown;
      end if;

      case Device_ID is
         when Boot.Granite_Ridge_Device_ID | Boot.Raphael_Device_ID =>
            return Arch_RDNA2_APU;
         when Navi21_XTX_Device_ID | Navi21_XTXH_Device_ID
            | Navi22_XT_Device_ID | Navi23_XT_Device_ID
            | Navi23_M_Device_ID | Navi24_XT_Device_ID =>
            return Arch_RDNA2_dGPU;
         when Navi31_XTX_Device_ID | Navi32_XT_Device_ID | Navi33_XT_Device_ID =>
            return Arch_RDNA3_dGPU;
         when Navi48_XT_Device_ID | Navi44_XT_Device_ID =>
            return Arch_RDNA4_dGPU;
         when others =>
            return Arch_Unknown;
      end case;
   end Classify_PCI_Arch;

   function Classify_DCN_IP
     (Major    : Unsigned_8;
      Minor    : Unsigned_8;
      Revision : Unsigned_8) return DCN_Capabilities
   is
   begin
      if Major = 3 and then Minor = 1 and then Revision = 5 then
         return
           (Gen                   => DCN_3_1_5,
            Max_Pipes             => 4,
            Has_HPO_HDMI_FRL      => True,
            Has_DSC_1p2           => True,
            Max_DTBCLK_kHz        => 600_000,
            Live_Driver_Supported => True);
      elsif Major = 3 and then Minor = 0 then
         return
           (Gen                   => DCN_3_0,
            Max_Pipes             => 6,
            Has_HPO_HDMI_FRL      => True,
            Has_DSC_1p2           => True,
            Max_DTBCLK_kHz        => 600_000,
            Live_Driver_Supported => False);
      elsif Major = 3 and then Minor = 2 then
         return
           (Gen                   => DCN_3_2,
            Max_Pipes             => 4,
            Has_HPO_HDMI_FRL      => True,
            Has_DSC_1p2           => True,
            Max_DTBCLK_kHz        => 1_200_000,
            Live_Driver_Supported => False);
      elsif Major = 3 and then Minor = 5 then
         return
           (Gen                   => DCN_3_5,
            Max_Pipes             => 4,
            Has_HPO_HDMI_FRL      => True,
            Has_DSC_1p2           => True,
            Max_DTBCLK_kHz        => 1_200_000,
            Live_Driver_Supported => False);
      elsif Major = 4 and then Minor = 0 and then Revision = 1 then
         return
           (Gen                   => DCN_4_0_1,
            Max_Pipes             => 4,
            Has_HPO_HDMI_FRL      => True,
            Has_DSC_1p2           => True,
            Max_DTBCLK_kHz        => 1_560_000,
            Live_Driver_Supported => False);
      else
         return (others => <>);
      end if;
   end Classify_DCN_IP;

   function Identify_GPU
     (Vendor_ID : Unsigned_16;
      Device_ID : Unsigned_16;
      Table     : IPD.Discovery_Table) return GPU_Profile
   is
      Arch    : constant GPU_Architecture := Classify_PCI_Arch (Vendor_ID, Device_ID);
      GC_Res  : constant IPD.Lookup_Result := IPD.Find (Table, IPD.HWID_GC, 0);
      DMU_Res : constant IPD.Lookup_Result := IPD.Find (Table, IPD.HWID_DMU, 0);
      SD_Res  : constant IPD.Lookup_Result := IPD.Find (Table, IPD.HWID_SDMA0, 0);
      Prof    : GPU_Profile;
   begin
      Prof.Arch        := Arch;
      Prof.Is_Discrete := Arch in Arch_RDNA2_dGPU | Arch_RDNA3_dGPU | Arch_RDNA4_dGPU;

      if GC_Res.Found then
         Prof.GFX_Major := GC_Res.Item.Major;
         Prof.GFX_Minor := GC_Res.Item.Minor;
         if Prof.Arch = Arch_Unknown then
            if GC_Res.Item.Major = 10 and then GC_Res.Item.Minor = 3 then
               Prof.Arch        := Arch_RDNA2_dGPU;
               Prof.Is_Discrete := True;
            elsif GC_Res.Item.Major = 11 then
               Prof.Arch        := Arch_RDNA3_dGPU;
               Prof.Is_Discrete := True;
            elsif GC_Res.Item.Major = 12 then
               Prof.Arch        := Arch_RDNA4_dGPU;
               Prof.Is_Discrete := True;
            end if;
         end if;
      end if;

      if SD_Res.Found then
         Prof.SDMA_Major := SD_Res.Item.Major;
      end if;

      if DMU_Res.Found then
         Prof.DCN := Classify_DCN_IP (DMU_Res.Item.Major, DMU_Res.Item.Minor, DMU_Res.Item.Revision);
      end if;

      Prof.Requires_MES :=
        Prof.Arch in Arch_RDNA3_dGPU | Arch_RDNA4_dGPU
        or else Prof.GFX_Major >= 11;

      Prof.Live_Driver_Supported :=
        Prof.Arch = Arch_RDNA2_APU
        and then Prof.DCN.Live_Driver_Supported;

      return Prof;
   end Identify_GPU;

   function Plan_VRAM_Aperture
     (Total_VRAM_MiB : Unsigned_32;
      BAR0_Bytes     : Unsigned_64) return VRAM_Aperture_Plan
   is
      Plan : VRAM_Aperture_Plan;
   begin
      if Total_VRAM_MiB < 256 or else Total_VRAM_MiB > 65_536 or else BAR0_Bytes < 16 * 1_024 * 1_024 then
         return Plan;
      end if;

      declare
         Total_B : constant Unsigned_64 := Unsigned_64 (Total_VRAM_MiB) * 1_048_576;
         Vis_B   : constant Unsigned_64 := Unsigned_64'Min (BAR0_Bytes, Total_B);
         Invis_B : constant Unsigned_64 := Total_B - Vis_B;
         TMR_Off : constant Unsigned_64 := Total_B - IPD.TMR_From_Top_Bytes;
         --  Reserve top 1 MiB of total VRAM for TMR/PSP/VBIOS metadata.
         Usable_Top : constant Unsigned_64 := Total_B - 1_048_576;
         Vis_Heap_Base  : constant Unsigned_64 := FQ.BO_Heap_VRAM_Offset;
         Vis_Heap_Limit : constant Unsigned_64 := Unsigned_64'Min (Vis_B, Usable_Top);
         Vis_Heap_B     : constant Unsigned_64 :=
           (if Vis_Heap_Limit > Vis_Heap_Base then Vis_Heap_Limit - Vis_Heap_Base else 0);
         Invis_Heap_B   : constant Unsigned_64 :=
           (if Usable_Top > Vis_B then Usable_Top - Vis_B else 0);
      begin
         Plan :=
           (Valid                  => True,
            Total_VRAM_Bytes       => Total_B,
            BAR0_Bytes             => BAR0_Bytes,
            CPU_Visible_VRAM_Bytes => Vis_B,
            Invisible_VRAM_Bytes   => Invis_B,
            Has_Full_ReBAR         => BAR0_Bytes >= Total_B,
            TMR_Needs_Indirect_IO  => TMR_Off >= Vis_B,
            Discovery_TMR_Offset   => TMR_Off,
            Scanout_Base           => FQ.Slot_VRAM_Offset (0),
            Visible_Heap_Base      => Vis_Heap_Base,
            Visible_Heap_Bytes     => Vis_Heap_B,
            Invisible_Heap_Base    => (if Invis_Heap_B > 0 then Vis_B else 0),
            Invisible_Heap_Bytes   => Invis_Heap_B);
         return Plan;
      end;
   end Plan_VRAM_Aperture;

   function Choose_BO_Placement
     (Profile     : GPU_Profile;
      Aperture    : VRAM_Aperture_Plan;
      Bytes       : Unsigned_64;
      Usage       : BO_Usage_Hint;
      Frame_Bytes : Unsigned_64) return BO_Placement
   is
   begin
      if Usage = Usage_CPU_Readback_Staging then
         return Place_GTT_Coherent;
      end if;

      if not Aperture.Valid then
         return Place_GTT_Coherent;
      end if;

      if not Profile.Is_Discrete then
         --  Preserve exact Granite Ridge / Raphael UMA policy:
         --  scanout and large (>Frame_Bytes, >=16 MiB) GPU-only tiled textures
         --  use non-snooped carved-out VRAM; everything else uses zero-copy
         --  coherent WB DDR5 sysmem GTT slabs.
         case Usage is
            when Usage_Scanout =>
               return Place_VRAM_Visible;
            when Usage_Shader_Texture =>
               if Bytes > Frame_Bytes and then Bytes >= 16 * 1_024 * 1_024 then
                  return Place_VRAM_Visible;
               else
                  return Place_GTT_Coherent;
               end if;
            when Usage_Render_Target | Usage_CPU_Upload_Dynamic | Usage_CPU_Readback_Staging =>
               return Place_GTT_Coherent;
         end case;
      end if;

      --  Discrete Radeon dGPU (RDNA 2/3/4 GDDR6):
      case Usage is
         when Usage_Scanout =>
            return Place_VRAM_Visible;
         when Usage_CPU_Upload_Dynamic =>
            if Aperture.Has_Full_ReBAR then
               return Place_VRAM_Visible;
            else
               return Place_GTT_Coherent;
            end if;
         when Usage_Render_Target | Usage_Shader_Texture =>
            if Aperture.Has_Full_ReBAR then
               return Place_VRAM_Visible;
            elsif Aperture.Invisible_Heap_Bytes >= Bytes then
               return Place_VRAM_Invisible;
            elsif Aperture.Visible_Heap_Bytes >= Bytes then
               return Place_VRAM_Visible;
            else
               return Place_GTT_Coherent;
            end if;
         when Usage_CPU_Readback_Staging =>
            return Place_GTT_Coherent;
      end case;
   end Choose_BO_Placement;
end Radeon_GPU_Family;
