------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure-SPARK PSP 13.0.5 firmware header validator, ring/command builder,
--  and SMU 13.0.5 GFXOFF / waitboost power controller for AMD Granite Ridge
--  (1002:13C0) and Raphael (1002:164E) iGPUs (Phase 3 / RADEON-001.6).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package Radeon_GPU_PSP_SMU with SPARK_Mode, Pure is
   ---------------------------------------------------------------------------
   --  AMD common_firmware_header (32 bytes, little-endian; amdgpu_ucode.h)
   ---------------------------------------------------------------------------
   Common_Header_Bytes : constant := 32;
   subtype Header_Bytes is Unsigned_8;
   type Raw_Common_Header is array (Natural range 0 .. Common_Header_Bytes - 1) of Unsigned_8;

   --  Granite Ridge / Raphael vendored firmware set (firmware/amdgpu/ + WHENCE).
   type Firmware_Kind is
     (FW_PSP_TOC,
      FW_PSP_TA,
      FW_DMCUB,
      FW_GC_RLC,
      FW_GC_PFP,
      FW_GC_ME,
      FW_GC_CE,
      FW_GC_MEC,
      FW_SDMA0);

   --  PSP GFX_FW_TYPE_* values (psp_gfx_if.h).
   PSP_FW_Type : constant array (Firmware_Kind) of Unsigned_32 :=
     [FW_PSP_TOC => 24,  -- GFX_FW_TYPE_TOC
      FW_PSP_TA  => 0,   -- Loaded via GFX_CMD_ID_LOAD_TA
      FW_DMCUB   => 51,  -- GFX_FW_TYPE_DMUB
      FW_GC_RLC  => 8,   -- GFX_FW_TYPE_RLC_G
      FW_GC_PFP  => 2,   -- GFX_FW_TYPE_CP_PFP
      FW_GC_ME   => 1,   -- GFX_FW_TYPE_CP_ME
      FW_GC_CE   => 3,   -- GFX_FW_TYPE_CP_CE
      FW_GC_MEC  => 4,   -- GFX_FW_TYPE_CP_MEC
      FW_SDMA0   => 9];  -- GFX_FW_TYPE_SDMA0

   --  Exact file byte sizes for pinned linux-firmware 20260319 Granite Ridge blobs.
   Pinned_File_Bytes : constant array (Firmware_Kind) of Unsigned_32 :=
     [FW_PSP_TOC =>   1_792,
      FW_PSP_TA  => 242_688,
      FW_DMCUB   => 242_208,
      FW_GC_RLC  => 177_104,
      FW_GC_PFP  => 263_424,
      FW_GC_ME   => 263_424,
      FW_GC_CE   => 263_296,
      FW_GC_MEC  => 268_592,
      FW_SDMA0   =>  34_048];

   function Firmware_Filename (Kind : Firmware_Kind) return String is
     (case Kind is
         when FW_PSP_TOC => "firmware/amdgpu/psp_13_0_5_toc.bin",
         when FW_PSP_TA  => "firmware/amdgpu/psp_13_0_5_ta.bin",
         when FW_DMCUB   => "firmware/amdgpu/dcn_3_1_5_dmcub.bin",
         when FW_GC_RLC  => "firmware/amdgpu/gc_10_3_6_rlc.bin",
         when FW_GC_PFP  => "firmware/amdgpu/gc_10_3_6_pfp.bin",
         when FW_GC_ME   => "firmware/amdgpu/gc_10_3_6_me.bin",
         when FW_GC_CE   => "firmware/amdgpu/gc_10_3_6_ce.bin",
         when FW_GC_MEC  => "firmware/amdgpu/gc_10_3_6_mec.bin",
         when FW_SDMA0   => "firmware/amdgpu/sdma_5_2_6.bin");

   type Firmware_Header is record
      Valid               : Boolean     := False;
      Size_Bytes          : Unsigned_32 := 0;
      Header_Size_Bytes   : Unsigned_32 := 0;
      Header_Ver_Major    : Unsigned_16 := 0;
      Header_Ver_Minor    : Unsigned_16 := 0;
      IP_Ver_Major        : Unsigned_16 := 0;
      IP_Ver_Minor        : Unsigned_16 := 0;
      Ucode_Version       : Unsigned_32 := 0;
      Ucode_Size_Bytes    : Unsigned_32 := 0;
      Ucode_Array_Offset  : Unsigned_32 := 0;
      CRC32               : Unsigned_32 := 0;
   end record;

   --  Decode and bounds-check an AMD common_firmware_header against File_Bytes.
   function Parse_Header
     (Raw        : Raw_Common_Header;
      File_Bytes : Unsigned_32) return Firmware_Header
     with Post =>
       (if Parse_Header'Result.Valid then
          Parse_Header'Result.Ucode_Size_Bytes > 0 and then
          Parse_Header'Result.Ucode_Array_Offset >= Common_Header_Bytes and then
          Parse_Header'Result.Ucode_Array_Offset <= File_Bytes and then
          Parse_Header'Result.Ucode_Size_Bytes <=
            File_Bytes - Parse_Header'Result.Ucode_Array_Offset);

   function Matches_Pinned
     (Kind       : Firmware_Kind;
      Header     : Firmware_Header;
      File_Bytes : Unsigned_32) return Boolean
   is
     (Header.Valid and then File_Bytes = Pinned_File_Bytes (Kind)
      and then Header.Size_Bytes = File_Bytes);

   ---------------------------------------------------------------------------
   --  MP0 PSP 13.0.5 registers (relative to IP Discovery MP0 base[0] = 0x16000)
   ---------------------------------------------------------------------------
   MP0_Reg_C2PMSG_35 : constant Unsigned_32 := 16#0063#; -- Bootloader cmd
   MP0_Reg_C2PMSG_36 : constant Unsigned_32 := 16#0064#; -- Bootloader resp
   MP0_Reg_C2PMSG_64 : constant Unsigned_32 := 16#0080#; -- Ring ctrl / ready bit 31
   MP0_Reg_C2PMSG_67 : constant Unsigned_32 := 16#0083#; -- Ring WPTR (dwords)
   MP0_Reg_C2PMSG_69 : constant Unsigned_32 := 16#0085#; -- Ring base addr lo
   MP0_Reg_C2PMSG_70 : constant Unsigned_32 := 16#0086#; -- Ring base addr hi
   MP0_Reg_C2PMSG_71 : constant Unsigned_32 := 16#0087#; -- Ring size bytes

   PSP_C2P_Ready_Bit       : constant Unsigned_32 := 16#8000_0000#;
   PSP_Ring_Cmd_Init_KM    : constant Unsigned_32 := 16#0002_0000#; -- PSP_RING_TYPE__KM = 2 << 16
   PSP_Ring_Cmd_Destroy_KM : constant Unsigned_32 := 16#0004_0000#;

   function PSP_C2P_Status_OK (Reg_Val : Unsigned_32) return Boolean is
     ((Reg_Val and PSP_C2P_Ready_Bit) /= 0 and then (Reg_Val and 16#FFFF#) = 0);

   --  Additional PSP GFX_FW_TYPE_* sub-blob IDs (psp_gfx_if.h) for GC 10.3.6
   --  MEC1 jump table and RLC v2.2 save/restore/IRAM/DRAM blobs.
   FW_Type_CP_MEC_ME1            : constant Unsigned_32 := 5;
   FW_Type_RLC_RESTORE_GPM_MEM   : constant Unsigned_32 := 20;
   FW_Type_RLC_RESTORE_SRM_MEM   : constant Unsigned_32 := 21;
   FW_Type_RLC_RESTORE_SRM_CNTL  : constant Unsigned_32 := 22;
   FW_Type_RLC_IRAM              : constant Unsigned_32 := 26;
   FW_Type_RLC_DRAM_BOOT         : constant Unsigned_32 := 48;

   --  PSP GFX command IDs (psp_gfx_if.h).
   PSP_Cmd_Load_TA      : constant Unsigned_32 := 16#0000_0001#;
   PSP_Cmd_Setup_TMR    : constant Unsigned_32 := 16#0000_0005#;
   PSP_Cmd_Load_IP_FW   : constant Unsigned_32 := 16#0000_0006#;
   PSP_Cmd_Load_TOC     : constant Unsigned_32 := 16#0000_0020#;
   PSP_Cmd_Autoload_RLC : constant Unsigned_32 := 16#0000_0021#;

   --  struct psp_gfx_cmd_resp offsets (psp_gfx_if.h):
   --    +0  buf_size, +4 buf_version, +8 cmd_id (dword 2),
   --    +28 cmd union (dword 7), +864 resp.status, +880 resp.tmr_size.
   PSP_Resp_Status_Byte_Off   : constant Unsigned_64 := 864;
   PSP_Resp_TMR_Size_Byte_Off : constant Unsigned_64 := 880;

   --  64-byte (16 x Unsigned_32) psp_gfx_rb_frame ring entry.
   PSP_RB_Frame_Dwords : constant := 16;
   PSP_RB_Frame_Bytes  : constant := 64;
   PSP_RB_Max_Frames   : constant := 64; -- 4 KiB PSP ring
   type PSP_RB_Frame is array (0 .. PSP_RB_Frame_Dwords - 1) of Unsigned_32;

   --  First 16 dwords (64 bytes) of struct psp_gfx_cmd_resp (header + cmd union).
   type PSP_Cmd_Words is array (0 .. 15) of Unsigned_32;

   function Encode_RB_Frame
     (Cmd_Buf_GPU_Addr : Unsigned_64;
      Cmd_Buf_Bytes    : Unsigned_32;
      Fence_GPU_Addr   : Unsigned_64;
      Fence_Value      : Unsigned_32) return PSP_RB_Frame
     with Pre  => (Cmd_Buf_GPU_Addr mod 4_096 = 0),
          Post => Encode_RB_Frame'Result (2) = Cmd_Buf_Bytes
                  and then Encode_RB_Frame'Result (5) = Fence_Value;

   function Encode_Load_TOC
     (TOC_GPU_Addr : Unsigned_64;
      TOC_Bytes    : Unsigned_32) return PSP_Cmd_Words
     with Pre  => TOC_Bytes > 0,
          Post => Encode_Load_TOC'Result (2) = PSP_Cmd_Load_TOC;

   function Encode_Setup_TMR
     (TMR_GPU_Addr : Unsigned_64;
      TMR_Phys_PA  : Unsigned_64;
      TMR_Bytes    : Unsigned_32) return PSP_Cmd_Words
     with Pre  => (TMR_GPU_Addr mod 1_048_576 = 0) and then TMR_Bytes >= 1_048_576,
          Post => Encode_Setup_TMR'Result (2) = PSP_Cmd_Setup_TMR;

   function Encode_Load_IP_FW_Raw
     (FW_Type     : Unsigned_32;
      FW_GPU_Addr : Unsigned_64;
      FW_Bytes    : Unsigned_32) return PSP_Cmd_Words
     with Pre  => FW_Bytes > 0 and then FW_Type /= 0,
          Post => Encode_Load_IP_FW_Raw'Result (2) = PSP_Cmd_Load_IP_FW
                  and then Encode_Load_IP_FW_Raw'Result (10) = FW_Type;

   function Encode_Load_IP_FW
     (Kind        : Firmware_Kind;
      FW_GPU_Addr : Unsigned_64;
      FW_Bytes    : Unsigned_32) return PSP_Cmd_Words
     with Pre  => FW_Bytes > 0 and then PSP_FW_Type (Kind) /= 0,
          Post => Encode_Load_IP_FW'Result (2) = PSP_Cmd_Load_IP_FW
                  and then Encode_Load_IP_FW'Result (10) = PSP_FW_Type (Kind);

   function Encode_Autoload_RLC return PSP_Cmd_Words is
     ([2 => PSP_Cmd_Autoload_RLC, others => 0]);

   --  PSP bring-up state machine.
   type PSP_Phase is
     (PSP_Idle,
      PSP_Ring_Created,
      PSP_TOC_Loaded,
      PSP_TMR_Ready,
      PSP_Firmware_Ready,
      PSP_Faulted);

   type Loaded_Mask is array (Firmware_Kind) of Boolean;

   type PSP_State is record
      Phase        : PSP_Phase   := PSP_Idle;
      WPTR_Dwords  : Unsigned_32 := 0;
      Next_Fence   : Unsigned_32 := 1;
      TMR_Bytes    : Unsigned_32 := 0;
      Loaded       : Loaded_Mask := [others => False];
      Last_Status  : Unsigned_32 := 0;
   end record;

   procedure Advance_Ring (S : in out PSP_State; Fence_Issued : out Unsigned_32)
     with Pre  => S.Phase /= PSP_Idle and then S.Phase /= PSP_Faulted,
          Post => S.WPTR_Dwords < PSP_RB_Max_Frames * PSP_RB_Frame_Dwords
                  and then S.WPTR_Dwords mod PSP_RB_Frame_Dwords = 0;

   procedure Note_Ring_Created (S : out PSP_State)
     with Post => S.Phase = PSP_Ring_Created and then S.WPTR_Dwords = 0;

   procedure Note_TOC_Loaded (S : in out PSP_State; Required_TMR_Bytes : Unsigned_32)
     with Post => (if S.Phase'Old = PSP_Ring_Created and then Required_TMR_Bytes >= 1_048_576
                   then S.Phase = PSP_TOC_Loaded and then S.TMR_Bytes = Required_TMR_Bytes
                   else S.Phase = PSP_Faulted);

   procedure Note_TMR_Ready (S : in out PSP_State)
     with Post => (if S.Phase'Old = PSP_TOC_Loaded then S.Phase = PSP_TMR_Ready
                   else S.Phase = PSP_Faulted);

   procedure Note_Firmware_Loaded (S : in out PSP_State; Kind : Firmware_Kind)
     with Pre  => S.Phase in PSP_TMR_Ready | PSP_Firmware_Ready,
          Post => S.Loaded (Kind);

   function Core_Graphics_Firmware_Loaded (S : PSP_State) return Boolean is
     (S.Loaded (FW_DMCUB) and then S.Loaded (FW_GC_RLC) and then
      S.Loaded (FW_GC_PFP) and then S.Loaded (FW_GC_ME) and then
      S.Loaded (FW_GC_CE) and then S.Loaded (FW_GC_MEC) and then
      S.Loaded (FW_SDMA0));

   procedure Finalize_Autoload (S : in out PSP_State)
     with Post => (if S.Phase'Old in PSP_TMR_Ready | PSP_Firmware_Ready
                     and then Core_Graphics_Firmware_Loaded (S)
                   then S.Phase = PSP_Firmware_Ready
                   else S.Phase = PSP_Faulted);

   ---------------------------------------------------------------------------
   --  MP1 SMU 13.0.5 (smu_v13_0_5_ppt.c & smu_v13_0_5_ppsmc.h)
   ---------------------------------------------------------------------------
   --  SMN byte addresses accessed via NBIO PCIE_INDEX2 (0x0E) / PCIE_DATA2 (0x0F).
   MP1_SMN_C2PMSG_2_Addr     : constant Unsigned_32 := 16#03B1_0508#; -- MSG (driver)
   MP1_SMN_C2PMSG_3_Addr     : constant Unsigned_32 := 16#03B1_050C#; -- MSG (VBIOS/DAL)
   MP1_SMN_C2PMSG_33_Addr    : constant Unsigned_32 := 16#03B1_0984#; -- RESP (driver)
   MP1_SMN_C2PMSG_34_Addr    : constant Unsigned_32 := 16#03B1_0988#; -- PARAM (driver)
   MP1_SMN_C2PMSG_37_Addr    : constant Unsigned_32 := 16#03B1_0994#; -- PARAM (VBIOS/DAL)
   MP1_SMN_C2PMSG_38_Addr    : constant Unsigned_32 := 16#03B1_0998#; -- RESP (VBIOS/DAL)
   --  VBIOS/DAL SMU 13.0.5 display-clock messages (dcn31_smu.c / dcn315_smu.c).
   VBIOSSMC_Msg_Set_Dispclk_Freq    : constant Unsigned_32 := 16#04#;
   VBIOSSMC_Msg_Set_Dppclk_Freq     : constant Unsigned_32 := 16#06#;
   VBIOSSMC_Msg_Set_Hard_Min_Dcfclk : constant Unsigned_32 := 16#07#;
   VBIOSSMC_Msg_Set_Dtbclk          : constant Unsigned_32 := 16#17#;
   --  Direct BAR5 fallback offsets relative to MP1 base[0] (0x0001_6000)
   --  (mp_13_0_5_offset.h: C2PMSG_66 = MSG, C2PMSG_82 = PARAM, C2PMSG_90 = RESP).
   MP1_Reg_C2PMSG_66_Rel     : constant Unsigned_32 := 16#0282#;
   MP1_Reg_C2PMSG_82_Rel     : constant Unsigned_32 := 16#0292#;
   MP1_Reg_C2PMSG_90_Rel     : constant Unsigned_32 := 16#029A#;
   --  Legacy dword offsets relative to MP1 base[0] (kept for register tables).
   MP1_Reg_C2PMSG_2_SMN_Rel  : constant Unsigned_32 := 16#00EA_E142#; -- MSG
   MP1_Reg_C2PMSG_33_SMN_Rel : constant Unsigned_32 := 16#00EA_E261#; -- RESP
   MP1_Reg_C2PMSG_34_SMN_Rel : constant Unsigned_32 := 16#00EA_E262#; -- PARAM

   --  PPSMC response codes (smu_v13_0_5_ppsmc.h).
   PPSMC_Result_OK              : constant Unsigned_32 := 16#01#;
   PPSMC_Result_Failed          : constant Unsigned_32 := 16#FF#;
   PPSMC_Result_Unknown_Cmd     : constant Unsigned_32 := 16#FE#;
   PPSMC_Result_Rejected_Prereq : constant Unsigned_32 := 16#FD#;
   PPSMC_Result_Rejected_Busy   : constant Unsigned_32 := 16#FC#;

   --  PPSMC message IDs (smu_v13_0_5_ppsmc.h).
   PPSMC_MSG_Test_Message        : constant Unsigned_32 := 1;
   PPSMC_MSG_Get_SMU_Version     : constant Unsigned_32 := 2;
   PPSMC_MSG_Enable_GfxOff       : constant Unsigned_32 := 3;
   PPSMC_MSG_Disable_GfxOff      : constant Unsigned_32 := 4;
   PPSMC_MSG_Set_Soft_Min_GfxClk : constant Unsigned_32 := 8;
   PPSMC_MSG_Get_GfxClk_Freq     : constant Unsigned_32 := 15;
   PPSMC_MSG_Set_Soft_Max_GfxClk : constant Unsigned_32 := 20;
   PPSMC_MSG_Set_Hard_Min_GfxClk : constant Unsigned_32 := 21;
   PPSMC_MSG_Allow_GfxOff        : constant Unsigned_32 := 22;
   PPSMC_MSG_Disallow_GfxOff     : constant Unsigned_32 := 23;

   --  Waitboost & GFXOFF latency policy (RADEON-001.6, matches CuBit.GPU_Queues.OP_GPU_BOOST):
   --    - 1000 ms hold after GPU job submission (keeps GFXCLK hot across 5..240 Hz
   --      cadences instead of dropping to 400 MHz between frames)
   --    - 1000 ms hold after interactive input hint (keypress / pointer)
   --    - HardMinGfxClk = 2200 MHz boosted (Granite Ridge peak iGPU clock), 400 MHz idle
   --    - GFXOFF disallowed while display/render active to eliminate 2-5 ms wake latency
   Work_Hold_Ms       : constant Unsigned_64 := 3_000;
   Input_Hold_Ms      : constant Unsigned_64 := 1_000;
   Idle_GfxClk_MHz    : constant Unsigned_32 := 400;
   Boosted_GfxClk_MHz : constant Unsigned_32 := 2_200;

   type Waitboost_State is record
      Policy_Enabled    : Boolean     := True;
      GfxOff_Disallowed : Boolean     := False;
      Boost_Active      : Boolean     := False;
      Hold_Until_Ms     : Unsigned_64 := 0;
      Target_MHz        : Unsigned_32 := Idle_GfxClk_MHz;
      Applied_MHz       : Unsigned_32 := 0;
      Boost_Hints       : Unsigned_64 := 0;
   end record;

   type Power_Action is record
      Send_GfxOff_Disallow : Boolean     := False;
      Send_Set_Hard_Min    : Boolean     := False;
      Hard_Min_MHz         : Unsigned_32 := Idle_GfxClk_MHz;
   end record;

   procedure Note_Input_Boost
     (S      : in out Waitboost_State;
      Now_Ms : Unsigned_64;
      Action : out Power_Action);

   procedure Note_Work_Boost
     (S      : in out Waitboost_State;
      Now_Ms : Unsigned_64;
      Action : out Power_Action);

   procedure Set_Policy
     (S       : in out Waitboost_State;
      Enabled : Boolean;
      Now_Ms  : Unsigned_64;
      Action  : out Power_Action);

   procedure Tick_Power
     (S      : in out Waitboost_State;
      Now_Ms : Unsigned_64;
      Action : out Power_Action);
end Radeon_GPU_PSP_SMU;
