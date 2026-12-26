------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure-Ada/SPARK AMD Radeon GPU driver (Granite Ridge 1002:13C0 / Raphael
--  1002:164E — DCN 3.1.5 + OSSSYS IH 5.2.1 + NBIO 7.3.0).
--
--  Phase 2a (RADEON-001.4):
--    - Stage 0: Bootstrap configuration from devmgr; BAR5 MMIO (UC),
--               BAR0 VRAM (256 MiB, PAT WC + 2 MiB big pages), BAR2 Doorbell
--               (2 MiB, PAT WC + 2 MiB big page); RCC_CONFIG_MEMSIZE readout.
--    - Stage 1: Indirect VRAM read of on-chip IP Discovery TMR binary at
--               (memsize_MiB << 20) - 64 KiB, SPARK-validated checksum & IP
--               table dump (with Granite Ridge fallback on TMR fault).
--    - Stage 2: Full 4-pipe DCN 3.1.5 OTG + HUBP + CURSOR register readout
--               and active UEFI GOP firmware pipe detection.
--    - Stage 3: IH 5.2.1 interrupt ring in sysmem DMA (MC_SPACE=1,
--               RPTR_REARM=1), NBIO INTERRUPT_CNTL, devmgr MSI enable RPC,
--               DCN HUBP flip + OTG vline0 IRQ arming (with graceful poll
--               fallback if MSI is unavailable).
--    - Stage 4: Triple-buffered WB RAM CAP_MEMORY scanout buffers + WC VRAM
--               flip slots, atomic DCN HUBP primary flips with mailbox
--               supersede & Present_Timing reporting, 256x256 premultiplied
--               ARGB8888 hardware cursor (0x0A10..0x0A15), and Output_Discovery
--               (OD.Radeon_Display).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with System.Storage_Elements; use System.Storage_Elements;
with Memory_Object_ABI;
with CuBit.Channel_Contracts;
with CuBit.Waits;
with CuBit.Channel_Protocol;
with CuBit.Channels;
with CuBit.Control_Events;
with CuBit.Desktop_Messages;
with CuBit.Desktop_Protocol;
with CuBit.Device_Interrupts;
with CuBit.Display_Planes;
with CuBit.Display_Protocol;
with CuBit.Filesystems;
with CuBit.Foundation;
with CuBit.Foundation.GPU_Driver;
with CuBit.Foundation.Lifecycle;
with CuBit.GPU_Plane_Protocol;
with CuBit.GPU_Queues;
with CuBit.Handles;
with CuBit.Handles.Devices;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Handles.Notifications;
with CuBit.Log;
with CuBit.Log_Records;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Monitor_EDID;
with CuBit.Monitor_EDID.Catalog;
with CuBit.Monotonic;
with CuBit.Output_Discovery;
with CuBit.Output_Modes;
with CuBit.Present_Timing;
with Radeon_GPU_Boot;
with Radeon_GPU_DCN315_DDC;
with Radeon_GPU_DCN315_DMCUB;
with Radeon_GPU_DCN315_DSC_HDR;
with Radeon_GPU_DCN315_Modeset;
with Radeon_GPU_DCN315_Regs;
with Radeon_GPU_Family;
with Radeon_GPU_Flip_Queue;
with Radeon_GPU_GPUVM;
with Radeon_GPU_IP_Discovery;
with Radeon_GPU_MMIO;
with Radeon_GPU_PM4_Ring;
with Radeon_GPU_PSP_SMU;
with Radeon_GPU_Render_Service;
with Radeon_GPU_Sysmem_Pool;
with Startup;

procedure Main is
   package H    renames CuBit.Handles;
   package HIPC renames CuBit.Handles.IPC;
   package HDev renames CuBit.Handles.Devices;
   package MO   renames CuBit.Handles.Memory_Objects;
   package N    renames CuBit.Handles.Notifications;
   package MO_A renames Memory_Object_ABI;
   package DP   renames CuBit.Desktop_Protocol;
   package DSP  renames CuBit.Display_Protocol;
   package DPL  renames CuBit.Display_Planes;
   package FS   renames CuBit.Filesystems;
   package GP   renames CuBit.GPU_Plane_Protocol;
   package GQ   renames CuBit.GPU_Queues;
   package EDID renames CuBit.Monitor_EDID;
   package Cat  renames CuBit.Monitor_EDID.Catalog;
   package OD   renames CuBit.Output_Discovery;
   package OM   renames CuBit.Output_Modes;
   package PT   renames CuBit.Present_Timing;
   package Boot renames Radeon_GPU_Boot;
   package DDC  renames Radeon_GPU_DCN315_DDC;
   package DMC  renames Radeon_GPU_DCN315_DMCUB;
   package MS   renames Radeon_GPU_DCN315_Modeset;
   package DSC_HDR renames Radeon_GPU_DCN315_DSC_HDR;
   package IPD  renames Radeon_GPU_IP_Discovery;
   package Fam  renames Radeon_GPU_Family;
   package Regs renames Radeon_GPU_DCN315_Regs;
   package FQ   renames Radeon_GPU_Flip_Queue;
   package VM   renames Radeon_GPU_GPUVM;
   package MMIO renames Radeon_GPU_MMIO;
   package CC   renames CuBit.Channel_Contracts;
   package CP   renames CuBit.Channel_Protocol;
   package Ch   renames CuBit.Channels;
   package PM4  renames Radeon_GPU_PM4_Ring;
   package PSP  renames Radeon_GPU_PSP_SMU;
   package RS   renames Radeon_GPU_Render_Service;
   package SP   renames Radeon_GPU_Sysmem_Pool;

   use type MO_A.Outcome;
   use type HIPC.Reply_Outcome;
   use type CC.Contract;
   use type Ch.Side;
   use type Ch.Signal_Result;
   use type DP.Wire_Message;
   use type DP.Status_Code;
   use type DPL.Plane_Number;
   use type IPD.Parse_Status;
   use type DDC.I2C_Outcome;
   use type DDC.HPD_Settled_Action;
   use type DDC.Output_Link_Phase;
   use type MS.Admission_Verdict;
   use type MS.Link_Transport;
   use type MS.Modeset_Phase;
   use type FQ.Submit_Outcome;
   use type OM.Rate_Choice;
   use type PM4.Recovery_Action;
   use type PSP.PSP_Phase;
   use type PT.Latch_Source;
   use type RS.Words;
   use type VM.Acquire_Outcome;

   Page_Bytes : constant Unsigned_64 := 4_096;
   Half_Word  : constant Unsigned_64 := 2 ** 32;

   --  CuBit native GPU scanout IPC opcodes (matching display.svc & intel-gpu).
   OP_GPU_Clear             : constant Unsigned_32 := 16#0A03#;
   OP_GPU_Get_Status        : constant Unsigned_32 := 16#0A04#;
   OP_GPU_Map_Framebuffer   : constant Unsigned_32 := 16#0A05#;
   OP_GPU_Present_Buffer    : constant Unsigned_32 := 16#0A07#;
   OP_GPU_Get_Scanout_Token : constant Unsigned_32 := 16#0A0E#;

   GPU_Status_OK            : constant Unsigned_64 := 0;
   GPU_Error_Bad_State      : constant Unsigned_64 := 3;
   GPU_Error_Unsupported    : constant Unsigned_64 := 5;
   GPU_Status_Superseded    : constant Unsigned_64 := 6;
   GPU_Status_Stalled       : constant Unsigned_64 := 7;
   Map_Forwardable          : constant Unsigned_64 := 1;
   GPU_Present_Zero_Copy    : constant Unsigned_64 := 1;

   DRIVER_GPU             : constant Unsigned_64 := 17;

   --  Flip latch stall/watchdog thresholds.
   Stall_Report_Us        : constant Unsigned_64 := 100_000;
   Present_Deadline_Us    : constant Unsigned_64 := 1_000_000;
   Stats_Interval_Ms      : constant Unsigned_64 := 5_000;

   ---------------------------------------------------------------------------
   --  Boot & runtime diagnostics (routed to logstore via late introduction).
   ---------------------------------------------------------------------------
   function Hex (Value : Unsigned_64; Digits_Count : Positive := 16) return String is
      Chars  : constant String := "0123456789ABCDEF";
      Result : String (1 .. Digits_Count);
      V      : Unsigned_64 := Value;
   begin
      for I in reverse 1 .. Digits_Count loop
         Result (I) := Chars (Natural (V and 16#0F#) + 1);
         V := Shift_Right (V, 4);
      end loop;
      return "0x" & Result;
   end Hex;

   function Img (Value : Natural) return String is
      S : constant String := Natural'Image (Value);
   begin
      return S (S'First + 1 .. S'Last);
   end Img;

   function Img64 (Value : Unsigned_64) return String is
      S : constant String := Unsigned_64'Image (Value);
   begin
      return S (S'First + 1 .. S'Last);
   end Img64;

   procedure Log
     (Text  : String;
      Level : CuBit.Log_Records.Severity := CuBit.Log_Records.Information)
   is
   begin
      CuBit.Log.Write (Level, Text);
   end Log;

   function Now_Us return Unsigned_64 is
      T : constant Unsigned_64 := CuBit.Monotonic.Microseconds;
   begin
      return (if T = Unsigned_64'Last then 0 else T);
   end Now_Us;

   function Now_Ms return Unsigned_64 is
      T : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
   begin
      return (if T = Unsigned_64'Last then 0 else T);
   end Now_Ms;

   ---------------------------------------------------------------------------
   --  Driver hardware & display state
   ---------------------------------------------------------------------------
   Config        : Boot.Bootstrap_Config;
   IP_Table      : IPD.Discovery_Table;

   --  Resolved IP Discovery base dword offsets (from TMR or Granite Ridge defaults).
   DMU_Base_1    : Unsigned_32 := 16#0000_00C0#; -- DCN 3.1.5 DENTIST / DISPCLK
   DMU_Base_2    : Unsigned_32 := 16#0000_34C0#; -- DCN 3.1.5 HUBP/OTG/CURSOR/DPP/DIG/DMCUB
   DMU_Base_3    : Unsigned_32 := 16#0000_9000#; -- DCN 3.1.5 HPO HDMI/DP FRL encoders
   OSS_Base_0    : Unsigned_32 := 16#0000_10A0#; -- OSSSYS IH 5.2.1
   NBIO_Base_2   : Unsigned_32 := 16#0000_0D20#; -- NBIO 7.3.0 MEMSIZE / INT_CNTL / DOORBELL_APER
   HDP_Base_0    : Unsigned_32 := 16#0000_0F20#; -- HDP 5.2.0 read-cache invalidate
   GC_Base_0     : Unsigned_32 := 16#0000_1260#; -- GC 10.3.6 CP / GFXHUB VM
   GC_Base_1     : Unsigned_32 := 16#0000_A000#; -- GC 10.3.6 RLC
   SDMA0_Base_0  : Unsigned_32 := 16#0000_1260#; -- SDMA 5.2.6
   MMHUB_Base_1  : Unsigned_32 := 16#0001_A000#; -- MMHUB 2.4.1 VM seg 1
   MP0_Base_0    : Unsigned_32 := 16#0001_6000#; -- MP0 PSP 13.0.5
   MP1_Base_0    : Unsigned_32 := 16#0001_6000#; -- MP1 SMU 13.0.5

   MMIO_Mapped     : Boolean := False;
   VRAM_Mapped     : Boolean := False;
   Doorbell_Mapped : Boolean := False;

   --  Active firmware display pipe.
   Pipe_Found     : Boolean         := False;
   Active_Pipe    : Regs.Pipe_Index := 0;
   FB_MC_Base     : Unsigned_64     := 0;
   FB_Top_MC      : Unsigned_64     := 0;
   FB_VRAM_Offset : Unsigned_64     := 0; -- DCHUBBUB / GCMC VM_FB_OFFSET (GPUVM PA base)
   GART_Start_MC       : Unsigned_64     := 0;
   GART_End_MC         : Unsigned_64     := 0;
   Scanout_SDMA_Copy   : Boolean         := False;
   Scanout_SDMA_Subwin : Boolean         := False;
   Scanout_ZC_Tried    : Boolean         := False;
   FreeSync_Active     : Boolean         := False;
   --  Zero-copy Vulkan VRAM scanout authorization & per-slot binding state.
   Scanout_Secret_Lo   : Unsigned_64     := 0;
   Scanout_Secret_Hi   : Unsigned_64     := 0;
   Scanout_Secret_Gen  : Unsigned_64     := 0;
   Scanout_ZC_Session  : Natural         := 0;
   Scanout_ZC_Bound    : array (FQ.Buffer_Index) of Boolean := [others => False];
   Scanout_ZC_Tiled    : array (FQ.Buffer_Index) of Boolean := [others => False];
   Scanout_ZC_DCC      : array (FQ.Buffer_Index) of Boolean := [others => False];
   Scanout_ZC_Meta_Pitch : array (FQ.Buffer_Index) of Unsigned_32 := [others => 0];
   Scanout_ZC_Used     : array (FQ.Buffer_Index) of Boolean := [others => False];
   Active_Scanout_Tiled : Boolean        := False;
   Active_Scanout_DCC   : Boolean        := False;
   Zero_Copy_Flips     : Unsigned_64     := 0;
   Screen_Width  : Positive        := 1;
   Screen_Height : Positive        := 1;
   Screen_Pitch  : Positive        := 4;
   Frame_Bytes   : Unsigned_64     := 0;
   Frame_Pages   : Unsigned_64     := 0;

   --  Triple-buffered WB RAM CAP_MEMORY scanout buffers (mapped in this process
   --  and lent/copied to display.svc / desktop.svc), plus per-slot 2D dirty
   --  bounding boxes so VRAM slots always receive the exact union of changed pixels.
   Scanout_Mem     : array (FQ.Buffer_Index) of MO.Memory := [others => MO.No_Memory];
   Scanout_VA      : array (FQ.Buffer_Index) of Unsigned_64 := [others => 0];
   Slot_Dirty      : array (FQ.Buffer_Index) of Boolean := [others => True];
   Slot_Dirty_X0   : array (FQ.Buffer_Index) of Natural := [others => 0];
   Slot_Dirty_Y0   : array (FQ.Buffer_Index) of Natural := [others => 0];
   Slot_Dirty_X1   : array (FQ.Buffer_Index) of Natural := [others => 0];
   Slot_Dirty_Y1   : array (FQ.Buffer_Index) of Natural := [others => 0];
   Flip_State      : FQ.Queue_State;

   --  Hardware cursor (256x256 premultiplied ARGB8888).
   Cursor_Ready       : Boolean     := False;
   Cursor_Shown       : Boolean     := False;
   Cursor_Logged      : Boolean     := False;
   Cursor_Mem         : MO.Memory   := MO.No_Memory;
   Cursor_VA          : Unsigned_64 := 0;
   Cursor_Moves       : Unsigned_64 := 0;
   Cursor_Shows       : Unsigned_64 := 0;

   --  IH 5.2.1 interrupt ring & MSI state (IRQ receiver managed by Foundation.GPU_Driver).
   IH_Armed           : Boolean     := False;
   IH_In_VRAM         : Boolean     := False;
   IH_Unmatched_Logs  : Natural     := 0;
   MSI_Enabled        : Boolean     := False;
   MSI_Attempts       : Natural     := 0;
   Last_MSI_Try_Ms    : Unsigned_64 := 0;
   IH_RPTR_Bytes      : Unsigned_32 := 0;
   IH_Total_IVs       : Unsigned_64 := 0;
   IH_Flip_IVs        : Unsigned_64 := 0;
   IH_VLine_IVs       : Unsigned_64 := 0;
   IH_GFX_EOP_IVs     : Unsigned_64 := 0;
   IH_SDMA_Trap_IVs   : Unsigned_64 := 0;
   MSI_Notifs         : Unsigned_64 := 0;

   --  Pending Present reply (answered upon hardware latch or deadline).
   Present_Reply_Owed : Boolean     := False;
   Present_Reply      : H.Reply     := H.No_Reply;
   Last_Stall_Log_Us  : Unsigned_64 := 0;
   Last_Stats_Ms      : Unsigned_64 := 0;
   Stats_Tick_Count   : Unsigned_64 := 0;
   Last_FRL_SCDC_Ms   : Unsigned_64 := 0;
   Last_FRL_RSED      : Unsigned_16 := 0;
   Last_FRL_OPTC      : Unsigned_32 := 0;
   Last_FRL_TBErr     : Unsigned_32 := 0;
   Last_Copy_Us       : Unsigned_64 := 0;
   Max_Copy_Us        : Unsigned_64 := 0;
   Nominal_Period_Us  : Unsigned_64 := 16_667;
   Last_Period_Us     : Unsigned_64 := 16_667;
   Last_Latch_Us      : Unsigned_64 := 0;
   SMU_Boost_Logged   : Boolean     := False;

   --  Output catalog revision (CuBit.Output_Discovery) & Watch notification.
   Output_Rev         : OD.Catalog_Revision := 1;
   Watch_Reply_Owed   : Boolean             := False;
   Watch_Reply        : H.Reply             := H.No_Reply;
   Watch_Waker        : N.Waker             := N.No_Waker;

   --  Phase 2b (RADEON-001.5): DDC/I2C EDID + DisplayID, HPD, and Modeset.
   Max_Ext_Blocks      : constant := 3; -- 4 blocks = 512 bytes (EDID + CTA-861 + DisplayID)
   Mode_Cap            : constant Positive := Cat.Capacity (Max_Ext_Blocks);
   Active_DDC          : DDC.DDC_Index := 0;
   Active_HPD          : DDC.HPD_Index := 0;
   HPD_States          : array (DDC.HPD_Index) of DDC.HPD_Pin_State := [others => <>];
   HPD_Initialized     : Boolean := False;
   HPD_Reprobe_Due     : Boolean := False;
   HPD_IRQs            : Unsigned_64 := 0;
   HPD_Fallback_Logged : Boolean := False;
   Last_HPD_Poll_Ms    : Unsigned_64 := 0;
   Last_Link_Health_Ms : Unsigned_64 := 0;
   Link_Recovery       : DDC.Link_Recovery_State;

   Max_Secondary_Modes : constant := 16;
   type Secondary_Mode_Entry is record
      Width       : OD.Extent          := 1920;
      Height      : OD.Extent          := 1080;
      Refresh_mHz : OM.Millihertz'Base := 60_000;
      PixClk_kHz  : OM.Kilohertz       := 148_500;
      Verdict     : OM.Admission       := OM.Admitted;
      Preferred   : Boolean            := False;
   end record;
   type Secondary_Mode_Array is array (1 .. Max_Secondary_Modes) of Secondary_Mode_Entry;

   type Secondary_Port_Info is record
      Connected  : Boolean           := False;
      EDID_Valid : Boolean           := False;
      DPMS_Off   : Boolean           := False;
      ID         : Cat.Identity;
      Width_MM   : OD.Millimetres    := 0;
      Height_MM  : OD.Millimetres    := 0;
      Best_W     : OD.Extent         := 1920;
      Best_H     : OD.Extent         := 1080;
      Connector  : OD.Connector_Kind := OD.HDMI;
      Mode_Count : Natural range 0 .. Max_Secondary_Modes := 0;
      Modes      : Secondary_Mode_Array := [others => <>];
   end record;
   Secondary_Ports     : array (DDC.HPD_Index) of Secondary_Port_Info := [others => <>];
   EDID_Valid          : Boolean := False;
   EDID_Base           : Cat.Block := [others => 0];
   EDID_Exts           : Cat.Block_Array (1 .. Max_Ext_Blocks) := [others => [others => 0]];
   EDID_Ext_Count      : Natural range 0 .. Max_Ext_Blocks := 0;
   Monitor_ID          : Cat.Identity;
   Monitor_Size        : Cat.Physical_Size;
   Monitor_HDMI        : Cat.Sink_Limits;
   Mode_List           : Cat.Mode_List (Capacity => Mode_Cap);
   Mode_Plans          : array (1 .. Mode_Cap) of MS.Mode_Plan;
   Live_Mode_Idx       : Natural := 0;
   Live_Clock_10kHz    : Natural := 0;
   Desired_Width       : Natural := 0;
   Desired_Height      : Natural := 0;
   Desired_Refresh_mHz : Unsigned_32 := 0;
   Active_ODM_Segments : MS.ODM_Count := 1;
   Active_Transport    : MS.Link_Transport := MS.HDMI_TMDS;
   Active_FRL_Lanes    : Natural := 4;
   FRL_TB_Pkt_Reset    : Unsigned_32 := 0;
   FRL_AVI_VIC         : Unsigned_8  := 0;
   Cursor_Shown_Pipe1  : Boolean := False;
   Cursor_Last_X       : Integer := 0;
   Cursor_Last_Y       : Integer := 0;
   Cursor_Last_Enable  : Boolean := False;
   Modeset_State      : MS.Modeset_Tracker;

   type Link_Snapshot is record
      Valid              : Boolean         := False;
      Pipe               : Regs.Pipe_Index := 0;
      Transport          : MS.Link_Transport := MS.HDMI_TMDS;
      ODM_Segments       : MS.ODM_Count    := 1;
      PixClk_10kHz       : Unsigned_32     := 0;
      High_Rate          : Boolean         := False;
      DIG0_FE_Cntl       : Unsigned_32     := 0;
      DIG0_BE_Cntl       : Unsigned_32     := 0;
      DIG0_Clk_Pattern   : Unsigned_32     := 0;
      HDMI0_Control      : Unsigned_32     := 0;
      HDMI0_VBI_Cntl     : Unsigned_32     := 0;
      HDMI0_GC           : Unsigned_32     := 0;
      DIO_LinkA_Cntl     : Unsigned_32     := 0;
      OTG0_Pix_Rate      : Unsigned_32     := 0;
      PHYPLLA_Resync     : Unsigned_32     := 0;
      HDMICHARCLK0_Cntl  : Unsigned_32     := 0;
      HDMISTREAMCLK_Cntl : Unsigned_32     := 0;
      PHYASYMCLK_Cntl    : Unsigned_32     := 0;
      ODM_Data_Src       : Unsigned_32     := 0;
      ODM_Width          : Unsigned_32     := 0;
      ODM_Mem_Cfg        : Unsigned_32     := 0;
      ODM_Mem_Pwr        : Unsigned_32     := 0;
      ODM_Mem_Pwr3       : Unsigned_32     := 0;
      OTG0_Control       : Unsigned_32     := 0;
      OTG_H_Timing_Cntl  : Unsigned_32     := 0;
      DSCL0_Recout_Size  : Unsigned_32     := 0;
      DSCL0_MPC_Size     : Unsigned_32     := 0;
      OPPBUF0_Cntl       : Unsigned_32     := 0;
      DET0_Cntl          : Unsigned_32     := 0;
      DET1_Cntl          : Unsigned_32     := 0;
      DRAM_State_Cntl    : Unsigned_32     := 0;
      HUBP0_Cntl         : Unsigned_32     := 0;
      MPC_OUT0_Mux       : Unsigned_32     := 0;
      SCDC_Valid         : Boolean         := False;
      SCDC_TMDS_Config   : Unsigned_8      := 0;
      SCDC_Config_1      : Unsigned_8      := 0;
   end record;

   DMCUB_Inbox1       : DMC.Inbox1_Ring;
   DMCUB_DAL_Ready    : Boolean := False;
   GOP_CW3_Base       : Unsigned_32 := 0;
   GOP_CW3_Top        : Unsigned_32 := 0;
   GOP_CW3_Off_Lo     : Unsigned_32 := 0;
   GOP_CW3_Off_Hi     : Unsigned_32 := 0;

   Boot_Snap_Captured    : Boolean := False;
   Boot_Mode_Width       : Natural := 0;
   Boot_Mode_Height      : Natural := 0;
   Boot_Mode_Clock_10kHz : Natural := 0;
   Boot_Pipe_Snap        : MS.Pipe_Snapshot;
   Boot_Link_Snap        : Link_Snapshot;

   --  Phase 3 (RADEON-001.6): PSP 13.0.5 firmware, SMU 13.0.5 waitboost/GFXOFF,
   --  GMC 10.3.6 GPUVM page tables & VMID allocator, GC/SDMA PM4 rings, and
   --  full CuBit 3D render service (0x0A20..0x0A32 + CuBit.GPU_Queues).
   FW_Verified_Count  : Natural := 0;
   PSP_State          : PSP.PSP_State;
   PSP_FW_Ready       : Boolean := False;
   SMU_Online         : Boolean := False;
   SMU_Use_Bar5       : Boolean := False;
   SMU_Version        : Unsigned_32 := 0;
   SMU_Last_Raw_Resp  : Unsigned_32 := 0;
   Power_State        : PSP.Waitboost_State;
   VMID_Pool          : VM.VMID_Allocator;
   VM_PT_Pool         : VM.PT_Pool;
   GFX_Ring           : PM4.Ring_State;
   SDMA_Ring          : PM4.Ring_State;
   GFX_Online         : Boolean := False;
   SDMA_Online        : Boolean := False;
   GFX_Recovery       : PM4.Hang_Recovery_State;
   SDMA_Recovery      : PM4.Hang_Recovery_State;
   SDMA_Fills         : Unsigned_64 := 0;
   GFX_Batches        : Unsigned_64 := 0;
   Last_Power_Tick_Ms : Unsigned_64 := 0;

   --  Writeback offsets inside FQ.WB_VRAM_Offset (4 KiB WB scratch page in VRAM).
   WB_Off_GFX_RPTR    : constant Unsigned_64 := 0;
   WB_Off_GFX_Fence   : constant Unsigned_64 := 64;
   WB_Off_SDMA_RPTR   : constant Unsigned_64 := 128;
   WB_Off_SDMA_Fence  : constant Unsigned_64 := 192;
   WB_Off_GFX_Test    : constant Unsigned_64 := 256;
   WB_Off_GFX_WPTR    : constant Unsigned_64 := 320;
   WB_Off_SDMA_WPTR   : constant Unsigned_64 := 384;
   WB_Off_KIQ_RPTR    : constant Unsigned_64 := 448;
   WB_Off_KIQ_WPTR    : constant Unsigned_64 := 512;
   WB_Off_KIQ_Fence   : constant Unsigned_64 := 576;

   --  3D Render Service state (0x0A20..0x0A33 + CuBit.GPU_Queues).
   Render_Svc         : RS.Service_State;
   Render_Ctrl_Armed  : Boolean := False;
   Last_Ctrl_Poll_Ms  : Unsigned_64 := 0;
   SMU_Max_Set        : Boolean := False;
   Sysmem             : SP.Pool_State;
   Legacy_VRAM_BOs    : Natural := 0;
   BO_Mem             : array (RS.BO_Slot) of MO.Memory := [others => MO.No_Memory];
   BO_VA              : array (RS.BO_Slot) of Unsigned_64 := [others => 0];
   BO_Sysmem          : array (RS.BO_Slot) of Boolean := [others => False];
   BO_Start_Page      : array (RS.BO_Slot) of SP.Page_Index := [others => 0];
   BO_Page_Count      : array (RS.BO_Slot) of Natural := [others => 0];
   BO_VRAM_Dirty      : array (RS.BO_Slot) of Boolean := [others => False];
   BO_GPU_Written     : array (RS.BO_Slot) of Boolean := [others => False];
   BO_DCC_Split_Off   : array (RS.BO_Slot) of Unsigned_64 := [others => 0];
   BO_DCC_VRAM_Off    : array (RS.BO_Slot) of Unsigned_64 := [others => 0];
   Sysmem_Logged_Once : Boolean := False;
   Session_Has_PDB2   : array (RS.Session_Slot) of Boolean := [others => False];
   Session_PDB2_Page  : array (RS.Session_Slot) of VM.PT_Page_Index := [others => 0];
   Session_VMID       : array (RS.Session_Slot) of Natural := [others => 0];

   type Context_Timeline_Array is array (GQ.Context_Index) of Unsigned_64;
   type Context_Fault_Array    is array (GQ.Context_Index) of Boolean;

   type Session_Queue_Link is record
      Chan            : Ch.Channel;
      Taken           : Unsigned_32 := 0;
      Completed       : Unsigned_32 := 0;
      Accepted_Val    : Context_Timeline_Array := [others => 0];
      Completed_Val   : Context_Timeline_Array := [others => 0];
      Status_Ver      : Context_Timeline_Array := [others => 0];
      Faulted         : Context_Fault_Array    := [others => False];
   end record;

   Queue_Links        : array (RS.Session_Slot) of Session_Queue_Link;
   Queue_Wake_Epoch   : Unsigned_32 := 0;
   Wake_Owed          : Boolean := False;
   Wake_Reply         : H.Reply := H.No_Reply;
   Wake_Session       : Natural := 0;
   Wake_Context       : GQ.Context_Index := 0;
   Wake_Target        : Unsigned_64 := 0;
   Exclusive_Owner    : Natural := 0;
   Exclusive_Token    : Unsigned_64 := 0;

   --  Pipelined non-blocking in-flight GC 10.3.6 GFX IB burst FIFO (completed
   --  via CP EOP IH 5.2.1 MSI IRQ without busy-spinning or stalling cursor/flips).
   --  Each FIFO entry chains up to Max_Burst_IBs consecutive IBs from the same
   --  session/context (e.g. RADV preamble_cs + main_cs) into ONE 256-dword ring
   --  commit and ONE EOP interrupt, eliminating inter-IB CPU/IRQ bubbles.
   Max_GFX_In_Flight  : constant := 8;
   Max_Burst_IBs      : constant := 8;
   subtype GFX_Flight_Index is Natural range 0 .. Max_GFX_In_Flight - 1;
   subtype Burst_Item_Index is Positive range 1 .. Max_Burst_IBs;

   type GFX_Burst_Item is record
      BO_Idx      : RS.BO_Slot := 1;
      GPU_VA      : Unsigned_64 := 0;
      Batch_Bytes : Unsigned_64 := 0;
      Signal_Val  : Unsigned_64 := 0;
      Sub_Tag     : GQ.Queues.Token := 0;
   end record;
   type GFX_Burst_Array is array (Burst_Item_Index) of GFX_Burst_Item;

   type In_Flight_GFX_State is record
      Active         : Boolean := False;
      Orphaned       : Boolean := False;
      Slot           : RS.Session_Slot := 1;
      Ctx            : GQ.Context_Index := 0;
      VMID           : VM.User_VMID := 1;
      Tag            : Unsigned_64 := 0;
      Item_Count     : Natural range 0 .. Max_Burst_IBs := 0;
      Items          : GFX_Burst_Array := [others => <>];
      Doorbell_W     : Unsigned_64 := 0;
      Fence_Val      : Unsigned_64 := 0;
      Submitted_Us   : Unsigned_64 := 0;
      Deadline_Ms    : Unsigned_64 := 0;
      Defer_Readback : Boolean := False;
      Post_To_Queue  : Boolean := True;
   end record;

   GFX_Flights        : array (GFX_Flight_Index) of In_Flight_GFX_State := [others => <>];
   GFX_Flight_Head    : GFX_Flight_Index := 0;
   GFX_Flight_Tail    : GFX_Flight_Index := 0;
   GFX_Flight_Count   : Natural range 0 .. Max_GFX_In_Flight := 0;
   GFX_Last_Done_OK   : Boolean := False;
   GFX_Win_Count      : Unsigned_64 := 0;
   GFX_Win_Total_Us   : Unsigned_64 := 0;
   GFX_Win_Max_Us        : Unsigned_64 := 0;
   Last_IH_Saw_MSI       : Boolean := False;
   Had_Request_This_Turn : Boolean := False;
   Slept_Last_Turn       : Boolean := False;

   ---------------------------------------------------------------------------
   --  DCN 3.1.5 pipe register readout & programming helpers
   ---------------------------------------------------------------------------
   function Read_Pipe (Pipe : Regs.Pipe_Index) return Regs.Raw_Pipe_Regs is
     ((OTG_Control      => MMIO.Read_Reg (DMU_Base_2, Regs.OTG_Reg (Pipe, Regs.OTG0_CONTROL)),
       OTG_H_Total      => MMIO.Read_Reg (DMU_Base_2, Regs.OTG_Reg (Pipe, Regs.OTG0_H_TOTAL)),
       OTG_H_Blank      => MMIO.Read_Reg (DMU_Base_2, Regs.OTG_Reg (Pipe, Regs.OTG0_H_BLANK_START_END)),
       OTG_V_Total      => MMIO.Read_Reg (DMU_Base_2, Regs.OTG_Reg (Pipe, Regs.OTG0_V_TOTAL)),
       OTG_V_Blank      => MMIO.Read_Reg (DMU_Base_2, Regs.OTG_Reg (Pipe, Regs.OTG0_V_BLANK_START_END)),
       OTG_Frame_Count  => MMIO.Read_Reg (DMU_Base_2, Regs.OTG_Reg (Pipe, Regs.OTG0_STATUS_FRAME_COUNT)),
       OTG_Position     => MMIO.Read_Reg (DMU_Base_2, Regs.OTG_Reg (Pipe, Regs.OTG0_STATUS_POSITION)),
       HUBP_Cntl        => MMIO.Read_Reg (DMU_Base_2, Regs.HUBP_Reg (Pipe, Regs.HUBP0_DCHUBP_CNTL)),
       Surface_Config   => MMIO.Read_Reg (DMU_Base_2, Regs.HUBP_Reg (Pipe, Regs.HUBP0_SURFACE_CONFIG)),
       Viewport_Dim     => MMIO.Read_Reg (DMU_Base_2, Regs.HUBP_Reg (Pipe, Regs.HUBP0_PRI_VIEWPORT_DIMENSION)),
       Surface_Pitch    => MMIO.Read_Reg (DMU_Base_2, Regs.HUBP_Reg (Pipe, Regs.HUBPREQ0_SURFACE_PITCH)),
       Primary_Addr_Lo  => MMIO.Read_Reg (DMU_Base_2, Regs.HUBP_Reg (Pipe, Regs.HUBPREQ0_PRIMARY_SURF_ADDR)),
       Primary_Addr_Hi  => MMIO.Read_Reg (DMU_Base_2, Regs.HUBP_Reg (Pipe, Regs.HUBPREQ0_PRIMARY_SURF_ADDR_HI)),
       Earliest_Addr_Lo => MMIO.Read_Reg (DMU_Base_2, Regs.HUBP_Reg (Pipe, Regs.HUBPREQ0_EARLIEST_INUSE)),
       Earliest_Addr_Hi => MMIO.Read_Reg (DMU_Base_2, Regs.HUBP_Reg (Pipe, Regs.HUBPREQ0_EARLIEST_INUSE_HI)),
       Flip_Control     => MMIO.Read_Reg (DMU_Base_2, Regs.HUBP_Reg (Pipe, Regs.HUBPREQ0_FLIP_CONTROL))));

   procedure Flush_HDP_Write is
      Ignored : Unsigned_32;
      pragma Unreferenced (Ignored);
   begin
      MMIO.Write_Fence;
      if MMIO_Mapped then
         MMIO.Write_Reg (NBIO_Base_2, Regs.NBIO_Reg_HDP_FLUSH_CNTL, 0);
         Ignored := MMIO.Read_Reg (NBIO_Base_2, Regs.NBIO_Reg_HDP_FLUSH_CNTL);
      end if;
   end Flush_HDP_Write;

   procedure Invalidate_HDP_Read is
      Ignored : Unsigned_32;
      pragma Unreferenced (Ignored);
   begin
      if MMIO_Mapped then
         MMIO.Write_Reg (HDP_Base_0, Regs.HDP_Reg_READ_CACHE_INV, 1);
         Ignored := MMIO.Read_Reg (HDP_Base_0, Regs.HDP_Reg_READ_CACHE_INV);
      end if;
      MMIO.Read_Fence;
   end Invalidate_HDP_Read;

   function Read_Surface_Inuse_MC (Pipe : Regs.Pipe_Index) return Unsigned_64 is
      Lo : constant Unsigned_32 :=
        MMIO.Read_Reg (DMU_Base_2, Regs.HUBP_Reg (Pipe, Regs.HUBPREQ0_SURFACE_INUSE));
      Hi : constant Unsigned_32 :=
        MMIO.Read_Reg (DMU_Base_2, Regs.HUBP_Reg (Pipe, Regs.HUBPREQ0_SURFACE_INUSE_HI));
   begin
      return Regs.Combine_MC_Addr (Lo, Hi);
   end Read_Surface_Inuse_MC;

   function Flip_Is_Pending (Pipe : Regs.Pipe_Index) return Boolean is
     ((MMIO.Read_Reg (DMU_Base_2, Regs.HUBP_Reg (Pipe, Regs.HUBPREQ0_FLIP_CONTROL))
       and Regs.FLIP_PENDING_Bit) /= 0);

   --  Arm an atomic VSync primary surface flip on Pipe (and Pipe 1 under ODM 2:1),
   --  switching HUBP tiling (LINEAR / SW_64KB_R_X) and Display DCC atomically.
   procedure Arm_HUBP_Flip
     (Pipe          : Regs.Pipe_Index;
      MC_Addr       : Unsigned_64;
      Tiled         : Boolean     := False;
      Use_DCC       : Boolean     := False;
      Meta_MC       : Unsigned_64 := 0;
      Meta_Pitch_Px : Unsigned_32 := 0)
   is
      Flip_Ctl_Reg : constant Unsigned_32 := Regs.HUBP_Reg (Pipe, Regs.HUBPREQ0_FLIP_CONTROL);
      Addr_Hi_Reg  : constant Unsigned_32 := Regs.HUBP_Reg (Pipe, Regs.HUBPREQ0_PRIMARY_SURF_ADDR_HI);
      Addr_Lo_Reg  : constant Unsigned_32 := Regs.HUBP_Reg (Pipe, Regs.HUBPREQ0_PRIMARY_SURF_ADDR);
      Meta_Hi_Reg  : constant Unsigned_32 := Regs.HUBP_Reg (Pipe, Regs.HUBPREQ0_PRIMARY_META_ADDR_HI);
      Meta_Lo_Reg  : constant Unsigned_32 := Regs.HUBP_Reg (Pipe, Regs.HUBPREQ0_PRIMARY_META_ADDR);
      Ctl          : constant Unsigned_32 := MMIO.Read_Reg (DMU_Base_2, Flip_Ctl_Reg);
      --  Keep SURFACE_FLIP_TYPE = 0 (vsync/frame-boundary tear-free flip).
      Unlocked     : constant Unsigned_32 :=
        Ctl and not (Regs.FLIP_UPDATE_LOCK_Bit or 16#0000_0002#);
      Locked       : constant Unsigned_32 := Unlocked or Regs.FLIP_UPDATE_LOCK_Bit;
      Addr_Hi      : constant Unsigned_32 := Unsigned_32 (Shift_Right (MC_Addr, 32) and 16#FFFF#);
      Addr_Lo      : constant Unsigned_32 := Unsigned_32 (MC_Addr and 16#FFFF_FFFF#);
      Meta_Hi      : constant Unsigned_32 := Unsigned_32 (Shift_Right (Meta_MC, 32) and 16#FFFF#);
      Meta_Lo      : constant Unsigned_32 := Unsigned_32 (Meta_MC and 16#FFFF_FFFF#);
      DCC_Active   : constant Boolean := Tiled and then Use_DCC and then Meta_MC /= 0 and then Meta_Pitch_Px > 0;
      Need_Tile_Upd : constant Boolean := (Tiled /= Active_Scanout_Tiled);
      Need_DCC_Upd  : constant Boolean := (DCC_Active /= Active_Scanout_DCC);

      procedure Write_Pipe_Tiling (P : Regs.Pipe_Index) is
         Req_Reg : constant Unsigned_32 := Regs.HUBP_Reg (P, VM.HUBP0_DCHUBP_REQ_SIZE_CONFIG);
         Req_Val : constant Unsigned_32 := MMIO.Read_Reg (DMU_Base_2, Req_Reg);
         Swath   : constant Unsigned_32 :=
           (if Tiled then Regs.HUBP_Swath_Height_64KB_R_X else Regs.HUBP_Swath_Height_Linear);
      begin
         MMIO.Write_Reg
           (DMU_Base_2, Regs.HUBP_Reg (P, Regs.HUBP0_DCSURF_ADDR_CONFIG),
            (if Tiled then Regs.HUBP_Addr_Config_GFX1036 else Regs.HUBP_Addr_Config_Linear));
         MMIO.Write_Reg
           (DMU_Base_2, Regs.HUBP_Reg (P, Regs.HUBP0_DCSURF_TILING_CONFIG),
            (if Tiled then Regs.HUBP_Tiling_64KB_R_X else Regs.HUBP_Tiling_Linear));
         MMIO.Write_Reg
           (DMU_Base_2, Req_Reg, (Req_Val and not Regs.HUBP_Swath_Height_Mask) or Swath);
      end Write_Pipe_Tiling;

      procedure Write_Pipe_DCC_Config (P : Regs.Pipe_Index) is
         Pitch_Px : constant Unsigned_32 :=
           (if Screen_Pitch >= 4 then Unsigned_32 (Screen_Pitch / 4) - 1 else 0);
         Meta_P   : constant Unsigned_32 :=
           (if DCC_Active then Meta_Pitch_Px - 1 else 0);
         Pitch_W  : constant Unsigned_32 :=
           (Pitch_Px and 16#3FFF#) or Shift_Left (Meta_P and 16#3FFF#, 16);
      begin
         MMIO.Write_Reg (DMU_Base_2, Regs.HUBP_Reg (P, Regs.HUBPREQ0_SURFACE_PITCH), Pitch_W);
         MMIO.Write_Reg
           (DMU_Base_2, Regs.HUBP_Reg (P, Regs.HUBPREQ0_SURFACE_CONTROL),
            (if DCC_Active then Regs.HUBP_Surface_Control_DCC_64B else Regs.HUBP_Surface_Control_No_DCC));
      end Write_Pipe_DCC_Config;
   begin
      if Active_ODM_Segments = 2 and then Pipe = 0 then
         declare
            Lock_Reg      : constant Unsigned_32 := Regs.OTG_Reg (0, MS.Reg_OTG0_MASTER_UPDATE_LOCK);
            Flip_Ctl_Reg1 : constant Unsigned_32 := Regs.HUBP_Reg (1, Regs.HUBPREQ0_FLIP_CONTROL);
            Addr_Hi_Reg1  : constant Unsigned_32 := Regs.HUBP_Reg (1, Regs.HUBPREQ0_PRIMARY_SURF_ADDR_HI);
            Addr_Lo_Reg1  : constant Unsigned_32 := Regs.HUBP_Reg (1, Regs.HUBPREQ0_PRIMARY_SURF_ADDR);
            Meta_Hi_Reg1  : constant Unsigned_32 := Regs.HUBP_Reg (1, Regs.HUBPREQ0_PRIMARY_META_ADDR_HI);
            Meta_Lo_Reg1  : constant Unsigned_32 := Regs.HUBP_Reg (1, Regs.HUBPREQ0_PRIMARY_META_ADDR);
            Ctl1          : constant Unsigned_32 := MMIO.Read_Reg (DMU_Base_2, Flip_Ctl_Reg1);
            Unlocked1     : constant Unsigned_32 :=
              Ctl1 and not (Regs.FLIP_UPDATE_LOCK_Bit or 16#0000_0002#);
            Locked1       : constant Unsigned_32 := Unlocked1 or Regs.FLIP_UPDATE_LOCK_Bit;
         begin
            MMIO.Write_Reg (DMU_Base_2, Lock_Reg, MS.OTG_LOCK_BIT);
            MMIO.Write_Reg (DMU_Base_2, Flip_Ctl_Reg, Locked);
            MMIO.Write_Reg (DMU_Base_2, Flip_Ctl_Reg1, Locked1);
            if Need_Tile_Upd then
               Write_Pipe_Tiling (0);
               Write_Pipe_Tiling (1);
            end if;
            if Need_DCC_Upd then
               Write_Pipe_DCC_Config (0);
               Write_Pipe_DCC_Config (1);
            end if;
            if DCC_Active then
               MMIO.Write_Reg (DMU_Base_2, Meta_Hi_Reg, Meta_Hi);
               MMIO.Write_Reg (DMU_Base_2, Meta_Lo_Reg, Meta_Lo);
               MMIO.Write_Reg (DMU_Base_2, Meta_Hi_Reg1, Meta_Hi);
               MMIO.Write_Reg (DMU_Base_2, Meta_Lo_Reg1, Meta_Lo);
            end if;
            MMIO.Write_Reg (DMU_Base_2, Addr_Hi_Reg, Addr_Hi);
            MMIO.Write_Reg (DMU_Base_2, Addr_Lo_Reg, Addr_Lo);
            MMIO.Write_Reg (DMU_Base_2, Addr_Hi_Reg1, Addr_Hi);
            MMIO.Write_Reg (DMU_Base_2, Addr_Lo_Reg1, Addr_Lo);
            MMIO.Write_Reg (DMU_Base_2, Flip_Ctl_Reg, Unlocked);
            MMIO.Write_Reg (DMU_Base_2, Flip_Ctl_Reg1, Unlocked1);
            MMIO.Write_Reg (DMU_Base_2, Lock_Reg, 0);
         end;
      else
         MMIO.Write_Reg (DMU_Base_2, Flip_Ctl_Reg, Locked);
         if Need_Tile_Upd then
            Write_Pipe_Tiling (Pipe);
         end if;
         if Need_DCC_Upd then
            Write_Pipe_DCC_Config (Pipe);
         end if;
         if DCC_Active then
            MMIO.Write_Reg (DMU_Base_2, Meta_Hi_Reg, Meta_Hi);
            MMIO.Write_Reg (DMU_Base_2, Meta_Lo_Reg, Meta_Lo);
         end if;
         MMIO.Write_Reg (DMU_Base_2, Addr_Hi_Reg, Addr_Hi);
         MMIO.Write_Reg (DMU_Base_2, Addr_Lo_Reg, Addr_Lo);
         MMIO.Write_Reg (DMU_Base_2, Flip_Ctl_Reg, Unlocked);
      end if;
      if Need_Tile_Upd or else Need_DCC_Upd then
         Active_Scanout_Tiled := Tiled;
         Active_Scanout_DCC   := DCC_Active;
         Log ("radeon-gpu: DCN HUBP scanout tiling -> " &
              (if DCC_Active then "SW_64KB_R_X+DCC (64B_NO_128BCL)"
               elsif Tiled then "SW_64KB_R_X (tiled)"
               else "LINEAR"));
      end if;
   end Arm_HUBP_Flip;

   procedure Ack_DCN_Flip_Interrupt (Pipe : Regs.Pipe_Index) is
      Reg_Off : constant Unsigned_32 := Regs.HUBP_Reg (Pipe, Regs.HUBPREQ0_SURFACE_FLIP_INT);
      Val     : constant Unsigned_32 := MMIO.Read_Reg (DMU_Base_2, Reg_Off);
   begin
      MMIO.Write_Reg (DMU_Base_2, Reg_Off, Val or Regs.FLIP_INT_CLEAR_Bit);
   end Ack_DCN_Flip_Interrupt;

   procedure Ack_DCN_VLine0_Interrupt (Pipe : Regs.Pipe_Index) is
      Reg_Off : constant Unsigned_32 := Regs.OTG_Reg (Pipe, Regs.OTG0_VLINE0_CONTROL);
      Val     : constant Unsigned_32 := MMIO.Read_Reg (DMU_Base_2, Reg_Off);
   begin
      MMIO.Write_Reg (DMU_Base_2, Reg_Off, Val or Regs.OTG_VLINE0_CLEAR_Bit);
   end Ack_DCN_VLine0_Interrupt;

   ---------------------------------------------------------------------------
   --  Hardware cursor helpers (DCN 3.1.5 HUBP + DPP CNVC, 256x256 ARGB8888)
   ---------------------------------------------------------------------------
   procedure Program_Cursor_Attributes_On_Pipe (Pipe : Regs.Pipe_Index) is
      MC_Addr : constant Unsigned_64 := FQ.Cursor_MC_Address (FB_MC_Base);
   begin
      --  Ensure the pipe's cursor CROB SRAM is powered on (especially Pipe 1
      --  when ODM 2:1 combine powers up a pipe UEFI GOP left idle).
      MMIO.Write_Reg (DMU_Base_2, Regs.HUBP_Reg (Pipe, Regs.CURSOR0_0_MEM_PWR_CTRL), 0);
      MMIO.Write_Reg (DMU_Base_2, Regs.HUBP_Reg (Pipe, Regs.CURSOR0_0_SURFACE_ADDR_HI),
                      Unsigned_32 (Shift_Right (MC_Addr, 32) and 16#FFFF#));
      MMIO.Write_Reg (DMU_Base_2, Regs.HUBP_Reg (Pipe, Regs.CURSOR0_0_SURFACE_ADDR),
                      Unsigned_32 (MC_Addr and 16#FFFF_FFFF#));
      MMIO.Write_Reg (DMU_Base_2, Regs.HUBP_Reg (Pipe, Regs.CURSOR0_0_SIZE),
                      Regs.Cursor_Size_Word);
      MMIO.Write_Reg (DMU_Base_2, Regs.HUBP_Reg (Pipe, Regs.HUBPREQ0_CURSOR_SETTINGS),
                      Regs.Cursor_Settings_Word);
      MMIO.Write_Reg (DMU_Base_2, Regs.HUBP_Reg (Pipe, Regs.CURSOR0_0_CONTROL),
                      Regs.Encode_HUBP_Cursor_Control (Enable => False));
      MMIO.Write_Reg (DMU_Base_2, Regs.CNVC_Cur_Reg (Pipe),
                      Regs.Encode_CNVC_Cursor_Control (Enable => False));
   end Program_Cursor_Attributes_On_Pipe;

   procedure Program_Cursor_Attributes is
   begin
      Program_Cursor_Attributes_On_Pipe (Active_Pipe);
   end Program_Cursor_Attributes;

   procedure Set_Cursor_Position (X, Y : Integer; Enable : Boolean) is
   begin
      Cursor_Last_X      := X;
      Cursor_Last_Y      := Y;
      Cursor_Last_Enable := Enable;
      if not Cursor_Ready then
         return;
      end if;

      if Active_ODM_Segments = 2 and then Active_Pipe = 0 and then Screen_Width >= 2 then
         declare
            Half_W  : constant Positive := Screen_Width / 2;
            Right_W : constant Positive := Screen_Width - Half_W;
            Pix_kHz : constant Positive :=
              (if Live_Clock_10kHz > 0 and then Live_Clock_10kHz <= 400_000
               then Live_Clock_10kHz * 10
               else 1_188_000);
            C0      : constant Regs.Cursor_Regs :=
              (if Enable then Regs.Compute_Cursor_Regs_For_Viewport
                                (X, Y, Viewport_X => 0, Viewport_W => Half_W,
                                 Screen_Height => Screen_Height, Pixel_Clk_kHz => Pix_kHz)
               else (Visible => False, others => 0));
            C1      : constant Regs.Cursor_Regs :=
              (if Enable then Regs.Compute_Cursor_Regs_For_Viewport
                                (X, Y, Viewport_X => Half_W, Viewport_W => Right_W,
                                 Screen_Height => Screen_Height, Pixel_Clk_kHz => Pix_kHz)
               else (Visible => False, others => 0));
         begin
            if C0.Visible then
               MMIO.Write_Reg (DMU_Base_2, Regs.HUBP_Reg (0, Regs.CURSOR0_0_POSITION), C0.Pos_Word);
               MMIO.Write_Reg (DMU_Base_2, Regs.HUBP_Reg (0, Regs.CURSOR0_0_HOT_SPOT), C0.Hot_Word);
               MMIO.Write_Reg (DMU_Base_2, Regs.HUBP_Reg (0, Regs.CURSOR0_0_DST_OFFSET), C0.Dst_Word);
            end if;
            if C0.Visible /= Cursor_Shown then
               MMIO.Write_Reg (DMU_Base_2, Regs.HUBP_Reg (0, Regs.CURSOR0_0_CONTROL),
                               Regs.Encode_HUBP_Cursor_Control (Enable => C0.Visible));
               MMIO.Write_Reg (DMU_Base_2, Regs.CNVC_Cur_Reg (0),
                               Regs.Encode_CNVC_Cursor_Control (Enable => C0.Visible));
               Cursor_Shown := C0.Visible;
            end if;

            if C1.Visible then
               MMIO.Write_Reg (DMU_Base_2, Regs.HUBP_Reg (1, Regs.CURSOR0_0_POSITION), C1.Pos_Word);
               MMIO.Write_Reg (DMU_Base_2, Regs.HUBP_Reg (1, Regs.CURSOR0_0_HOT_SPOT), C1.Hot_Word);
               MMIO.Write_Reg (DMU_Base_2, Regs.HUBP_Reg (1, Regs.CURSOR0_0_DST_OFFSET), C1.Dst_Word);
            end if;
            if C1.Visible /= Cursor_Shown_Pipe1 then
               MMIO.Write_Reg (DMU_Base_2, Regs.HUBP_Reg (1, Regs.CURSOR0_0_CONTROL),
                               Regs.Encode_HUBP_Cursor_Control (Enable => C1.Visible));
               MMIO.Write_Reg (DMU_Base_2, Regs.CNVC_Cur_Reg (1),
                               Regs.Encode_CNVC_Cursor_Control (Enable => C1.Visible));
               Cursor_Shown_Pipe1 := C1.Visible;
            end if;
         end;
         return;
      end if;

      declare
         Pix_kHz : constant Positive :=
           (if Live_Clock_10kHz > 0 and then Live_Clock_10kHz <= 400_000
            then Live_Clock_10kHz * 10
            else 297_000);
         Calc    : constant Regs.Cursor_Regs :=
           (if Enable then Regs.Compute_Cursor_Regs_For_Viewport
                             (X, Y, Viewport_X => 0, Viewport_W => Screen_Width,
                              Screen_Height => Screen_Height, Pixel_Clk_kHz => Pix_kHz)
            else (Visible => False, others => 0));
      begin
         if Calc.Visible then
            MMIO.Write_Reg (DMU_Base_2, Regs.HUBP_Reg (Active_Pipe, Regs.CURSOR0_0_POSITION), Calc.Pos_Word);
            MMIO.Write_Reg (DMU_Base_2, Regs.HUBP_Reg (Active_Pipe, Regs.CURSOR0_0_HOT_SPOT), Calc.Hot_Word);
            MMIO.Write_Reg (DMU_Base_2, Regs.HUBP_Reg (Active_Pipe, Regs.CURSOR0_0_DST_OFFSET), Calc.Dst_Word);
         end if;
         if Calc.Visible /= Cursor_Shown then
            MMIO.Write_Reg (DMU_Base_2, Regs.HUBP_Reg (Active_Pipe, Regs.CURSOR0_0_CONTROL),
                            Regs.Encode_HUBP_Cursor_Control (Enable => Calc.Visible));
            MMIO.Write_Reg (DMU_Base_2, Regs.CNVC_Cur_Reg (Active_Pipe),
                            Regs.Encode_CNVC_Cursor_Control (Enable => Calc.Visible));
            Cursor_Shown := Calc.Visible;
         end if;
      end;
   end Set_Cursor_Position;

   ---------------------------------------------------------------------------
   --  Stage 0..4 Bring-up with detailed first-boot diagnostics
   ---------------------------------------------------------------------------
   procedure Log_IP_Record (Item : IPD.IP_Record) is
      Base0 : constant String := (if Item.Num_Bases >= 1 then Hex (Unsigned_64 (Item.Base_Address (0)), 8) else "-");
      Base1 : constant String := (if Item.Num_Bases >= 2 then Hex (Unsigned_64 (Item.Base_Address (1)), 8) else "-");
      Base2 : constant String := (if Item.Num_Bases >= 3 then Hex (Unsigned_64 (Item.Base_Address (2)), 8) else "-");
   begin
      Log ("radeon-gpu: [stage 1] IP " & IPD.HW_ID_Name (Item.HW_ID) &
           " hwid=" & Img (Natural (Item.HW_ID)) &
           " inst=" & Img (Natural (Item.Instance)) &
           " ver=" & Img (Natural (Item.Major)) & "." &
           Img (Natural (Item.Minor)) & "." & Img (Natural (Item.Revision)) &
           " segs=" & Img (Item.Num_Bases) &
           " base0=" & Base0 & " base1=" & Base1 & " base2=" & Base2);
   end Log_IP_Record;

   procedure Init_Stage_0_Mappings is
      Memsize_MiB : Unsigned_32;
      BIF_FB_En   : Unsigned_32;
   begin
      Log ("radeon-gpu: [stage 0] config dev=" & Hex (Unsigned_64 (Config.Device_ID), 4) &
           " rev=" & Hex (Unsigned_64 (Config.Revision_ID), 2) &
           " bar0=" & Hex (Config.BAR0_Base) &
           " bar2=" & Hex (Config.BAR2_Base) &
           " bar5=" & Hex (Config.BAR5_Base, 8) &
           " ih_dma=" & Hex (Config.IH_DMA_Phys));

      MMIO_Mapped := HDev.Map_Device
        (Startup.Mmio,
         Physical        => Config.BAR5_Base,
         Virtual         => Boot.MMIO_Virtual,
         Pages           => Boot.MMIO_BAR_Bytes / Page_Bytes,
         Read_Only       => False,
         Write_Combining => False,
         Large_Pages     => False);
      Log ("radeon-gpu: [stage 0] BAR5 MMIO (512 KiB UC) mapped=" & Boolean'Image (MMIO_Mapped));
      if not MMIO_Mapped then
         return;
      end if;

      --  Map BAR0 (256 MiB VRAM) using Phase 1a PAT Write-Combining + 2 MiB big pages.
      --  Fall back to 4 KiB WC chunks if BAR0 is not 2 MiB aligned.
      if Config.BAR0_Base mod (2 * 1_024 * 1_024) = 0 then
         VRAM_Mapped := HDev.Map_Device
           (Startup.Vram,
            Physical        => Config.BAR0_Base,
            Virtual         => Boot.VRAM_Virtual,
            Pages           => Boot.VRAM_Aperture_Bytes / Page_Bytes,
            Read_Only       => False,
            Write_Combining => True,
            Large_Pages     => True);
      end if;
      Log ("radeon-gpu: [stage 0] BAR0 VRAM (256 MiB WC 2MiB) mapped=" & Boolean'Image (VRAM_Mapped));

      if Config.BAR2_Base /= 0 and then Config.BAR2_Base mod (2 * 1_024 * 1_024) = 0 then
         Doorbell_Mapped := HDev.Map_Device
           (Startup.Doorbell,
            Physical        => Config.BAR2_Base,
            Virtual         => Boot.Doorbell_Virtual,
            Pages           => Boot.Doorbell_BAR_Bytes / Page_Bytes,
            Read_Only       => False,
            Write_Combining => True,
            Large_Pages     => True);
      end if;
      Log ("radeon-gpu: [stage 0] BAR2 Doorbell (2 MiB WC 2MiB) mapped=" & Boolean'Image (Doorbell_Mapped));

      Memsize_MiB := MMIO.Read_Reg (NBIO_Base_2, Regs.NBIO_Reg_CONFIG_MEMSIZE);
      BIF_FB_En   := MMIO.Read_Reg (NBIO_Base_2, Regs.NBIO_Reg_BIF_FB_EN);
      Log ("radeon-gpu: [stage 0] RCC_CONFIG_MEMSIZE=" & Img (Natural (Memsize_MiB)) &
           " MiB BIF_FB_EN=" & Hex (Unsigned_64 (BIF_FB_En), 8));
   end Init_Stage_0_Mappings;

   procedure Init_Stage_1_IP_Discovery is
      Memsize_MiB : constant Unsigned_32 :=
        MMIO.Read_Reg (NBIO_Base_2, Regs.NBIO_Reg_CONFIG_MEMSIZE);
      Blob        : IPD.Blob_Bytes (0 .. IPD.Max_Blob_Bytes - 1);
      TMR_Offset  : Unsigned_64;
   begin
      if Memsize_MiB = 0 or else Memsize_MiB = 16#FFFF_FFFF# then
         Log ("radeon-gpu: [stage 1] RCC_CONFIG_MEMSIZE invalid (" &
              Hex (Unsigned_64 (Memsize_MiB), 8) & "); using Granite Ridge default IP bases",
              CuBit.Log_Records.Warning);
         IP_Table := IPD.Default_Granite_Ridge_Table;
      else
         TMR_Offset := Shift_Left (Unsigned_64 (Memsize_MiB), 20) - IPD.TMR_From_Top_Bytes;
         Log ("radeon-gpu: [stage 1] reading IP Discovery TMR at vram+" & Hex (TMR_Offset) &
              " (" & Img (IPD.Max_Blob_Bytes) & " bytes via MM_INDEX/MM_DATA)");
         MMIO.Read_VRAM_Indirect_Blob (TMR_Offset, Blob);
         IP_Table := IPD.Parse (Blob);
         Log ("radeon-gpu: [stage 1] IP Discovery status=" & IPD.Parse_Status'Image (IP_Table.Status) &
              " ver=" & Img (Natural (IP_Table.Version_Major)) & "." &
              Img (Natural (IP_Table.Version_Minor)) &
              " size=" & Img (Natural (IP_Table.Binary_Size)) &
              " ip_ver=" & Img (Natural (IP_Table.IP_Table_Ver)) &
              " dies=" & Img (Natural (IP_Table.Num_Dies)) &
              " ips=" & Img (IP_Table.Count) &
              " dropped=" & Img (IP_Table.Dropped) &
              " csum=" & Hex (Unsigned_64 (IP_Table.Computed_Csum), 4) &
              "/" & Hex (Unsigned_64 (IP_Table.Expected_Csum), 4));
         if IP_Table.Status /= IPD.Parsed then
            Log ("radeon-gpu: [stage 1] TMR parse failed; falling back to Granite Ridge IP bases",
                 CuBit.Log_Records.Warning);
            IP_Table := IPD.Default_Granite_Ridge_Table;
         end if;
      end if;

      --  Classify GPU architecture, DCN generation, and ReBAR vs 256 MiB VRAM
      --  aperture plan from PCI IDs + parsed IP Discovery table.
      declare
         Prof : constant Fam.GPU_Profile :=
           Fam.Identify_GPU (Boot.AMD_Vendor_ID, Config.Device_ID, IP_Table);
         Aper : constant Fam.VRAM_Aperture_Plan :=
           Fam.Plan_VRAM_Aperture (Memsize_MiB, Boot.VRAM_Aperture_Bytes);
      begin
         Log ("radeon-gpu: [stage 1] family arch=" & Fam.GPU_Architecture'Image (Prof.Arch) &
              " dgpu=" & Boolean'Image (Prof.Is_Discrete) &
              " dcn=" & Fam.DCN_Generation'Image (Prof.DCN.Gen) &
              " pipes=" & Img (Prof.DCN.Max_Pipes) &
              " rebar=" & Boolean'Image (Aper.Has_Full_ReBAR) &
              " vis_mib=" & Img64 (Aper.CPU_Visible_VRAM_Bytes / 1_048_576) &
              " invis_mib=" & Img64 (Aper.Invisible_VRAM_Bytes / 1_048_576));
      end;

      --  Dump every key IP block for first-boot verification and capture bases.
      declare
         Key_HWIDs : constant array (1 .. 10) of Unsigned_16 :=
           [IPD.HWID_DMU, IPD.HWID_OSSSYS, IPD.HWID_NBIF, IPD.HWID_GC, IPD.HWID_SDMA0,
            IPD.HWID_MMHUB, IPD.HWID_ATHUB, IPD.HWID_HDP, IPD.HWID_MP0, IPD.HWID_MP1];
      begin
         for Hw of Key_HWIDs loop
            declare
               Found : constant IPD.Lookup_Result := IPD.Find (IP_Table, Hw, 0);
            begin
               if Found.Found then
                  Log_IP_Record (Found.Item);
                  if Hw = IPD.HWID_DMU and then Found.Item.Num_Bases >= 4 then
                     DMU_Base_1 := Found.Item.Base_Address (1);
                     DMU_Base_2 := Found.Item.Base_Address (2);
                     DMU_Base_3 := Found.Item.Base_Address (3);
                  elsif Hw = IPD.HWID_DMU and then Found.Item.Num_Bases >= 3 then
                     DMU_Base_1 := Found.Item.Base_Address (1);
                     DMU_Base_2 := Found.Item.Base_Address (2);
                  elsif Hw = IPD.HWID_OSSSYS and then Found.Item.Num_Bases >= 1 then
                     OSS_Base_0 := Found.Item.Base_Address (0);
                  elsif Hw = IPD.HWID_NBIF and then Found.Item.Num_Bases >= 3 then
                     NBIO_Base_2 := Found.Item.Base_Address (2);
                  elsif Hw = IPD.HWID_GC and then Found.Item.Num_Bases >= 2 then
                     GC_Base_0 := Found.Item.Base_Address (0);
                     GC_Base_1 := Found.Item.Base_Address (1);
                  elsif Hw = IPD.HWID_GC and then Found.Item.Num_Bases >= 1 then
                     GC_Base_0 := Found.Item.Base_Address (0);
                  elsif Hw = IPD.HWID_SDMA0 and then Found.Item.Num_Bases >= 1 then
                     SDMA0_Base_0 := Found.Item.Base_Address (0);
                  elsif Hw = IPD.HWID_MMHUB and then Found.Item.Num_Bases >= 2 then
                     MMHUB_Base_1 := Found.Item.Base_Address (1);
                  elsif Hw = IPD.HWID_HDP and then Found.Item.Num_Bases >= 1 then
                     HDP_Base_0 := Found.Item.Base_Address (0);
                  elsif Hw = IPD.HWID_MP0 and then Found.Item.Num_Bases >= 1 then
                     MP0_Base_0 := Found.Item.Base_Address (0);
                  elsif Hw = IPD.HWID_MP1 and then Found.Item.Num_Bases >= 1 then
                     MP1_Base_0 := Found.Item.Base_Address (0);
                  end if;
               end if;
            end;
         end loop;
      end;
      Log ("radeon-gpu: [stage 1] active bases DMU[2]=" & Hex (Unsigned_64 (DMU_Base_2), 8) &
           " OSSSYS[0]=" & Hex (Unsigned_64 (OSS_Base_0), 8) &
           " NBIF[2]=" & Hex (Unsigned_64 (NBIO_Base_2), 8));
   end Init_Stage_1_IP_Discovery;

   procedure Init_Stage_2_Scan_DCN_Pipes is
      VM_FB_Base : constant Unsigned_64 :=
        Regs.Decode_VM_FB_Addr (MMIO.Read_Reg (DMU_Base_2, Regs.DCHUBBUB_VM_FB_LOCATION_BASE));
      VM_FB_Top  : constant Unsigned_64 :=
        Regs.Decode_VM_FB_Addr (MMIO.Read_Reg (DMU_Base_2, Regs.DCHUBBUB_VM_FB_LOCATION_TOP));
      VM_FB_Off  : constant Unsigned_64 :=
        Regs.Decode_VM_FB_Addr (MMIO.Read_Reg (DMU_Base_2, Regs.DCHUBBUB_VM_FB_OFFSET));
      GOP_MC     : Unsigned_64 := 0;
   begin
      Log ("radeon-gpu: [stage 2] DCHUBBUB vm_fb_base=" & Hex (VM_FB_Base) &
           " vm_fb_top=" & Hex (VM_FB_Top) &
           " vm_fb_off=" & Hex (VM_FB_Off));
      FB_VRAM_Offset := VM_FB_Off;
      Pipe_Found := False;
      for P in Regs.Pipe_Index loop
         declare
            Raw : constant Regs.Raw_Pipe_Regs := Read_Pipe (P);
            Dec : constant Regs.Decoded_Pipe  := Regs.Decode_Pipe (Raw);
         begin
            Log ("radeon-gpu: [stage 2] pipe " & Img (P) &
                 " otg_en=" & Boolean'Image (Dec.OTG_Enabled) &
                 " blank=" & Boolean'Image (Dec.HUBP_Blanked) &
                 " active=" & Img (Dec.Active_Width) & "x" & Img (Dec.Active_Height) &
                 " vp=" & Img (Dec.Viewport_Width) & "x" & Img (Dec.Viewport_Height) &
                 " total=" & Img (Dec.Total_Width) & "x" & Img (Dec.Total_Height) &
                 " pitch_px=" & Img (Dec.Pitch_Pixels) &
                 " fmt=" & Hex (Unsigned_64 (Dec.Pixel_Format), 2) &
                 " mc=" & Hex (Dec.Primary_MC_Addr) &
                 " inuse=" & Hex (Dec.Earliest_MC_Addr) &
                 " fctl=" & Hex (Unsigned_64 (Raw.Flip_Control), 8) &
                 " frame=" & Img64 (Unsigned_64 (Dec.Frame_Count)) &
                 " pos=" & Img (Dec.Horz_Count) & "," & Img (Dec.Vert_Count));
            if not Pipe_Found and then Regs.Valid_Firmware_Scanout (Dec) then
               Pipe_Found    := True;
               Active_Pipe   := P;
               GOP_MC        := Dec.Primary_MC_Addr;
               if VM_FB_Base /= 0 and then Dec.Primary_MC_Addr >= VM_FB_Base
                 and then Dec.Primary_MC_Addr - VM_FB_Base < Boot.VRAM_Aperture_Bytes
               then
                  FB_MC_Base := VM_FB_Base;
               else
                  FB_MC_Base := Dec.Primary_MC_Addr;
               end if;
               Screen_Width  := Dec.Scanout_Width;
               Screen_Height := Dec.Scanout_Height;
               Screen_Pitch  := Dec.Pitch_Bytes;
               Frame_Bytes   := Unsigned_64 (Screen_Pitch) * Unsigned_64 (Screen_Height);
               Frame_Pages   := (Frame_Bytes + Page_Bytes - 1) / Page_Bytes;
            end if;
         end;
      end loop;

      if Pipe_Found then
         Active_Scanout_Tiled :=
           (MMIO.Read_Reg (DMU_Base_2, Regs.HUBP_Reg (Active_Pipe, Regs.HUBP0_DCSURF_TILING_CONFIG))
            and 16#1F#) /= 0;
         Active_Scanout_DCC :=
           (MMIO.Read_Reg (DMU_Base_2, Regs.HUBP_Reg (Active_Pipe, Regs.HUBPREQ0_SURFACE_CONTROL))
            and 16#02#) /= 0;
         Log ("radeon-gpu: [stage 2] SELECTED firmware pipe " & Img (Active_Pipe) &
              " " & Img (Screen_Width) & "x" & Img (Screen_Height) &
              " pitch=" & Img (Screen_Pitch) &
              " frame_bytes=" & Img64 (Frame_Bytes) &
              " fb_mc_base=" & Hex (FB_MC_Base) &
              " gop_vram_off=" & Hex (GOP_MC - FB_MC_Base) &
              " addr_cfg=" & Hex (Unsigned_64 (MMIO.Read_Reg (DMU_Base_2, Regs.HUBP_Reg (Active_Pipe, 16#05E6#))), 8) &
              " tile_cfg=" & Hex (Unsigned_64 (MMIO.Read_Reg (DMU_Base_2, Regs.HUBP_Reg (Active_Pipe, 16#05E7#))), 8) &
              " req_sz=" & Hex (Unsigned_64 (MMIO.Read_Reg (DMU_Base_2, Regs.HUBP_Reg (Active_Pipe, VM.HUBP0_DCHUBP_REQ_SIZE_CONFIG))), 8));
      else
         Log ("radeon-gpu: [stage 2] no active DCN 3.1.5 firmware pipe found; retaining UEFI GOP",
              CuBit.Log_Records.Warning);
      end if;
   end Init_Stage_2_Scan_DCN_Pipes;

   procedure Init_Stage_3_IH_And_MSI is
      Has_IRQ_Cap : constant Boolean :=
        Startup.Device.Present and then
        CuBit.Device_Interrupts.Block_Of (Startup.Device.Value).Valid;
      Ring_Phys   : Unsigned_64;
      WPTR_Phys   : Unsigned_64;
      Dummy_Phys  : Unsigned_64;
      Int_Cntl    : Unsigned_32;
      RB_Cntl     : Unsigned_32;
   begin
      if not Pipe_Found then
         return;
      end if;

      if not Has_IRQ_Cap or else
        (not VRAM_Mapped and then Config.IH_DMA_Phys = 0)
      then
         Log ("radeon-gpu: [stage 3] IH/MSI skipped (ih_dma=" & Hex (Config.IH_DMA_Phys) &
              " vram=" & Boolean'Image (VRAM_Mapped) &
              " irq_cap=" & Boolean'Image (Has_IRQ_Cap) &
              "); using OTG/EARLIEST_INUSE poll latch",
              CuBit.Log_Records.Warning);
         return;
      end if;

      --  On AMD APUs (navi10_ih.c: AMD_IS_APU => use_bus_addr=false, MC_SPACE=4),
      --  place the 4 KiB IH ring + WPTR writeback + dummy page inside BAR0 VRAM
      --  (zero GART/sysmem translation required; CPU reads directly via BAR0 WC).
      if VRAM_Mapped and then FB_MC_Base /= 0 and then
        FB_MC_Base <= Unsigned_64'Last - Boot.VRAM_Aperture_Bytes
      then
         IH_In_VRAM := True;
         MMIO.Fill_32 (Boot.VRAM_Virtual + FQ.IH_VRAM_Offset, FQ.IH_VRAM_Bytes, 0);
         MMIO.Write_Fence;
         Ring_Phys  := FQ.VRAM_MC_Address (FB_MC_Base, FQ.IH_Ring_VRAM_Offset);
         WPTR_Phys  := FQ.VRAM_MC_Address (FB_MC_Base, FQ.IH_WPTR_VRAM_Offset);
         Dummy_Phys := FQ.VRAM_MC_Address (FB_MC_Base, FQ.IH_Dummy_VRAM_Offset);
      else
         IH_In_VRAM := False;
         MMIO.Zero_DMA (Boot.IH_DMA_Virtual, Boot.IH_DMA_Bytes);
         Ring_Phys  := Config.IH_DMA_Phys + Boot.IH_Ring_Offset;
         WPTR_Phys  := Config.IH_DMA_Phys + Boot.IH_WPTR_Offset;
         Dummy_Phys := Config.IH_DMA_Phys + Boot.IH_Dummy_Offset;
      end if;

      --  Disable IH ring cleanly before reprogramming.
      RB_Cntl := MMIO.Read_Reg (OSS_Base_0, Regs.IH_Reg_RB_CNTL);
      MMIO.Write_Reg (OSS_Base_0, Regs.IH_Reg_RB_CNTL,
                      RB_Cntl and not (Regs.IH_RB_ENABLE_Bit or Regs.IH_ENABLE_INTR_Bit));

      --  OSSSYS 5.2.1 (Granite Ridge / Raphael): program IH_CHICKEN (0x18D).
      declare
         Chicken_Before : constant Unsigned_32 :=
           MMIO.Read_Reg (OSS_Base_0, Regs.IH_Reg_CHICKEN_Sienna_Cichlid);
         Chicken_After  : Unsigned_32;
      begin
         if not IH_In_VRAM then
            MMIO.Write_Reg (OSS_Base_0, Regs.IH_Reg_CHICKEN_Sienna_Cichlid,
                            Chicken_Before or Regs.IH_CHICKEN_MC_SPACE_GPA_Bit);
         end if;
         Chicken_After := MMIO.Read_Reg (OSS_Base_0, Regs.IH_Reg_CHICKEN_Sienna_Cichlid);
         Log ("radeon-gpu: [stage 3] IH_CHICKEN(0x18D) " &
              Hex (Unsigned_64 (Chicken_Before), 8) & " -> " &
              Hex (Unsigned_64 (Chicken_After), 8) &
              " space=" & (if IH_In_VRAM then "VRAM(4)" else "GPA(1)"));
      end;

      --  Program NBIO interrupt control (snoopable IH ring, dummy page).
      MMIO.Write_Reg (NBIO_Base_2, Regs.NBIO_Reg_INTERRUPT_CNTL2,
                      Unsigned_32 (Shift_Right (Dummy_Phys, 8) and 16#FFFF_FFFF#));
      Int_Cntl := MMIO.Read_Reg (NBIO_Base_2, Regs.NBIO_Reg_INTERRUPT_CNTL);
      Int_Cntl := Int_Cntl and not (Regs.NBIO_INT_CNTL_DUMMY_RD_OVERRIDE
                                    or Regs.NBIO_INT_CNTL_REQ_NONSNOOP_EN);
      MMIO.Write_Reg (NBIO_Base_2, Regs.NBIO_Reg_INTERRUPT_CNTL, Int_Cntl);

      --  Program IH ring 0 base (40-bit phys/MC >> 8), WPTR writeback, zero ptrs.
      MMIO.Write_Reg (OSS_Base_0, Regs.IH_Reg_RB_BASE,
                      Unsigned_32 (Shift_Right (Ring_Phys, 8) and 16#FFFF_FFFF#));
      MMIO.Write_Reg (OSS_Base_0, Regs.IH_Reg_RB_BASE_HI,
                      Unsigned_32 (Shift_Right (Ring_Phys, 40) and 16#FF#));
      MMIO.Write_Reg (OSS_Base_0, Regs.IH_Reg_RB_WPTR_ADDR_LO,
                      Unsigned_32 (WPTR_Phys and 16#FFFF_FFFF#));
      MMIO.Write_Reg (OSS_Base_0, Regs.IH_Reg_RB_WPTR_ADDR_HI,
                      Unsigned_32 (Shift_Right (WPTR_Phys, 32) and 16#FFFF#));
      MMIO.Write_Reg (OSS_Base_0, Regs.IH_Reg_RB_WPTR, 0);
      MMIO.Write_Reg (OSS_Base_0, Regs.IH_Reg_RB_RPTR, 0);
      MMIO.Write_Reg (OSS_Base_0, Regs.IH_Reg_DOORBELL_RPTR, 0);
      IH_RPTR_Bytes := 0;

      --  Enable IH ring 0 using navi10_ih_toggle_ring_interrupts sequence:
      --  pulse WPTR_OVERFLOW_CLEAR 0 -> 1 -> 0, then enable ENABLE_INTR.
      MSI_Enabled := False;
      MMIO.Write_Reg (OSS_Base_0, Regs.IH_Reg_RB_CNTL,
                      Regs.Encode_IH_RB_CNTL (Enable_Ring => True, Enable_Intr => False,
                                              Enable_MSI_Rearm => False, Clear_Overflow => False,
                                              Use_VRAM => IH_In_VRAM));
      MMIO.Write_Reg (OSS_Base_0, Regs.IH_Reg_RB_CNTL,
                      Regs.Encode_IH_RB_CNTL (Enable_Ring => True, Enable_Intr => False,
                                              Enable_MSI_Rearm => False, Clear_Overflow => True,
                                              Use_VRAM => IH_In_VRAM));
      RB_Cntl := Regs.Encode_IH_RB_CNTL
        (Enable_Ring => True, Enable_Intr => True, Enable_MSI_Rearm => False,
         Clear_Overflow => False, Use_VRAM => IH_In_VRAM);
      MMIO.Write_Reg (OSS_Base_0, Regs.IH_Reg_RB_CNTL, RB_Cntl);
      IH_Armed := True;

      --  Enable DCN HUBP flip interrupt on Active_Pipe (clear any stale latch first).
      declare
         Flip_Int_Reg : constant Unsigned_32 :=
           Regs.HUBP_Reg (Active_Pipe, Regs.HUBPREQ0_SURFACE_FLIP_INT);
      begin
         MMIO.Write_Reg (DMU_Base_2, Flip_Int_Reg,
                         Regs.FLIP_INT_MASK_Bit or Regs.FLIP_INT_CLEAR_Bit);
      end;

      Log ("radeon-gpu: [stage 3] IH 5.2.1 armed ring_phys=" & Hex (Ring_Phys) &
           " wptr_phys=" & Hex (WPTR_Phys) &
           " rb_cntl=" & Hex (Unsigned_64 (RB_Cntl), 8) &
           " (PCI MSI enable deferred to devmgr loop)");
   end Init_Stage_3_IH_And_MSI;

   procedure Rotate_Scanout_Secret is
      function Mix64 (X : Unsigned_64) return Unsigned_64 is
         Z : Unsigned_64 := X + 16#9E37_79B9_7F4A_7C15#;
      begin
         Z := (Z xor Shift_Right (Z, 30)) * 16#BF58_476D_1CE4_E5B9#;
         Z := (Z xor Shift_Right (Z, 27)) * 16#94D0_49BB_1331_11EB#;
         return Z xor Shift_Right (Z, 31);
      end Mix64;
      Seed : Unsigned_64;
   begin
      Scanout_Secret_Gen := Scanout_Secret_Gen + 1;
      Seed := Now_Us xor FB_MC_Base xor FB_VRAM_Offset xor Shift_Left (Scanout_Secret_Gen, 32)
              xor Unsigned_64 (Screen_Width) xor Shift_Left (Unsigned_64 (Screen_Height), 16);
      Scanout_Secret_Lo := Mix64 (Seed);
      Scanout_Secret_Hi := Mix64 (Scanout_Secret_Lo xor 16#D1B5_4A32_D192_ED03#);
      if Scanout_Secret_Lo = 0 then
         Scanout_Secret_Lo := 16#517C_C1B7_2722_0A95#;
      end if;
      if Scanout_Secret_Hi = 0 then
         Scanout_Secret_Hi := 16#2545_F491_4F6C_DD1D#;
      end if;
      Scanout_ZC_Session := 0;
      Scanout_ZC_Bound   := [others => False];
      Scanout_ZC_Tiled   := [others => False];
      Scanout_ZC_DCC     := [others => False];
      Scanout_ZC_Meta_Pitch := [others => 0];
      Scanout_ZC_Used    := [others => False];
   end Rotate_Scanout_Secret;

   procedure Init_Stage_4_Scanout_And_Cursor is
      All_Buffers_OK : Boolean := True;
      Mapped_Addr    : System.Address;
   begin
      if not Pipe_Found or else not VRAM_Mapped then
         Log ("radeon-gpu: [stage 4] scanout takeover skipped (pipe=" &
              Boolean'Image (Pipe_Found) & " vram=" & Boolean'Image (VRAM_Mapped) & ")",
              CuBit.Log_Records.Warning);
         return;
      end if;

      if Frame_Bytes = 0 or else Frame_Bytes > FQ.Max_Frame_Bytes then
         Log ("radeon-gpu: [stage 4] frame size " & Img64 (Frame_Bytes) &
              " exceeds 32 MiB slot budget; retaining UEFI GOP",
              CuBit.Log_Records.Warning);
         return;
      end if;

      if FB_MC_Base > Unsigned_64'Last - Boot.VRAM_Aperture_Bytes then
         Log ("radeon-gpu: [stage 4] invalid FB_MC_Base " & Hex (FB_MC_Base),
              CuBit.Log_Records.Warning);
         return;
      end if;

      --  Allocate 3 cacheable WB RAM CAP_MEMORY scanout buffers (lent to display/desktop).
      for I in FQ.Buffer_Index loop
         if MO.Create (MO.Own_Process, Frame_Pages, Writable => True,
                       Item => Scanout_Mem (I), Grant => True) /= MO_A.Done
           or else MO.Map (Scanout_Mem (I), Writable => True, Address => Mapped_Addr) /= MO_A.Done
         then
            All_Buffers_OK := False;
            Log ("radeon-gpu: [stage 4] failed to create/map scanout buffer " & Img (I),
                 CuBit.Log_Records.Warning);
            exit;
         end if;
         Scanout_VA (I) := Unsigned_64 (To_Integer (Mapped_Addr));
         Log ("radeon-gpu: [stage 4] slot " & Img (I) &
              " ram_va=" & Hex (Scanout_VA (I)) &
              " vram_mc=" & Hex (FQ.Slot_MC_Address (FB_MC_Base, I)) &
              " pages=" & Img64 (Frame_Pages));
      end loop;

      if All_Buffers_OK then
         for I in FQ.Buffer_Index loop
            Slot_Dirty (I)    := True;
            Slot_Dirty_X0 (I) := 0;
            Slot_Dirty_Y0 (I) := 0;
            Slot_Dirty_X1 (I) := Screen_Width - 1;
            Slot_Dirty_Y1 (I) := Screen_Height - 1;
         end loop;
         FQ.Activate (Flip_State);
         Rotate_Scanout_Secret;
         Log ("radeon-gpu: [stage 4] triple-buffered DCN 3.1.5 takeover READY on pipe " &
              Img (Active_Pipe) & " (" & Img (Screen_Width) & "x" & Img (Screen_Height) & ")");
      end if;

      --  Allocate 256 KiB (64-page) WB RAM cursor staging buffer + VRAM cursor slot.
      if MO.Create (MO.Own_Process, FQ.Cursor_VRAM_Bytes / Page_Bytes, Writable => True,
                    Item => Cursor_Mem, Grant => True) = MO_A.Done
        and then MO.Map (Cursor_Mem, Writable => True, Address => Mapped_Addr) = MO_A.Done
      then
         Cursor_VA := Unsigned_64 (To_Integer (Mapped_Addr));
         MMIO.Fill_32 (Boot.VRAM_Virtual + FQ.Cursor_VRAM_Offset, FQ.Cursor_VRAM_Bytes, 0);
         Program_Cursor_Attributes;
         Cursor_Ready := True;
         Log ("radeon-gpu: [stage 4] hardware cursor READY (256x256 ARGB8888 mc=" &
              Hex (FQ.Cursor_MC_Address (FB_MC_Base)) & ")");
      else
         Log ("radeon-gpu: [stage 4] hardware cursor buffer allocation failed",
              CuBit.Log_Records.Warning);
      end if;
   end Init_Stage_4_Scanout_And_Cursor;

   ---------------------------------------------------------------------------
   --  Stage 5 (Phase 2b): DCN 3.1.5 DDC/I2C EDID + DisplayID, HPD, and Modeset
   ---------------------------------------------------------------------------
   procedure Execute_I2C_Plan
     (Engine   : DDC.DDC_Index;
      Plan     : DDC.EDID_Chunk_Plan;
      Read_Out : out DDC.Write_Byte_Array;
      Read_16  : out Cat.Block;
      Base_Off : Natural;
      Outcome  : out DDC.I2C_Outcome)
   is
      Arb_Reg  : constant Unsigned_32 := DMU_Base_2 + DDC.Reg_DC_I2C_ARBITRATION;
      Ctrl_Reg : constant Unsigned_32 := DMU_Base_2 + DDC.Reg_DC_I2C_CONTROL;
      Stat_Reg : constant Unsigned_32 := DMU_Base_2 + DDC.Reg_DC_I2C_SW_STATUS;
      Data_Reg : constant Unsigned_32 := DMU_Base_2 + DDC.Reg_DC_I2C_DATA;
      Owned    : Boolean := False;
      Val      : Unsigned_32;
   begin
      Read_Out := [others => 0];
      Outcome  := DDC.Timeout;

      --  Acquire hardware I2C arbitration from DMCU/HW.
      MMIO.Write_Reg (0, Arb_Reg, DDC.I2C_ARB_SW_USE_REQ);
      for Poll in 1 .. 2_000 loop
         if DDC.Arbitration_SW_Owned (MMIO.Read_Reg (0, Arb_Reg)) then
            Owned := True;
            exit;
         end if;
      end loop;
      if not Owned then
         MMIO.Write_Reg (0, Arb_Reg, DDC.I2C_ARB_SW_DONE);
         return;
      end if;

      --  Configure 100 kHz Standard Mode DDC speed & enable engine.
      MMIO.Write_Reg (0, DDC.DDC_Speed_Reg (DMU_Base_2, Engine),
                      DDC.Encode_DDC_Speed (DDC.Compute_Prescale));
      MMIO.Write_Reg (0, DDC.DDC_Setup_Reg (DMU_Base_2, Engine),
                      DDC.Encode_DDC_Setup (Enable => True));

      --  Reset SW status (and pulse I2C soft-reset if controller was left stuck
      --  after a hot-unplug mid-transaction) and select DDC engine + count.
      if DDC.Decode_SW_Status (MMIO.Read_Reg (0, Stat_Reg)) = DDC.Busy then
         MMIO.Write_Reg (0, Ctrl_Reg,
                         DDC.Encode_I2C_Control (Engine, Plan.Tx_Count, Go => False,
                                                 Soft_Reset => True, SW_Status_Reset => True));
         MMIO.Write_Reg (0, Ctrl_Reg,
                         DDC.Encode_I2C_Control (Engine, Plan.Tx_Count, Go => False,
                                                 Soft_Reset => False, SW_Status_Reset => True));
      else
         MMIO.Write_Reg (0, Ctrl_Reg,
                         DDC.Encode_I2C_Control (Engine, Plan.Tx_Count, Go => False,
                                                 SW_Status_Reset => True));
      end if;

      for T in 0 .. Plan.Tx_Count - 1 loop
         MMIO.Write_Reg (0, DDC.Transaction_Reg (DMU_Base_2, T), Plan.Transactions (T));
      end loop;

      for I in 0 .. Plan.Write_Len - 1 loop
         MMIO.Write_Reg (0, Data_Reg,
                         DDC.Encode_Data_Write (Plan.Write_Bytes (I),
                                                Set_Index => (I = 0),
                                                Start_Index => 0));
      end loop;

      --  Trigger transaction and poll SW_DONE (bounded timeout ~20 ms).
      MMIO.Write_Reg (0, Ctrl_Reg,
                      DDC.Encode_I2C_Control (Engine, Plan.Tx_Count, Go => True));

      for Poll in 1 .. 40_000 loop
         Outcome := DDC.Decode_SW_Status (MMIO.Read_Reg (0, Stat_Reg));
         exit when Outcome /= DDC.Busy;
      end loop;

      if Outcome = DDC.Done_OK then
         MMIO.Write_Reg (0, Data_Reg, DDC.Encode_Data_Read_Start (Plan.Read_Start_Idx));
         for I in 0 .. Plan.Read_Len - 1 loop
            Val := MMIO.Read_Reg (0, Data_Reg);
            if Base_Off + I <= Read_16'Last then
               Read_16 (Base_Off + I) := DDC.Decode_Data_Byte (Val);
            end if;
            if I <= Read_Out'Last then
               Read_Out (I) := DDC.Decode_Data_Byte (Val);
            end if;
         end loop;
      end if;

      MMIO.Write_Reg (0, Arb_Reg, DDC.I2C_ARB_SW_DONE);
   end Execute_I2C_Plan;

   function Read_EDID_Block
     (Engine    : DDC.DDC_Index;
      Block_Idx : Natural;
      Out_Block : out Cat.Block) return Boolean
   is
      Small   : DDC.Write_Byte_Array := [others => 0];
      Outcome : DDC.I2C_Outcome;
   begin
      Out_Block := [others => 0];
      if Block_Idx >= DDC.Max_EDID_Blocks then
         return False;
      end if;
      for Chunk in 0 .. (DDC.EDID_Block_Bytes / DDC.EDID_Chunk_Bytes) - 1 loop
         declare
            Local_Off  : constant Natural := Chunk * DDC.EDID_Chunk_Bytes;
            Global_Off : constant Natural := Block_Idx * DDC.EDID_Block_Bytes + Local_Off;
            Plan       : constant DDC.EDID_Chunk_Plan :=
              DDC.Plan_EDID_Read (Global_Off, DDC.EDID_Chunk_Bytes);
         begin
            Execute_I2C_Plan (Engine, Plan, Small, Out_Block, Local_Off, Outcome);
            if Outcome /= DDC.Done_OK then
               return False;
            end if;
         end;
      end loop;
      return Cat.Valid_Checksum (Out_Block);
   end Read_EDID_Block;

   function To_OM_Admission (V : MS.Admission_Verdict) return OM.Admission is
     (case V is
         when MS.Admitted         => OM.Admitted,
         when MS.Invalid_Timing   => OM.Sync_Unsupported,
         when MS.Frame_Too_Large  => OM.Above_Scanout_Buffers,
         when MS.Clock_Too_High   => OM.Above_Source_Clock,
         when MS.Needs_FRL_Or_DSC => OM.Above_Sink_Clock,
         when MS.Needs_DSC        => OM.Above_Sink_Clock);

   function To_OM_Identity (Item : Cat.Identity) return OM.Monitor_Identity is
      Res : OM.Monitor_Identity;
   begin
      for I in 1 .. 3 loop
         if Item.Vendor (I) in 'A' .. 'Z' then
            Res.Vendor (I) := Item.Vendor (I);
         else
            Res.Vendor (I) := '?';
         end if;
      end loop;
      Res.Product   := Item.Product;
      Res.Serial    := Item.Serial;
      Res.Name_Last := OM.Name_Count (Item.Name.Length);
      for I in 1 .. Item.Name.Length loop
         if Item.Name.Text (I) in OM.Name_Character then
            Res.Name (I) := Item.Name.Text (I);
         else
            Res.Name (I) := '?';
         end if;
      end loop;
      return Res;
   end To_OM_Identity;

   procedure Refresh_EDID_Catalog (Allow_Retry_Wait : Boolean := True) is
      Found_Engine : Boolean := False;
      Admitted_Cnt : Natural := 0;
      Best_Idx     : Natural := 0;
      Best_mHz     : Unsigned_32 := 0;
      Max_Retry    : constant Natural := (if Allow_Retry_Wait then 1 else 0);
   begin
      EDID_Valid     := False;
      EDID_Ext_Count := 0;
      Mode_List.Count := 0;
      Live_Mode_Idx  := 0;
      Live_Clock_10kHz := 0;

      --  Prefer the DDC engine whose corresponding HPD pin reports Connected.
      --  Skip unconnected DDC engines on the initial pass whenever at least
      --  one HPD pin reports Connected so boot never pays I2C timeouts on
      --  empty ports (BOOT-003.3). Fall back to scanning all DDC engines only
      --  if no HPD pin reports Connected or Retry > 0.
      for Retry in 0 .. Max_Retry loop
         declare
            Any_HPD_Connected : Boolean := False;
         begin
            for E in DDC.DDC_Index loop
               if DDC.HPD_Connected (MMIO.Read_Reg (0, DDC.HPD_Int_Status_Reg (DMU_Base_2, E))) then
                  Any_HPD_Connected := True;
                  exit;
               end if;
            end loop;
            for Pass in 0 .. 1 loop
               exit when Found_Engine;
               exit when Pass = 1 and then Any_HPD_Connected and then Retry = 0;
               for E in DDC.DDC_Index loop
                  declare
                     HPD_Stat  : constant Unsigned_32 :=
                       MMIO.Read_Reg (0, DDC.HPD_Int_Status_Reg (DMU_Base_2, E));
                     Connected : constant Boolean := DDC.HPD_Connected (HPD_Stat);
                     Candidate : Cat.Block;
                  begin
                     if (Pass = 0 and then Connected) or else (Pass = 1 and then not Connected) then
                        if Read_EDID_Block (E, 0, Candidate) then
                           EDID_Base    := Candidate;
                           Active_DDC   := E;
                           Found_Engine := True;
                           exit;
                        end if;
                     end if;
                  end;
               end loop;
            end loop;
         end;
         exit when Found_Engine;
         if Retry = 0 and then Allow_Retry_Wait then
            declare
               Wait_End : constant Unsigned_64 := Now_Us + 100_000;
            begin
               while Now_Us < Wait_End loop
                  null;
               end loop;
            end;
         end if;
      end loop;

      if not Found_Engine then
         Log ("radeon-gpu: [stage 5] no EDID responded on DDC1..DDC5 (arb=" &
              Hex (Unsigned_64 (MMIO.Read_Reg (DMU_Base_2, DDC.Reg_DC_I2C_ARBITRATION)), 8) &
              " st=" & Hex (Unsigned_64 (MMIO.Read_Reg (DMU_Base_2, DDC.Reg_DC_I2C_SW_STATUS)), 8) &
              " keeping firmware mode)");
         return;
      end if;

      --  Bind Active_HPD to the connected HPD pin matching Active_DDC (or first
      --  connected HPD pin if the board maps DDC/HPD indices differently).
      if DDC.HPD_Connected (MMIO.Read_Reg (0, DDC.HPD_Int_Status_Reg (DMU_Base_2, Active_DDC))) then
         Active_HPD := Active_DDC;
      else
         for Pin in DDC.HPD_Index loop
            if DDC.HPD_Connected (MMIO.Read_Reg (0, DDC.HPD_Int_Status_Reg (DMU_Base_2, Pin))) then
               Active_HPD := Pin;
               exit;
            end if;
         end loop;
      end if;

      declare
         Declared : constant Natural :=
           Natural'Min (Cat.Extensions_Declared (EDID_Base), Max_Ext_Blocks);
         Target_Exts : Natural := Declared;
         EEODB_Exts  : Natural := 0;
         Ext_Blk     : Cat.Block;
         Idx         : Natural := 1;
      begin
         while Idx <= Target_Exts loop
            if Read_EDID_Block (Active_DDC, Idx, Ext_Blk) then
               EDID_Ext_Count := EDID_Ext_Count + 1;
               EDID_Exts (EDID_Ext_Count) := Ext_Blk;
               --  Check HDMI 2.1 HF-EEODB (CTA Extended Tag 0x78) on Block 1:
               --  monitors often declare Base(126)=1 for legacy compatibility
               --  and hide DisplayID 2.0 Block 2+ behind HF-EEODB.
               if Idx = 1 then
                  EEODB_Exts := Cat.HF_EEODB_Extensions (Ext_Blk);
                  if EEODB_Exts > Target_Exts then
                     Target_Exts := Natural'Min (EEODB_Exts, Max_Ext_Blocks);
                  end if;
               end if;
            else
               exit;
            end if;
            Idx := Idx + 1;
         end loop;
         if EEODB_Exts > 0 then
            Log ("radeon-gpu: [stage 5] HDMI 2.1 HF-EEODB override count=" & Img (EEODB_Exts) &
                 " (read " & Img (EDID_Ext_Count) & " ext blocks)");
         end if;
      end;

      EDID_Valid   := True;
      Monitor_ID   := Cat.Identify (EDID_Base);
      Monitor_Size := Cat.Size_Of (EDID_Base);
      declare
         Exts : constant Cat.Block_Array := EDID_Exts (1 .. EDID_Ext_Count);
      begin
         Monitor_HDMI := Cat.Limits (EDID_Base, Exts);
         Cat.Collect (EDID_Base, Exts, Mode_List);
      end;

      --  Find the live firmware mode match first so we know Live_Clock_10kHz
      --  and program FreeSync V_TOTAL_MAX for the ACTUAL live pixel clock.
      --  When UEFI GOP is driving HDMI TMDS (DIG0_BE_CNTL.DIG_MODE = 2), its
      --  pixel clock cannot exceed 600 MHz (60,000 in 10 kHz units), even if
      --  the monitor's Preferred EDID DTD is 4K@120Hz FRL (1188 MHz).
      declare
         DIG0_BE_Live      : constant Unsigned_32 := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DIG0_BE_CNTL);
         HDMI0_Live        : constant Unsigned_32 := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DIG0_HDMI_CONTROL);
         Live_Is_TMDS      : constant Boolean :=
           (Shift_Right (DIG0_BE_Live, 16) and 16#7#) in 2 | 3;
         --  HDMI 1.4 TMDS (scrambling off) caps at 340 MHz (4K@30Hz = 297 MHz);
         --  HDMI 2.0b TMDS (scrambling on) caps at 600 MHz (4K@60Hz = 594 MHz).
         Live_TMDS_Max_10k : constant Natural :=
           (if (HDMI0_Live and DMC.HDMI_Ctrl_Scramble_Bit) /= 0 then 60_000 else 34_000);
      begin
         for I in 1 .. Mode_List.Count loop
            declare
               T : EDID.Timing renames Mode_List.Items (I).Timing;
            begin
               if Pipe_Found and then Natural (T.Width) = Screen_Width
                 and then Natural (T.Height) = Screen_Height
                 and then (not Live_Is_TMDS or else Natural (T.Clock) <= Live_TMDS_Max_10k)
               then
                  if Live_Mode_Idx = 0
                    or else Natural (T.Clock) > Live_Clock_10kHz
                  then
                     Live_Mode_Idx    := I;
                     Live_Clock_10kHz := Natural (T.Clock);
                  end if;
               end if;
            end;
         end loop;
         --  Fallback if no mode matched the TMDS ceiling.
         if Live_Mode_Idx = 0 then
            for I in 1 .. Mode_List.Count loop
               declare
                  T : EDID.Timing renames Mode_List.Items (I).Timing;
               begin
                  if Pipe_Found and then Natural (T.Width) = Screen_Width
                    and then Natural (T.Height) = Screen_Height
                  then
                     Live_Mode_Idx    := I;
                     Live_Clock_10kHz := Natural (T.Clock);
                     exit when Mode_List.Items (I).Preferred;
                  end if;
               end;
            end loop;
         end if;
      end;

      --  Evaluate every discovered mode with our pure-SPARK HDMI 2.1 planner.
      for I in 1 .. Mode_List.Count loop
         Mode_Plans (I) := MS.Plan_Mode
           (T                => Mode_List.Items (I).Timing,
            HDMI             => Monitor_HDMI,
            Live_Width       => (if Pipe_Found then Screen_Width else 0),
            Live_Height      => (if Pipe_Found then Screen_Height else 0),
            Live_Clock_10kHz => Live_Clock_10kHz);
         if Mode_Plans (I).Verdict = MS.Admitted then
            Admitted_Cnt := Admitted_Cnt + 1;
            if Mode_Plans (I).Refresh_mHz > Best_mHz
              or else (Mode_Plans (I).Refresh_mHz = Best_mHz
                       and then Best_Idx > 0
                       and then Mode_List.Items (I).Timing.Width >
                                Mode_List.Items (Best_Idx).Timing.Width)
            then
               Best_mHz := Mode_Plans (I).Refresh_mHz;
               Best_Idx := I;
            end if;
         end if;
      end loop;

      if Live_Mode_Idx in 1 .. Mode_List.Count
        and then Mode_Plans (Live_Mode_Idx).Refresh_mHz > 0
      then
         Nominal_Period_Us :=
           1_000_000_000 / Unsigned_64 (Mode_Plans (Live_Mode_Idx).Refresh_mHz);
         Last_Period_Us := Nominal_Period_Us;
      end if;

      Log ("radeon-gpu: [stage 5] EDID on DDC" & Img (Active_DDC + 1) &
           " monitor=" & Monitor_ID.Vendor & ":" & Hex (Unsigned_64 (Monitor_ID.Product), 4) &
           " (" & Monitor_ID.Name.Text (1 .. Monitor_ID.Name.Length) & ")" &
           " exts=" & Img (EDID_Ext_Count) & "/" & Img (Cat.Extensions_Declared (EDID_Base)) &
           " hdmi=" & Boolean'Image (Monitor_HDMI.HDMI) &
           " max_frl=" & Img (Monitor_HDMI.Max_FRL_Rate) &
           " dsc=" & Boolean'Image (Monitor_HDMI.DSC_1p2) &
           " vrr=" & Boolean'Image (Monitor_HDMI.VRR_Supported) &
           "(" & Img (Monitor_HDMI.VRR_Min_Hz) & ".." & Img (Monitor_HDMI.VRR_Max_Hz) & "Hz" &
           (if Monitor_HDMI.FreeSync_Supported then ",FreeSync" else "") & ")" &
           " modes=" & Img (Mode_List.Count) &
           " admitted=" & Img (Admitted_Cnt));

      if Best_Idx > 0 then
         declare
            BT  : EDID.Timing renames Mode_List.Items (Best_Idx).Timing;
            BP  : MS.Mode_Plan renames Mode_Plans (Best_Idx);
            VRR : constant MS.VRR_Plan :=
              MS.Compute_VRR_Plan
                (Nominal_V_Total     => MS.Vertical_Total (BT),
                 Nominal_Refresh_mHz => BP.Refresh_mHz,
                 Sink                => Monitor_HDMI);
         begin
            Log ("radeon-gpu: [stage 5] peak admitted mode " &
                 Img (Natural (BT.Width)) & "x" & Img (Natural (BT.Height)) &
                 "@" & Img64 (Unsigned_64 (BP.Refresh_mHz / 1_000)) & "Hz" &
                 " pixclk=" & Img64 (Unsigned_64 (BP.PixClk_kHz)) & "kHz" &
                 " link=" & (if BP.Transport = MS.HDMI_FRL
                             then "FRL" & Img (BP.FRL_Rate) &
                                  "(" & Img (BP.FRL_Lanes) & "x" & Img (BP.FRL_Lane_Gbps) & "G)"
                             else "TMDS") &
                 (if BP.Use_DSC then "+DSC" & Img (BP.DSC_BPP) & "bpp(" & Img (BP.DSC_Slices) & "sl)"
                  else "") &
                 " odm=" & Img (BP.ODM_Segments) &
                 (if VRR.Supported
                  then " vrr_plan=" & Img (VRR.Min_Hz) & ".." & Img (VRR.Max_Hz) & "Hz" &
                       " lfc=" & Boolean'Image (VRR.LFC_Capable) &
                       " vt=" & Img (Natural (VRR.V_Total_Min_Reg)) & ".." &
                       Img (Natural (VRR.V_Total_Max_Reg))
                  else ""));
         end;
      end if;
   end Refresh_EDID_Catalog;

   procedure Program_HPD_Pin_IRQ (Pin : DDC.HPD_Index; Currently_Connected : Boolean) is
   begin
      MMIO.Write_Reg
        (0, DDC.HPD_Int_Control_Reg (DMU_Base_2, Pin),
         DDC.Encode_HPD_Int_Control
           (Currently_Connected => Currently_Connected,
            Enable_IRQ          => IH_Armed and then MSI_Enabled and then not HPD_States (Pin).Masked,
            Ack                 => True));
   end Program_HPD_Pin_IRQ;

   procedure Probe_Secondary_Port
     (Pin       : DDC.HPD_Index;
      Connected : Boolean)
   is
      Blk        : Cat.Block := [others => 0];
      Empty_Exts : constant Cat.Block_Array (1 .. 0) := [others => [others => 0]];
      Sec_List   : Cat.Mode_List (Capacity => Cat.Capacity (0));
      Sz         : Cat.Physical_Size;
      Best_Area  : Unsigned_64 := 0;
      Info       : Secondary_Port_Info := (Connected => False, others => <>);
   begin
      if Pin = Active_HPD or else not Connected then
         Secondary_Ports (Pin) := Info;
         return;
      end if;

      Info.Connected := True;
      Info.Connector := OD.Unknown_Connector;
      if Read_EDID_Block (Pin, 0, Blk) then
         Sz := Cat.Size_Of (Blk);
         Cat.Collect (Blk, Empty_Exts, Sec_List);
         Info.EDID_Valid := True;
         Info.ID         := Cat.Identify (Blk);
         Info.Width_MM   := OD.Millimetres (Sz.Width_MM);
         Info.Height_MM  := OD.Millimetres (Sz.Height_MM);
         Info.Connector  := OD.HDMI;
         declare
            Limits : constant Cat.Sink_Limits := Cat.Limits (Blk, Empty_Exts);
         begin
            for I in 1 .. Sec_List.Count loop
               declare
                  T    : EDID.Timing renames Sec_List.Items (I).Timing;
                  Area : constant Unsigned_64 := Unsigned_64 (T.Width) * Unsigned_64 (T.Height);
                  Plan : constant MS.Mode_Plan := MS.Plan_Mode
                    (T                => T,
                     HDMI             => Limits,
                     Live_Width       => 0,
                     Live_Height      => 0,
                     Live_Clock_10kHz => 0);
               begin
                  if Info.Mode_Count < Max_Secondary_Modes then
                     Info.Mode_Count := Info.Mode_Count + 1;
                     Info.Modes (Info.Mode_Count) :=
                       (Width       => OD.Extent (T.Width),
                        Height      => OD.Extent (T.Height),
                        Refresh_mHz => Plan.Refresh_mHz,
                        PixClk_kHz  => OM.Kilohertz (Plan.PixClk_kHz),
                        Verdict     => To_OM_Admission (Plan.Verdict),
                        Preferred   => Sec_List.Items (I).Preferred);
                  end if;
                  if Sec_List.Items (I).Preferred or else Area > Best_Area then
                     Info.Best_W := OD.Extent (T.Width);
                     Info.Best_H := OD.Extent (T.Height);
                     Best_Area   := Area;
                  end if;
               end;
            end loop;
         end;
      end if;
      Secondary_Ports (Pin) := Info;
   end Probe_Secondary_Port;

   function Find_Secondary_Pin
     (Out_Id : DSP.Output_Number;
      Pin    : out DDC.HPD_Index) return Boolean
   is
   begin
      Pin := DDC.HPD_Index'First;
      if Natural (Out_Id) >= 1 and then Natural (Out_Id) - 1 <= Natural (DDC.HPD_Index'Last) then
         declare
            Candidate : constant DDC.HPD_Index := DDC.HPD_Index (Natural (Out_Id) - 1);
         begin
            if Candidate /= Active_HPD and then Secondary_Ports (Candidate).Connected then
               Pin := Candidate;
               return True;
            end if;
         end;
      end if;
      return False;
   end Find_Secondary_Pin;

   procedure Arm_HPD_Interrupts is
      Now : constant Unsigned_64 := Now_Ms;
   begin
      for Pin in DDC.HPD_Index loop
         declare
            Stat : constant Unsigned_32 :=
              MMIO.Read_Reg (0, DDC.HPD_Int_Status_Reg (DMU_Base_2, Pin));
            Conn : constant Boolean := DDC.HPD_Connected (Stat);
            Unmask_IRQ : Boolean;
            Rearm_IRQ  : Boolean;
            Action     : DDC.HPD_Settled_Action;
         begin
            if not HPD_Initialized then
               DDC.Init_HPD_Pin (HPD_States (Pin), Conn);
               if Pin /= Active_HPD then
                  Probe_Secondary_Port (Pin, Conn);
               else
                  Secondary_Ports (Pin) := (Connected => False, others => <>);
               end if;
            elsif Conn /= HPD_States (Pin).Raw_Connected then
               --  Do not swallow an edge that occurred between Stage 5 and MSI enable.
               DDC.Poll_HPD_Pin (HPD_States (Pin), Conn, Now, Unmask_IRQ, Rearm_IRQ, Action);
               HPD_Reprobe_Due := True;
            end if;
            MMIO.Write_Reg (0, DDC.HPD_Control_Reg (DMU_Base_2, Pin), DDC.HPD_Control_Default);
            Program_HPD_Pin_IRQ (Pin, Conn);
            if Conn and then not HPD_Initialized then
               Log ("radeon-gpu: [stage 5] HPD" & Img (Pin) & " connected (sense=1)" &
                    (if Pin = Active_HPD then " [primary]"
                     elsif Secondary_Ports (Pin).EDID_Valid
                     then " [secondary " & Img (Natural (Secondary_Ports (Pin).Best_W)) &
                          "x" & Img (Natural (Secondary_Ports (Pin).Best_H)) & "]"
                     else " [secondary]"));
            end if;
         end;
      end loop;
      HPD_Initialized := True;
   end Arm_HPD_Interrupts;

   procedure Write_VPG5_InfoFrame
     (Packet_Index : Natural;
      Pkt          : MS.HDMI_InfoFrame_Words;
      Line_Num     : Unsigned_32 := 2)
   is
      Ctl0     : Unsigned_32;
      LReg     : Unsigned_32;
      Deadline : Unsigned_64;
   begin
      if Packet_Index > 7 then
         return;
      end if;
      --  Power on VPG5 GSP memory (VPG_GSP_MEM_LIGHT_SLEEP_DIS = 1, FORCE = 0)
      --  and wait for VPG_GSP_MEM_PWR_STATE (bit 8) to clear.
      MMIO.Write_Reg (DMU_Base_3, DMC.Reg_VPG5_MEM_PWR, 16#0000_0001#);
      Deadline := Now_Ms + 2;
      while (MMIO.Read_Reg (DMU_Base_3, DMC.Reg_VPG5_MEM_PWR) and DMC.VPG_Mem_Pwr_State_Bit) /= 0
        and then Now_Ms < Deadline
      loop
         null;
      end loop;
      --  Clear any GSP conflict status (bit 4 = VPG_GENERIC_CONFLICT_CLR) & select packet_index * 9.
      MMIO.Write_Reg (DMU_Base_3, DMC.Reg_VPG5_GENERIC_STATUS, DMC.VPG_Generic_Conflict_Clr_Bit);
      MMIO.Write_Reg (DMU_Base_3, DMC.Reg_VPG5_GENERIC_ACCESS_CTRL, Unsigned_32 (Packet_Index * 9));
      for W in Pkt'Range loop
         MMIO.Write_Reg (DMU_Base_3, DMC.Reg_VPG5_GENERIC_PACKET_DATA, Pkt (W));
      end loop;
      --  Immediate update for Packet_Index.
      MMIO.Write_Reg (DMU_Base_3, DMC.Reg_VPG5_GSP_IMM_UPDATE_CTRL,
                      Shift_Left (Unsigned_32'(1), Packet_Index));
      --  Enable continuous + send on HDMI_TB_ENC_GENERIC_PACKET_CONTROL0 (4 bits/slot).
      Ctl0 := MMIO.Read_Reg (DMU_Base_3, DMC.Reg_HDMI_TB_ENC_GEN_PKT_CTRL0);
      Ctl0 := Ctl0 or Shift_Left (Unsigned_32'(16#03#), Packet_Index * 4);
      MMIO.Write_Reg (DMU_Base_3, DMC.Reg_HDMI_TB_ENC_GEN_PKT_CTRL0, Ctl0);
      --  Program transmit VBI line (slots 0/1 in PKT01_LINE, slots 2/3 in PKT23_LINE).
      if Packet_Index = 0 then
         LReg := MMIO.Read_Reg (DMU_Base_3, DMC.Reg_HDMI_TB_ENC_GEN_PKT01_LINE);
         MMIO.Write_Reg (DMU_Base_3, DMC.Reg_HDMI_TB_ENC_GEN_PKT01_LINE,
                         (LReg and 16#FFFF_0000#) or (Line_Num and 16#7FFF#));
      elsif Packet_Index = 1 then
         LReg := MMIO.Read_Reg (DMU_Base_3, DMC.Reg_HDMI_TB_ENC_GEN_PKT01_LINE);
         MMIO.Write_Reg (DMU_Base_3, DMC.Reg_HDMI_TB_ENC_GEN_PKT01_LINE,
                         (LReg and 16#0000_FFFF#) or Shift_Left (Line_Num and 16#7FFF#, 16));
      elsif Packet_Index = 2 then
         LReg := MMIO.Read_Reg (DMU_Base_3, DMC.Reg_HDMI_TB_ENC_GEN_PKT23_LINE);
         MMIO.Write_Reg (DMU_Base_3, DMC.Reg_HDMI_TB_ENC_GEN_PKT23_LINE,
                         (LReg and 16#FFFF_0000#) or (Line_Num and 16#7FFF#));
      elsif Packet_Index = 3 then
         LReg := MMIO.Read_Reg (DMU_Base_3, DMC.Reg_HDMI_TB_ENC_GEN_PKT23_LINE);
         MMIO.Write_Reg (DMU_Base_3, DMC.Reg_HDMI_TB_ENC_GEN_PKT23_LINE,
                         (LReg and 16#0000_FFFF#) or Shift_Left (Line_Num and 16#7FFF#, 16));
      end if;
   end Write_VPG5_InfoFrame;

   procedure Write_VPG0_InfoFrame
     (Packet_Index : Natural;
      Pkt          : MS.HDMI_InfoFrame_Words)
   is
      Ctl0 : Unsigned_32;
   begin
      if Packet_Index > 3 then
         return;
      end if;
      MMIO.Write_Reg (DMU_Base_2, MS.Reg_VPG0_GENERIC_STATUS, 16#0000_0002#);
      MMIO.Write_Reg (DMU_Base_2, MS.Reg_VPG0_GENERIC_ACCESS_CTRL, Unsigned_32 (Packet_Index * 9));
      for W in Pkt'Range loop
         MMIO.Write_Reg (DMU_Base_2, MS.Reg_VPG0_GENERIC_PACKET_DATA, Pkt (W));
      end loop;
      MMIO.Write_Reg (DMU_Base_2, MS.Reg_VPG0_GSP_IMM_UPDATE_CTRL,
                      Shift_Left (Unsigned_32'(1), Packet_Index));
      Ctl0 := MMIO.Read_Reg (DMU_Base_2, MS.Reg_DIG0_HDMI_GEN_PKT_CTRL0);
      MMIO.Write_Reg (DMU_Base_2, MS.Reg_DIG0_HDMI_GEN_PKT_CTRL0,
                      Ctl0 or Shift_Left (Unsigned_32'(16#03#), Packet_Index * 4));
   end Write_VPG0_InfoFrame;

   --  Transmit CTA-861.3 HDR Static Metadata (DRM InfoFrame 0x87) + matching
   --  BT.2020 or BT.709 AVI InfoFrame on the active HDMI link (VPG5 for FRL,
   --  VPG0 for TMDS). Ready for 10-bpc / HDR compositor surfaces.
   procedure Send_HDR_Metadata_InfoFrames
     (HDR_Active : Boolean;
      Meta       : DSC_HDR.HDR_Static_Metadata;
      AVI_VIC    : Unsigned_8)
   is
      AVI_Pkt : constant MS.HDMI_InfoFrame_Words :=
        DSC_HDR.Build_HDMI_AVI_InfoFrame_Ex (VIC => AVI_VIC, BT2020_RGB => HDR_Active);
      DRM_Pkt : constant MS.HDMI_InfoFrame_Words :=
        DSC_HDR.Build_HDMI_DRM_InfoFrame (Meta);
   begin
      if Active_Transport = MS.HDMI_FRL then
         Write_VPG5_InfoFrame (Packet_Index => 0, Pkt => AVI_Pkt, Line_Num => 2);
         Write_VPG5_InfoFrame (Packet_Index => 2, Pkt => DRM_Pkt, Line_Num => 4);
      else
         Write_VPG0_InfoFrame (Packet_Index => 0, Pkt => AVI_Pkt);
         Write_VPG0_InfoFrame (Packet_Index => 2, Pkt => DRM_Pkt);
      end if;
   end Send_HDR_Metadata_InfoFrames;
   pragma Unreferenced (Send_HDR_Metadata_InfoFrames);

   procedure Activate_Live_FreeSync is
      OTG_Lock_Reg : constant Unsigned_32 := Regs.OTG_Reg (Active_Pipe, MS.Reg_OTG0_MASTER_UPDATE_LOCK);
      VMin_Reg     : constant Unsigned_32 := Regs.OTG_Reg (Active_Pipe, MS.Reg_OTG0_V_TOTAL_MIN);
      VMax_Reg     : constant Unsigned_32 := Regs.OTG_Reg (Active_Pipe, MS.Reg_OTG0_V_TOTAL_MAX);
      VCtl_Reg     : constant Unsigned_32 := Regs.OTG_Reg (Active_Pipe, MS.Reg_OTG0_V_TOTAL_CONTROL);
   begin
      FreeSync_Active := False;
      if not Pipe_Found or else not EDID_Valid
        or else Live_Mode_Idx not in 1 .. Mode_List.Count
        or else not Monitor_HDMI.FreeSync_Supported
      then
         return;
      end if;

      declare
         Live_T : EDID.Timing renames Mode_List.Items (Live_Mode_Idx).Timing;
         Live_P : MS.Mode_Plan renames Mode_Plans (Live_Mode_Idx);
         VRR    : constant MS.VRR_Plan :=
           MS.Compute_VRR_Plan
             (Nominal_V_Total     => MS.Vertical_Total (Live_T),
              Nominal_Refresh_mHz => Live_P.Refresh_mHz,
              Sink                => Monitor_HDMI);
      begin
         if not VRR.Supported or else VRR.Min_Hz > 255 or else VRR.Max_Hz > 255 then
            return;
         end if;

         --  1. Program Generic InfoFrame with AMD FreeSync v1 SPD InfoFrame
         --     (OUI 0x00001A, Supported|Enabled|Active, Min..Max Hz):
         --     VPG5 slot 3 on HDMI 2.1 FRL, VPG0 slot 0 on HDMI TMDS.
         declare
            Pkt : constant MS.HDMI_InfoFrame_Words :=
              MS.Build_FreeSync_SPD_InfoFrame
                (Min_Hz => VRR.Min_Hz, Max_Hz => VRR.Max_Hz,
                 Supported => True, Enabled => True, Active => True);
            Ctl0 : Unsigned_32;
         begin
            if Active_Transport = MS.HDMI_FRL then
               Write_VPG5_InfoFrame (Packet_Index => 3, Pkt => Pkt, Line_Num => 3);
            else
               --  Clear any prior GSP conflict status, select slot 0 (index 0).
               MMIO.Write_Reg (DMU_Base_2, MS.Reg_VPG0_GENERIC_STATUS, 16#0000_0002#);
               MMIO.Write_Reg (DMU_Base_2, MS.Reg_VPG0_GENERIC_ACCESS_CTRL, 0);
               for W in Pkt'Range loop
                  MMIO.Write_Reg (DMU_Base_2, MS.Reg_VPG0_GENERIC_PACKET_DATA, Pkt (W));
               end loop;
               --  Immediate double-buffer update for GENERIC0 + continuous HDMI send.
               MMIO.Write_Reg (DMU_Base_2, MS.Reg_VPG0_GSP_IMM_UPDATE_CTRL, 16#0000_0001#);
               Ctl0 := MMIO.Read_Reg (DMU_Base_2, MS.Reg_DIG0_HDMI_GEN_PKT_CTRL0);
               MMIO.Write_Reg (DMU_Base_2, MS.Reg_DIG0_HDMI_GEN_PKT_CTRL0, Ctl0 or 16#0000_0003#);
            end if;
         end;

         --  2. Keep OTG V_TOTAL locked cleanly at nominal refresh (V_TOTAL_CONTROL=0)
         --     while advertising the FreeSync SPD InfoFrame: setting OTG_FORCE_LOCK_ON_EVENT
         --     without TRIG_A DRR pacing causes random VTotal jitter (16666->16721 us) and
         --     HDMI 2.0 6G sync dropouts on LG UltraGear+ FreeSync Extended.
         MMIO.Write_Reg (DMU_Base_2, OTG_Lock_Reg, MS.OTG_LOCK_BIT);
         MMIO.Write_Reg (DMU_Base_2, VMin_Reg, VRR.V_Total_Min_Reg);
         MMIO.Write_Reg (DMU_Base_2, VMax_Reg, VRR.V_Total_Min_Reg);
         MMIO.Write_Reg (DMU_Base_2, VCtl_Reg, 0);
         MMIO.Write_Reg (DMU_Base_2, OTG_Lock_Reg, 0);

         FreeSync_Active := True;
         Log ("radeon-gpu: [stage 5] AMD FreeSync ACTIVE " &
              Img (VRR.Min_Hz) & ".." & Img (VRR.Max_Hz) & "Hz" &
              " vt=" & Img (Natural (VRR.V_Total_Min_Reg)) & " (fixed-lock)" &
              (if Active_Transport = MS.HDMI_FRL
               then " (VPG5 SPD OUI 0x00001A)"
               else " (VPG0 SPD OUI 0x00001A)"));
      end;
   end Activate_Live_FreeSync;

   procedure Init_Stage_5_DDC_HPD_And_Modes is
      DMC_Cntl : constant Unsigned_32 := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DMCUB_CNTL);
      DMC_Scr0 : constant Unsigned_32 := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DMCUB_SCRATCH0);
      DMC_Base : constant Unsigned_32 := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DMCUB_INBOX1_BASE_ADDR);
      DMC_Size : constant Unsigned_32 := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DMCUB_INBOX1_SIZE);
      DMC_Rptr : constant Unsigned_32 := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DMCUB_INBOX1_RPTR);
      DMC_Wptr : constant Unsigned_32 := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DMCUB_INBOX1_WPTR);
      CW4_Base : constant Unsigned_32 := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DMCUB_REGION3_CW4_BASE);
      CW4_Off  : constant Unsigned_64 :=
        Shift_Left (Unsigned_64 (MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DMCUB_REGION3_CW4_OFFH)), 32)
        or Unsigned_64 (MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DMCUB_REGION3_CW4_OFF));
      DMC_St   : constant DMC.DMCUB_Boot_Status := DMC.Decode_Boot_Status (DMC_Cntl, DMC_Scr0);
   begin
      Log ("radeon-gpu: [stage 5] firmware endpoint=" &
           Boolean'Image (Startup.Firmware.Present) &
           " (DMCUB path: firmware/amdgpu/dcn_3_1_5_dmcub.bin)");
      Log ("radeon-gpu: [stage 5] DMCUB en=" & Boolean'Image (DMC_St.Enabled) &
           " dal=" & Boolean'Image (DMC_St.DAL_Firmware) &
           " mbox=" & Boolean'Image (DMC_St.Mailbox_Ready) &
           " opt=" & Boolean'Image (DMC_St.Optimized_Init) &
           " scr0=" & Hex (Unsigned_64 (DMC_Scr0), 8) &
           " inbox1=" & Hex (Unsigned_64 (DMC_Base), 8) & "/" & Img (Natural (DMC_Size)) &
           " rw=" & Hex (Unsigned_64 (DMC_Rptr), 4) & "/" & Hex (Unsigned_64 (DMC_Wptr), 4) &
           " cw4=" & Hex (Unsigned_64 (CW4_Base), 8) & "@" & Hex (CW4_Off));
      Refresh_EDID_Catalog;
      if Live_Mode_Idx in 1 .. Mode_List.Count then
         Desired_Width       := Natural (Mode_List.Items (Live_Mode_Idx).Timing.Width);
         Desired_Height      := Natural (Mode_List.Items (Live_Mode_Idx).Timing.Height);
         Desired_Refresh_mHz := Mode_Plans (Live_Mode_Idx).Refresh_mHz;
      elsif Pipe_Found then
         Desired_Width  := Screen_Width;
         Desired_Height := Screen_Height;
      end if;
      Activate_Live_FreeSync;
      Arm_HPD_Interrupts;
      if Pipe_Found and then not HPD_States (Active_HPD).Connected and then not EDID_Valid then
         DDC.Note_Link_Disconnect (Link_Recovery);
         Log ("radeon-gpu: [stage 5] primary HPD" & Img (Active_HPD) &
              " disconnected at boot; awaiting monitor connect");
      end if;
   end Init_Stage_5_DDC_HPD_And_Modes;

   ---------------------------------------------------------------------------
   --  Stage 6 (Phase 3 / RADEON-001.6): Firmware validation, PSP 13.0.5 probe,
   --  SMU 13.0.5 waitboost/GFXOFF mailbox, GMC 10.3.6 GPUVM & PM4 rings
   ---------------------------------------------------------------------------
   function Send_SMU_Msg
     (Msg_ID : Unsigned_32;
      Param  : Unsigned_32;
      Result : out Unsigned_32) return Boolean
   is
      Resp : Unsigned_32 := 0;
   begin
      Result := 0;
      if SMU_Use_Bar5 then
         MMIO.Write_Reg (MP1_Base_0, PSP.MP1_Reg_C2PMSG_90_Rel, 0);
         MMIO.Write_Reg (MP1_Base_0, PSP.MP1_Reg_C2PMSG_82_Rel, Param);
         MMIO.Write_Reg (MP1_Base_0, PSP.MP1_Reg_C2PMSG_66_Rel, Msg_ID);
         for Poll in 1 .. 20_000 loop
            Resp := MMIO.Read_Reg (MP1_Base_0, PSP.MP1_Reg_C2PMSG_90_Rel);
            exit when Resp /= 0 and then Resp /= 16#FFFF_FFFF#;
         end loop;
         SMU_Last_Raw_Resp := Resp;
         if Resp = PSP.PPSMC_Result_OK then
            Result := MMIO.Read_Reg (MP1_Base_0, PSP.MP1_Reg_C2PMSG_82_Rel);
            return True;
         end if;
         return False;
      end if;

      --  NBIO PCIE_INDEX2 / PCIE_DATA2 SMN access to MP1 SMU 13.0.5 mailbox.
      MMIO.Write_SMN (PSP.MP1_SMN_C2PMSG_33_Addr, 0);
      MMIO.Write_SMN (PSP.MP1_SMN_C2PMSG_34_Addr, Param);
      MMIO.Write_SMN (PSP.MP1_SMN_C2PMSG_2_Addr, Msg_ID);
      for Poll in 1 .. 20_000 loop
         Resp := MMIO.Read_SMN (PSP.MP1_SMN_C2PMSG_33_Addr);
         exit when Resp /= 0 and then Resp /= 16#FFFF_FFFF#;
      end loop;
      SMU_Last_Raw_Resp := Resp;
      if Resp = PSP.PPSMC_Result_OK then
         Result := MMIO.Read_SMN (PSP.MP1_SMN_C2PMSG_34_Addr);
         return True;
      end if;
      return False;
   end Send_SMU_Msg;

   --  DCN 3.1.5 VBIOS/DAL SMU 13.0.5 display-clock mailbox (dcn315_smu.c:132-175):
   --  MSG=MP1_SMN_C2PMSG_3 (with 5-retry read-back verify), PARAM=MP1_SMN_C2PMSG_37,
   --  RESP=MP1_SMN_C2PMSG_38.
   function Send_VBIOS_SMU_Msg
     (Msg_ID : Unsigned_32;
      Param  : Unsigned_32;
      Result : out Unsigned_32) return Boolean
   is
      Pre_Resp  : Unsigned_32 := 0;
      Post_Resp : Unsigned_32 := 0;
      Deadline  : Unsigned_64;
   begin
      Result := 0;
      --  Wait for any prior DMCUB/VBIOS SMU mailbox command to finish before issuing ours.
      Deadline := Now_Ms + 200;
      loop
         Pre_Resp := MMIO.Read_SMN (PSP.MP1_SMN_C2PMSG_38_Addr);
         exit when (Pre_Resp /= 0 and then Pre_Resp /= 16#FFFF_FFFF#) or else Now_Ms >= Deadline;
      end loop;
      if Pre_Resp = 0 then
         --  Attempt one VBIOSSMC_MSG_TestMessage (0x01) poke to clear a stale 0 response.
         MMIO.Write_SMN (PSP.MP1_SMN_C2PMSG_37_Addr, 0);
         MMIO.Write_SMN (PSP.MP1_SMN_C2PMSG_3_Addr, 16#01#);
         Deadline := Now_Ms + 50;
         loop
            Pre_Resp := MMIO.Read_SMN (PSP.MP1_SMN_C2PMSG_38_Addr);
            exit when (Pre_Resp /= 0 and then Pre_Resp /= 16#FFFF_FFFF#) or else Now_Ms >= Deadline;
         end loop;
      end if;
      if Pre_Resp = 0 or else Pre_Resp = 16#FFFF_FFFF# then
         Log ("radeon-gpu: VBIOS SMU msg=" & Hex (Unsigned_64 (Msg_ID), 2) &
              " param=" & Img64 (Unsigned_64 (Param)) &
              " busy pre=" & Hex (Unsigned_64 (Pre_Resp), 8),
              CuBit.Log_Records.Warning);
         return False;
      end if;

      MMIO.Write_SMN (PSP.MP1_SMN_C2PMSG_38_Addr, 0);
      MMIO.Write_SMN (PSP.MP1_SMN_C2PMSG_37_Addr, Param);
      --  Linux dcn315_smu.c:155-165: retry MP1_C2PMSG_3 trigger write until read-back matches.
      for Retry in 1 .. 5 loop
         MMIO.Write_SMN (PSP.MP1_SMN_C2PMSG_3_Addr, Msg_ID);
         exit when MMIO.Read_SMN (PSP.MP1_SMN_C2PMSG_3_Addr) = Msg_ID;
      end loop;

      Deadline := Now_Ms + 200;
      loop
         Post_Resp := MMIO.Read_SMN (PSP.MP1_SMN_C2PMSG_38_Addr);
         exit when (Post_Resp /= 0 and then Post_Resp /= 16#FFFF_FFFF#) or else Now_Ms >= Deadline;
      end loop;
      if Post_Resp = PSP.PPSMC_Result_OK then
         Result := MMIO.Read_SMN (PSP.MP1_SMN_C2PMSG_37_Addr);
         return True;
      end if;
      Log ("radeon-gpu: VBIOS SMU msg=" & Hex (Unsigned_64 (Msg_ID), 2) &
           " param=" & Img64 (Unsigned_64 (Param)) &
           " failed pre=" & Hex (Unsigned_64 (Pre_Resp), 8) &
           " post=" & Hex (Unsigned_64 (Post_Resp), 8),
           CuBit.Log_Records.Warning);
      return False;
   end Send_VBIOS_SMU_Msg;

   procedure Apply_SMU_Action (Act : PSP.Power_Action) is
      Max_Val     : Unsigned_32 := 0;
      Hard_Val    : Unsigned_32 := 0;
      Soft_Val    : Unsigned_32 := 0;
      Live_Clk    : Unsigned_32 := 0;
      Max_OK      : Boolean := False;
      Hard_OK     : Boolean := False;
      Soft_OK     : Boolean := False;
      Max_Resp    : Unsigned_32 := 0;
      Hard_Resp   : Unsigned_32 := 0;
      Soft_Resp   : Unsigned_32 := 0;
      Target      : Unsigned_32 := Act.Hard_Min_MHz;
      Ignored_OK  : Boolean;
      pragma Unreferenced (Ignored_OK);
   begin
      if not SMU_Online then
         return;
      end if;
      if Act.Send_GfxOff_Disallow then
         Ignored_OK := Send_SMU_Msg (PSP.PPSMC_MSG_Disallow_GfxOff, 0, Hard_Val);
      end if;
      if Act.Send_Set_Hard_Min then
         if Target >= PSP.Boosted_GfxClk_MHz and then not SMU_Max_Set then
            Max_OK      := Send_SMU_Msg (PSP.PPSMC_MSG_Set_Soft_Max_GfxClk, Target, Max_Val);
            Max_Resp    := SMU_Last_Raw_Resp;
            SMU_Max_Set := Max_OK;
         end if;
         Hard_OK   := Send_SMU_Msg (PSP.PPSMC_MSG_Set_Hard_Min_GfxClk, Target, Hard_Val);
         Hard_Resp := SMU_Last_Raw_Resp;
         Soft_OK   := Send_SMU_Msg (PSP.PPSMC_MSG_Set_Soft_Min_GfxClk, Target, Soft_Val);
         Soft_Resp := SMU_Last_Raw_Resp;
         --  If 2200 MHz exceeds this SKU's fused ceiling, step down to find
         --  the highest frequency SMU 13.0.5 accepts.
         if not Hard_OK and then not Soft_OK and then Target >= PSP.Boosted_GfxClk_MHz then
            for Fallback in 1 .. 2 loop
               Target := (if Fallback = 1 then 2_000 else 1_800);
               Hard_OK := Send_SMU_Msg (PSP.PPSMC_MSG_Set_Hard_Min_GfxClk, Target, Hard_Val);
               Soft_OK := Send_SMU_Msg (PSP.PPSMC_MSG_Set_Soft_Min_GfxClk, Target, Soft_Val);
               exit when Hard_OK or else Soft_OK;
            end loop;
         end if;
         if not SMU_Boost_Logged and then Act.Hard_Min_MHz >= PSP.Boosted_GfxClk_MHz then
            SMU_Boost_Logged := True;
            Ignored_OK := Send_SMU_Msg (PSP.PPSMC_MSG_Get_GfxClk_Freq, 0, Live_Clk);
            Log ("radeon-gpu: SMU boost target=" & Img64 (Unsigned_64 (Target)) &
                 "MHz max=" & Boolean'Image (Max_OK) & "/" & Hex (Unsigned_64 (Max_Resp), 2) &
                 " hard=" & Boolean'Image (Hard_OK) & "/" & Hex (Unsigned_64 (Hard_Resp), 2) &
                 " soft=" & Boolean'Image (Soft_OK) & "/" & Hex (Unsigned_64 (Soft_Resp), 2) &
                 " gfxclk=" & Img64 (Unsigned_64 (Live_Clk)) & "MHz");
         end if;
      end if;
   end Apply_SMU_Action;

   --  Incremental Stage 6 state machine (BOOT-003.3): runs from
   --  Poll_Radeon_Work AFTER DRIVER_GPU registration so display.svc and
   --  desktop.svc attach to DCN scanout immediately without waiting for
   --  PSP firmware loading, SMU bring-up, GFX rings, or DMCUB.
   type Stage6_Step is
     (Stage6_Idle,
      Stage6_Probe_FW,
      Stage6_SMU_GFXHUB,
      Stage6_PSP,
      Stage6_Engines_DMCUB,
      Stage6_Promote_And_Arm,
      Stage6_Done);

   Stage6_State         : Stage6_Step := Stage6_Idle;
   Stage6_FW_Next       : PSP.Firmware_Kind := PSP.Firmware_Kind'First;
   Stage6_FW_Started    : Boolean := False;
   Stage6_FW_Loan       : CuBit.Memory_Loans.Buffer;
   Stage6_FW_Loan_Ready : Boolean := False;

   procedure Probe_One_Firmware_Blob (Finished : out Boolean) is
      use type PSP.Firmware_Kind;
      Granted : Boolean := False;
      type Byte_Buf is array (0 .. 4_095) of Unsigned_8;
   begin
      Finished := False;
      if not Stage6_FW_Started then
         Stage6_FW_Started := True;
         FW_Verified_Count := 0;
         Stage6_FW_Next := PSP.Firmware_Kind'First;
         if not Startup.Firmware.Present then
            Log ("radeon-gpu: [stage 6] firmware endpoint absent; skipping blob probe",
                 CuBit.Log_Records.Warning);
            Finished := True;
            return;
         end if;
         CuBit.Memory_Loans.Create_Mapped (1, Stage6_FW_Loan, Granted);
         if not Granted then
            Log ("radeon-gpu: [stage 6] failed to create firmware loan page",
                 CuBit.Log_Records.Warning);
            Finished := True;
            return;
         end if;
         Stage6_FW_Loan_Ready := True;
      end if;

      if not Stage6_FW_Loan_Ready then
         Finished := True;
         return;
      end if;

      declare
         Scratch   : Byte_Buf with Import, Address => Stage6_FW_Loan.Base;
         Kind      : constant PSP.Firmware_Kind := Stage6_FW_Next;
         Path      : constant String := PSP.Firmware_Filename (Kind);
         Req       : Message;
         Tag       : MessageTag;
         Open_Info : FS.Open_Reply;
         Open_OK   : Boolean := False;
         Read_Got  : Unsigned_64 := 0;
         Read_OK   : Boolean := False;
         Handle    : FS.File_Handle;
         FBytes    : Unsigned_64;
         Raw       : PSP.Raw_Common_Header := [others => 0];
         Hdr       : PSP.Firmware_Header;
      begin
         Scratch := [others => 0];
         for I in Path'Range loop
            Scratch (I - Path'First) := Character'Pos (Path (I));
         end loop;
         Req := FS.Open_Request (Path'Length);
         Tag := CuBit.Memory_Loans.Call_Lending
           (Startup.Firmware.Value, Req, Stage6_FW_Loan, Writable => False,
            Deadline => Deadline_After (2_000));
         FS.Decode_Open_Reply (Tag, Req, Open_Info, Open_OK);
         if Open_OK then
            Handle := Open_Info.Handle;
            FBytes := Open_Info.Size_Bytes;
            Req := FS.Read_At_Request (Handle, PSP.Common_Header_Bytes, 0);
            Tag := CuBit.Memory_Loans.Call_Lending
              (Startup.Firmware.Value, Req, Stage6_FW_Loan, Writable => True,
               Deadline => Deadline_After (2_000));
            FS.Decode_Transfer_Reply (Tag, Req, PSP.Common_Header_Bytes, Read_Got, Read_OK);
            if Read_OK
              and then Read_Got = PSP.Common_Header_Bytes
              and then FBytes <= Unsigned_64 (Unsigned_32'Last)
            then
               for B in Raw'Range loop
                  Raw (B) := Scratch (B);
               end loop;
               Hdr := PSP.Parse_Header (Raw, Unsigned_32 (FBytes));
               if PSP.Matches_Pinned (Kind, Hdr, Unsigned_32 (FBytes)) then
                  FW_Verified_Count := FW_Verified_Count + 1;
                  Log ("radeon-gpu: [stage 6] fw OK " & Path &
                       " ver=" & Hex (Unsigned_64 (Hdr.Ucode_Version), 8) &
                       " ucode=" & Img64 (Unsigned_64 (Hdr.Ucode_Size_Bytes)));
               else
                  Log ("radeon-gpu: [stage 6] fw header mismatch " & Path &
                       " bytes=" & Img64 (FBytes), CuBit.Log_Records.Warning);
               end if;
            else
               Log ("radeon-gpu: [stage 6] fw read failed " & Path &
                    " ok=" & Boolean'Image (Read_OK) &
                    " got=" & Img64 (Read_Got) &
                    " tag=" & Hex (Unsigned_64 (Tag.label), 8) &
                    " len=" & Img (Natural (Tag.length)) &
                    " w0=" & Hex (Req.words (0), 8),
                    CuBit.Log_Records.Warning);
            end if;
            Req := FS.Close_Request (Handle);
            Tag := capCall (Startup.Firmware.Value, Req, Deadline_After (1_000));
         else
            Log ("radeon-gpu: [stage 6] fw open failed " & Path &
                 " end=" & Call_Ending'Image (Ending_Of (Tag)) &
                 " tag=" & Hex (Unsigned_64 (Tag.label), 8) &
                 " len=" & Img (Natural (Tag.length)) &
                 " w0=" & Hex (Req.words (0), 8),
                 CuBit.Log_Records.Warning);
         end if;

         if Kind = PSP.Firmware_Kind'Last then
            CuBit.Memory_Loans.Close (Stage6_FW_Loan);
            Stage6_FW_Loan_Ready := False;
            Log ("radeon-gpu: [stage 6] verified " & Img (FW_Verified_Count) & "/9 Granite Ridge firmware blobs");
            Finished := True;
         else
            Stage6_FW_Next := PSP.Firmware_Kind'Succ (Kind);
         end if;
      end;
   end Probe_One_Firmware_Blob;

   ---------------------------------------------------------------------------
   --  Stage 6a: PSP 13.0.5 live firmware loader (BAR0 VRAM staging + TMR)
   ---------------------------------------------------------------------------
   procedure Load_FW_Payload_To_VRAM
     (Kind        : PSP.Firmware_Kind;
      Ucode_Bytes : out Unsigned_32;
      OK          : out Boolean)
   is
      Loan    : CuBit.Memory_Loans.Buffer;
      Granted : Boolean := False;
      type Byte_Buf is array (0 .. 4_095) of Unsigned_8;
      Path      : constant String := PSP.Firmware_Filename (Kind);
      Req       : Message;
      Tag       : MessageTag;
      Open_Info : FS.Open_Reply;
      Open_OK   : Boolean := False;
      Read_Got  : Unsigned_64 := 0;
      Read_OK   : Boolean := False;
      Handle    : FS.File_Handle;
      FBytes    : Unsigned_64;
      Raw       : PSP.Raw_Common_Header := [others => 0];
      Hdr       : PSP.Firmware_Header;
   begin
      Ucode_Bytes := 0;
      OK          := False;
      if not Startup.Firmware.Present or else not VRAM_Mapped then
         return;
      end if;
      CuBit.Memory_Loans.Create_Mapped (1, Loan, Granted);
      if not Granted then
         return;
      end if;

      declare
         Scratch : Byte_Buf with Import, Address => Loan.Base;
      begin
         Scratch := [others => 0];
         for I in Path'Range loop
            Scratch (I - Path'First) := Character'Pos (Path (I));
         end loop;
         Req := FS.Open_Request (Path'Length);
         Tag := CuBit.Memory_Loans.Call_Lending
           (Startup.Firmware.Value, Req, Loan, Writable => False,
            Deadline => Deadline_After (2_000));
         FS.Decode_Open_Reply (Tag, Req, Open_Info, Open_OK);
         if Open_OK then
            Handle := Open_Info.Handle;
            FBytes := Open_Info.Size_Bytes;
            Req := FS.Read_At_Request (Handle, PSP.Common_Header_Bytes, 0);
            Tag := CuBit.Memory_Loans.Call_Lending
              (Startup.Firmware.Value, Req, Loan, Writable => True,
               Deadline => Deadline_After (2_000));
            FS.Decode_Transfer_Reply (Tag, Req, PSP.Common_Header_Bytes, Read_Got, Read_OK);
            if Read_OK
              and then Read_Got = PSP.Common_Header_Bytes
              and then FBytes <= Unsigned_64 (Unsigned_32'Last)
            then
               for B in Raw'Range loop
                  Raw (B) := Scratch (B);
               end loop;
               Hdr := PSP.Parse_Header (Raw, Unsigned_32 (FBytes));
               if PSP.Matches_Pinned (Kind, Hdr, Unsigned_32 (FBytes))
                 and then Unsigned_64 (Hdr.Ucode_Size_Bytes) <= FQ.PSP_Stage_Max_Bytes
               then
                  --  Stream ucode payload from file offset Ucode_Array_Offset
                  --  into BAR0 VRAM staging buffer in 4 KiB chunks.
                  declare
                     Copied    : Unsigned_64 := 0;
                     Total     : constant Unsigned_64 := Unsigned_64 (Hdr.Ucode_Size_Bytes);
                     File_Base : constant Unsigned_64 := Unsigned_64 (Hdr.Ucode_Array_Offset);
                     Stream_OK : Boolean := True;
                  begin
                     while Copied < Total loop
                        declare
                           Chunk     : constant Unsigned_64 := Unsigned_64'Min (4_096, Total - Copied);
                           Chunk_Got : Unsigned_64 := 0;
                           Chunk_OK  : Boolean := False;
                        begin
                           Req := FS.Read_At_Request (Handle, Chunk, File_Base + Copied);
                           Tag := CuBit.Memory_Loans.Call_Lending
                             (Startup.Firmware.Value, Req, Loan, Writable => True,
                              Deadline => Deadline_After (2_000));
                           FS.Decode_Transfer_Reply (Tag, Req, Chunk, Chunk_Got, Chunk_OK);
                           if not Chunk_OK or else Chunk_Got /= Chunk then
                              Stream_OK := False;
                              exit;
                           end if;
                           MMIO.Copy_Bytes_To_WC
                             (Src_Base   => Unsigned_64 (To_Integer (Loan.Base)),
                              Dst_Base   => Boot.VRAM_Virtual + FQ.PSP_Stage_VRAM_Offset + Copied,
                              Byte_Count => Chunk);
                           Copied := Copied + Chunk;
                        end;
                     end loop;
                      if Stream_OK then
                         Flush_HDP_Write;
                         Ucode_Bytes := Hdr.Ucode_Size_Bytes;
                         OK := True;
                      end if;
                   end;
                end if;
             end if;
             Req := FS.Close_Request (Handle);
             Tag := capCall (Startup.Firmware.Value, Req, Deadline_After (1_000));
          end if;
       end;
       CuBit.Memory_Loans.Close (Loan);
    end Load_FW_Payload_To_VRAM;

   procedure Load_FW_Slice_To_VRAM
     (Kind        : PSP.Firmware_Kind;
      File_Off    : Unsigned_64;
      Slice_Bytes : Unsigned_32;
      OK          : out Boolean)
   is
      Loan    : CuBit.Memory_Loans.Buffer;
      Granted : Boolean := False;
      type Byte_Buf is array (0 .. 4_095) of Unsigned_8;
      Path      : constant String := PSP.Firmware_Filename (Kind);
      Req       : Message;
      Tag       : MessageTag;
      Open_Info : FS.Open_Reply;
      Open_OK   : Boolean := False;
      Handle    : FS.File_Handle := 0;
      FBytes    : Unsigned_64 := 0;
   begin
      OK := False;
      if not Startup.Firmware.Present or else not VRAM_Mapped
        or else Slice_Bytes = 0 or else Unsigned_64 (Slice_Bytes) > FQ.PSP_Stage_Max_Bytes
      then
         return;
      end if;
      CuBit.Memory_Loans.Create_Mapped (1, Loan, Granted);
      if not Granted then
         return;
      end if;

      declare
         Scratch : Byte_Buf with Import, Address => Loan.Base;
      begin
         Scratch := [others => 0];
         for I in Path'Range loop
            Scratch (I - Path'First) := Character'Pos (Path (I));
         end loop;
         Req := FS.Open_Request (Path'Length);
         Tag := CuBit.Memory_Loans.Call_Lending
           (Startup.Firmware.Value, Req, Loan, Writable => False,
            Deadline => Deadline_After (2_000));
         FS.Decode_Open_Reply (Tag, Req, Open_Info, Open_OK);
         if Open_OK then
            Handle := Open_Info.Handle;
            FBytes := Open_Info.Size_Bytes;
            if File_Off <= FBytes and then Unsigned_64 (Slice_Bytes) <= FBytes - File_Off then
               declare
                  Copied    : Unsigned_64 := 0;
                  Total     : constant Unsigned_64 := Unsigned_64 (Slice_Bytes);
                  Stream_OK : Boolean := True;
               begin
                  while Copied < Total loop
                     declare
                        Chunk     : constant Unsigned_64 := Unsigned_64'Min (4_096, Total - Copied);
                        Chunk_Got : Unsigned_64 := 0;
                        Chunk_OK  : Boolean := False;
                     begin
                        Req := FS.Read_At_Request (Handle, Chunk, File_Off + Copied);
                        Tag := CuBit.Memory_Loans.Call_Lending
                          (Startup.Firmware.Value, Req, Loan, Writable => True,
                           Deadline => Deadline_After (2_000));
                        FS.Decode_Transfer_Reply (Tag, Req, Chunk, Chunk_Got, Chunk_OK);
                        if not Chunk_OK or else Chunk_Got /= Chunk then
                           Stream_OK := False;
                           exit;
                        end if;
                        MMIO.Copy_Bytes_To_WC
                          (Src_Base   => Unsigned_64 (To_Integer (Loan.Base)),
                           Dst_Base   => Boot.VRAM_Virtual + FQ.PSP_Stage_VRAM_Offset + Copied,
                           Byte_Count => Chunk);
                        Copied := Copied + Chunk;
                     end;
                  end loop;
                  if Stream_OK then
                     Flush_HDP_Write;
                     OK := True;
                  end if;
               end;
            end if;
            Req := FS.Close_Request (Handle);
            Tag := capCall (Startup.Firmware.Value, Req, Deadline_After (1_000));
         end if;
      end;
      CuBit.Memory_Loans.Close (Loan);
   end Load_FW_Slice_To_VRAM;

   procedure Submit_PSP_Command
     (Cmd      : PSP.PSP_Cmd_Words;
      Resp_Out : out Unsigned_32;
      TMR_Out  : out Unsigned_32;
      OK       : out Boolean)
   is
      Fence_Val : Unsigned_32;
      Slot_Off  : Unsigned_64;
      Frame     : PSP.PSP_RB_Frame;
      Deadline  : Unsigned_64;
   begin
      Resp_Out := 0;
      TMR_Out  := 0;
      OK       := False;
      if PSP_State.Phase in PSP.PSP_Idle | PSP.PSP_Faulted then
         return;
      end if;

      --  Zero 4 KiB command buffer + write struct psp_gfx_cmd_resp header/cmd.
      MMIO.Fill_32 (Boot.VRAM_Virtual + FQ.PSP_Cmd_VRAM_Offset, 4_096, 0);
      for I in Cmd'Range loop
         MMIO.Write_VRAM_U32 (FQ.PSP_Cmd_VRAM_Offset + Unsigned_64 (I) * 4, Cmd (I));
      end loop;

      Slot_Off := FQ.PSP_Ring_VRAM_Offset + Unsigned_64 (PSP_State.WPTR_Dwords) * 4;
      PSP.Advance_Ring (PSP_State, Fence_Val);
      Frame := PSP.Encode_RB_Frame
        (Cmd_Buf_GPU_Addr => FQ.VRAM_MC_Address (FB_MC_Base, FQ.PSP_Cmd_VRAM_Offset),
         Cmd_Buf_Bytes    => 0, -- GPCOM ring leaves cmd_buf_size = 0 (amdgpu_psp.c)
         Fence_GPU_Addr   => FQ.VRAM_MC_Address (FB_MC_Base, FQ.PSP_Fence_VRAM_Offset),
         Fence_Value      => Fence_Val);
      for I in Frame'Range loop
         MMIO.Write_VRAM_U32 (Slot_Off + Unsigned_64 (I) * 4, Frame (I));
      end loop;
      Flush_HDP_Write;

      --  Kick PSP KM ring write pointer (dwords).
      MMIO.Write_Reg_Indirect (MP0_Base_0, PSP.MP0_Reg_C2PMSG_67, PSP_State.WPTR_Dwords);

      --  Poll fence writeback (bounded 200 ms; AUTOLOAD_RLC can take >20 ms).
      Deadline := Now_Ms + 200;
      loop
         Invalidate_HDP_Read;
         if MMIO.Read_VRAM_U32 (FQ.PSP_Fence_VRAM_Offset) >= Fence_Val then
            --  struct psp_gfx_cmd_resp.resp sits at byte offset +864 (status=+864, tmr_size=+880).
            Resp_Out := MMIO.Read_VRAM_U32 (FQ.PSP_Cmd_VRAM_Offset + PSP.PSP_Resp_Status_Byte_Off);
            TMR_Out  := MMIO.Read_VRAM_U32 (FQ.PSP_Cmd_VRAM_Offset + PSP.PSP_Resp_TMR_Size_Byte_Off);
            PSP_State.Last_Status := Resp_Out;
            OK := (Resp_Out = 0);
            return;
         end if;
         exit when Now_Ms >= Deadline;
      end loop;
      PSP_State.Last_Status := 16#FFFF_FFFF#;
      Resp_Out := 16#FFFF_FFFF#;
   end Submit_PSP_Command;

   procedure Init_GFXHUB_2_1 is
      GC_FB_Base : Unsigned_32;
      GC_FB_Top  : Unsigned_32;
      GC_FB_Off  : Unsigned_32;
      Def_PA     : Unsigned_64;
      Tmp        : Unsigned_32;
   begin
      if not MMIO_Mapped or else not VRAM_Mapped or else FB_MC_Base = 0
        or else FB_MC_Base > Unsigned_64'Last - Boot.VRAM_Aperture_Bytes
      then
         return;
      end if;

      --  Full GFXHUB 2.1 bring-up (gfxhub_v2_1_gart_enable) BEFORE PSP
      --  AUTOLOAD_RLC so RLC, SDMA0, and GC CP can access VRAM via VMID0
      --  without hitting UTCL2 (client=0x1B) faults.
      GC_FB_Base := MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_GCMC_VM_FB_BASE);
      GC_FB_Top  := MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_GCMC_VM_FB_TOP);
      GC_FB_Off  := MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_GCMC_VM_FB_OFFSET);
      if FB_VRAM_Offset = 0 and then GC_FB_Off /= 0 then
         FB_VRAM_Offset := Regs.Decode_VM_FB_Addr (GC_FB_Off);
      elsif GC_FB_Off = 0 and then FB_VRAM_Offset /= 0 then
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_GCMC_VM_FB_OFFSET,
                         Unsigned_32 (Shift_Right (FB_VRAM_Offset, 24) and 16#00FF_FFFF#));
         GC_FB_Off := MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_GCMC_VM_FB_OFFSET);
      end if;
      if GC_FB_Base = 0 or else GC_FB_Top < GC_FB_Base then
         FB_Top_MC := FB_MC_Base + Boot.VRAM_Aperture_Bytes - 1;
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_GCMC_VM_FB_BASE,
                         Unsigned_32 (Shift_Right (FB_MC_Base, 24) and 16#00FF_FFFF#));
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_GCMC_VM_FB_TOP,
                         Unsigned_32 (Shift_Right (FB_Top_MC, 24) and 16#00FF_FFFF#));
         GC_FB_Base := MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_GCMC_VM_FB_BASE);
         GC_FB_Top  := MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_GCMC_VM_FB_TOP);
      else
         FB_Top_MC := Regs.Decode_VM_FB_Addr (GC_FB_Top) or 16#00FF_FFFF#;
      end if;

      --  Disable AGP BAR (amdgpu_gmc_set_agp_default: bot=0xFFFFFF, top=0).
      MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_GCMC_VM_AGP_BASE, 0);
      MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_GCMC_VM_AGP_BOT, 16#00FF_FFFF#);
      MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_GCMC_VM_AGP_TOP, 0);

      --  System aperture covers VRAM FB range + valid default/fault dummy page.
      MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_GCMC_VM_SYS_APER_LOW,
                      Unsigned_32 (Shift_Right (FB_MC_Base, 18) and 16#FFFF_FFFF#));
      MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_GCMC_VM_SYS_APER_HIGH,
                      Unsigned_32 (Shift_Right (FB_Top_MC, 18) and 16#FFFF_FFFF#));
      Def_PA := FB_VRAM_Offset + FQ.Scratch_VRAM_Offset;
      MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_GCMC_VM_SYS_DEF_LSB,
                      Unsigned_32 (Shift_Right (Def_PA, 12) and 16#FFFF_FFFF#));
      MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_GCMC_VM_SYS_DEF_MSB,
                      Unsigned_32 (Shift_Right (Def_PA, 44) and 16#FFFF_FFFF#));
      MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_GCVM_L2_FAULT_DEF_LO,
                      Unsigned_32 (Shift_Right (Def_PA, 12) and 16#FFFF_FFFF#));
      MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_GCVM_L2_FAULT_DEF_HI,
                      Unsigned_32 (Shift_Right (Def_PA, 44) and 16#FFFF_FFFF#));

      --  L1 TLB: ENABLE_L1_TLB=1, SYSTEM_ACCESS_MODE=3, ADVANCED_DRIVER_MODEL=1,
      --  SYSTEM_APERTURE_UNMAPPED_ACCESS=0, MTYPE=3 (UC).
      Tmp := MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_GCMC_VM_MX_L1_TLB_CNTL);
      Tmp := (Tmp and not Unsigned_32'(16#0000_3820#)) or Unsigned_32'(16#0000_1859#);
      MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_GCMC_VM_MX_L1_TLB_CNTL, Tmp);

      --  L2 cache regs (gfxhub_v2_1_init_cache_regs).
      Tmp := MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_GCVM_L2_CNTL);
      Tmp := (Tmp and not Unsigned_32'(16#03FC_0102#)) or Unsigned_32'(16#0008_0801#);
      MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_GCVM_L2_CNTL, Tmp);
      Tmp := MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_GCVM_L2_CNTL2);
      MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_GCVM_L2_CNTL2, Tmp or 3);
      MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_GCVM_L2_CNTL3, 16#8013_0009#);
      MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_GCVM_L2_CNTL4, 16#0000_0001#);
      MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_GCVM_L2_CNTL5, 16#0000_3FE0#);

      --  Enable VMID0 system domain (GART placed after VRAM) + disable identity aperture.
      declare
         GART_Start_Page : constant Unsigned_64 := Shift_Right (FB_Top_MC + 1, 12);
         GART_End_Page   : constant Unsigned_64 := GART_Start_Page;
      begin
         MMIO.Write_Reg (GC_Base_0, VM.GC_Reg_VM_Context0_PT_Base_Lo,
                         Unsigned_32 ((Def_PA or VM.PTE_Valid_Bit) and 16#FFFF_FFFF#));
         MMIO.Write_Reg (GC_Base_0, VM.GC_Reg_VM_Context0_PT_Base_Hi,
                         Unsigned_32 (Shift_Right (Def_PA, 32) and 16#FFFF_FFFF#));
         MMIO.Write_Reg (GC_Base_0, VM.GC_Reg_VM_Context0_PT_Start_Lo,
                         Unsigned_32 (GART_Start_Page and 16#FFFF_FFFF#));
         MMIO.Write_Reg (GC_Base_0, VM.GC_Reg_VM_Context0_PT_Start_Hi,
                         Unsigned_32 (Shift_Right (GART_Start_Page, 32) and 16#FFFF_FFFF#));
         MMIO.Write_Reg (GC_Base_0, VM.GC_Reg_VM_Context0_PT_End_Lo,
                         Unsigned_32 (GART_End_Page and 16#FFFF_FFFF#));
         MMIO.Write_Reg (GC_Base_0, VM.GC_Reg_VM_Context0_PT_End_Hi,
                         Unsigned_32 (Shift_Right (GART_End_Page, 32) and 16#FFFF_FFFF#));
      end;
      Tmp := MMIO.Read_Reg (GC_Base_0, VM.GC_Reg_VM_Context0_Cntl);
      Tmp := (Tmp and not Unsigned_32'(16#0000_0086#)) or Unsigned_32'(16#0000_0001#);
      MMIO.Write_Reg (GC_Base_0, VM.GC_Reg_VM_Context0_Cntl, Tmp);
      --  Redirect faults to default page (set_fault_enable_default(true): bits 12:2=1,
      --  CRASH_ON_FAULT bits 31:30=0) and clear any latched fault status (bit 0=1).
      Tmp := MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_GCVM_L2_FAULT_CNTL);
      Tmp := (Tmp and not Unsigned_32'(16#C000_0000#)) or Unsigned_32'(16#0000_1FFD#);
      MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_GCVM_L2_FAULT_CNTL, Tmp);
      --  Flush GFXHUB VMID 0 TLB after aperture/domain setup (gmc_v10_0_gart_enable).
      MMIO.Write_Reg (GC_Base_0, VM.GC_Reg_VM_Invalidate_Eng0_Req, VM.Encode_VM_Invalidate_Req (1));
      for Poll in 1 .. 5_000 loop
         exit when (MMIO.Read_Reg (GC_Base_0, VM.GC_Reg_VM_Invalidate_Eng0_Ack) and 1) /= 0;
      end loop;

      MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_GCVM_L2_ID_APER_LO_LO, 16#FFFF_FFFF#);
      MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_GCVM_L2_ID_APER_LO_HI, 16#0000_000F#);
      MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_GCVM_L2_ID_APER_HI_LO, 0);
      MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_GCVM_L2_ID_APER_HI_HI, 0);
      MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_GCVM_L2_ID_PHYS_LO, 0);
      MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_GCVM_L2_ID_PHYS_HI, 0);

      for Eng in Unsigned_32 range 0 .. 17 loop
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_GCVM_INV_ENG0_RNG_LO + 2 * Eng, 16#FFFF_FFFF#);
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_GCVM_INV_ENG0_RNG_HI + 2 * Eng, 16#0000_001F#);
      end loop;

      Log ("radeon-gpu: [stage 6] GFXHUB 2.1 enabled fb_base=" & Hex (Unsigned_64 (GC_FB_Base), 6) &
           " fb_top=" & Hex (Unsigned_64 (GC_FB_Top), 6) &
           " fb_off=" & Hex (Unsigned_64 (GC_FB_Off), 6));
   end Init_GFXHUB_2_1;

   procedure Init_PSP_Firmware is
      PSP_Boot   : constant Unsigned_32 := MMIO.Read_Reg_Indirect (MP0_Base_0, PSP.MP0_Reg_C2PMSG_35);
      PSP_Ring   : constant Unsigned_32 := MMIO.Read_Reg_Indirect (MP0_Base_0, PSP.MP0_Reg_C2PMSG_64);
      RLC_Before : constant Unsigned_32 := MMIO.Read_Reg (GC_Base_1, PM4.GC_Reg_RLC_CNTL);
      GRBM_Stat  : constant Unsigned_32 := MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_GRBM_STATUS);
      Ring_MC    : Unsigned_64;
      Stage_MC   : Unsigned_64;
      TMR_MC     : Unsigned_64;
      TMR_PA     : Unsigned_64;
      C2P64      : Unsigned_32 := 0;
      Resp       : Unsigned_32 := 0;
      TOC_TMR_Sz : Unsigned_32 := 0;
      Ignored_T  : Unsigned_32 := 0;
      Actual_TMR : Unsigned_32 := 0;
      UBytes     : Unsigned_32 := 0;
      Step_OK    : Boolean := False;
      Deadline   : Unsigned_64;
   begin
      PSP_FW_Ready := False;
      Log ("radeon-gpu: [stage 6] PSP 13.0.5 c2p35=" & Hex (Unsigned_64 (PSP_Boot), 8) &
           " c2p64=" & Hex (Unsigned_64 (PSP_Ring), 8) &
           " ready=" & Boolean'Image ((PSP_Ring and PSP.PSP_C2P_Ready_Bit) /= 0) &
           " rlc_cntl=" & Hex (Unsigned_64 (RLC_Before), 8) &
           " grbm=" & Hex (Unsigned_64 (GRBM_Stat), 8));

      if not VRAM_Mapped or else FB_MC_Base = 0
        or else FB_MC_Base > Unsigned_64'Last - Boot.VRAM_Aperture_Bytes
        or else (PSP_Ring and PSP.PSP_C2P_Ready_Bit) = 0
        or else FW_Verified_Count < 9
      then
         return;
      end if;

      --  Zero PSP ring, command buffer, and fence page in VRAM.
      MMIO.Fill_32 (Boot.VRAM_Virtual + FQ.PSP_Ring_VRAM_Offset, 16_384, 0);
      Flush_HDP_Write;

      Ring_MC  := FQ.VRAM_MC_Address (FB_MC_Base, FQ.PSP_Ring_VRAM_Offset);
      Stage_MC := FQ.VRAM_MC_Address (FB_MC_Base, FQ.PSP_Stage_VRAM_Offset);
      TMR_MC   := FQ.VRAM_MC_Address (FB_MC_Base, FQ.PSP_TMR_VRAM_Offset);
      TMR_PA   := FB_VRAM_Offset + FQ.PSP_TMR_VRAM_Offset;

      --  Create PSP KM ring (psp_v13_0_ring_create).
      MMIO.Write_Reg_Indirect (MP0_Base_0, PSP.MP0_Reg_C2PMSG_69,
                               Unsigned_32 (Ring_MC and 16#FFFF_FFFF#));
      MMIO.Write_Reg_Indirect (MP0_Base_0, PSP.MP0_Reg_C2PMSG_70,
                               Unsigned_32 (Shift_Right (Ring_MC, 32) and 16#FFFF_FFFF#));
      MMIO.Write_Reg_Indirect (MP0_Base_0, PSP.MP0_Reg_C2PMSG_71, 4_096);
      MMIO.Write_Reg_Indirect (MP0_Base_0, PSP.MP0_Reg_C2PMSG_64, PSP.PSP_Ring_Cmd_Init_KM);

      Deadline := Now_Ms + 50;
      loop
         C2P64 := MMIO.Read_Reg_Indirect (MP0_Base_0, PSP.MP0_Reg_C2PMSG_64);
         exit when (C2P64 and PSP.PSP_C2P_Ready_Bit) /= 0 or else Now_Ms >= Deadline;
      end loop;
      if not PSP.PSP_C2P_Status_OK (C2P64) then
         Log ("radeon-gpu: [stage 6] PSP ring init returned c2p64=" & Hex (Unsigned_64 (C2P64), 8) &
              " (keeping UEFI firmware state)", CuBit.Log_Records.Warning);
         return;
      end if;
      PSP.Note_Ring_Created (PSP_State);

      --  1) LOAD_TOC -> obtains required TMR size from PSP at resp.tmr_size (+880).
      Load_FW_Payload_To_VRAM (PSP.FW_PSP_TOC, UBytes, Step_OK);
      if not Step_OK or else UBytes = 0 then
         Log ("radeon-gpu: [stage 6] failed to stage psp_13_0_5_toc.bin", CuBit.Log_Records.Warning);
         return;
      end if;
      Submit_PSP_Command (PSP.Encode_Load_TOC (Stage_MC, UBytes), Resp, TOC_TMR_Sz, Step_OK);
      if not Step_OK then
         Log ("radeon-gpu: [stage 6] PSP LOAD_TOC resp=" & Hex (Unsigned_64 (Resp), 8),
              CuBit.Log_Records.Warning);
         return;
      end if;
      Actual_TMR :=
        (if TOC_TMR_Sz >= 1_048_576 and then Unsigned_64 (TOC_TMR_Sz) <= FQ.PSP_TMR_VRAM_Bytes
         then TOC_TMR_Sz
         else Unsigned_32 (FQ.PSP_TMR_VRAM_Bytes));
      Log ("radeon-gpu: [stage 6] PSP LOAD_TOC OK toc_tmr_size=" & Img64 (Unsigned_64 (TOC_TMR_Sz)) &
           " using=" & Img64 (Unsigned_64 (Actual_TMR)) & " tmr_pa=" & Hex (TMR_PA));
      PSP.Note_TOC_Loaded (PSP_State, Actual_TMR);

      --  2) SETUP_TMR (16 MiB-aligned VRAM carveout with virt_phy_addr=1 + TMR_PA).
      Submit_PSP_Command
        (PSP.Encode_Setup_TMR (TMR_MC, TMR_PA, Actual_TMR), Resp, Ignored_T, Step_OK);
      if not Step_OK then
         Log ("radeon-gpu: [stage 6] PSP SETUP_TMR resp=" & Hex (Unsigned_64 (Resp), 8),
              CuBit.Log_Records.Warning);
         return;
      end if;
      PSP.Note_TMR_Ready (PSP_State);

      --  3) LOAD_IP_FW for DMCUB, GC RLC (all v2.2 sub-blobs), PFP, ME, CE,
      --     MEC1 + MEC1_JT, and SDMA0.
      declare
         procedure Load_Sub_FW
           (Kind        : PSP.Firmware_Kind;
            FW_Type     : Unsigned_32;
            File_Off    : Unsigned_64;
            Slice_Bytes : Unsigned_32;
            Label       : String;
            OK_Out      : out Boolean)
         is
            Sub_OK : Boolean := False;
         begin
            OK_Out := False;
            Load_FW_Slice_To_VRAM (Kind, File_Off, Slice_Bytes, Sub_OK);
            if not Sub_OK then
               Log ("radeon-gpu: [stage 6] PSP stage failed " & Label, CuBit.Log_Records.Warning);
               return;
            end if;
            Submit_PSP_Command
              (PSP.Encode_Load_IP_FW_Raw (FW_Type, Stage_MC, Slice_Bytes),
               Resp, Ignored_T, Sub_OK);
            if not Sub_OK then
               Log ("radeon-gpu: [stage 6] PSP LOAD_IP_FW " & Label &
                    " type=" & Img (Natural (FW_Type)) &
                    " resp=" & Hex (Unsigned_64 (Resp), 8),
                    CuBit.Log_Records.Warning);
            end if;
            OK_Out := Sub_OK;
         end Load_Sub_FW;

         Loaded_Cnt : Natural := 0;
         Sub_OK     : Boolean := False;
         All_RLC_OK : Boolean := True;
         All_MEC_OK : Boolean := True;
      begin
         --  Match Linux AMDGPU_UCODE_ID load order (amdgpu_psp.c):
         --  SDMA0(9) -> CE(3) -> PFP(2) -> ME(1) -> MEC1(4) [skip MEC1_JT on autoload]
         --  -> RLC restore/IRAM/DRAM -> RLC_G(8) -> AUTOLOAD_RLC -> DMCUB(51).
         declare
            Simple_List : constant array (1 .. 4) of PSP.Firmware_Kind :=
              [PSP.FW_SDMA0, PSP.FW_GC_CE, PSP.FW_GC_PFP, PSP.FW_GC_ME];
         begin
            for Kind of Simple_List loop
               Load_FW_Payload_To_VRAM (Kind, UBytes, Step_OK);
               if Step_OK and then UBytes > 0 then
                  Submit_PSP_Command
                    (PSP.Encode_Load_IP_FW (Kind, Stage_MC, UBytes), Resp, Ignored_T, Step_OK);
                  if Step_OK then
                     PSP.Note_Firmware_Loaded (PSP_State, Kind);
                     Loaded_Cnt := Loaded_Cnt + 1;
                  else
                     Log ("radeon-gpu: [stage 6] PSP LOAD_IP_FW " & PSP.Firmware_Filename (Kind) &
                          " resp=" & Hex (Unsigned_64 (Resp), 8), CuBit.Log_Records.Warning);
                  end if;
               end if;
            end loop;
         end;

         --  GC 10.3.6 MEC1(4) — skip MEC1_JT(5) when PSP autoload is enabled
         --  (amdgpu_psp.c: fw_load_skip_check skips CP_MEC1_JT on autoload).
         Load_Sub_FW (PSP.FW_GC_MEC, PSP.PSP_FW_Type (PSP.FW_GC_MEC), 256, 267_440, "mec1", Sub_OK);
         All_MEC_OK := Sub_OK;
         if All_MEC_OK then
            PSP.Note_Firmware_Loaded (PSP_State, PSP.FW_GC_MEC);
            Loaded_Cnt := Loaded_Cnt + 1;
         end if;

         --  GC 10.3.6 RLC v2.2: SRM_CNTL(22) + GPM_MEM(20) + SRM_MEM(21) + IRAM(26) + DRAM_BOOT(48) + RLC_G(8)
         Load_Sub_FW (PSP.FW_GC_RLC, PSP.FW_Type_RLC_RESTORE_SRM_CNTL, 25_344, 592, "rlc_cntl", Sub_OK);
         All_RLC_OK := All_RLC_OK and Sub_OK;
         Load_Sub_FW (PSP.FW_GC_RLC, PSP.FW_Type_RLC_RESTORE_GPM_MEM, 25_936, 1_536, "rlc_gpm", Sub_OK);
         All_RLC_OK := All_RLC_OK and Sub_OK;
         Load_Sub_FW (PSP.FW_GC_RLC, PSP.FW_Type_RLC_RESTORE_SRM_MEM, 27_472, 17_536, "rlc_srm", Sub_OK);
         All_RLC_OK := All_RLC_OK and Sub_OK;
         Load_Sub_FW (PSP.FW_GC_RLC, PSP.FW_Type_RLC_IRAM, 45_008, 66_048, "rlc_iram", Sub_OK);
         All_RLC_OK := All_RLC_OK and Sub_OK;
         Load_Sub_FW (PSP.FW_GC_RLC, PSP.FW_Type_RLC_DRAM_BOOT, 111_056, 66_048, "rlc_dram", Sub_OK);
         All_RLC_OK := All_RLC_OK and Sub_OK;
         Load_Sub_FW (PSP.FW_GC_RLC, PSP.PSP_FW_Type (PSP.FW_GC_RLC), 256, 25_088, "rlc_g", Sub_OK);
         All_RLC_OK := All_RLC_OK and Sub_OK;
         if All_RLC_OK then
            PSP.Note_Firmware_Loaded (PSP_State, PSP.FW_GC_RLC);
            Loaded_Cnt := Loaded_Cnt + 1;
         end if;

         --  4) AUTOLOAD_RLC immediately after RLC_G (matches amdgpu_psp.c:4077)
         --     followed by DMCUB(51), then wait for RLC_RLCS_BOOTLOAD_STATUS.
         Resp := 0;
         if PSP_State.Loaded (PSP.FW_SDMA0)
           and then PSP_State.Loaded (PSP.FW_GC_CE)
           and then PSP_State.Loaded (PSP.FW_GC_PFP)
           and then PSP_State.Loaded (PSP.FW_GC_ME)
           and then PSP_State.Loaded (PSP.FW_GC_MEC)
           and then PSP_State.Loaded (PSP.FW_GC_RLC)
         then
            Submit_PSP_Command (PSP.Encode_Autoload_RLC, Resp, Ignored_T, Step_OK);
            if Step_OK then
               PSP_FW_Ready := True;
            else
               Log ("radeon-gpu: [stage 6] PSP AUTOLOAD_RLC resp=" & Hex (Unsigned_64 (Resp), 8),
                    CuBit.Log_Records.Warning);
            end if;
         end if;

         --  Snapshot UEFI GOP's live CW3 (AtomBIOS VBIOS mirror) and gracefully
         --  halt GOP DMCUB before PSP authenticates & loads DAL dcn_3_1_5_dmcub.bin.
         GOP_CW3_Base   := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DMCUB_REGION3_CW3_BASE);
         GOP_CW3_Top    := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DMCUB_REGION3_CW3_TOP);
         GOP_CW3_Off_Lo := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DMCUB_REGION3_CW3_OFF);
         GOP_CW3_Off_Hi := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DMCUB_REGION3_CW3_OFFH);

         declare
            Cntl2_Val : constant Unsigned_32 := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DMCUB_CNTL2);
            Cntl_Val  : constant Unsigned_32 := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DMCUB_CNTL);
            Stop_End  : Unsigned_64;
         begin
            if (Cntl2_Val and DMC.DMCUB_CNTL2_Soft_Reset_Bit) = 0 then
               MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DMCUB_GPINT_DATAIN1, DMC.DMUB_GPINT_Stop_FW_Cmd);
               Stop_End := Now_Ms + 50;
               loop
                  exit when MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DMCUB_SCRATCH7) = DMC.DMUB_GPINT_Stop_FW_Resp;
                  exit when (MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DMCUB_CNTL) and DMC.DMCUB_CNTL_PWait_Bit) /= 0;
                  exit when Now_Ms >= Stop_End;
               end loop;
            end if;
            if (Cntl_Val and DMC.DMCUB_CNTL_Enable_Bit) /= 0 then
               MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DMCUB_CNTL2,
                               Cntl2_Val or DMC.DMCUB_CNTL2_Soft_Reset_Bit);
               MMIO.Write_Reg (DMU_Base_2, DMC.Reg_MMHUBBUB_SOFT_RESET,
                               MMIO.Read_Reg (DMU_Base_2, DMC.Reg_MMHUBBUB_SOFT_RESET)
                               or DMC.MMHUBBUB_DMUIF_Reset_Bit);
               MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DMCUB_CNTL,
                               Cntl_Val and not DMC.DMCUB_CNTL_Enable_Bit);
            end if;
            MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DMCUB_GPINT_DATAIN1, 0);
         end;

         --  Load authenticated DAL dcn_3_1_5_dmcub.bin via PSP 13.0.5 (sets CW0/CW1/SEC_CNTL).
         Load_FW_Payload_To_VRAM (PSP.FW_DMCUB, UBytes, Step_OK);
         if Step_OK and then UBytes > 0 then
            Submit_PSP_Command
              (PSP.Encode_Load_IP_FW (PSP.FW_DMCUB, Stage_MC, UBytes), Resp, Ignored_T, Step_OK);
            if Step_OK then
               PSP.Note_Firmware_Loaded (PSP_State, PSP.FW_DMCUB);
               Loaded_Cnt := Loaded_Cnt + 1;
            else
               Log ("radeon-gpu: [stage 6] PSP LOAD_IP_FW dmcub resp=" & Hex (Unsigned_64 (Resp), 8),
                    CuBit.Log_Records.Warning);
            end if;
         end if;
         if PSP_FW_Ready and then PSP.Core_Graphics_Firmware_Loaded (PSP_State) then
            PSP.Finalize_Autoload (PSP_State);
         end if;

         --  5) Wait for RLC autoload completion (gfx_v10_0_wait_for_rlc_autoload_complete):
         --     RLC_RLCS_BOOTLOAD_STATUS bit 31 = 1 AND CP_STAT = 0.
         --     Program RLC_CSIB clear-state buffer (gfx_v10_0_init_csb), disable RLC-SMU
         --     GFXOFF handshake (RLC_PG_CNTL[23] = 1), and enable RLC SRM.
         declare
            Boot_Stat : Unsigned_32 := 0;
            CP_S      : Unsigned_32 := 0;
            PFP_IC_Lo : Unsigned_32 := 0;
            PFP_IC_Hi : Unsigned_32 := 0;
            ME_IC_Lo  : Unsigned_32 := 0;
            ME_IC_Hi  : Unsigned_32 := 0;
            CE_IC_Lo  : Unsigned_32 := 0;
            CE_IC_Hi  : Unsigned_32 := 0;
            PFP_IC_C  : Unsigned_32 := 0;
            ME_IC_C   : Unsigned_32 := 0;
            CE_IC_C   : Unsigned_32 := 0;
            Wait_End  : constant Unsigned_64 := Now_Ms + 200;
         begin
            if PSP_FW_Ready then
               loop
                  Boot_Stat := MMIO.Read_Reg (GC_Base_1, PM4.GC_Reg_RLC_BOOTLOAD_STATUS);
                  CP_S      := MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_CP_STAT);
                  exit when (Boot_Stat and 16#8000_0000#) /= 0 and then CP_S = 0;
                  exit when Now_Ms >= Wait_End;
               end loop;
               --  Full GC 10.3.6 Clear-State Indirect Buffer (949 dwords = 3796 bytes)
               --  at Scratch + 16384 (16 KiB reserved before MQD at Scratch + 32768).
               declare
                  CSB_Off : constant Unsigned_64 := FQ.Scratch_VRAM_Offset + 16_384;
                  CSB_MC  : constant Unsigned_64 := FQ.VRAM_MC_Address (FB_MC_Base, CSB_Off);
                  CSB_Pkt : constant PM4.GFX10_CSB_Buffer :=
                    PM4.Build_GFX10_Clear_State_Buffer (Tile_Steering_Override => 0);
                  PG  : constant Unsigned_32 := MMIO.Read_Reg (GC_Base_1, PM4.GC_Reg_RLC_PG_CNTL);
                  SRM : constant Unsigned_32 := MMIO.Read_Reg (GC_Base_1, PM4.GC_Reg_RLC_SRM_CNTL);
               begin
                  for I in CSB_Pkt'Range loop
                     MMIO.Write_VRAM_U32 (CSB_Off + Unsigned_64 (I) * 4, CSB_Pkt (I));
                  end loop;
                  Flush_HDP_Write;
                  MMIO.Write_Reg (GC_Base_1, PM4.GC_Reg_RLC_CSIB_ADDR_HI,
                                  Unsigned_32 (Shift_Right (CSB_MC, 32) and 16#FFFF_FFFF#));
                  MMIO.Write_Reg (GC_Base_1, PM4.GC_Reg_RLC_CSIB_ADDR_LO,
                                  Unsigned_32 (CSB_MC and 16#FFFF_FFFC#));
                  MMIO.Write_Reg (GC_Base_1, PM4.GC_Reg_RLC_CSIB_LENGTH, CSB_Pkt'Length);
                  --  Enter RLC safe mode (gfx_v10_cntl_pg) to disable GFX PG / CP PG / SMU handshake.
                  MMIO.Write_Reg (GC_Base_1, PM4.GC_Reg_RLC_SAFE_MODE, 16#0000_0003#);
                  for Poll in 1 .. 10_000 loop
                     exit when (MMIO.Read_Reg (GC_Base_1, PM4.GC_Reg_RLC_SAFE_MODE) and 1) = 0;
                  end loop;
                  MMIO.Write_Reg (GC_Base_1, PM4.GC_Reg_RLC_PG_CNTL,
                                  (PG and not Unsigned_32'(16#0000_0001#)) or 16#0080_8000#);
                  MMIO.Write_Reg (GC_Base_1, PM4.GC_Reg_RLC_SRM_CNTL, SRM or 3);
                  MMIO.Write_Reg (GC_Base_1, PM4.GC_Reg_RLC_SAFE_MODE, 16#0000_0001#);
               end;
               PFP_IC_Lo := MMIO.Read_Reg (GC_Base_1, PM4.GC_Reg_CP_PFP_IC_BASE_LO);
               PFP_IC_Hi := MMIO.Read_Reg (GC_Base_1, PM4.GC_Reg_CP_PFP_IC_BASE_HI);
               PFP_IC_C  := MMIO.Read_Reg (GC_Base_1, PM4.GC_Reg_CP_PFP_IC_BASE_CNTL);
               ME_IC_Lo  := MMIO.Read_Reg (GC_Base_1, PM4.GC_Reg_CP_ME_IC_BASE_LO);
               ME_IC_Hi  := MMIO.Read_Reg (GC_Base_1, PM4.GC_Reg_CP_ME_IC_BASE_HI);
               ME_IC_C   := MMIO.Read_Reg (GC_Base_1, PM4.GC_Reg_CP_ME_IC_BASE_CNTL);
               CE_IC_Lo  := MMIO.Read_Reg (GC_Base_1, PM4.GC_Reg_CP_CE_IC_BASE_LO);
               CE_IC_Hi  := MMIO.Read_Reg (GC_Base_1, PM4.GC_Reg_CP_CE_IC_BASE_HI);
               CE_IC_C   := MMIO.Read_Reg (GC_Base_1, PM4.GC_Reg_CP_CE_IC_BASE_CNTL);
            end if;
            Log ("radeon-gpu: [stage 6] PSP autoload loaded=" & Img (Loaded_Cnt) & "/7" &
                 " phase=" & PSP.PSP_Phase'Image (PSP_State.Phase) &
                 " rlc=" & Hex (Unsigned_64 (MMIO.Read_Reg (GC_Base_1, PM4.GC_Reg_RLC_CNTL)), 8) &
                 " bootload=" & Hex (Unsigned_64 (Boot_Stat), 8) &
                 " cp_stat=" & Hex (Unsigned_64 (CP_S), 8));
            Log ("radeon-gpu: [stage 6] CP IC pfp=" &
                 Hex (Shift_Left (Unsigned_64 (PFP_IC_Hi), 32) or Unsigned_64 (PFP_IC_Lo)) &
                 "/" & Hex (Unsigned_64 (PFP_IC_C), 8) &
                 " me=" &
                 Hex (Shift_Left (Unsigned_64 (ME_IC_Hi), 32) or Unsigned_64 (ME_IC_Lo)) &
                 "/" & Hex (Unsigned_64 (ME_IC_C), 8) &
                 " ce=" &
                 Hex (Shift_Left (Unsigned_64 (CE_IC_Hi), 32) or Unsigned_64 (CE_IC_Lo)) &
                 "/" & Hex (Unsigned_64 (CE_IC_C), 8));
         end;
      end;
   end Init_PSP_Firmware;

   ---------------------------------------------------------------------------
   --  Stage 6b: GMC 10.3.6 4-level GPUVM page-table engine (VRAM PT pool)
   ---------------------------------------------------------------------------
   function PT_Page_VRAM_Offset (Idx : VM.PT_Page_Index) return Unsigned_64 is
     (FQ.GPUVM_PT_VRAM_Offset + Unsigned_64 (Idx) * Page_Bytes);

   procedure Alloc_Zero_PT_Page (Idx : out VM.PT_Page_Index; OK : out Boolean) is
   begin
      VM.Alloc_PT_Page (VM_PT_Pool, OK, Idx);
      if OK and then VRAM_Mapped then
         MMIO.Fill_32 (Boot.VRAM_Virtual + PT_Page_VRAM_Offset (Idx), Page_Bytes, 0);
         MMIO.Write_Fence;
         Flush_HDP_Write;
      end if;
   end Alloc_Zero_PT_Page;

   function Ensure_Session_PDB2 (Slot : RS.Session_Slot) return Boolean is
      Idx : VM.PT_Page_Index;
      OK  : Boolean;
   begin
      if Session_Has_PDB2 (Slot) then
         return True;
      end if;
      Alloc_Zero_PT_Page (Idx, OK);
      if OK then
         Session_Has_PDB2 (Slot)  := True;
         Session_PDB2_Page (Slot) := Idx;
      end if;
      return OK;
   end Ensure_Session_PDB2;

   procedure Flush_GPUVM_TLB (VMID_Mask : Unsigned_16) is
      Req : constant Unsigned_32 := VM.Encode_VM_Invalidate_Req (VMID_Mask);
      Ack : Unsigned_32 := 0;
   begin
      if not MMIO_Mapped or else VMID_Mask = 0 then
         return;
      end if;
      MMIO.Write_Reg (GC_Base_0, VM.GC_Reg_VM_Invalidate_Eng0_Req, Req);
      for Poll in 1 .. 5_000 loop
         Ack := MMIO.Read_Reg (GC_Base_0, VM.GC_Reg_VM_Invalidate_Eng0_Ack);
         exit when (Ack and Unsigned_32 (VMID_Mask)) = Unsigned_32 (VMID_Mask);
      end loop;
      MMIO.Write_Reg_Indirect (MMHUB_Base_1, VM.MMHUB_Reg_VM_Invalidate_Eng0_Req, Req);
      for Poll in 1 .. 5_000 loop
         Ack := MMIO.Read_Reg_Indirect (MMHUB_Base_1, VM.MMHUB_Reg_VM_Invalidate_Eng0_Ack);
         exit when (Ack and Unsigned_32 (VMID_Mask)) = Unsigned_32 (VMID_Mask);
      end loop;
   end Flush_GPUVM_TLB;

   procedure Program_VMID_Context (VMID : VM.User_VMID; Root_PA : Unsigned_64) is
      --  GFX10+ GCVM/MMVM_CONTEXTx_PAGE_TABLE_BASE_ADDR takes the 64-bit VRAM
      --  physical byte address OR'd with PTE_VALID (bit 0) (amdgpu_gmc_pd_addr).
      PD_Addr : constant Unsigned_64 := (Root_PA and VM.Page_Addr_Mask) or VM.PTE_Valid_Bit;
      Base_Lo : constant Unsigned_32 := Unsigned_32 (PD_Addr and 16#FFFF_FFFF#);
      Base_Hi : constant Unsigned_32 := Unsigned_32 (Shift_Right (PD_Addr, 32) and 16#FFFF_FFFF#);
      Cntl    : constant Unsigned_32 := VM.Encode_VM_Context_Cntl (Depth => 3, Enable => True);
      V       : constant Unsigned_32 := Unsigned_32 (VMID);
   begin
      if not MMIO_Mapped then
         return;
      end if;
      --  Program GFXHUB (GC 10.3.6) VMID context (4-level 48-bit GPUVM).
      MMIO.Write_Reg (GC_Base_0, VM.GC_Reg_VM_Context0_PT_Base_Lo + 2 * V, Base_Lo);
      MMIO.Write_Reg (GC_Base_0, VM.GC_Reg_VM_Context0_PT_Base_Hi + 2 * V, Base_Hi);
      MMIO.Write_Reg (GC_Base_0, VM.GC_Reg_VM_Context0_PT_Start_Lo + 2 * V, 0);
      MMIO.Write_Reg (GC_Base_0, VM.GC_Reg_VM_Context0_PT_Start_Hi + 2 * V, 0);
      MMIO.Write_Reg (GC_Base_0, VM.GC_Reg_VM_Context0_PT_End_Lo + 2 * V, 16#FFFF_FFFF#);
      MMIO.Write_Reg (GC_Base_0, VM.GC_Reg_VM_Context0_PT_End_Hi + 2 * V, 16#0000_000F#);
      MMIO.Write_Reg (GC_Base_0, VM.GC_Reg_VM_Context0_Cntl + V, Cntl);

      --  Mirror into MMHUB 2.4.1 so SDMA/MM engines see the identical VMID table.
      MMIO.Write_Reg_Indirect (MMHUB_Base_1, VM.MMHUB_Reg_VM_Context0_PT_Base_Lo + 8 * V, Base_Lo);
      MMIO.Write_Reg_Indirect (MMHUB_Base_1, VM.MMHUB_Reg_VM_Context0_PT_Base_Hi + 8 * V, Base_Hi);
      MMIO.Write_Reg_Indirect (MMHUB_Base_1, VM.MMHUB_Reg_VM_Context0_PT_Start_Lo + 8 * V, 0);
      MMIO.Write_Reg_Indirect (MMHUB_Base_1, VM.MMHUB_Reg_VM_Context0_PT_Start_Hi + 8 * V, 0);
      MMIO.Write_Reg_Indirect (MMHUB_Base_1, VM.MMHUB_Reg_VM_Context0_PT_End_Lo + 8 * V, 16#FFFF_FFFF#);
      MMIO.Write_Reg_Indirect (MMHUB_Base_1, VM.MMHUB_Reg_VM_Context0_PT_End_Hi + 8 * V, 16#0000_000F#);
      MMIO.Write_Reg_Indirect (MMHUB_Base_1, VM.MMHUB_Reg_VM_Context0_Cntl + V, Cntl);

      Flush_GPUVM_TLB (Shift_Left (Unsigned_16'(1), VMID));
   end Program_VMID_Context;

   function Ensure_Sysmem_Slabs (First_Slab, Last_Slab : SP.Slab_Index) return Boolean is
      Msg : Message;
      Tag : MessageTag;
   begin
      for S in First_Slab .. Last_Slab loop
         if not SP.Slab_Ready (Sysmem, S) then
            Msg := NULL_MESSAGE;
            Msg.tag := (label => Boot.Alloc_Slab_Label, length => 4,
                        protocol => 0, ipc => <>, reserved => 0);
            Msg.words := [Unsigned_64 (S), 0, 0, 0];
            Tag := HIPC.Call (Startup.Device_Manager, Msg, Deadline_After (500));
            if Tag.label /= Boot.Alloc_Slab_Label
              or else Msg.words (0) /= 0
              or else Msg.words (1) = 0
              or else Msg.words (1) mod Boot.Sysmem_Slab_Bytes /= 0
              or else Msg.words (1) > 16#0000_FFFF_FFE0_0000#
            then
               return False;
            end if;
            SP.Register_Slab (Sysmem, S, Msg.words (1));
         end if;
      end loop;
      return True;
   end Ensure_Sysmem_Slabs;

   procedure Map_Session_GPUVM_Range
     (Slot            : RS.Session_Slot;
      GPU_VA          : Unsigned_64;
      Target_VRAM_Off : Unsigned_64;
      Bytes           : Unsigned_64;
      Unmap           : Boolean;
      Use_Sysmem      : Boolean := False;
      Sysmem_Page0    : SP.Page_Index := 0)
   is
      Pages   : constant Unsigned_64 := Bytes / Page_Bytes;
      Done    : Unsigned_64 := 0;
      Cur_VA  : Unsigned_64 := GPU_VA;
      Cur_Off : Unsigned_64 := Target_VRAM_Off;

      function Descend_Or_Alloc
        (Table_VRAM_Off : Unsigned_64;
         Entry_Idx      : VM.Level_Index;
         Create         : Boolean;
         Next_VRAM_Off  : out Unsigned_64) return Boolean
      is
         E_Off   : constant Unsigned_64 := Table_VRAM_Off + Unsigned_64 (Entry_Idx) * 8;
         Raw_PDE : constant Unsigned_64 := MMIO.Read_VRAM_U64 (E_Off);
         New_Idx : VM.PT_Page_Index;
         OK      : Boolean;
         Next_PA : Unsigned_64;
      begin
         Next_VRAM_Off := 0;
         if (Raw_PDE and VM.PTE_Valid_Bit) /= 0 then
            Next_PA := VM.Decode_Phys_Addr (Raw_PDE);
            if Next_PA >= FB_VRAM_Offset
              and then Next_PA - FB_VRAM_Offset < Boot.VRAM_Aperture_Bytes
            then
               Next_VRAM_Off := Next_PA - FB_VRAM_Offset;
               return True;
            end if;
            return False;
         elsif not Create then
            return False;
         end if;
         Alloc_Zero_PT_Page (New_Idx, OK);
         if not OK then
            return False;
         end if;
         Next_VRAM_Off := PT_Page_VRAM_Offset (New_Idx);
         Next_PA       := (FB_VRAM_Offset + Next_VRAM_Off) and VM.Page_Addr_Mask;
         MMIO.Write_VRAM_U64 (E_Off, VM.Encode_PDE (Next_PA, In_Sysmem => False));
         return True;
      end Descend_Or_Alloc;
   begin
      if not VRAM_Mapped
        or else FB_VRAM_Offset > Unsigned_64'Last - Boot.VRAM_Aperture_Bytes
      then
         return;
      end if;
      if not Ensure_Session_PDB2 (Slot) then
         return;
      end if;

      while Done < Pages loop
         declare
            Idx          : constant VM.VA_Indices := VM.Split_VA (Cur_VA);
            PDB2_Off     : constant Unsigned_64 := PT_Page_VRAM_Offset (Session_PDB2_Page (Slot));
            PDB1_Off     : Unsigned_64;
            PDB0_Off     : Unsigned_64;
            PTB_Off      : Unsigned_64;
            Rem_Total    : constant Unsigned_64 := Pages - Done;
            Rem_PTB      : constant Unsigned_64 := 512 - Unsigned_64 (Idx.PTB);
            Step_Pages   : Unsigned_64 := Unsigned_64'Min (Rem_Total, Rem_PTB);
            Frag         : VM.PTE_Fragment_Log2 := 0;
            Base_PA      : Unsigned_64 := 0;
            Have_Base_PA : Boolean := False;
         begin
            if not Unmap then
               if Use_Sysmem then
                  declare
                     Pg_Idx : constant Unsigned_64 := Unsigned_64 (Sysmem_Page0) + Done;
                     Rem_Slab : constant Unsigned_64 :=
                       Unsigned_64 (SP.Slab_Pages) - (Pg_Idx mod Unsigned_64 (SP.Slab_Pages));
                  begin
                     Step_Pages := Unsigned_64'Min (Step_Pages, Rem_Slab);
                     if Pg_Idx < Unsigned_64 (SP.Total_Pages) then
                        Base_PA := SP.Resolve_Page_Phys (Sysmem, SP.Page_Index (Pg_Idx));
                        if Base_PA /= 0 and then (Base_PA and not VM.Page_Addr_Mask) = 0 then
                           Have_Base_PA := True;
                           Frag := VM.Max_Fragment_Log2 (Cur_VA, Base_PA, Step_Pages);
                           Step_Pages := Shift_Left (Unsigned_64'(1), Frag);
                        else
                           Step_Pages := 1;
                        end if;
                     else
                        Step_Pages := 1;
                     end if;
                  end;
               elsif Cur_Off < Boot.VRAM_Aperture_Bytes then
                  declare
                     Rem_VRAM : constant Unsigned_64 := (Boot.VRAM_Aperture_Bytes - Cur_Off) / Page_Bytes;
                  begin
                     Step_Pages := Unsigned_64'Min (Step_Pages, Rem_VRAM);
                     Base_PA := (FB_VRAM_Offset + Cur_Off) and VM.Page_Addr_Mask;
                     Have_Base_PA := True;
                     Frag := VM.Max_Fragment_Log2 (Cur_VA, Base_PA, Step_Pages);
                     Step_Pages := Shift_Left (Unsigned_64'(1), Frag);
                  end;
               else
                  Step_Pages := 1;
               end if;
            end if;

            if Descend_Or_Alloc (PDB2_Off, Idx.PDB2, not Unmap, PDB1_Off)
              and then Descend_Or_Alloc (PDB1_Off, Idx.PDB1, not Unmap, PDB0_Off)
              and then Descend_Or_Alloc (PDB0_Off, Idx.PDB0, not Unmap, PTB_Off)
            then
               for K in 0 .. Step_Pages - 1 loop
                  declare
                     PTE_Val : Unsigned_64 := 0;
                  begin
                     if not Unmap and then Have_Base_PA then
                        declare
                           Page_PA : constant Unsigned_64 := Base_PA + K * Page_Bytes;
                        begin
                           if Use_Sysmem then
                              PTE_Val := VM.Encode_Sysmem_PTE
                                (Phys_Addr  => Page_PA,
                                 Readable   => True,
                                 Writeable  => True,
                                 Executable => True,
                                 Snooped    => True,
                                 MTYPE      => VM.MTYPE_NC,
                                 Fragment   => Frag);
                           else
                              PTE_Val := VM.Encode_VRAM_PTE
                                (VRAM_PA    => Page_PA,
                                 Readable   => True,
                                 Writeable  => True,
                                 Executable => True,
                                 Fragment   => Frag);
                           end if;
                        end;
                     end if;
                     MMIO.Write_VRAM_U64 (PTB_Off + (Unsigned_64 (Idx.PTB) + K) * 8, PTE_Val);
                  end;
               end loop;
            end if;

            Done    := Done + Step_Pages;
            Cur_VA  := Cur_VA + Step_Pages * Page_Bytes;
            Cur_Off := Cur_Off + Step_Pages * Page_Bytes;
         end;
      end loop;
      Flush_HDP_Write;
      if Session_VMID (Slot) in VM.User_VMID then
         Flush_GPUVM_TLB (Shift_Left (Unsigned_16'(1), Session_VMID (Slot)));
      end if;
   end Map_Session_GPUVM_Range;

   ---------------------------------------------------------------------------
   --  Stage 6c: SDMA 5.2.6 & GC 10.3.6 PM4 Rings + Boot Self-Test + 2D Fill
   ---------------------------------------------------------------------------
   procedure Write_Ring_Dwords
     (Ring_VRAM_Off : Unsigned_64;
      Start_WPTR    : Unsigned_64;
      Words         : PM4.DW_Array)
   is
      W : Unsigned_64 := Start_WPTR;
   begin
      for I in Words'Range loop
         MMIO.Write_VRAM_U32
           (Ring_VRAM_Off + Unsigned_64 (PM4.Ring_Slot (W)) * 4, Words (I));
         W := W + 1;
      end loop;
   end Write_Ring_Dwords;

   procedure Kick_SDMA_Ring (Doorbell_W : Unsigned_64) is
      Byte_W : constant Unsigned_64 := Shift_Left (Doorbell_W, 2);
   begin
      MMIO.Write_Fence;
      --  Update WPTR shadow (polled by SDMA F32_POLL_ENABLE), flush HDP write
      --  buffers so SDMA sees ring packets + WPTR in VRAM, ring BAR2 doorbell,
      --  and write direct MMIO WPTR for bare-metal wake guarantee.
      MMIO.Write_VRAM_U64 (FQ.WB_VRAM_Offset + WB_Off_SDMA_WPTR, Byte_W);
      Flush_HDP_Write;
      MMIO.Write_Doorbell_64 (PM4.Doorbell_Byte_Offset (PM4.Engine_SDMA0), Byte_W);
      MMIO.Write_Reg (SDMA0_Base_0, PM4.GC_Reg_SDMA0_RB_WPTR,
                      Unsigned_32 (Byte_W and 16#FFFF_FFFF#));
      MMIO.Write_Reg (SDMA0_Base_0, PM4.GC_Reg_SDMA0_RB_WPTR_HI,
                      Unsigned_32 (Shift_Right (Byte_W, 32) and 16#FFFF_FFFF#));
   end Kick_SDMA_Ring;

   procedure Kick_GFX_Ring (Doorbell_W : Unsigned_64) is
   begin
      MMIO.Write_Fence;
      MMIO.Write_VRAM_U64 (FQ.WB_VRAM_Offset + WB_Off_GFX_WPTR, Doorbell_W);
      Flush_HDP_Write;
      MMIO.Write_Doorbell_64 (PM4.Doorbell_Byte_Offset (PM4.Engine_GFX), Doorbell_W);
      MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_GFX_HQD_WPTR,
                      Unsigned_32 (Doorbell_W and 16#FFFF_FFFF#));
      MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_GFX_HQD_WPTR_HI,
                      Unsigned_32 (Shift_Right (Doorbell_W, 32) and 16#FFFF_FFFF#));
   end Kick_GFX_Ring;

   procedure Recover_SDMA0_Hang (Reason : String);

   function SDMA_Const_Fill_VRAM
     (Dst_VRAM_Off : Unsigned_64;
      Byte_Count   : Unsigned_64;
      Fill_Word    : Unsigned_32) return Boolean
   is
      Done       : Unsigned_64 := 0;
      Chunk_Max  : constant Unsigned_64 := 16#0040_0000#; -- 4 MiB per packet
      Fence_MC   : constant Unsigned_64 :=
        FQ.VRAM_MC_Address (FB_MC_Base, FQ.WB_VRAM_Offset + WB_Off_SDMA_Fence);
      Start_W    : Unsigned_64;
      Doorbell_W : Unsigned_64;
      Fence_Val  : Unsigned_64 := 0;
      Deadline   : Unsigned_64;
   begin
      if not SDMA_Online or else not VRAM_Mapped or else not Doorbell_Mapped
        or else Byte_Count = 0 or else Byte_Count mod 4 /= 0
        or else Dst_VRAM_Off + Byte_Count > Boot.VRAM_Aperture_Bytes
      then
         return False;
      end if;

      while Done < Byte_Count loop
         declare
            Chunk     : constant Unsigned_64 := Unsigned_64'Min (Chunk_Max, Byte_Count - Done);
            Dst_MC    : constant Unsigned_64 := FQ.VRAM_MC_Address (FB_MC_Base, Dst_VRAM_Off + Done);
            Fill_Pkt  : constant PM4.SDMA_Fill_Packet :=
              PM4.Build_SDMA_Const_Fill (Dst_MC, Fill_Word, Positive (Chunk));
            Fence_Pkt : PM4.SDMA_Fence_Packet;
            Trap_Pkt  : constant PM4.SDMA_Trap_Packet := PM4.Build_SDMA_Trap;
            Need_DW   : constant Positive := Fill_Pkt'Length + Fence_Pkt'Length + Trap_Pkt'Length;
         begin
            if not PM4.Has_Space (SDMA_Ring, Need_DW) then
               return False;
            end if;
            PM4.Reserve_Submit (SDMA_Ring, Need_DW, Now_Us, Start_W, Doorbell_W, Fence_Val);
            Fence_Pkt := PM4.Build_SDMA_Fence_64 (Fence_MC, Fence_Val);
            Write_Ring_Dwords (FQ.SDMA_Ring_VRAM_Offset, Start_W, Fill_Pkt);
            Write_Ring_Dwords (FQ.SDMA_Ring_VRAM_Offset, Start_W + Fill_Pkt'Length, Fence_Pkt);
            Write_Ring_Dwords
              (FQ.SDMA_Ring_VRAM_Offset, Start_W + Fill_Pkt'Length + Fence_Pkt'Length, Trap_Pkt);
            Kick_SDMA_Ring (Doorbell_W);
            Done := Done + Chunk;
         end;
      end loop;

      Deadline := Now_Ms + 25;
      loop
         Invalidate_HDP_Read;
         declare
            Obs_F : constant Unsigned_64 :=
              MMIO.Read_VRAM_U64 (FQ.WB_VRAM_Offset + WB_Off_SDMA_Fence);
            Obs_R : constant Unsigned_64 :=
              Shift_Right (MMIO.Read_VRAM_U64 (FQ.WB_VRAM_Offset + WB_Off_SDMA_RPTR), 2);
         begin
            PM4.Observe_Progress (SDMA_Ring, Obs_F, Obs_R, Now_Us);
            if Obs_F >= Fence_Val then
               SDMA_Fills := SDMA_Fills + 1;
               return True;
            end if;
         end;
         exit when Now_Ms >= Deadline;
      end loop;
      Recover_SDMA0_Hang ("const_fill");
      return False;
   end SDMA_Const_Fill_VRAM;

   --  Batched SDMA 5.2.6 linear DMA copy from GFXHUB VMID 0 GART (coherent WB
   --  DDR5 sysmem) into BAR0 VRAM scanout memory: submits all 4 MiB chunks in
   --  one ring kick with a single 64-bit fence (zero CPU BAR0 WC copy!).
   function SDMA_Copy_GART_To_VRAM
     (Src_GART_MC  : Unsigned_64;
      Dst_VRAM_Off : Unsigned_64;
      Byte_Count   : Unsigned_64) return Boolean
   is
      Chunk_Max  : constant Unsigned_64 := 16#0040_0000#; -- 4 MiB per packet
      Chunks     : Unsigned_64;
      Need_DW    : Positive;
      Fence_MC   : constant Unsigned_64 :=
        FQ.VRAM_MC_Address (FB_MC_Base, FQ.WB_VRAM_Offset + WB_Off_SDMA_Fence);
      Start_W    : Unsigned_64;
      Cur_W      : Unsigned_64;
      Doorbell_W : Unsigned_64;
      Fence_Val  : Unsigned_64 := 0;
      Done       : Unsigned_64 := 0;
      Deadline   : Unsigned_64;
      Fence_Pkt  : PM4.SDMA_Fence_Packet;
      Trap_Pkt   : constant PM4.SDMA_Trap_Packet := PM4.Build_SDMA_Trap;
   begin
      if not SDMA_Online or else not VRAM_Mapped or else not Doorbell_Mapped
        or else Byte_Count = 0 or else Byte_Count > FQ.Max_Frame_Bytes
        or else Dst_VRAM_Off + Byte_Count > Boot.VRAM_Aperture_Bytes
      then
         return False;
      end if;

      Chunks  := (Byte_Count + Chunk_Max - 1) / Chunk_Max;
      Need_DW := Positive (Chunks * 7 + Fence_Pkt'Length + Trap_Pkt'Length);
      if not PM4.Has_Space (SDMA_Ring, Need_DW) then
         return False;
      end if;

      PM4.Reserve_Submit (SDMA_Ring, Need_DW, Now_Us, Start_W, Doorbell_W, Fence_Val);
      Cur_W := Start_W;
      while Done < Byte_Count loop
         declare
            Chunk   : constant Unsigned_64 := Unsigned_64'Min (Chunk_Max, Byte_Count - Done);
            Dst_MC  : constant Unsigned_64 := FQ.VRAM_MC_Address (FB_MC_Base, Dst_VRAM_Off + Done);
            Copy_P  : constant PM4.SDMA_Copy_Packet :=
              PM4.Build_SDMA_Copy (Src_GART_MC + Done, Dst_MC, Positive (Chunk));
         begin
            Write_Ring_Dwords (FQ.SDMA_Ring_VRAM_Offset, Cur_W, Copy_P);
            Cur_W := Cur_W + Copy_P'Length;
            Done  := Done + Chunk;
         end;
      end loop;
      Fence_Pkt := PM4.Build_SDMA_Fence_64 (Fence_MC, Fence_Val);
      Write_Ring_Dwords (FQ.SDMA_Ring_VRAM_Offset, Cur_W, Fence_Pkt);
      Write_Ring_Dwords (FQ.SDMA_Ring_VRAM_Offset, Cur_W + Fence_Pkt'Length, Trap_Pkt);
      Kick_SDMA_Ring (Doorbell_W);

      Deadline := Now_Ms + 25;
      loop
         Invalidate_HDP_Read;
         declare
            Obs_F : constant Unsigned_64 :=
              MMIO.Read_VRAM_U64 (FQ.WB_VRAM_Offset + WB_Off_SDMA_Fence);
            Obs_R : constant Unsigned_64 :=
              Shift_Right (MMIO.Read_VRAM_U64 (FQ.WB_VRAM_Offset + WB_Off_SDMA_RPTR), 2);
         begin
            PM4.Observe_Progress (SDMA_Ring, Obs_F, Obs_R, Now_Us);
            if Obs_F >= Fence_Val then
               return True;
            end if;
         end;
         exit when Now_Ms >= Deadline;
      end loop;
      Recover_SDMA0_Hang ("copy_gart_to_vram");
      return False;
   end SDMA_Copy_GART_To_VRAM;

   --  Single-packet 13-dword SDMA 5.2.6 2D LINEAR_SUB_WINDOW DMA blit of the
   --  exact dirty rectangle (X, Y, Width, Height) from coherent DDR5 GART to
   --  BAR0 VRAM (zero off-rect row traffic!).
   function SDMA_Copy_Subwin_GART_To_VRAM
     (Src_Base_MC   : Unsigned_64;
      Dst_Base_MC   : Unsigned_64;
      Pitch_Pixels  : Positive;
      Slice_Pixels  : Positive;
      X, Y          : Natural;
      Width, Height : Positive) return Boolean
   is
      Fence_MC   : constant Unsigned_64 :=
        FQ.VRAM_MC_Address (FB_MC_Base, FQ.WB_VRAM_Offset + WB_Off_SDMA_Fence);
      Sub_Pkt    : PM4.SDMA_Subwin_Packet;
      Fence_Pkt  : PM4.SDMA_Fence_Packet;
      Trap_Pkt   : constant PM4.SDMA_Trap_Packet := PM4.Build_SDMA_Trap;
      Need_DW    : constant Positive := Sub_Pkt'Length + Fence_Pkt'Length + Trap_Pkt'Length;
      Start_W    : Unsigned_64;
      Doorbell_W : Unsigned_64;
      Fence_Val  : Unsigned_64 := 0;
      Deadline   : Unsigned_64;
   begin
      if not SDMA_Online or else not VRAM_Mapped or else not Doorbell_Mapped
        or else Pitch_Pixels > 16_384 or else Slice_Pixels > 268_435_456
        or else X > 16_383 or else Y > 16_383
        or else Width > 16_384 or else Height > 16_384
        or else not PM4.Has_Space (SDMA_Ring, Need_DW)
      then
         return False;
      end if;

      Sub_Pkt := PM4.Build_SDMA_Copy_Subwin_32
        (Src_Base_MC  => Src_Base_MC,
         Dst_Base_MC  => Dst_Base_MC,
         Pitch_Pixels => Pitch_Pixels,
         Slice_Pixels => Slice_Pixels,
         X => X, Y => Y, Width => Width, Height => Height);
      PM4.Reserve_Submit (SDMA_Ring, Need_DW, Now_Us, Start_W, Doorbell_W, Fence_Val);
      Fence_Pkt := PM4.Build_SDMA_Fence_64 (Fence_MC, Fence_Val);
      Write_Ring_Dwords (FQ.SDMA_Ring_VRAM_Offset, Start_W, Sub_Pkt);
      Write_Ring_Dwords (FQ.SDMA_Ring_VRAM_Offset, Start_W + Sub_Pkt'Length, Fence_Pkt);
      Write_Ring_Dwords
        (FQ.SDMA_Ring_VRAM_Offset, Start_W + Sub_Pkt'Length + Fence_Pkt'Length, Trap_Pkt);
      Kick_SDMA_Ring (Doorbell_W);

      Deadline := Now_Ms + 25;
      loop
         Invalidate_HDP_Read;
         declare
            Obs_F : constant Unsigned_64 :=
              MMIO.Read_VRAM_U64 (FQ.WB_VRAM_Offset + WB_Off_SDMA_Fence);
            Obs_R : constant Unsigned_64 :=
              Shift_Right (MMIO.Read_VRAM_U64 (FQ.WB_VRAM_Offset + WB_Off_SDMA_RPTR), 2);
         begin
            PM4.Observe_Progress (SDMA_Ring, Obs_F, Obs_R, Now_Us);
            if Obs_F >= Fence_Val then
               return True;
            end if;
         end;
         exit when Now_Ms >= Deadline;
      end loop;
      Recover_SDMA0_Hang ("copy_subwin");
      return False;
   end SDMA_Copy_Subwin_GART_To_VRAM;

   --  Batched single-kick multi-row SDMA 5.2.6 linear DMA blit of a 2D dirty
   --  rectangle (X, Y, Width, Height) from coherent DDR5 GART to BAR0 VRAM.
   --  Uses only the verified 7-dword SDMA_OP_COPY LINEAR packet, queued in a
   --  single doorbell ring with one 64-bit fence (zero per-row wait overhead).
   function SDMA_Copy_Rect_Rows_GART_To_VRAM
     (Src_Base_MC  : Unsigned_64;
      Dst_VRAM_Off : Unsigned_64;
      Pitch_Bytes  : Positive;
      X, Y         : Natural;
      Width        : Positive;
      Height       : Positive) return Boolean
   is
      Row_Bytes  : constant Positive := Width * 4;
      Fence_MC   : constant Unsigned_64 :=
        FQ.VRAM_MC_Address (FB_MC_Base, FQ.WB_VRAM_Offset + WB_Off_SDMA_Fence);
      Fence_Pkt  : PM4.SDMA_Fence_Packet;
      Trap_Pkt   : constant PM4.SDMA_Trap_Packet := PM4.Build_SDMA_Trap;
      Need_DW    : Positive;
      Start_W    : Unsigned_64;
      Cur_W      : Unsigned_64;
      Doorbell_W : Unsigned_64;
      Fence_Val  : Unsigned_64 := 0;
      Deadline   : Unsigned_64;
      X_Off      : constant Unsigned_64 := Unsigned_64 (X) * 4;
      Pitch_64   : constant Unsigned_64 := Unsigned_64 (Pitch_Bytes);
   begin
      if not SDMA_Online or else not VRAM_Mapped or else not Doorbell_Mapped
        or else Height > 1_024 or else Row_Bytes > 16#0040_0000#
        or else X_Off + Unsigned_64 (Row_Bytes) > Pitch_64
      then
         return False;
      end if;

      declare
         Last_Row_End : constant Unsigned_64 :=
           Dst_VRAM_Off + Unsigned_64 (Y + Height - 1) * Pitch_64 + X_Off + Unsigned_64 (Row_Bytes);
      begin
         if Last_Row_End > Boot.VRAM_Aperture_Bytes then
            return False;
         end if;
      end;

      Need_DW := Height * 7 + Fence_Pkt'Length + Trap_Pkt'Length;
      if not PM4.Has_Space (SDMA_Ring, Need_DW) then
         return False;
      end if;

      PM4.Reserve_Submit (SDMA_Ring, Need_DW, Now_Us, Start_W, Doorbell_W, Fence_Val);
      Cur_W := Start_W;
      for Row in 0 .. Height - 1 loop
         declare
            Off    : constant Unsigned_64 := Unsigned_64 (Y + Row) * Pitch_64 + X_Off;
            Dst_MC : constant Unsigned_64 := FQ.VRAM_MC_Address (FB_MC_Base, Dst_VRAM_Off + Off);
            Copy_P : constant PM4.SDMA_Copy_Packet :=
              PM4.Build_SDMA_Copy (Src_Base_MC + Off, Dst_MC, Row_Bytes);
         begin
            Write_Ring_Dwords (FQ.SDMA_Ring_VRAM_Offset, Cur_W, Copy_P);
            Cur_W := Cur_W + Copy_P'Length;
         end;
      end loop;
      Fence_Pkt := PM4.Build_SDMA_Fence_64 (Fence_MC, Fence_Val);
      Write_Ring_Dwords (FQ.SDMA_Ring_VRAM_Offset, Cur_W, Fence_Pkt);
      Write_Ring_Dwords (FQ.SDMA_Ring_VRAM_Offset, Cur_W + Fence_Pkt'Length, Trap_Pkt);
      Kick_SDMA_Ring (Doorbell_W);

      Deadline := Now_Ms + 25;
      loop
         Invalidate_HDP_Read;
         declare
            Obs_F : constant Unsigned_64 :=
              MMIO.Read_VRAM_U64 (FQ.WB_VRAM_Offset + WB_Off_SDMA_Fence);
            Obs_R : constant Unsigned_64 :=
              Shift_Right (MMIO.Read_VRAM_U64 (FQ.WB_VRAM_Offset + WB_Off_SDMA_RPTR), 2);
         begin
            PM4.Observe_Progress (SDMA_Ring, Obs_F, Obs_R, Now_Us);
            if Obs_F >= Fence_Val then
               return True;
            end if;
         end;
         exit when Now_Ms >= Deadline;
      end loop;
      Recover_SDMA0_Hang ("copy_rect_rows");
      return False;
   end SDMA_Copy_Rect_Rows_GART_To_VRAM;

   procedure Bringup_SDMA0_Engine (Preserved_Fence : Unsigned_64) is
      SDMA_Ring_MC : constant Unsigned_64 := FQ.VRAM_MC_Address (FB_MC_Base, FQ.SDMA_Ring_VRAM_Offset);
      WB_MC        : constant Unsigned_64 := FQ.VRAM_MC_Address (FB_MC_Base, FQ.WB_VRAM_Offset);
      Start_W      : Unsigned_64;
      Doorbell_W   : Unsigned_64;
      Fence_Val    : Unsigned_64;
      Deadline     : Unsigned_64;
      Tmp          : Unsigned_32;
   begin
      SDMA_Online := False;
      MMIO.Write_Reg (SDMA0_Base_0, PM4.GC_Reg_SDMA0_RB_CNTL,
                      PM4.Encode_SDMA_RB_CNTL (Log2_Dwords => 12, Enable => False));

      --  Soft-reset SDMA0 (sdma_v5_2_soft_reset) then program SDMA 5.2.6 Ring 0.
      Tmp := MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_GRBM_SOFT_RESET);
      MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_GRBM_SOFT_RESET, Tmp or PM4.GRBM_Soft_Reset_SDMA0_Bit);
      Tmp := MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_GRBM_SOFT_RESET);
      Deadline := Now_Us + 60;
      while Now_Us < Deadline loop
         null;
      end loop;
      MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_GRBM_SOFT_RESET, Tmp and not PM4.GRBM_Soft_Reset_SDMA0_Bit);
      Tmp := MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_GRBM_SOFT_RESET);
      Deadline := Now_Us + 60;
      while Now_Us < Deadline loop
         null;
      end loop;

      --  Clear any prior L2 fault status before SDMA0 self-test.
      Tmp := MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_GCVM_L2_FAULT_CNTL);
      MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_GCVM_L2_FAULT_CNTL, Tmp or PM4.GCVM_L2_Fault_Clear_Bit);

      MMIO.Fill_32 (Boot.VRAM_Virtual + FQ.SDMA_Ring_VRAM_Offset, FQ.SDMA_Ring_Bytes, 0);
      MMIO.Write_VRAM_U64 (FQ.WB_VRAM_Offset + WB_Off_SDMA_WPTR, 0);
      MMIO.Write_VRAM_U64 (FQ.WB_VRAM_Offset + WB_Off_SDMA_RPTR, 0);
      MMIO.Write_VRAM_U64 (FQ.WB_VRAM_Offset + WB_Off_SDMA_Fence, Preserved_Fence);
      MMIO.Write_VRAM_U32 (FQ.Scratch_VRAM_Offset, 0);
      Flush_HDP_Write;

      if Preserved_Fence = 0 then
         PM4.Init_Ring (SDMA_Ring, PM4.Engine_SDMA0);
      else
         PM4.Reset_Ring_After_Hang (SDMA_Ring, Preserved_Fence);
      end if;

      MMIO.Write_Reg (SDMA0_Base_0, PM4.GC_Reg_SDMA0_SEM_WAIT_TIMER, 0);
      MMIO.Write_Reg (SDMA0_Base_0, PM4.GC_Reg_SDMA0_RB_CNTL,
                      PM4.Encode_SDMA_RB_CNTL (Log2_Dwords => 12, Enable => False));
      MMIO.Write_Reg (SDMA0_Base_0, PM4.GC_Reg_SDMA0_RB_RPTR, 0);
      MMIO.Write_Reg (SDMA0_Base_0, PM4.GC_Reg_SDMA0_RB_RPTR_HI, 0);
      MMIO.Write_Reg (SDMA0_Base_0, PM4.GC_Reg_SDMA0_RB_WPTR, 0);
      MMIO.Write_Reg (SDMA0_Base_0, PM4.GC_Reg_SDMA0_RB_WPTR_HI, 0);
      MMIO.Write_Reg (SDMA0_Base_0, PM4.GC_Reg_SDMA0_WPTR_POLL_LO,
                      Unsigned_32 ((WB_MC + WB_Off_SDMA_WPTR) and 16#FFFF_FFFF#));
      MMIO.Write_Reg (SDMA0_Base_0, PM4.GC_Reg_SDMA0_WPTR_POLL_HI,
                      Unsigned_32 (Shift_Right (WB_MC + WB_Off_SDMA_WPTR, 32) and 16#FFFF_FFFF#));
      Tmp := MMIO.Read_Reg (SDMA0_Base_0, PM4.GC_Reg_SDMA0_WPTR_POLL_CNTL);
      MMIO.Write_Reg (SDMA0_Base_0, PM4.GC_Reg_SDMA0_WPTR_POLL_CNTL, Tmp or 4);
      MMIO.Write_Reg (SDMA0_Base_0, PM4.GC_Reg_SDMA0_RPTR_ADDR_HI,
                      Unsigned_32 (Shift_Right (WB_MC + WB_Off_SDMA_RPTR, 32) and 16#FFFF_FFFF#));
      MMIO.Write_Reg (SDMA0_Base_0, PM4.GC_Reg_SDMA0_RPTR_ADDR_LO,
                      Unsigned_32 ((WB_MC + WB_Off_SDMA_RPTR) and 16#FFFF_FFFC#));
      MMIO.Write_Reg (SDMA0_Base_0, PM4.GC_Reg_SDMA0_RB_BASE,
                      Unsigned_32 (Shift_Right (SDMA_Ring_MC, 8) and 16#FFFF_FFFF#));
      MMIO.Write_Reg (SDMA0_Base_0, PM4.GC_Reg_SDMA0_RB_BASE_HI,
                      Unsigned_32 (Shift_Right (SDMA_Ring_MC, 40) and 16#FFFF_FFFF#));
      MMIO.Write_Reg (SDMA0_Base_0, PM4.GC_Reg_SDMA0_MINOR_PTR_UPDATE, 1);
      MMIO.Write_Reg (SDMA0_Base_0, PM4.GC_Reg_SDMA0_RB_WPTR, 0);
      MMIO.Write_Reg (SDMA0_Base_0, PM4.GC_Reg_SDMA0_RB_WPTR_HI, 0);
      MMIO.Write_Reg (SDMA0_Base_0, PM4.GC_Reg_SDMA0_DOORBELL,
                      PM4.Encode_SDMA_Doorbell_Cntl (True));
      MMIO.Write_Reg (SDMA0_Base_0, PM4.GC_Reg_SDMA0_DOORBELL_OFFSET,
                      PM4.Encode_SDMA_Doorbell_Offset (PM4.Doorbell_Qword_Index (PM4.Engine_SDMA0)));
      MMIO.Write_Reg (SDMA0_Base_0, PM4.GC_Reg_SDMA0_MINOR_PTR_UPDATE, 0);
      Tmp := MMIO.Read_Reg (SDMA0_Base_0, PM4.GC_Reg_SDMA0_CNTL);
      Tmp := (Tmp and not Unsigned_32'(16#0004_0000#)) or 16#0000_0023#;
      MMIO.Write_Reg (SDMA0_Base_0, PM4.GC_Reg_SDMA0_CNTL, Tmp);
      Tmp := MMIO.Read_Reg (SDMA0_Base_0, PM4.GC_Reg_SDMA0_UTCL1_CNTL);
      Tmp := (Tmp and not Unsigned_32'(16#0000_0E3E#)) or 16#0000_0612#;
      MMIO.Write_Reg (SDMA0_Base_0, PM4.GC_Reg_SDMA0_UTCL1_CNTL, Tmp);
      Tmp := MMIO.Read_Reg (SDMA0_Base_0, PM4.GC_Reg_SDMA0_UTCL1_PAGE);
      Tmp := (Tmp and 16#00FF_0FFF#) or 16#0100_0000#;
      MMIO.Write_Reg (SDMA0_Base_0, PM4.GC_Reg_SDMA0_UTCL1_PAGE, Tmp);
      Tmp := MMIO.Read_Reg (SDMA0_Base_0, PM4.GC_Reg_SDMA0_F32_CNTL);
      MMIO.Write_Reg (SDMA0_Base_0, PM4.GC_Reg_SDMA0_F32_CNTL, Tmp and not Unsigned_32'(1));
      MMIO.Write_Reg (SDMA0_Base_0, PM4.GC_Reg_SDMA0_RB_CNTL,
                      PM4.Encode_SDMA_RB_CNTL (Log2_Dwords => 12, Enable => True));
      Tmp := MMIO.Read_Reg (SDMA0_Base_0, PM4.GC_Reg_SDMA0_IB_CNTL);
      MMIO.Write_Reg (SDMA0_Base_0, PM4.GC_Reg_SDMA0_IB_CNTL, Tmp or 1);

      declare
         Dst_MC    : constant Unsigned_64 := FQ.VRAM_MC_Address (FB_MC_Base, FQ.Scratch_VRAM_Offset);
         Fence_MC  : constant Unsigned_64 := WB_MC + WB_Off_SDMA_Fence;
         Fill_Pkt  : constant PM4.SDMA_Fill_Packet :=
           PM4.Build_SDMA_Const_Fill (Dst_MC, 16#CAFE_BABE#, 4_096);
         Fence_Pkt : PM4.SDMA_Fence_Packet;
         Trap_Pkt  : constant PM4.SDMA_Trap_Packet := PM4.Build_SDMA_Trap;
         Need_DW   : constant Positive := Fill_Pkt'Length + Fence_Pkt'Length + Trap_Pkt'Length;
      begin
         PM4.Reserve_Submit (SDMA_Ring, Need_DW, Now_Us, Start_W, Doorbell_W, Fence_Val);
         Fence_Pkt := PM4.Build_SDMA_Fence_64 (Fence_MC, Fence_Val);
         Write_Ring_Dwords (FQ.SDMA_Ring_VRAM_Offset, Start_W, Fill_Pkt);
         Write_Ring_Dwords (FQ.SDMA_Ring_VRAM_Offset, Start_W + Fill_Pkt'Length, Fence_Pkt);
         Write_Ring_Dwords
           (FQ.SDMA_Ring_VRAM_Offset, Start_W + Fill_Pkt'Length + Fence_Pkt'Length, Trap_Pkt);
         Kick_SDMA_Ring (Doorbell_W);
         Deadline := Now_Ms + 50;
         loop
            Invalidate_HDP_Read;
            if MMIO.Read_VRAM_U64 (FQ.WB_VRAM_Offset + WB_Off_SDMA_Fence) >= Fence_Val
              and then MMIO.Read_VRAM_U32 (FQ.Scratch_VRAM_Offset) = 16#CAFE_BABE#
            then
               SDMA_Online := True;
               PM4.Observe_Progress (SDMA_Ring, Fence_Val, Doorbell_W, Now_Us);
               exit;
            end if;
            exit when Now_Ms >= Deadline;
         end loop;
      end;
   end Bringup_SDMA0_Engine;

   procedure Recover_SDMA0_Hang (Reason : String) is
      Action          : PM4.Recovery_Action := PM4.Recovery_None;
      Preserved_Fence : constant Unsigned_64 :=
        Unsigned_64'Max (SDMA_Ring.Submitted_Fence, SDMA_Ring.Completed_Fence);
   begin
      SDMA_Online := False;
      PM4.Note_Engine_Hang (SDMA_Recovery, Now_Ms, Action);
      if Action = PM4.Recovery_Soft_Reset_Engine and then VRAM_Mapped and then Doorbell_Mapped then
         Log ("radeon-gpu: SDMA0 hang (" & Reason & ") - attempting bounded soft-reset #" &
              Img64 (SDMA_Recovery.Total_Resets), CuBit.Log_Records.Warning);
         Bringup_SDMA0_Engine (Preserved_Fence);
         PM4.Record_Reset_Outcome (SDMA_Recovery, SDMA_Online);
         if SDMA_Online then
            Log ("radeon-gpu: SDMA0 soft-reset recovery SUCCEEDED (fence=" &
                 Img64 (SDMA_Ring.Completed_Fence) & ")");
         else
            Scanout_SDMA_Copy := False;
            Log ("radeon-gpu: SDMA0 soft-reset FAILED; degrading scanout blit to CPU/WC",
                 CuBit.Log_Records.Warning);
         end if;
      else
         Scanout_SDMA_Copy := False;
         Log ("radeon-gpu: SDMA0 reset budget exhausted (" & Reason &
              "); degrading scanout blit to CPU/WC", CuBit.Log_Records.Warning);
      end if;
   end Recover_SDMA0_Hang;

   procedure Bringup_GFX_Engine
     (Preserved_Fence : Unsigned_64;
      Soft_Reset      : Boolean := False)
   is
      GFX_Ring_MC  : constant Unsigned_64 := FQ.VRAM_MC_Address (FB_MC_Base, FQ.GFX_Ring_VRAM_Offset);
      WB_MC        : constant Unsigned_64 := FQ.VRAM_MC_Address (FB_MC_Base, FQ.WB_VRAM_Offset);
      Start_W      : Unsigned_64;
      Doorbell_W   : Unsigned_64;
      Fence_Val    : Unsigned_64;
      Deadline     : Unsigned_64;
      Tmp          : Unsigned_32;
      CP_ME_Bef    : Unsigned_32;
      CP_ME_Aft    : Unsigned_32;
      CP_ME_Pre    : Unsigned_32;
      Pre_Stat     : Unsigned_32;
      Pre_PFP      : Unsigned_32;
      Pre_Fault    : Unsigned_32;
      Pre_FAddr    : Unsigned_64;
      Scratch_R0   : Unsigned_32;
      KIQ_Fence    : Unsigned_32 := 0;
      KIQ_RPTR     : Unsigned_32 := 0;
      MQD_Off      : constant Unsigned_64 := FQ.Scratch_VRAM_Offset + 32_768;
      MQD_MC       : constant Unsigned_64 := FQ.VRAM_MC_Address (FB_MC_Base, MQD_Off);
      KIQ_MQD_Off  : constant Unsigned_64 := FQ.Scratch_VRAM_Offset + 36_864;
      KIQ_MQD_MC   : constant Unsigned_64 := FQ.VRAM_MC_Address (FB_MC_Base, KIQ_MQD_Off);
      KIQ_EOP_Off  : constant Unsigned_64 := FQ.Scratch_VRAM_Offset + 40_960;
      KIQ_EOP_MC   : constant Unsigned_64 := FQ.VRAM_MC_Address (FB_MC_Base, KIQ_EOP_Off);
      KIQ_Ring_Off : constant Unsigned_64 := FQ.Scratch_VRAM_Offset + 49_152;
      KIQ_Ring_MC  : constant Unsigned_64 := FQ.VRAM_MC_Address (FB_MC_Base, KIQ_Ring_Off);
      MQD_Ctrl     : Unsigned_32;
      HQD_Quant    : Unsigned_32;
      HQD_Cntl     : Unsigned_32;
      DB_Cntl      : Unsigned_32;
      RB_Base_Lo   : constant Unsigned_32 :=
        Unsigned_32 (Shift_Right (GFX_Ring_MC, 8) and 16#FFFF_FFFF#);
      RB_Base_Hi   : constant Unsigned_32 :=
        Unsigned_32 (Shift_Right (GFX_Ring_MC, 40) and 16#FFFF_FFFF#);
      RPTR_Lo      : constant Unsigned_32 :=
        Unsigned_32 ((WB_MC + WB_Off_GFX_RPTR) and 16#FFFF_FFFC#);
      RPTR_Hi      : constant Unsigned_32 :=
        Unsigned_32 (Shift_Right (WB_MC + WB_Off_GFX_RPTR, 32) and 16#FFFF#);
      WPTR_Lo      : constant Unsigned_32 :=
        Unsigned_32 ((WB_MC + WB_Off_GFX_WPTR) and 16#FFFF_FFFC#);
      WPTR_Hi      : constant Unsigned_32 :=
        Unsigned_32 (Shift_Right (WB_MC + WB_Off_GFX_WPTR, 32) and 16#FFFF#);
   begin
      GFX_Online := False;

      --  On hang recovery, halt CP/MEC and pulse GRBM_SOFT_RESET (CP|GFX|CPF|CPC|CPG)
      --  before reprogramming KIQ + Async GFX HQD/MQD and preserving monotonic fences.
      if Soft_Reset then
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_MEC_CNTL, 16#5000_0000#);
         Tmp := MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_CP_ME_CNTL);
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_ME_CNTL, Tmp or 16#1500_0000#);
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_GRBM_GFX_CNTL, 0);
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_GFX_HQD_ACTIVE, 0);
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_GFX_HQD_MAPPED, 0);
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_GRBM_GFX_CNTL, 16#0000_0004#);
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_HQD_ACTIVE, 0);
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_GRBM_GFX_CNTL, 0);

         Tmp := MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_GRBM_SOFT_RESET);
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_GRBM_SOFT_RESET, Tmp or PM4.GRBM_Soft_Reset_GFX_Mask);
         Tmp := MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_GRBM_SOFT_RESET);
         Deadline := Now_Us + 500;
         while Now_Us < Deadline loop
            null;
         end loop;
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_GRBM_SOFT_RESET, Tmp and not PM4.GRBM_Soft_Reset_GFX_Mask);
         Tmp := MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_GRBM_SOFT_RESET);
         Deadline := Now_Us + 500;
         while Now_Us < Deadline loop
            null;
         end loop;
      end if;

      MMIO.Fill_32 (Boot.VRAM_Virtual + FQ.GFX_Ring_VRAM_Offset, FQ.GFX_Ring_Bytes, 0);
      MMIO.Write_VRAM_U64 (FQ.WB_VRAM_Offset + WB_Off_GFX_WPTR, 0);
      MMIO.Write_VRAM_U64 (FQ.WB_VRAM_Offset + WB_Off_GFX_RPTR, 0);
      MMIO.Write_VRAM_U64 (FQ.WB_VRAM_Offset + WB_Off_GFX_Fence, Preserved_Fence);
      MMIO.Write_VRAM_U64 (FQ.WB_VRAM_Offset + WB_Off_GFX_Test, 0);
      MMIO.Write_VRAM_U64 (FQ.WB_VRAM_Offset + WB_Off_KIQ_WPTR, 0);
      MMIO.Write_VRAM_U64 (FQ.WB_VRAM_Offset + WB_Off_KIQ_RPTR, 0);
      MMIO.Write_VRAM_U32 (FQ.WB_VRAM_Offset + WB_Off_KIQ_Fence, 0);
      Flush_HDP_Write;

      if Preserved_Fence = 0 then
         PM4.Init_Ring (GFX_Ring, PM4.Engine_GFX);
      else
         PM4.Reset_Ring_After_Hang (GFX_Ring, Preserved_Fence);
      end if;

      --  Full golden_settings_gc_10_3_6 table (upstream Linux gfx_v10_0.c).
      declare
            procedure Apply_Golden
              (Seg_Base : Unsigned_32;
               Reg_Off  : Unsigned_32;
               Mask     : Unsigned_32;
               Val      : Unsigned_32)
            is
               Cur : constant Unsigned_32 := MMIO.Read_Reg (Seg_Base, Reg_Off);
            begin
               MMIO.Write_Reg (Seg_Base, Reg_Off, (Cur and not Mask) or (Val and Mask));
            end Apply_Golden;
         begin
            Apply_Golden (GC_Base_1, PM4.GC_Reg_CGTT_SPI_CS_CLK_CTRL, 16#FF7F_0FFF#, 16#7800_0100#);
            Apply_Golden (GC_Base_1, PM4.GC_Reg_CH_PIPE_STEER,        16#0000_00FF#, 16#0000_0044#);
            Apply_Golden (GC_Base_0, PM4.GC_Reg_CPF_GCR_CNTL,         16#0007_FFFF#, 16#0000_C200#);
            Apply_Golden (GC_Base_0, PM4.GC_Reg_DB_DEBUG3,            16#FFFF_FFFF#, 16#0000_0280#);
            Apply_Golden (GC_Base_0, PM4.GC_Reg_DB_DEBUG4,            16#FFFF_FFFF#, 16#0080_0000#);
            Apply_Golden (GC_Base_0, PM4.GC_Reg_GB_ADDR_CONFIG,       16#0C18_07FF#, 16#0000_0042#);
            Apply_Golden (GC_Base_0, PM4.GC_Reg_GCR_GENERAL_CNTL,     16#1FF1_FFFF#, 16#0000_0500#);
            Apply_Golden (GC_Base_1, PM4.GC_Reg_GL1_PIPE_STEER,       16#0000_00FF#, 16#0000_0044#);
            Apply_Golden (GC_Base_1, PM4.GC_Reg_GL2_PIPE_STEER_0,     16#7777_7777#, 16#3210_3210#);
            Apply_Golden (GC_Base_1, PM4.GC_Reg_GL2_PIPE_STEER_1,     16#7777_7777#, 16#3210_3210#);
            Apply_Golden (GC_Base_1, PM4.GC_Reg_GL2A_ADDR_MATCH_MASK, 16#FFFF_FFFF#, 16#FFFF_FFF3#);
            Apply_Golden (GC_Base_1, PM4.GC_Reg_GL2C_ADDR_MATCH_MASK, 16#FFFF_FFFF#, 16#FFFF_FFF3#);
            Apply_Golden (GC_Base_1, PM4.GC_Reg_GL2C_CM_CTRL1,        16#FF8F_FF0F#, 16#580F_1008#);
            Apply_Golden (GC_Base_0, PM4.GC_Reg_LDS_CONFIG,           16#0000_01FF#, 16#0000_0020#);
            Apply_Golden (GC_Base_0, PM4.GC_Reg_PA_CL_ENHANCE,        16#F17F_FFFF#, 16#0120_0007#);
            Apply_Golden (GC_Base_0, PM4.GC_Reg_PA_SC_BINNER_TIMEOUT, 16#FFFF_FFFF#, 16#0000_0800#);
            Apply_Golden (GC_Base_0, PM4.GC_Reg_PA_SC_ENHANCE_2,      16#FFFF_FFBF#, 16#0000_0820#);
            Apply_Golden (GC_Base_0, PM4.GC_Reg_SQG_CONFIG,           16#0000_17FF#, 16#0000_1000#);
            Apply_Golden (GC_Base_0, PM4.GC_Reg_SX_DEBUG_1,           16#FFFF_FF7F#, 16#0001_0020#);
            Apply_Golden (GC_Base_0, PM4.GC_Reg_UTCL1_CTRL,           16#FFFF_FFFF#, 16#0010_0000#);
         end;

         Tmp := MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_GRBM_CNTL);
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_GRBM_CNTL, (Tmp and not Unsigned_32'(16#FF#)) or 16#FF#);

         --  DB_RING_CONTROL.COUNTER_CONTROL = 1 (single GFX pipe; gfx_v10_0_constants_init).
         Tmp := MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_DB_RING_CONTROL);
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_DB_RING_CONTROL, (Tmp and not Unsigned_32'(3)) or 1);

         --  Program SH_MEM_CONFIG/BASES across VMID 0..15 (GRBM_GFX_CNTL.VMID = bits [7:4]).
         --  CRITICAL: SH_MEM_BASES=0 puts flat LDS/Scratch at VA 0x0 (colliding with 32-bit
         --  shader/upload VAs at 0x100000!); match Linux gfx_v10_0_constants_init exactly.
         for V in Unsigned_32 range 0 .. 15 loop
            MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_GRBM_GFX_CNTL, Shift_Left (V, 4));
            MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_SH_MEM_CONFIG, PM4.Default_SH_MEM_Config);
            if V /= 0 then
               MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_SH_MEM_BASES, PM4.Default_SH_MEM_Bases);
            else
               MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_SH_MEM_BASES, 0);
            end if;
         end loop;
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_GRBM_GFX_CNTL, 0);

         --  Disable legacy CP_RB0/RB1 and cleanly deactivate any live warm-handoff
         --  GFX/KIQ HQDs while ME/PFP/CE and MEC1 are halted before reprogramming.
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_MEC_CNTL, 16#5000_0000#);
         Tmp := MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_CP_ME_CNTL);
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_ME_CNTL, Tmp or 16#1500_0000#);
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_GRBM_GFX_CNTL, 0);
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_GFX_HQD_ACTIVE, 0);
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_GFX_HQD_MAPPED, 0);
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_GFX_HQD_RPTR, 0);
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_GFX_HQD_WPTR, 0);
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_GFX_HQD_WPTR_HI, 0);
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_RB_DOORBELL_CNTL, 0);
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_RB_ACTIVE, 0);
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_RB1_ACTIVE, 0);
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_RB_WPTR_DELAY, 0);
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_RB_WPTR_POLL_CNTL, 16#0090_0100#);
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_RB_VMID, 0);

         --  5a. Bring up MEC1 KIQ on ME=1, PIPE=0, QUEUE=0 (gfx_v10_0_kiq_init_queue/register).
         MMIO.Fill_32 (Boot.VRAM_Virtual + KIQ_MQD_Off, 4_096, 0);
         MMIO.Fill_32 (Boot.VRAM_Virtual + KIQ_EOP_Off, 4_096, 0);
         MMIO.Fill_32 (Boot.VRAM_Virtual + KIQ_Ring_Off, 4_096, 0);
         Flush_HDP_Write;

         Tmp := MMIO.Read_Reg (GC_Base_1, PM4.GC_Reg_RLC_CP_SCHEDULERS);
         MMIO.Write_Reg (GC_Base_1, PM4.GC_Reg_RLC_CP_SCHEDULERS,
                         (Tmp and 16#FFFF_FF00#) or 16#0000_00A0#); -- enable | me=1<<5 | pipe=0 | q=0

         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_GRBM_GFX_CNTL, 16#0000_0004#); -- MEID=1 (MEC1), PIPE=0, Q=0
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_HQD_ACTIVE, 0);
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_HQD_PQ_RPTR, 0);
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_HQD_PQ_WPTR_LO, 0);
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_HQD_PQ_WPTR_HI, 0);
         Tmp := MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_CP_PQ_WPTR_POLL_CNTL);
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_PQ_WPTR_POLL_CNTL, Tmp and not Unsigned_32'(1));
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_HQD_PQ_DOORBELL, 0);
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_HQD_EOP_BASE,
                         Unsigned_32 (Shift_Right (KIQ_EOP_MC, 8) and 16#FFFF_FFFF#));
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_HQD_EOP_BASE_HI,
                         Unsigned_32 (Shift_Right (KIQ_EOP_MC, 40) and 16#FFFF_FFFF#));
         Tmp := MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_CP_HQD_EOP_CONTROL);
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_HQD_EOP_CONTROL,
                         (Tmp and not Unsigned_32'(16#3F#)) or 8); -- log2(2048/4)-1 = 8
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_MQD_BASE_LO,
                         Unsigned_32 (KIQ_MQD_MC and 16#FFFF_FFFC#));
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_MQD_BASE_HI,
                         Unsigned_32 (Shift_Right (KIQ_MQD_MC, 32) and 16#FFFF_FFFF#));
         Tmp := MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_CP_MQD_CONTROL);
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_MQD_CONTROL, Tmp and not Unsigned_32'(16#0F#));
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_HQD_PQ_BASE,
                         Unsigned_32 (Shift_Right (KIQ_Ring_MC, 8) and 16#FFFF_FFFF#));
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_HQD_PQ_BASE_HI,
                         Unsigned_32 (Shift_Right (KIQ_Ring_MC, 40) and 16#FFFF_FFFF#));
         --  4 KiB = 1024 dwords -> QUEUE_SIZE=9, RPTR_BLOCK_SIZE=9, UNORD|PRIV|KMD.
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_HQD_PQ_CONTROL, 16#D000_0909#);
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_HQD_PQ_RPTR_LO,
                         Unsigned_32 ((WB_MC + WB_Off_KIQ_RPTR) and 16#FFFF_FFFC#));
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_HQD_PQ_RPTR_HI,
                         Unsigned_32 (Shift_Right (WB_MC + WB_Off_KIQ_RPTR, 32) and 16#FFFF#));
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_HQD_PQ_WPTR_POLL_LO,
                         Unsigned_32 ((WB_MC + WB_Off_KIQ_WPTR) and 16#FFFF_FFFC#));
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_HQD_PQ_WPTR_POLL_HI,
                         Unsigned_32 (Shift_Right (WB_MC + WB_Off_KIQ_WPTR, 32) and 16#FFFF#));
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_MEC_DOORBELL_LOWER, 0); -- KIQ qword 0
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_MEC_DOORBELL_UPPER, 16#0000_0454#); -- 0x8A*2<<2
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_HQD_PQ_DOORBELL, 16#4000_0000#); -- EN=1, OFF=0
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_HQD_PQ_WPTR_LO, 0);
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_HQD_PQ_WPTR_HI, 0);
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_HQD_VMID, 0);
         Tmp := MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_CP_HQD_PERSISTENT);
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_HQD_PERSISTENT,
                         (Tmp and not Unsigned_32'(16#0003_FF00#)) or 16#0000_5300#);
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_HQD_ACTIVE, 1);
         Tmp := MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_CP_PQ_STATUS);
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_PQ_STATUS, Tmp or 2); -- DOORBELL_ENABLE=1
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_GRBM_GFX_CNTL, 0);

         --  Unhalt MEC1 (gfx_v10_0_cp_compute_enable).
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_MEC_CNTL, 0);

         --  5b. Build v10_gfx_mqd in VRAM at MQD_Off + program GFX doorbell range.
         MMIO.Fill_32 (Boot.VRAM_Virtual + MQD_Off, 4_096, 0);
         MQD_Ctrl :=
           (MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_CP_GFX_MQD_CONTROL)
            and not Unsigned_32'(16#0300_010F#))
           or 16#0000_0100#; -- VMID=0, PRIV_STATE=1, CACHE_POLICY=0
         HQD_Quant := MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_CP_GFX_HQD_QUANTUM) or 1;
         HQD_Cntl :=
           (MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_CP_GFX_HQD_CNTL)
            and not Unsigned_32'(16#0800_3F3F#))
           or PM4.Encode_CP_RB0_CNTL (Log2_Qwords => 11, Enable => True);
         DB_Cntl :=
           (MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_CP_RB_DOORBELL_CNTL)
            and not Unsigned_32'(16#CFFF_FFFC#))
           or PM4.Encode_CP_Doorbell_Cntl (PM4.Doorbell_Qword_Index (PM4.Engine_GFX), True);

         MMIO.Write_VRAM_U32 (MQD_Off + 16#80# * 4, Unsigned_32 (MQD_MC and 16#FFFF_FFFC#));
         MMIO.Write_VRAM_U32 (MQD_Off + 16#81# * 4, Unsigned_32 (Shift_Right (MQD_MC, 32) and 16#FFFF_FFFF#));
         MMIO.Write_VRAM_U32 (MQD_Off + 16#82# * 4, 1); -- cp_gfx_hqd_active
         MMIO.Write_VRAM_U32 (MQD_Off + 16#83# * 4, 0); -- cp_gfx_hqd_vmid
         MMIO.Write_VRAM_U32 (MQD_Off + 16#86# * 4, 0); -- cp_gfx_hqd_queue_priority
         MMIO.Write_VRAM_U32 (MQD_Off + 16#87# * 4, HQD_Quant);
         MMIO.Write_VRAM_U32 (MQD_Off + 16#88# * 4, RB_Base_Lo);
         MMIO.Write_VRAM_U32 (MQD_Off + 16#89# * 4, RB_Base_Hi);
         MMIO.Write_VRAM_U32 (MQD_Off + 16#8A# * 4, 0); -- cp_gfx_hqd_rptr
         MMIO.Write_VRAM_U32 (MQD_Off + 16#8B# * 4, RPTR_Lo);
         MMIO.Write_VRAM_U32 (MQD_Off + 16#8C# * 4, RPTR_Hi);
         MMIO.Write_VRAM_U32 (MQD_Off + 16#8D# * 4, WPTR_Lo);
         MMIO.Write_VRAM_U32 (MQD_Off + 16#8E# * 4, WPTR_Hi);
         MMIO.Write_VRAM_U32 (MQD_Off + 16#8F# * 4, DB_Cntl);
         MMIO.Write_VRAM_U32 (MQD_Off + 16#91# * 4, HQD_Cntl);
         MMIO.Write_VRAM_U32 (MQD_Off + 16#A2# * 4, MQD_Ctrl);
         Flush_HDP_Write;

         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_RB_DOORBELL_LOWER,
                         Shift_Left (PM4.Doorbell_Qword_Index (PM4.Engine_GFX) * 2, 2));
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_RB_DOORBELL_UPPER, PM4.CP_RB_Doorbell_Upper_GC10_3);

         --  Clear L2 fault latch before KIQ MAP_QUEUES + CPG start.
         Tmp := MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_GCVM_L2_FAULT_CNTL);
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_GCVM_L2_FAULT_CNTL, Tmp or 1);

         --  5c. Submit PACKET3_MAP_QUEUES(eng_sel=4 [GFX]) + WRITE_DATA fence on KIQ!
         declare
            KIQ_Fence_MC : constant Unsigned_64 := WB_MC + WB_Off_KIQ_Fence;
            Map_Pkt      : constant PM4.DW_Array (0 .. 11) :=
              [0  => 16#C005_A200#, -- PACKET3(PACKET3_MAP_QUEUES, 5)
               1  => 16#3004_0000#, -- NUM_QUEUES(1) | ENGINE_SEL(4=GFX) | ME(1) | PIPE(0) | Q(0)
               2  => Shift_Left (PM4.Doorbell_Qword_Index (PM4.Engine_GFX) * 2, 2), -- 0x458
               3  => Unsigned_32 (MQD_MC and 16#FFFF_FFFF#),
               4  => Unsigned_32 (Shift_Right (MQD_MC, 32) and 16#FFFF_FFFF#),
               5  => WPTR_Lo,
               6  => WPTR_Hi,
               7  => 16#C003_3700#, -- PACKET3(PACKET3_WRITE_DATA, 3) (emit_fence_kiq)
               8  => 16#0610_0500#, -- DST_SEL=MEMORY | WR_CONFIRM | CACHE_POLICY=BYPASS
               9  => Unsigned_32 (KIQ_Fence_MC and 16#FFFF_FFFC#),
               10 => Unsigned_32 (Shift_Right (KIQ_Fence_MC, 32) and 16#FFFF_FFFF#),
               11 => 16#0000_0001#];
            NOP_W : constant Unsigned_32 := PM4.Build_PM4_NOP;
         begin
            for I in Map_Pkt'Range loop
               MMIO.Write_VRAM_U32 (KIQ_Ring_Off + Unsigned_64 (I) * 4, Map_Pkt (I));
            end loop;
            for Pad in Map_Pkt'Length .. 255 loop
               MMIO.Write_VRAM_U32 (KIQ_Ring_Off + Unsigned_64 (Pad) * 4, NOP_W);
            end loop;
            MMIO.Write_VRAM_U64 (FQ.WB_VRAM_Offset + WB_Off_KIQ_WPTR, 256);
            Flush_HDP_Write;
            MMIO.Write_Doorbell_64 (0, 256); -- AMDGPU_NAVI10_DOORBELL_KIQ = qword 0
            Deadline := Now_Ms + 50;
            loop
               Invalidate_HDP_Read;
               KIQ_Fence := MMIO.Read_VRAM_U32 (FQ.WB_VRAM_Offset + WB_Off_KIQ_Fence);
               exit when KIQ_Fence >= 1 or else Now_Ms >= Deadline;
            end loop;
            MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_GRBM_GFX_CNTL, 16#0000_0004#);
            KIQ_RPTR := MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_CP_HQD_PQ_RPTR);
            MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_GRBM_GFX_CNTL, 0);
         end;

         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_MAX_CONTEXT, 7);
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_DEVICE_ID, 1);
         MMIO.Write_Reg (GC_Base_1, PM4.GC_Reg_SCRATCH_REG0, 16#CAFE_DEAD#);

         --  5d. Unhalt ME / PFP / CE (gfx_v10_0_cp_gfx_enable) and snapshot state after 3 ms.
         CP_ME_Bef := MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_CP_ME_CNTL);
         MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_ME_CNTL, CP_ME_Bef and not Unsigned_32'(16#1500_0000#));
         CP_ME_Aft := MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_CP_ME_CNTL);
         Deadline := Now_Ms + 3;
         while Now_Ms < Deadline loop
            null;
         end loop;
         CP_ME_Pre := MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_CP_ME_CNTL);
         Pre_Stat  := MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_CP_STAT);
         Pre_PFP   := MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_CP_PFP_INSTR_PNTR);
         Pre_Fault := MMIO.Read_Reg (GC_Base_0, VM.GC_Reg_VM_L2_Fault_Status);
         Pre_FAddr :=
           Shift_Left (Unsigned_64 (MMIO.Read_Reg (GC_Base_0, VM.GC_Reg_VM_L2_Fault_Addr_Hi)), 44)
           or Shift_Left (Unsigned_64 (MMIO.Read_Reg (GC_Base_0, VM.GC_Reg_VM_L2_Fault_Addr_Lo)), 12);

         --  GC 10.3.6 boot self-test: full gfx_v10_0_cp_gfx_start Clear-State (949 DWs) +
         --  CE_PARTITION_BASE + SET_UCONFIG_REG(SCRATCH_REG0, 0xDEADBEEF) + WRITE_DATA +
         --  RELEASE_MEM fence, padded to 1024 dwords with PACKET3_NOP
         --  (gfx_v10_0_ring_funcs_gfx.align_mask = 0xFF).
         declare
            Test_MC   : constant Unsigned_64 := WB_MC + WB_Off_GFX_Test;
            Fence_MC  : constant Unsigned_64 := WB_MC + WB_Off_GFX_Fence;
            Magic     : constant Unsigned_64 := 16#5241_4445_4F4E_3344#;
            CSB_Pkt   : constant PM4.GFX10_CSB_Buffer :=
              PM4.Build_GFX10_Clear_State_Buffer (Tile_Steering_Override => 0);
            Tail_Pkt  : constant PM4.DW_Array (0 .. 6) :=
              [0 => 16#C002_1100#, -- PACKET3(SET_BASE, 2)
               1 => 16#0000_0003#, -- CE_PARTITION_BASE
               2 => 16#0000_8000#,
               3 => 16#0000_8000#,
               4 => 16#C001_7900#, -- PACKET3(SET_UCONFIG_REG, 1)
               5 => (GC_Base_1 + PM4.GC_Reg_SCRATCH_REG0) - 16#0000_C000#,
               6 => 16#DEAD_BEEF#];
            Wr_Pkt    : constant PM4.PM4_Write_Data_64 := PM4.Build_PM4_Write_Data_64 (Test_MC, Magic);
            Rel_Pkt   : PM4.PM4_Release_Mem_64;
            Used_DW   : constant Positive := CSB_Pkt'Length + Tail_Pkt'Length + Wr_Pkt'Length + Rel_Pkt'Length;
            Commit_DW : constant Positive := 1_024;
            NOP_Word  : constant Unsigned_32 := PM4.Build_PM4_NOP;
            Cur_W     : Unsigned_64;
         begin
            PM4.Reserve_Submit (GFX_Ring, Commit_DW, Now_Us, Start_W, Doorbell_W, Fence_Val);
            Rel_Pkt := PM4.Build_PM4_Release_Mem_64 (Fence_MC, Fence_Val, Trigger_IRQ => True);
            Cur_W := Start_W;
            Write_Ring_Dwords (FQ.GFX_Ring_VRAM_Offset, Cur_W, CSB_Pkt);
            Cur_W := Cur_W + CSB_Pkt'Length;
            Write_Ring_Dwords (FQ.GFX_Ring_VRAM_Offset, Cur_W, Tail_Pkt);
            Cur_W := Cur_W + Tail_Pkt'Length;
            Write_Ring_Dwords (FQ.GFX_Ring_VRAM_Offset, Cur_W, Wr_Pkt);
            Cur_W := Cur_W + Wr_Pkt'Length;
            Write_Ring_Dwords (FQ.GFX_Ring_VRAM_Offset, Cur_W, Rel_Pkt);
            for Pad in Used_DW .. Commit_DW - 1 loop
               MMIO.Write_VRAM_U32
                 (FQ.GFX_Ring_VRAM_Offset + Unsigned_64 (PM4.Ring_Slot (Start_W + Unsigned_64 (Pad))) * 4,
                  NOP_Word);
            end loop;
            Kick_GFX_Ring (Doorbell_W);
            Deadline := Now_Ms + 50;
            loop
               Invalidate_HDP_Read;
               if MMIO.Read_VRAM_U64 (FQ.WB_VRAM_Offset + WB_Off_GFX_Fence) >= Fence_Val
                 and then MMIO.Read_VRAM_U64 (FQ.WB_VRAM_Offset + WB_Off_GFX_Test) = Magic
               then
                  GFX_Online := True;
                  PM4.Observe_Progress (GFX_Ring, Fence_Val, Doorbell_W, Now_Us);
                  exit;
               end if;
               exit when Now_Ms >= Deadline;
            end loop;
         end;

         Scratch_R0 := MMIO.Read_Reg (GC_Base_1, PM4.GC_Reg_SCRATCH_REG0);
         if GFX_Online then
            declare
               Int_C : constant Unsigned_32 :=
                 MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_CP_INT_CNTL_RING0);
            begin
               MMIO.Write_Reg
                 (GC_Base_0, PM4.GC_Reg_CP_INT_CNTL_RING0,
                  Int_C or PM4.CP_INT_TIME_STAMP_Enable);
            end;
         end if;
         Log ("radeon-gpu: [stage 6] engines sdma0_online=" & Boolean'Image (SDMA_Online) &
              " gfx_online=" & Boolean'Image (GFX_Online) &
              " kiq=" & Img64 (Unsigned_64 (KIQ_Fence)) & "/" & Hex (Unsigned_64 (KIQ_RPTR), 4) &
              " sdma_fence=" & Img64 (MMIO.Read_VRAM_U64 (FQ.WB_VRAM_Offset + WB_Off_SDMA_Fence)) &
              " gfx_reg0=" & Hex (Unsigned_64 (Scratch_R0), 8) &
              " gfx_fence=" & Img64 (MMIO.Read_VRAM_U64 (FQ.WB_VRAM_Offset + WB_Off_GFX_Fence)) &
              " gfx_test=" & Hex (MMIO.Read_VRAM_U64 (FQ.WB_VRAM_Offset + WB_Off_GFX_Test)));
         Log ("radeon-gpu: [stage 6] diag cp_me=" & Hex (Unsigned_64 (CP_ME_Bef), 8) & "/" &
              Hex (Unsigned_64 (CP_ME_Aft), 8) & "/" &
              Hex (Unsigned_64 (CP_ME_Pre), 8) & "/" &
              Hex (Unsigned_64 (MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_CP_ME_CNTL)), 8) &
              " stat=" & Hex (Unsigned_64 (Pre_Stat), 8) & "/" &
              Hex (Unsigned_64 (MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_CP_STAT)), 8) &
              " pfp=" & Hex (Unsigned_64 (Pre_PFP), 4) & "/" &
              Hex (Unsigned_64 (MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_CP_PFP_INSTR_PNTR)), 4) &
              " me=" & Hex (Unsigned_64 (MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_CP_ME_INSTR_PNTR)), 4) &
              " cpc=" & Hex (Shift_Left (Unsigned_64 (MMIO.Read_Reg (GC_Base_1, PM4.GC_Reg_CP_CPC_IC_BASE_HI)), 32)
                             or Unsigned_64 (MMIO.Read_Reg (GC_Base_1, PM4.GC_Reg_CP_CPC_IC_BASE_LO)), 12));
         declare
            F_Stat : constant Unsigned_32 := MMIO.Read_Reg (GC_Base_0, VM.GC_Reg_VM_L2_Fault_Status);
            F_Lo   : constant Unsigned_32 := MMIO.Read_Reg (GC_Base_0, VM.GC_Reg_VM_L2_Fault_Addr_Lo);
            F_Hi   : constant Unsigned_32 := MMIO.Read_Reg (GC_Base_0, VM.GC_Reg_VM_L2_Fault_Addr_Hi);
            F_Addr : constant Unsigned_64 :=
              Shift_Left (Unsigned_64 (F_Hi), 44) or Shift_Left (Unsigned_64 (F_Lo), 12);
         begin
            Log ("radeon-gpu: [stage 6] diag2 hqd_act=" & Hex (Unsigned_64 (MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_CP_GFX_HQD_ACTIVE)), 1) &
                 " base=" & Hex (Unsigned_64 (MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_CP_GFX_HQD_BASE)), 8) &
                 " rptr=" & Hex (Unsigned_64 (MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_CP_GFX_HQD_RPTR)), 4) &
                 " wptr=" & Hex (Unsigned_64 (MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_CP_GFX_HQD_WPTR)), 4) &
                 " db=" & Hex (Unsigned_64 (MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_CP_RB_DOORBELL_CNTL)), 8) &
                 " hdr=" & Hex (Unsigned_64 (MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_CP_PFP_HEADER_DUMP)), 8) &
                 " flt=" & Hex (Unsigned_64 (Pre_Fault), 8) & "/" & Hex (Unsigned_64 (F_Stat), 8) &
                 " fva=" & Hex (Pre_FAddr) & "/" & Hex (F_Addr));
         end;
   end Bringup_GFX_Engine;

   procedure Init_SDMA0_And_GFX_Rings is
      DB_Aper : Unsigned_32;
      RLC_Val : Unsigned_32;
   begin
      SDMA_Online := False;
      GFX_Online  := False;
      PM4.Init_Ring (GFX_Ring, PM4.Engine_GFX);
      PM4.Init_Ring (SDMA_Ring, PM4.Engine_SDMA0);
      PM4.Init_Hang_Recovery (GFX_Recovery, PM4.Engine_GFX);
      PM4.Init_Hang_Recovery (SDMA_Recovery, PM4.Engine_SDMA0);

      if not VRAM_Mapped or else not Doorbell_Mapped or else FB_MC_Base = 0
        or else FB_MC_Base > Unsigned_64'Last - Boot.VRAM_Aperture_Bytes
      then
         return;
      end if;

      --  1. Enable NBIO 7.3.0 BAR2 Doorbell Aperture (nbio_v7_2_enable_doorbell_aperture).
      DB_Aper := MMIO.Read_Reg (NBIO_Base_2, PM4.NBIO_Reg_Doorbell_Aper_En);
      if (DB_Aper and 1) = 0 then
         MMIO.Write_Reg (NBIO_Base_2, PM4.NBIO_Reg_Doorbell_Aper_En, DB_Aper or 1);
         DB_Aper := MMIO.Read_Reg (NBIO_Base_2, PM4.NBIO_Reg_Doorbell_Aper_En);
      end if;

      --  2. Ensure RLC is running (RLC_CNTL lives in GC segment 1 = 0xA000).
      RLC_Val := MMIO.Read_Reg (GC_Base_1, PM4.GC_Reg_RLC_CNTL);
      if (RLC_Val and 1) = 0 then
         MMIO.Write_Reg (GC_Base_1, PM4.GC_Reg_RLC_CNTL, RLC_Val or 1);
         RLC_Val := MMIO.Read_Reg (GC_Base_1, PM4.GC_Reg_RLC_CNTL);
      end if;

      --  Zero writeback page & scratch buffer once before engine bring-up.
      MMIO.Fill_32 (Boot.VRAM_Virtual + FQ.WB_VRAM_Offset, FQ.WB_VRAM_Bytes, 0);
      MMIO.Fill_32 (Boot.VRAM_Virtual + FQ.Scratch_VRAM_Offset, 8_192, 0);
      Flush_HDP_Write;

      Bringup_SDMA0_Engine (Preserved_Fence => 0);
      Bringup_GFX_Engine (Preserved_Fence => 0, Soft_Reset => False);
   end Init_SDMA0_And_GFX_Rings;

   procedure Init_Stage_6_SMU_And_GFXHUB is
      Gfx_MHz : Unsigned_32 := 0;
   begin
      --  1. Bring SMU 13.0.5 online and disallow GFXOFF BEFORE GFXHUB/PSP
      --     so GC 10.3.6 stays powered during firmware autoload.
      SMU_Use_Bar5 := False;
      SMU_Online := Send_SMU_Msg (PSP.PPSMC_MSG_Get_SMU_Version, 0, SMU_Version);
      if not SMU_Online then
         declare
            SMN_Resp : constant Unsigned_32 := SMU_Last_Raw_Resp;
         begin
            SMU_Use_Bar5 := True;
            SMU_Online := Send_SMU_Msg (PSP.PPSMC_MSG_Get_SMU_Version, 0, SMU_Version);
            if not SMU_Online then
               SMU_Use_Bar5 := False;
               Log ("radeon-gpu: [stage 6] SMU 13.0.5 mailbox did not answer (smn=" &
                    Hex (Unsigned_64 (SMN_Resp), 8) & " bar5=" &
                    Hex (Unsigned_64 (SMU_Last_Raw_Resp), 8) & "; retaining firmware clocks)",
                    CuBit.Log_Records.Warning);
            end if;
         end;
      end if;
      if SMU_Online then
         declare
            Got_Clk   : constant Boolean := Send_SMU_Msg (PSP.PPSMC_MSG_Get_GfxClk_Freq, 0, Gfx_MHz);
            Dis_Val   : Unsigned_32 := 0;
            Dis4_OK   : constant Boolean := Send_SMU_Msg (PSP.PPSMC_MSG_Disable_GfxOff, 0, Dis_Val);
            Dis23_OK  : constant Boolean := Send_SMU_Msg (PSP.PPSMC_MSG_Disallow_GfxOff, 0, Dis_Val);
            pragma Unreferenced (Got_Clk);
         begin
            Log ("radeon-gpu: [stage 6] SMU 13.0.5 online via " &
                 (if SMU_Use_Bar5 then "BAR5" else "SMN(PCIE_INDEX2)") &
                 " ver=" & Hex (Unsigned_64 (SMU_Version), 8) &
                 " gfxclk=" & Img (Natural (Gfx_MHz)) & "MHz dis4=" &
                 Boolean'Image (Dis4_OK) & " dis23=" & Boolean'Image (Dis23_OK));
         end;
      end if;

      --  2. Enable GFXHUB 2.1 BEFORE PSP AUTOLOAD_RLC (Linux gmc -> psp -> gfx/sdma).
      Init_GFXHUB_2_1;
   end Init_Stage_6_SMU_And_GFXHUB;

   procedure Init_Stage_6_PSP_Step is
      Warm_RLC_Boot : constant Unsigned_32 :=
        MMIO.Read_Reg (GC_Base_1, PM4.GC_Reg_RLC_BOOTLOAD_STATUS);
   begin
      --  On warm live hot-swap of radeon-gpu.drv, PSP/RLC already autoloaded all
      --  GC/SDMA/DMCUB firmware into VRAM TMR; skip PSP reload and adopt live DAL DMCUB.
      if (Warm_RLC_Boot and 16#8000_0000#) /= 0 then
         PSP_FW_Ready := True;
         Log ("radeon-gpu: [stage 6] warm GPU handoff (PSP/RLC already autoloaded=" &
              Hex (Unsigned_64 (Warm_RLC_Boot), 8) & ")");
      else
         Init_PSP_Firmware;
      end if;
   end Init_Stage_6_PSP_Step;

   procedure Init_Stage_6_Engines_And_DMCUB is
      Act : PSP.Power_Action;
   begin
      Init_SDMA0_And_GFX_Rings;

      --  Boost GFXCLK after PSP autoload has booted RLC/GFX DPM.
      if SMU_Online then
         PSP.Note_Work_Boost (Power_State, Now_Ms, Act);
         Apply_SMU_Action (Act);
      end if;

      RS.Init (Render_Svc, Config.Device_ID, Config.Revision_ID,
               Ready => VRAM_Mapped and then GFX_Online);
      Log ("radeon-gpu: [stage 6] GMC 10.3.6 VMID pool (1..15) + render service ready=" &
           Boolean'Image (Render_Svc.Info.Ready) &
           " vmid_ok=" & Boolean'Image (VM.No_Duplicate_Sessions (VMID_Pool)) &
           " gc0=" & Hex (Unsigned_64 (GC_Base_0), 8) &
           " sdma0=" & Hex (Unsigned_64 (SDMA0_Base_0), 8) &
           " mmhub1=" & Hex (Unsigned_64 (MMHUB_Base_1), 8));
      --  Boot authenticated DAL dcn_3_1_5_dmcub.bin (CW3..CW6, REGION5,
      --  INBOX1/OUTBOX1/OUTBOX0, reset_release) per Linux dmub_dcn31.c / dmub_srv.c.
      --  On warm hot-swap where DAL DMCUB is already running on CW4 Inbox1, adopt its
      --  live ring pointers without halting or blanking the active display link.
      if VRAM_Mapped and then FB_MC_Base /= 0 then
         declare
            CW4_MC    : constant Unsigned_64 := FQ.VRAM_MC_Address (FB_MC_Base, FQ.DMCUB_CW4_Off);
            Live_Cntl : constant Unsigned_32 := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DMCUB_CNTL);
            Live_Scr0 : constant Unsigned_32 := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DMCUB_SCRATCH0);
            Live_St   : constant DMC.DMCUB_Boot_Status := DMC.Decode_Boot_Status (Live_Cntl, Live_Scr0);
            Live_Base : constant Unsigned_32 := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DMCUB_INBOX1_BASE_ADDR);
            Live_Size : constant Unsigned_32 := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DMCUB_INBOX1_SIZE);
            Live_Rptr : constant Unsigned_32 := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DMCUB_INBOX1_RPTR);
            Live_Wptr : constant Unsigned_32 := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DMCUB_INBOX1_WPTR);
         begin
            if not PSP_State.Loaded (PSP.FW_DMCUB)
              and then DMC.Inbox_Usable (Live_St)
              and then Live_Base = DMC.DMUB_CW4_Base
              and then Live_Size = DMC.DMUB_RB_Size
              and then Live_Rptr < Live_Size
              and then Live_Wptr < Live_Size
              and then Live_Rptr mod Unsigned_32 (DMC.DMUB_Cmd_Bytes) = 0
              and then Live_Wptr mod Unsigned_32 (DMC.DMUB_Cmd_Bytes) = 0
            then
               DMC.Init_Inbox1 (DMCUB_Inbox1, CW4_MC, DMC.DMUB_RB_Size, Live_Rptr, Live_Wptr);
               DMCUB_DAL_Ready := True;
               Log ("radeon-gpu: [stage 6] warm DAL DMCUB adopted rw=" &
                    Hex (Unsigned_64 (Live_Rptr), 4) & "/" & Hex (Unsigned_64 (Live_Wptr), 4));
            end if;
         end;
      end if;
      if not DMCUB_DAL_Ready and then PSP_State.Loaded (PSP.FW_DMCUB) and then VRAM_Mapped and then FB_MC_Base /= 0 then
         declare
            CW4_MC   : constant Unsigned_64 := FQ.VRAM_MC_Address (FB_MC_Base, FQ.DMCUB_CW4_Off);
            CW5_MC   : constant Unsigned_64 := FQ.VRAM_MC_Address (FB_MC_Base, FQ.DMCUB_CW5_Off);
            CW6_MC   : constant Unsigned_64 := FQ.VRAM_MC_Address (FB_MC_Base, FQ.DMCUB_CW6_Off);
            CW3_MC   : constant Unsigned_64 := FQ.VRAM_MC_Address (FB_MC_Base, FQ.DMCUB_CW3_Fallback);
            Deadline : Unsigned_64;
            Cntl_Val : Unsigned_32;
            Scr0_Val : Unsigned_32;
            St       : DMC.DMCUB_Boot_Status;
         begin
            MMIO.Fill_32 (Boot.VRAM_Virtual + FQ.DMCUB_VRAM_Offset, FQ.DMCUB_VRAM_Bytes, 0);
            Flush_HDP_Write;

            --  Clear ring pointers, scratch0/14, and GPINT before releasing reset.
            MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DMCUB_INBOX1_RPTR, 0);
            MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DMCUB_INBOX1_WPTR, 0);
            MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DMCUB_OUTBOX1_RPTR, 0);
            MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DMCUB_OUTBOX1_WPTR, 0);
            MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DMCUB_OUTBOX0_RPTR, 0);
            MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DMCUB_OUTBOX0_WPTR, 0);
            MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DMCUB_SCRATCH0, 0);
            MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DMCUB_SCRATCH14, 0);
            MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DMCUB_GPINT_DATAIN1, 0);

            --  CW3: preserve UEFI GOP's live VBIOS mirror if active, else fallback scratch.
            if (GOP_CW3_Top and DMC.DMUB_Region_Enable_Bit) /= 0 then
               MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DMCUB_REGION3_CW3_OFF, GOP_CW3_Off_Lo);
               MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DMCUB_REGION3_CW3_OFFH, GOP_CW3_Off_Hi);
               MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DMCUB_REGION3_CW3_BASE, GOP_CW3_Base);
               MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DMCUB_REGION3_CW3_TOP, GOP_CW3_Top);
            else
               MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DMCUB_REGION3_CW3_OFF,
                               Unsigned_32 (CW3_MC and 16#FFFF_FFFF#));
               MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DMCUB_REGION3_CW3_OFFH,
                               Unsigned_32 (Shift_Right (CW3_MC, 32) and 16#FFFF_FFFF#));
               MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DMCUB_REGION3_CW3_BASE, DMC.DMUB_CW3_Base);
               MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DMCUB_REGION3_CW3_TOP,
                               (DMC.DMUB_CW3_Base + 65_536) or DMC.DMUB_Region_Enable_Bit);
            end if;

            --  CW4: Mailbox (INBOX1 8 KiB + OUTBOX1 8 KiB).
            MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DMCUB_REGION3_CW4_OFF,
                            Unsigned_32 (CW4_MC and 16#FFFF_FFFF#));
            MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DMCUB_REGION3_CW4_OFFH,
                            Unsigned_32 (Shift_Right (CW4_MC, 32) and 16#FFFF_FFFF#));
            MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DMCUB_REGION3_CW4_BASE, DMC.DMUB_CW4_Base);
            MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DMCUB_REGION3_CW4_TOP,
                            (DMC.DMUB_CW4_Base + DMC.DMUB_Mailbox_Size) or DMC.DMUB_Region_Enable_Bit);

            --  CW5 + REGION5: Trace buffer + OUTBOX0.
            MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DMCUB_REGION3_CW5_OFF,
                            Unsigned_32 (CW5_MC and 16#FFFF_FFFF#));
            MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DMCUB_REGION3_CW5_OFFH,
                            Unsigned_32 (Shift_Right (CW5_MC, 32) and 16#FFFF_FFFF#));
            MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DMCUB_REGION3_CW5_BASE, DMC.DMUB_CW5_Base);
            MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DMCUB_REGION3_CW5_TOP,
                            (DMC.DMUB_CW5_Base + DMC.DMUB_Trace_Size) or DMC.DMUB_Region_Enable_Bit);

            MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DMCUB_REGION5_OFFSET,
                            Unsigned_32 (CW5_MC and 16#FFFF_FFFF#));
            MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DMCUB_REGION5_OFFH,
                            Unsigned_32 (Shift_Right (CW5_MC, 32) and 16#FFFF_FFFF#));
            MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DMCUB_REGION5_TOP_ADDR,
                            (DMC.DMUB_Trace_Size - 1) or DMC.DMUB_Region_Enable_Bit);

            --  CW6: Firmware state region (0xC840 bytes).
            MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DMCUB_REGION3_CW6_OFF,
                            Unsigned_32 (CW6_MC and 16#FFFF_FFFF#));
            MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DMCUB_REGION3_CW6_OFFH,
                            Unsigned_32 (Shift_Right (CW6_MC, 32) and 16#FFFF_FFFF#));
            MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DMCUB_REGION3_CW6_BASE, DMC.DMUB_CW6_Base);
            MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DMCUB_REGION3_CW6_TOP,
                            (DMC.DMUB_CW6_Base + DMC.DMUB_FW_State_Size) or DMC.DMUB_Region_Enable_Bit);

            --  Mailboxes: INBOX1, OUTBOX1, OUTBOX0.
            MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DMCUB_INBOX1_BASE_ADDR, DMC.DMUB_CW4_Base);
            MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DMCUB_INBOX1_SIZE, DMC.DMUB_RB_Size);
            MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DMCUB_OUTBOX1_BASE_ADDR,
                            DMC.DMUB_CW4_Base + DMC.DMUB_RB_Size);
            MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DMCUB_OUTBOX1_SIZE, DMC.DMUB_RB_Size);
            MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DMCUB_OUTBOX0_BASE_ADDR,
                            DMC.DMUB_Region5_Base + DMC.DMUB_Trace_Entry_Offset);
            MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DMCUB_OUTBOX0_SIZE,
                            DMC.DMUB_Trace_Size - DMC.DMUB_Trace_Entry_Offset);

            --  dmub_dcn31_reset_release: unreset DMUIF, enable DMCUB + traceport, unreset core.
            MMIO.Write_Reg (DMU_Base_2, DMC.Reg_MMHUBBUB_SOFT_RESET,
                            MMIO.Read_Reg (DMU_Base_2, DMC.Reg_MMHUBBUB_SOFT_RESET)
                            and not DMC.MMHUBBUB_DMUIF_Reset_Bit);
            MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DMCUB_SCRATCH15, 0);
            MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DMCUB_CNTL,
                            MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DMCUB_CNTL)
                            or DMC.DMCUB_CNTL_Enable_Bit or DMC.DMCUB_CNTL_Traceport_Bit);
            MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DMCUB_CNTL2,
                            MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DMCUB_CNTL2)
                            and not DMC.DMCUB_CNTL2_Soft_Reset_Bit);

            Deadline := Now_Ms + 100;
            loop
               Cntl_Val := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DMCUB_CNTL);
               Scr0_Val := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DMCUB_SCRATCH0);
               St := DMC.Decode_Boot_Status (Cntl_Val, Scr0_Val);
               exit when DMC.Inbox_Usable (St) or else Now_Ms >= Deadline;
            end loop;

            if DMC.Inbox_Usable (St) then
               DMC.Init_Inbox1 (DMCUB_Inbox1, CW4_MC, DMC.DMUB_RB_Size, 0, 0);
               DMCUB_DAL_Ready := True;
            end if;
         end;
      end if;

      declare
         Post_DMC_Cntl : constant Unsigned_32 := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DMCUB_CNTL);
         Post_DMC_Scr0 : constant Unsigned_32 := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DMCUB_SCRATCH0);
         Post_DMC_St   : constant DMC.DMCUB_Boot_Status := DMC.Decode_Boot_Status (Post_DMC_Cntl, Post_DMC_Scr0);
         Post_DMC_Base : constant Unsigned_32 := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DMCUB_INBOX1_BASE_ADDR);
         Post_DMC_Size : constant Unsigned_32 := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DMCUB_INBOX1_SIZE);
         Post_DMC_Rptr : constant Unsigned_32 := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DMCUB_INBOX1_RPTR);
         Post_DMC_Wptr : constant Unsigned_32 := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DMCUB_INBOX1_WPTR);
         Post_CW0_Top  : constant Unsigned_32 := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DMCUB_REGION3_CW0_TOP);
         Post_CW3_Top  : constant Unsigned_32 := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DMCUB_REGION3_CW3_TOP);
         DIG0_FE       : constant Unsigned_32 := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DIG0_FE_CNTL);
         DIG0_BE       : constant Unsigned_32 := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DIG0_BE_CNTL);
         DIO_A         : constant Unsigned_32 := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DIO_LINKA_CNTL);
         HDMI0_Ctl     : constant Unsigned_32 := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DIG0_HDMI_CONTROL);
         OTG_Clk       : constant Unsigned_32 :=
           MMIO.Read_Reg (DMU_Base_2, Regs.OTG_Reg (Active_Pipe, DMC.Reg_OTG0_CLOCK_CONTROL));
      begin
         Log ("radeon-gpu: [stage 6] post-DAL DMCUB ready=" & Boolean'Image (DMCUB_DAL_Ready) &
              " en=" & Boolean'Image (Post_DMC_St.Enabled) &
              " dal=" & Boolean'Image (Post_DMC_St.DAL_Firmware) &
              " mbox=" & Boolean'Image (Post_DMC_St.Mailbox_Ready) &
              " fs=" & Boolean'Image (FreeSync_Active) &
              " scr0=" & Hex (Unsigned_64 (Post_DMC_Scr0), 8) &
              " inbox1=" & Hex (Unsigned_64 (Post_DMC_Base), 8) & "/" & Img (Natural (Post_DMC_Size)) &
              " rw=" & Hex (Unsigned_64 (Post_DMC_Rptr), 4) & "/" & Hex (Unsigned_64 (Post_DMC_Wptr), 4) &
              " cw0_top=" & Hex (Unsigned_64 (Post_CW0_Top), 8) &
              " cw3_top=" & Hex (Unsigned_64 (Post_CW3_Top), 8));
         Log ("radeon-gpu: [stage 6] hdmi_live dig_fe=" & Hex (Unsigned_64 (DIG0_FE), 8) &
              " dig_be=" & Hex (Unsigned_64 (DIG0_BE), 8) &
              " dio_a=" & Hex (Unsigned_64 (DIO_A), 8) &
              " hdmi0=" & Hex (Unsigned_64 (HDMI0_Ctl), 8) &
              " otg_clk=" & Hex (Unsigned_64 (OTG_Clk), 8) &
              " live_clk_10k=" & Img (Live_Clock_10kHz));
      end;
   end Init_Stage_6_Engines_And_DMCUB;

   procedure Service_Power_Policy is
      T   : constant Unsigned_64 := Now_Ms;
      Act : PSP.Power_Action;
   begin
      if not SMU_Online or else T < Last_Power_Tick_Ms + 25 then
         return;
      end if;
      Last_Power_Tick_Ms := T;
      PSP.Tick_Power (Power_State, T, Act);
      Apply_SMU_Action (Act);
   end Service_Power_Policy;

   function Capture_Pipe_Snapshot return MS.Pipe_Snapshot is
      Snap : MS.Pipe_Snapshot;
   begin
      if not Pipe_Found then
         return Snap;
      end if;
      Snap.Valid       := True;
      Snap.Pipe        := Active_Pipe;
      Snap.Width       := Screen_Width;
      Snap.Height      := Screen_Height;
      Snap.Pitch_Bytes := Screen_Pitch;
      Snap.OTG :=
        (H_Total     => MMIO.Read_Reg (DMU_Base_2, Regs.OTG_Reg (Active_Pipe, Regs.OTG0_H_TOTAL)),
         H_Blank     => MMIO.Read_Reg (DMU_Base_2, Regs.OTG_Reg (Active_Pipe, Regs.OTG0_H_BLANK_START_END)),
         H_Sync      => MMIO.Read_Reg (DMU_Base_2, Regs.OTG_Reg (Active_Pipe, MS.Reg_OTG0_H_SYNC_A)),
         H_Sync_Cntl => MMIO.Read_Reg (DMU_Base_2, Regs.OTG_Reg (Active_Pipe, MS.Reg_OTG0_H_SYNC_A_CNTL)),
         V_Total     => MMIO.Read_Reg (DMU_Base_2, Regs.OTG_Reg (Active_Pipe, Regs.OTG0_V_TOTAL)),
         V_Total_Min => MMIO.Read_Reg (DMU_Base_2, Regs.OTG_Reg (Active_Pipe, MS.Reg_OTG0_V_TOTAL_MIN)),
         V_Total_Max => MMIO.Read_Reg (DMU_Base_2, Regs.OTG_Reg (Active_Pipe, MS.Reg_OTG0_V_TOTAL_MAX)),
         V_Blank     => MMIO.Read_Reg (DMU_Base_2, Regs.OTG_Reg (Active_Pipe, Regs.OTG0_V_BLANK_START_END)),
         V_Sync      => MMIO.Read_Reg (DMU_Base_2, Regs.OTG_Reg (Active_Pipe, MS.Reg_OTG0_V_SYNC_A)),
         V_Sync_Cntl => MMIO.Read_Reg (DMU_Base_2, Regs.OTG_Reg (Active_Pipe, MS.Reg_OTG0_V_SYNC_A_CNTL)));
      Snap.V_Total_Control :=
        MMIO.Read_Reg (DMU_Base_2, Regs.OTG_Reg (Active_Pipe, MS.Reg_OTG0_V_TOTAL_CONTROL));
      Snap.HUBP_Pitch := MMIO.Read_Reg (DMU_Base_2, Regs.HUBP_Reg (Active_Pipe, Regs.HUBPREQ0_SURFACE_PITCH));
      Snap.HUBP_Start := MMIO.Read_Reg (DMU_Base_2, Regs.HUBP_Reg (Active_Pipe, MS.Reg_HUBP0_PRI_VIEWPORT_START));
      Snap.HUBP_Dim   := MMIO.Read_Reg (DMU_Base_2, Regs.HUBP_Reg (Active_Pipe, MS.Reg_HUBP0_PRI_VIEWPORT_DIM));
      return Snap;
   end Capture_Pipe_Snapshot;

   function Effective_HUBP_Pitch
     (Pipe       : Regs.Pipe_Index;
      Base_Pitch : Unsigned_32) return Unsigned_32
   is
      Meta_Bits : Unsigned_32 := 0;
   begin
      if Active_Scanout_DCC then
         Meta_Bits :=
           MMIO.Read_Reg (DMU_Base_2, Regs.HUBP_Reg (Pipe, Regs.HUBPREQ0_SURFACE_PITCH))
           and 16#3FFF_0000#;
      end if;
      return (Base_Pitch and 16#0000_3FFF#) or Meta_Bits;
   end Effective_HUBP_Pitch;

   procedure Write_OTG_And_HUBP
     (Pipe            : Regs.Pipe_Index;
      OTG             : MS.OTG_Timing_Regs;
      HUBP_Pitch      : Unsigned_32;
      HUBP_Start      : Unsigned_32;
      HUBP_Dim        : Unsigned_32;
      V_Total_Control : Unsigned_32 := 0)
   is
      Lock_Reg  : constant Unsigned_32 := Regs.OTG_Reg (Pipe, MS.Reg_OTG0_MASTER_UPDATE_LOCK);
      Eff_Pitch : constant Unsigned_32 := Effective_HUBP_Pitch (Pipe, HUBP_Pitch);
   begin
      MMIO.Write_Reg (DMU_Base_2, Lock_Reg, MS.OTG_LOCK_BIT);
      MMIO.Write_Reg (DMU_Base_2, Regs.OTG_Reg (Pipe, Regs.OTG0_H_TOTAL), OTG.H_Total);
      MMIO.Write_Reg (DMU_Base_2, Regs.OTG_Reg (Pipe, Regs.OTG0_H_BLANK_START_END), OTG.H_Blank);
      MMIO.Write_Reg (DMU_Base_2, Regs.OTG_Reg (Pipe, MS.Reg_OTG0_H_SYNC_A), OTG.H_Sync);
      MMIO.Write_Reg (DMU_Base_2, Regs.OTG_Reg (Pipe, MS.Reg_OTG0_H_SYNC_A_CNTL), OTG.H_Sync_Cntl);
      MMIO.Write_Reg (DMU_Base_2, Regs.OTG_Reg (Pipe, Regs.OTG0_V_TOTAL), OTG.V_Total);
      MMIO.Write_Reg (DMU_Base_2, Regs.OTG_Reg (Pipe, MS.Reg_OTG0_V_TOTAL_MIN), OTG.V_Total_Min);
      MMIO.Write_Reg (DMU_Base_2, Regs.OTG_Reg (Pipe, MS.Reg_OTG0_V_TOTAL_MAX), OTG.V_Total_Max);
      MMIO.Write_Reg (DMU_Base_2, Regs.OTG_Reg (Pipe, MS.Reg_OTG0_V_TOTAL_CONTROL), V_Total_Control);
      MMIO.Write_Reg (DMU_Base_2, Regs.OTG_Reg (Pipe, Regs.OTG0_V_BLANK_START_END), OTG.V_Blank);
      MMIO.Write_Reg (DMU_Base_2, Regs.OTG_Reg (Pipe, MS.Reg_OTG0_V_SYNC_A), OTG.V_Sync);
      MMIO.Write_Reg (DMU_Base_2, Regs.OTG_Reg (Pipe, MS.Reg_OTG0_V_SYNC_A_CNTL), OTG.V_Sync_Cntl);
      MMIO.Write_Reg (DMU_Base_2, Regs.HUBP_Reg (Pipe, Regs.HUBPREQ0_SURFACE_PITCH), Eff_Pitch);
      MMIO.Write_Reg (DMU_Base_2, Regs.HUBP_Reg (Pipe, MS.Reg_HUBP0_PRI_VIEWPORT_START), HUBP_Start);
      MMIO.Write_Reg (DMU_Base_2, Regs.HUBP_Reg (Pipe, MS.Reg_HUBP0_PRI_VIEWPORT_DIM), HUBP_Dim);
      MMIO.Write_Reg (DMU_Base_2, Lock_Reg, 0);
   end Write_OTG_And_HUBP;

   function Read_SCDC_Byte
     (Engine   : DDC.DDC_Index;
      Reg_Addr : Unsigned_8;
      Value    : out Unsigned_8) return Boolean
   is
      Small   : DDC.Write_Byte_Array := [others => 0];
      Dummy   : Cat.Block := [others => 0];
      Outcome : DDC.I2C_Outcome;
   begin
      Value := 0;
      Execute_I2C_Plan (Engine, DDC.Plan_SCDC_Read (Reg_Addr), Small, Dummy, 0, Outcome);
      if Outcome = DDC.Done_OK then
         Value := Small (0);
         return True;
      end if;
      return False;
   end Read_SCDC_Byte;

   function Write_SCDC_Byte
     (Engine   : DDC.DDC_Index;
      Reg_Addr : Unsigned_8;
      Value    : Unsigned_8) return Boolean
   is
      Small   : DDC.Write_Byte_Array := [others => 0];
      Dummy   : Cat.Block := [others => 0];
      Outcome : DDC.I2C_Outcome;
   begin
      Execute_I2C_Plan (Engine, DDC.Plan_SCDC_Write (Reg_Addr, Value), Small, Dummy, 0, Outcome);
      return Outcome = DDC.Done_OK;
   end Write_SCDC_Byte;

   function Read_SCDC_Err_Word
     (Engine   : DDC.DDC_Index;
      Reg_Low  : Unsigned_8;
      Reg_High : Unsigned_8) return Unsigned_16
   is
      Lo : Unsigned_8 := 0;
      Hi : Unsigned_8 := 0;
      OK : Boolean;
      pragma Unreferenced (OK);
   begin
      OK := Read_SCDC_Byte (Engine, Reg_Low, Lo);
      OK := Read_SCDC_Byte (Engine, Reg_High, Hi);
      return Unsigned_16 (Lo) or Shift_Left (Unsigned_16 (Hi), 8);
   end Read_SCDC_Err_Word;

   procedure Unblank_HPO_FRL_Stream is
      F0       : Unsigned_32;
      TB       : Unsigned_32;
      Deadline : Unsigned_64;
   begin
      --  Linux hpo_enc3_unblank (dcn30_hpo_frl_stream_encoder.c:89-119):
      F0 := MMIO.Read_Reg (DMU_Base_3, DMC.Reg_HDMI_STREAM_ENC_FIFO_CTRL0);
      MMIO.Write_Reg (DMU_Base_3, DMC.Reg_HDMI_STREAM_ENC_FIFO_CTRL0,
                      F0 and not DMC.HDMI_FIFO_Enable_Bit);

      MMIO.Write_Reg (DMU_Base_3, DMC.Reg_HDMI_STREAM_ENC_FIFO_CTRL0,
                      (F0 and not DMC.HDMI_FIFO_Enable_Bit) or DMC.HDMI_FIFO_Reset_Bit);
      Deadline := Now_Ms + 10;
      while (MMIO.Read_Reg (DMU_Base_3, DMC.Reg_HDMI_STREAM_ENC_FIFO_CTRL0)
             and DMC.HDMI_FIFO_Reset_Done_Bit) = 0
        and then Now_Ms < Deadline
      loop
         null;
      end loop;

      MMIO.Write_Reg (DMU_Base_3, DMC.Reg_HDMI_STREAM_ENC_FIFO_CTRL0,
                      (F0 and not (DMC.HDMI_FIFO_Enable_Bit or DMC.HDMI_FIFO_Reset_Bit)));
      Deadline := Now_Ms + 10;
      while (MMIO.Read_Reg (DMU_Base_3, DMC.Reg_HDMI_STREAM_ENC_FIFO_CTRL0)
             and DMC.HDMI_FIFO_Reset_Done_Bit) /= 0
        and then Now_Ms < Deadline
      loop
         null;
      end loop;

      TB := MMIO.Read_Reg (DMU_Base_3, DMC.Reg_HDMI_TB_ENC_CONTROL);
      MMIO.Write_Reg (DMU_Base_3, DMC.Reg_HDMI_TB_ENC_CONTROL, TB or DMC.HDMI_TB_Enc_En_Bit);

      F0 := MMIO.Read_Reg (DMU_Base_3, DMC.Reg_HDMI_STREAM_ENC_FIFO_CTRL0);
      MMIO.Write_Reg (DMU_Base_3, DMC.Reg_HDMI_STREAM_ENC_FIFO_CTRL0, F0 or DMC.HDMI_FIFO_Enable_Bit);

      --  Re-write VPG5 AVI InfoFrame (slot 0) on live HDMISTREAMCLK + enabled TB encoder
      --  so the double-buffered immediate update latches cleanly on the next frame.
      Write_VPG5_InfoFrame
        (Packet_Index => 0,
         Pkt          => MS.Build_HDMI_AVI_InfoFrame (FRL_AVI_VIC),
         Line_Num     => 2);

      --  Enable TB CRC briefly, reset FRL meter-buffer max level, clear stale OPTC underflow,
      --  wait ~45 ms (~5.4 frames at 120Hz), and log full HPO FRL / ODM / CRC / SCDC status.
      MMIO.Write_Reg (DMU_Base_2, MS.Reg_OPTC0_INPUT_GLOBAL_CNTL, MS.OPTC_Underflow_Clear_Bit);
      MMIO.Write_Reg (DMU_Base_3, DMC.Reg_HDMI_FRL_ENC_METER_STATUS, 16#8000_0000#);
      MMIO.Write_Reg (DMU_Base_3, DMC.Reg_HDMI_TB_ENC_CRC_CNTL, 16#0000_0003#);
      Deadline := Now_Ms + 45;
      while Now_Ms < Deadline loop
         null;
      end loop;
      declare
         CRC0   : constant Unsigned_32 := MMIO.Read_Reg (DMU_Base_3, DMC.Reg_HDMI_TB_ENC_CRC_RESULT_0);
         CRC1   : constant Unsigned_32 := MMIO.Read_Reg (DMU_Base_3, DMC.Reg_HDMI_TB_ENC_CRC_RESULT_1);
         S_Stat : Unsigned_8 := 0;
         S_Upd  : Unsigned_8 := 0;
         CED0   : Unsigned_16;
         CED1   : Unsigned_16;
         CED2   : Unsigned_16;
         CED3   : Unsigned_16;
         RSED   : Unsigned_16;
         OK_S   : Boolean;
         pragma Unreferenced (OK_S);
      begin
         MMIO.Write_Reg (DMU_Base_3, DMC.Reg_HDMI_TB_ENC_CRC_CNTL, 0);
         OK_S := Read_SCDC_Byte (Active_DDC, MS.SCDC_Status_Flags_0_Reg, S_Stat);
         OK_S := Read_SCDC_Byte (Active_DDC, MS.SCDC_Update_0_Reg, S_Upd);
         CED0 := Read_SCDC_Err_Word (Active_DDC, MS.SCDC_Err_Det_0_L_Reg, MS.SCDC_Err_Det_0_H_Reg);
         CED1 := Read_SCDC_Err_Word (Active_DDC, MS.SCDC_Err_Det_1_L_Reg, MS.SCDC_Err_Det_1_H_Reg);
         CED2 := Read_SCDC_Err_Word (Active_DDC, MS.SCDC_Err_Det_2_L_Reg, MS.SCDC_Err_Det_2_H_Reg);
         CED3 := Read_SCDC_Err_Word (Active_DDC, MS.SCDC_Err_Det_3_L_Reg, MS.SCDC_Err_Det_3_H_Reg);
         RSED := Read_SCDC_Err_Word (Active_DDC, MS.SCDC_RS_Corr_Cnt_L_Reg, MS.SCDC_RS_Corr_Cnt_H_Reg);
         Log ("radeon-gpu: HPO FRL stream LIVE" &
              " otg_ctl=" & Hex (Unsigned_64 (MMIO.Read_Reg (DMU_Base_2, Regs.OTG0_CONTROL)), 8) &
              " fifo0=" & Hex (Unsigned_64 (MMIO.Read_Reg (DMU_Base_3, DMC.Reg_HDMI_STREAM_ENC_FIFO_CTRL0)), 8) &
              " tb=" & Hex (Unsigned_64 (MMIO.Read_Reg (DMU_Base_3, DMC.Reg_HDMI_TB_ENC_CONTROL)), 8) &
              " sclk=" & Hex (Unsigned_64 (MMIO.Read_Reg (DMU_Base_3, DMC.Reg_HDMI_STREAM_ENC_CLK_CNTL)), 4) &
              " lclk=" & Hex (Unsigned_64 (MMIO.Read_Reg (DMU_Base_3, DMC.Reg_HDMI_LINK_ENC_CLK_CTRL)), 2) &
              " h0e=" & Hex (Unsigned_64 (MMIO.Read_Reg (DMU_Base_2, Regs.HUBP_Reg (0, Regs.HUBPREQ0_EARLIEST_INUSE_HI))), 4) &
              " h1e=" & Hex (Unsigned_64 (MMIO.Read_Reg (DMU_Base_2, Regs.HUBP_Reg (1, Regs.HUBPREQ0_EARLIEST_INUSE_HI))), 4) &
              " mp1=" & Hex (Unsigned_64 (MMIO.Read_Reg (DMU_Base_3, MS.MPCC_Reg (1, MS.Reg_MPCC0_STATUS))), 4) &
              " optc=" & Hex (Unsigned_64 (MMIO.Read_Reg (DMU_Base_2, MS.Reg_OPTC0_INPUT_GLOBAL_CNTL)), 8));
         Log ("radeon-gpu: HPO FRL diag" &
              " crc=" & Hex (Unsigned_64 (CRC0), 8) & "/" & Hex (Unsigned_64 (CRC1), 4) &
              " mem=" & Hex (Unsigned_64 (MMIO.Read_Reg (DMU_Base_3, DMC.Reg_HDMI_FRL_ENC_MEM_CTRL)), 3) &
              "/" & Hex (Unsigned_64 (MMIO.Read_Reg (DMU_Base_3, DMC.Reg_HDMI_TB_ENC_MEM_CTRL)), 3) &
              "/" & Hex (Unsigned_64 (MMIO.Read_Reg (DMU_Base_3, DMC.Reg_VPG5_MEM_PWR)), 3) &
              " f2=" & Hex (Unsigned_64 (MMIO.Read_Reg (DMU_Base_3, DMC.Reg_HDMI_FRL_ENC_CONFIG2)), 8) &
              " mb=" & Hex (Unsigned_64 (MMIO.Read_Reg (DMU_Base_3, DMC.Reg_HDMI_FRL_ENC_METER_STATUS)), 4) &
              " fc12=" & Hex (Unsigned_64 (MMIO.Read_Reg (DMU_Base_3, DMC.Reg_HDMI_STREAM_ENC_FIFO_CTRL1)), 8) &
              "/" & Hex (Unsigned_64 (MMIO.Read_Reg (DMU_Base_3, DMC.Reg_HDMI_STREAM_ENC_FIFO_CTRL2)), 4) &
              " pkt=" & Hex (Unsigned_64 (FRL_TB_Pkt_Reset), 4) & "/" &
              Hex (Unsigned_64 (MMIO.Read_Reg (DMU_Base_3, DMC.Reg_HDMI_TB_ENC_PACKET_CONTROL)), 4) &
              " mode=" & Hex (Unsigned_64 (MMIO.Read_Reg (DMU_Base_3, DMC.Reg_HDMI_TB_ENC_MODE)), 4) &
              " vpg=" & Hex (Unsigned_64 (MMIO.Read_Reg (DMU_Base_3, DMC.Reg_VPG5_GSP_IMM_UPDATE_CTRL)), 2) &
              "/" & Hex (Unsigned_64 (MMIO.Read_Reg (DMU_Base_3, DMC.Reg_HDMI_TB_ENC_GEN_PKT_CTRL0)), 4) &
              "/" & Hex (Unsigned_64 (MMIO.Read_Reg (DMU_Base_3, DMC.Reg_VPG5_GENERIC_STATUS)), 2) &
              " tberr=" & Hex (Unsigned_64 (MMIO.Read_Reg (DMU_Base_3, DMC.Reg_HDMI_TB_ENC_INPUT_FIFO_ST)), 2));
         Log ("radeon-gpu: HPO FRL scdc s0=" & Hex (Unsigned_64 (S_Stat), 2) &
              " u0=" & Hex (Unsigned_64 (S_Upd), 2) &
              " ced=" & Hex (Unsigned_64 (CED0), 4) & "/" & Hex (Unsigned_64 (CED1), 4) &
              "/" & Hex (Unsigned_64 (CED2), 4) & "/" & Hex (Unsigned_64 (CED3), 4) &
              " rsed=" & Hex (Unsigned_64 (RSED), 4));
      end;
   end Unblank_HPO_FRL_Stream;

   procedure Disable_HDMI_FRL_And_Restore_DIO is
      F0      : Unsigned_32;
      TB      : Unsigned_32;
      DIO_Reg : Unsigned_32;
      OTG_Ctl : Unsigned_32;
      Rate_R  : Unsigned_32;
      Ignored : Boolean;
      pragma Unreferenced (Ignored);
   begin
      --  1. Blank HPO HDMI stream/TB encoder (hpo_enc3_blank) and route OTG0 back to DIO.
      F0 := MMIO.Read_Reg (DMU_Base_3, DMC.Reg_HDMI_STREAM_ENC_FIFO_CTRL0);
      MMIO.Write_Reg (DMU_Base_3, DMC.Reg_HDMI_STREAM_ENC_FIFO_CTRL0,
                      F0 and not (DMC.HDMI_FIFO_Enable_Bit or 16#0000_3000#));
      TB := MMIO.Read_Reg (DMU_Base_3, DMC.Reg_HDMI_TB_ENC_CONTROL);
      MMIO.Write_Reg (DMU_Base_3, DMC.Reg_HDMI_TB_ENC_CONTROL, TB and not DMC.HDMI_TB_Enc_En_Bit);
      MMIO.Write_Reg (DMU_Base_3, DMC.Reg_HDMI_STREAM_ENC_CLK_CNTL, 0);
      OTG_Ctl := MMIO.Read_Reg (DMU_Base_2, Regs.OTG0_CONTROL);
      MMIO.Write_Reg (DMU_Base_2, Regs.OTG0_CONTROL,
                      (OTG_Ctl and not MS.OTG_OUT_MUX_Mask) or MS.OTG_OUT_MUX_DIO);

      --  2. Disable HPO FRL link encoder (hpo_frl_link_enc3_disable).
      MMIO.Write_Reg (DMU_Base_3, DMC.Reg_HDMI_FRL_ENC_CONFIG, 16#0000_0002#);
      MMIO.Write_Reg (DMU_Base_3, DMC.Reg_HDMI_LINK_ENC_CONTROL, 0);
      MMIO.Write_Reg (DMU_Base_3, DMC.Reg_HDMI_LINK_ENC_CLK_CTRL, 0);
      declare
         F2 : constant Unsigned_32 := MMIO.Read_Reg (DMU_Base_3, DMC.Reg_HDMI_FRL_ENC_CONFIG2);
      begin
         MMIO.Write_Reg (DMU_Base_3, DMC.Reg_HDMI_FRL_ENC_CONFIG2,
                         F2 and not DMC.HDMI_FRL_RC_Compress_Dis_Bit);
      end;

      --  3. Return HDMISTREAMCLK to REFCLK, disable HDMICHARCLK0 & PHYASYMCLK force,
      --     disable DTBCLK DTO0, and switch DIO_LINKA back to DIG (TMDS).
      MMIO.Write_Reg (DMU_Base_2, DMC.Reg_HDMISTREAMCLK_CNTL, DMC.HDMISTREAMCLK0_DTO_Bypass_Bit);
      MMIO.Write_Reg (DMU_Base_2, DMC.Reg_HDMICHARCLK0_CLOCK_CNTL, 0);
      MMIO.Write_Reg (DMU_Base_2, DMC.Reg_PHYASYMCLK_CLOCK_CNTL, 0);
      Rate_R := MMIO.Read_Reg (DMU_Base_1, DMC.Reg_OTG0_PIXEL_RATE_CNTL);
      MMIO.Write_Reg (DMU_Base_1, DMC.Reg_OTG0_PIXEL_RATE_CNTL,
                      Rate_R and not (DMC.OTG0_DTBCLK_DTO_En_Bit or DMC.OTG0_Pipe_DTO_Src_Sel_Mask));
      MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DTBCLK_DTO0_MODULO, 0);
      MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DTBCLK_DTO0_PHASE, 0);
      DIO_Reg := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DIO_LINKA_CNTL);
      MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DIO_LINKA_CNTL,
                      (DIO_Reg and not DMC.DIO_Link_Enc_Type_Mask) or DMC.DIO_Link_Enc_Type_DIG);

      --  4. Clear SCDC[0x31] FRL_RATE=0 so sink exits FRL cleanly back to TMDS, and gate DTBCLK.
      Ignored := Write_SCDC_Byte (Active_DDC, MS.SCDC_Config_1_Reg, 0);
      pragma Warnings (Off, "possibly useless assignment to ""Dtb_Off"", value might not be referenced");
      declare
         Dtb_Off : Unsigned_32;
      begin
         Ignored := Send_VBIOS_SMU_Msg (PSP.VBIOSSMC_Msg_Set_Dtbclk, 0, Dtb_Off);
      end;
      pragma Warnings (On, "possibly useless assignment to ""Dtb_Off"", value might not be referenced");
      Active_Transport := MS.HDMI_TMDS;
   end Disable_HDMI_FRL_And_Restore_DIO;

   procedure Power_On_Pipe1_Domains is
      Orig_IP  : constant Unsigned_32 := MMIO.Read_Reg (DMU_Base_2, MS.Reg_DC_IP_REQUEST_CNTL);
      Deadline : Unsigned_64;
      Dom1     : Unsigned_32;
   begin
      if (Orig_IP and 1) = 0 then
         MMIO.Write_Reg (DMU_Base_2, MS.Reg_DC_IP_REQUEST_CNTL, 1);
      end if;

      --  On DCN 3.1.5 (dcn31_hwseq.c:462-496), each pipe shares one combined HUBP+DPP
      --  power domain: DOMAIN0 = Pipe 0, DOMAIN1 = Pipe 1 (HUBP1 + DPP1), DOMAIN2 = Pipe 2,
      --  DOMAIN3 = Pipe 3. Power on DOMAIN1 and wait for PGFSM_PWR_STATUS = 0 (ON).
      Dom1 := MMIO.Read_Reg (DMU_Base_2, MS.Reg_DOMAIN1_PG_CONFIG);
      MMIO.Write_Reg (DMU_Base_2, MS.Reg_DOMAIN1_PG_CONFIG,
                      (Dom1 and not MS.Domain_Power_Gate_Bit) or MS.Domain_Power_ForceOn_Bit);
      Deadline := Now_Ms + 10;
      while (MMIO.Read_Reg (DMU_Base_2, MS.Reg_DOMAIN1_PG_STATUS) and MS.Domain_PGFSM_Status_Mask) /= 0
        and then Now_Ms < Deadline
      loop
         null;
      end loop;

      if (Orig_IP and 1) = 0 then
         MMIO.Write_Reg (DMU_Base_2, MS.Reg_DC_IP_REQUEST_CNTL, 0);
      end if;
   end Power_On_Pipe1_Domains;

   procedure Clone_Pipe0_Config_To_Pipe1 is
      procedure Copy_Range (Base_Seg : Unsigned_32; Lo, Hi, Stride : Unsigned_32) is
         Off : Unsigned_32 := Lo;
      begin
         while Off <= Hi loop
            MMIO.Write_Reg (Base_Seg, Off + Stride, MMIO.Read_Reg (Base_Seg, Off));
            Off := Off + 1;
         end loop;
      end Copy_Range;
      HUBP0_Ctl : Unsigned_32;
      HUBP0_Clk : Unsigned_32;
      DPP0_Ctl  : Unsigned_32;
      OPP0_Ctl  : Unsigned_32;
      Flip0_Ctl : Unsigned_32;
   begin
      --  1. Enable DPPCLK1 (match DPPCLK0) and Pipe 1 block clocks.
      MMIO.Write_Reg (DMU_Base_1, DMC.Reg_DPPCLK1_DTO_PARAM,
                      MMIO.Read_Reg (DMU_Base_1, DMC.Reg_DPPCLK0_DTO_PARAM));
      declare
         DTO_Ctl : constant Unsigned_32 := MMIO.Read_Reg (DMU_Base_1, DMC.Reg_DPPCLK_DTO_CTRL);
      begin
         if (DTO_Ctl and DMC.DPPCLK0_DTO_En_Bit) /= 0 then
            MMIO.Write_Reg (DMU_Base_1, DMC.Reg_DPPCLK_DTO_CTRL, DTO_Ctl or DMC.DPPCLK1_DTO_En_Bit);
         end if;
      end;

      HUBP0_Clk := MMIO.Read_Reg (DMU_Base_2, MS.Reg_HUBP0_CLK_CNTL);
      MMIO.Write_Reg (DMU_Base_2, Regs.HUBP_Reg (1, MS.Reg_HUBP0_CLK_CNTL),
                      HUBP0_Clk or MS.HUBP_Clock_Enable_Bit);
      DPP0_Ctl := MMIO.Read_Reg (DMU_Base_2, MS.Reg_DPP_TOP0_CONTROL);
      MMIO.Write_Reg (DMU_Base_2, MS.DPP_Reg (1, MS.Reg_DPP_TOP0_CONTROL),
                      DPP0_Ctl or MS.DPP_Clock_Enable_Bit);
      OPP0_Ctl := MMIO.Read_Reg (DMU_Base_2, MS.Reg_OPP_PIPE0_CONTROL);
      MMIO.Write_Reg (DMU_Base_2, MS.OPP_Reg (1, MS.Reg_OPP_PIPE0_CONTROL),
                      OPP0_Ctl or MS.OPP_Pipe_Clock_En_Bit);

      --  2. Clone pure configuration registers from HUBP0 -> HUBP1, DPP0 -> DPP1, OPP0 -> OPP1.
      --  Ensure HUBP1 request/return memories are powered on before writing state.
      MMIO.Write_Reg (DMU_Base_2, Regs.HUBP_Reg (1, MS.Reg_HUBPREQ0_MEM_PWR_CTRL), 0);
      MMIO.Write_Reg (DMU_Base_2, Regs.HUBP_Reg (1, MS.Reg_HUBPRET0_MEM_PWR_CTRL), 0);
      Copy_Range (DMU_Base_2, 16#05E5#, 16#05F2#, Regs.HUBP_Stride);
      MMIO.Write_Reg (DMU_Base_2, Regs.HUBP_Reg (1, 16#05F5#), MMIO.Read_Reg (DMU_Base_2, 16#05F5#));
      Copy_Range (DMU_Base_2, 16#0607#, 16#061A#, Regs.HUBP_Stride);
      Copy_Range (DMU_Base_2, 16#0629#, 16#0636#, Regs.HUBP_Stride);
      Copy_Range (DMU_Base_2, 16#0643#, 16#065E#, Regs.HUBP_Stride);
      Copy_Range (DMU_Base_2, 16#0663#, 16#0668#, Regs.HUBP_Stride);
      MMIO.Write_Reg (DMU_Base_2, Regs.HUBP_Reg (1, 16#066C#), MMIO.Read_Reg (DMU_Base_2, 16#066C#));

      --  Keep Pipe 1 flip IRQ masked (Pipe 0 remains sole VSync flip IRQ source).
      MMIO.Write_Reg (DMU_Base_2, Regs.HUBP_Reg (1, Regs.HUBPREQ0_SURFACE_FLIP_INT), 0);
      Flip0_Ctl := MMIO.Read_Reg (DMU_Base_2, Regs.HUBP_Reg (0, Regs.HUBPREQ0_FLIP_CONTROL));
      MMIO.Write_Reg (DMU_Base_2, Regs.HUBP_Reg (1, Regs.HUBPREQ0_FLIP_CONTROL),
                      Flip0_Ctl and not (Regs.FLIP_UPDATE_LOCK_Bit or 16#0000_0002#));

      --  Keep HUBP1 blanked until Program_ODM_Combine_2 writes address + MPCC1 + OPTC0
      --  under OTG0_MASTER_UPDATE_LOCK (dcn20_hwseq.c:1919-1922); bind VTG_SEL = 0 (OTG0).
      HUBP0_Ctl := MMIO.Read_Reg (DMU_Base_2, Regs.HUBP0_DCHUBP_CNTL);
      MMIO.Write_Reg (DMU_Base_2, Regs.HUBP_Reg (1, Regs.HUBP0_DCHUBP_CNTL),
                      (HUBP0_Ctl and not (16#0000_0004# or MS.HUBP_VTG_Sel_Mask or MS.HUBP_Unbounded_Req_Bit))
                      or Regs.HUBP_BLANK_EN_Bit);

      Copy_Range (DMU_Base_2, 16#0CCF#, 16#0CEE#, Regs.CNVC_CUR_Stride);
      Copy_Range (DMU_Base_2, 16#0CFB#, 16#0D15#, Regs.CNVC_CUR_Stride);
      MMIO.Write_Reg (DMU_Base_2, MS.DPP_Reg (1, 16#0D19#), MMIO.Read_Reg (DMU_Base_2, 16#0D19#));
      Copy_Range (DMU_Base_2, 16#0D20#, 16#0D24#, Regs.CNVC_CUR_Stride);

      --  Clone FMT0 (0x183C..0x1849), ensure DPG1 is in video mode (0), and clone OPPBUF0.
      Copy_Range (DMU_Base_2, 16#183C#, 16#1849#, MS.OPP_Stride);
      MMIO.Write_Reg (DMU_Base_2, MS.OPP_Reg (1, MS.Reg_DPG0_CONTROL), 0);
      Copy_Range (DMU_Base_2, 16#1884#, 16#1886#, MS.OPP_Stride);
      MMIO.Write_Reg (DMU_Base_2, MS.OPP_Reg (1, 16#1889#), MMIO.Read_Reg (DMU_Base_2, 16#1889#));
   end Clone_Pipe0_Config_To_Pipe1;

   procedure Program_ODM_Combine_2
     (Width      : Positive;
      Height     : Positive;
      HUBP_Pitch : Unsigned_32;
      OTG        : MS.OTG_Timing_Regs)
   is
      ODM       : constant MS.ODM_Combine_2_Plan := MS.Build_ODM_Combine_2_Plan (Width, Height);
      Lock_Reg  : constant Unsigned_32 := Regs.OTG_Reg (0, MS.Reg_OTG0_MASTER_UPDATE_LOCK);
      HUBP0_Ctl : Unsigned_32;
      OPP0_Buf  : Unsigned_32;
      OPP1_Buf  : Unsigned_32;
      MPCC0_Ctl : Unsigned_32;
      Live_MC   : constant Unsigned_64 :=
        (if Flip_State.Ready and then Flip_State.Has_Shown
         then FQ.Slot_MC_Address (FB_MC_Base, Flip_State.Shown)
         else Unsigned_64 (MMIO.Read_Reg (DMU_Base_2, Regs.HUBPREQ0_PRIMARY_SURF_ADDR))
              or Shift_Left (Unsigned_64 (MMIO.Read_Reg (DMU_Base_2, Regs.HUBPREQ0_PRIMARY_SURF_ADDR_HI) and 16#FFFF#), 32));
   begin
      Power_On_Pipe1_Domains;

      --  Ensure OPTC ODM combine memories are powered on (dcn31_hwseq.c:88).
      MMIO.Write_Reg (DMU_Base_2, MS.Reg_ODM_MEM_PWR_CTRL, 0);
      MMIO.Write_Reg (DMU_Base_2, MS.Reg_ODM_MEM_PWR_CTRL3, 0);

      --  Split DCN 3.1.5 384 KiB (6-segment) DET evenly: shrink DET0 to 3 segments
      --  and wait for DET0_SIZE_CURRENT to drop to 3 BEFORE growing DET1 to 3
      --  (dcn31_hubbub.c:84-121: DET0 + DET1 must never exceed 6 segments).
      MMIO.Write_Reg (DMU_Base_2, MS.Reg_DCHUBBUB_DET0_CTRL, 3);
      declare
         DET_Deadline : constant Unsigned_64 := Now_Ms + 30;
      begin
         while Shift_Right
           (MMIO.Read_Reg (DMU_Base_2, MS.Reg_DCHUBBUB_DET0_CTRL) and MS.DET_Size_Current_Mask,
            MS.DET_Size_Current_Shift) /= 3
           and then Now_Ms < DET_Deadline
         loop
            null;
         end loop;
      end;
      MMIO.Write_Reg (DMU_Base_2, MS.Reg_DCHUBBUB_DET1_CTRL, 3);

      Clone_Pipe0_Config_To_Pipe1;
      Program_Cursor_Attributes_On_Pipe (1);
      Cursor_Shown_Pipe1 := False;

      --  Atomically switch OTG0 + HUBP0/1 + DSCL0/1 + MPCC0/1 + OPP0/1 + OPTC0 to ODM 2:1.
      MMIO.Write_Reg (DMU_Base_2, Lock_Reg, MS.OTG_LOCK_BIT);

      HUBP0_Ctl := MMIO.Read_Reg (DMU_Base_2, Regs.HUBP0_DCHUBP_CNTL);
      MMIO.Write_Reg (DMU_Base_2, Regs.HUBP0_DCHUBP_CNTL,
                      HUBP0_Ctl and not (Regs.HUBP_BLANK_EN_Bit or MS.HUBP_Unbounded_Req_Bit));

      --  HUBP0 (left half 0..Half-1) & HUBP1 (right half Half..Width-1) share the same VRAM buffer
      --  and Display-DCC metadata surface when active.
      declare
         Eff_Pitch : constant Unsigned_32 := Effective_HUBP_Pitch (0, HUBP_Pitch);
      begin
         MMIO.Write_Reg (DMU_Base_2, Regs.HUBP_Reg (0, Regs.HUBPREQ0_SURFACE_PITCH), Eff_Pitch);
         MMIO.Write_Reg (DMU_Base_2, Regs.HUBP_Reg (0, MS.Reg_HUBP0_PRI_VIEWPORT_START), ODM.HUBP0_Start);
         MMIO.Write_Reg (DMU_Base_2, Regs.HUBP_Reg (0, MS.Reg_HUBP0_PRI_VIEWPORT_DIM), ODM.HUBP0_Dim);
         MMIO.Write_Reg (DMU_Base_2, Regs.HUBP_Reg (1, Regs.HUBPREQ0_SURFACE_PITCH), Eff_Pitch);
         MMIO.Write_Reg (DMU_Base_2, Regs.HUBP_Reg (1, MS.Reg_HUBP0_PRI_VIEWPORT_START), ODM.HUBP1_Start);
         MMIO.Write_Reg (DMU_Base_2, Regs.HUBP_Reg (1, MS.Reg_HUBP0_PRI_VIEWPORT_DIM), ODM.HUBP1_Dim);
         if Active_Scanout_DCC then
            MMIO.Write_Reg (DMU_Base_2, Regs.HUBP_Reg (1, Regs.HUBPREQ0_PRIMARY_META_ADDR_HI),
                            MMIO.Read_Reg (DMU_Base_2, Regs.HUBP_Reg (0, Regs.HUBPREQ0_PRIMARY_META_ADDR_HI)));
            MMIO.Write_Reg (DMU_Base_2, Regs.HUBP_Reg (1, Regs.HUBPREQ0_PRIMARY_META_ADDR),
                            MMIO.Read_Reg (DMU_Base_2, Regs.HUBP_Reg (0, Regs.HUBPREQ0_PRIMARY_META_ADDR)));
         end if;
      end;
      MMIO.Write_Reg (DMU_Base_2, Regs.HUBP_Reg (1, Regs.HUBPREQ0_PRIMARY_SURF_ADDR_HI),
                      Unsigned_32 (Shift_Right (Live_MC, 32) and 16#FFFF#));
      MMIO.Write_Reg (DMU_Base_2, Regs.HUBP_Reg (1, Regs.HUBPREQ0_PRIMARY_SURF_ADDR),
                      Unsigned_32 (Live_MC and 16#FFFF_FFFF#));
      --  Unblank HUBP1 after writing its surface address (dcn20_hwseq.c:1919-1922) with VTG_SEL = 0.
      MMIO.Write_Reg (DMU_Base_2, Regs.HUBP_Reg (1, Regs.HUBP0_DCHUBP_CNTL),
                      HUBP0_Ctl and not (Regs.HUBP_BLANK_EN_Bit or 16#0000_0004#
                                         or MS.HUBP_VTG_Sel_Mask or MS.HUBP_Unbounded_Req_Bit));

      --  DSCL0 & DSCL1 manual half-width output (dcn10_dpp_dscl.c:637-656).
      for P in Regs.Pipe_Index range 0 .. 1 loop
         MMIO.Write_Reg (DMU_Base_2, MS.DPP_Reg (P, MS.Reg_DSCL0_AUTOCAL), 0);
         MMIO.Write_Reg (DMU_Base_2, MS.DPP_Reg (P, MS.Reg_DSCL0_CONTROL), 0);
         MMIO.Write_Reg (DMU_Base_2, MS.DPP_Reg (P, MS.Reg_DSCL0_RECOUT_START), 0);
         MMIO.Write_Reg (DMU_Base_2, MS.DPP_Reg (P, MS.Reg_DSCL0_RECOUT_SIZE), ODM.DSCL_Recout_Size);
         MMIO.Write_Reg (DMU_Base_2, MS.DPP_Reg (P, MS.Reg_DSCL0_MPC_SIZE), ODM.DSCL_MPC_Size);
      end loop;

      --  OPPBUF0 & OPPBUF1 active width = Half_Width.
      OPP0_Buf := MMIO.Read_Reg (DMU_Base_2, MS.OPP_Reg (0, MS.Reg_OPPBUF0_CONTROL));
      MMIO.Write_Reg (DMU_Base_2, MS.OPP_Reg (0, MS.Reg_OPPBUF0_CONTROL),
                      (OPP0_Buf and not MS.OPPBUF_Active_Width_Mask) or Unsigned_32 (ODM.Half_Width));
      OPP1_Buf := MMIO.Read_Reg (DMU_Base_2, MS.OPP_Reg (1, MS.Reg_OPPBUF0_CONTROL));
      MMIO.Write_Reg (DMU_Base_2, MS.OPP_Reg (1, MS.Reg_OPPBUF0_CONTROL),
                      (OPP1_Buf and not MS.OPPBUF_Active_Width_Mask) or Unsigned_32 (ODM.Half_Width));

      --  MPCC0 -> OPP0 and MPCC1 -> OPP1 (dcn10_mpc.c:218-228, dcn20_mpc.c:64-66, dcn30_mpc.c:124-126).
      --  MPCC_UPDATE_LOCK_SEL must match tree->opp_id (0 / 1) and MPCC1 gains must be cloned
      --  from MPCC0 (otherwise MPCC1 never latches or multiplies pixels by 0).
      MPCC0_Ctl := MMIO.Read_Reg (DMU_Base_3, MS.MPCC_Reg (0, MS.Reg_MPCC0_CONTROL));
      MMIO.Write_Reg (DMU_Base_3, MS.MPCC_Reg (0, MS.Reg_MPCC0_TOP_SEL), 0);
      MMIO.Write_Reg (DMU_Base_3, MS.MPCC_Reg (0, MS.Reg_MPCC0_BOT_SEL), 16#0000_000F#);
      MMIO.Write_Reg (DMU_Base_3, MS.MPCC_Reg (0, MS.Reg_MPCC0_OPP_ID), 0);
      MMIO.Write_Reg (DMU_Base_3, MS.MPCC_Reg (0, MS.Reg_MPCC0_UPDATE_LOCK_SEL), 0);
      MMIO.Write_Reg (DMU_Base_3, MS.MPCC_Reg (1, MS.Reg_MPCC0_MEM_PWR_CTRL), 0);
      MMIO.Write_Reg (DMU_Base_3, MS.MPCC_Reg (1, MS.Reg_MPCC0_TOP_SEL), 1);
      MMIO.Write_Reg (DMU_Base_3, MS.MPCC_Reg (1, MS.Reg_MPCC0_BOT_SEL), 16#0000_000F#);
      MMIO.Write_Reg (DMU_Base_3, MS.MPCC_Reg (1, MS.Reg_MPCC0_OPP_ID), 1);
      MMIO.Write_Reg (DMU_Base_3, MS.MPCC_Reg (1, MS.Reg_MPCC0_CONTROL), MPCC0_Ctl);
      MMIO.Write_Reg (DMU_Base_3, MS.MPCC_Reg (1, MS.Reg_MPCC0_SM_CONTROL),
                      MMIO.Read_Reg (DMU_Base_3, MS.Reg_MPCC0_SM_CONTROL));
      MMIO.Write_Reg (DMU_Base_3, MS.MPCC_Reg (1, MS.Reg_MPCC0_TOP_GAIN),
                      MMIO.Read_Reg (DMU_Base_3, MS.Reg_MPCC0_TOP_GAIN));
      MMIO.Write_Reg (DMU_Base_3, MS.MPCC_Reg (1, MS.Reg_MPCC0_BOT_GAIN_INSIDE),
                      MMIO.Read_Reg (DMU_Base_3, MS.Reg_MPCC0_BOT_GAIN_INSIDE));
      MMIO.Write_Reg (DMU_Base_3, MS.MPCC_Reg (1, MS.Reg_MPCC0_BOT_GAIN_OUTSIDE),
                      MMIO.Read_Reg (DMU_Base_3, MS.Reg_MPCC0_BOT_GAIN_OUTSIDE));
      MMIO.Write_Reg (DMU_Base_3, MS.MPCC_Reg (1, MS.Reg_MPCC0_UPDATE_LOCK_SEL), 1);
      MMIO.Write_Reg (DMU_Base_3, MS.Reg_MPC_OUT0_MUX, ODM.MPC_Out0_Mux);
      MMIO.Write_Reg (DMU_Base_3, MS.Reg_MPC_OUT1_MUX, ODM.MPC_Out1_Mux);

      --  Propagate DCHUBBUB watermarks to newly powered HUBP1 (hubbub1_wm_change_req_wa).
      declare
         WM_Ctl : constant Unsigned_32 := MMIO.Read_Reg (DMU_Base_2, MS.Reg_DCHUBBUB_ARB_WM_CHG_CNTL);
      begin
         MMIO.Write_Reg (DMU_Base_2, MS.Reg_DCHUBBUB_ARB_WM_CHG_CNTL,
                         WM_Ctl and not MS.WM_Change_Request_Bit);
         MMIO.Write_Reg (DMU_Base_2, MS.Reg_DCHUBBUB_ARB_WM_CHG_CNTL,
                         WM_Ctl or MS.WM_Change_Request_Bit);
      end;

      --  OPTC0 ODM 2:1 combine + 2px/clk H timing divide (optc3_set_odm_combine).
      MMIO.Write_Reg (DMU_Base_2, MS.Reg_OPTC0_MEMORY_CONFIG, ODM.OPTC_Mem_Sel);
      MMIO.Write_Reg (DMU_Base_2, MS.Reg_OPTC0_DATA_SOURCE_SELECT, ODM.OPTC_Data_Src);
      MMIO.Write_Reg (DMU_Base_2, MS.Reg_OPTC0_WIDTH_CONTROL, ODM.OPTC_Width_Ctrl);
      MMIO.Write_Reg (DMU_Base_2, MS.Reg_OTG0_H_TIMING_CNTL, ODM.OTG_H_Timing_Div);

      --  OTG0 timings (120Hz raster).
      MMIO.Write_Reg (DMU_Base_2, Regs.OTG_Reg (0, Regs.OTG0_H_TOTAL), OTG.H_Total);
      MMIO.Write_Reg (DMU_Base_2, Regs.OTG_Reg (0, Regs.OTG0_H_BLANK_START_END), OTG.H_Blank);
      MMIO.Write_Reg (DMU_Base_2, Regs.OTG_Reg (0, MS.Reg_OTG0_H_SYNC_A), OTG.H_Sync);
      MMIO.Write_Reg (DMU_Base_2, Regs.OTG_Reg (0, MS.Reg_OTG0_H_SYNC_A_CNTL), OTG.H_Sync_Cntl);
      MMIO.Write_Reg (DMU_Base_2, Regs.OTG_Reg (0, Regs.OTG0_V_TOTAL), OTG.V_Total);
      MMIO.Write_Reg (DMU_Base_2, Regs.OTG_Reg (0, MS.Reg_OTG0_V_TOTAL_MIN), OTG.V_Total_Min);
      MMIO.Write_Reg (DMU_Base_2, Regs.OTG_Reg (0, MS.Reg_OTG0_V_TOTAL_MAX), OTG.V_Total_Max);
      MMIO.Write_Reg (DMU_Base_2, Regs.OTG_Reg (0, MS.Reg_OTG0_V_TOTAL_CONTROL), 0);
      MMIO.Write_Reg (DMU_Base_2, Regs.OTG_Reg (0, Regs.OTG0_V_BLANK_START_END), OTG.V_Blank);
      MMIO.Write_Reg (DMU_Base_2, Regs.OTG_Reg (0, MS.Reg_OTG0_V_SYNC_A), OTG.V_Sync);
      MMIO.Write_Reg (DMU_Base_2, Regs.OTG_Reg (0, MS.Reg_OTG0_V_SYNC_A_CNTL), OTG.V_Sync_Cntl);

      MMIO.Write_Reg (DMU_Base_2, Lock_Reg, 0);
      Active_ODM_Segments := 2;
      if Cursor_Ready then
         Set_Cursor_Position (Cursor_Last_X, Cursor_Last_Y, Cursor_Last_Enable);
      end if;
   end Program_ODM_Combine_2;

   procedure Teardown_ODM_Combine_2 (Snap : Link_Snapshot) is
      Lock_Reg : constant Unsigned_32 := Regs.OTG_Reg (0, MS.Reg_OTG0_MASTER_UPDATE_LOCK);
   begin
      if Active_ODM_Segments = 1 then
         return;
      end if;

      --  Disable Pipe 1 cursor and blank HUBP1.
      MMIO.Write_Reg (DMU_Base_2, Regs.HUBP_Reg (1, Regs.CURSOR0_0_CONTROL),
                      Regs.Encode_HUBP_Cursor_Control (Enable => False));
      MMIO.Write_Reg (DMU_Base_2, Regs.CNVC_Cur_Reg (1),
                      Regs.Encode_CNVC_Cursor_Control (Enable => False));
      Cursor_Shown_Pipe1 := False;

      MMIO.Write_Reg (DMU_Base_2, Lock_Reg, MS.OTG_LOCK_BIT);
      MMIO.Write_Reg (DMU_Base_2, Regs.HUBP_Reg (1, Regs.HUBP0_DCHUBP_CNTL),
                      MMIO.Read_Reg (DMU_Base_2, Regs.HUBP_Reg (1, Regs.HUBP0_DCHUBP_CNTL))
                      or Regs.HUBP_BLANK_EN_Bit);
      MMIO.Write_Reg (DMU_Base_3, MS.MPCC_Reg (1, MS.Reg_MPCC0_TOP_SEL), 16#0000_000F#);
      MMIO.Write_Reg (DMU_Base_3, MS.MPCC_Reg (1, MS.Reg_MPCC0_OPP_ID), 16#0000_000F#);
      MMIO.Write_Reg (DMU_Base_3, MS.Reg_MPC_OUT1_MUX, 16#0000_000F#);
      if Snap.Valid then
         MMIO.Write_Reg (DMU_Base_3, MS.Reg_MPC_OUT0_MUX, Snap.MPC_OUT0_Mux);
         MMIO.Write_Reg (DMU_Base_2, MS.Reg_OPTC0_DATA_SOURCE_SELECT, Snap.ODM_Data_Src);
         MMIO.Write_Reg (DMU_Base_2, MS.Reg_OPTC0_WIDTH_CONTROL, Snap.ODM_Width);
         MMIO.Write_Reg (DMU_Base_2, MS.Reg_OPTC0_MEMORY_CONFIG, Snap.ODM_Mem_Cfg);
         MMIO.Write_Reg (DMU_Base_2, MS.Reg_ODM_MEM_PWR_CTRL, Snap.ODM_Mem_Pwr);
         MMIO.Write_Reg (DMU_Base_2, MS.Reg_ODM_MEM_PWR_CTRL3, Snap.ODM_Mem_Pwr3);
         MMIO.Write_Reg (DMU_Base_2, MS.Reg_OTG0_H_TIMING_CNTL, Snap.OTG_H_Timing_Cntl);
         MMIO.Write_Reg (DMU_Base_2, MS.Reg_DSCL0_RECOUT_SIZE, Snap.DSCL0_Recout_Size);
         MMIO.Write_Reg (DMU_Base_2, MS.Reg_DSCL0_MPC_SIZE, Snap.DSCL0_MPC_Size);
         MMIO.Write_Reg (DMU_Base_2, MS.Reg_OPPBUF0_CONTROL, Snap.OPPBUF0_Cntl);
         MMIO.Write_Reg (DMU_Base_2, Regs.HUBP0_DCHUBP_CNTL, Snap.HUBP0_Cntl);
         MMIO.Write_Reg (DMU_Base_2, MS.Reg_DCHUBBUB_DET1_CTRL, Snap.DET1_Cntl);
         MMIO.Write_Reg (DMU_Base_2, MS.Reg_DCHUBBUB_DET0_CTRL, Snap.DET0_Cntl);
      else
         MMIO.Write_Reg (DMU_Base_2, MS.Reg_OPTC0_DATA_SOURCE_SELECT, 16#FFF0_0000#);
         MMIO.Write_Reg (DMU_Base_2, MS.Reg_OPTC0_MEMORY_CONFIG, 0);
         MMIO.Write_Reg (DMU_Base_2, MS.Reg_OTG0_H_TIMING_CNTL, 0);
      end if;
      MMIO.Write_Reg (DMU_Base_2, Lock_Reg, 0);
      Active_ODM_Segments := 1;
      if Cursor_Ready then
         Set_Cursor_Position (Cursor_Last_X, Cursor_Last_Y, Cursor_Last_Enable);
      end if;
   end Teardown_ODM_Combine_2;

   function Submit_DMCUB_Cmd (Cmd : DMC.DMUB_Cmd_Words) return Boolean;

   function Execute_SCDC_FRL_Training
     (Engine     : DDC.DDC_Index;
      Rate       : Cat.FRL_Rate;
      Four_Lanes : Boolean;
      Lane_Gbps  : Natural) return Boolean
   is
      Max_FFE     : constant Unsigned_8 := 3;
      Sink_Ver    : Unsigned_8 := 0;
      Cfg1_Prev   : Unsigned_8 := 0;
      Status0     : Unsigned_8 := 0;
      Update0     : Unsigned_8 := 0;
      Req01       : Unsigned_8 := 0;
      Req23       : Unsigned_8 := 0;
      Current_FFE : Unsigned_8 := 0;
      Last_LTP0   : DMC.FRL_LTP_Code := 0;
      Last_LTP1   : DMC.FRL_LTP_Code := 0;
      Last_LTP2   : DMC.FRL_LTP_Code := 0;
      Last_LTP3   : DMC.FRL_LTP_Code := 0;
      FLT_Ready   : Boolean := False;
      Trained     : Boolean := False;
      FRL_Started : Boolean := False;
      OK_IO       : Boolean;
      Deadline    : Unsigned_64;
      Wait_End    : Unsigned_64;
      Dec         : MS.FRL_LTP_Decoded;
      pragma Unreferenced (OK_IO);
   begin
      if Rate = 0 then
         return False;
      end if;

      --  LTS:1 — Clear any previous FRL_RATE, read SCDC sink version, set source version = 1.
      if Read_SCDC_Byte (Engine, MS.SCDC_Config_1_Reg, Cfg1_Prev) and then (Cfg1_Prev and 16#0F#) /= 0 then
         OK_IO := Write_SCDC_Byte (Engine, MS.SCDC_Config_1_Reg, 0);
         Wait_End := Now_Us + 5_000;
         while Now_Us < Wait_End loop
            null;
         end loop;
      end if;
      if not Read_SCDC_Byte (Engine, MS.SCDC_Sink_Version_Reg, Sink_Ver) or else Sink_Ver = 0 then
         Log ("radeon-gpu: SCDC FRL" & Img (Rate) & " abort: sink_ver=" & Hex (Unsigned_64 (Sink_Ver), 2),
              CuBit.Log_Records.Warning);
         return False;
      end if;
      OK_IO := Write_SCDC_Byte (Engine, MS.SCDC_Source_Version_Reg, 1);

      --  LTS:2 — Poll FLT_READY (SCDC[0x40] bit 6) up to 200 ms.
      Deadline := Now_Ms + 200;
      loop
         if Read_SCDC_Byte (Engine, MS.SCDC_Status_Flags_0_Reg, Status0)
           and then (Status0 and MS.SCDC_Status_FLT_Ready_Bit) /= 0
         then
            FLT_Ready := True;
            exit;
         end if;
         exit when Now_Ms >= Deadline;
         Wait_End := Now_Us + 2_000;
         while Now_Us < Wait_End loop
            null;
         end loop;
      end loop;

      if not FLT_Ready then
         Log ("radeon-gpu: SCDC FRL" & Img (Rate) & " timeout waiting FLT_READY status0=" &
              Hex (Unsigned_64 (Status0), 2), CuBit.Log_Records.Warning);
         return False;
      end if;

      --  Clear any stale FLT_UPDATE flag. Keep ComboPHY UNIPHYA's VBIOS-calibrated
      --  HDMI 2.1 FRL TX drive from ATOM_TX_Action_Enable (do not clobber it with
      --  Setup_VSEMPH(0) before training); only step TxFFE if sink requests LTP_Next_FFE.
      if Read_SCDC_Byte (Engine, MS.SCDC_Update_0_Reg, Update0)
        and then (Update0 and MS.SCDC_Update_FLT_Update_Bit) /= 0
      then
         OK_IO := Write_SCDC_Byte (Engine, MS.SCDC_Update_0_Reg, MS.SCDC_Update_FLT_Update_Bit);
      end if;

      --  Write SCDC[0x31] CONFIG_1 = FRL_RATE | (Max_FFE << 4) to start LTS:3.
      OK_IO := Write_SCDC_Byte
        (Engine, MS.SCDC_Config_1_Reg, MS.Encode_SCDC_Config_1 (Rate, Natural (Max_FFE)));

      --  LTS:3 — Poll FLT_UPDATE up to 250 ms; service LTP_REQ (SCDC[0x41..0x42]) & TxFFE.
      Deadline := Now_Ms + 250;
      loop
         if Read_SCDC_Byte (Engine, MS.SCDC_Update_0_Reg, Update0)
           and then (Update0 and MS.SCDC_Update_FLT_Update_Bit) /= 0
         then
            OK_IO := Read_SCDC_Byte (Engine, MS.SCDC_LTP_Req_01_Reg, Req01);
            OK_IO := Read_SCDC_Byte (Engine, MS.SCDC_LTP_Req_23_Reg, Req23);
            OK_IO := Write_SCDC_Byte (Engine, MS.SCDC_Update_0_Reg, MS.SCDC_Update_FLT_Update_Bit);

            Dec := MS.Decode_FRL_LTP_Requests (Req01, Req23, Four_Lanes);
            case Dec.Action is
               when MS.LTP_Passed =>
                  Trained := True;
                  exit;
               when MS.LTP_Lower_Rate =>
                  Log ("radeon-gpu: SCDC FRL" & Img (Rate) & " sink requested lower rate ltp=" &
                       Hex (Unsigned_64 (Req01), 2) & "/" & Hex (Unsigned_64 (Req23), 2),
                       CuBit.Log_Records.Warning);
                  exit;
               when MS.LTP_Next_FFE =>
                  Current_FFE := (if Current_FFE < Max_FFE then Current_FFE + 1 else 0);
                  OK_IO := Submit_DMCUB_Cmd
                    (DMC.Build_DIG_Transmitter_Cmd
                       (Action => DMC.ATOM_TX_Action_Setup_VSEMPH, Transmitter => 0,
                        Lane_Count => (if Four_Lanes then 4 else 3), Link_Gbps => Lane_Gbps,
                        FRL_Mode => True, HPD_Sel => 1, DIG_FE_Mask => 0,
                        TxFFE_Level => Current_FFE));
                  MMIO.Write_Reg
                    (DMU_Base_3, DMC.Reg_HDMI_FRL_ENC_CONFIG,
                     DMC.Encode_HDMI_FRL_Enc_Config
                       (Four_Lanes, Training_En => True,
                        LTP0 => Last_LTP0, LTP1 => Last_LTP1,
                        LTP2 => Last_LTP2, LTP3 => Last_LTP3));
               when MS.LTP_Update_Pattern =>
                  Last_LTP0 := Dec.HW_LTP0;
                  Last_LTP1 := Dec.HW_LTP1;
                  Last_LTP2 := Dec.HW_LTP2;
                  Last_LTP3 := Dec.HW_LTP3;
                  MMIO.Write_Reg
                    (DMU_Base_3, DMC.Reg_HDMI_FRL_ENC_CONFIG,
                     DMC.Encode_HDMI_FRL_Enc_Config
                       (Four_Lanes, Training_En => True,
                        LTP0 => Last_LTP0, LTP1 => Last_LTP1,
                        LTP2 => Last_LTP2, LTP3 => Last_LTP3));
               when MS.LTP_No_Change =>
                  null;
            end case;
         end if;
         exit when Now_Ms >= Deadline;
         Wait_End := Now_Us + 2_000;
         while Now_Us < Wait_End loop
            null;
         end loop;
      end loop;

      if not Trained then
         OK_IO := Write_SCDC_Byte (Engine, MS.SCDC_Config_1_Reg, 0);
         Log ("radeon-gpu: SCDC FRL" & Img (Rate) & " training FAILED status0=" &
              Hex (Unsigned_64 (Status0), 2) & " upd0=" & Hex (Unsigned_64 (Update0), 2) &
              " ltp=" & Hex (Unsigned_64 (Req01), 2) & "/" & Hex (Unsigned_64 (Req23), 2) &
              " ffe=" & Img (Natural (Current_FFE)), CuBit.Log_Records.Warning);
         return False;
      end if;

      --  LTS:P — Switch HPO FRL link encoder from training patterns to active FRL packets,
      --  keeping RC compression enabled (Linux default; apply_vsdb_rcc_wa is only for
      --  quirked sinks), then poll SCDC[0x10] FRL_START (bit 4) up to 200 ms and clear it.
      MMIO.Write_Reg (DMU_Base_3, DMC.Reg_HDMI_FRL_ENC_CONFIG,
                      DMC.Encode_HDMI_FRL_Enc_Config (Four_Lanes, Training_En => False));
      declare
         F2 : constant Unsigned_32 := MMIO.Read_Reg (DMU_Base_3, DMC.Reg_HDMI_FRL_ENC_CONFIG2);
      begin
         MMIO.Write_Reg (DMU_Base_3, DMC.Reg_HDMI_FRL_ENC_CONFIG2,
                         F2 and not DMC.HDMI_FRL_RC_Compress_Dis_Bit);
      end;

      Deadline := Now_Ms + 200;
      loop
         if Read_SCDC_Byte (Engine, MS.SCDC_Update_0_Reg, Update0) then
            if (Update0 and MS.SCDC_Update_FRL_Start_Bit) /= 0 then
               OK_IO := Write_SCDC_Byte (Engine, MS.SCDC_Update_0_Reg, MS.SCDC_Update_FRL_Start_Bit);
               FRL_Started := True;
               exit;
            elsif (Update0 and MS.SCDC_Update_FLT_Update_Bit) /= 0 then
               OK_IO := Write_SCDC_Byte (Engine, MS.SCDC_Update_0_Reg, MS.SCDC_Update_FLT_Update_Bit);
               exit;
            end if;
         end if;
         exit when Now_Ms >= Deadline;
         Wait_End := Now_Us + 2_000;
         while Now_Us < Wait_End loop
            null;
         end loop;
      end loop;

      OK_IO := Read_SCDC_Byte (Engine, MS.SCDC_Status_Flags_0_Reg, Status0);
      Log ("radeon-gpu: SCDC FRL" & Img (Rate) & " training PASSED frl_start=" &
           Boolean'Image (FRL_Started) &
           " ffe=" & Img (Natural (Current_FFE)) &
           " status0=" & Hex (Unsigned_64 (Status0), 2) &
           " upd0=" & Hex (Unsigned_64 (Update0), 2));
      return True;
   end Execute_SCDC_FRL_Training;

   function Submit_DMCUB_Cmd (Cmd : DMC.DMUB_Cmd_Words) return Boolean is
      Write_Off : Unsigned_32;
      New_WPTR  : Unsigned_32;
      HW_RPTR   : Unsigned_32;
      Valid_HW  : Boolean := False;
      Deadline  : Unsigned_64;
   begin
      if not DMCUB_DAL_Ready or else not VRAM_Mapped then
         return False;
      end if;
      HW_RPTR := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DMCUB_INBOX1_RPTR);
      DMC.Sync_Inbox1_RPTR (DMCUB_Inbox1, HW_RPTR, Valid_HW);
      if not Valid_HW or else not DMC.Ring_Has_Space (DMCUB_Inbox1) then
         return False;
      end if;
      DMC.Enqueue_Inbox1 (DMCUB_Inbox1, Write_Off, New_WPTR);
      for I in Cmd'Range loop
         MMIO.Write_VRAM_U32
           (FQ.DMCUB_CW4_Off + Unsigned_64 (Write_Off) + Unsigned_64 (I) * 4, Cmd (I));
      end loop;
      Flush_HDP_Write;
      MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DMCUB_INBOX1_WPTR, New_WPTR);

      Deadline := Now_Ms + 50;
      loop
         HW_RPTR := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DMCUB_INBOX1_RPTR);
         if HW_RPTR = New_WPTR then
            DMC.Sync_Inbox1_RPTR (DMCUB_Inbox1, HW_RPTR, Valid_HW);
            return True;
         end if;
         exit when Now_Ms >= Deadline;
      end loop;
      return False;
   end Submit_DMCUB_Cmd;

   --  Blank the active HDMI transmitter/link encoder cleanly on monitor
   --  disconnect, DPMS Power_Off, or before FRL/TMDS re-training, while
   --  leaving OTG0's internal clock alive so compositor VSync flips never stall.
   procedure Blank_Active_HDMI_TX is
      F0      : Unsigned_32;
      TB      : Unsigned_32;
      GC      : Unsigned_32;
      BE_En   : Unsigned_32;
      Ignored : Boolean;
      pragma Unreferenced (Ignored);
   begin
      if Active_Transport = MS.HDMI_FRL then
         F0 := MMIO.Read_Reg (DMU_Base_3, DMC.Reg_HDMI_STREAM_ENC_FIFO_CTRL0);
         MMIO.Write_Reg (DMU_Base_3, DMC.Reg_HDMI_STREAM_ENC_FIFO_CTRL0,
                         F0 and not (DMC.HDMI_FIFO_Enable_Bit or 16#0000_3000#));
         TB := MMIO.Read_Reg (DMU_Base_3, DMC.Reg_HDMI_TB_ENC_CONTROL);
         MMIO.Write_Reg (DMU_Base_3, DMC.Reg_HDMI_TB_ENC_CONTROL,
                         TB and not DMC.HDMI_TB_Enc_En_Bit);
         MMIO.Write_Reg (DMU_Base_3, DMC.Reg_HDMI_FRL_ENC_CONFIG, 16#0000_0002#);
         MMIO.Write_Reg (DMU_Base_3, DMC.Reg_HDMI_LINK_ENC_CONTROL, 0);
      else
         GC := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DIG0_HDMI_GC);
         MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DIG0_HDMI_GC, GC or DMC.HDMI_GC_AVMute_Bit);
         BE_En := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DIG0_BE_EN_CNTL);
         MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DIG0_BE_EN_CNTL, BE_En and not DMC.DIG_BE_Enable_Bit);
      end if;

      --  Reset sink SCDC FRL/TMDS link config before turning off ComboPHY lanes
      --  so monitors and KVM switches enter DPMS standby cleanly without stale
      --  FRL state (harmless NACK if cable was already physically unplugged).
      Ignored := Write_SCDC_Byte (Active_DDC, MS.SCDC_Config_1_Reg, 0);
      Ignored := Write_SCDC_Byte (Active_DDC, MS.SCDC_TMDS_Config_Reg, 0);

      if DMCUB_DAL_Ready then
         Ignored := Submit_DMCUB_Cmd
           (DMC.Build_DIG_Transmitter_Cmd
              (Action => DMC.ATOM_TX_Action_Disable, Transmitter => 0,
               Lane_Count => 4, Link_Gbps => 0, FRL_Mode => False,
               SymClk_10kHz => 0, HPD_Sel => 1, DIG_FE_Mask => 0));
      end if;
   end Blank_Active_HDMI_TX;

   function Program_HDMI_FRL_Link
     (Pipe : Regs.Pipe_Index;
      Plan : MS.Mode_Plan;
      T    : EDID.Timing) return Boolean
   is
      FRL_Plan    : constant DMC.HPO_FRL_Link_Plan :=
        DMC.Build_HPO_FRL_Plan (Plan.FRL_Rate, Pipe);
      Disp_MHz    : Unsigned_32 := 0;
      Dpp_MHz     : Unsigned_32 := 0;
      Dtb_Resp    : Unsigned_32 := 0;
      Dtb_OK      : Boolean := False;
      SMU_OK      : Boolean := False;
      OK          : Boolean := True;
      Trained     : Boolean := False;
      Ref_DTB_kHz : Unsigned_32 := MS.Ref_DTBClk_kHz;
      Req_DTB_kHz : Unsigned_32;
      DTO_Div     : Unsigned_32;
      DTO_Mod     : Unsigned_32;
      DTO_Phase   : Unsigned_32;
      Borrow_Mode : Unsigned_32;
      FIFO_ODM    : Unsigned_32;
      AVI_VIC     : Unsigned_8 := 0;
      Reg_Val     : Unsigned_32;
      Deadline    : Unsigned_64;
      pragma Unreferenced (SMU_OK);
   begin
      if not DMCUB_DAL_Ready or else not FRL_Plan.Valid or else Plan.Use_DSC then
         return False;
      end if;

      --  1. Raise DISPCLK & DPPCLK to >= 600 MHz and enable DTBCLK via VBIOS SMU.
      declare
         Per_Pipe_MHz : constant Unsigned_32 :=
           ((Plan.PixClk_kHz / Unsigned_32 (Plan.ODM_Segments)) + 999) / 1_000;
         Clk_MHz      : constant Unsigned_32 :=
           Unsigned_32'Max (Per_Pipe_MHz + 60, 660);
         Dcf_MHz      : Unsigned_32 := 0;
      begin
         --  Lock memory/fabric P-state (Linux dcn315_clk_mgr.c UNSUPPORTED_DCFCLK = 10000 MHz)
         --  and force-disallow DRAM Self-Refresh/Stutter + P-State change in DCHUBBUB so
         --  GOP's 30Hz watermarks never underflow HUBP0 at 4K@120Hz.
         MMIO.Write_Reg (DMU_Base_2, MS.Reg_DCHUBBUB_ARB_DRAM_STATE_CNTL, 16#0000_0022#);
         SMU_OK := Send_VBIOS_SMU_Msg (PSP.VBIOSSMC_Msg_Set_Hard_Min_Dcfclk, 10_000, Dcf_MHz);
         SMU_OK := Send_VBIOS_SMU_Msg (PSP.VBIOSSMC_Msg_Set_Dispclk_Freq, Clk_MHz, Disp_MHz);
         SMU_OK := Send_VBIOS_SMU_Msg (PSP.VBIOSSMC_Msg_Set_Dppclk_Freq, Clk_MHz, Dpp_MHz);
         Dtb_OK := Send_VBIOS_SMU_Msg (PSP.VBIOSSMC_Msg_Set_Dtbclk, 1, Dtb_Resp);
         if Dtb_OK and then Dtb_Resp >= 200 and then Dtb_Resp <= 1_200 then
            Ref_DTB_kHz := Dtb_Resp * 1_000;
         end if;
      end;

      --  2. If re-training an already active HPO FRL link, blank stream/TB/link
      --     encoders first so HDMISTREAMCLK switching to REFCLK stays clean, then
      --     disable ComboPHY UNIPHYA output & clear legacy TMDS SCDC[0x20].
      if Active_Transport = MS.HDMI_FRL then
         Reg_Val := MMIO.Read_Reg (DMU_Base_3, DMC.Reg_HDMI_STREAM_ENC_FIFO_CTRL0);
         MMIO.Write_Reg (DMU_Base_3, DMC.Reg_HDMI_STREAM_ENC_FIFO_CTRL0,
                         Reg_Val and not (DMC.HDMI_FIFO_Enable_Bit or 16#0000_3000#));
         Reg_Val := MMIO.Read_Reg (DMU_Base_3, DMC.Reg_HDMI_TB_ENC_CONTROL);
         MMIO.Write_Reg (DMU_Base_3, DMC.Reg_HDMI_TB_ENC_CONTROL,
                         Reg_Val and not DMC.HDMI_TB_Enc_En_Bit);
         MMIO.Write_Reg (DMU_Base_3, DMC.Reg_HDMI_FRL_ENC_CONFIG, 16#0000_0002#);
         MMIO.Write_Reg (DMU_Base_3, DMC.Reg_HDMI_LINK_ENC_CONTROL, 0);
      end if;
      OK := Submit_DMCUB_Cmd
        (DMC.Build_DIG_Transmitter_Cmd
           (Action => DMC.ATOM_TX_Action_Disable, Transmitter => 0,
            Lane_Count => 4, Link_Gbps => 0, FRL_Mode => False,
            SymClk_10kHz => 0, HPD_Sel => 1, DIG_FE_Mask => 0));
      declare
         Ignored    : Boolean;
         Settle_End : constant Unsigned_64 := Now_Us + 5_000;
         pragma Unreferenced (Ignored);
      begin
         --  Explicitly clear both SCDC[0x31] (FRL_Rate) and SCDC[0x20]
         --  (TMDS_Config) with a brief settle so KVM switches and waking sinks
         --  reset any stale FRL state machine before training begins.
         Ignored := Write_SCDC_Byte (Active_DDC, MS.SCDC_Config_1_Reg, 0);
         Ignored := Write_SCDC_Byte (Active_DDC, MS.SCDC_TMDS_Config_Reg, 0);
         while Now_Us < Settle_End loop
            null;
         end loop;
      end;

      --  3. Ungate HPO top clocks, enable HPO IO, and route DIO_LINKA -> HPO HDMI0.
      Reg_Val := MMIO.Read_Reg (DMU_Base_3, DMC.Reg_HPO_TOP_CLOCK_CONTROL);
      MMIO.Write_Reg (DMU_Base_3, DMC.Reg_HPO_TOP_CLOCK_CONTROL,
                      Reg_Val or DMC.HPO_Clock_HDMI_Ungate_Mask);
      Reg_Val := MMIO.Read_Reg (DMU_Base_3, DMC.Reg_HPO_TOP_HW_CONTROL);
      MMIO.Write_Reg (DMU_Base_3, DMC.Reg_HPO_TOP_HW_CONTROL, Reg_Val or DMC.HPO_IO_Enable_Bit);

      Reg_Val := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DIO_LINKA_CNTL);
      Reg_Val := (Reg_Val and not (DMC.DIO_Link_Enc_Type_Mask or DMC.DIO_Link_HPO_HDMI_Sel_Mask))
                 or DMC.DIO_Link_Enc_Type_HDMI_FRL;
      MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DIO_LINKA_CNTL, Reg_Val);

      --  4. Enable ComboPHY UNIPHYA in HDMI 2.1 FRL mode (digmode=4, symclk=char/10, HPO=0).
      OK := OK and then Submit_DMCUB_Cmd
        (DMC.Build_DIG_Transmitter_Cmd
           (Action => DMC.ATOM_TX_Action_Enable, Transmitter => 0,
            Lane_Count => (if FRL_Plan.Four_Lanes then 4 else 3),
            Link_Gbps => FRL_Plan.Lane_Gbps, FRL_Mode => True,
            SymClk_10kHz => FRL_Plan.Char_Clock_kHz / 10,
            HPD_Sel => 1, DIG_FE_Mask => 1, HPO_Instance => 0));
      if not OK then
         Log ("radeon-gpu: FRL" & Img (Plan.FRL_Rate) & " DMCUB PHY enable failed",
              CuBit.Log_Records.Warning);
         return False;
      end if;

      --  5. Enable HDMICHARCLK0 (source = PHYPLLA) and PHYASYMCLK force (PHYD18CLK);
      --     keep HDMISTREAMCLK on REFCLK during FRL training (Linux link_dpms.c:2006-2036).
      Reg_Val := MMIO.Read_Reg (DMU_Base_1, DMC.Reg_DCCG_GATE_DISABLE_CNTL4);
      MMIO.Write_Reg (DMU_Base_1, DMC.Reg_DCCG_GATE_DISABLE_CNTL4,
                      Reg_Val or DMC.DCCG4_HDMICHARCLK0_Root_Dis);
      Reg_Val := MMIO.Read_Reg (DMU_Base_1, DMC.Reg_DCCG_GATE_DISABLE_CNTL2);
      MMIO.Write_Reg (DMU_Base_1, DMC.Reg_DCCG_GATE_DISABLE_CNTL2,
                      Reg_Val or DMC.DCCG2_HDMICHARCLK0_Gate_Dis);
      MMIO.Write_Reg (DMU_Base_2, DMC.Reg_HDMICHARCLK0_CLOCK_CNTL, DMC.HDMICHARCLK0_En_Bit);
      MMIO.Write_Reg (DMU_Base_2, DMC.Reg_PHYASYMCLK_CLOCK_CNTL,
                      DMC.PHYASYMCLK_Force_En_Bit or DMC.PHYASYMCLK_Src_PHYD18CLK);
      Reg_Val := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DCCG_GATE_DISABLE_CNTL3);
      MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DCCG_GATE_DISABLE_CNTL3,
                      Reg_Val or DMC.DCCG3_HDMISTREAMCLK0_Gate_Dis);
      MMIO.Write_Reg (DMU_Base_2, DMC.Reg_HDMISTREAMCLK_CNTL, DMC.HDMISTREAMCLK0_DTO_Bypass_Bit);

      --  6. Setup HPO HDMI FRL link encoder (hpo_frl_link_enc3_setup_link_encoder).
      --     Explicitly clear METERBUFFER_MEM_PWR_FORCE (bits 2:1) while setting MEM_PWR_DIS=1
      --     so the FRL meter-buffer SRAM actually powers up out of GOP deep-sleep/shutdown.
      Reg_Val := MMIO.Read_Reg (DMU_Base_3, DMC.Reg_HDMI_FRL_ENC_MEM_CTRL);
      MMIO.Write_Reg (DMU_Base_3, DMC.Reg_HDMI_FRL_ENC_MEM_CTRL,
                      (Reg_Val and not DMC.HDMI_FRL_Mem_Pwr_Force_Mask)
                      or DMC.HDMI_FRL_Mem_Pwr_Dis_Bit);
      Deadline := Now_Ms + 5;
      while (MMIO.Read_Reg (DMU_Base_3, DMC.Reg_HDMI_FRL_ENC_MEM_CTRL)
             and DMC.HDMI_FRL_Mem_Pwr_State_Mask) /= 0
        and then Now_Ms < Deadline
      loop
         null;
      end loop;
      MMIO.Write_Reg (DMU_Base_3, DMC.Reg_HDMI_LINK_ENC_CLK_CTRL, DMC.HDMI_Link_Enc_Clk_En_Bit);
      MMIO.Write_Reg (DMU_Base_3, DMC.Reg_HDMI_FRL_ENC_CONFIG,
                      DMC.Encode_HDMI_FRL_Enc_Config (FRL_Plan.Four_Lanes, Training_En => True));
      MMIO.Write_Reg (DMU_Base_3, DMC.Reg_HDMI_LINK_ENC_CONTROL, DMC.HDMI_Link_Enc_Reset_Bit);
      MMIO.Write_Reg (DMU_Base_3, DMC.Reg_HDMI_LINK_ENC_CONTROL, 0);
      MMIO.Write_Reg (DMU_Base_3, DMC.Reg_HDMI_LINK_ENC_CONTROL, DMC.HDMI_Link_Enc_Enable_Bit);

      --  7. Run full HDMI 2.1 SCDC FRL link training (LTS:1 -> LTS:2 -> LTS:3 -> LTS:P)
      --     with up to 2 attempts.
      for Attempt in 1 .. 2 loop
         Trained := Execute_SCDC_FRL_Training
           (Active_DDC, Plan.FRL_Rate, FRL_Plan.Four_Lanes, FRL_Plan.Lane_Gbps);
         exit when Trained;
      end loop;
      if not Trained then
         return False;
      end if;

      --  8. Program DTBCLK DTO0, switch OTG0 pixel clock source to DTBCLK DTO0, switch
      --     HDMISTREAMCLK from REFCLK -> DTBCLK0 bypass (exact Linux link_dpms.c:2031-2036),
      --     and route OTG0 output mux from DIO -> HPO HDMI FRL (OUT_MUX_HPO_FRL = 1).
      DTO_Div := (if Plan.ODM_Segments = 4 then 2 elsif Plan.ODM_Segments = 2 then 4 else 8);
      Req_DTB_kHz := Plan.PixClk_kHz / Unsigned_32 (Plan.ODM_Segments);
      if Req_DTB_kHz > Ref_DTB_kHz then
         Req_DTB_kHz := Ref_DTB_kHz;
      end if;
      DTO_Mod := Ref_DTB_kHz * 1_000;
      DTO_Phase := Unsigned_32
        ((Unsigned_64 (DTO_Mod) * Unsigned_64 (Req_DTB_kHz) + Unsigned_64 (Ref_DTB_kHz) - 1)
         / Unsigned_64 (Ref_DTB_kHz));

      Reg_Val := MMIO.Read_Reg (DMU_Base_1, DMC.Reg_OTG0_PIXEL_RATE_CNTL);
      Reg_Val := (Reg_Val and not DMC.OTG0_DTBCLK_DTO_Div_Mask) or Shift_Left (DTO_Div, 28);
      MMIO.Write_Reg (DMU_Base_1, DMC.Reg_OTG0_PIXEL_RATE_CNTL, Reg_Val);
      MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DTBCLK_DTO0_MODULO, DTO_Mod);
      MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DTBCLK_DTO0_PHASE, DTO_Phase);
      MMIO.Write_Reg (DMU_Base_1, DMC.Reg_OTG0_PIXEL_RATE_CNTL, Reg_Val or DMC.OTG0_DTBCLK_DTO_En_Bit);
      Deadline := Now_Ms + 10;
      while (MMIO.Read_Reg (DMU_Base_1, DMC.Reg_OTG0_PIXEL_RATE_CNTL)
             and DMC.OTG0_DTBCLK_DTO_Stat_Bit) = 0
        and then Now_Ms < Deadline
      loop
         null;
      end loop;

      Reg_Val := MMIO.Read_Reg (DMU_Base_1, DMC.Reg_OTG0_PIXEL_RATE_CNTL);
      MMIO.Write_Reg (DMU_Base_1, DMC.Reg_OTG0_PIXEL_RATE_CNTL,
                      Reg_Val or DMC.OTG0_Pipe_DTO_Src_Sel_Mask);

      MMIO.Write_Reg (DMU_Base_2, DMC.Reg_HDMISTREAMCLK_CNTL,
                      DMC.HDMISTREAMCLK0_Src_DTBCLK0 or DMC.HDMISTREAMCLK0_DTO_Bypass_Bit);

      Reg_Val := MMIO.Read_Reg (DMU_Base_2, Regs.OTG0_CONTROL);
      MMIO.Write_Reg (DMU_Base_2, Regs.OTG0_CONTROL,
                      (Reg_Val and not MS.OTG_OUT_MUX_Mask) or MS.OTG_OUT_MUX_HPO_FRL);

      --  9. Enable & configure HPO HDMI Stream + Tri-Byte Encoder (hpo_enc3_enable +
      --     hpo_enc3_set_hdmi_stream_attribute). Unblank runs right after OTG/ODM commit.
      --     Explicitly clear BORROWBUFFER_MEM_PWR_FORCE (bits 2:1) while setting MEM_PWR_DIS=1.
      Reg_Val := MMIO.Read_Reg (DMU_Base_3, DMC.Reg_HDMI_TB_ENC_MEM_CTRL);
      MMIO.Write_Reg (DMU_Base_3, DMC.Reg_HDMI_TB_ENC_MEM_CTRL,
                      (Reg_Val and not DMC.HDMI_TB_Mem_Pwr_Force_Mask)
                      or DMC.HDMI_TB_Mem_Pwr_Dis_Bit);
      Deadline := Now_Ms + 5;
      while (MMIO.Read_Reg (DMU_Base_3, DMC.Reg_HDMI_TB_ENC_MEM_CTRL)
             and DMC.HDMI_TB_Mem_Pwr_State_Mask) /= 0
        and then Now_Ms < Deadline
      loop
         null;
      end loop;

      MMIO.Write_Reg (DMU_Base_3, DMC.Reg_HDMI_STREAM_ENC_CLK_CNTL, DMC.HDMI_Stream_Enc_Clk_En_Bit);
      MMIO.Write_Reg (DMU_Base_3, DMC.Reg_HDMI_TB_ENC_CONTROL, DMC.HDMI_TB_Reset_Bit);
      Deadline := Now_Ms + 5;
      while (MMIO.Read_Reg (DMU_Base_3, DMC.Reg_HDMI_TB_ENC_CONTROL)
             and DMC.HDMI_TB_Reset_Done_Bit) = 0
        and then Now_Ms < Deadline
      loop
         null;
      end loop;
      MMIO.Write_Reg (DMU_Base_3, DMC.Reg_HDMI_TB_ENC_CONTROL, 0);

      Reg_Val := MMIO.Read_Reg (DMU_Base_3, DMC.Reg_HDMI_STREAM_ENC_FIFO_CTRL2);
      MMIO.Write_Reg (DMU_Base_3, DMC.Reg_HDMI_STREAM_ENC_FIFO_CTRL2,
                      Reg_Val or DMC.HDMI_FIFO_DB_Disable_Bit);
      Reg_Val := MMIO.Read_Reg (DMU_Base_3, DMC.Reg_HDMI_TB_ENC_DB_CONTROL);
      MMIO.Write_Reg (DMU_Base_3, DMC.Reg_HDMI_TB_ENC_DB_CONTROL,
                      Reg_Val or DMC.HDMI_TB_DB_Disable_Bit);
      MMIO.Write_Reg (DMU_Base_3, DMC.Reg_HDMI_STREAM_ENC_MUX_CNTL, FRL_Plan.Stream_Mux_Reg);

      --  8bpc RGB 4:4:4 uncompressed + FIFO ODM combine mode (0=1seg, 1=2seg, 3=4seg).
      MMIO.Write_Reg (DMU_Base_3, DMC.Reg_HDMI_TB_ENC_PIXEL_FORMAT, 0);
      FIFO_ODM := (if Plan.ODM_Segments = 4 then 3 elsif Plan.ODM_Segments = 2 then 1 else 0);
      MMIO.Write_Reg (DMU_Base_3, DMC.Reg_HDMI_STREAM_ENC_FIFO_CTRL0,
                      Shift_Left (FIFO_ODM, DMC.HDMI_FIFO_ODM_Shift));

      Borrow_Mode := DMC.Compute_FRL_Borrow_Mode (Plan.PixClk_kHz, Plan.FRL_Rate);
      MMIO.Write_Reg (DMU_Base_3, DMC.Reg_HDMI_TB_ENC_H_ACTIVE_BLANK,
                      Unsigned_32 (T.Width) or Shift_Left (Unsigned_32 (T.Horizontal_Blank), 16));
      --  REG_UPDATE HDMI_TB_ENC_MODE.HDMI_BORROW_MODE preserving upper reset bits (e.g. SKIP_FIRST_HBLANK).
      Reg_Val := MMIO.Read_Reg (DMU_Base_3, DMC.Reg_HDMI_TB_ENC_MODE);
      MMIO.Write_Reg (DMU_Base_3, DMC.Reg_HDMI_TB_ENC_MODE,
                      (Reg_Val and not DMC.HDMI_TB_Borrow_Mode_Mask)
                      or (Borrow_Mode and DMC.HDMI_TB_Borrow_Mode_Mask));
      --  REG_UPDATE HDMI_TB_ENC_PACKET_CONTROL.HDMI_MAX_PACKETS_PER_LINE = 1 (matching Linux
      --  dcn30_hpo_frl_stream_encoder.c:274 + dml1_frl_cap_chk.c for 4K@120Hz), preserving
      --  hardware reset MAX_ISLANDS_PER_LINE (forcing >= 1 only if reset was 0).
      FRL_TB_Pkt_Reset := MMIO.Read_Reg (DMU_Base_3, DMC.Reg_HDMI_TB_ENC_PACKET_CONTROL);
      Reg_Val := (FRL_TB_Pkt_Reset and not DMC.HDMI_TB_Max_Pkts_Per_Line_Mask) or 1;
      if (Reg_Val and DMC.HDMI_TB_Max_Islands_Mask) = 0 then
         Reg_Val := Reg_Val or DMC.HDMI_TB_Max_Islands_One;
      end if;
      MMIO.Write_Reg (DMU_Base_3, DMC.Reg_HDMI_TB_ENC_PACKET_CONTROL, Reg_Val);
      MMIO.Write_Reg (DMU_Base_3, DMC.Reg_HDMI_TB_ENC_HC_ACTIVE_BLNK, 0);
      MMIO.Write_Reg (DMU_Base_3, DMC.Reg_HDMI_TB_ENC_VBI_PKT_CTRL1, DMC.HDMI_TB_VBI_GC_Send_Cont_Mask);
      MMIO.Write_Reg (DMU_Base_3, DMC.Reg_HDMI_TB_ENC_GC_CONTROL, 0);

      --  Send CTA-861 AVI InfoFrame (slot 0) via VPG5 (VIC=118 for 4K@120Hz 16:9).
      if T.Width = 3_840 and then T.Height = 2_160 and then Plan.Refresh_mHz in 118_000 .. 122_000 then
         AVI_VIC := 118;
      elsif T.Width = 3_840 and then T.Height = 2_160 and then Plan.Refresh_mHz in 59_000 .. 61_000 then
         AVI_VIC := 97;
      end if;
      FRL_AVI_VIC := AVI_VIC;
      Write_VPG5_InfoFrame (Packet_Index => 0, Pkt => MS.Build_HDMI_AVI_InfoFrame (AVI_VIC), Line_Num => 2);

      Log ("radeon-gpu: HPO FRL" & Img (Plan.FRL_Rate) & " link READY" &
           " disp/dpp/dtb=" & Img64 (Unsigned_64 (Disp_MHz)) & "/" &
           Img64 (Unsigned_64 (Dpp_MHz)) & "/" & Img64 (Unsigned_64 (Ref_DTB_kHz / 1_000)) & "MHz" &
           " dtb_smu=" & Boolean'Image (Dtb_OK) & "/" & Img64 (Unsigned_64 (Dtb_Resp)) &
           " odm=" & Img (Plan.ODM_Segments) &
           " borrow=" & Img64 (Unsigned_64 (Borrow_Mode)) &
           " dto=" & Img64 (Unsigned_64 (DTO_Phase / 1_000_000)) & "/" &
           Img64 (Unsigned_64 (DTO_Mod / 1_000_000)) & "MHz" &
           " dio=" & Hex (Unsigned_64 (MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DIO_LINKA_CNTL)), 8) &
           " frl_cfg=" & Hex (Unsigned_64 (MMIO.Read_Reg (DMU_Base_3, DMC.Reg_HDMI_FRL_ENC_CONFIG)), 8) &
           " rate=" & Hex (Unsigned_64 (MMIO.Read_Reg (DMU_Base_1, DMC.Reg_OTG0_PIXEL_RATE_CNTL)), 8));
      Active_Transport := MS.HDMI_FRL;
      Active_FRL_Lanes := (if FRL_Plan.Four_Lanes then 4 else 3);
      return True;
   end Program_HDMI_FRL_Link;

   function Program_HDMI_TMDS_PHY
     (Pipe         : Regs.Pipe_Index;
      PixClk_10kHz : Unsigned_32;
      High_Rate    : Boolean) return Boolean
   is
      OK        : Boolean := True;
      Req_MHz   : constant Unsigned_32 := (PixClk_10kHz + 99) / 100;
      Clk_MHz   : constant Unsigned_32 := Unsigned_32'Max (Req_MHz + 60, 660);
      Disp_MHz  : Unsigned_32 := 0;
      Dpp_MHz   : Unsigned_32 := 0;
      Dcf_MHz   : Unsigned_32 := 0;
      SMU_OK    : Boolean := False;
      SCDC_Cfg  : constant Unsigned_8 := (if High_Rate then 16#03# else 16#00#);
      SCDC_OK   : Boolean := False;
      SCDC_20   : Unsigned_8 := 0;
      SCDC_40   : Unsigned_8 := 0;
      Rate_Reg  : Unsigned_32;
      Resync    : Unsigned_32;
      FE_Reg    : Unsigned_32;
      BE_Reg    : Unsigned_32;
      HDMI0     : Unsigned_32;
      VBI_Reg   : Unsigned_32;
      GC_Reg    : Unsigned_32;
      Wait_End  : Unsigned_64;
      pragma Unreferenced (SMU_OK, SCDC_OK);
   begin
      if not DMCUB_DAL_Ready or else PixClk_10kHz = 0 or else PixClk_10kHz > 16#00FF_FFFF# then
         return False;
      end if;

      --  1. Lock memory/fabric P-state (Linux dcn315_clk_mgr.c UNSUPPORTED_DCFCLK = 10000 MHz),
      --     force-disallow DRAM Self-Refresh/Stutter + P-state change in DCHUBBUB so GOP's
      --     30Hz watermarks never underflow HUBP0 at 594 MHz (4K@60Hz), and raise DISPCLK &
      --     DPPCLK with headroom BEFORE sending DMCUB PHY commands.
      if PixClk_10kHz > 30_000 then
         MMIO.Write_Reg (DMU_Base_2, MS.Reg_DCHUBBUB_ARB_DRAM_STATE_CNTL, 16#0000_0022#);
         SMU_OK := Send_VBIOS_SMU_Msg (PSP.VBIOSSMC_Msg_Set_Hard_Min_Dcfclk, 10_000, Dcf_MHz);
         SMU_OK := Send_VBIOS_SMU_Msg (PSP.VBIOSSMC_Msg_Set_Dispclk_Freq, Clk_MHz, Disp_MHz);
         SMU_OK := Send_VBIOS_SMU_Msg (PSP.VBIOSSMC_Msg_Set_Dppclk_Freq, Clk_MHz, Dpp_MHz);
      else
         if Boot_Link_Snap.Valid then
            MMIO.Write_Reg (DMU_Base_2, MS.Reg_DCHUBBUB_ARB_DRAM_STATE_CNTL, Boot_Link_Snap.DRAM_State_Cntl);
         else
            MMIO.Write_Reg (DMU_Base_2, MS.Reg_DCHUBBUB_ARB_DRAM_STATE_CNTL, 0);
         end if;
         SMU_OK := Send_VBIOS_SMU_Msg (PSP.VBIOSSMC_Msg_Set_Hard_Min_Dcfclk, 400, Dcf_MHz);
      end if;

      --  2. Disable ComboPHY UNIPHYA transmitter (Linux dcn10_link_encoder_disable_output:
      --     TRANSMITTER_CONTROL_DISABLE = 0, digfe_sel = 0).
      OK := Submit_DMCUB_Cmd
        (DMC.Build_DIG_Transmitter_Cmd
           (Action => DMC.ATOM_TX_Action_Disable, Transmitter => 0,
            Lane_Count => 4, Link_Gbps => 0, FRL_Mode => False,
            SymClk_10kHz => 0, HPD_Sel => 1, DIG_FE_Mask => 0));

      --  3. Reset any stale SCDC[0x31] FRL_Rate before programming monitor
      --     SCDC[0x20] TMDS_CONFIG (scrambling + 1/40x clock for >340 MHz;
      --     clear to 0x00 for <=340 MHz) per Linux enable_link_hdmi.
      SCDC_OK := Write_SCDC_Byte (Active_DDC, MS.SCDC_Config_1_Reg, 0);
      SCDC_OK := Write_SCDC_Byte (Active_DDC, MS.SCDC_TMDS_Config_Reg, SCDC_Cfg);

      --  4. Select PHYPLLA as OTG0 pixel clock source (dcn31_program_pix_clk: PIPE0_DTO_SRC_SEL=0),
      --     then execute DMUB_CMD__VBIOS_SET_PIXEL_CLOCK (PLL=ATOM_COMBOPHY_PLL0, HDMI).
      Rate_Reg := MMIO.Read_Reg (DMU_Base_1, DMC.Reg_OTG0_PIXEL_RATE_CNTL);
      MMIO.Write_Reg (DMU_Base_1, DMC.Reg_OTG0_PIXEL_RATE_CNTL,
                      Rate_Reg and not DMC.OTG0_Pipe_DTO_Src_Sel_Mask);
      OK := OK and then Submit_DMCUB_Cmd
        (DMC.Build_Set_Pixel_Clock_Cmd
           (PixClk_10kHz => PixClk_10kHz, Transmitter => 0,
            Encoder_Mode => DMC.ATOM_Mode_HDMI_TMDS, Pipe_ID => Pipe, Deep_Color => 0));
      --  Resync deep color DTO for 8bpc RGB (dce112_program_pixel_clk_resync).
      Resync := MMIO.Read_Reg (DMU_Base_1, DMC.Reg_PHYPLLA_PIXCLK_RESYNC_CNTL);
      MMIO.Write_Reg (DMU_Base_1, DMC.Reg_PHYPLLA_PIXCLK_RESYNC_CNTL,
                      Resync and not DMC.PHYPLLA_Deep_Color_Clear);

      --  5. Configure DIG0 stream encoder BEFORE enabling PHY TX so the 1/4x TMDS
      --     character clock ratio applies when >340 MHz (link_dpms.c:enable_link_hdmi +
      --     dcn30_dio_stream_encoder.c:enc3_stream_encoder_hdmi_set_stream_attribute).
      OK := OK and then Submit_DMCUB_Cmd
        (DMC.Build_DIG_Encoder_Cmd
           (Action => DMC.ATOM_Enc_Action_Stream_Setup, PixClk_10kHz => PixClk_10kHz,
            Encoder_Mode => DMC.ATOM_Mode_HDMI_TMDS, Lane_Count => 4, Link_Gbps => 0));

      BE_Reg := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DIG0_BE_CNTL);
      BE_Reg := (BE_Reg and not (DMC.DIG_BE_FE_Sel_Mask or DMC.DIG_BE_Mode_Mask))
                or DMC.DIG_BE_FE_Sel_DIG0 or DMC.DIG_BE_Mode_HDMI;
      MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DIG0_BE_CNTL, BE_Reg);

      MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DIG0_DIG_CLOCK_PATTERN, DMC.DIG_Clock_Pattern_TMDS);

      --  Reset DIG0 FIFO via DIG_START pulse (dcn30_dio_stream_encoder.c:605-611).
      FE_Reg := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DIG0_FE_CNTL);
      MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DIG0_FE_CNTL, FE_Reg or DMC.DIG_FE_Start_Bit);
      Wait_End := Now_Us + 20;
      while Now_Us < Wait_End loop
         null;
      end loop;
      MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DIG0_FE_CNTL, FE_Reg and not DMC.DIG_FE_Start_Bit);
      Wait_End := Now_Us + 20;
      while Now_Us < Wait_End loop
         null;
      end loop;

      HDMI0 := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DIG0_HDMI_CONTROL);
      MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DIG0_HDMI_CONTROL,
                      DMC.Encode_HDMI_Control (HDMI0, High_Rate));

      VBI_Reg := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DIG0_HDMI_VBI_PACKET_CNTL);
      MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DIG0_HDMI_VBI_PACKET_CNTL,
                      (VBI_Reg or DMC.HDMI_VBI_GC_Null_Mask) and not DMC.HDMI_VBI_ACP_Send_Bit);

      GC_Reg := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DIG0_HDMI_GC);
      MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DIG0_HDMI_GC, GC_Reg and not DMC.HDMI_GC_AVMute_Bit);

      --  6. Enable ComboPHY UNIPHYA transmitter (dcn10_link_encoder_enable_tmds_output:
      --     TRANSMITTER_CONTROL_ENABLE = 1, symclk_10khz = PixClk_10kHz, digfe_sel = 0).
      OK := OK and then Submit_DMCUB_Cmd
        (DMC.Build_DIG_Transmitter_Cmd
           (Action => DMC.ATOM_TX_Action_Enable, Transmitter => 0,
            Lane_Count => 4, Link_Gbps => 0, FRL_Mode => False,
            SymClk_10kHz => PixClk_10kHz, HPD_Sel => 1, DIG_FE_Mask => 0));

      --  7. Post-PHY-enable stream reconnection (Linux dce110_enable_stream ->
      --     setup_dio_stream_encoder -> connect_dig_be_to_fe + enable_stream):
      --     DIG1_TRANSMITTER_CONTROL with digfe_sel=0 clears DIG_FE_SOURCE_SELECT
      --     and leaves DIG_SYMCLK_FE_ON=0, which disconnects DIG0_FE (and its
      --     HDMI 2.0b 1/4x clock + scrambler) from ComboPHY UNIPHYA.
      BE_Reg := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DIG0_BE_CNTL);
      BE_Reg := (BE_Reg and not (DMC.DIG_BE_FE_Sel_Mask or DMC.DIG_BE_Mode_Mask))
                or DMC.DIG_BE_FE_Sel_DIG0 or DMC.DIG_BE_Mode_HDMI;
      MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DIG0_BE_CNTL, BE_Reg);

      declare
         BE_En : constant Unsigned_32 := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DIG0_BE_EN_CNTL);
      begin
         MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DIG0_BE_EN_CNTL,
                         BE_En or DMC.DIG_BE_Enable_Bit or DMC.DIG_BE_Symclk_On_Bit);
      end;

      FE_Reg := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DIG0_FE_CNTL);
      FE_Reg := (FE_Reg and not DMC.DIG_FE_Source_Sel_Mask)
                or (Unsigned_32 (Pipe) and DMC.DIG_FE_Source_Sel_Mask)
                or DMC.DIG_FE_Symclk_On_Bit;
      MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DIG0_FE_CNTL, FE_Reg or DMC.DIG_FE_Start_Bit);
      Wait_End := Now_Us + 20;
      while Now_Us < Wait_End loop
         null;
      end loop;
      MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DIG0_FE_CNTL, FE_Reg and not DMC.DIG_FE_Start_Bit);
      Wait_End := Now_Us + 20;
      while Now_Us < Wait_End loop
         null;
      end loop;

      MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DIG0_DIG_CLOCK_PATTERN, DMC.DIG_Clock_Pattern_TMDS);
      HDMI0 := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DIG0_HDMI_CONTROL);
      MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DIG0_HDMI_CONTROL,
                      DMC.Encode_HDMI_Control (HDMI0, High_Rate));
      VBI_Reg := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DIG0_HDMI_VBI_PACKET_CNTL);
      MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DIG0_HDMI_VBI_PACKET_CNTL,
                      (VBI_Reg or DMC.HDMI_VBI_GC_Null_Mask) and not DMC.HDMI_VBI_ACP_Send_Bit);
      GC_Reg := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DIG0_HDMI_GC);
      MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DIG0_HDMI_GC, GC_Reg and not DMC.HDMI_GC_AVMute_Bit);

      --  8. Poll sink SCDC[0x40] up to 150 ms for Clock + Ch0..Ch2 lock (0x0F),
      --     re-writing SCDC[0x20] once at 50 ms if lanes haven't locked yet, clear
      --     OPTC underflow status, and log live DIO/DCHUBBUB/SCDC telemetry.
      declare
         Retried_SCDC : Boolean := False;
         T_Start      : constant Unsigned_64 := Now_Us;
      begin
         loop
            Wait_End := Now_Us + 15_000;
            while Now_Us < Wait_End loop
               null;
            end loop;
            SCDC_OK := Read_SCDC_Byte (Active_DDC, MS.SCDC_TMDS_Config_Reg, SCDC_20);
            SCDC_OK := Read_SCDC_Byte (Active_DDC, MS.SCDC_Status_Flags_0_Reg, SCDC_40);
            exit when (SCDC_40 and 16#0F#) = 16#0F#;
            if High_Rate and then not Retried_SCDC and then Now_Us >= T_Start + 45_000 then
               Retried_SCDC := True;
               SCDC_OK := Write_SCDC_Byte (Active_DDC, MS.SCDC_TMDS_Config_Reg, SCDC_Cfg);
            end if;
            exit when Now_Us >= T_Start + 150_000;
         end loop;
      end;
      MMIO.Write_Reg (DMU_Base_2, MS.Reg_OPTC0_INPUT_GLOBAL_CNTL, MS.OPTC_Underflow_Clear_Bit);
      Log ("radeon-gpu: TMDS PHY ok=" & Boolean'Image (OK) &
           " clk10k=" & Img64 (Unsigned_64 (PixClk_10kHz)) &
           " disp/dpp/dcf=" & Img64 (Unsigned_64 (Disp_MHz)) & "/" &
           Img64 (Unsigned_64 (Dpp_MHz)) & "/" & Img64 (Unsigned_64 (Dcf_MHz)) & "MHz" &
           " dram=" & Hex (Unsigned_64 (MMIO.Read_Reg (DMU_Base_2, MS.Reg_DCHUBBUB_ARB_DRAM_STATE_CNTL)), 4) &
           " fe=" & Hex (Unsigned_64 (MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DIG0_FE_CNTL)), 8) &
           " be=" & Hex (Unsigned_64 (MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DIG0_BE_CNTL)), 8) &
           " be_en=" & Hex (Unsigned_64 (MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DIG0_BE_EN_CNTL)), 4) &
           " hdmi=" & Hex (Unsigned_64 (MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DIG0_HDMI_CONTROL)), 8) &
           " pat=" & Hex (Unsigned_64 (MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DIG0_DIG_CLOCK_PATTERN)), 4) &
           " rate=" & Hex (Unsigned_64 (MMIO.Read_Reg (DMU_Base_1, DMC.Reg_OTG0_PIXEL_RATE_CNTL)), 8) &
           " scdc=" & Hex (Unsigned_64 (SCDC_20), 2) & "/" & Hex (Unsigned_64 (SCDC_40), 2));
      return OK;
   end Program_HDMI_TMDS_PHY;

   function Capture_Link_Snapshot (Pipe : Regs.Pipe_Index) return Link_Snapshot is
      Snap       : Link_Snapshot;
      TMDS_Cfg   : Unsigned_8 := 0;
      Cfg1       : Unsigned_8 := 0;
      OK_1, OK_2 : Boolean;
   begin
      Snap.Valid              := True;
      Snap.Pipe               := Pipe;
      Snap.Transport          := Active_Transport;
      Snap.ODM_Segments       := Active_ODM_Segments;
      Snap.PixClk_10kHz       := Unsigned_32 (Live_Clock_10kHz);
      Snap.High_Rate          := Live_Clock_10kHz > 34_000;
      Snap.DIG0_FE_Cntl       := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DIG0_FE_CNTL);
      Snap.DIG0_BE_Cntl       := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DIG0_BE_CNTL);
      Snap.DIG0_Clk_Pattern   := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DIG0_DIG_CLOCK_PATTERN);
      Snap.HDMI0_Control      := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DIG0_HDMI_CONTROL);
      Snap.HDMI0_VBI_Cntl     := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DIG0_HDMI_VBI_PACKET_CNTL);
      Snap.HDMI0_GC           := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DIG0_HDMI_GC);
      Snap.DIO_LinkA_Cntl     := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DIO_LINKA_CNTL);
      Snap.OTG0_Pix_Rate      := MMIO.Read_Reg (DMU_Base_1, DMC.Reg_OTG0_PIXEL_RATE_CNTL);
      Snap.PHYPLLA_Resync     := MMIO.Read_Reg (DMU_Base_1, DMC.Reg_PHYPLLA_PIXCLK_RESYNC_CNTL);
      Snap.HDMICHARCLK0_Cntl  := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_HDMICHARCLK0_CLOCK_CNTL);
      Snap.HDMISTREAMCLK_Cntl := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_HDMISTREAMCLK_CNTL);
      Snap.PHYASYMCLK_Cntl    := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_PHYASYMCLK_CLOCK_CNTL);
      Snap.ODM_Data_Src       := MMIO.Read_Reg (DMU_Base_2, MS.Reg_OPTC0_DATA_SOURCE_SELECT);
      Snap.ODM_Width          := MMIO.Read_Reg (DMU_Base_2, MS.Reg_OPTC0_WIDTH_CONTROL);
      Snap.ODM_Mem_Cfg        := MMIO.Read_Reg (DMU_Base_2, MS.Reg_OPTC0_MEMORY_CONFIG);
      Snap.ODM_Mem_Pwr        := MMIO.Read_Reg (DMU_Base_2, MS.Reg_ODM_MEM_PWR_CTRL);
      Snap.ODM_Mem_Pwr3       := MMIO.Read_Reg (DMU_Base_2, MS.Reg_ODM_MEM_PWR_CTRL3);
      Snap.OTG0_Control       := MMIO.Read_Reg (DMU_Base_2, Regs.OTG0_CONTROL);
      Snap.OTG_H_Timing_Cntl  := MMIO.Read_Reg (DMU_Base_2, MS.Reg_OTG0_H_TIMING_CNTL);
      Snap.DSCL0_Recout_Size  := MMIO.Read_Reg (DMU_Base_2, MS.Reg_DSCL0_RECOUT_SIZE);
      Snap.DSCL0_MPC_Size     := MMIO.Read_Reg (DMU_Base_2, MS.Reg_DSCL0_MPC_SIZE);
      Snap.OPPBUF0_Cntl       := MMIO.Read_Reg (DMU_Base_2, MS.Reg_OPPBUF0_CONTROL);
      Snap.DET0_Cntl          := MMIO.Read_Reg (DMU_Base_2, MS.Reg_DCHUBBUB_DET0_CTRL);
      Snap.DET1_Cntl          := MMIO.Read_Reg (DMU_Base_2, MS.Reg_DCHUBBUB_DET1_CTRL);
      Snap.DRAM_State_Cntl    := MMIO.Read_Reg (DMU_Base_2, MS.Reg_DCHUBBUB_ARB_DRAM_STATE_CNTL);
      Snap.HUBP0_Cntl         := MMIO.Read_Reg (DMU_Base_2, Regs.HUBP0_DCHUBP_CNTL);
      Snap.MPC_OUT0_Mux       := MMIO.Read_Reg (DMU_Base_3, MS.Reg_MPC_OUT0_MUX);
      OK_1 := Read_SCDC_Byte (Active_DDC, MS.SCDC_TMDS_Config_Reg, TMDS_Cfg);
      OK_2 := Read_SCDC_Byte (Active_DDC, MS.SCDC_Config_1_Reg, Cfg1);
      Snap.SCDC_Valid         := OK_1 or else OK_2;
      Snap.SCDC_TMDS_Config   := TMDS_Cfg;
      Snap.SCDC_Config_1      := Cfg1;
      return Snap;
   end Capture_Link_Snapshot;

   procedure Restore_Link_Snapshot (Snap : Link_Snapshot) is
      Ignored : Boolean;
      pragma Unreferenced (Ignored);
   begin
      if not Snap.Valid then
         return;
      end if;
      --  Tear down any active ODM 2:1 combine & HPO HDMI FRL TX cleanly first.
      if Active_ODM_Segments = 2 and then Snap.ODM_Segments = 1 then
         Teardown_ODM_Combine_2 (Snap);
      end if;
      if Active_Transport = MS.HDMI_FRL or else Snap.Transport = MS.HDMI_TMDS then
         Disable_HDMI_FRL_And_Restore_DIO;
      end if;
      if DMCUB_DAL_Ready and then Snap.PixClk_10kHz > 0 then
         Ignored := Program_HDMI_TMDS_PHY (Snap.Pipe, Snap.PixClk_10kHz, Snap.High_Rate);
      end if;
      --  Restore exact captured DIG0 / HDMI0 / DIO / DCCG / SCDC registers.
      MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DIO_LINKA_CNTL, Snap.DIO_LinkA_Cntl);
      MMIO.Write_Reg (DMU_Base_2, Regs.OTG0_CONTROL,
                      (MMIO.Read_Reg (DMU_Base_2, Regs.OTG0_CONTROL) and not MS.OTG_OUT_MUX_Mask)
                      or (Snap.OTG0_Control and MS.OTG_OUT_MUX_Mask));
      MMIO.Write_Reg (DMU_Base_2, DMC.Reg_HDMICHARCLK0_CLOCK_CNTL, Snap.HDMICHARCLK0_Cntl);
      MMIO.Write_Reg (DMU_Base_2, DMC.Reg_HDMISTREAMCLK_CNTL, Snap.HDMISTREAMCLK_Cntl);
      MMIO.Write_Reg (DMU_Base_2, DMC.Reg_PHYASYMCLK_CLOCK_CNTL, Snap.PHYASYMCLK_Cntl);
      MMIO.Write_Reg (DMU_Base_1, DMC.Reg_OTG0_PIXEL_RATE_CNTL, Snap.OTG0_Pix_Rate);
      MMIO.Write_Reg (DMU_Base_1, DMC.Reg_PHYPLLA_PIXCLK_RESYNC_CNTL, Snap.PHYPLLA_Resync);
      MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DIG0_DIG_CLOCK_PATTERN, Snap.DIG0_Clk_Pattern);
      MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DIG0_BE_CNTL, Snap.DIG0_BE_Cntl);
      MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DIG0_FE_CNTL, Snap.DIG0_FE_Cntl);
      MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DIG0_HDMI_CONTROL, Snap.HDMI0_Control);
      MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DIG0_HDMI_VBI_PACKET_CNTL, Snap.HDMI0_VBI_Cntl);
      MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DIG0_HDMI_GC,
                      Snap.HDMI0_GC and not DMC.HDMI_GC_AVMute_Bit);
      declare
         BE_En : constant Unsigned_32 := MMIO.Read_Reg (DMU_Base_2, DMC.Reg_DIG0_BE_EN_CNTL);
      begin
         MMIO.Write_Reg (DMU_Base_2, DMC.Reg_DIG0_BE_EN_CNTL,
                         BE_En or DMC.DIG_BE_Enable_Bit or DMC.DIG_BE_Symclk_On_Bit);
      end;
      if Snap.SCDC_Valid then
         Ignored := Write_SCDC_Byte (Active_DDC, MS.SCDC_Config_1_Reg, Snap.SCDC_Config_1);
         Ignored := Write_SCDC_Byte (Active_DDC, MS.SCDC_TMDS_Config_Reg, Snap.SCDC_TMDS_Config);
      end if;
      Active_Transport := Snap.Transport;
   end Restore_Link_Snapshot;

   procedure Program_DCCG_And_Link
     (Pipe    : Regs.Pipe_Index;
      Plan    : MS.Mode_Plan;
      T       : EDID.Timing;
      Link_OK : out Boolean)
   is
   begin
      Link_OK := False;

      if Plan.Transport = MS.HDMI_FRL then
         if DMCUB_DAL_Ready and then not Plan.Use_DSC then
            Link_OK := Program_HDMI_FRL_Link (Pipe, Plan, T);
         end if;
         return;
      end if;

      --  Switching from HDMI 2.1 FRL back to HDMI 2.0b TMDS: cleanly disable HPO FRL first.
      if Active_Transport = MS.HDMI_FRL then
         Disable_HDMI_FRL_And_Restore_DIO;
      end if;

      declare
         PixClk_10k : constant Unsigned_32 := Plan.PixClk_kHz / 10;
      begin
         if DMCUB_DAL_Ready and then PixClk_10k > 0 then
            Link_OK := Program_HDMI_TMDS_PHY (Pipe, PixClk_10k, Plan.TMDS_Scrambling);
            if Link_OK then
               Active_Transport := MS.HDMI_TMDS;
            end if;
         end if;
      end;
   end Program_DCCG_And_Link;

   procedure Try_Set_Mode
     (Req           : OM.Mode_Request;
      Status        : out DP.Status_Code;
      Force_Retrain : Boolean := False)
   is
      Match_Idx : Natural := 0;
   begin
      Status := DP.Unsupported;
      if not Pipe_Found or else not EDID_Valid or else Mode_List.Count = 0 then
         return;
      end if;

      --  Locate the requested mode (Exact_Rate or Best_Rate preferring Preferred/fastest).
      for I in 1 .. Mode_List.Count loop
         declare
            T : EDID.Timing renames Mode_List.Items (I).Timing;
            P : MS.Mode_Plan renames Mode_Plans (I);
         begin
            if P.Verdict = MS.Admitted
              and then Natural (T.Width) = Natural (Req.Size.Width)
              and then Natural (T.Height) = Natural (Req.Size.Height)
            then
               if Req.Rate = OM.Exact_Rate then
                  if P.Refresh_mHz = Req.Refresh then
                     Match_Idx := I;
                     exit;
                  end if;
               elsif Match_Idx = 0
                 or else Mode_List.Items (I).Preferred
                 or else P.Refresh_mHz > Mode_Plans (Match_Idx).Refresh_mHz
               then
                  Match_Idx := I;
               end if;
            end if;
         end;
      end loop;

      if Match_Idx = 0 then
         Status := DP.Invalid_Request;
         return;
      end if;

      if Match_Idx = Live_Mode_Idx and then not Force_Retrain then
         Status := DP.Success;
         return;
      end if;

      declare
         Plan         : MS.Mode_Plan renames Mode_Plans (Match_Idx);
         T            : EDID.Timing  renames Mode_List.Items (Match_Idx).Timing;
         Snap         : constant MS.Pipe_Snapshot := Capture_Pipe_Snapshot;
         Link_Snap    : constant Link_Snapshot    := Capture_Link_Snapshot (Active_Pipe);
         Link_OK      : Boolean := True;
         Is_Boot_Mode : Boolean := False;
      begin
         if not Snap.Valid then
            Status := DP.Bad_State;
            return;
         end if;

         --  Preserve the exact firmware UEFI GOP baseline before the first
         --  modeset so reverting (via Try timeout or Escape) restores it bit-for-bit.
         if not Boot_Snap_Captured then
            Boot_Snap_Captured    := True;
            Boot_Mode_Width       := Snap.Width;
            Boot_Mode_Height      := Snap.Height;
            Boot_Mode_Clock_10kHz := Live_Clock_10kHz;
            Boot_Pipe_Snap        := Snap;
            Boot_Link_Snap        := Link_Snap;
         end if;

         Is_Boot_Mode :=
           Boot_Snap_Captured
           and then Boot_Mode_Clock_10kHz > 0
           and then Natural (T.Width) = Boot_Mode_Width
           and then Natural (T.Height) = Boot_Mode_Height
           and then Natural (T.Clock) = Boot_Mode_Clock_10kHz;

         --  DSC 1.2a modes (e.g. 4K@240Hz): compute and log the proved VESA DSC 1.2a
         --  PPS + Tri-Byte plan, while keeping hardware DSC encoder activation gated
         --  until DCN 3.1.5 DSCC0/DSCC1 block offsets are Chungus-verified.
         if Plan.Use_DSC or else Plan.ODM_Segments > 2 then
            if Plan.Use_DSC
              and then Natural (T.Width) in DSC_HDR.DSC_Width_Px
              and then Natural (T.Height) in DSC_HDR.DSC_Height_Px
              and then Plan.DSC_Slices in DSC_HDR.DSC_Slice_Count
              and then Plan.DSC_BPP in DSC_HDR.DSC_Target_BPP
              and then Natural (T.Width) mod Plan.DSC_Slices = 0
              and then Natural (T.Width) / Plan.DSC_Slices >= 64
              and then Plan.FRL_Rate in 1 .. 6
            then
               declare
                  Cfg : constant DSC_HDR.DSC_Config :=
                    DSC_HDR.Compute_DSC_Config
                      (Pic_Width  => Natural (T.Width),
                       Pic_Height => Natural (T.Height),
                       Slices     => Plan.DSC_Slices,
                       Target_BPP => Plan.DSC_BPP);
                  TB  : constant DSC_HDR.DSC_TriByte_Timing :=
                    DSC_HDR.Compute_DSC_TriByte_Timing
                      (Cfg      => Cfg,
                       H_Blank  => Natural (T.Horizontal_Blank),
                       FRL_Rate => Plan.FRL_Rate);
               begin
                  Log ("radeon-gpu: Set_Mode " & Img (Natural (T.Width)) & "x" &
                       Img (Natural (T.Height)) & "@" & Img64 (Unsigned_64 (Plan.Refresh_mHz / 1_000)) &
                       "Hz DSC1.2a plan ready (slices=" & Img (Cfg.Slices_Per_Line) &
                       " bpp=" & Img (Cfg.Target_BPP) &
                       " chunk=" & Img (Cfg.Chunk_Size) &
                       " hc_act=" & Img (Natural (TB.HC_Active_TB)) &
                       " hc_blk=" & Img (Natural (TB.HC_Blank_TB)) &
                       "); hardware DSCC bringup gated pending Chungus offset audit",
                       CuBit.Log_Records.Warning);
               end;
            else
               Log ("radeon-gpu: Set_Mode " & Img (Natural (T.Width)) & "x" &
                    Img (Natural (T.Height)) & "@" & Img64 (Unsigned_64 (Plan.Refresh_mHz / 1_000)) &
                    "Hz refused: requires DCN 3.1.5 DSC 1.2a (keeping live mode)",
                    CuBit.Log_Records.Warning);
            end if;
            Status := DP.Unsupported;
            return;
         end if;

         if Plan.ODM_Segments = 2 and then (Active_Pipe /= 0 or else Natural (T.Width) mod 2 /= 0) then
            Log ("radeon-gpu: Set_Mode refused: ODM 2:1 combine requires pipe 0 & even width",
                 CuBit.Log_Records.Warning);
            Status := DP.Unsupported;
            return;
         end if;

         --  Refuse resolution changes until DCN 3.1.5 DSCL0_RECOUT_SIZE / MPC_SIZE /
         --  ODM0_OPTC_WIDTH_CONTROL / HUBPREQ0 DLG / OTG_VSTARTUP reprogramming is wired,
         --  so switching away from the native raster cannot starve HUBP0.
         if Natural (T.Width) /= Boot_Pipe_Snap.Width
           or else Natural (T.Height) /= Boot_Pipe_Snap.Height
         then
            Log ("radeon-gpu: Set_Mode " & Img (Natural (T.Width)) & "x" &
                 Img (Natural (T.Height)) & "@" & Img64 (Unsigned_64 (Plan.Refresh_mHz / 1_000)) &
                 "Hz refused: resolution change requires DCN 3.1.5 DSCL/ODM/DLG reprogram (keeping live mode)",
                 CuBit.Log_Records.Warning);
            Status := DP.Unsupported;
            return;
         end if;

         --  Reverting back to the exact UEFI GOP firmware baseline mode restores
         --  the captured hardware DCCG/OPTC/SCDC/OTG/HUBP registers directly.
         if Is_Boot_Mode then
            Restore_Link_Snapshot (Boot_Link_Snap);
            Write_OTG_And_HUBP
              (Boot_Pipe_Snap.Pipe, Boot_Pipe_Snap.OTG, Boot_Pipe_Snap.HUBP_Pitch,
               Boot_Pipe_Snap.HUBP_Start, Boot_Pipe_Snap.HUBP_Dim,
               Boot_Pipe_Snap.V_Total_Control);
            Live_Mode_Idx       := Match_Idx;
            Live_Clock_10kHz    := Natural (T.Clock);
            Desired_Width       := Boot_Pipe_Snap.Width;
            Desired_Height      := Boot_Pipe_Snap.Height;
            Desired_Refresh_mHz := Plan.Refresh_mHz;
            if Plan.Refresh_mHz > 0 then
               Nominal_Period_Us := 1_000_000_000 / Unsigned_64 (Plan.Refresh_mHz);
               Last_Period_Us    := Nominal_Period_Us;
               Last_Latch_Us     := 0;
            end if;
            Screen_Width  := Boot_Pipe_Snap.Width;
            Screen_Height := Boot_Pipe_Snap.Height;
            Screen_Pitch  := Boot_Pipe_Snap.Pitch_Bytes;
            Frame_Bytes   := Plan.HUBP.Frame_Bytes;
            Frame_Pages   := (Frame_Bytes + Page_Bytes - 1) / Page_Bytes;
            Activate_Live_FreeSync;
            Log ("radeon-gpu: Set_Mode restored firmware baseline " &
                 Img (Screen_Width) & "x" & Img (Screen_Height) & "@" &
                 Img64 (Unsigned_64 (Plan.Refresh_mHz / 1_000)) & "Hz" &
                 (if Force_Retrain then " (hotplug retrain)" else ""));
            Status := DP.Success;
            return;
         end if;

         if Force_Retrain
           or else Plan.Requires_PHY_Link
           or else Plan.Transport /= Active_Transport
           or else Plan.ODM_Segments /= Active_ODM_Segments
         then
            if not DMCUB_DAL_Ready then
               Log ("radeon-gpu: Set_Mode " & Img (Natural (T.Width)) & "x" &
                    Img (Natural (T.Height)) & "@" & Img64 (Unsigned_64 (Plan.Refresh_mHz / 1_000)) &
                    "Hz refused: DAL DMCUB not ready (keeping live mode)",
                    CuBit.Log_Records.Warning);
               Status := DP.Unsupported;
               return;
            end if;
            --  If leaving ODM 2:1 back to 1-pipe TMDS, tear down Pipe 1 before link switch.
            if Active_ODM_Segments = 2 and then Plan.ODM_Segments = 1 then
               Teardown_ODM_Combine_2 (Boot_Link_Snap);
            end if;
            Log ("radeon-gpu: Set_Mode " & Img (Natural (T.Width)) & "x" &
                 Img (Natural (T.Height)) & "@" & Img64 (Unsigned_64 (Plan.Refresh_mHz / 1_000)) &
                 "Hz programming " &
                 (if Plan.Transport = MS.HDMI_FRL
                  then "FRL" & Img (Plan.FRL_Rate)
                  else "TMDS") &
                 " odm=" & Img (Plan.ODM_Segments) &
                 " clk_khz=" & Img64 (Unsigned_64 (Plan.PixClk_kHz)) &
                 " scram=" & Boolean'Image (Plan.TMDS_Scrambling) &
                 (if Force_Retrain then " (retrain)" else ""));
            Program_DCCG_And_Link (Active_Pipe, Plan, T, Link_OK);
            if not Link_OK then
               if Force_Retrain then
                  Log ("radeon-gpu: Set_Mode retrain link training failed; keeping TX blanked for retry",
                       CuBit.Log_Records.Warning);
                  Blank_Active_HDMI_TX;
               else
                  Log ("radeon-gpu: Set_Mode link training failed; restoring live pipe & link",
                       CuBit.Log_Records.Warning);
                  Restore_Link_Snapshot (Link_Snap);
                  Write_OTG_And_HUBP
                    (Snap.Pipe, Snap.OTG, Snap.HUBP_Pitch, Snap.HUBP_Start, Snap.HUBP_Dim,
                     Snap.V_Total_Control);
               end if;
               Status := DP.Bad_State;
               return;
            end if;
         end if;

         --  Atomic double-buffered timing (+ ODM 2:1 combine) update with automatic latch rollback.
         MS.Begin_Modeset
           (Modeset_State, Snap,
            MMIO.Read_Reg (DMU_Base_2, Regs.OTG_Reg (Active_Pipe, Regs.OTG0_STATUS_FRAME_COUNT)));
         if Plan.ODM_Segments = 2 then
            Program_ODM_Combine_2
              (Width      => Positive (T.Width),
               Height     => Positive (T.Height),
               HUBP_Pitch => Plan.HUBP.Pitch_Reg,
               OTG        => Plan.OTG);
         else
            Write_OTG_And_HUBP
              (Active_Pipe, Plan.OTG, Plan.HUBP.Pitch_Reg,
               Plan.HUBP.Viewport_Start, Plan.HUBP.Viewport_Dim);
         end if;
         MS.Enter_Verify (Modeset_State);

         declare
            Deadline    : constant Unsigned_64 := Now_Ms + 100;
            Do_Rollback : Boolean := False;
         begin
            loop
               MS.Check_Verify
                 (Modeset_State,
                  Double_Buf_Reg  => MMIO.Read_Reg (DMU_Base_2, Regs.OTG_Reg (Active_Pipe, MS.Reg_OTG0_DOUBLE_BUFFER_CNTL)),
                  Frame_Count     => MMIO.Read_Reg (DMU_Base_2, Regs.OTG_Reg (Active_Pipe, Regs.OTG0_STATUS_FRAME_COUNT)),
                  Timed_Out       => Now_Ms >= Deadline,
                  Should_Rollback => Do_Rollback);
               exit when Modeset_State.Phase = MS.Committed or else Do_Rollback;
            end loop;

            if Do_Rollback then
               if Force_Retrain then
                  Blank_Active_HDMI_TX;
               else
                  Restore_Link_Snapshot (Link_Snap);
                  Write_OTG_And_HUBP
                    (Snap.Pipe, Snap.OTG, Snap.HUBP_Pitch, Snap.HUBP_Start, Snap.HUBP_Dim,
                     Snap.V_Total_Control);
               end if;
               MS.Mark_Rolled_Back (Modeset_State);
               Log ("radeon-gpu: Set_Mode failed to latch; rolled back to " &
                    Img (Snap.Width) & "x" & Img (Snap.Height),
                    CuBit.Log_Records.Warning);
               Status := DP.Bad_State;
            else
               Live_Mode_Idx       := Match_Idx;
               Live_Clock_10kHz    := Natural (T.Clock);
               Desired_Width       := Natural (T.Width);
               Desired_Height      := Natural (T.Height);
               Desired_Refresh_mHz := Plan.Refresh_mHz;
               if Plan.Refresh_mHz > 0 then
                  Nominal_Period_Us := 1_000_000_000 / Unsigned_64 (Plan.Refresh_mHz);
                  Last_Period_Us    := Nominal_Period_Us;
                  Last_Latch_Us     := 0;
               end if;
               declare
                  Geom_Changed : constant Boolean :=
                    Screen_Width /= Natural (T.Width)
                    or else Screen_Height /= Natural (T.Height)
                    or else Screen_Pitch /= Plan.HUBP.Pitch_Bytes;
               begin
                  Screen_Width  := Natural (T.Width);
                  Screen_Height := Natural (T.Height);
                  Screen_Pitch  := Plan.HUBP.Pitch_Bytes;
                  Frame_Bytes   := Plan.HUBP.Frame_Bytes;
                  Frame_Pages   := (Frame_Bytes + Page_Bytes - 1) / Page_Bytes;
                  if Geom_Changed then
                     Rotate_Scanout_Secret;
                  end if;
               end;
               if Plan.Transport = MS.HDMI_FRL then
                  --  Now that OTG0 has latched ODM 2:1 + 120Hz timings with OTG_OUT_MUX=HPO_FRL,
                  --  reset and enable the HPO Clock Ramp Adjuster FIFO + Tri-Byte Encoder cleanly.
                  Unblank_HPO_FRL_Stream;
               end if;
               Activate_Live_FreeSync;
               Log ("radeon-gpu: Set_Mode committed " & Img (Screen_Width) & "x" &
                    Img (Screen_Height) & "@" & Img64 (Unsigned_64 (Plan.Refresh_mHz / 1_000)) & "Hz" &
                    " fs=" & Boolean'Image (FreeSync_Active));
               Status := DP.Success;
            end if;
         end;
      end;
   end Try_Set_Mode;

   --  Automatically promote the UEFI GOP boot timing (e.g. 3840x2160@30Hz) to
   --  the highest admitted refresh rate at the same native resolution supported
   --  by the live TX path (4K@60Hz + FreeSync today; 4K@120Hz once HPO FRL5 TX
   --  is online). Runs after Stage 6 brings up DMCUB and before DRIVER_GPU
   --  registration so display.svc and desktop.svc start at full refresh with
   --  zero app disruption; automatic rollback preserves the GOP mode on fault.
   procedure Promote_Boot_Refresh_Rate is
      Cur_mHz  : Unsigned_32 := 0;
      Best_Idx : Natural     := 0;
      Best_mHz : Unsigned_32 := 0;
      Status   : DP.Status_Code;
   begin
      if not Pipe_Found or else not EDID_Valid or else not Flip_State.Ready
        or else not DMCUB_DAL_Ready or else Mode_List.Count = 0
      then
         return;
      end if;

      if Live_Mode_Idx in 1 .. Mode_List.Count then
         Cur_mHz := Mode_Plans (Live_Mode_Idx).Refresh_mHz;
      end if;

      for I in 1 .. Mode_List.Count loop
         declare
            T : EDID.Timing  renames Mode_List.Items (I).Timing;
            P : MS.Mode_Plan renames Mode_Plans (I);
         begin
            if P.Verdict = MS.Admitted
              and then not P.Use_DSC
              and then P.ODM_Segments <= 2
              and then Natural (T.Width) = Screen_Width
              and then Natural (T.Height) = Screen_Height
              and then P.Refresh_mHz > Cur_mHz
              and then P.Refresh_mHz > Best_mHz
            then
               Best_Idx := I;
               Best_mHz := P.Refresh_mHz;
            end if;
         end;
      end loop;

      if Best_Idx = 0 or else Best_Idx = Live_Mode_Idx then
         return;
      end if;

      Log ("radeon-gpu: [boot-mode] promoting " & Img (Screen_Width) & "x" &
           Img (Screen_Height) & " from " & Img64 (Unsigned_64 (Cur_mHz / 1_000)) &
           "Hz to " & Img64 (Unsigned_64 (Best_mHz / 1_000)) & "Hz");
      Try_Set_Mode
        ((Size    => (OD.Extent (Screen_Width), OD.Extent (Screen_Height)),
          Rate    => OM.Exact_Rate,
          Refresh => Best_mHz),
         Status);
      if Status /= DP.Success then
         Log ("radeon-gpu: [boot-mode] promotion failed (status=" &
              DP.Status_Code'Image (Status) & "); keeping GOP timing",
              CuBit.Log_Records.Warning);
      end if;
   end Promote_Boot_Refresh_Rate;

   procedure Notify_Watchers is
      Resp    : constant DP.Wire_Message := OM.Encode_Watch (OD.GPU_Backend, Output_Rev);
      Ignored : Boolean;
      Ignore_W : Unsigned_64;
      pragma Unreferenced (Ignored, Ignore_W);
   begin
      if Watch_Reply_Owed then
         Ignored := HIPC.Answer (Watch_Reply, CuBit.Desktop_Messages.From_Wire (Resp));
         Watch_Reply_Owed := False;
         Watch_Reply      := H.No_Reply;
      end if;
      if N.Valid (Watch_Waker) then
         Ignore_W := N.Wake (Watch_Waker);
      end if;
   end Notify_Watchers;

   procedure Service_MSI_Bringup is
      T       : Unsigned_64;
      Reply   : Message := NULL_MESSAGE;
      Tag     : MessageTag;
      RB_Cntl : Unsigned_32;
   begin
      if not IH_Armed or else MSI_Enabled or else MSI_Attempts >= 40 then
         return;
      end if;
      T := Now_Ms;
      if MSI_Attempts > 0 and then T < Last_MSI_Try_Ms + 250 then
         return;
      end if;
      Last_MSI_Try_Ms := T;
      MSI_Attempts := MSI_Attempts + 1;

      Reply.tag := (label => Boot.Enable_MSI_Label, length => 4,
                    protocol => 0, ipc => <>, reserved => 0);
      Reply.words := [Boot.Protocol_Version, 0, 0, 0];
      Tag := HIPC.Call (Startup.Device_Manager, Reply, Deadline_After (100));
      if Tag.label = Boot.Enable_MSI_Label and then Reply.words (0) = 0 then
         MSI_Enabled := True;
         RB_Cntl := Regs.Encode_IH_RB_CNTL
           (Enable_Ring => True, Enable_Intr => True, Enable_MSI_Rearm => True,
            Clear_Overflow => False, Use_VRAM => IH_In_VRAM);
         MMIO.Write_Reg (OSS_Base_0, Regs.IH_Reg_RB_CNTL, RB_Cntl);
         --  Write RPTR once to arm MSI delivery cleanly, and clear any latched
         --  pre-MSI flip interrupt status so DCN fires fresh flip MSIs.
         MMIO.Write_Reg (OSS_Base_0, Regs.IH_Reg_RB_RPTR, IH_RPTR_Bytes);
         if Pipe_Found then
            Ack_DCN_Flip_Interrupt (Active_Pipe);
         end if;
         Arm_HPD_Interrupts;
         Log ("radeon-gpu: [stage 3] PCI MSI enabled via devmgr; IH 5.2.1 RPTR_REARM armed rb_cntl=" &
              Hex (Unsigned_64 (RB_Cntl), 8));
      elsif MSI_Attempts = 40 then
         Log ("radeon-gpu: [stage 3] devmgr MSI enable timed out; staying on IH/EARLIEST_INUSE poll",
              CuBit.Log_Records.Warning);
      end if;
   end Service_MSI_Bringup;

   procedure Bump_Catalog_And_Notify is
   begin
      if Output_Rev < OD.Catalog_Revision'Last then
         Output_Rev := Output_Rev + 1;
      end if;
      Notify_Watchers;
   end Bump_Catalog_And_Notify;

   procedure Handle_Monitor_Disconnect (Pin : DDC.HPD_Index) is
   begin
      --  Only snapshot Live_Mode_Idx into Desired_* when the link is actually
      --  lit (or when no desired mode was recorded yet). During a DPMS/HPD wake
      --  retry, Refresh_EDID_Catalog temporarily binds Live_Mode_Idx to the
      --  legacy firmware clock (e.g. 30 Hz); overwriting Desired_Refresh_mHz
      --  here would permanently downgrade 4K@120Hz FRL4 down to 30 Hz on wake.
      if Live_Mode_Idx in 1 .. Mode_List.Count
        and then (Link_Recovery.Phase = DDC.Link_Lit or else Desired_Refresh_mHz = 0)
      then
         Desired_Width       := Natural (Mode_List.Items (Live_Mode_Idx).Timing.Width);
         Desired_Height      := Natural (Mode_List.Items (Live_Mode_Idx).Timing.Height);
         Desired_Refresh_mHz := Mode_Plans (Live_Mode_Idx).Refresh_mHz;
      elsif Desired_Width = 0 and then Pipe_Found then
         Desired_Width  := Screen_Width;
         Desired_Height := Screen_Height;
      end if;

      Log ("radeon-gpu: HPD" & Img (Pin) & " DISCONNECTED - " &
           (if Link_Recovery.DPMS_Blanked
            then "already DPMS_Off"
            else "blanking HDMI TX") &
           " (keeping OTG" & Img (Active_Pipe) & " alive; saved target " &
           Img (Desired_Width) & "x" & Img (Desired_Height) & "@" &
           Img64 (Unsigned_64 (Desired_Refresh_mHz / 1_000)) & "Hz)");

      if Pipe_Found and then not Link_Recovery.DPMS_Blanked then
         Blank_Active_HDMI_TX;
      end if;
      FreeSync_Active := False;
      EDID_Valid      := False;
      EDID_Ext_Count  := 0;
      Mode_List.Count := 0;
      Live_Mode_Idx   := 0;
      DDC.Note_Link_Disconnect (Link_Recovery);
      Bump_Catalog_And_Notify;
   end Handle_Monitor_Disconnect;

   procedure Attempt_Reconnect_Lightup (Now : Unsigned_64) is
      Stat       : constant Unsigned_32 :=
        MMIO.Read_Reg (0, DDC.HPD_Int_Status_Reg (DMU_Base_2, Active_HPD));
      Conn       : constant Boolean := DDC.HPD_Connected (Stat);
      Lit_OK     : Boolean := False;
      Exhausted  : Boolean := False;
      Status     : DP.Status_Code := DP.Bad_State;
      Allow_Fallback : constant Boolean := Link_Recovery.Retries_Used >= 2;

      procedure Try_Mode_Index (Idx : Positive; OK : out Boolean) is
         T : EDID.Timing  renames Mode_List.Items (Idx).Timing;
         P : MS.Mode_Plan renames Mode_Plans (Idx);
      begin
         OK := False;
         Try_Set_Mode
           (Req           => (Size    => (OD.Extent (T.Width), OD.Extent (T.Height)),
                              Rate    => OM.Exact_Rate,
                              Refresh => P.Refresh_mHz),
            Status        => Status,
            Force_Retrain => True);
         OK := (Status = DP.Success);
      end Try_Mode_Index;

      Best_Idx     : Natural := 0;
      Best_mHz     : Unsigned_32 := 0;
      Desired_Idx  : Natural := 0;
   begin
      if not Pipe_Found or else Link_Recovery.DPMS_Blanked then
         return;
      end if;

      if not Conn then
         Log ("radeon-gpu: HPD" & Img (Active_HPD) & " dropped before light-up; returning to disconnected");
         Handle_Monitor_Disconnect (Active_HPD);
         return;
      end if;

      Refresh_EDID_Catalog (Allow_Retry_Wait => False);

      if EDID_Valid and then Mode_List.Count > 0 then
         --  Prefer the previously active mode (e.g. 4K@120Hz FRL4), otherwise
         --  the highest admitted non-DSC mode at the active raster geometry.
         for I in 1 .. Mode_List.Count loop
            declare
               T : EDID.Timing  renames Mode_List.Items (I).Timing;
               P : MS.Mode_Plan renames Mode_Plans (I);
            begin
               if P.Verdict = MS.Admitted
                 and then not P.Use_DSC
                 and then P.ODM_Segments <= 2
                 and then Natural (T.Width) = Screen_Width
                 and then Natural (T.Height) = Screen_Height
               then
                  if Desired_Refresh_mHz > 0
                    and then Natural (T.Width) = Desired_Width
                    and then Natural (T.Height) = Desired_Height
                    and then P.Refresh_mHz = Desired_Refresh_mHz
                  then
                     Desired_Idx := I;
                  end if;
                  if P.Refresh_mHz > Best_mHz then
                     Best_mHz := P.Refresh_mHz;
                     Best_Idx := I;
                  end if;
               end if;
            end;
         end loop;

         if Desired_Idx > 0 then
            Try_Mode_Index (Desired_Idx, Lit_OK);
         elsif Best_Idx > 0 then
            Try_Mode_Index (Best_Idx, Lit_OK);
         end if;

         --  If the preferred/FRL mode did not come up after initial retries,
         --  fall back across lower admitted refresh rates (e.g. 4K@60Hz / 30Hz
         --  TMDS) in descending order so light-up succeeds on any cable/sink.
         if not Lit_OK and then Allow_Fallback then
            declare
               Ceiling_mHz : Unsigned_32 := Unsigned_32'Last;
               Next_Idx    : Natural;
               Next_mHz    : Unsigned_32;
            begin
               for Step in 1 .. 4 loop
                  Next_Idx := 0;
                  Next_mHz := 0;
                  for I in 1 .. Mode_List.Count loop
                     declare
                        T : EDID.Timing  renames Mode_List.Items (I).Timing;
                        P : MS.Mode_Plan renames Mode_Plans (I);
                     begin
                        if I /= Desired_Idx
                          and then not (Desired_Idx = 0 and then I = Best_Idx)
                          and then P.Verdict = MS.Admitted
                          and then not P.Use_DSC
                          and then P.ODM_Segments <= 2
                          and then Natural (T.Width) = Screen_Width
                          and then Natural (T.Height) = Screen_Height
                          and then P.Refresh_mHz < Ceiling_mHz
                          and then P.Refresh_mHz > Next_mHz
                        then
                           Next_Idx := I;
                           Next_mHz := P.Refresh_mHz;
                        end if;
                     end;
                  end loop;
                  exit when Next_Idx = 0;
                  Ceiling_mHz := Next_mHz;
                  Try_Mode_Index (Next_Idx, Lit_OK);
                  exit when Lit_OK;
               end loop;
            end;
         end if;
      elsif not EDID_Valid
        and then Link_Recovery.Retries_Used >= 4
        and then Boot_Link_Snap.Valid
        and then Boot_Pipe_Snap.Valid
      then
         --  Last-resort KVM wake fallback: HPD is high, but the switch/sink
         --  refused DDC/EDID across repeated retries. Restore the captured
         --  firmware TMDS baseline so the display still lights up.
         Restore_Link_Snapshot (Boot_Link_Snap);
         Write_OTG_And_HUBP
           (Boot_Pipe_Snap.Pipe, Boot_Pipe_Snap.OTG, Boot_Pipe_Snap.HUBP_Pitch,
            Boot_Pipe_Snap.HUBP_Start, Boot_Pipe_Snap.HUBP_Dim,
            Boot_Pipe_Snap.V_Total_Control);
         Live_Clock_10kHz := Boot_Mode_Clock_10kHz;
         FreeSync_Active  := False;
         Lit_OK           := True;
         Log ("radeon-gpu: HPD" & Img (Active_HPD) &
              " EDID unreadable after retries; restored safe baseline TMDS link",
              CuBit.Log_Records.Warning);
      end if;

      DDC.Record_Lightup_Result (Link_Recovery, Lit_OK, Now, Exhausted);
      if Lit_OK then
         Last_FRL_OPTC  := 0;
         Last_FRL_TBErr := 0;
         Last_FRL_RSED  := 0;
         Last_Link_Health_Ms := Now;
         Log ("radeon-gpu: HPD" & Img (Active_HPD) & " LIGHT-UP SUCCEEDED " &
              Img (Screen_Width) & "x" & Img (Screen_Height) & "@" &
              Img64 (Unsigned_64 (Desired_Refresh_mHz / 1_000)) & "Hz" &
              (if Active_Transport = MS.HDMI_FRL then " FRL" else " TMDS") &
              " odm=" & Img (Active_ODM_Segments) &
              " fs=" & Boolean'Image (FreeSync_Active) &
              " ok_total=" & Img64 (Link_Recovery.Lightup_Successes));
         Bump_Catalog_And_Notify;
      elsif Exhausted then
         Log ("radeon-gpu: HPD" & Img (Active_HPD) & " light-up FAILED after " &
              Img (DDC.Max_Lightup_Retries) & " retries (edid=" &
              Boolean'Image (EDID_Valid) & " modes=" & Img (Mode_List.Count) &
              (if EDID_Valid and then Mode_List.Count > 0 and then Best_Idx = 0
               then " no admitted " & Img (Screen_Width) & "x" & Img (Screen_Height) & " mode"
               else "") &
              "); awaiting next HPD edge or Set_Power",
              CuBit.Log_Records.Warning);
         Bump_Catalog_And_Notify;
      else
         Log ("radeon-gpu: HPD" & Img (Active_HPD) & " light-up attempt " &
              Img (Link_Recovery.Retries_Used) & "/" & Img (DDC.Max_Lightup_Retries) &
              " deferred (edid=" & Boolean'Image (EDID_Valid) &
              (if EDID_Valid and then Mode_List.Count > 0 and then Best_Idx = 0
               then " no-matching-raster"
               else "") &
              "); retrying in " & Img64 (DDC.Lightup_Retry_Delay_Ms) & " ms");
      end if;
   end Attempt_Reconnect_Lightup;

   procedure Check_Idle_SCDC_Link_Health (Now : Unsigned_64) is
      S_Stat, S_Upd   : Unsigned_8 := 0;
      OK_1, OK_2      : Boolean;
      Healthy         : Boolean;
      Trigger_Retrain : Boolean := False;
   begin
      if not Pipe_Found
        or else not EDID_Valid
        or else Link_Recovery.DPMS_Blanked
        or else Link_Recovery.Phase /= DDC.Link_Lit
        or else Flip_State.Owed
        or else GFX_Flight_Count > 0
        or else Now < Last_Link_Health_Ms + 5_000
      then
         return;
      end if;
      Last_Link_Health_Ms := Now;

      --  Only probe SCDC when actively driving HDMI 2.1 FRL or HDMI 2.0b (>340 MHz) TMDS.
      if Active_Transport /= MS.HDMI_FRL and then Live_Clock_10kHz <= 34_000 then
         return;
      end if;

      OK_1 := Read_SCDC_Byte (Active_DDC, MS.SCDC_Status_Flags_0_Reg, S_Stat);
      OK_2 := Read_SCDC_Byte (Active_DDC, MS.SCDC_Update_0_Reg, S_Upd);
      Healthy := MS.SCDC_Link_Is_Healthy
        (Transport      => Active_Transport,
         FRL_Lanes      => Active_FRL_Lanes,
         High_Rate_TMDS => Live_Clock_10kHz > 34_000,
         SCDC_OK        => OK_1 and then OK_2,
         Status0        => S_Stat,
         Update0        => S_Upd);
      DDC.Note_SCDC_Link_Health (Link_Recovery, Healthy, Now, Trigger_Retrain);
      if Trigger_Retrain then
         Log ("radeon-gpu: SCDC link loss detected while HPD" & Img (Active_HPD) &
              " high (ok=" & Boolean'Image (OK_1 and then OK_2) &
              " s0=" & Hex (Unsigned_64 (S_Stat), 2) &
              " upd0=" & Hex (Unsigned_64 (S_Upd), 2) & ") - scheduling retrain",
              CuBit.Log_Records.Warning);
      end if;
   end Check_Idle_SCDC_Link_Health;

   procedure Service_Hotplug is
      Now            : constant Unsigned_64 := Now_Ms;
      Any_Pending    : Boolean := HPD_Reprobe_Due;
      Should_Poll    : Boolean := False;
   begin
      if not MMIO_Mapped or else not HPD_Initialized then
         return;
      end if;

      for Pin in DDC.HPD_Index loop
         if HPD_States (Pin).Pending_Settle or else HPD_States (Pin).Masked then
            Any_Pending := True;
            exit;
         end if;
      end loop;

      Should_Poll :=
        Any_Pending
        or else Now >= Last_HPD_Poll_Ms + DDC.HPD_Poll_Interval_Ms;

      if Should_Poll then
         HPD_Reprobe_Due  := False;
         Last_HPD_Poll_Ms := Now;

         for Pin in DDC.HPD_Index loop
            declare
               Stat       : constant Unsigned_32 :=
                 MMIO.Read_Reg (0, DDC.HPD_Int_Status_Reg (DMU_Base_2, Pin));
               Conn       : constant Boolean := DDC.HPD_Connected (Stat);
               Unmask_IRQ : Boolean := False;
               Rearm_IRQ  : Boolean := False;
               Action     : DDC.HPD_Settled_Action := DDC.HPD_None;
            begin
               DDC.Poll_HPD_Pin (HPD_States (Pin), Conn, Now, Unmask_IRQ, Rearm_IRQ, Action);
               if Unmask_IRQ then
                  Log ("radeon-gpu: HPD" & Img (Pin) & " storm cooldown complete; unmasking IRQ");
               end if;
               if Unmask_IRQ or else Rearm_IRQ then
                  Program_HPD_Pin_IRQ (Pin, Conn);
               end if;

               case Action is
                  when DDC.HPD_None =>
                     null;
                  when DDC.HPD_Disconnected =>
                     if Pin = Active_HPD then
                        Handle_Monitor_Disconnect (Pin);
                     else
                        Probe_Secondary_Port (Pin, False);
                        Log ("radeon-gpu: secondary HPD" & Img (Pin) & " disconnected");
                        Bump_Catalog_And_Notify;
                     end if;
                  when DDC.HPD_Connected =>
                     if Pin = Active_HPD or else Link_Recovery.Phase = DDC.Link_Disconnected then
                        if Pin /= Active_HPD then
                           Active_HPD := Pin;
                           Secondary_Ports (Pin) := (Connected => False, others => <>);
                        end if;
                        if Link_Recovery.DPMS_Blanked then
                           Refresh_EDID_Catalog (Allow_Retry_Wait => False);
                           Log ("radeon-gpu: HPD" & Img (Pin) &
                                " connected while DPMS_Off - refreshed EDID only (keeping TX off)");
                           Bump_Catalog_And_Notify;
                        else
                           Log ("radeon-gpu: HPD" & Img (Pin) & " CONNECTED - scheduling HDMI light-up");
                           DDC.Schedule_Lightup (Link_Recovery, Now);
                        end if;
                     else
                        Probe_Secondary_Port (Pin, True);
                        Log ("radeon-gpu: secondary HPD" & Img (Pin) & " connected edid=" &
                             Boolean'Image (Secondary_Ports (Pin).EDID_Valid) & " best=" &
                             Img (Natural (Secondary_Ports (Pin).Best_W)) & "x" &
                             Img (Natural (Secondary_Ports (Pin).Best_H)));
                        Bump_Catalog_And_Notify;
                     end if;
                  when DDC.HPD_Reconnected_Pulse =>
                     if Pin = Active_HPD then
                        if Link_Recovery.DPMS_Blanked then
                           Refresh_EDID_Catalog (Allow_Retry_Wait => False);
                           Log ("radeon-gpu: HPD" & Img (Pin) &
                                " pulse while DPMS_Off - refreshed EDID only (keeping TX off)");
                           Bump_Catalog_And_Notify;
                        else
                           Log ("radeon-gpu: HPD" & Img (Pin) & " RECONNECT PULSE - scheduling HDMI light-up");
                           DDC.Schedule_Lightup (Link_Recovery, Now);
                        end if;
                     else
                        Probe_Secondary_Port (Pin, True);
                        Log ("radeon-gpu: secondary HPD" & Img (Pin) & " pulse edid=" &
                             Boolean'Image (Secondary_Ports (Pin).EDID_Valid));
                        Bump_Catalog_And_Notify;
                     end if;
               end case;
            end;
         end loop;
      end if;

      if DDC.Lightup_Attempt_Due (Link_Recovery, Now) then
         Attempt_Reconnect_Lightup (Now);
      else
         Check_Idle_SCDC_Link_Health (Now);
      end if;
   end Service_Hotplug;

   ---------------------------------------------------------------------------
   --  IH 5.2.1 ring draining & flip latch completion
   ---------------------------------------------------------------------------
   procedure Answer_Present
     (Code   : Unsigned_64;
      Timing : PT.Timing := PT.No_Timing)
   is
      Msg     : Message := NULL_MESSAGE;
      Timed   : constant Boolean := Timing.Source /= PT.None and then PT.Valid (Timing);
      Words   : constant PT.Reply_Words :=
        (if Timed then PT.Encode_Reply (Timing) else [0, 0, 0]);
      Ignored : Boolean;
      pragma Unreferenced (Ignored);
   begin
      if not Present_Reply_Owed then
         return;
      end if;
      Msg.tag := (label => OP_GPU_Present_Buffer,
                  length => (if Timed then 4 else 1),
                  protocol => 0, ipc => <>, reserved => 0);
      Msg.words := [Code, Words (1), Words (2), Words (3)];
      Ignored := HIPC.Answer (Present_Reply, Msg);
      Present_Reply_Owed := False;
      Present_Reply      := H.No_Reply;
   end Answer_Present;

   procedure Drain_IH_Ring (Saw_Flip_IRQ : out Boolean) is
      WPTR_Bytes : Unsigned_32;
      Ring_Mask  : constant Unsigned_32 := Unsigned_32 (Boot.IH_Ring_Bytes - 1);
      Processed  : Natural := 0;
      DW         : Regs.IH_IV_Words;
      Entry_IV   : Regs.IH_IV_Entry;
   begin
      Saw_Flip_IRQ := False;
      if not IH_Armed then
         return;
      end if;

      --  Read authoritative hardware IH_RB_WPTR directly (avoids any stale
      --  zero-writeback wraparound storm that would rewind IH_RB_RPTR).
      MMIO.Read_Fence;
      WPTR_Bytes := MMIO.Read_Reg (OSS_Base_0, Regs.IH_Reg_RB_WPTR) and Ring_Mask;
      while IH_RPTR_Bytes /= WPTR_Bytes and then Processed < 128 loop
         declare
            Ring_Base : constant Unsigned_64 :=
              (if IH_In_VRAM
               then Boot.VRAM_Virtual + FQ.IH_Ring_VRAM_Offset
               else Boot.IH_DMA_Virtual + Boot.IH_Ring_Offset);
            Base : constant Unsigned_64 := Ring_Base + Unsigned_64 (IH_RPTR_Bytes);
         begin
            for W in 0 .. 7 loop
               DW (W) := MMIO.Read_DMA_U32 (Base + Unsigned_64 (W) * 4);
            end loop;
         end;
         Entry_IV := Regs.Decode_IH_IV (DW);
         IH_Total_IVs := IH_Total_IVs + 1;
         if Regs.Is_DCN_Flip_IRQ (Entry_IV, Active_Pipe) then
            IH_Flip_IVs  := IH_Flip_IVs + 1;
            Saw_Flip_IRQ := True;
            Ack_DCN_Flip_Interrupt (Active_Pipe);
         elsif Regs.Is_DCN_VLine0_IRQ (Entry_IV, Active_Pipe) then
            IH_VLine_IVs := IH_VLine_IVs + 1;
            Ack_DCN_VLine0_Interrupt (Active_Pipe);
         elsif PM4.Is_GFX_EOP_IRQ (Entry_IV) then
            IH_GFX_EOP_IVs := IH_GFX_EOP_IVs + 1;
         elsif PM4.Is_SDMA0_Trap_IRQ (Entry_IV) then
            IH_SDMA_Trap_IVs := IH_SDMA_Trap_IVs + 1;
         else
            declare
               HPD : constant DDC.HPD_IRQ_Match := DDC.Decode_HPD_IRQ (Entry_IV);

               procedure Dispatch_HPD_Pin (Pin : DDC.HPD_Index) is
                  Stat : constant Unsigned_32 :=
                    MMIO.Read_Reg (0, DDC.HPD_Int_Status_Reg (DMU_Base_2, Pin));
                  Conn : constant Boolean := DDC.HPD_Connected (Stat);
                  Filt : DDC.HPD_Filter_Result;
               begin
                  HPD_IRQs := HPD_IRQs + 1;
                  DDC.Note_HPD_Event (HPD_States (Pin), Conn, Now_Ms, Filt);
                  Program_HPD_Pin_IRQ (Pin, Conn);
                  if Filt.Storm_Mask then
                     Log ("radeon-gpu: HPD" & Img (Pin) & " storm detected; masking IRQ for 60 s",
                          CuBit.Log_Records.Warning);
                  elsif Filt.Changed then
                     Log ("radeon-gpu: HPD" & Img (Pin) & " IRQ edge connected=" &
                          Boolean'Image (Conn));
                     HPD_Reprobe_Due := True;
                  end if;
               end Dispatch_HPD_Pin;

               Handled_Fallback : Boolean := False;
            begin
               if HPD.Matched and then not HPD.Is_RX then
                  Dispatch_HPD_Pin (HPD.Pin);
               elsif HPD.Matched and then HPD.Is_RX then
                  --  Ack HPD RX short pulse (DP AUX / HPD_RX) cleanly so it never re-fires.
                  declare
                     Stat : constant Unsigned_32 :=
                       MMIO.Read_Reg (0, DDC.HPD_Int_Status_Reg (DMU_Base_2, HPD.Pin));
                     Conn : constant Boolean := DDC.HPD_Connected (Stat);
                  begin
                     MMIO.Write_Reg
                       (0, DDC.HPD_Int_Control_Reg (DMU_Base_2, HPD.Pin),
                        DDC.Encode_HPD_Int_Control
                          (Currently_Connected => Conn,
                           Enable_IRQ          => not HPD_States (HPD.Pin).Masked,
                           Ack                 => False)
                        or DDC.HPD_RX_Int_Ack_Bit);
                  end;
               elsif Entry_IV.Client_ID = Regs.SOC15_IH_CLIENTID_DCE then
                  --  Fallback: scan HPD_INT_STATUS across all pins in case a DCN
                  --  variant reports HPD under a different SRCID.
                  for Pin in DDC.HPD_Index loop
                     if DDC.HPD_Int_Pending (MMIO.Read_Reg (0, DDC.HPD_Int_Status_Reg (DMU_Base_2, Pin))) then
                        if not HPD_Fallback_Logged then
                           HPD_Fallback_Logged := True;
                           Log ("radeon-gpu: HPD IRQ matched via status scan src=" &
                                Hex (Unsigned_64 (Entry_IV.Src_ID), 2) &
                                " ctx=" & Hex (Unsigned_64 (Entry_IV.Src_Data_0), 8));
                        end if;
                        Dispatch_HPD_Pin (Pin);
                        Handled_Fallback := True;
                     end if;
                  end loop;
                  if not Handled_Fallback and then IH_Unmatched_Logs < 4 then
                     IH_Unmatched_Logs := IH_Unmatched_Logs + 1;
                     Log ("radeon-gpu: [stage 3] IH IV client=" & Hex (Unsigned_64 (Entry_IV.Client_ID), 2) &
                          " src=" & Hex (Unsigned_64 (Entry_IV.Src_ID), 2) &
                          " ring=" & Hex (Unsigned_64 (Entry_IV.Ring_ID), 2) &
                          " dw0=" & Hex (Unsigned_64 (DW (0)), 8) &
                          " dw4=" & Hex (Unsigned_64 (DW (4)), 8));
                  end if;
               elsif IH_Unmatched_Logs < 4 then
                  IH_Unmatched_Logs := IH_Unmatched_Logs + 1;
                  Log ("radeon-gpu: [stage 3] IH IV client=" & Hex (Unsigned_64 (Entry_IV.Client_ID), 2) &
                       " src=" & Hex (Unsigned_64 (Entry_IV.Src_ID), 2) &
                       " ring=" & Hex (Unsigned_64 (Entry_IV.Ring_ID), 2) &
                       " dw0=" & Hex (Unsigned_64 (DW (0)), 8) &
                       " dw4=" & Hex (Unsigned_64 (DW (4)), 8));
               end if;
            end;
         end if;
         IH_RPTR_Bytes := (IH_RPTR_Bytes + 32) and Ring_Mask;
         Processed := Processed + 1;
      end loop;

      if Processed > 0 then
         --  Writing RPTR with RPTR_REARM=1 re-arms MSI cleanly.
         MMIO.Write_Reg (OSS_Base_0, Regs.IH_Reg_RB_RPTR, IH_RPTR_Bytes);
      end if;
   end Drain_IH_Ring;

   function Slot_Scanout_MC (Item : FQ.Buffer_Index) return Unsigned_64 is
   begin
      return FQ.Slot_MC_Address (FB_MC_Base, Item);
   end Slot_Scanout_MC;

   --  Upgrade triple-buffered scanout backing buffers to coherent WB DDR5 DMA
   --  slabs mapped in GFXHUB 2.1 VMID 0 flat GART for hardware SDMA 5.2.6 DMA
   --  blits into BAR0 VRAM. Never touches MMHUB or DCN VM registers; DCN 3.1.5
   --  remains on verified BAR0 VRAM scanout. Verified off-screen with a 4 KiB
   --  sentinel copy before activation.
   procedure Try_Upgrade_SDMA_Scanout is
      New_Mem   : array (FQ.Buffer_Index) of MO.Memory := [others => MO.No_Memory];
      New_VA    : array (FQ.Buffer_Index) of Unsigned_64 := [others => 0];
      New_Page  : array (FQ.Buffer_Index) of SP.Page_Index := [others => 0];
      Alloc_OK  : array (FQ.Buffer_Index) of Boolean := [others => False];
      All_OK    : Boolean := True;
      Pages_N   : Natural;
      G_Start   : Unsigned_64;
      G_End     : Unsigned_64;
      G_Start_P : Unsigned_64;
      G_End_P   : Unsigned_64;
      PT_PA     : Unsigned_64;
      PT_Entry  : Unsigned_64;
      Def_PA    : Unsigned_64;
      Def_PTE   : Unsigned_64;
      Ack       : Unsigned_32;
      Probe_Off : constant Unsigned_64 := FQ.Scratch_VRAM_Offset + 65_536;
      Sent0     : Unsigned_32 := 0;
      Sent1     : Unsigned_32 := 0;
      Ignore_B  : Boolean;
      Ignore_O  : MO_A.Outcome;
      pragma Unreferenced (Ignore_B, Ignore_O);

      procedure Cleanup_New is
      begin
         for I in FQ.Buffer_Index loop
            if MO.Valid (New_Mem (I)) then
               Ignore_O := MO.Revoke (New_Mem (I));
               Ignore_B := MO.Close (New_Mem (I));
            end if;
            if Alloc_OK (I) and then Pages_N in SP.Alloc_Pages
              and then New_Page (I) <= SP.Total_Pages - Pages_N
            then
               SP.Free_Run (Sysmem, New_Page (I), Pages_N);
            end if;
         end loop;
      end Cleanup_New;
   begin
      if Scanout_ZC_Tried then
         return;
      end if;
      Scanout_ZC_Tried := True;

      if not SDMA_Online or else not MMIO_Mapped or else not VRAM_Mapped or else not Pipe_Found
        or else FB_MC_Base = 0 or else FB_Top_MC < FB_MC_Base or else FB_VRAM_Offset = 0
        or else Frame_Pages = 0 or else Frame_Pages > 8_192
        or else FB_Top_MC >= Unsigned_64'Last - VM.GART_Aperture_Bytes
      then
         return;
      end if;

      Pages_N   := Natural (Frame_Pages);
      G_Start   := FB_Top_MC + 1;
      G_End     := G_Start + VM.GART_Aperture_Bytes - 1;
      G_Start_P := Shift_Right (G_Start, 12);
      G_End_P   := Shift_Right (G_End, 12);
      PT_PA     := (FB_VRAM_Offset + FQ.GART_PT_VRAM_Offset) and VM.Page_Addr_Mask;
      PT_Entry  := PT_PA or VM.PTE_Valid_Bit;
      Def_PA    := (FB_VRAM_Offset + FQ.Scratch_VRAM_Offset) and VM.Page_Addr_Mask;
      Def_PTE   := VM.Encode_VRAM_PTE (Def_PA, Readable => True, Writeable => False);

      --  1. Allocate 3 x Frame_Pages coherent WB DDR5 scanout slots from Sysmem.
      for I in FQ.Buffer_Index loop
         declare
            First_S : SP.Slab_Index;
            Last_S  : SP.Slab_Index;
            OK_Run  : Boolean;
         begin
            SP.Alloc_Run (Sysmem, Pages_N, New_Page (I), First_S, Last_S, OK_Run);
            if not OK_Run then
               All_OK := False;
               exit;
            end if;
            Alloc_OK (I) := True;
            if not Ensure_Sysmem_Slabs (First_S, Last_S) then
               All_OK := False;
               exit;
            end if;
            New_VA (I) := SP.Page_Virtual (New_Page (I));
            MMIO.Fill_32 (New_VA (I), Frame_Bytes, 0);
            if MO.Wrap_Owned
                 (MO.Own_Process, To_Address (Integer_Address (New_VA (I))),
                  MO_A.Page_Count (Pages_N), Writable => True,
                  Item => New_Mem (I), Grant => True) /= MO_A.Done
            then
               All_OK := False;
               exit;
            end if;
         end;
      end loop;

      if not All_OK then
         Cleanup_New;
         Log ("radeon-gpu: SDMA GART scanout skipped (sysmem slab alloc failed; keeping CPU copy)",
              CuBit.Log_Records.Warning);
         return;
      end if;

      --  2. Populate 32,768-entry flat GFXHUB VMID 0 GART page table in VRAM.
      for P in 0 .. VM.GART_Aperture_Pages - 1 loop
         MMIO.Write_VRAM_U64 (FQ.GART_PT_VRAM_Offset + Unsigned_64 (P) * 8, Def_PTE);
      end loop;
      for I in FQ.Buffer_Index loop
         declare
            Slot_GART_Base : constant Unsigned_64 := Unsigned_64 (I) * 8_192;
         begin
            for P in 0 .. Pages_N - 1 loop
               declare
                  PA : constant Unsigned_64 := SP.Resolve_Page_Phys (Sysmem, New_Page (I) + P);
               begin
                  if PA = 0 or else (PA and not VM.Page_Addr_Mask) /= 0 then
                     Cleanup_New;
                     return;
                  end if;
                  MMIO.Write_VRAM_U64
                    (FQ.GART_PT_VRAM_Offset + (Slot_GART_Base + Unsigned_64 (P)) * 8,
                     VM.Encode_GART_PTE (PA, Writeable => True, Snooped => True));
               end;
            end loop;
         end;
      end loop;
      Flush_HDP_Write;

      --  3. Program ONLY GFXHUB 2.1 VMID 0 GART (zero MMHUB or DCN writes!)
      --     and flush GFXHUB VMID 0 L1/L2 TLB.
      MMIO.Write_Reg (GC_Base_0, VM.GC_Reg_VM_Context0_PT_Base_Lo,
                      Unsigned_32 (PT_Entry and 16#FFFF_FFFF#));
      MMIO.Write_Reg (GC_Base_0, VM.GC_Reg_VM_Context0_PT_Base_Hi,
                      Unsigned_32 (Shift_Right (PT_Entry, 32) and 16#FFFF_FFFF#));
      MMIO.Write_Reg (GC_Base_0, VM.GC_Reg_VM_Context0_PT_Start_Lo,
                      Unsigned_32 (G_Start_P and 16#FFFF_FFFF#));
      MMIO.Write_Reg (GC_Base_0, VM.GC_Reg_VM_Context0_PT_Start_Hi,
                      Unsigned_32 (Shift_Right (G_Start_P, 32) and 16#FFFF_FFFF#));
      MMIO.Write_Reg (GC_Base_0, VM.GC_Reg_VM_Context0_PT_End_Lo,
                      Unsigned_32 (G_End_P and 16#FFFF_FFFF#));
      MMIO.Write_Reg (GC_Base_0, VM.GC_Reg_VM_Context0_PT_End_Hi,
                      Unsigned_32 (Shift_Right (G_End_P, 32) and 16#FFFF_FFFF#));
      MMIO.Write_Reg (GC_Base_0, VM.GC_Reg_VM_Invalidate_Eng0_Req,
                      VM.Encode_VM_Invalidate_Req (1));
      for Poll in 1 .. 5_000 loop
         Ack := MMIO.Read_Reg (GC_Base_0, VM.GC_Reg_VM_Invalidate_Eng0_Ack);
         exit when (Ack and 1) = 1;
      end loop;

      --  4. Off-screen 4 KiB SDMA 5.2.6 sentinel verification: write two known
      --     dwords into coherent DDR5 slot 0, DMA-copy via GART to VRAM scratch,
      --     and confirm exact readback before enabling SDMA scanout blits.
      MMIO.Write_DMA_U32 (New_VA (0), 16#CAFE_BABE#);
      MMIO.Write_DMA_U32 (New_VA (0) + 4, 16#1337_C0DE#);
      MMIO.Write_Fence;
      MMIO.Write_VRAM_U32 (Probe_Off, 0);
      MMIO.Write_VRAM_U32 (Probe_Off + 4, 0);
      Flush_HDP_Write;

      if SDMA_Copy_GART_To_VRAM (G_Start, Probe_Off, 4_096) then
         Invalidate_HDP_Read;
         Sent0 := MMIO.Read_VRAM_U32 (Probe_Off);
         Sent1 := MMIO.Read_VRAM_U32 (Probe_Off + 4);
      end if;

      MMIO.Write_DMA_U32 (New_VA (0), 0);
      MMIO.Write_DMA_U32 (New_VA (0) + 4, 0);
      MMIO.Write_Fence;

      if Sent0 /= 16#CAFE_BABE# or else Sent1 /= 16#1337_C0DE# then
         Cleanup_New;
         Log ("radeon-gpu: SDMA GART sentinel mismatch (" &
              Hex (Unsigned_64 (Sent0), 8) & "/" & Hex (Unsigned_64 (Sent1), 8) &
              "); keeping CPU BAR0 copy",
              CuBit.Log_Records.Warning);
         return;
      end if;

      --  4b. Off-screen 2D LINEAR_SUB_WINDOW sentinel check (4x4 rect at (2,1), pitch 64 px).
      declare
         Sub_Dst_Off : constant Unsigned_64 := Probe_Off + 4_096;
         Sub_Dst_MC  : constant Unsigned_64 := FQ.VRAM_MC_Address (FB_MC_Base, Sub_Dst_Off);
         Px_Off      : constant Unsigned_64 := (1 * 64 + 2) * 4;
         Sub_Val     : Unsigned_32 := 0;
         Sub_OK      : Boolean := False;
      begin
         MMIO.Write_DMA_U32 (New_VA (0) + Px_Off, 16#FEED_FACE#);
         MMIO.Write_Fence;
         MMIO.Write_VRAM_U32 (Sub_Dst_Off + Px_Off, 0);
         Flush_HDP_Write;
         Sub_OK := SDMA_Copy_Subwin_GART_To_VRAM
           (Src_Base_MC => G_Start, Dst_Base_MC => Sub_Dst_MC,
            Pitch_Pixels => 64, Slice_Pixels => 64 * 8,
            X => 2, Y => 1, Width => 4, Height => 4);
         if Sub_OK then
            Invalidate_HDP_Read;
            Sub_Val := MMIO.Read_VRAM_U32 (Sub_Dst_Off + Px_Off);
         end if;
         MMIO.Write_DMA_U32 (New_VA (0) + Px_Off, 0);
         MMIO.Write_Fence;
         Scanout_SDMA_Subwin := Sub_Val = 16#FEED_FACE#;
         if not Scanout_SDMA_Subwin then
            declare
               Found_Off : Unsigned_64 := 16#FFFF#;
               Flt       : constant Unsigned_32 :=
                 MMIO.Read_Reg (GC_Base_0, VM.GC_Reg_VM_L2_Fault_Status);
            begin
               for Off in 0 .. 1_023 loop
                  if MMIO.Read_VRAM_U32 (Sub_Dst_Off + Unsigned_64 (Off) * 4) = 16#FEED_FACE# then
                     Found_Off := Unsigned_64 (Off) * 4;
                     exit;
                  end if;
               end loop;
               Log ("radeon-gpu: SDMA subwin2d probe ok=" & Boolean'Image (Sub_OK) &
                    " val=" & Hex (Unsigned_64 (Sub_Val), 8) &
                    " found_off=" & Hex (Found_Off, 4) &
                    " flt=" & Hex (Unsigned_64 (Flt), 8));
            end;
         end if;
      end;

      --  5. Verified! Swap scanout backing buffers to coherent DDR5 slots.
      for I in FQ.Buffer_Index loop
         if Scanout_VA (I) /= 0 then
            MMIO.Copy_Bytes_To_WC (Scanout_VA (I), New_VA (I), Frame_Bytes);
         end if;
         if MO.Valid (Scanout_Mem (I)) then
            Ignore_O := MO.Unmap (Scanout_Mem (I));
            Ignore_B := MO.Close (Scanout_Mem (I));
         end if;
         Scanout_Mem (I)        := New_Mem (I);
         Scanout_VA (I)         := New_VA (I);
         Slot_Dirty (I)         := False;
      end loop;
      GART_Start_MC     := G_Start;
      GART_End_MC       := G_End;
      Scanout_SDMA_Copy := True;
      Log ("radeon-gpu: SDMA 5.2.6 coherent-sysmem GART blit VERIFIED & ACTIVE gart=" &
           Hex (GART_Start_MC) & ".." & Hex (GART_End_MC) &
           " pages=" & Img (Pages_N) & "x3 subwin2d=" &
           Boolean'Image (Scanout_SDMA_Subwin));
   end Try_Upgrade_SDMA_Scanout;

   procedure Service_Flips is
      Saw_IRQ    : Boolean := False;
      Now        : constant Unsigned_64 := Now_Us;
      Target_MC  : Unsigned_64;
      Inuse_MC   : Unsigned_64;
      Latched_Id : FQ.Buffer_Index;
   begin
      Drain_IH_Ring (Saw_IRQ);

      if not Flip_State.Ready or else not Flip_State.Owed then
         return;
      end if;

      Target_MC := Slot_Scanout_MC (Flip_State.Armed_Slot);
      Inuse_MC  := Read_Surface_Inuse_MC (Active_Pipe);

      --  Require either a real DCN flip IRQ or BOTH SURFACE_FLIP_PENDING=0
      --  and SURFACE_INUSE=Target_MC (never release the previous buffer early
      --  while hardware is still scanning it out).
      if Saw_IRQ or else (not Flip_Is_Pending (Active_Pipe) and then Inuse_MC = Target_MC) then
         FQ.Complete (Flip_State, From_IRQ => Saw_IRQ, Latched => Latched_Id);
         declare
            Delta_Us : Unsigned_64;
            Timing   : PT.Timing;
         begin
            if Last_Latch_Us /= 0 and then Now > Last_Latch_Us then
               Delta_Us := Now - Last_Latch_Us;
               if Nominal_Period_Us > 0
                 and then Delta_Us >= (Nominal_Period_Us * 7) / 8
                 and then Delta_Us <= (Nominal_Period_Us * 9) / 8
               then
                  Last_Period_Us := Delta_Us;
               end if;
            end if;
            Last_Latch_Us := Now;
            Timing :=
              (Source      => PT.Hardware_Latch,
               Armed_Us    => Flip_State.Submitted_Us,
               Latched_Us  => Unsigned_64'Max (Flip_State.Submitted_Us, Now),
               Observed_Us => Unsigned_64'Max (Flip_State.Submitted_Us, Now),
               Period      => PT.Period_Us (Unsigned_64'Min (Last_Period_Us, PT.Maximum_Period_Us)));
            Answer_Present (GPU_Status_OK, Timing);
         end;
         return;
      end if;

      --  Check watchdog deadline / stall diagnostics.
      if Now >= Flip_State.Submitted_Us then
         declare
            Owed_Us : constant Unsigned_64 := Now - Flip_State.Submitted_Us;
         begin
            --  While the monitor is disconnected or retraining, never let a
            --  paused OTG trip the 1 s stall timeout and fault display.svc.
            if Link_Recovery.Phase /= DDC.Link_Lit
              and then Owed_Us >= Unsigned_64'Max (Nominal_Period_Us * 2, 33_334)
            then
               FQ.Complete (Flip_State, From_IRQ => False, Latched => Latched_Id);
               Last_Latch_Us := Now;
               Answer_Present (GPU_Status_OK);
               return;
            end if;
            if Owed_Us >= Present_Deadline_Us then
               Log ("radeon-gpu: flip STALLED > 1s slot=" & Img (Flip_State.Armed_Slot) &
                    " target_mc=" & Hex (Target_MC) &
                    " inuse_mc=" & Hex (Inuse_MC) &
                    " ih_ivs=" & Img64 (IH_Total_IVs) &
                    " flip_ivs=" & Img64 (IH_Flip_IVs),
                    CuBit.Log_Records.Warning);
               FQ.Cancel_Stalled (Flip_State);
               Answer_Present (GPU_Status_Stalled);
            elsif Owed_Us >= Stall_Report_Us and then Now - Last_Stall_Log_Us >= Present_Deadline_Us then
               Last_Stall_Log_Us := Now;
               Log ("radeon-gpu: flip late owed_ms=" & Img64 (Owed_Us / 1_000) &
                    " target_mc=" & Hex (Target_MC) &
                    " inuse_mc=" & Hex (Inuse_MC),
                    CuBit.Log_Records.Warning);
            end if;
         end;
      end if;
   end Service_Flips;

   procedure Maybe_Log_Stats is
      T : constant Unsigned_64 := Now_Ms;
   begin
      if T < Last_Stats_Ms + Stats_Interval_Ms then
         return;
      end if;
      Last_Stats_Ms := T;
      Stats_Tick_Count := Stats_Tick_Count + 1;
      --  Lightweight HPO FRL5 error-delta watchdog: pure MMIO check every 5 s,
      --  plus 4-byte idle-only SCDC check every 60 s so any silent black flash
      --  immediately reveals OPTC/TB underflow vs RS-FEC/CED cable errors.
      if Active_Transport = MS.HDMI_FRL and then Link_Recovery.Phase = DDC.Link_Lit then
         declare
            Optc_Val  : constant Unsigned_32 :=
              MMIO.Read_Reg (DMU_Base_2, MS.Reg_OPTC0_INPUT_GLOBAL_CNTL);
            TBErr_Val : constant Unsigned_32 :=
              MMIO.Read_Reg (DMU_Base_3, DMC.Reg_HDMI_TB_ENC_INPUT_FIFO_ST);
            Meter_Val : constant Unsigned_32 :=
              MMIO.Read_Reg (DMU_Base_3, DMC.Reg_HDMI_FRL_ENC_METER_STATUS);
         begin
            if (Optc_Val /= 0 and then Optc_Val /= Last_FRL_OPTC)
              or else (TBErr_Val /= 0 and then TBErr_Val /= Last_FRL_TBErr)
            then
               Last_FRL_OPTC  := Optc_Val;
               Last_FRL_TBErr := TBErr_Val;
               Log ("radeon-gpu: HPO FRL MMIO ERROR DELTA" &
                    " optc=" & Hex (Unsigned_64 (Optc_Val), 8) &
                    " tberr=" & Hex (Unsigned_64 (TBErr_Val), 2) &
                    " mb=" & Hex (Unsigned_64 (Meter_Val), 4),
                    CuBit.Log_Records.Warning);
            end if;
            if T >= Last_FRL_SCDC_Ms + 60_000
              and then not Flip_State.Owed
              and then GFX_Flight_Count = 0
            then
               Last_FRL_SCDC_Ms := T;
               declare
                  S_Stat, S_Upd : Unsigned_8 := 0;
                  RSED          : Unsigned_16 := 0;
                  OK_S          : Boolean := False;
                  pragma Unreferenced (OK_S);
               begin
                  OK_S := Read_SCDC_Byte (Active_DDC, MS.SCDC_Status_Flags_0_Reg, S_Stat);
                  OK_S := Read_SCDC_Byte (Active_DDC, MS.SCDC_Update_0_Reg, S_Upd);
                  RSED := Read_SCDC_Err_Word (Active_DDC, MS.SCDC_RS_Corr_Cnt_L_Reg, MS.SCDC_RS_Corr_Cnt_H_Reg);
                  if ((RSED and 16#7FFF#) /= 0 and then RSED /= Last_FRL_RSED)
                    or else (S_Stat and 16#1E#) /= 16#1E#
                    or else (S_Upd and 16#30#) /= 0
                  then
                     declare
                        CED0 : constant Unsigned_16 :=
                          Read_SCDC_Err_Word (Active_DDC, MS.SCDC_Err_Det_0_L_Reg, MS.SCDC_Err_Det_0_H_Reg);
                        CED1 : constant Unsigned_16 :=
                          Read_SCDC_Err_Word (Active_DDC, MS.SCDC_Err_Det_1_L_Reg, MS.SCDC_Err_Det_1_H_Reg);
                        CED2 : constant Unsigned_16 :=
                          Read_SCDC_Err_Word (Active_DDC, MS.SCDC_Err_Det_2_L_Reg, MS.SCDC_Err_Det_2_H_Reg);
                        CED3 : constant Unsigned_16 :=
                          Read_SCDC_Err_Word (Active_DDC, MS.SCDC_Err_Det_3_L_Reg, MS.SCDC_Err_Det_3_H_Reg);
                     begin
                        Last_FRL_RSED := RSED;
                        Log ("radeon-gpu: HPO FRL SCDC DELTA" &
                             " s0=" & Hex (Unsigned_64 (S_Stat), 2) &
                             " upd0=" & Hex (Unsigned_64 (S_Upd), 2) &
                             " rsed=" & Hex (Unsigned_64 (RSED), 4) &
                             " ced=" & Hex (Unsigned_64 (CED0), 4) & "/" &
                             Hex (Unsigned_64 (CED1), 4) & "/" &
                             Hex (Unsigned_64 (CED2), 4) & "/" &
                             Hex (Unsigned_64 (CED3), 4) &
                             " optc=" & Hex (Unsigned_64 (Optc_Val), 8) &
                             " tberr=" & Hex (Unsigned_64 (TBErr_Val), 2),
                             CuBit.Log_Records.Warning);
                     end;
                  end if;
               end;
            end if;
         end;
      end if;
      --  Emit routine stats every 30 s (every 6th 5 s tick) so logstore stays fast.
      if Stats_Tick_Count mod 6 /= 1 then
         return;
      end if;
      if Flip_State.Total_Flips > 0 or else Cursor_Moves > 0 then
         declare
            Wptr_MMIO : constant Unsigned_32 :=
              (if IH_Armed then MMIO.Read_Reg (OSS_Base_0, Regs.IH_Reg_RB_WPTR) else 0);
            Wptr_WB   : constant Unsigned_32 :=
              (if not IH_Armed then 0
               elsif IH_In_VRAM then MMIO.Read_VRAM_U32 (FQ.IH_WPTR_VRAM_Offset)
               else MMIO.Read_DMA_U32 (Boot.IH_DMA_Virtual + Boot.IH_WPTR_Offset));
            Flip_Int  : constant Unsigned_32 :=
              (if Pipe_Found
               then MMIO.Read_Reg (DMU_Base_2, Regs.HUBP_Reg (Active_Pipe, Regs.HUBPREQ0_SURFACE_FLIP_INT))
               else 0);
         begin
            declare
               GFX_Avg_Us : constant Unsigned_64 :=
                 (if GFX_Win_Count > 0 then GFX_Win_Total_Us / GFX_Win_Count else 0);
               Live_Clk   : Unsigned_32 := 0;
               Clk_OK     : Boolean := False;
               pragma Unreferenced (Clk_OK);
            begin
               if SMU_Online then
                  Clk_OK := Send_SMU_Msg (PSP.PPSMC_MSG_Get_GfxClk_Freq, 0, Live_Clk);
               end if;
               Log ("radeon-gpu: stats flips=" & Img64 (Flip_State.Total_Flips) &
                    " zc=" & Img64 (Zero_Copy_Flips) &
                    " irq=" & Img64 (Flip_State.IRQ_Completions) &
                    " poll=" & Img64 (Flip_State.Poll_Completions) &
                    " msi=" & Img64 (MSI_Notifs) &
                    " copy_us=" & Img64 (Last_Copy_Us) & "/" & Img64 (Max_Copy_Us) &
                    " gfx_us=" & Img64 (GFX_Avg_Us) & "/" & Img64 (GFX_Win_Max_Us) &
                    " clk=" & Img (Natural (Live_Clk)) & "MHz" &
                    " cursor=" & Img64 (Cursor_Moves) &
                    " ih_ivs=" & Img64 (IH_Total_IVs) &
                    " eop=" & Img64 (IH_GFX_EOP_IVs) &
                    " wptr=" & Hex (Unsigned_64 (Wptr_MMIO), 4) & "/" & Hex (Unsigned_64 (Wptr_WB), 4) &
                    " fint=" & Hex (Unsigned_64 (Flip_Int), 6));
               GFX_Win_Count    := 0;
               GFX_Win_Total_Us := 0;
               GFX_Win_Max_Us   := 0;
               --  Pure MMIO link health only: never run blocking DDC/I2C SCDC
               --  reads on the hot loop (12 I2C transactions stall ~20 ms).
               if Active_Transport = MS.HDMI_FRL and then Link_Recovery.Phase = DDC.Link_Lit then
                  Log ("radeon-gpu: HPO FRL live" &
                       " f2=" & Hex (Unsigned_64 (MMIO.Read_Reg (DMU_Base_3, DMC.Reg_HDMI_FRL_ENC_CONFIG2)), 8) &
                       " mb=" & Hex (Unsigned_64 (MMIO.Read_Reg (DMU_Base_3, DMC.Reg_HDMI_FRL_ENC_METER_STATUS)), 4) &
                       " optc=" & Hex (Unsigned_64 (MMIO.Read_Reg (DMU_Base_2, MS.Reg_OPTC0_INPUT_GLOBAL_CNTL)), 8) &
                       " tberr=" & Hex (Unsigned_64 (MMIO.Read_Reg (DMU_Base_3, DMC.Reg_HDMI_TB_ENC_INPUT_FIFO_ST)), 2));
               end if;
            end;
         end;
      end if;
   end Maybe_Log_Stats;

   ---------------------------------------------------------------------------
   --  IPC Handlers (0x0A03..0x0A15 — native CuBit display/GPU protocol)
   ---------------------------------------------------------------------------
   procedure Reply_Status (Sender : Process_ID; Label : Unsigned_32; Code : Unsigned_64) is
      Msg     : Message := NULL_MESSAGE;
      Ignored : Boolean;
      pragma Unreferenced (Ignored);
   begin
      Msg.tag := (label => Label, length => 1, protocol => 0, ipc => <>, reserved => 0);
      Msg.words := [Code, 0, 0, 0];
      Ignored := HIPC.Answer_Current (Sender, Msg);
   end Reply_Status;

   function Current_Catalog return OD.Catalog is
      C : OD.Catalog;
   begin
      if Pipe_Found and then Flip_State.Ready then
         C.Count := 1;
         C.Items (1) :=
           (Role              => OD.Backend_Ready,
            Source            => OD.Radeon_Display,
            Native_Number     => 0,
            Advertised_Width  => OD.Extent (Screen_Width),
            Advertised_Height => OD.Extent (Screen_Height),
            Width_MM          => (if EDID_Valid then OD.Millimetres (Monitor_Size.Width_MM) else 0),
            Height_MM         => (if EDID_Valid then OD.Millimetres (Monitor_Size.Height_MM) else 0),
            Connection        => OD.Lit,
            Connector         => OD.HDMI,
            Current_Width     => OD.Extent (Screen_Width),
            Current_Height    => OD.Extent (Screen_Height));
         for Pin in DDC.HPD_Index loop
            if Pin /= Active_HPD
              and then Secondary_Ports (Pin).Connected
              and then C.Count < OD.Output_Count'Last
            then
               C.Count := C.Count + 1;
               C.Items (C.Count) :=
                 (Role              => OD.Detected_Only,
                  Source            => OD.Radeon_Display,
                  Native_Number     => OD.Native_Output_Number (Pin + 1),
                  Advertised_Width  => Secondary_Ports (Pin).Best_W,
                  Advertised_Height => Secondary_Ports (Pin).Best_H,
                  Width_MM          => Secondary_Ports (Pin).Width_MM,
                  Height_MM         => Secondary_Ports (Pin).Height_MM,
                  Connection        => OD.Connected_Not_Lit,
                  Connector         => Secondary_Ports (Pin).Connector);
            end if;
         end loop;
      end if;
      return C;
   end Current_Catalog;

   ---------------------------------------------------------------------------
   --  3D Render Service (0x0A20..0x0A32 + CuBit.Channels / CuBit.GPU_Queues)
   ---------------------------------------------------------------------------
   --  Cross-session zero-copy surface export token counter (mixed via SplitMix64).
   Export_Token_Seq   : Unsigned_64 := 0;

   procedure Mint_Export_Token (Tok_Lo, Tok_Hi : out Unsigned_64) is
      function Mix64 (X : Unsigned_64) return Unsigned_64 is
         Z : Unsigned_64 := X + 16#9E37_79B9_7F4A_7C15#;
      begin
         Z := (Z xor Shift_Right (Z, 30)) * 16#BF58_476D_1CE4_E5B9#;
         Z := (Z xor Shift_Right (Z, 27)) * 16#94D0_49BB_1331_11EB#;
         return Z xor Shift_Right (Z, 31);
      end Mix64;
   begin
      Export_Token_Seq := Export_Token_Seq + 1;
      Tok_Lo := Mix64 (Scanout_Secret_Lo xor Now_Us xor Export_Token_Seq);
      Tok_Hi := Mix64 (Scanout_Secret_Hi xor Shift_Left (Export_Token_Seq, 17) xor Tok_Lo);
      if Tok_Lo = 0 and then Tok_Hi = 0 then
         Tok_Lo := 16#5241_4445_4F4E_5346#;
      end if;
   end Mint_Export_Token;

   procedure Release_BO_Backing
     (BO_Idx      : RS.BO_Slot;
      Free_Sysmem : Boolean := True)
   is
      Ignore   : Boolean;
      Ignore_O : MO_A.Outcome;
      pragma Unreferenced (Ignore, Ignore_O);
   begin
      if MO.Valid (BO_Mem (BO_Idx)) then
         if BO_Sysmem (BO_Idx) then
            Ignore_O := MO.Revoke (BO_Mem (BO_Idx));
         end if;
         Ignore := MO.Close (BO_Mem (BO_Idx));
         BO_Mem (BO_Idx) := MO.No_Memory;
      end if;
      if Free_Sysmem and then BO_Sysmem (BO_Idx) and then BO_Page_Count (BO_Idx) in SP.Alloc_Pages
        and then BO_Start_Page (BO_Idx) <= SP.Total_Pages - BO_Page_Count (BO_Idx)
      then
         SP.Free_Run (Sysmem, BO_Start_Page (BO_Idx), BO_Page_Count (BO_Idx));
      end if;
      if not BO_Sysmem (BO_Idx) and then BO_VA (BO_Idx) /= 0 and then Legacy_VRAM_BOs > 0 then
         Legacy_VRAM_BOs := Legacy_VRAM_BOs - 1;
      end if;
      BO_VA (BO_Idx) := 0;
      BO_Sysmem (BO_Idx) := False;
      BO_Start_Page (BO_Idx) := 0;
      BO_Page_Count (BO_Idx) := 0;
      BO_VRAM_Dirty (BO_Idx) := False;
      BO_GPU_Written (BO_Idx) := False;
      BO_DCC_Split_Off (BO_Idx) := 0;
      BO_DCC_VRAM_Off (BO_Idx) := 0;
   end Release_BO_Backing;

   procedure Write_Queue_Status_Line
     (Slot : RS.Session_Slot;
      Ctx  : GQ.Context_Index)
   is
      Link : Session_Queue_Link renames Queue_Links (Slot);
   begin
      if not Link.Chan.Active or else Link.Chan.Own_Base = 0 then
         return;
      end if;
      declare
         Lines : GQ.Status_Lines with Import, Volatile,
           Address => To_Address (Integer_Address (Link.Chan.Own_Base + GQ.Server_Status_At));
         Ver : constant Unsigned_64 := Link.Status_Ver (Ctx);
      begin
         Lines (Ctx).Version     := Ver + 1; -- odd = write in progress
         MMIO.Write_Fence;
         Lines (Ctx).State       :=
           GQ.Context_State'Enum_Rep (if Link.Faulted (Ctx) then GQ.Faulted else GQ.Active);
         Lines (Ctx).Error       := 0;
         Lines (Ctx).Accepted    := Link.Accepted_Val (Ctx);
         Lines (Ctx).Completed   := Link.Completed_Val (Ctx);
         Lines (Ctx).Resets      := 0;
         Lines (Ctx).VM_Timeline := Unsigned_64 (Render_Svc.Sessions (Slot).VM_Generation);
         MMIO.Write_Fence;
         Lines (Ctx).Version     := Ver + 2; -- even = committed snapshot
         Link.Status_Ver (Ctx)   := Ver + 2;
      end;
   end Write_Queue_Status_Line;

   procedure Answer_Held_Wake (Result : GQ.Wake_Result) is
      Msg     : Message := NULL_MESSAGE;
      Ignored : Boolean;
      pragma Unreferenced (Ignored);
   begin
      if not Wake_Owed then
         return;
      end if;
      Msg.tag := (label => GQ.OP_GPU_WAKE, length => 1, protocol => 0, ipc => <>, reserved => 0);
      Msg.words := [GQ.Wake_Result'Enum_Rep (Result), 0, 0, 0];
      Ignored := HIPC.Answer (Wake_Reply, Msg);
      Wake_Owed    := False;
      Wake_Reply   := H.No_Reply;
      Wake_Session := 0;
   end Answer_Held_Wake;

   procedure Cleanup_Session_Runtime (Slot : RS.Session_Slot) is
      Tag : constant Unsigned_64 := Render_Svc.Sessions (Slot).Tag;
   begin
      if Exclusive_Owner = Slot then
         Exclusive_Owner := 0;
      end if;
      for K in GFX_Flight_Index loop
         if GFX_Flights (K).Active and then GFX_Flights (K).Slot = Slot then
            GFX_Flights (K).Orphaned := True;
         end if;
      end loop;
      if Wake_Owed and then Wake_Session = Slot then
         Answer_Held_Wake (GQ.No_Queue);
      end if;
      if Scanout_ZC_Session = Slot then
         Scanout_ZC_Session := 0;
         Scanout_ZC_Bound   := [others => False];
         Scanout_ZC_Tiled   := [others => False];
         Scanout_ZC_DCC     := [others => False];
         Scanout_ZC_Meta_Pitch := [others => 0];
      end if;
      if Queue_Links (Slot).Chan.Active then
         Ch.Close (Queue_Links (Slot).Chan);
      end if;
      Queue_Links (Slot) := (others => <>);
      if Session_Has_PDB2 (Slot) then
         VM.Free_PT_Page (VM_PT_Pool, Session_PDB2_Page (Slot));
         Session_Has_PDB2 (Slot) := False;
      end if;
      if Tag /= 0 then
         VM.Release_Session (VMID_Pool, Tag);
      end if;
      Session_VMID (Slot) := 0;
      for B in RS.BO_Slot loop
         if not Render_Svc.BOs (B).In_Use
           and then (MO.Valid (BO_Mem (B)) or else BO_Sysmem (B))
         then
            Release_BO_Backing (B);
         end if;
      end loop;
   end Cleanup_Session_Runtime;

   function Context_Has_In_Flight
     (Slot : RS.Session_Slot;
      Ctx  : GQ.Context_Index) return Boolean
   is
      Idx : GFX_Flight_Index := GFX_Flight_Head;
   begin
      for N in 1 .. GFX_Flight_Count loop
         if GFX_Flights (Idx).Active
           and then GFX_Flights (Idx).Slot = Slot
           and then GFX_Flights (Idx).Ctx = Ctx
         then
            return True;
         end if;
         Idx := (Idx + 1) mod Max_GFX_In_Flight;
      end loop;
      return False;
   end Context_Has_In_Flight;

   function Start_GFX_Burst_Async
     (Slot           : RS.Session_Slot;
      Ctx            : GQ.Context_Index;
      Item_Count     : Burst_Item_Index;
      Items          : GFX_Burst_Array;
      Defer_Readback : Boolean := False;
      Post_To_Queue  : Boolean := True) return Boolean
   is
      Tag        : constant Unsigned_64 := Render_Svc.Sessions (Slot).Tag;
      Act        : PSP.Power_Action;
      Res        : VM.Acquire_Result;
      Root_MC    : Unsigned_64;
      Fence_MC   : Unsigned_64;
      Start_W    : Unsigned_64;
      Doorbell_W : Unsigned_64;
      Fence_Val  : Unsigned_64;
      Now        : Unsigned_64;
   begin
      if GFX_Flight_Count = Max_GFX_In_Flight then
         return False;
      end if;
      if SMU_Online then
         PSP.Note_Work_Boost (Power_State, Now_Ms, Act);
         Apply_SMU_Action (Act);
      end if;

      --  Synchronize any legacy VRAM-backed BOs from WB RAM to BAR0 VRAM.
      --  Coherent sysmem BOs (BO_Sysmem = True) and zero-copy scanout VRAM
      --  slots (BO_VA = 0) need zero CPU copies (O(1) skip when Legacy_VRAM_BOs = 0).
      if VRAM_Mapped and then Legacy_VRAM_BOs > 0 then
         declare
            Copied_Any : Boolean := False;
         begin
            for B in RS.BO_Slot loop
               if Render_Svc.BOs (B).In_Use
                 and then Render_Svc.BOs (B).Owner_Tag = Tag
                 and then not BO_Sysmem (B)
                 and then Render_Svc.BOs (B).VRAM_Allocated
                 and then BO_VA (B) /= 0
                 and then (Render_Svc.BOs (B).Map_Count > 0
                           or else BO_VRAM_Dirty (B))
               then
                  MMIO.Copy_Bytes_To_WC
                    (Src_Base   => BO_VA (B),
                     Dst_Base   => Boot.VRAM_Virtual + Render_Svc.BOs (B).VRAM_Offset,
                     Byte_Count => Render_Svc.BOs (B).Bytes);
                  Copied_Any := True;
                  if Render_Svc.BOs (B).Map_Count = 0 then
                     BO_VRAM_Dirty (B) := False;
                  end if;
               end if;
            end loop;
            if Copied_Any then
               MMIO.Write_Fence;
               Flush_HDP_Write;
            end if;
         end;
      end if;

      --  Validate every IB in the burst before reserving GFX ring space.
      for K in 1 .. Item_Count loop
         if Items (K).Batch_Bytes < 4
           or else Items (K).Batch_Bytes mod 4 /= 0
           or else Items (K).Batch_Bytes > 4 * 1_024 * 1_024
         then
            return False;
         end if;
      end loop;

      --  Submit ONE PM4 CONTEXT_CONTROL + ACQUIRE_MEM + PFP_SYNC_ME +
      --  [1..8 chained INDIRECT_BUFFER packets] + ONE RELEASE_MEM(Trigger_IRQ=True)
      --  + SWITCH_BUFFER into a single 256-dword commit with ONE doorbell kick.
      if GFX_Online and then Doorbell_Mapped and then VRAM_Mapped
        and then Ensure_Session_PDB2 (Slot)
      then
         Root_MC := FB_VRAM_Offset + PT_Page_VRAM_Offset (Session_PDB2_Page (Slot));
         VM.Acquire_VMID (VMID_Pool, Tag, Root_MC and VM.Page_Addr_Mask, Res);
         if Res.Outcome = VM.All_Busy then
            return False;
         end if;
         Session_VMID (Slot) := Res.VMID;
         if Res.Needs_Flush then
            Program_VMID_Context (Res.VMID, Root_MC);
         end if;

         declare
            Ctx_Pkt   : constant PM4.PM4_Context_Control :=
              PM4.Build_PM4_Context_Control (Has_Ctx_Switch => Res.Needs_Flush);
            Acq_Pkt   : constant PM4.PM4_Acquire_Mem := PM4.Build_PM4_Acquire_Mem_Full;
            Sync_Pkt  : constant PM4.PM4_PFP_Sync_ME := PM4.Build_PM4_PFP_Sync_ME;
            Rel_Pkt   : PM4.PM4_Release_Mem_64;
            Sw_Pkt    : constant PM4.PM4_Switch_Buffer := PM4.Build_PM4_Switch_Buffer;
            Used_DW   : constant Positive :=
              Ctx_Pkt'Length + Acq_Pkt'Length + Sync_Pkt'Length
              + Item_Count * 4 + Rel_Pkt'Length + Sw_Pkt'Length;
            Commit_DW : constant Positive := 256;
            NOP_Word  : constant Unsigned_32 := PM4.Build_PM4_NOP;
            Cur_W     : Unsigned_64;
         begin
            if not PM4.Has_Space (GFX_Ring, Commit_DW) then
               VM.Complete_Job (VMID_Pool, Res.VMID);
               return False;
            end if;
            Now := Now_Us;
            Fence_MC := FQ.VRAM_MC_Address (FB_MC_Base, FQ.WB_VRAM_Offset + WB_Off_GFX_Fence);
            PM4.Reserve_Submit (GFX_Ring, Commit_DW, Now, Start_W, Doorbell_W, Fence_Val);
            Rel_Pkt := PM4.Build_PM4_Release_Mem_64 (Fence_MC, Fence_Val, Trigger_IRQ => True);
            Cur_W := Start_W;
            Write_Ring_Dwords (FQ.GFX_Ring_VRAM_Offset, Cur_W, Ctx_Pkt);
            Cur_W := Cur_W + Ctx_Pkt'Length;
            Write_Ring_Dwords (FQ.GFX_Ring_VRAM_Offset, Cur_W, Acq_Pkt);
            Cur_W := Cur_W + Acq_Pkt'Length;
            Write_Ring_Dwords (FQ.GFX_Ring_VRAM_Offset, Cur_W, Sync_Pkt);
            Cur_W := Cur_W + Sync_Pkt'Length;
            for K in 1 .. Item_Count loop
               declare
                  IB_Pkt : constant PM4.PM4_IB_Packet :=
                    PM4.Build_PM4_Indirect_Buffer
                      (IB_GPU_Addr => Items (K).GPU_VA,
                       IB_Dwords   => Positive (Items (K).Batch_Bytes / 4),
                       VMID        => Res.VMID);
               begin
                  Write_Ring_Dwords (FQ.GFX_Ring_VRAM_Offset, Cur_W, IB_Pkt);
                  Cur_W := Cur_W + IB_Pkt'Length;
               end;
            end loop;
            Write_Ring_Dwords (FQ.GFX_Ring_VRAM_Offset, Cur_W, Rel_Pkt);
            Cur_W := Cur_W + Rel_Pkt'Length;
            Write_Ring_Dwords (FQ.GFX_Ring_VRAM_Offset, Cur_W, Sw_Pkt);
            for Pad in Used_DW .. Commit_DW - 1 loop
               MMIO.Write_VRAM_U32
                 (FQ.GFX_Ring_VRAM_Offset + Unsigned_64 (PM4.Ring_Slot (Start_W + Unsigned_64 (Pad))) * 4,
                  NOP_Word);
            end loop;
            Kick_GFX_Ring (Doorbell_W);

            GFX_Flights (GFX_Flight_Tail) :=
              (Active         => True,
               Orphaned       => False,
               Slot           => Slot,
               Ctx            => Ctx,
               VMID           => Res.VMID,
               Tag            => Tag,
               Item_Count     => Item_Count,
               Items          => Items,
               Doorbell_W     => Doorbell_W,
               Fence_Val      => Fence_Val,
               Submitted_Us   => Now,
               Deadline_Ms    => Now_Ms + 250,
               Defer_Readback => Defer_Readback,
               Post_To_Queue  => Post_To_Queue);
            GFX_Flight_Tail  := (GFX_Flight_Tail + 1) mod Max_GFX_In_Flight;
            GFX_Flight_Count := GFX_Flight_Count + 1;
            return True;
         end;
      end if;

      return False;
   end Start_GFX_Burst_Async;

   procedure Post_GFX_Job_Completion
     (Job     : In_Flight_GFX_State;
      Done_OK : Boolean)
   is
      Sig_R : Ch.Signal_Result;
   begin
      if Job.Post_To_Queue
        and then not Job.Orphaned
        and then Job.Item_Count in Burst_Item_Index
        and then Queue_Links (Job.Slot).Chan.Active
        and then Queue_Links (Job.Slot).Chan.Own_Base /= 0
      then
         declare
            Link     : Session_Queue_Link renames Queue_Links (Job.Slot);
            Comp_Out : Unsigned_32 with Import, Volatile,
              Address => To_Address (Integer_Address (Link.Chan.Own_Base + GQ.Server_Completed_At));
            type Cmp_Array is array (0 .. GQ.Slots - 1) of GQ.Queues.Completion;
            Cmps     : Cmp_Array with Import, Volatile,
              Address => To_Address (Integer_Address (Link.Chan.Own_Base + GQ.Server_Completions_At));
         begin
            if Done_OK then
               Link.Completed_Val (Job.Ctx) := Job.Items (Job.Item_Count).Signal_Val;
            else
               Link.Faulted (Job.Ctx) := True;
            end if;
            Write_Queue_Status_Line (Job.Slot, Job.Ctx);
            for K in 1 .. Job.Item_Count loop
               declare
                  Cmp_Idx : constant Natural :=
                    Natural ((Link.Completed + Unsigned_32 (K - 1)) mod Unsigned_32 (GQ.Slots));
                  Ans     : GQ.Answer := (others => <>);
               begin
                  Ans.Context := Unsigned_32 (Job.Ctx);
                  Ans.Value   := Job.Items (K).Signal_Val;
                  if Done_OK then
                     Ans.Status := GQ.Completion_Status'Enum_Rep (GQ.Completed);
                  else
                     Ans.Status := GQ.Completion_Status'Enum_Rep (GQ.Device_Lost);
                     Ans.Detail := GQ.Fault_Reason'Enum_Rep (GQ.Hang);
                  end if;
                  Cmps (Cmp_Idx) := (Tag => Job.Items (K).Sub_Tag, Answer => Ans);
               end;
            end loop;
            MMIO.Write_Fence;
            Link.Completed := Link.Completed + Unsigned_32 (Job.Item_Count);
            Comp_Out       := Link.Completed;
            if Wake_Owed and then Wake_Session = Job.Slot then
               if Link.Faulted (Wake_Context)
                 or else Link.Completed_Val (Wake_Context) >= Wake_Target
               then
                  Answer_Held_Wake (GQ.Woken);
               end if;
            end if;
            Ch.Signal (Link.Chan, Sync => False, Result => Sig_R);
            if Sig_R = Ch.Ended then
               Cleanup_Session_Runtime (Job.Slot);
            end if;
         end;
      end if;
   end Post_GFX_Job_Completion;

   procedure Recover_GFX_Hang (Reason : String) is
      Action          : PM4.Recovery_Action := PM4.Recovery_None;
      Preserved_Fence : constant Unsigned_64 :=
        Unsigned_64'Max (GFX_Ring.Submitted_Fence, GFX_Ring.Completed_Fence);
      FC              : Unsigned_32;
   begin
      --  Drain any remaining queued GFX jobs cleanly before resetting the CP
      --  so no VMID stays pinned and waiting clients receive Device_Lost/Hang.
      while GFX_Flight_Count > 0 loop
         declare
            Job : constant In_Flight_GFX_State := GFX_Flights (GFX_Flight_Head);
         begin
            GFX_Flights (GFX_Flight_Head).Active := False;
            GFX_Flight_Head  := (GFX_Flight_Head + 1) mod Max_GFX_In_Flight;
            GFX_Flight_Count := GFX_Flight_Count - 1;
            VM.Complete_Job (VMID_Pool, Job.VMID);
            Post_GFX_Job_Completion (Job, Done_OK => False);
         end;
      end loop;

      --  Clear any latched GCVM L2 page-fault status before soft-reset.
      FC := MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_GCVM_L2_FAULT_CNTL);
      MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_GCVM_L2_FAULT_CNTL, FC or PM4.GCVM_L2_Fault_Clear_Bit);

      GFX_Online := False;
      PM4.Note_Engine_Hang (GFX_Recovery, Now_Ms, Action);
      if Action = PM4.Recovery_Soft_Reset_Engine and then VRAM_Mapped and then Doorbell_Mapped then
         Log ("radeon-gpu: GFX hang (" & Reason & ") - attempting bounded soft-reset #" &
              Img64 (GFX_Recovery.Total_Resets), CuBit.Log_Records.Warning);
         Bringup_GFX_Engine (Preserved_Fence => Preserved_Fence, Soft_Reset => True);
         PM4.Record_Reset_Outcome (GFX_Recovery, GFX_Online);
         if GFX_Online then
            Log ("radeon-gpu: GFX soft-reset recovery SUCCEEDED (fence=" &
                 Img64 (GFX_Ring.Completed_Fence) & ")");
         else
            Log ("radeon-gpu: GFX soft-reset FAILED; degrading 3D GFX offline (display/SDMA preserved)",
                 CuBit.Log_Records.Warning);
         end if;
      else
         Log ("radeon-gpu: GFX reset budget exhausted (" & Reason &
              "); degrading 3D GFX offline (display/SDMA preserved)", CuBit.Log_Records.Warning);
      end if;
   end Recover_GFX_Hang;

   procedure Service_In_Flight_GFX is
      Obs_Fence         : Unsigned_64;
      Now               : Unsigned_64;
      Need_GFX_Recovery : Boolean := False;
   begin
      if GFX_Flight_Count = 0 then
         return;
      end if;

      Invalidate_HDP_Read;
      Obs_Fence := MMIO.Read_VRAM_U64 (FQ.WB_VRAM_Offset + WB_Off_GFX_Fence);
      Now       := Now_Us;

      while GFX_Flight_Count > 0 loop
         declare
            Job              : constant In_Flight_GFX_State := GFX_Flights (GFX_Flight_Head);
            Done_OK          : Boolean := False;
            Watchdog_Tripped : Boolean := False;
         begin
            if Obs_Fence >= Job.Fence_Val then
               PM4.Observe_Progress (GFX_Ring, Obs_Fence, Job.Doorbell_W, Now);
               Done_OK := True;
            else
               PM4.Check_Watchdog (GFX_Ring, Now, Watchdog_Tripped);
               if not Watchdog_Tripped and then Now_Ms < Job.Deadline_Ms then
                  exit;
               end if;
            end if;

            GFX_Flights (GFX_Flight_Head).Active := False;
            GFX_Flight_Head  := (GFX_Flight_Head + 1) mod Max_GFX_In_Flight;
            GFX_Flight_Count := GFX_Flight_Count - 1;
            GFX_Last_Done_OK := Done_OK;
            VM.Complete_Job (VMID_Pool, Job.VMID);

            if not Done_OK then
               declare
                  F_Stat : constant Unsigned_32 :=
                    MMIO.Read_Reg (GC_Base_0, VM.GC_Reg_VM_L2_Fault_Status);
                  F_Lo   : constant Unsigned_32 :=
                    MMIO.Read_Reg (GC_Base_0, VM.GC_Reg_VM_L2_Fault_Addr_Lo);
                  F_Hi   : constant Unsigned_32 :=
                    MMIO.Read_Reg (GC_Base_0, VM.GC_Reg_VM_L2_Fault_Addr_Hi);
                  F_Addr : constant Unsigned_64 :=
                    Shift_Left (Unsigned_64 (F_Hi), 44) or Shift_Left (Unsigned_64 (F_Lo), 12);
               begin
                  Log ("radeon-gpu: GFX IB timeout vm=" & Img (Job.VMID) &
                       " ibs=" & Img (Job.Item_Count) &
                       " va=" & Hex (Job.Items (1).GPU_VA) &
                       " bytes=" & Img64 (Job.Items (1).Batch_Bytes) &
                       " wd=" & Boolean'Image (Watchdog_Tripped) &
                       " hqd_rptr=" & Hex (Unsigned_64 (MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_CP_GFX_HQD_RPTR)), 8) &
                       " cp_stat=" & Hex (Unsigned_64 (MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_CP_STAT)), 8) &
                       " grbm=" & Hex (Unsigned_64 (MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_GRBM_STATUS)), 8) &
                       " vm_fault=" & Hex (Unsigned_64 (F_Stat), 8) &
                       " fault_va=" & Hex (F_Addr),
                       CuBit.Log_Records.Warning);
               end;
               Post_GFX_Job_Completion (Job, Done_OK => False);
               Need_GFX_Recovery := True;
               exit;
            else
               MMIO.Read_Fence;
               declare
                  Exec_Us : constant Unsigned_64 :=
                    (if Now >= Job.Submitted_Us then Now - Job.Submitted_Us else 0);
               begin
                  GFX_Win_Count    := GFX_Win_Count + 1;
                  GFX_Win_Total_Us := GFX_Win_Total_Us + Exec_Us;
                  if Exec_Us > GFX_Win_Max_Us then
                     GFX_Win_Max_Us := Exec_Us;
                  end if;
               end;

               if Legacy_VRAM_BOs > 0 then
                  declare
                     Need_HDP : Boolean := True;
                  begin
                     for B in RS.BO_Slot loop
                        if Render_Svc.BOs (B).In_Use
                          and then Render_Svc.BOs (B).Owner_Tag = Job.Tag
                        then
                           BO_GPU_Written (B) := True;
                           if not BO_Sysmem (B)
                             and then Render_Svc.BOs (B).VRAM_Allocated
                             and then not Job.Defer_Readback
                             and then Render_Svc.BOs (B).Map_Count > 0
                             and then BO_VA (B) /= 0
                           then
                              if Need_HDP then
                                 Invalidate_HDP_Read;
                                 Need_HDP := False;
                              end if;
                              MMIO.Copy_From_WC
                                (Src_Base   => Boot.VRAM_Virtual + Render_Svc.BOs (B).VRAM_Offset,
                                 Dst_Base   => BO_VA (B),
                                 Byte_Count => Render_Svc.BOs (B).Bytes);
                           end if;
                        end if;
                     end loop;
                  end;
               end if;

               GFX_Batches := GFX_Batches + 1;
               if GFX_Batches <= 3 then
                  declare
                     Exec_Us : constant Unsigned_64 :=
                       (if Now >= Job.Submitted_Us then Now - Job.Submitted_Us else 0);
                     F_Stat  : constant Unsigned_32 :=
                       MMIO.Read_Reg (GC_Base_0, VM.GC_Reg_VM_L2_Fault_Status);
                     F_Lo    : constant Unsigned_32 :=
                       MMIO.Read_Reg (GC_Base_0, VM.GC_Reg_VM_L2_Fault_Addr_Lo);
                     F_Hi    : constant Unsigned_32 :=
                       MMIO.Read_Reg (GC_Base_0, VM.GC_Reg_VM_L2_Fault_Addr_Hi);
                     F_Addr  : constant Unsigned_64 :=
                       Shift_Left (Unsigned_64 (F_Hi), 44) or Shift_Left (Unsigned_64 (F_Lo), 12);
                  begin
                     Log ("radeon-gpu: GFX burst #" & Img64 (GFX_Batches) & " completed vm=" &
                          Img (Job.VMID) & " ibs=" & Img (Job.Item_Count) &
                          " va=" & Hex (Job.Items (1).GPU_VA) &
                          " exec_us=" & Img64 (Exec_Us) &
                          " flt=" & Hex (Unsigned_64 (F_Stat), 8) &
                          " fva=" & Hex (F_Addr));
                     if F_Stat /= 0 then
                        declare
                           FC : constant Unsigned_32 :=
                             MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_GCVM_L2_FAULT_CNTL);
                        begin
                           MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_GCVM_L2_FAULT_CNTL, FC or 1);
                        end;
                     end if;
                  end;
               end if;
               Post_GFX_Job_Completion (Job, Done_OK => True);
            end if;
         end;
      end loop;

      if Need_GFX_Recovery then
         Recover_GFX_Hang ("GFX IB timeout / watchdog");
      end if;
   end Service_In_Flight_GFX;

   function Execute_GFX_Batch_Sync
     (Slot         : RS.Session_Slot;
      BO_Idx       : RS.BO_Slot;
      GPU_VA       : Unsigned_64;
      Offset_In_BO : Unsigned_64;
      Batch_Bytes  : Unsigned_64) return Boolean
   is
      Deadline : constant Unsigned_64 := Now_Ms + 250;
      Burst    : GFX_Burst_Array := [others => <>];
      pragma Unreferenced (Offset_In_BO);
   begin
      while GFX_Flight_Count > 0 and then Now_Ms < Deadline loop
         Service_Flips;
         Service_In_Flight_GFX;
      end loop;
      if GFX_Flight_Count > 0 then
         return False;
      end if;
      Burst (1) :=
        (BO_Idx      => BO_Idx,
         GPU_VA      => GPU_VA,
         Batch_Bytes => Batch_Bytes,
         Signal_Val  => 0,
         Sub_Tag     => 0);
      if not Start_GFX_Burst_Async
        (Slot           => Slot,
         Ctx            => 0,
         Item_Count     => 1,
         Items          => Burst,
         Defer_Readback => False,
         Post_To_Queue  => False)
      then
         return False;
      end if;
      while GFX_Flight_Count > 0 and then Now_Ms < Deadline loop
         Service_Flips;
         Service_In_Flight_GFX;
      end loop;
      return GFX_Flight_Count = 0 and then GFX_Last_Done_OK;
   end Execute_GFX_Batch_Sync;

   procedure Arm_Render_Control_Watch is
      use type N.ABI.Outcome;
      Waker        : N.Waker := N.No_Waker;
      Watch_Msg    : Message := NULL_MESSAGE;
      Watch_Res    : HIPC.Call_Result;
      Ignore_Close : Boolean;
      pragma Unreferenced (Ignore_Close);
   begin
      if Render_Ctrl_Armed or else not H.Valid (Startup.Device_Manager) then
         return;
      end if;
      if N.Mint_Thread_Waker (Badge => 2, Grant => False, Result => Waker) = N.ABI.Ok then
         Watch_Msg.tag := (label => RS.Watch_Control_Label, length => 0,
                           protocol => 0, ipc => <>, reserved => 0);
         Watch_Res := HIPC.Call_With
           (Startup.Device_Manager, Watch_Msg, Deadline_After (1_000),
            [1 => HIPC.Moved (Waker)], 0);
         if not Watch_Res.Sent_Taken then
            Ignore_Close := N.Close (Waker);
         else
            Render_Ctrl_Armed := True;
            Log ("radeon-gpu: [stage 6] render control waker armed with devmgr");
         end if;
      end if;
   end Arm_Render_Control_Watch;

   procedure Service_Render_Control is
      Pull_Msg : Message := NULL_MESSAGE;
      Ans_Msg  : Message := NULL_MESSAGE;
      Tag      : MessageTag;
      Resp_W   : RS.Words;
   begin
      if not H.Valid (Startup.Device_Manager) then
         return;
      end if;
      for Turn in 1 .. 4 loop
         Pull_Msg := NULL_MESSAGE;
         Pull_Msg.tag := (label => RS.Take_Control_Label, length => 0,
                          protocol => 0, ipc => <>, reserved => 0);
         Tag := HIPC.Call (Startup.Device_Manager, Pull_Msg, Deadline_After (5));
         exit when Tag.label /= RS.Op_Render_Control or else Tag.length /= 4;

         RS.Handle_Control
           (Render_Svc,
            [Pull_Msg.words (0), Pull_Msg.words (1), Pull_Msg.words (2), Pull_Msg.words (3)],
            Resp_W);

         --  Sweep BO backings if a session was aborted/retired by control.
         for B in RS.BO_Slot loop
            if not Render_Svc.BOs (B).In_Use
              and then (MO.Valid (BO_Mem (B)) or else BO_Sysmem (B))
            then
               Release_BO_Backing (B);
            end if;
         end loop;

         Ans_Msg := NULL_MESSAGE;
         Ans_Msg.tag := (label => RS.Answer_Control_Label, length => 4,
                         protocol => Tag.protocol, ipc => <>, reserved => 0);
         Ans_Msg.words := [Resp_W (0), Resp_W (1), Resp_W (2), Resp_W (3)];
         Tag := HIPC.Call (Startup.Device_Manager, Ans_Msg, Deadline_After (50));
      end loop;
   end Service_Render_Control;

   function Arm_Queue_Wake_Words return Boolean is
      Found : Boolean := False;
   begin
      Queue_Wake_Epoch :=
        (if Queue_Wake_Epoch = Unsigned_32'Last then 1 else Queue_Wake_Epoch + 1);
      for S in RS.Session_Slot loop
         declare
            Link : Session_Queue_Link renames Queue_Links (S);
         begin
            if Link.Chan.Active and then Link.Chan.Own_Base /= 0 and then Link.Chan.Peer_Base /= 0 then
               declare
                  Wake_Out  : Unsigned_32 with Import, Volatile,
                    Address => To_Address (Integer_Address (Link.Chan.Own_Base + GQ.Server_Wake_At));
                  Submitted : constant Unsigned_32 with Import, Volatile,
                    Address => To_Address (Integer_Address (Link.Chan.Peer_Base + GQ.Client_Submitted_At));
               begin
                  Wake_Out := Queue_Wake_Epoch;
                  MMIO.Read_Fence; -- mfence: publish wake epoch before checking Submitted
                  if Submitted /= Link.Taken then
                     Found := True;
                  end if;
               end;
            end if;
         end;
      end loop;
      return Found;
   end Arm_Queue_Wake_Words;

   procedure Service_GPU_Queues is
      Sig_R : Ch.Signal_Result;
   begin
      Service_In_Flight_GFX;

      for S in RS.Session_Slot loop
         declare
            Link : Session_Queue_Link renames Queue_Links (S);
         begin
            if Link.Chan.Active then
               if Ch.Peer_Gone (Link.Chan) then
                  Cleanup_Session_Runtime (S);
               elsif Link.Chan.Peer_Base /= 0 and then Link.Chan.Own_Base /= 0
                 and then (Exclusive_Owner = 0 or else Exclusive_Owner = S)
               then
                  declare
                     Submitted : constant Unsigned_32 with Import, Volatile,
                       Address => To_Address (Integer_Address (Link.Chan.Peer_Base + GQ.Client_Submitted_At));
                     Taken_Out : Unsigned_32 with Import, Volatile,
                       Address => To_Address (Integer_Address (Link.Chan.Own_Base + GQ.Server_Taken_At));
                     Comp_Out  : Unsigned_32 with Import, Volatile,
                       Address => To_Address (Integer_Address (Link.Chan.Own_Base + GQ.Server_Completed_At));
                     type Sub_Array is array (0 .. GQ.Slots - 1) of GQ.Queues.Submission;
                     type Cmp_Array is array (0 .. GQ.Slots - 1) of GQ.Queues.Completion;
                     Subs : constant Sub_Array with Import, Volatile,
                       Address => To_Address (Integer_Address (Link.Chan.Peer_Base + GQ.Client_Descriptors_At));
                     Cmps : Cmp_Array with Import, Volatile,
                       Address => To_Address (Integer_Address (Link.Chan.Own_Base + GQ.Server_Completions_At));
                     Processed : Natural := 0;
                  begin
                     while Link.Taken /= Submitted and then Processed < GQ.Slots loop
                        declare
                           Sub_Idx     : constant Natural := Natural (Link.Taken mod Unsigned_32 (GQ.Slots));
                           Cmp_Idx     : constant Natural := Natural (Link.Completed mod Unsigned_32 (GQ.Slots));
                           Item        : constant GQ.Queues.Submission := Subs (Sub_Idx);
                           D           : GQ.Descriptor renames Item.Item;
                           Ans         : GQ.Answer := (others => <>);
                           Burst_Used  : Natural := 0;
                        begin
                           --  Do not emit a Signal completion ahead of an
                           --  in-flight Execute on the same (session, context).
                           if D.Operation = GQ.Opcode'Enum_Rep (GQ.Signal)
                             and then D.Context <= GQ.Context_Index'Last
                             and then Context_Has_In_Flight (S, GQ.Context_Index (D.Context))
                           then
                              exit;
                           end if;

                           if D.Operation = GQ.Opcode'Enum_Rep (GQ.Execute)
                             and then GFX_Flight_Count = Max_GFX_In_Flight
                           then
                              exit;
                           end if;

                           if D.Context <= GQ.Context_Index'Last then
                              declare
                                 Ctx : constant GQ.Context_Index := GQ.Context_Index (D.Context);
                              begin
                                 Ans.Context := Unsigned_32 (Ctx);
                                 Ans.Value   := D.Signal_Value;
                                 if Link.Faulted (Ctx) then
                                    Ans.Status := GQ.Completion_Status'Enum_Rep (GQ.Context_Faulted);
                                    Ans.Detail := GQ.Fault_Reason'Enum_Rep (GQ.Device_Fault);
                                 elsif D.Signal_Value /= Link.Accepted_Val (Ctx) + 1 then
                                    Link.Faulted (Ctx) := True;
                                    Ans.Status := GQ.Completion_Status'Enum_Rep (GQ.Rejected);
                                    Ans.Detail := GQ.Fault_Reason'Enum_Rep (GQ.Signal_Mismatch);
                                 elsif D.Operation = GQ.Opcode'Enum_Rep (GQ.Signal) then
                                    Link.Accepted_Val (Ctx)  := D.Signal_Value;
                                    Link.Completed_Val (Ctx) := D.Signal_Value;
                                    Ans.Status := GQ.Completion_Status'Enum_Rep (GQ.Completed);
                                 elsif D.Operation = GQ.Opcode'Enum_Rep (GQ.Execute) then
                                    --  Coalesce up to Max_Burst_IBs consecutive
                                    --  Execute descriptors on (S, Ctx) (e.g. RADV
                                    --  preamble_cs + main_cs) into ONE GFX ring
                                    --  commit and ONE EOP interrupt.
                                    declare
                                       Burst    : GFX_Burst_Array := [others => <>];
                                       Count    : Natural := 0;
                                       Scan_T   : Unsigned_32 := Link.Taken;
                                       Exp_Sig  : Unsigned_64 := Link.Accepted_Val (Ctx) + 1;
                                       BO_Idx   : Natural := 0;
                                       BO_Off   : Unsigned_64 := 0;
                                       Started  : Boolean := False;
                                    begin
                                       while Scan_T /= Submitted and then Count < Max_Burst_IBs loop
                                          declare
                                             S_Item : constant GQ.Queues.Submission :=
                                               Subs (Natural (Scan_T mod Unsigned_32 (GQ.Slots)));
                                             SD     : GQ.Descriptor renames S_Item.Item;
                                          begin
                                             exit when SD.Operation /= GQ.Opcode'Enum_Rep (GQ.Execute)
                                               or else SD.Context /= D.Context
                                               or else SD.Signal_Value /= Exp_Sig;
                                             RS.Lookup_Bound_Batch
                                               (Render_Svc, Render_Svc.Sessions (S).Tag,
                                                SD.Batch_GPU, Unsigned_64 (SD.Batch_Bytes),
                                                BO_Idx, BO_Off);
                                             exit when BO_Idx = 0;
                                             Count := Count + 1;
                                             Burst (Count) :=
                                               (BO_Idx      => RS.BO_Slot (BO_Idx),
                                                GPU_VA      => SD.Batch_GPU,
                                                Batch_Bytes => Unsigned_64 (SD.Batch_Bytes),
                                                Signal_Val  => SD.Signal_Value,
                                                Sub_Tag     => S_Item.Tag);
                                             Scan_T  := Scan_T + 1;
                                             Exp_Sig := Exp_Sig + 1;
                                          end;
                                       end loop;

                                       if Count = 0 then
                                          Link.Faulted (Ctx) := True;
                                          Ans.Status := GQ.Completion_Status'Enum_Rep (GQ.Rejected);
                                          Ans.Detail := GQ.Fault_Reason'Enum_Rep (GQ.Batch_Not_Mapped);
                                          Log ("radeon-gpu: GPU queue Batch_Not_Mapped va=" &
                                               Hex (D.Batch_GPU) & " bytes=" & Img64 (Unsigned_64 (D.Batch_Bytes)),
                                               CuBit.Log_Records.Warning);
                                       else
                                          Started := Start_GFX_Burst_Async
                                            (Slot           => S,
                                             Ctx            => Ctx,
                                             Item_Count     => Burst_Item_Index (Count),
                                             Items          => Burst,
                                             Defer_Readback => (Scan_T /= Submitted));
                                          if Started then
                                             Link.Accepted_Val (Ctx) := Burst (Count).Signal_Val;
                                             Burst_Used := Count;
                                          else
                                             Link.Faulted (Ctx) := True;
                                             Ans.Status := GQ.Completion_Status'Enum_Rep (GQ.Device_Lost);
                                             Ans.Detail := GQ.Fault_Reason'Enum_Rep (GQ.Hang);
                                             Log ("radeon-gpu: GPU queue Start_GFX_Burst_Async failed" &
                                                  " gfx_online=" & Boolean'Image (GFX_Online) &
                                                  " doorbell=" & Boolean'Image (Doorbell_Mapped) &
                                                  " vram=" & Boolean'Image (VRAM_Mapped) &
                                                  " flights=" & Img (GFX_Flight_Count) &
                                                  " count=" & Img (Count),
                                                  CuBit.Log_Records.Warning);
                                          end if;
                                       end if;
                                    end;
                                 else
                                    Link.Faulted (Ctx) := True;
                                    Ans.Status := GQ.Completion_Status'Enum_Rep (GQ.Rejected);
                                    Ans.Detail := GQ.Fault_Reason'Enum_Rep (GQ.Unsupported_Opcode);
                                 end if;
                                 Write_Queue_Status_Line (S, Ctx);
                              end;
                           else
                              Ans.Status := GQ.Completion_Status'Enum_Rep (GQ.Rejected);
                              Ans.Detail := GQ.Fault_Reason'Enum_Rep (GQ.Bad_Context);
                           end if;

                           if Burst_Used > 0 then
                              MMIO.Write_Fence;
                              Link.Taken := Link.Taken + Unsigned_32 (Burst_Used);
                              Taken_Out  := Link.Taken;
                              exit when GFX_Flight_Count = Max_GFX_In_Flight;
                           else
                              Cmps (Cmp_Idx) := (Tag => Item.Tag, Answer => Ans);
                              MMIO.Write_Fence;
                              Link.Taken     := Link.Taken + 1;
                              Link.Completed := Link.Completed + 1;
                              Taken_Out      := Link.Taken;
                              Comp_Out       := Link.Completed;
                              Processed      := Processed + 1;
                           end if;
                        end;
                     end loop;

                     if Processed > 0 then
                        Ch.Signal (Link.Chan, Sync => False, Result => Sig_R);
                        if Sig_R = Ch.Ended then
                           Cleanup_Session_Runtime (S);
                           exit;
                        end if;
                        if Wake_Owed and then Wake_Session = S then
                           if Link.Faulted (Wake_Context)
                             or else Link.Completed_Val (Wake_Context) >= Wake_Target
                           then
                              Answer_Held_Wake (GQ.Woken);
                           end if;
                        end if;
                     end if;
                  end;
               end if;
            end if;
         end;
      end loop;
   end Service_GPU_Queues;

   procedure Reply_4Words (Sender : Process_ID; Label : Unsigned_32; W : RS.Words) is
      Msg     : Message := NULL_MESSAGE;
      Ignored : Boolean;
      pragma Unreferenced (Ignored);
   begin
      Msg.tag   := (label => Label, length => 4, protocol => 0, ipc => <>, reserved => 0);
      Msg.words := [W (0), W (1), W (2), W (3)];
      Ignored   := HIPC.Answer_Current (Sender, Msg);
   end Reply_4Words;

   function Handle_Render_Request (Sender : Process_ID; Request : Message) return Boolean is
      Label : constant Unsigned_32 := Request.tag.label;
      Tag   : constant Unsigned_64 := Request.authorityTag;
      Req_W : constant RS.Words :=
        [Request.words (0), Request.words (1), Request.words (2), Request.words (3)];
      Ignored_U64 : Unsigned_64;
      Ignored_B   : Boolean;
      pragma Unreferenced (Ignored_U64, Ignored_B);
   begin
      if Label = RS.Op_Device_Query then
         Reply_4Words (Sender, Label, RS.Handle_Device_Query (Render_Svc, Tag, Req_W));
         return True;
      elsif Label = RS.Op_Memory_Budget then
         Reply_4Words (Sender, Label, RS.Handle_Budget (Render_Svc, Tag, Req_W));
         return True;
      elsif Label = RS.Op_Session_Accounting then
         Reply_4Words (Sender, Label, RS.Handle_Accounting (Render_Svc, Tag, Req_W));
         return True;
      elsif Label = RS.Op_Exclusive_Lease then
         declare
            Sess  : constant Natural := RS.Find_Active_Session (Render_Svc, Tag);
            Subop : constant Unsigned_64 := Req_W (0);
         begin
            if Sess = 0 then
               Reply_4Words (Sender, Label, [RS.Status_Denied, 0, 0, 0]);
               return True;
            end if;
            if Subop = RS.Lease_Subop_Query then
               declare
                  Owner_Code : constant Unsigned_64 :=
                    (if Exclusive_Owner = 0 then 0
                     elsif Exclusive_Owner = Sess then 1
                     else 2);
               begin
                  Reply_4Words (Sender, Label, [RS.Status_OK, Exclusive_Token, Owner_Code, 0]);
               end;
            elsif Subop = RS.Lease_Subop_Acquire then
               if Exclusive_Owner /= 0 and then Exclusive_Owner /= Sess then
                  Reply_4Words (Sender, Label, [RS.Status_Update_Capacity, 0, 0, 0]);
                  return True;
               end if;
               --  Drain all in-flight GFX bursts from other sessions before
               --  granting exclusive shielded GPU ownership.
               declare
                  Deadline_L   : constant Unsigned_64 := Now_Ms + 2_000;
                  Foreign_Busy : Boolean := False;
                  Quiesced     : Unsigned_64 := 0;
               begin
                  for K in GFX_Flight_Index loop
                     if GFX_Flights (K).Active and then GFX_Flights (K).Slot /= Sess then
                        Quiesced := Quiesced + 1;
                     end if;
                  end loop;
                  loop
                     Service_In_Flight_GFX;
                     Foreign_Busy := False;
                     for K in GFX_Flight_Index loop
                        if GFX_Flights (K).Active and then GFX_Flights (K).Slot /= Sess then
                           Foreign_Busy := True;
                           exit;
                        end if;
                     end loop;
                     exit when not Foreign_Busy or else Now_Ms >= Deadline_L;
                     Ignored_U64 := CuBit.Waits.Sleep_For (1);
                  end loop;
                  if Foreign_Busy then
                     Reply_4Words (Sender, Label, [RS.Status_Update_Capacity, 0, 0, 0]);
                     return True;
                  end if;
                  Exclusive_Owner := Sess;
                  Exclusive_Token :=
                    (if Exclusive_Token = Unsigned_64'Last then 1 else Exclusive_Token + 1);
                  Reply_4Words (Sender, Label, [RS.Status_OK, Exclusive_Token, Quiesced, 0]);
               end;
            elsif Subop = RS.Lease_Subop_Release then
               if Exclusive_Owner /= Sess then
                  Reply_4Words (Sender, Label, [RS.Status_Bad_State, 0, 0, 0]);
               else
                  Exclusive_Owner := 0;
                  Service_GPU_Queues;
                  Reply_4Words (Sender, Label, [RS.Status_OK, 0, 0, 0]);
               end if;
            else
               Reply_4Words (Sender, Label, [RS.Status_Bad_Request, 0, 0, 0]);
            end if;
         end;
         return True;
      elsif Label = RS.Op_Session_Status then
         Reply_4Words (Sender, Label, RS.Handle_Session_Status (Render_Svc, Tag, Req_W));
         return True;
      elsif Label = RS.Op_Poll_Retirement then
         Reply_4Words (Sender, Label, RS.Handle_Poll_Retirement (Render_Svc, Tag, Req_W));
         return True;
      elsif Label = RS.Op_Close_Own_Session then
         declare
            Sess   : constant Natural := RS.Find_Active_Session (Render_Svc, Tag);
            Resp_W : RS.Words;
         begin
            RS.Handle_Close_Own (Render_Svc, Tag, Req_W, Resp_W);
            if Sess /= 0 then
               Cleanup_Session_Runtime (Sess);
            end if;
            Reply_4Words (Sender, Label, Resp_W);
         end;
         return True;
      elsif Label = RS.Op_Buffer_Request then
         declare
            Op       : constant Unsigned_64 := Req_W (1);
            Val      : constant Unsigned_64 := Req_W (2);
            Slot_Idx : Natural := 0;
            Handle   : Unsigned_32 := 0;
            Status   : Unsigned_64 := RS.Status_Bad_Request;
            Addr     : System.Address;
         begin
            if Request.tag.length = 4 and then Req_W (0) = 1 and then Req_W (3) = 0 then
               if Op = 0 then
                  declare
                     Need_Pages : constant Unsigned_64 := Val / Page_Bytes;
                     Run_Page   : SP.Page_Index := 0;
                     First_S    : SP.Slab_Index := 0;
                     Last_S     : SP.Slab_Index := 0;
                     Sys_OK     : Boolean := False;
                     VRAM_Fast  : Boolean := False;
                     Wrap_VA    : Unsigned_64 := 0;
                  begin
                     --  Place large GPU-resident tiled textures (> Frame_Bytes, e.g.
                     --  33.42 MiB 4K SW_64KB_R_X wallpaper) directly in non-snooped
                     --  carved-out VRAM (PTE_System=0) to avoid Zen 5 CCD snoop probes.
                     --  Keep linear readback/staging buffers (<= Frame_Bytes) in
                     --  zero-copy coherent Sysmem so Legacy_VRAM_BOs stays 0.
                     if Val > Frame_Bytes and then Val >= 16 * 1_024 * 1_024
                       and then Val mod Page_Bytes = 0
                       and then VRAM_Mapped and then SDMA_Online
                     then
                        RS.Create_BO (Render_Svc, Tag, Val, Slot_Idx, Handle, Status,
                                      Use_Sysmem => False);
                        if Status = RS.Status_OK and then Slot_Idx in RS.BO_Slot
                          and then Render_Svc.BOs (Slot_Idx).VRAM_Allocated
                        then
                           if SDMA_Const_Fill_VRAM
                                (Render_Svc.BOs (Slot_Idx).VRAM_Offset, Val, 0)
                           then
                              VRAM_Fast := True;
                              BO_Mem (Slot_Idx)         := MO.No_Memory;
                              BO_VA (Slot_Idx)          := 0;
                              BO_Sysmem (Slot_Idx)      := False;
                              BO_Start_Page (Slot_Idx)  := 0;
                              BO_Page_Count (Slot_Idx)  := 0;
                              BO_VRAM_Dirty (Slot_Idx)  := False;
                              BO_GPU_Written (Slot_Idx) := False;
                              BO_DCC_Split_Off (Slot_Idx) := 0;
                              BO_DCC_VRAM_Off (Slot_Idx)  := 0;
                              Log ("radeon-gpu: GPU-local VRAM BO handle=" &
                                   Img64 (Unsigned_64 (Handle)) &
                                   " bytes=" & Img64 (Val) &
                                   " vram_off=" & Hex (Render_Svc.BOs (Slot_Idx).VRAM_Offset));
                           else
                              declare
                                 Ignore_Slot : Natural;
                                 Ignore_St   : Unsigned_64;
                              begin
                                 RS.Close_BO (Render_Svc, Tag, Handle, Ignore_Slot, Ignore_St);
                              end;
                              Slot_Idx := 0;
                              Handle   := 0;
                              Status   := RS.Status_Bad_Request;
                           end if;
                        elsif Status = RS.Status_OK and then Slot_Idx in RS.BO_Slot then
                           declare
                              Ignore_Slot : Natural;
                              Ignore_St   : Unsigned_64;
                           begin
                              RS.Close_BO (Render_Svc, Tag, Handle, Ignore_Slot, Ignore_St);
                           end;
                           Slot_Idx := 0;
                           Handle   := 0;
                           Status   := RS.Status_Bad_Request;
                        end if;
                     end if;

                     if not VRAM_Fast then
                     --  Prefer zero-copy coherent WB DDR5 sysmem arena backed by
                     --  devmgr 2 MiB pinned DMA slabs (PTE_System | PTE_Snooped).
                     if Val >= Page_Bytes and then Val mod Page_Bytes = 0
                       and then Need_Pages <= Unsigned_64 (SP.Total_Pages)
                     then
                        SP.Alloc_Run (Sysmem, SP.Alloc_Pages (Need_Pages),
                                      Run_Page, First_S, Last_S, Sys_OK);
                        if Sys_OK then
                           if Ensure_Sysmem_Slabs (First_S, Last_S) then
                              Wrap_VA := SP.Page_Virtual (Run_Page);
                              MMIO.Fill_32 (Wrap_VA, Val, 0);
                           else
                              SP.Free_Run (Sysmem, Run_Page, SP.Alloc_Pages (Need_Pages));
                              Sys_OK := False;
                           end if;
                        end if;
                     end if;

                     RS.Create_BO (Render_Svc, Tag, Val, Slot_Idx, Handle, Status,
                                   Use_Sysmem => Sys_OK);
                     if Status = RS.Status_OK and then Slot_Idx in RS.BO_Slot then
                        if Sys_OK then
                           --  Coherent sysmem BO is already backed by the pinned 512 MiB
                           --  Sysmem arena; defer MO.Wrap_Owned until Op_Buffer_Map so
                           --  GPU-only textures (e.g. 285 R8 glyph cells) never exhaust
                           --  the kernel's 256-entry Per_Process_Objects cap.
                           BO_Mem (Slot_Idx)         := MO.No_Memory;
                           BO_VA (Slot_Idx)          := Wrap_VA;
                           BO_Sysmem (Slot_Idx)      := True;
                           BO_Start_Page (Slot_Idx)  := Run_Page;
                           BO_Page_Count (Slot_Idx)  := Natural (Need_Pages);
                           BO_VRAM_Dirty (Slot_Idx)  := False;
                           BO_GPU_Written (Slot_Idx) := False;
                           if not Sysmem_Logged_Once then
                              Sysmem_Logged_Once := True;
                              Log ("radeon-gpu: zero-copy coherent sysmem GTT pool active (slab0_pa=" &
                                   Hex (Sysmem.Slab_Phys (First_S)) & ")");
                           end if;
                        end if;

                        if not Sys_OK then
                           --  Fallback to legacy MO.Create + BAR0 VRAM copy path.
                           if MO.Create (MO.Own_Process, Val / Page_Bytes, Writable => True,
                                         Item => BO_Mem (Slot_Idx), Grant => True) /= MO_A.Done
                             or else MO.Map (BO_Mem (Slot_Idx), Writable => True, Address => Addr) /= MO_A.Done
                           then
                              Release_BO_Backing (Slot_Idx);
                              declare
                                 Ignore_Slot : Natural;
                                 Ignore_St   : Unsigned_64;
                              begin
                                 RS.Close_BO (Render_Svc, Tag, Handle, Ignore_Slot, Ignore_St);
                              end;
                              Status := RS.Status_Unavailable;
                              Handle := 0;
                           else
                              BO_VA (Slot_Idx)          := Unsigned_64 (To_Integer (Addr));
                              BO_Sysmem (Slot_Idx)      := False;
                              BO_VRAM_Dirty (Slot_Idx)  := True;
                              BO_GPU_Written (Slot_Idx) := False;
                              Legacy_VRAM_BOs           := Legacy_VRAM_BOs + 1;
                           end if;
                        end if;
                     elsif Sys_OK then
                        SP.Free_Run (Sysmem, Run_Page, SP.Alloc_Pages (Need_Pages));
                     end if;
                     end if;
                  end;
                  Reply_4Words
                    (Sender, Label,
                     [Status, 1,
                      (if Status = RS.Status_OK then Unsigned_64 (Handle) else 0),
                      (if Status = RS.Status_OK then Val else 0)]);
                  return True;
               elsif Op = 1 and then Val in 1 .. Unsigned_64 (Unsigned_32'Last) then
                  declare
                     Closing_Scanout : Natural := 0;
                     Reclaim         : RS.Reclaim_Info;
                  begin
                     for B in RS.BO_Slot loop
                        if Render_Svc.BOs (B).In_Use
                          and then Render_Svc.BOs (B).Owner_Tag = Tag
                          and then Render_Svc.BOs (B).Handle = Unsigned_32 (Val)
                        then
                           Closing_Scanout := Render_Svc.BOs (B).Scanout_Slot;
                           exit;
                        end if;
                     end loop;
                     RS.Close_BO_Refcounted
                       (Render_Svc, Tag, Unsigned_32 (Val), Slot_Idx, Reclaim, Status);
                     if Status = RS.Status_OK and then Slot_Idx in RS.BO_Slot then
                        Release_BO_Backing (Slot_Idx, Free_Sysmem => Reclaim.Free_Backing);
                        if Reclaim.Free_Backing
                          and then Reclaim.Free_Sysmem_Pages in SP.Alloc_Pages
                          and then Reclaim.Free_Sysmem_Start <= SP.Total_Pages - Reclaim.Free_Sysmem_Pages
                          and then not BO_Sysmem (Slot_Idx)
                        then
                           --  Reclaim sysmem pages pinned by an earlier exporter after last importer closed.
                           SP.Free_Run
                             (Sysmem,
                              SP.Page_Index (Reclaim.Free_Sysmem_Start),
                              SP.Alloc_Pages (Reclaim.Free_Sysmem_Pages));
                        end if;
                        if Closing_Scanout in 1 .. 3 then
                           Scanout_ZC_Bound (FQ.Buffer_Index (Closing_Scanout - 1)) := False;
                           Scanout_ZC_Tiled (FQ.Buffer_Index (Closing_Scanout - 1)) := False;
                           Scanout_ZC_DCC (FQ.Buffer_Index (Closing_Scanout - 1)) := False;
                           Scanout_ZC_Meta_Pitch (FQ.Buffer_Index (Closing_Scanout - 1)) := 0;
                        end if;
                     end if;
                  end;
                  Reply_4Words (Sender, Label, [Status, 1, 0, 0]);
                  return True;
               end if;
            end if;
            Reply_4Words (Sender, Label, [RS.Status_Bad_Request, 1, 0, 0]);
         end;
         return True;
      elsif Label = RS.Op_Import_Scanout then
         declare
            Ver       : constant Unsigned_64 := Req_W (0);
            Slot_Word : constant Unsigned_64 := Req_W (1);
            Sec_Lo    : constant Unsigned_64 := Req_W (2);
            Sec_Hi    : constant Unsigned_64 := Req_W (3);
            Sess      : constant Natural := RS.Find_Active_Session (Render_Svc, Tag);
            BO_Idx    : Natural := 0;
            Handle    : Unsigned_32 := 0;
            Status    : Unsigned_64 := RS.Status_Denied;
         begin
            if Request.tag.length /= 4 or else Ver /= 1
              or else Slot_Word > Unsigned_64 (FQ.Buffer_Index'Last)
            then
               Status := RS.Status_Bad_Request;
            elsif Sess not in RS.Session_Slot
              or else not Flip_State.Ready or else not VRAM_Mapped
              or else Scanout_Secret_Lo = 0 or else Scanout_Secret_Hi = 0
              or else Sec_Lo /= Scanout_Secret_Lo
              or else (Sec_Hi /= Scanout_Secret_Hi
                       and then Sec_Hi /= (Scanout_Secret_Hi xor 1)
                       and then Sec_Hi /= (Scanout_Secret_Hi xor 3))
              or else (Scanout_ZC_Session /= 0 and then Scanout_ZC_Session /= Sess)
            then
               Status := RS.Status_Denied;
            else
               declare
                  S_Idx       : constant FQ.Buffer_Index := FQ.Buffer_Index (Slot_Word);
                  Is_DCC      : constant Boolean := (Sec_Hi = (Scanout_Secret_Hi xor 3));
                  Is_Tiled    : constant Boolean :=
                    Is_DCC or else (Sec_Hi = (Scanout_Secret_Hi xor 1));
                  Align_W     : constant Unsigned_64 :=
                    ((Unsigned_64 (Screen_Width) + 127) / 128) * 128;
                  Align_H     : constant Unsigned_64 :=
                    ((Unsigned_64 (Screen_Height) + 127) / 128) * 128;
                  Meta_Off    : constant Unsigned_64 := Align_W * Align_H * 4;
                  Meta_Pitch  : constant Unsigned_32 :=
                    Unsigned_32 (((Screen_Width + 511) / 512) * 512);
                  BO_Capacity : constant Unsigned_64 :=
                    (if Is_DCC then FQ.Slot_Stride_Bytes + FQ.Slot_DCC_Stride_Bytes
                     else FQ.Slot_Stride_Bytes);
               begin
                  if Is_DCC and then Meta_Off > FQ.Slot_Stride_Bytes then
                     Status := RS.Status_Bad_Request;
                  else
                     RS.Create_Scanout_BO
                       (Render_Svc, Tag, S_Idx, BO_Capacity, BO_Idx, Handle, Status);
                     if Status = RS.Status_OK and then BO_Idx in RS.BO_Slot then
                        BO_Mem (BO_Idx)           := MO.No_Memory;
                        BO_VA (BO_Idx)            := 0;
                        BO_Sysmem (BO_Idx)        := False;
                        BO_Start_Page (BO_Idx)    := 0;
                        BO_Page_Count (BO_Idx)    := 0;
                        BO_VRAM_Dirty (BO_Idx)    := False;
                        BO_GPU_Written (BO_Idx)   := False;
                        BO_DCC_Split_Off (BO_Idx) := (if Is_DCC then Meta_Off else 0);
                        BO_DCC_VRAM_Off (BO_Idx)  :=
                          (if Is_DCC then FQ.Slot_DCC_VRAM_Offset (S_Idx) else 0);
                        if Is_DCC and then SDMA_Online then
                           declare
                              Ignored_Fill : constant Boolean :=
                                SDMA_Const_Fill_VRAM
                                  (FQ.Slot_DCC_VRAM_Offset (S_Idx),
                                   FQ.Slot_DCC_Stride_Bytes, 16#FFFF_FFFF#);
                              pragma Unreferenced (Ignored_Fill);
                           begin
                              null;
                           end;
                        end if;
                        Scanout_ZC_Session            := Sess;
                        Scanout_ZC_Bound (S_Idx)      := True;
                        Scanout_ZC_Tiled (S_Idx)      := Is_Tiled;
                        Scanout_ZC_DCC (S_Idx)        := Is_DCC;
                        Scanout_ZC_Meta_Pitch (S_Idx) := (if Is_DCC then Meta_Pitch else 0);
                        Log ("radeon-gpu: zero-copy VRAM scanout slot " & Img (Natural (S_Idx)) &
                             " bound to session=" & Img (Sess) &
                             " handle=" & Img64 (Unsigned_64 (Handle)) &
                             " tiled=" & (if Is_DCC then "SW_64KB_R_X+DCC"
                                          elsif Is_Tiled then "SW_64KB_R_X"
                                          else "LINEAR") &
                             " vram_off=" & Hex (FQ.Slot_VRAM_Offset (S_Idx)) &
                             (if Is_DCC then " meta_off=" & Hex (Meta_Off) &
                                " dcc_vram=" & Hex (FQ.Slot_DCC_VRAM_Offset (S_Idx)) &
                                " mpitch=" & Img (Natural (Meta_Pitch))
                              else ""));
                     end if;
                  end if;
               end;
            end if;
            Reply_4Words
              (Sender, Label,
               [Status, 1,
                (if Status = RS.Status_OK then Unsigned_64 (Handle) else 0),
                (if Status = RS.Status_OK and then BO_Idx in RS.BO_Slot
                 then Render_Svc.BOs (BO_Idx).Bytes else 0)]);
         end;
         return True;
      elsif Label = RS.Op_Export_Surface then
         --  Word 0: Ver=1 (low 32) | BO_Handle (high 32)
         --  Word 1: Width (15:0) | Height (31:16) | Pitch_Bytes (63:32)
         --  Word 2: Format_Code (15:0) | Tiling (23:16)
         --  Word 3: Reserved (0)
         declare
            Ver       : constant Unsigned_64 := Req_W (0) and 16#FFFF_FFFF#;
            BO_H      : constant Unsigned_32 := Unsigned_32 (Shift_Right (Req_W (0), 32));
            Width     : constant Unsigned_16 := Unsigned_16 (Req_W (1) and 16#FFFF#);
            Height    : constant Unsigned_16 := Unsigned_16 (Shift_Right (Req_W (1), 16) and 16#FFFF#);
            Pitch     : constant Unsigned_32 := Unsigned_32 (Shift_Right (Req_W (1), 32));
            Fmt       : constant Unsigned_16 := Unsigned_16 (Req_W (2) and 16#FFFF#);
            Tiling    : constant Unsigned_8  := Unsigned_8 (Shift_Right (Req_W (2), 16) and 16#FF#);
            Tok_Lo    : Unsigned_64 := 0;
            Tok_Hi    : Unsigned_64 := 0;
            Sys_Start : Natural := 0;
            Sys_Pages : Natural := 0;
            Exp_Slot  : Natural := 0;
            Exp_ID    : Unsigned_32 := 0;
            Status    : Unsigned_64 := RS.Status_Bad_Request;
         begin
            if Request.tag.length = 4 and then Ver = 1 and then Req_W (3) = 0 then
               for B in RS.BO_Slot loop
                  if Render_Svc.BOs (B).In_Use
                    and then Render_Svc.BOs (B).Owner_Tag = Tag
                    and then Render_Svc.BOs (B).Handle = BO_H
                  then
                     if BO_Sysmem (B) then
                        Sys_Start := Natural (BO_Start_Page (B));
                        Sys_Pages := BO_Page_Count (B);
                     end if;
                     exit;
                  end if;
               end loop;
               Mint_Export_Token (Tok_Lo, Tok_Hi);
               RS.Export_Surface
                 (S            => Render_Svc,
                  Session_Tag  => Tag,
                  BO_Handle    => BO_H,
                  Width        => Width,
                  Height       => Height,
                  Pitch_Bytes  => Pitch,
                  Format_Code  => Fmt,
                  Tiling       => Tiling,
                  Signal_Fence => GFX_Ring.Submitted_Fence,
                  Token_Lo     => Tok_Lo,
                  Token_Hi     => Tok_Hi,
                  Sysmem_Start => Sys_Start,
                  Sysmem_Pages => Sys_Pages,
                  Exp_Slot     => Exp_Slot,
                  Export_ID    => Exp_ID,
                  Status       => Status);
               if Status = RS.Status_OK and then Exp_Slot in RS.Export_Slot then
                  Tok_Lo := Render_Svc.Exports (Exp_Slot).Token_Lo;
                  Tok_Hi := Render_Svc.Exports (Exp_Slot).Token_Hi;
               else
                  Tok_Lo := 0;
                  Tok_Hi := 0;
               end if;
            end if;
            --  Reply: W0 = Status | (Export_ID << 32), W1 = 1, W2 = Token_Lo, W3 = Token_Hi.
            Reply_4Words
              (Sender, Label,
               [Status or (if Status = RS.Status_OK
                           then Shift_Left (Unsigned_64 (Exp_ID), 32) else 0),
                1, Tok_Lo, Tok_Hi]);
         end;
         return True;
      elsif Label = RS.Op_Import_Surface then
         --  Word 0: Ver=1 (low 32) | Export_ID (high 32)
         --  Word 1: Token_Lo
         --  Word 2: Token_Hi
         --  Word 3: Reserved (0)
         declare
            Ver      : constant Unsigned_64 := Req_W (0) and 16#FFFF_FFFF#;
            Exp_ID   : constant Unsigned_32 := Unsigned_32 (Shift_Right (Req_W (0), 32));
            Tok_Lo   : constant Unsigned_64 := Req_W (1);
            Tok_Hi   : constant Unsigned_64 := Req_W (2);
            BO_Idx   : Natural := 0;
            Exp_Slot : Natural := 0;
            Handle   : Unsigned_32 := 0;
            Bytes    : Unsigned_64 := 0;
            Meta     : Unsigned_64 := 0;
            Status   : Unsigned_64 := RS.Status_Bad_Request;
         begin
            if Request.tag.length = 4 and then Ver = 1 and then Req_W (3) = 0 then
               RS.Import_Surface
                 (S           => Render_Svc,
                  Session_Tag => Tag,
                  Export_ID   => Exp_ID,
                  Token_Lo    => Tok_Lo,
                  Token_Hi    => Tok_Hi,
                  BO_Idx      => BO_Idx,
                  Exp_Slot    => Exp_Slot,
                  Handle      => Handle,
                  Bytes       => Bytes,
                  Status      => Status);
               if Status = RS.Status_OK
                 and then BO_Idx in RS.BO_Slot
                 and then Exp_Slot in RS.Export_Slot
               then
                  declare
                     E : RS.Export_Record renames Render_Svc.Exports (Exp_Slot);
                  begin
                     BO_Mem (BO_Idx)           := MO.No_Memory;
                     BO_VRAM_Dirty (BO_Idx)    := False;
                     BO_GPU_Written (BO_Idx)   := False;
                     BO_DCC_Split_Off (BO_Idx) := 0;
                     BO_DCC_VRAM_Off (BO_Idx)  := 0;
                     if not E.VRAM_Backed and then E.Sysmem_Pages in SP.Alloc_Pages
                       and then E.Sysmem_Start <= SP.Total_Pages - E.Sysmem_Pages
                     then
                        BO_Sysmem (BO_Idx)     := True;
                        BO_Start_Page (BO_Idx) := SP.Page_Index (E.Sysmem_Start);
                        BO_Page_Count (BO_Idx) := E.Sysmem_Pages;
                        BO_VA (BO_Idx)         := SP.Page_Virtual (SP.Page_Index (E.Sysmem_Start));
                     else
                        BO_Sysmem (BO_Idx)     := False;
                        BO_Start_Page (BO_Idx) := 0;
                        BO_Page_Count (BO_Idx) := 0;
                        BO_VA (BO_Idx)         := 0;
                     end if;
                     Meta := RS.Pack_Surface_Meta (E.Format_Code, E.Tiling);
                  end;
               end if;
            end if;
            --  Reply: W0 = Status | (Handle << 32), W1 = 1, W2 = Bytes, W3 = Meta.
            Reply_4Words
              (Sender, Label,
               [Status or (if Status = RS.Status_OK
                           then Shift_Left (Unsigned_64 (Handle), 32) else 0),
                1,
                (if Status = RS.Status_OK then Bytes else 0),
                (if Status = RS.Status_OK then Meta else 0)]);
         end;
         return True;
      elsif Label = RS.Op_Release_Export then
         declare
            Ver    : constant Unsigned_64 := Req_W (0) and 16#FFFF_FFFF#;
            Exp_ID : constant Unsigned_32 := Unsigned_32 (Shift_Right (Req_W (0), 32));
            Status : Unsigned_64 := RS.Status_Bad_Request;
         begin
            if Request.tag.length = 4 and then Ver = 1
              and then Req_W (1) = 0 and then Req_W (2) = 0 and then Req_W (3) = 0
            then
               RS.Release_Export (Render_Svc, Tag, Exp_ID, Status);
            end if;
            Reply_4Words (Sender, Label, [Status, 1, 0, 0]);
         end;
         return True;
      elsif Label = RS.Op_Buffer_Map then
         declare
            Ver      : constant Unsigned_64 := Req_W (0) and 16#FFFF_FFFF#;
            Op       : constant Unsigned_64 := Shift_Right (Req_W (0), 32);
            Handle   : constant Unsigned_64 := Req_W (1);
            Offset   : constant Unsigned_64 := Req_W (2);
            Bytes    : constant Unsigned_64 := Req_W (3);
            BO_Idx   : Natural := 0;
            Token    : Unsigned_32 := 0;
            Status   : Unsigned_64 := RS.Status_Bad_Request;
         begin
            if Request.tag.length = 4 and then Ver = 1 then
               if Op in 0 | 1 | 3 and then Handle in 1 .. Unsigned_64 (Unsigned_32'Last) then
                  RS.Register_Map
                    (Render_Svc, Tag, Unsigned_32 (Handle), Offset, Bytes,
                     Writable => (Op /= 0), BO_Idx => BO_Idx, Map_Token => Token, Status => Status);
                  if Status = RS.Status_OK and then BO_Idx in RS.BO_Slot then
                     --  Lazily wrap coherent sysmem BOs into a CAP_MEMORY handle
                     --  only while a client holds a CPU mapping.
                     if BO_Sysmem (BO_Idx) and then not MO.Valid (BO_Mem (BO_Idx))
                       and then BO_VA (BO_Idx) /= 0
                       and then BO_Page_Count (BO_Idx) > 0
                     then
                        if MO.Wrap_Owned
                             (MO.Own_Process, To_Address (Integer_Address (BO_VA (BO_Idx))),
                              MO_A.Page_Count (BO_Page_Count (BO_Idx)), Writable => True,
                              Item => BO_Mem (BO_Idx), Grant => True) /= MO_A.Done
                        then
                           BO_Mem (BO_Idx) := MO.No_Memory;
                           declare
                              Ignore_St : Unsigned_64;
                           begin
                              RS.Retire_Map (Render_Svc, Tag, Token, Ignore_St);
                           end;
                           Reply_4Words (Sender, Label, [RS.Status_Unavailable, 1, 0, 0]);
                           return True;
                        end if;
                     elsif not BO_Sysmem (BO_Idx) and then not MO.Valid (BO_Mem (BO_Idx))
                       and then Render_Svc.BOs (BO_Idx).VRAM_Allocated
                       and then Render_Svc.BOs (BO_Idx).Scanout_Slot = 0
                       and then Render_Svc.BOs (BO_Idx).Bytes >= Page_Bytes
                     then
                        --  Lazy CPU shadow allocation if a GPU-local VRAM BO is ever CPU-mapped.
                        declare
                           Map_Addr : System.Address;
                        begin
                           if MO.Create (MO.Own_Process, Render_Svc.BOs (BO_Idx).Bytes / Page_Bytes,
                                         Writable => True, Item => BO_Mem (BO_Idx), Grant => True) /= MO_A.Done
                             or else MO.Map (BO_Mem (BO_Idx), Writable => True, Address => Map_Addr) /= MO_A.Done
                           then
                              if MO.Valid (BO_Mem (BO_Idx)) then
                                 declare
                                    Ignore_Close : Boolean := MO.Close (BO_Mem (BO_Idx));
                                    pragma Unreferenced (Ignore_Close);
                                 begin
                                    BO_Mem (BO_Idx) := MO.No_Memory;
                                 end;
                              end if;
                              declare
                                 Ignore_St : Unsigned_64;
                              begin
                                 RS.Retire_Map (Render_Svc, Tag, Token, Ignore_St);
                              end;
                              Reply_4Words (Sender, Label, [RS.Status_Unavailable, 1, 0, 0]);
                              return True;
                           end if;
                           BO_VA (BO_Idx) := Unsigned_64 (To_Integer (Map_Addr));
                           BO_GPU_Written (BO_Idx) := True;
                           Legacy_VRAM_BOs := Legacy_VRAM_BOs + 1;
                        end;
                     end if;
                  end if;
                  if Status = RS.Status_OK and then BO_Idx in RS.BO_Slot
                    and then MO.Valid (BO_Mem (BO_Idx))
                  then
                     --  If the BO was previously unmapped and already lives in
                     --  VRAM, pull latest GPU writes back before handing the
                     --  CPU view to the client.
                     if VRAM_Mapped and then not BO_Sysmem (BO_Idx)
                       and then Render_Svc.BOs (BO_Idx).VRAM_Allocated
                       and then Render_Svc.BOs (BO_Idx).Map_Count = 1
                       and then BO_GPU_Written (BO_Idx)
                       and then BO_VA (BO_Idx) /= 0
                     then
                        Invalidate_HDP_Read;
                        MMIO.Copy_From_WC
                          (Src_Base   => Boot.VRAM_Virtual + Render_Svc.BOs (BO_Idx).VRAM_Offset,
                           Dst_Base   => BO_VA (BO_Idx),
                           Byte_Count => Render_Svc.BOs (BO_Idx).Bytes);
                     end if;
                     if Op /= 0 then
                        BO_VRAM_Dirty (BO_Idx) := True;
                     end if;
                     declare
                        Rights_Kept : constant H.Rights :=
                          (if Op = 3 then (Read => True, Write => True, Grant => True, others => False)
                           elsif Op = 1 then H.Read_Write
                           else H.Read_Only);
                        Msg : Message := NULL_MESSAGE;
                        Res : HIPC.Reply_Result;
                     begin
                        Msg.tag   := (label => Label, length => 4, protocol => 0, ipc => <>, reserved => 0);
                        Msg.words := [RS.Status_OK, 1, Unsigned_64 (Token), 0];
                        Res := HIPC.Reply_With
                          (Sender, Msg, [1 => HIPC.Copied (MO.Copy (BO_Mem (BO_Idx), Rights_Kept))]);
                        if Res.Outcome = HIPC.Refused then
                           RS.Retire_Map (Render_Svc, Tag, Token, Status);
                           if BO_Sysmem (BO_Idx)
                             and then Render_Svc.BOs (BO_Idx).Map_Count = 0
                             and then MO.Valid (BO_Mem (BO_Idx))
                           then
                              declare
                                 Ignore_Rev   : MO_A.Outcome;
                                 Ignore_Close : Boolean;
                                 pragma Unreferenced (Ignore_Rev, Ignore_Close);
                              begin
                                 Ignore_Rev   := MO.Revoke (BO_Mem (BO_Idx));
                                 Ignore_Close := MO.Close (BO_Mem (BO_Idx));
                                 BO_Mem (BO_Idx) := MO.No_Memory;
                              end;
                           end if;
                           Reply_4Words (Sender, Label, [RS.Status_Unavailable, 1, 0, 0]);
                        end if;
                        return True;
                     end;
                  end if;
                  Reply_4Words (Sender, Label, [Status, 1, 0, 0]);
                  return True;
               elsif Op = 2 and then Handle in 1 .. Unsigned_64 (Unsigned_32'Last) then
                  declare
                     Unmap_BO_Handle : Unsigned_32 := 0;
                     Unmap_BO_Idx    : Natural := 0;
                     Ignore_Rev      : MO_A.Outcome;
                     Ignore_Close    : Boolean;
                     pragma Unreferenced (Ignore_Rev, Ignore_Close);
                  begin
                     for M in RS.Map_Slot loop
                        if Render_Svc.Maps (M).In_Use
                          and then Render_Svc.Maps (M).Owner_Tag = Tag
                          and then Render_Svc.Maps (M).Token = Unsigned_32 (Handle)
                        then
                           Unmap_BO_Handle := Render_Svc.Maps (M).BO_Handle;
                           exit;
                        end if;
                     end loop;
                     RS.Retire_Map (Render_Svc, Tag, Unsigned_32 (Handle), Status);
                     if Status = RS.Status_OK and then Unmap_BO_Handle /= 0 then
                        for I in RS.BO_Slot loop
                           if Render_Svc.BOs (I).In_Use
                             and then Render_Svc.BOs (I).Owner_Tag = Tag
                             and then Render_Svc.BOs (I).Handle = Unmap_BO_Handle
                           then
                              Unmap_BO_Idx := I;
                              exit;
                           end if;
                        end loop;
                        if Unmap_BO_Idx in RS.BO_Slot
                          and then BO_Sysmem (Unmap_BO_Idx)
                          and then Render_Svc.BOs (Unmap_BO_Idx).Map_Count = 0
                          and then MO.Valid (BO_Mem (Unmap_BO_Idx))
                        then
                           Ignore_Rev   := MO.Revoke (BO_Mem (Unmap_BO_Idx));
                           Ignore_Close := MO.Close (BO_Mem (Unmap_BO_Idx));
                           BO_Mem (Unmap_BO_Idx) := MO.No_Memory;
                        end if;
                     end if;
                  end;
                  Reply_4Words (Sender, Label, [Status, 1, 0, 0]);
                  return True;
               end if;
            end if;
            Reply_4Words (Sender, Label, [RS.Status_Bad_Request, 1, 0, 0]);
         end;
         return True;
      elsif Label = RS.Op_Bind_Offline then
         declare
            Ver     : constant Unsigned_64 := Req_W (0) and 16#FFFF#;
            Remove  : constant Boolean     := ((Req_W (0) and 16#10000#) /= 0);
            Off_Pg  : constant Unsigned_64 := Shift_Right (Req_W (0), 32);
            Handle  : constant Unsigned_64 := Req_W (1);
            GPU_VA  : constant Unsigned_64 := Req_W (2);
            Bytes   : constant Unsigned_64 := Req_W (3);
            New_Gen : Unsigned_32 := 0;
            BO_Idx  : Natural := 0;
            Status  : Unsigned_64 := RS.Status_Bad_Request;
            Sess    : constant Natural := RS.Find_Active_Session (Render_Svc, Tag);
         begin
            if Request.tag.length = 4 and then Ver = 1
              and then Handle in 1 .. Unsigned_64 (Unsigned_32'Last)
              and then Off_Pg <= RS.Max_BO_Bytes / Page_Bytes
            then
               RS.Bind_Or_Unbind_VA
                 (Render_Svc, Tag, Unsigned_32 (Handle), GPU_VA, Off_Pg * Page_Bytes, Bytes,
                  Remove => Remove, Live_Update => False, Prev_Gen => 0,
                  New_Gen => New_Gen, BO_Idx => BO_Idx, Status => Status);
               if Status = RS.Status_OK and then Sess in RS.Session_Slot
                 and then BO_Idx in RS.BO_Slot
               then
                  if BO_Sysmem (BO_Idx)
                    and then Unsigned_64 (BO_Start_Page (BO_Idx)) + Off_Pg < Unsigned_64 (SP.Total_Pages)
                  then
                     Map_Session_GPUVM_Range
                       (Sess, GPU_VA, 0, Bytes, Unmap => Remove,
                        Use_Sysmem   => True,
                        Sysmem_Page0 => SP.Page_Index (Unsigned_64 (BO_Start_Page (BO_Idx)) + Off_Pg));
                  elsif Render_Svc.BOs (BO_Idx).VRAM_Allocated then
                     declare
                        Off_B : constant Unsigned_64 := Off_Pg * Page_Bytes;
                        Split : constant Unsigned_64 := BO_DCC_Split_Off (BO_Idx);
                     begin
                        if Split = 0 or else Off_B + Bytes <= Split then
                           Map_Session_GPUVM_Range
                             (Sess, GPU_VA,
                              Render_Svc.BOs (BO_Idx).VRAM_Offset + Off_B,
                              Bytes, Unmap => Remove);
                        else
                           if Off_B < Split then
                              Map_Session_GPUVM_Range
                                (Sess, GPU_VA,
                                 Render_Svc.BOs (BO_Idx).VRAM_Offset + Off_B,
                                 Split - Off_B, Unmap => Remove);
                           end if;
                           declare
                              Meta_Start : constant Unsigned_64 :=
                                (if Off_B > Split then Off_B - Split else 0);
                              Meta_VA    : constant Unsigned_64 :=
                                GPU_VA + (if Split > Off_B then Split - Off_B else 0);
                              Meta_Len   : constant Unsigned_64 :=
                                (Off_B + Bytes) - (Split + Meta_Start);
                           begin
                              if Meta_Len > 0 and then Meta_Start + Meta_Len <= FQ.Slot_DCC_Stride_Bytes then
                                 Map_Session_GPUVM_Range
                                   (Sess, Meta_VA,
                                    BO_DCC_VRAM_Off (BO_Idx) + Meta_Start,
                                    Meta_Len, Unmap => Remove);
                              end if;
                           end;
                        end if;
                     end;
                  end if;
               end if;
               Reply_4Words
                 (Sender, Label,
                  [Status, 1,
                   (if Status = RS.Status_OK then GPU_VA else 0),
                   (if Status = RS.Status_OK then Bytes else 0)]);
               return True;
            end if;
            Reply_4Words (Sender, Label, [RS.Status_Bad_Request, 1, 0, 0]);
         end;
         return True;
      elsif Label = RS.Op_Bind_Live_Update then
         declare
            Ver     : constant Unsigned_64 := Req_W (0) and 16#FFFF#;
            Remove  : constant Boolean     := (Shift_Right (Req_W (0), 16) and 16#FFFF#) = 1;
            Prev_G  : constant Unsigned_32 := Unsigned_32 (Shift_Right (Req_W (0), 32));
            Handle  : constant Unsigned_32 := Unsigned_32 (Req_W (1) and 16#FFFF_FFFF#);
            Off_Pg  : constant Unsigned_64 := Shift_Right (Req_W (1), 32);
            GPU_VA  : constant Unsigned_64 := Req_W (2);
            Bytes   : constant Unsigned_64 := Req_W (3);
            New_Gen : Unsigned_32 := 0;
            BO_Idx  : Natural := 0;
            Status  : Unsigned_64 := RS.Status_Bad_Request;
            Sess    : constant Natural := RS.Find_Active_Session (Render_Svc, Tag);
         begin
            if Request.tag.length = 4 and then Ver = 1
              and then Off_Pg <= RS.Max_BO_Bytes / Page_Bytes
            then
               RS.Bind_Or_Unbind_VA
                 (Render_Svc, Tag, Handle, GPU_VA, Off_Pg * Page_Bytes, Bytes,
                  Remove => Remove, Live_Update => True, Prev_Gen => Prev_G,
                  New_Gen => New_Gen, BO_Idx => BO_Idx, Status => Status);
               if Status = RS.Status_OK and then Sess in RS.Session_Slot
                 and then BO_Idx in RS.BO_Slot
               then
                  if BO_Sysmem (BO_Idx)
                    and then Unsigned_64 (BO_Start_Page (BO_Idx)) + Off_Pg < Unsigned_64 (SP.Total_Pages)
                  then
                     Map_Session_GPUVM_Range
                       (Sess, GPU_VA, 0, Bytes, Unmap => Remove,
                        Use_Sysmem   => True,
                        Sysmem_Page0 => SP.Page_Index (Unsigned_64 (BO_Start_Page (BO_Idx)) + Off_Pg));
                  elsif Render_Svc.BOs (BO_Idx).VRAM_Allocated then
                     declare
                        Off_B : constant Unsigned_64 := Off_Pg * Page_Bytes;
                        Split : constant Unsigned_64 := BO_DCC_Split_Off (BO_Idx);
                     begin
                        if Split = 0 or else Off_B + Bytes <= Split then
                           Map_Session_GPUVM_Range
                             (Sess, GPU_VA,
                              Render_Svc.BOs (BO_Idx).VRAM_Offset + Off_B,
                              Bytes, Unmap => Remove);
                        else
                           if Off_B < Split then
                              Map_Session_GPUVM_Range
                                (Sess, GPU_VA,
                                 Render_Svc.BOs (BO_Idx).VRAM_Offset + Off_B,
                                 Split - Off_B, Unmap => Remove);
                           end if;
                           declare
                              Meta_Start : constant Unsigned_64 :=
                                (if Off_B > Split then Off_B - Split else 0);
                              Meta_VA    : constant Unsigned_64 :=
                                GPU_VA + (if Split > Off_B then Split - Off_B else 0);
                              Meta_Len   : constant Unsigned_64 :=
                                (Off_B + Bytes) - (Split + Meta_Start);
                           begin
                              if Meta_Len > 0 and then Meta_Start + Meta_Len <= FQ.Slot_DCC_Stride_Bytes then
                                 Map_Session_GPUVM_Range
                                   (Sess, Meta_VA,
                                    BO_DCC_VRAM_Off (BO_Idx) + Meta_Start,
                                    Meta_Len, Unmap => Remove);
                              end if;
                           end;
                        end if;
                     end;
                  end if;
               end if;
               Reply_4Words
                 (Sender, Label,
                  [Status, 1,
                   (if Status = RS.Status_OK then Unsigned_64 (New_Gen) else 0), 0]);
               return True;
            end if;
            Reply_4Words (Sender, Label, [RS.Status_Bad_Request, 1, 0, 0]);
         end;
         return True;
      elsif Label = RS.Op_Prepare_Context or else Label = RS.Op_Register_Context then
         declare
            Status : Unsigned_64 := RS.Status_Bad_Request;
            Sess   : constant Natural := RS.Find_Active_Session (Render_Svc, Tag);
         begin
            if Request.tag.length = 4 and then Req_W = [1, 0, 0, 0] then
               RS.Transition_Context
                 (Render_Svc, Tag, Register => (Label = RS.Op_Register_Context), Status => Status);
               if Status = RS.Status_OK and then Sess in RS.Session_Slot then
                  Ignored_B := Ensure_Session_PDB2 (Sess);
               end if;
            end if;
            Reply_4Words (Sender, Label, [Status, 1, 0, 0]);
         end;
         return True;
      elsif Label = RS.Op_Sync_Submit then
         declare
            Sess   : constant Natural := RS.Find_Active_Session (Render_Svc, Tag);
            BO_Idx : Natural := 0;
            BO_Off : Unsigned_64 := 0;
         begin
            if Sess in RS.Session_Slot and then Request.tag.length = 4 then
               RS.Lookup_Bound_Batch (Render_Svc, Tag, Req_W (2), Req_W (3), BO_Idx, BO_Off);
               if BO_Idx in RS.BO_Slot
                 and then Execute_GFX_Batch_Sync (Sess, BO_Idx, Req_W (2), BO_Off, Req_W (3))
               then
                  Reply_4Words (Sender, Label, [RS.Status_OK, 1, 0, 0]);
               else
                  Reply_4Words (Sender, Label, [RS.Status_Unavailable, 1, 0, 0]);
               end if;
            else
               Reply_4Words (Sender, Label, [RS.Status_Denied, 1, 0, 0]);
            end if;
         end;
         return True;
      elsif Label = CP.OP_OPEN_PRODUCING then
         declare
            Is_Open, Valid : Boolean;
            Offered        : CC.Contract;
            Opener_Side    : Ch.Side;
            Connector      : Unsigned_16;
            Sess           : constant Natural := RS.Find_Active_Session (Render_Svc, Tag);
            Ans            : Message;
         begin
            Ch.Decode_Open (Request, Is_Open, Valid, Offered, Opener_Side, Connector);
            if not Valid or else Connector /= GQ.Queue_Connector
              or else Offered /= GQ.QUEUE_CONTRACT or else Opener_Side /= Ch.Producing
            then
               Ignored_B := HIPC.Answer_Current
                 (Sender, Ch.Refusal_Reply
                    (if Valid then CP.Unknown_Type else CP.Unsupported));
               return True;
            end if;
            if Sess not in RS.Session_Slot or else Queue_Links (Sess).Chan.Active then
               Ignored_B := HIPC.Answer_Current (Sender, Ch.Refusal_Reply (CP.No_Room));
               return True;
            end if;
            Ch.Accept_Open (Sender, Request, Unsigned_64 (Sess), Queue_Links (Sess).Chan, Ans);
            if Queue_Links (Sess).Chan.Active then
               Queue_Links (Sess).Taken         := 0;
               Queue_Links (Sess).Completed     := 0;
               Queue_Links (Sess).Accepted_Val  := [others => 0];
               Queue_Links (Sess).Completed_Val := [others => 0];
               Queue_Links (Sess).Status_Ver    := [others => 0];
               Queue_Links (Sess).Faulted       := [others => False];
               for C in GQ.Context_Index loop
                  Write_Queue_Status_Line (Sess, C);
               end loop;
               Log ("radeon-gpu: GPU queue opened for session=" & Img (Sess));
            end if;
            Ignored_U64 := Ch.Reply_Open (Sender, Ans);
         end;
         return True;
      elsif Label = CP.OP_CLOSE then
         declare
            Num : constant Unsigned_64 := Ch.Number_Of (Request);
         begin
            if Num in 1 .. Unsigned_64 (RS.Max_Sessions)
              and then Ch.Closed_By (Queue_Links (RS.Session_Slot (Num)).Chan, Sender, Request)
            then
               Cleanup_Session_Runtime (RS.Session_Slot (Num));
            end if;
         end;
         return True;
      elsif Label = CP.OP_KICK then
         Service_GPU_Queues;
         return True;
      elsif Label = GQ.OP_GPU_WAKE then
         Service_In_Flight_GFX;
         declare
            Sess   : constant Natural := RS.Find_Active_Session (Render_Svc, Tag);
            Ctx_W  : constant Unsigned_64 := Request.words (GQ.Wake_Context_Word);
            Tgt    : constant Unsigned_64 := Request.words (GQ.Wake_Target_Word);
            Res    : GQ.Wake_Result := GQ.No_Queue;
            Msg    : Message := NULL_MESSAGE;
         begin
            if Sess in RS.Session_Slot and then Queue_Links (Sess).Chan.Active
              and then Ctx_W <= Unsigned_64 (GQ.Context_Index'Last)
            then
               declare
                  Ctx : constant GQ.Context_Index := GQ.Context_Index (Ctx_W);
               begin
                  if Queue_Links (Sess).Faulted (Ctx)
                    or else Queue_Links (Sess).Completed_Val (Ctx) >= Tgt
                  then
                     Res := GQ.Woken;
                  elsif Request.tag.length >= 3 and then Request.words (2) = 1 then
                     Res := GQ.Woken;
                  else
                     if Wake_Owed then
                        Answer_Held_Wake (GQ.Woken);
                     end if;
                     declare
                        Saved : constant HIPC.Saved_Reply := HIPC.Save_Reply;
                     begin
                        if Saved.Saved then
                           Wake_Owed    := True;
                           Wake_Reply   := Saved.Handle;
                           Wake_Session := Sess;
                           Wake_Context := Ctx;
                           Wake_Target  := Tgt;
                           return True;
                        else
                           Res := GQ.Not_Held;
                        end if;
                     end;
                  end if;
               end;
            end if;
            Msg.tag   := (label => GQ.OP_GPU_WAKE, length => 1, protocol => 0, ipc => <>, reserved => 0);
            Msg.words := [GQ.Wake_Result'Enum_Rep (Res), 0, 0, 0];
            Ignored_B := HIPC.Answer_Current (Sender, Msg);
         end;
         return True;
      end if;
      return False;
   end Handle_Render_Request;

   procedure Handle_Request
     (Sender  : Process_ID;
      Request : Message;
      Done    : in out Boolean)
   is
      pragma Unreferenced (Done);
      Label   : constant Unsigned_32 := Request.tag.label;
      Msg     : Message := NULL_MESSAGE;
      Ignored : Boolean;
      pragma Unreferenced (Ignored);
   begin
      Had_Request_This_Turn := True;
      if Handle_Render_Request (Sender, Request) then
         return;
      end if;

      --  CuBit.GPU_Queues OP_GPU_BOOST (one-way input hint or policy toggle).
      if Label = GQ.OP_GPU_BOOST then
         declare
            Act : PSP.Power_Action;
         begin
            if Request.tag.length = 1
              and then Request.words (0) in GQ.Boost_Policy_Off | GQ.Boost_Policy_On
            then
               PSP.Set_Policy
                 (Power_State, Request.words (0) = GQ.Boost_Policy_On, Now_Ms, Act);
            else
               PSP.Note_Input_Boost (Power_State, Now_Ms, Act);
            end if;
            Apply_SMU_Action (Act);
         end;
         return;
      end if;

      --  Output Discovery (0x0A08 Get_Catalog, 0x0A09 Get_Description)
      if Label = OD.Code (OD.GPU_Backend, OD.Get_Catalog)
        or else Label = OD.Code (OD.GPU_Backend, OD.Get_Description)
      then
         declare
            Wire : constant DP.Wire_Message := CuBit.Desktop_Messages.To_Wire (Request);
            Resp : constant DP.Wire_Message :=
              OD.Respond (OD.GPU_Backend, Current_Catalog, Output_Rev, Wire);
         begin
            Ignored := HIPC.Answer_Current (Sender, CuBit.Desktop_Messages.From_Wire (Resp));
         end;
         return;
      end if;

      --  Output Modes (0x0A0A..0x0A0D): Watch, Set_Mode, List_Mode, Identify.
      if Label = OM.Code (OD.GPU_Backend, OM.Watch) then
         declare
            Wire  : constant DP.Wire_Message :=
              DSP.Without_Output (CuBit.Desktop_Messages.To_Wire (Request));
            Known : constant OM.Revision_Decoding := OM.Decode_Watch (OD.GPU_Backend, Wire);
            Resp  : DP.Wire_Message;
         begin
            if HIPC.Offers (Request) then
               declare
                  Taken        : constant HIPC.Received_Handles := HIPC.Take_Offered (Sender, 1);
                  Accepted     : HIPC.Accepted_Waker;
                  Ignore_Close : Boolean;
                  Ignore_C     : HIPC.Close_Result;
                  pragma Unreferenced (Ignore_Close, Ignore_C);
               begin
                  if Taken.Count = 1 then
                     Accepted := HIPC.Accept_Waker (HIPC.Carried_At (Taken, 1));
                     if Accepted.OK then
                        if N.Valid (Watch_Waker) then
                           Ignore_Close := N.Close (Watch_Waker);
                        end if;
                        Watch_Waker := Accepted.Value;
                     else
                        Ignore_C := HIPC.Close (HIPC.Carried_At (Taken, 1));
                     end if;
                  end if;
               end;
               if not Known.Valid then
                  Resp := (Label => Label, Length => 1,
                           Words => [DP.Status_Code'Enum_Rep (DP.Bad_Object), 0, 0, 0],
                           others => <>);
               else
                  Resp := OM.Encode_Watch (OD.GPU_Backend, Output_Rev);
               end if;
               Ignored := HIPC.Answer_Current (Sender, CuBit.Desktop_Messages.From_Wire (Resp));
               return;
            elsif not Known.Valid then
               Resp := (Label => Label, Length => 1,
                        Words => [DP.Status_Code'Enum_Rep (DP.Bad_Object), 0, 0, 0],
                        others => <>);
               Ignored := HIPC.Answer_Current (Sender, CuBit.Desktop_Messages.From_Wire (Resp));
               return;
            elsif Known.Value /= Output_Rev then
               Resp := OM.Encode_Watch (OD.GPU_Backend, Output_Rev);
               Ignored := HIPC.Answer_Current (Sender, CuBit.Desktop_Messages.From_Wire (Resp));
               return;
            else
               Notify_Watchers;
               declare
                  Saved : constant HIPC.Saved_Reply := HIPC.Save_Reply;
               begin
                  if Saved.Saved then
                     Watch_Reply      := Saved.Handle;
                     Watch_Reply_Owed := True;
                     return;
                  end if;
               end;
               Resp := (Label => Label, Length => 1,
                        Words => [DP.Status_Code'Enum_Rep (DP.Bad_State), 0, 0, 0],
                        others => <>);
               Ignored := HIPC.Answer_Current (Sender, CuBit.Desktop_Messages.From_Wire (Resp));
               return;
            end if;
         end;
      elsif Label = OM.Code (OD.GPU_Backend, OM.List_Mode) then
         declare
            use type DSP.Output_Number;
            Routed : constant DP.Wire_Message := CuBit.Desktop_Messages.To_Wire (Request);
            Out_Id : constant DSP.Output_Number :=
              (if DSP.Valid_Output (Routed) then DSP.Output_Of (Routed) else 0);
            Wire   : constant DP.Wire_Message := DSP.Without_Output (Routed);
            Wanted : constant OM.Index_Decoding := OM.Decode_List_Request (OD.GPU_Backend, Wire);
            Sec_Pin : DDC.HPD_Index := DDC.HPD_Index'First;
            Resp   : DP.Wire_Message;
         begin
            if Out_Id = 0 and then Wanted.Valid and then EDID_Valid
              and then Natural (Wanted.Value) <= Mode_List.Count
              and then Mode_List.Count <= Natural (OM.Mode_Count'Last)
            then
               declare
                  Idx : constant Positive := Natural (Wanted.Value);
                  M   : EDID.Timing renames Mode_List.Items (Idx).Timing;
                  P   : MS.Mode_Plan renames Mode_Plans (Idx);
               begin
                  Resp := OM.Encode_Listing
                    (OD.GPU_Backend,
                     (Index => Wanted.Value,
                      Count => OM.Mode_Count (Mode_List.Count),
                      Item  =>
                        (Size               => (OD.Extent (M.Width), OD.Extent (M.Height)),
                         Refresh_Millihertz => P.Refresh_mHz,
                         Pixel_kHz          => OM.Kilohertz (P.PixClk_kHz),
                         Verdict            => To_OM_Admission (P.Verdict),
                         Preferred          => Mode_List.Items (Idx).Preferred,
                         Current            => Idx = Live_Mode_Idx)));
               end;
            elsif Out_Id /= 0 and then Wanted.Valid
              and then Find_Secondary_Pin (Out_Id, Sec_Pin)
              and then Secondary_Ports (Sec_Pin).EDID_Valid
              and then Natural (Wanted.Value) <= Secondary_Ports (Sec_Pin).Mode_Count
            then
               declare
                  Idx : constant Positive := Natural (Wanted.Value);
                  M   : Secondary_Mode_Entry renames Secondary_Ports (Sec_Pin).Modes (Idx);
               begin
                  Resp := OM.Encode_Listing
                    (OD.GPU_Backend,
                     (Index => Wanted.Value,
                      Count => OM.Mode_Count (Secondary_Ports (Sec_Pin).Mode_Count),
                      Item  =>
                        (Size               => (M.Width, M.Height),
                         Refresh_Millihertz => M.Refresh_mHz,
                         Pixel_kHz          => M.PixClk_kHz,
                         Verdict            => M.Verdict,
                         Preferred          => M.Preferred,
                         Current            => False)));
               end;
            else
               Resp := (Label => Label, Length => 1,
                        Words => [DP.Status_Code'Enum_Rep (DP.Bad_Object), 0, 0, 0],
                        others => <>);
            end if;
            Ignored := HIPC.Answer_Current (Sender, CuBit.Desktop_Messages.From_Wire (Resp));
         end;
         return;
      elsif Label = OM.Code (OD.GPU_Backend, OM.Identify) then
         declare
            use type DSP.Output_Number;
            Routed  : constant DP.Wire_Message := CuBit.Desktop_Messages.To_Wire (Request);
            Out_Id  : constant DSP.Output_Number :=
              (if DSP.Valid_Output (Routed) then DSP.Output_Of (Routed) else 0);
            Wire    : constant DP.Wire_Message := DSP.Without_Output (Routed);
            Sec_Pin : DDC.HPD_Index := DDC.HPD_Index'First;
            Resp    : DP.Wire_Message;
         begin
            if Out_Id = 0 and then EDID_Valid and then Wire = OM.Identify_Request (OD.GPU_Backend) then
               Resp := OM.Encode_Identity (OD.GPU_Backend, To_OM_Identity (Monitor_ID));
            elsif Out_Id /= 0 and then Wire = OM.Identify_Request (OD.GPU_Backend)
              and then Find_Secondary_Pin (Out_Id, Sec_Pin)
              and then Secondary_Ports (Sec_Pin).EDID_Valid
            then
               Resp := OM.Encode_Identity (OD.GPU_Backend, To_OM_Identity (Secondary_Ports (Sec_Pin).ID));
            else
               Resp := (Label => Label, Length => 1,
                        Words => [DP.Status_Code'Enum_Rep (DP.Unsupported), 0, 0, 0],
                        others => <>);
            end if;
            Ignored := HIPC.Answer_Current (Sender, CuBit.Desktop_Messages.From_Wire (Resp));
         end;
         return;
      elsif Label = OM.Code (OD.GPU_Backend, OM.Set_Mode) then
         declare
            Wire   : constant DP.Wire_Message :=
              DSP.Without_Output (CuBit.Desktop_Messages.To_Wire (Request));
            Wanted : constant OM.Request_Decoding := OM.Decode_Set_Mode (OD.GPU_Backend, Wire);
            Status : DP.Status_Code := DP.Invalid_Request;
            Resp   : DP.Wire_Message;
         begin
            if Wanted.Valid then
               declare
                  Force_Recover : constant Boolean :=
                    (Link_Recovery.Phase /= DDC.Link_Lit or else Link_Recovery.DPMS_Blanked)
                    and then HPD_States (Active_HPD).Connected;
                  Ignored_Ex    : Boolean;
               begin
                  Try_Set_Mode (Wanted.Value, Status, Force_Retrain => Force_Recover);
                  if Status = DP.Success and then Force_Recover then
                     if Link_Recovery.DPMS_Blanked then
                        DDC.Exit_DPMS_Off (Link_Recovery, True, Now_Ms);
                     end if;
                     DDC.Record_Lightup_Result (Link_Recovery, True, Now_Ms, Ignored_Ex);
                     Bump_Catalog_And_Notify;
                  end if;
               end;
            end if;
            Resp := OM.Encode_Result
              (OD.GPU_Backend, (Status, (OD.Extent (Screen_Width), OD.Extent (Screen_Height))));
            Ignored := HIPC.Answer_Current (Sender, CuBit.Desktop_Messages.From_Wire (Resp));
         end;
         return;
      elsif Label = OM.Code (OD.GPU_Backend, OM.Set_Power) then
         declare
            use type OM.Power_Action, DSP.Output_Number;
            Routed : constant DP.Wire_Message := CuBit.Desktop_Messages.To_Wire (Request);
            Out_Id : constant DSP.Output_Number :=
              (if DSP.Valid_Output (Routed) then DSP.Output_Of (Routed) else 0);
            Wire   : constant DP.Wire_Message := DSP.Without_Output (Routed);
            Wanted : constant OM.Power_Request_Decoding :=
              OM.Decode_Set_Power (OD.GPU_Backend, Wire);
            Res    : OM.Power_Result :=
              (Status     => DP.Invalid_Request,
               Connection => OD.Disconnected,
               Current    => (OD.Extent (Screen_Width), OD.Extent (Screen_Height)));
            Resp   : DP.Wire_Message;
         begin
            if Out_Id /= 0 then
               declare
                  Sec_Pin : DDC.HPD_Index := DDC.HPD_Index'First;
               begin
                  if Wanted.Valid and then Find_Secondary_Pin (Out_Id, Sec_Pin) then
                     declare
                        Conn : constant Boolean :=
                          DDC.HPD_Connected
                            (MMIO.Read_Reg (0, DDC.HPD_Int_Status_Reg (DMU_Base_2, Sec_Pin)));
                     begin
                        case Wanted.Value.Action is
                           when OM.Power_Off =>
                              Secondary_Ports (Sec_Pin).DPMS_Off := True;
                              Bump_Catalog_And_Notify;
                              Res.Status     := DP.Success;
                              Res.Connection := (if Conn then OD.Connected_Not_Lit else OD.Disconnected);
                           when OM.Power_On | OM.Power_Retrain =>
                              Secondary_Ports (Sec_Pin).DPMS_Off := False;
                              Probe_Secondary_Port (Sec_Pin, Conn);
                              Bump_Catalog_And_Notify;
                              Res.Status     := (if Conn then DP.Success else DP.Bad_State);
                              Res.Connection := (if Conn then OD.Connected_Not_Lit else OD.Disconnected);
                           when OM.Power_Mirror | OM.Power_Extend =>
                              --  DCN 3.1.5 Pipe 1 hardware modeset awaiting dual-monitor
                              --  bare-metal verification; report live state cleanly.
                              Res.Status     := DP.Unsupported;
                              Res.Connection := (if Conn then OD.Connected_Not_Lit else OD.Disconnected);
                        end case;
                        Res.Current :=
                          (Secondary_Ports (Sec_Pin).Best_W, Secondary_Ports (Sec_Pin).Best_H);
                     end;
                  else
                     Res.Status := DP.Unsupported;
                  end if;
               end;
            elsif not Pipe_Found then
               Res.Status := DP.Bad_State;
            elsif Wanted.Valid then
               declare
                  Conn         : constant Boolean :=
                    DDC.HPD_Connected (MMIO.Read_Reg (0, DDC.HPD_Int_Status_Reg (DMU_Base_2, Active_HPD)));
                  Now          : constant Unsigned_64 := Now_Ms;
                  Was_DPMS_Off : constant Boolean := Link_Recovery.DPMS_Blanked;
                  Mode_Status  : DP.Status_Code := DP.Bad_State;
                  Ignored_Ex   : Boolean;
               begin
                  case Wanted.Value.Action is
                     when OM.Power_Off =>
                        if not Was_DPMS_Off then
                           Blank_Active_HDMI_TX;
                        end if;
                        FreeSync_Active := False;
                        DDC.Enter_DPMS_Off (Link_Recovery);
                        Log ("radeon-gpu: DPMS Power_Off on HPD" & Img (Active_HPD) &
                             " (TX disabled; OTG" & Img (Active_Pipe) & " alive)");
                        Bump_Catalog_And_Notify;
                        Res.Status     := DP.Success;
                        Res.Connection := (if Conn then OD.Connected_Not_Lit else OD.Disconnected);
                     when OM.Power_On | OM.Power_Retrain =>
                        if Was_DPMS_Off then
                           DDC.Exit_DPMS_Off (Link_Recovery, Conn, Now);
                        end if;
                        if not Conn then
                           Log ("radeon-gpu: Set_Power wake deferred (HPD" & Img (Active_HPD) &
                                " disconnected; armed for auto light-up)");
                           Res.Status     := DP.Bad_State;
                           Res.Connection := OD.Disconnected;
                        elsif Wanted.Value.Action = OM.Power_On
                          and then not Wanted.Value.With_Mode
                          and then not Was_DPMS_Off
                          and then Link_Recovery.Phase = DDC.Link_Lit
                        then
                           Res.Status     := DP.Success;
                           Res.Connection := OD.Lit;
                        elsif Wanted.Value.With_Mode then
                           if not EDID_Valid or else Was_DPMS_Off then
                              Refresh_EDID_Catalog (Allow_Retry_Wait => False);
                           end if;
                           Try_Set_Mode (Wanted.Value.Target, Mode_Status, Force_Retrain => True);
                           if Mode_Status = DP.Success then
                              DDC.Record_Lightup_Result (Link_Recovery, True, Now, Ignored_Ex);
                              Bump_Catalog_And_Notify;
                              Res.Status     := DP.Success;
                              Res.Connection := OD.Lit;
                           else
                              --  Keep background retry loop armed so slow-waking
                              --  KVM switches or monitors recover automatically.
                              DDC.Schedule_Lightup (Link_Recovery, Now);
                              DDC.Record_Lightup_Result (Link_Recovery, False, Now, Ignored_Ex);
                              Res.Status     := Mode_Status;
                              Res.Connection := OD.Connected_Not_Lit;
                           end if;
                        else
                           DDC.Schedule_Lightup (Link_Recovery, Now);
                           Attempt_Reconnect_Lightup (Now);
                           if Link_Recovery.Phase = DDC.Link_Lit then
                              Res.Status     := DP.Success;
                              Res.Connection := OD.Lit;
                           else
                              Res.Status     := DP.Bad_State;
                              Res.Connection := OD.Connected_Not_Lit;
                           end if;
                        end if;
                     when OM.Power_Mirror | OM.Power_Extend =>
                        --  Single active output on radeon-gpu today; multi-pipe
                        --  mirror/extend topology switching is reserved for secondary outputs.
                        Res.Status     := DP.Unsupported;
                        Res.Connection := (if Link_Recovery.Phase = DDC.Link_Lit then OD.Lit
                                           elsif Conn then OD.Connected_Not_Lit
                                           else OD.Disconnected);
                  end case;
                  Res.Current := (OD.Extent (Screen_Width), OD.Extent (Screen_Height));
               end;
            end if;
            Resp := OM.Encode_Power_Result (OD.GPU_Backend, Res);
            Ignored := HIPC.Answer_Current (Sender, CuBit.Desktop_Messages.From_Wire (Resp));
         end;
         return;
      end if;

      --  Scanout protocol (0x0A03 Clear, 0x0A04 Get_Status, 0x0A05 Map_FB, 0x0A07 Present)
      if Label = OP_GPU_Get_Status then
         Msg.tag := (label => OP_GPU_Get_Status, length => 4,
                     protocol => 0, ipc => <>, reserved => 0);
         Msg.words :=
           [GPU_Status_OK,
            (if Flip_State.Ready then 1 else 0),
            Unsigned_64 (Screen_Width),
            Unsigned_64 (Screen_Height)];
         Ignored := HIPC.Answer_Current (Sender, Msg);
         return;
      elsif Label = OP_GPU_Map_Framebuffer then
         if not Flip_State.Ready
           or else Request.tag.length /= 4
           or else Request.words (0) > Unsigned_64 (FQ.Buffer_Index'Last)
           or else Request.words (1) not in 0 | Map_Forwardable
           or else Request.words (2) /= 0
           or else Request.words (3) /= 0
         then
            Reply_Status (Sender, OP_GPU_Map_Framebuffer, GPU_Error_Bad_State);
            return;
         end if;
         if not Scanout_ZC_Tried then
            Try_Upgrade_SDMA_Scanout;
         end if;
         declare
            Idx         : constant FQ.Buffer_Index := FQ.Buffer_Index (Request.words (0));
            Forwardable : constant Boolean := Request.words (1) = Map_Forwardable;
            Rights_Kept : constant H.Rights :=
              (if Forwardable
               then (Read => True, Write => True, Grant => True, others => False)
               else H.Read_Write);
            Res         : HIPC.Reply_Result;
         begin
            Msg.tag := (label => OP_GPU_Map_Framebuffer, length => 4,
                        protocol => 0, ipc => <>, reserved => 0);
            Msg.words :=
              [Request.words (0) + 1, 0,
               Unsigned_64 (Screen_Width) + Unsigned_64 (Screen_Height) * Half_Word,
               Unsigned_64 (Screen_Pitch)];
            Res := HIPC.Reply_With (Sender, Msg, [1 => HIPC.Copied (MO.Copy (Scanout_Mem (Idx), Rights_Kept))]);
            if Res.Outcome = HIPC.Refused then
               Reply_Status (Sender, OP_GPU_Map_Framebuffer, GPU_Error_Bad_State);
            end if;
         end;
         return;
      elsif Label = OP_GPU_Clear then
         if not Flip_State.Ready or else Flip_State.Owed
           or else Request.tag.length /= 4
           or else Request.words (0) > Unsigned_64 (Unsigned_32'Last)
         then
            Reply_Status (Sender, OP_GPU_Clear, GPU_Error_Bad_State);
            return;
         end if;
         declare
            Color : constant Unsigned_32 := Unsigned_32 (Request.words (0));
         begin
            for I in FQ.Buffer_Index loop
               MMIO.Fill_32 (Scanout_VA (I), Frame_Bytes, Color);
               if not SDMA_Const_Fill_VRAM (FQ.Slot_VRAM_Offset (I), Frame_Bytes, Color) then
                  MMIO.Fill_32 (Boot.VRAM_Virtual + FQ.Slot_VRAM_Offset (I), Frame_Bytes, Color);
               end if;
               Slot_Dirty (I) := False;
            end loop;
         end;
         Reply_Status (Sender, OP_GPU_Clear, GPU_Status_OK);
         return;
      elsif Label = OP_GPU_Get_Scanout_Token then
         if not Flip_State.Ready or else not VRAM_Mapped
           or else Scanout_Secret_Lo = 0 or else Scanout_Secret_Hi = 0
         then
            Reply_Status (Sender, OP_GPU_Get_Scanout_Token, GPU_Error_Bad_State);
            return;
         end if;
         Msg.tag := (label => OP_GPU_Get_Scanout_Token, length => 4,
                     protocol => 0, ipc => <>, reserved => 0);
         Msg.words :=
           [GPU_Status_OK,
            Scanout_Secret_Lo,
            Scanout_Secret_Hi,
            Unsigned_64 (Screen_Pitch)];
         Ignored := HIPC.Answer_Current (Sender, Msg);
         return;
      elsif Label = OP_GPU_Present_Buffer then
         if not Flip_State.Ready or else Request.tag.length /= 4
           or else Request.words (0) > Unsigned_64 (FQ.Buffer_Index'Last)
           or else Request.words (3) not in 0 | GPU_Present_Zero_Copy
         then
            Reply_Status (Sender, OP_GPU_Present_Buffer, GPU_Error_Unsupported);
            return;
         end if;
         declare
            Idx        : constant FQ.Buffer_Index := FQ.Buffer_Index (Request.words (0));
            XY         : constant Unsigned_64 := Request.words (1);
            WH         : constant Unsigned_64 := Request.words (2);
            Zero_Copy  : constant Boolean     := Request.words (3) = GPU_Present_Zero_Copy;
            X          : constant Unsigned_64 := XY mod Half_Word;
            Y          : constant Unsigned_64 := XY / Half_Word;
            W          : constant Unsigned_64 := WH mod Half_Word;
            H_Rows     : constant Unsigned_64 := WH / Half_Word;
            Outcome    : FQ.Submit_Outcome;
            Superseded : Boolean;
            T0, T1     : Unsigned_64;
            Saved      : HIPC.Saved_Reply;
         begin
            if X >= Unsigned_64 (Screen_Width) or else Y >= Unsigned_64 (Screen_Height)
              or else W not in 1 .. Unsigned_64 (Screen_Width)
              or else H_Rows not in 1 .. Unsigned_64 (Screen_Height)
            then
               Reply_Status (Sender, OP_GPU_Present_Buffer, GPU_Error_Unsupported);
               return;
            end if;
            if Zero_Copy and then not Scanout_ZC_Bound (Idx) then
               Reply_Status (Sender, OP_GPU_Present_Buffer, GPU_Error_Bad_State);
               return;
            end if;

            --  Drain any completed vblank latch before validating/copying so
            --  we never overwrite the live scanout buffer or falsely supersede
            --  a flip that already latched.
            Service_Flips;
            if Flip_State.Has_Shown and then Idx = Flip_State.Shown then
               Reply_Status (Sender, OP_GPU_Present_Buffer, GPU_Error_Bad_State);
               return;
            end if;

            if Zero_Copy then
               --  Zero-copy Vulkan VRAM scanout: pixels were rendered directly
               --  by GC 10.3.6 into BAR0 VRAM flip slot Idx and flushed out of
               --  GL2 by RELEASE_MEM EOP. Zero SDMA blit, zero CPU copy!
               if GFX_Flight_Count > 0 then
                  Service_In_Flight_GFX;
               end if;
               Slot_Dirty (Idx)      := False;
               Scanout_ZC_Used (Idx) := True;
               Zero_Copy_Flips       := Zero_Copy_Flips + 1;
               T0 := Now_Us;
               T1 := T0;
            else
               declare
                  Req_X0  : constant Natural := Natural (X);
                  Req_W   : constant Natural :=
                    Natural (Unsigned_64'Min (W, Unsigned_64 (Screen_Width) - X));
                  Req_X1  : constant Natural := Req_X0 + Req_W - 1;
                  Req_Y0  : constant Natural := Natural (Y);
                  Req_Len : constant Natural :=
                    Natural (Unsigned_64'Min (H_Rows, Unsigned_64 (Screen_Height) - Y));
                  Req_Y1  : constant Natural := Req_Y0 + Req_Len - 1;
                  Copy_X0 : Natural := Req_X0;
                  Copy_Y0 : Natural := Req_Y0;
                  Copy_X1 : Natural := Req_X1;
                  Copy_Y1 : Natural := Req_Y1;
                  Used_SDMA : Boolean := False;
               begin
                  if Scanout_ZC_Used (Idx) then
                     --  Transitioning back from zero-copy VRAM to CPU/sysmem:
                     --  refresh the entire slot from sysmem.
                     Scanout_ZC_Used (Idx) := False;
                     Copy_X0 := 0;
                     Copy_Y0 := 0;
                     Copy_X1 := Screen_Width - 1;
                     Copy_Y1 := Screen_Height - 1;
                  elsif Slot_Dirty (Idx) then
                     Copy_X0 := Natural'Min (Copy_X0, Slot_Dirty_X0 (Idx));
                     Copy_Y0 := Natural'Min (Copy_Y0, Slot_Dirty_Y0 (Idx));
                     Copy_X1 := Natural'Max (Copy_X1, Natural'Min (Slot_Dirty_X1 (Idx), Screen_Width - 1));
                     Copy_Y1 := Natural'Max (Copy_Y1, Natural'Min (Slot_Dirty_Y1 (Idx), Screen_Height - 1));
                  end if;
                  Slot_Dirty (Idx) := False;
                  for Other in FQ.Buffer_Index loop
                     if Other /= Idx then
                        if Slot_Dirty (Other) then
                           Slot_Dirty_X0 (Other) := Natural'Min (Slot_Dirty_X0 (Other), Req_X0);
                           Slot_Dirty_Y0 (Other) := Natural'Min (Slot_Dirty_Y0 (Other), Req_Y0);
                           Slot_Dirty_X1 (Other) := Natural'Max (Slot_Dirty_X1 (Other), Req_X1);
                           Slot_Dirty_Y1 (Other) := Natural'Max (Slot_Dirty_Y1 (Other), Req_Y1);
                        else
                           Slot_Dirty (Other)    := True;
                           Slot_Dirty_X0 (Other) := Req_X0;
                           Slot_Dirty_Y0 (Other) := Req_Y0;
                           Slot_Dirty_X1 (Other) := Req_X1;
                           Slot_Dirty_Y1 (Other) := Req_Y1;
                        end if;
                     end if;
                  end loop;

                  T0 := Now_Us;
                  if Scanout_SDMA_Copy and then SDMA_Online and then GART_Start_MC /= 0 then
                     declare
                        Copy_W     : constant Positive := Copy_X1 - Copy_X0 + 1;
                        Copy_H     : constant Positive := Copy_Y1 - Copy_Y0 + 1;
                        Pitch_Px   : constant Positive := Screen_Pitch / 4;
                        Slice_Px   : constant Positive := Pitch_Px * Screen_Height;
                        Slot_GART  : constant Unsigned_64 :=
                          GART_Start_MC + Unsigned_64 (Idx) * FQ.Slot_Stride_Bytes;
                     begin
                        MMIO.Write_Fence;
                        if Scanout_SDMA_Subwin and then Copy_W < Pitch_Px then
                           Used_SDMA :=
                             SDMA_Copy_Subwin_GART_To_VRAM
                               (Src_Base_MC  => Slot_GART,
                                Dst_Base_MC  => FQ.Slot_MC_Address (FB_MC_Base, Idx),
                                Pitch_Pixels => Pitch_Px,
                                Slice_Pixels => Slice_Px,
                                X            => Copy_X0,
                                Y            => Copy_Y0,
                                Width        => Copy_W,
                                Height       => Copy_H);
                        elsif Copy_W < Pitch_Px
                          and then Copy_H <= 1_024
                          and then Copy_W * 4 < (Screen_Pitch * 3) / 4
                        then
                           Used_SDMA :=
                             SDMA_Copy_Rect_Rows_GART_To_VRAM
                               (Src_Base_MC  => Slot_GART,
                                Dst_VRAM_Off => FQ.Slot_VRAM_Offset (Idx),
                                Pitch_Bytes  => Screen_Pitch,
                                X            => Copy_X0,
                                Y            => Copy_Y0,
                                Width        => Copy_W,
                                Height       => Copy_H);
                        else
                           declare
                              Row_Byte_Off : constant Unsigned_64 :=
                                Unsigned_64 (Copy_Y0) * Unsigned_64 (Screen_Pitch);
                              Row_Bytes    : constant Unsigned_64 :=
                                Unsigned_64 (Copy_H) * Unsigned_64 (Screen_Pitch);
                           begin
                              Used_SDMA :=
                                SDMA_Copy_GART_To_VRAM
                                  (Src_GART_MC  => Slot_GART + Row_Byte_Off,
                                   Dst_VRAM_Off => FQ.Slot_VRAM_Offset (Idx) + Row_Byte_Off,
                                   Byte_Count   => Row_Bytes);
                           end;
                        end if;
                     end;
                  end if;
                  if not Used_SDMA then
                     MMIO.Copy_Rect_To_WC
                       (Src_Base    => Scanout_VA (Idx),
                        Dst_Base    => Boot.VRAM_Virtual + FQ.Slot_VRAM_Offset (Idx),
                        Pitch_Bytes => Screen_Pitch,
                        Start_X     => Copy_X0,
                        Start_Y     => Copy_Y0,
                        Width_Px    => Copy_X1 - Copy_X0 + 1,
                        Row_Count   => Copy_Y1 - Copy_Y0 + 1);
                     Flush_HDP_Write;
                  end if;
                  T1 := Now_Us;
               end;
            end if;
            if T1 >= T0 then
               Last_Copy_Us := T1 - T0;
               if Last_Copy_Us > Max_Copy_Us then
                  Max_Copy_Us := Last_Copy_Us;
               end if;
            end if;

            --  Re-check vblank latch in case a previously armed flip latched
            --  during the copy, before deciding whether to supersede it.
            Service_Flips;
            FQ.Submit (Flip_State, Idx, T1, Outcome, Superseded);
            if Outcome /= FQ.Armed then
               Reply_Status (Sender, OP_GPU_Present_Buffer, GPU_Error_Bad_State);
               return;
            end if;

            --  Mailbox: immediately retire any prior unlatched flip.
            if Superseded and then Present_Reply_Owed then
               Answer_Present (GPU_Status_Superseded);
            end if;

            --  Program atomic DCN 3.1.5 HUBP primary flip (LINEAR, SW_64KB_R_X, or SW_64KB_R_X+DCC).
            Arm_HUBP_Flip
              (Active_Pipe,
               Slot_Scanout_MC (Idx),
               Tiled         => Zero_Copy and then Scanout_ZC_Tiled (Idx),
               Use_DCC       => Zero_Copy and then Scanout_ZC_DCC (Idx),
               Meta_MC       => (if Zero_Copy and then Scanout_ZC_DCC (Idx)
                                 then FQ.Slot_DCC_MC_Address (FB_MC_Base, Idx) else 0),
               Meta_Pitch_Px => (if Zero_Copy and then Scanout_ZC_DCC (Idx)
                                 then Scanout_ZC_Meta_Pitch (Idx) else 0));

            Saved := HIPC.Save_Reply;
            if Saved.Saved then
               Present_Reply      := Saved.Handle;
               Present_Reply_Owed := True;
            else
               Reply_Status (Sender, OP_GPU_Present_Buffer, GPU_Status_OK);
            end if;
         end;
         return;
      end if;

      --  GPU Plane Protocol (0x0A10..0x0A15: Describe_Scanout + 256x256 Cursor)
      declare
         Raw_Wire : constant DP.Wire_Message := CuBit.Desktop_Messages.To_Wire (Request);
         Wire     : constant DP.Wire_Message := DSP.Without_Output (Raw_Wire);
         Resp     : DP.Wire_Message;
      begin
         if not DSP.Valid_Output (Raw_Wire)
           or else Natural (DSP.Output_Of (Raw_Wire)) /= 0
         then
            Resp := GP.Encode_Status (GP.Query, GP.Unsupported);
            Resp.Label := Label;
            Ignored := HIPC.Answer_Current (Sender, CuBit.Desktop_Messages.From_Wire (Resp));
            return;
         end if;

         if Wire = GP.Describe_Request then
            if Pipe_Found and then (Flip_State.Ready or else Cursor_Ready) then
               Resp := GP.Encode (GP.Scanout'
                 (Source => GP.Firmware_Framebuffer,
                  Width  => DSP.DP.Positive_Extent (Screen_Width),
                  Height => DSP.DP.Positive_Extent (Screen_Height),
                  Pitch  => Screen_Pitch));
            else
               Resp := GP.Encode_Status (GP.Describe_Scanout, GP.Unsupported);
            end if;
         elsif Label = GP.Code (GP.Query) then
            declare
               D : constant GP.Plane_Decoding := GP.Decode_Plane (GP.Query, Wire);
            begin
               if D.Valid and then D.Value = 1 and then Cursor_Ready then
                  Resp := GP.Encode (GP.Description'
                    (Count => 1,
                     Descriptor =>
                       (Kinds        => [DPL.Cursor => True, others => False],
                        Formats      => [DPL.ARGB8888 => True, others => False],
                        Max_Width    => Regs.Cursor_Dim,
                        Max_Height   => Regs.Cursor_Dim,
                        Scaler       => False,
                        Z            => 1,
                        Host_Pointer => False)));
               else
                  Resp := GP.Encode_Status (GP.Query, GP.Unsupported);
               end if;
            end;
         elsif Label = GP.Code (GP.Map_Plane) then
            declare
               D   : constant GP.Plane_Decoding := GP.Decode_Plane (GP.Map_Plane, Wire);
               Res : HIPC.Reply_Result;
            begin
               if D.Valid and then D.Value = 1 and then Cursor_Ready then
                  Resp := GP.Encode (GP.Buffer'(Regs.Cursor_Dim, Regs.Cursor_Dim));
                  Res := HIPC.Reply_With
                    (Sender, CuBit.Desktop_Messages.From_Wire (Resp),
                     [1 => HIPC.Copied (MO.Copy (Cursor_Mem, H.Read_Write))]);
                  if Res.Outcome /= HIPC.Refused then
                     return;
                  end if;
               end if;
               Resp := GP.Encode_Status (GP.Map_Plane, GP.Bad_State);
            end;
         elsif Label = GP.Code (GP.Show_Plane) then
            declare
               D : constant GP.Show_Decoding := GP.Decode_Show (Wire);
            begin
               if D.Valid and then D.Value.Plane = 1 and then Cursor_Ready then
                  MMIO.Copy_Bytes_To_WC
                    (Src_Base   => Cursor_VA,
                     Dst_Base   => Boot.VRAM_Virtual + FQ.Cursor_VRAM_Offset,
                     Byte_Count => FQ.Cursor_VRAM_Bytes);
                  Flush_HDP_Write;
                  Set_Cursor_Position
                    (Integer (D.Value.At_Position.X), Integer (D.Value.At_Position.Y),
                     Enable => True);
                  Cursor_Shows := Cursor_Shows + 1;
                  if not Cursor_Logged then
                     Cursor_Logged := True;
                     Log ("radeon-gpu: hardware cursor active on pipe " & Img (Active_Pipe) &
                          " at " & Integer'Image (Integer (D.Value.At_Position.X)) & "," &
                          Integer'Image (Integer (D.Value.At_Position.Y)));
                  end if;
                  Resp := GP.Encode_Status (GP.Show_Plane, GP.Accepted);
               else
                  Resp := GP.Encode_Status (GP.Show_Plane, GP.Bad_State);
               end if;
            end;
         elsif Label = GP.Code (GP.Move_Plane) then
            declare
               D : constant GP.Move_Decoding := GP.Decode_Move (Wire);
            begin
               if D.Valid and then D.Value.Plane = 1 and then Cursor_Ready then
                  Set_Cursor_Position
                    (Integer (D.Value.At_Position.X), Integer (D.Value.At_Position.Y),
                     Enable => True);
                  Cursor_Moves := Cursor_Moves + 1;
                  Resp := GP.Encode_Status (GP.Move_Plane, GP.Accepted);
               else
                  Resp := GP.Encode_Status (GP.Move_Plane, GP.Bad_State);
               end if;
            end;
         elsif Label = GP.Code (GP.Hide_Plane) then
            declare
               D : constant GP.Plane_Decoding := GP.Decode_Plane (GP.Hide_Plane, Wire);
            begin
               if D.Valid and then D.Value = 1 and then Cursor_Ready then
                  Set_Cursor_Position (0, 0, Enable => False);
                  Resp := GP.Encode_Status (GP.Hide_Plane, GP.Accepted);
               else
                  Resp := GP.Encode_Status (GP.Hide_Plane, GP.Bad_State);
               end if;
            end;
         else
            Resp := GP.Encode_Status (GP.Query, GP.Unsupported);
            Resp.Label := Label;
         end if;

         Ignored := HIPC.Answer_Current (Sender, CuBit.Desktop_Messages.From_Wire (Resp));
      end;
   end Handle_Request;

   procedure Quiesce_For_Live_Swap is
      Tmp : Unsigned_32;
   begin
      Log ("radeon-gpu: quiescing for live driver hot-swap");
      if Stage6_FW_Loan_Ready then
         CuBit.Memory_Loans.Close (Stage6_FW_Loan);
         Stage6_FW_Loan_Ready := False;
      end if;
      Stage6_State := Stage6_Done;
      if MMIO_Mapped then
         if Active_Transport = MS.HDMI_FRL and then Boot_Snap_Captured and then Boot_Link_Snap.Valid then
            Restore_Link_Snapshot (Boot_Link_Snap);
            if Boot_Pipe_Snap.Valid then
               Write_OTG_And_HUBP
                 (Boot_Pipe_Snap.Pipe, Boot_Pipe_Snap.OTG, Boot_Pipe_Snap.HUBP_Pitch,
                  Boot_Pipe_Snap.HUBP_Start, Boot_Pipe_Snap.HUBP_Dim,
                  Boot_Pipe_Snap.V_Total_Control);
            end if;
         else
            if Active_ODM_Segments = 2 then
               Teardown_ODM_Combine_2 (Boot_Link_Snap);
            end if;
            if Active_Transport = MS.HDMI_FRL then
               Disable_HDMI_FRL_And_Restore_DIO;
            end if;
         end if;
         --  Stop IH 5.2.1 DMA writes before devmgr releases IH_DMA pages.
         if IH_Armed then
            MMIO.Write_Reg
              (OSS_Base_0, Regs.IH_Reg_RB_CNTL,
               Regs.Encode_IH_RB_CNTL
                 (Enable_Ring => False, Enable_Intr => False,
                  Enable_MSI_Rearm => False, Clear_Overflow => False,
                  Use_VRAM => IH_In_VRAM));
            IH_Armed := False;
         end if;
         --  Halt SDMA0 RB, MEC1, and ME/PFP/CE cleanly so zero GPU DMA is in flight
         --  while devmgr reclaims old Sysmem GTT slabs and launches the successor.
         if SDMA_Online then
            Tmp := MMIO.Read_Reg (SDMA0_Base_0, PM4.GC_Reg_SDMA0_RB_CNTL);
            MMIO.Write_Reg (SDMA0_Base_0, PM4.GC_Reg_SDMA0_RB_CNTL,
                            Tmp and not Unsigned_32'(16#0000_0001#));
            SDMA_Online := False;
         end if;
         if GFX_Online then
            MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_MEC_CNTL, 16#5000_0000#);
            Tmp := MMIO.Read_Reg (GC_Base_0, PM4.GC_Reg_CP_ME_CNTL);
            MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_ME_CNTL, Tmp or 16#1500_0000#);
            MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_GRBM_GFX_CNTL, 0);
            MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_GFX_HQD_ACTIVE, 0);
            MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_GFX_HQD_MAPPED, 0);
            MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_GRBM_GFX_CNTL, 16#0000_0004#);
            MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_CP_HQD_ACTIVE, 0);
            MMIO.Write_Reg (GC_Base_0, PM4.GC_Reg_GRBM_GFX_CNTL, 0);
            GFX_Online := False;
         end if;
         Flush_HDP_Write;
      end if;
   end Quiesce_For_Live_Swap;

   ---------------------------------------------------------------------------
   --  CuBit.Foundation.GPU_Driver lifecycle callbacks
   ---------------------------------------------------------------------------
   procedure Configure_Radeon
     (Has_Config            : Boolean;
      From                  : CuBit.Messages.Process_ID;
      Request               : CuBit.Messages.Message;
      Config_OK             : out Boolean;
      IRQ                   : out CuBit.Handles.Interrupt;
      IRQ_Count             : out Positive;
      Bind_IRQ_To_Thread    : out Boolean;
      Send_Reply            : out Boolean;
      Reply_Label           : out CuBit.Foundation.Operation_Label;
      Bind_IRQ_Before_Reply : out Boolean)
   is
      pragma Unreferenced (From);
   begin
      Log ("radeon-gpu: starting (pure-Ada/SPARK DCN 3.1.5 + IH 5.2.1 bring-up)");
      Config_OK             := False;
      IRQ                   := CuBit.Handles.No_Interrupt;
      IRQ_Count             := 1;
      Bind_IRQ_To_Thread    := True;
      Send_Reply            := False;
      Reply_Label           := 16#F000#;
      Bind_IRQ_Before_Reply := False;

      if not Has_Config then
         Log ("radeon-gpu: timed out waiting for devmgr bootstrap Configure",
              CuBit.Log_Records.Warning);
         return;
      end if;

      if Request.authorityTag = Boot.Broker_Tag
        and then Request.tag.label = Boot.Configure_Label
      then
         Config := Boot.Decode_Config
           ([Request.words (0), Request.words (1), Request.words (2), Request.words (3)]);
         Config_OK := Config.Valid;
      end if;
   end Configure_Radeon;

   procedure Step_Stage_6_Once is
      FW_Done : Boolean := False;
   begin
      case Stage6_State is
         when Stage6_Probe_FW =>
            Probe_One_Firmware_Blob (FW_Done);
            if FW_Done then
               Stage6_State := Stage6_SMU_GFXHUB;
            end if;
         when Stage6_SMU_GFXHUB =>
            Init_Stage_6_SMU_And_GFXHUB;
            Stage6_State := Stage6_PSP;
         when Stage6_PSP =>
            Init_Stage_6_PSP_Step;
            Stage6_State := Stage6_Engines_DMCUB;
         when Stage6_Engines_DMCUB =>
            Init_Stage_6_Engines_And_DMCUB;
            Stage6_State := Stage6_Promote_And_Arm;
         when Stage6_Promote_And_Arm =>
            Promote_Boot_Refresh_Rate;
            Arm_Render_Control_Watch;
            Stage6_State := Stage6_Done;
         when Stage6_Idle | Stage6_Done =>
            null;
      end case;
   end Step_Stage_6_Once;

   procedure Probe_Radeon
     (Present   : out Boolean;
      IRQ       : out CuBit.Handles.Interrupt;
      IRQ_Count : out Positive)
   is
   begin
      IRQ       := CuBit.Handles.No_Interrupt;
      IRQ_Count := 1;
      if Config.Valid then
         Init_Stage_0_Mappings;
         if MMIO_Mapped then
            Init_Stage_1_IP_Discovery;
            Init_Stage_2_Scan_DCN_Pipes;
            Init_Stage_3_IH_And_MSI;
            Init_Stage_4_Scanout_And_Cursor;
            Init_Stage_5_DDC_HPD_And_Modes;
            --  BOOT-003.3: Register DRIVER_GPU as soon as DCN scanout,
            --  hardware cursor, and EDID modes are ready so display.svc and
            --  desktop.svc start Frame 1 immediately. Stage 6 (firmware
            --  probe, SMU, PSP, GFX/SDMA rings, DMCUB, high-refresh promotion,
            --  and 3D render control) advances incrementally in Poll_Radeon_Work.
            Stage6_State := Stage6_Probe_FW;
         end if;
         Present := MMIO_Mapped;
      else
         Log ("radeon-gpu: invalid bootstrap configuration; idle", CuBit.Log_Records.Warning);
         Present := False;
      end if;

      if IH_Armed
        and then Startup.Device.Present
        and then CuBit.Device_Interrupts.Block_Of (Startup.Device.Value).Valid
      then
         IRQ := Startup.Device.Value;
      end if;

      if Startup.Registration.Present then
         Log ("radeon-gpu: registering DRIVER_GPU" &
              " ready=" & Boolean'Image (Flip_State.Ready) &
              " cursor=" & Boolean'Image (Cursor_Ready));
      else
         Log ("radeon-gpu: registration capability absent (another GPU owns DRIVER_GPU)");
      end if;
   end Probe_Radeon;

   procedure On_Radeon_IRQ (Bits : Unsigned_64; Done : in out Boolean) is
      pragma Unreferenced (Bits, Done);
   begin
      MSI_Notifs      := MSI_Notifs + 1;
      Last_IH_Saw_MSI := True;
   end On_Radeon_IRQ;

   procedure On_Control_Event
     (Item : CuBit.Control_Events.Event;
      Done : in out Boolean)
   is
      pragma Unreferenced (Done);
   begin
      for S in RS.Session_Slot loop
         if Queue_Links (S).Chan.Active and then Ch.Ended (Queue_Links (S).Chan, Item) then
            Cleanup_Session_Runtime (S);
         end if;
      end loop;
   end On_Control_Event;

   procedure Poll_Radeon_Work
     (Now           : CuBit.Foundation.Milliseconds;
      Did_Work      : out Boolean;
      Sleep_Allowed : out Boolean;
      Done          : in out Boolean)
   is
      pragma Unreferenced (Done);
      Now_U64 : constant Unsigned_64 := Unsigned_64 (Now);
      Stage6_Active : constant Boolean :=
        MMIO_Mapped and then Stage6_State not in Stage6_Idle | Stage6_Done;
   begin
      Service_MSI_Bringup;
      Service_Flips;
      Service_GPU_Queues;

      if Stage6_Active then
         Step_Stage_6_Once;
      elsif not Render_Ctrl_Armed
        or else (Slept_Last_Turn
                 and then not Last_IH_Saw_MSI
                 and then not Had_Request_This_Turn)
        or else Now_U64 >= Last_Ctrl_Poll_Ms + 50
      then
         Last_Ctrl_Poll_Ms := Now_U64;
         Service_Render_Control;
      end if;
      Slept_Last_Turn       := False;
      Last_IH_Saw_MSI       := False;
      Had_Request_This_Turn := False;

      Service_Power_Policy;
      Service_Hotplug;
      Maybe_Log_Stats;
      Did_Work      := Stage6_Active;
      Sleep_Allowed := not Stage6_Active;
   end Poll_Radeon_Work;

   procedure Before_Radeon_Sleep (Work_Pending : out Boolean) is
   begin
      if MMIO_Mapped and then Stage6_State not in Stage6_Idle | Stage6_Done then
         Work_Pending := True;
         return;
      end if;
      --  Arm GPU queue Server_Wake_At before sleeping so clients send OP_KICK
      --  with <10 us wakeup latency.
      Work_Pending :=
        (GFX_Flight_Count < Max_GFX_In_Flight) and then Arm_Queue_Wake_Words;
      if not Work_Pending then
         Slept_Last_Turn := True;
      end if;
   end Before_Radeon_Sleep;

   function Radeon_Deadline
     (Now : CuBit.Foundation.Milliseconds) return CuBit.Foundation.Milliseconds
   is
      use type CuBit.Foundation.Milliseconds;
      Wait_Ms : constant CuBit.Foundation.Milliseconds :=
        (if (MMIO_Mapped and then Stage6_State not in Stage6_Idle | Stage6_Done) then 1
         elsif Flip_State.Owed or else GFX_Flight_Count > 0 then 2
         else 25);
   begin
      if Now <= CuBit.Foundation.Milliseconds'Last - Wait_Ms then
         return Now + Wait_Ms;
      end if;
      return CuBit.Foundation.Milliseconds'Last;
   end Radeon_Deadline;

   package Radeon_GPU_Driver is new CuBit.Foundation.GPU_Driver
     (Service_Role              =>
        (if Startup.Registration.Present
         then CuBit.Foundation.Role_ID (DRIVER_GPU)
         else CuBit.Foundation.No_Role),
      Max_Carried_Handles       => 4,
      Route_Console_To_Logstore => True,
      Deliver_Control_Events    => True,
      Hot_Swap_Stop_Label       => CuBit.Foundation.Operation_Label (Boot.Stop_Label),
      Hot_Swap_Stop_Badge       => CuBit.Foundation.Authority_Badge (Boot.Broker_Tag),
      Readiness                 => CuBit.Foundation.Lifecycle.No_Ready_Endpoint,
      Missing_Policy            => CuBit.Foundation.Lifecycle.Serve_Faulted_State,
      Configure_Mode            => CuBit.Foundation.Lifecycle.Wait_Configure_IPC,
      Configure_Timeout_Ms      => 5_000,
      Configure_And_Bind        => Configure_Radeon,
      Probe_And_Init            => Probe_Radeon,
      On_IRQ                    => On_Radeon_IRQ,
      Handle_Request            => Handle_Request,
      On_Event                  => On_Control_Event,
      Poll_Work                 => Poll_Radeon_Work,
      Before_Sleep              => Before_Radeon_Sleep,
      Next_Deadline             => Radeon_Deadline,
      Quiesce                   => Quiesce_For_Live_Swap);

begin
   Radeon_GPU_Driver.Run
     (Registration =>
        (if Startup.Registration.Present
         then Startup.Registration.Value
         else CuBit.Handles.No_Notification));
end Main;
