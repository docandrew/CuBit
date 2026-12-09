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
with Endpoint_ABI;
with Memory_Object_ABI;
with CuBit.Console_Route;
with CuBit.Desktop_Messages;
with CuBit.Desktop_Protocol;
with CuBit.Device_Interrupts;
with CuBit.Display_Planes;
with CuBit.Display_Protocol;
with CuBit.GPU_Plane_Protocol;
with CuBit.Handles;
with CuBit.Handles.Devices;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Handles.Notifications;
with CuBit.Log;
with CuBit.Log_Records;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Monitor_EDID;
with CuBit.Monitor_EDID.Catalog;
with CuBit.Monotonic;
with CuBit.Output_Discovery;
with CuBit.Output_Modes;
with CuBit.Present_Timing;
with Radeon_GPU_Boot;
with Radeon_GPU_DCN315_DDC;
with Radeon_GPU_DCN315_Modeset;
with Radeon_GPU_DCN315_Regs;
with Radeon_GPU_Flip_Queue;
with Radeon_GPU_IP_Discovery;
with Radeon_GPU_MMIO;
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
   package GP   renames CuBit.GPU_Plane_Protocol;
   package EDID renames CuBit.Monitor_EDID;
   package Cat  renames CuBit.Monitor_EDID.Catalog;
   package OD   renames CuBit.Output_Discovery;
   package OM   renames CuBit.Output_Modes;
   package PT   renames CuBit.Present_Timing;
   package Boot renames Radeon_GPU_Boot;
   package DDC  renames Radeon_GPU_DCN315_DDC;
   package MS   renames Radeon_GPU_DCN315_Modeset;
   package IPD  renames Radeon_GPU_IP_Discovery;
   package Regs renames Radeon_GPU_DCN315_Regs;
   package FQ   renames Radeon_GPU_Flip_Queue;
   package MMIO renames Radeon_GPU_MMIO;

   use type MO_A.Outcome;
   use type HIPC.Reply_Outcome;
   use type DP.Wire_Message;
   use type DP.Status_Code;
   use type DPL.Plane_Number;
   use type IPD.Parse_Status;
   use type DDC.I2C_Outcome;
   use type MS.Admission_Verdict;
   use type MS.Link_Transport;
   use type MS.Modeset_Phase;
   use type FQ.Submit_Outcome;
   use type OM.Rate_Choice;
   use type PT.Latch_Source;

   Page_Bytes : constant Unsigned_64 := 4_096;
   Half_Word  : constant Unsigned_64 := 2 ** 32;

   --  CuBit native GPU scanout IPC opcodes (matching display.svc & intel-gpu).
   OP_GPU_Clear           : constant Unsigned_32 := 16#0A03#;
   OP_GPU_Get_Status      : constant Unsigned_32 := 16#0A04#;
   OP_GPU_Map_Framebuffer : constant Unsigned_32 := 16#0A05#;
   OP_GPU_Present_Buffer  : constant Unsigned_32 := 16#0A07#;

   GPU_Status_OK          : constant Unsigned_64 := 0;
   GPU_Error_Bad_State    : constant Unsigned_64 := 3;
   GPU_Error_Unsupported  : constant Unsigned_64 := 5;
   GPU_Status_Superseded  : constant Unsigned_64 := 6;
   GPU_Status_Stalled     : constant Unsigned_64 := 7;
   Map_Forwardable        : constant Unsigned_64 := 1;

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
   DMU_Base_2    : Unsigned_32 := 16#0000_34C0#; -- DCN 3.1.5 HUBP/OTG/CURSOR/DPP
   OSS_Base_0    : Unsigned_32 := 16#0000_10A0#; -- OSSSYS IH 5.2.1
   NBIO_Base_2   : Unsigned_32 := 16#0000_0D20#; -- NBIO 7.3.0 MEMSIZE / INT_CNTL

   MMIO_Mapped     : Boolean := False;
   VRAM_Mapped     : Boolean := False;
   Doorbell_Mapped : Boolean := False;

   --  Active firmware display pipe.
   Pipe_Found    : Boolean         := False;
   Active_Pipe   : Regs.Pipe_Index := 0;
   FB_MC_Base    : Unsigned_64     := 0;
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

   --  IH 5.2.1 interrupt ring & MSI state.
   Device_IRQ         : CuBit.Device_Interrupts.Receiver := CuBit.Device_Interrupts.No_Receiver;
   IH_Armed           : Boolean     := False;
   MSI_Enabled        : Boolean     := False;
   MSI_Attempts       : Natural     := 0;
   Last_MSI_Try_Ms    : Unsigned_64 := 0;
   IH_RPTR_Bytes      : Unsigned_32 := 0;
   IH_Total_IVs       : Unsigned_64 := 0;
   IH_Flip_IVs        : Unsigned_64 := 0;
   IH_VLine_IVs       : Unsigned_64 := 0;
   MSI_Notifs         : Unsigned_64 := 0;

   --  Pending Present reply (answered upon hardware latch or deadline).
   Present_Reply_Owed : Boolean     := False;
   Present_Reply      : H.Reply     := H.No_Reply;
   Last_Stall_Log_Us  : Unsigned_64 := 0;
   Last_Stats_Ms      : Unsigned_64 := 0;
   Last_Copy_Us       : Unsigned_64 := 0;
   Max_Copy_Us        : Unsigned_64 := 0;
   Last_Period_Us     : Unsigned_64 := 16_667;
   Last_Latch_Us      : Unsigned_64 := 0;

   --  Output catalog revision (CuBit.Output_Discovery) & Watch notification.
   Output_Rev         : OD.Catalog_Revision := 1;
   Watch_Reply_Owed   : Boolean             := False;
   Watch_Reply        : H.Reply             := H.No_Reply;
   Watch_Waker        : N.Waker             := N.No_Waker;

   --  Phase 2b (RADEON-001.5): DDC/I2C EDID + DisplayID, HPD, and Modeset.
   Max_Ext_Blocks     : constant := 3; -- 4 blocks = 512 bytes (EDID + CTA-861 + DisplayID)
   Mode_Cap           : constant Positive := Cat.Capacity (Max_Ext_Blocks);
   Active_DDC         : DDC.DDC_Index := 0;
   HPD_States         : array (DDC.HPD_Index) of DDC.HPD_Pin_State := [others => <>];
   HPD_Reprobe_Due    : Boolean := False;
   HPD_IRQs           : Unsigned_64 := 0;
   EDID_Valid         : Boolean := False;
   EDID_Base          : Cat.Block := [others => 0];
   EDID_Exts          : Cat.Block_Array (1 .. Max_Ext_Blocks) := [others => [others => 0]];
   EDID_Ext_Count     : Natural range 0 .. Max_Ext_Blocks := 0;
   Monitor_ID         : Cat.Identity;
   Monitor_Size       : Cat.Physical_Size;
   Monitor_HDMI       : Cat.Sink_Limits;
   Mode_List          : Cat.Mode_List (Capacity => Mode_Cap);
   Mode_Plans         : array (1 .. Mode_Cap) of MS.Mode_Plan;
   Live_Mode_Idx      : Natural := 0;
   Live_Clock_10kHz   : Natural := 0;
   Modeset_State      : MS.Modeset_Tracker;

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
       Surface_Pitch    => MMIO.Read_Reg (DMU_Base_2, Regs.HUBP_Reg (Pipe, Regs.HUBPREQ0_SURFACE_PITCH)),
       Primary_Addr_Lo  => MMIO.Read_Reg (DMU_Base_2, Regs.HUBP_Reg (Pipe, Regs.HUBPREQ0_PRIMARY_SURF_ADDR)),
       Primary_Addr_Hi  => MMIO.Read_Reg (DMU_Base_2, Regs.HUBP_Reg (Pipe, Regs.HUBPREQ0_PRIMARY_SURF_ADDR_HI)),
       Earliest_Addr_Lo => MMIO.Read_Reg (DMU_Base_2, Regs.HUBP_Reg (Pipe, Regs.HUBPREQ0_EARLIEST_INUSE)),
       Earliest_Addr_Hi => MMIO.Read_Reg (DMU_Base_2, Regs.HUBP_Reg (Pipe, Regs.HUBPREQ0_EARLIEST_INUSE_HI)),
       Flip_Control     => MMIO.Read_Reg (DMU_Base_2, Regs.HUBP_Reg (Pipe, Regs.HUBPREQ0_FLIP_CONTROL))));

   function Read_Earliest_MC (Pipe : Regs.Pipe_Index) return Unsigned_64 is
      Lo : constant Unsigned_32 :=
        MMIO.Read_Reg (DMU_Base_2, Regs.HUBP_Reg (Pipe, Regs.HUBPREQ0_EARLIEST_INUSE));
      Hi : constant Unsigned_32 :=
        MMIO.Read_Reg (DMU_Base_2, Regs.HUBP_Reg (Pipe, Regs.HUBPREQ0_EARLIEST_INUSE_HI));
   begin
      return Regs.Combine_MC_Addr (Lo, Hi);
   end Read_Earliest_MC;

   --  Arm an atomic VSync primary surface flip on Active_Pipe to MC_Addr.
   procedure Arm_HUBP_Flip (Pipe : Regs.Pipe_Index; MC_Addr : Unsigned_64) is
      Flip_Ctl_Reg : constant Unsigned_32 := Regs.HUBP_Reg (Pipe, Regs.HUBPREQ0_FLIP_CONTROL);
      Addr_Hi_Reg  : constant Unsigned_32 := Regs.HUBP_Reg (Pipe, Regs.HUBPREQ0_PRIMARY_SURF_ADDR_HI);
      Addr_Lo_Reg  : constant Unsigned_32 := Regs.HUBP_Reg (Pipe, Regs.HUBPREQ0_PRIMARY_SURF_ADDR);
      Ctl          : constant Unsigned_32 := MMIO.Read_Reg (DMU_Base_2, Flip_Ctl_Reg);
      --  Keep SURFACE_FLIP_TYPE = 0 (vsync/frame-boundary tear-free flip).
      Unlocked     : constant Unsigned_32 :=
        Ctl and not (Regs.FLIP_UPDATE_LOCK_Bit or 16#0000_0002#);
      Locked       : constant Unsigned_32 := Unlocked or Regs.FLIP_UPDATE_LOCK_Bit;
   begin
      MMIO.Write_Reg (DMU_Base_2, Flip_Ctl_Reg, Locked);
      MMIO.Write_Reg (DMU_Base_2, Addr_Hi_Reg,
                      Unsigned_32 (Shift_Right (MC_Addr, 32) and 16#FFFF#));
      MMIO.Write_Reg (DMU_Base_2, Addr_Lo_Reg,
                      Unsigned_32 (MC_Addr and 16#FFFF_FFFF#));
      MMIO.Write_Reg (DMU_Base_2, Flip_Ctl_Reg, Unlocked);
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
   procedure Program_Cursor_Attributes is
      MC_Addr : constant Unsigned_64 := FQ.Cursor_MC_Address (FB_MC_Base);
   begin
      MMIO.Write_Reg (DMU_Base_2, Regs.HUBP_Reg (Active_Pipe, Regs.CURSOR0_0_SURFACE_ADDR_HI),
                      Unsigned_32 (Shift_Right (MC_Addr, 32) and 16#FFFF#));
      MMIO.Write_Reg (DMU_Base_2, Regs.HUBP_Reg (Active_Pipe, Regs.CURSOR0_0_SURFACE_ADDR),
                      Unsigned_32 (MC_Addr and 16#FFFF_FFFF#));
      MMIO.Write_Reg (DMU_Base_2, Regs.HUBP_Reg (Active_Pipe, Regs.CURSOR0_0_SIZE),
                      Regs.Cursor_Size_Word);
      MMIO.Write_Reg (DMU_Base_2, Regs.HUBP_Reg (Active_Pipe, Regs.HUBPREQ0_CURSOR_SETTINGS),
                      Regs.Cursor_Settings_Word);
      MMIO.Write_Reg (DMU_Base_2, Regs.HUBP_Reg (Active_Pipe, Regs.CURSOR0_0_CONTROL),
                      Regs.Encode_HUBP_Cursor_Control (Enable => False));
      MMIO.Write_Reg (DMU_Base_2, Regs.CNVC_Cur_Reg (Active_Pipe),
                      Regs.Encode_CNVC_Cursor_Control (Enable => False));
   end Program_Cursor_Attributes;

   procedure Set_Cursor_Position (X, Y : Integer; Enable : Boolean) is
      Calc : constant Regs.Cursor_Regs :=
        (if Enable then Regs.Compute_Cursor_Regs (X, Y, Screen_Width, Screen_Height)
         else (Visible => False, others => 0));
   begin
      if not Cursor_Ready then
         return;
      end if;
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
                  if Hw = IPD.HWID_DMU and then Found.Item.Num_Bases >= 3 then
                     DMU_Base_2 := Found.Item.Base_Address (2);
                  elsif Hw = IPD.HWID_OSSSYS and then Found.Item.Num_Bases >= 1 then
                     OSS_Base_0 := Found.Item.Base_Address (0);
                  elsif Hw = IPD.HWID_NBIF and then Found.Item.Num_Bases >= 3 then
                     NBIO_Base_2 := Found.Item.Base_Address (2);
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
                 " total=" & Img (Dec.Total_Width) & "x" & Img (Dec.Total_Height) &
                 " pitch_px=" & Img (Dec.Pitch_Pixels) &
                 " fmt=" & Hex (Unsigned_64 (Dec.Pixel_Format), 2) &
                 " mc=" & Hex (Dec.Primary_MC_Addr) &
                 " inuse=" & Hex (Dec.Earliest_MC_Addr) &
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
               Screen_Width  := Dec.Active_Width;
               Screen_Height := Dec.Active_Height;
               Screen_Pitch  := Dec.Pitch_Bytes;
               Frame_Bytes   := Unsigned_64 (Screen_Pitch) * Unsigned_64 (Screen_Height);
               Frame_Pages   := (Frame_Bytes + Page_Bytes - 1) / Page_Bytes;
            end if;
         end;
      end loop;

      if Pipe_Found then
         Log ("radeon-gpu: [stage 2] SELECTED firmware pipe " & Img (Active_Pipe) &
              " " & Img (Screen_Width) & "x" & Img (Screen_Height) &
              " pitch=" & Img (Screen_Pitch) &
              " frame_bytes=" & Img64 (Frame_Bytes) &
              " fb_mc_base=" & Hex (FB_MC_Base) &
              " gop_vram_off=" & Hex (GOP_MC - FB_MC_Base));
      else
         Log ("radeon-gpu: [stage 2] no active DCN 3.1.5 firmware pipe found; retaining UEFI GOP",
              CuBit.Log_Records.Warning);
      end if;
   end Init_Stage_2_Scan_DCN_Pipes;

   procedure Init_Stage_3_IH_And_MSI is
      Ring_Phys  : Unsigned_64;
      WPTR_Phys  : Unsigned_64;
      Dummy_Phys : Unsigned_64;
      Int_Cntl   : Unsigned_32;
      RB_Cntl    : Unsigned_32;
   begin
      if not Pipe_Found then
         return;
      end if;

      if Startup.Device.Present and then
        CuBit.Device_Interrupts.Block_Of (Startup.Device.Value).Valid
      then
         Device_IRQ := CuBit.Device_Interrupts.Open (Startup.Device.Value);
      end if;

      if Config.IH_DMA_Phys = 0 or else not CuBit.Device_Interrupts.Is_Open (Device_IRQ) then
         Log ("radeon-gpu: [stage 3] IH/MSI skipped (ih_dma=" & Hex (Config.IH_DMA_Phys) &
              " irq_open=" & Boolean'Image (CuBit.Device_Interrupts.Is_Open (Device_IRQ)) &
              "); using OTG/EARLIEST_INUSE poll latch",
              CuBit.Log_Records.Warning);
         return;
      end if;

      --  Zero IH ring + WPTR writeback + dummy page.
      MMIO.Zero_DMA (Boot.IH_DMA_Virtual, Boot.IH_DMA_Bytes);
      Ring_Phys  := Config.IH_DMA_Phys + Boot.IH_Ring_Offset;
      WPTR_Phys  := Config.IH_DMA_Phys + Boot.IH_WPTR_Offset;
      Dummy_Phys := Config.IH_DMA_Phys + Boot.IH_Dummy_Offset;

      --  Disable IH ring cleanly before reprogramming.
      RB_Cntl := MMIO.Read_Reg (OSS_Base_0, Regs.IH_Reg_RB_CNTL);
      MMIO.Write_Reg (OSS_Base_0, Regs.IH_Reg_RB_CNTL,
                      RB_Cntl and not (Regs.IH_RB_ENABLE_Bit or Regs.IH_ENABLE_INTR_Bit));

      --  OSSSYS 5.2.1 (Granite Ridge / Raphael): enable GPA sysmem addressing
      --  in mmIH_CHICKEN_Sienna_Cichlid (0x018D) so MC_SPACE=1 writes to sysmem.
      declare
         Chicken_Before : constant Unsigned_32 :=
           MMIO.Read_Reg (OSS_Base_0, Regs.IH_Reg_CHICKEN_Sienna_Cichlid);
         Chicken_After  : Unsigned_32;
      begin
         MMIO.Write_Reg (OSS_Base_0, Regs.IH_Reg_CHICKEN_Sienna_Cichlid,
                         Chicken_Before or Regs.IH_CHICKEN_MC_SPACE_GPA_Bit);
         Chicken_After := MMIO.Read_Reg (OSS_Base_0, Regs.IH_Reg_CHICKEN_Sienna_Cichlid);
         Log ("radeon-gpu: [stage 3] IH_CHICKEN(0x18D) " &
              Hex (Unsigned_64 (Chicken_Before), 8) & " -> " &
              Hex (Unsigned_64 (Chicken_After), 8));
      end;

      --  Program NBIO interrupt control (snoopable sysmem IH ring, dummy page).
      MMIO.Write_Reg (NBIO_Base_2, Regs.NBIO_Reg_INTERRUPT_CNTL2,
                      Unsigned_32 (Shift_Right (Dummy_Phys, 8) and 16#FFFF_FFFF#));
      Int_Cntl := MMIO.Read_Reg (NBIO_Base_2, Regs.NBIO_Reg_INTERRUPT_CNTL);
      Int_Cntl := Int_Cntl and not (Regs.NBIO_INT_CNTL_DUMMY_RD_OVERRIDE
                                    or Regs.NBIO_INT_CNTL_REQ_NONSNOOP_EN);
      MMIO.Write_Reg (NBIO_Base_2, Regs.NBIO_Reg_INTERRUPT_CNTL, Int_Cntl);

      --  Program IH ring 0 base (40-bit phys >> 8), WPTR writeback, zero ptrs.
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
                                              Enable_MSI_Rearm => False, Clear_Overflow => False));
      MMIO.Write_Reg (OSS_Base_0, Regs.IH_Reg_RB_CNTL,
                      Regs.Encode_IH_RB_CNTL (Enable_Ring => True, Enable_Intr => False,
                                              Enable_MSI_Rearm => False, Clear_Overflow => True));
      RB_Cntl := Regs.Encode_IH_RB_CNTL
        (Enable_Ring => True, Enable_Intr => True, Enable_MSI_Rearm => False, Clear_Overflow => False);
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

      --  Reset SW status and select DDC engine + transaction count.
      MMIO.Write_Reg (0, Ctrl_Reg,
                      DDC.Encode_I2C_Control (Engine, Plan.Tx_Count, Go => False,
                                              SW_Status_Reset => True));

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

   procedure Refresh_EDID_Catalog is
      Found_Engine : Boolean := False;
      Admitted_Cnt : Natural := 0;
      Best_Idx     : Natural := 0;
      Best_mHz     : Unsigned_32 := 0;
   begin
      EDID_Valid     := False;
      EDID_Ext_Count := 0;
      Mode_List.Count := 0;
      Live_Mode_Idx  := 0;
      Live_Clock_10kHz := 0;

      --  Prefer the DDC engine whose corresponding HPD pin reports Connected,
      --  then scan remaining DDC1..DDC5 engines as fallback.
      for Pass in 0 .. 1 loop
         exit when Found_Engine;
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

      if not Found_Engine then
         Log ("radeon-gpu: [stage 5] no EDID responded on DDC1..DDC5 (keeping firmware mode)");
         return;
      end if;

      declare
         Declared : constant Natural :=
           Natural'Min (Cat.Extensions_Declared (EDID_Base), Max_Ext_Blocks);
         Ext_Blk  : Cat.Block;
      begin
         for I in 1 .. Declared loop
            if Read_EDID_Block (Active_DDC, I, Ext_Blk) then
               EDID_Ext_Count := EDID_Ext_Count + 1;
               EDID_Exts (EDID_Ext_Count) := Ext_Blk;
            else
               exit;
            end if;
         end loop;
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

      --  Find the live firmware mode match first so we know Live_Clock_10kHz.
      for I in 1 .. Mode_List.Count loop
         declare
            T : EDID.Timing renames Mode_List.Items (I).Timing;
         begin
            if Pipe_Found and then Natural (T.Width) = Screen_Width
              and then Natural (T.Height) = Screen_Height
            then
               Live_Mode_Idx    := I;
               Live_Clock_10kHz := Natural (T.Clock);
               exit;
            end if;
         end;
      end loop;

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

      Log ("radeon-gpu: [stage 5] EDID on DDC" & Img (Active_DDC + 1) &
           " monitor=" & Monitor_ID.Vendor & ":" & Hex (Unsigned_64 (Monitor_ID.Product), 4) &
           " (" & Monitor_ID.Name.Text (1 .. Monitor_ID.Name.Length) & ")" &
           " exts=" & Img (EDID_Ext_Count) & "/" & Img (Cat.Extensions_Declared (EDID_Base)) &
           " hdmi=" & Boolean'Image (Monitor_HDMI.HDMI) &
           " max_frl=" & Img (Monitor_HDMI.Max_FRL_Rate) &
           " dsc=" & Boolean'Image (Monitor_HDMI.DSC_1p2) &
           " modes=" & Img (Mode_List.Count) &
           " admitted=" & Img (Admitted_Cnt));

      if Best_Idx > 0 then
         declare
            BT : EDID.Timing renames Mode_List.Items (Best_Idx).Timing;
            BP : MS.Mode_Plan renames Mode_Plans (Best_Idx);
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
                 " odm=" & Img (BP.ODM_Segments));
         end;
      end if;
   end Refresh_EDID_Catalog;

   procedure Arm_HPD_Interrupts is
   begin
      for Pin in DDC.HPD_Index loop
         declare
            Stat : constant Unsigned_32 :=
              MMIO.Read_Reg (0, DDC.HPD_Int_Status_Reg (DMU_Base_2, Pin));
            Conn : constant Boolean := DDC.HPD_Connected (Stat);
         begin
            HPD_States (Pin).Connected := Conn;
            MMIO.Write_Reg (0, DDC.HPD_Control_Reg (DMU_Base_2, Pin), DDC.HPD_Control_Default);
            MMIO.Write_Reg (0, DDC.HPD_Int_Control_Reg (DMU_Base_2, Pin),
                            DDC.Encode_HPD_Int_Control
                              (Currently_Connected => Conn,
                               Enable_IRQ          => IH_Armed and then MSI_Enabled,
                               Ack                 => True));
            if Conn then
               Log ("radeon-gpu: [stage 5] HPD" & Img (Pin) & " connected (sense=1)");
            end if;
         end;
      end loop;
   end Arm_HPD_Interrupts;

   procedure Init_Stage_5_DDC_HPD_And_Modes is
   begin
      Log ("radeon-gpu: [stage 5] firmware endpoint=" &
           Boolean'Image (Startup.Firmware.Present) &
           " (DMCUB path: firmware/amdgpu/dcn_3_1_5_dmcub.bin)");
      Refresh_EDID_Catalog;
      Arm_HPD_Interrupts;
   end Init_Stage_5_DDC_HPD_And_Modes;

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
      Snap.HUBP_Pitch := MMIO.Read_Reg (DMU_Base_2, Regs.HUBP_Reg (Active_Pipe, Regs.HUBPREQ0_SURFACE_PITCH));
      Snap.HUBP_Start := MMIO.Read_Reg (DMU_Base_2, Regs.HUBP_Reg (Active_Pipe, MS.Reg_HUBP0_PRI_VIEWPORT_START));
      Snap.HUBP_Dim   := MMIO.Read_Reg (DMU_Base_2, Regs.HUBP_Reg (Active_Pipe, MS.Reg_HUBP0_PRI_VIEWPORT_DIM));
      return Snap;
   end Capture_Pipe_Snapshot;

   procedure Write_OTG_And_HUBP
     (Pipe       : Regs.Pipe_Index;
      OTG        : MS.OTG_Timing_Regs;
      HUBP_Pitch : Unsigned_32;
      HUBP_Start : Unsigned_32;
      HUBP_Dim   : Unsigned_32)
   is
      Lock_Reg : constant Unsigned_32 := Regs.OTG_Reg (Pipe, MS.Reg_OTG0_MASTER_UPDATE_LOCK);
   begin
      MMIO.Write_Reg (DMU_Base_2, Lock_Reg, MS.OTG_LOCK_BIT);
      MMIO.Write_Reg (DMU_Base_2, Regs.OTG_Reg (Pipe, Regs.OTG0_H_TOTAL), OTG.H_Total);
      MMIO.Write_Reg (DMU_Base_2, Regs.OTG_Reg (Pipe, Regs.OTG0_H_BLANK_START_END), OTG.H_Blank);
      MMIO.Write_Reg (DMU_Base_2, Regs.OTG_Reg (Pipe, MS.Reg_OTG0_H_SYNC_A), OTG.H_Sync);
      MMIO.Write_Reg (DMU_Base_2, Regs.OTG_Reg (Pipe, MS.Reg_OTG0_H_SYNC_A_CNTL), OTG.H_Sync_Cntl);
      MMIO.Write_Reg (DMU_Base_2, Regs.OTG_Reg (Pipe, Regs.OTG0_V_TOTAL), OTG.V_Total);
      MMIO.Write_Reg (DMU_Base_2, Regs.OTG_Reg (Pipe, MS.Reg_OTG0_V_TOTAL_MIN), OTG.V_Total_Min);
      MMIO.Write_Reg (DMU_Base_2, Regs.OTG_Reg (Pipe, MS.Reg_OTG0_V_TOTAL_MAX), OTG.V_Total_Max);
      MMIO.Write_Reg (DMU_Base_2, Regs.OTG_Reg (Pipe, Regs.OTG0_V_BLANK_START_END), OTG.V_Blank);
      MMIO.Write_Reg (DMU_Base_2, Regs.OTG_Reg (Pipe, MS.Reg_OTG0_V_SYNC_A), OTG.V_Sync);
      MMIO.Write_Reg (DMU_Base_2, Regs.OTG_Reg (Pipe, MS.Reg_OTG0_V_SYNC_A_CNTL), OTG.V_Sync_Cntl);
      MMIO.Write_Reg (DMU_Base_2, Regs.HUBP_Reg (Pipe, Regs.HUBPREQ0_SURFACE_PITCH), HUBP_Pitch);
      MMIO.Write_Reg (DMU_Base_2, Regs.HUBP_Reg (Pipe, MS.Reg_HUBP0_PRI_VIEWPORT_START), HUBP_Start);
      MMIO.Write_Reg (DMU_Base_2, Regs.HUBP_Reg (Pipe, MS.Reg_HUBP0_PRI_VIEWPORT_DIM), HUBP_Dim);
      MMIO.Write_Reg (DMU_Base_2, Lock_Reg, 0);
   end Write_OTG_And_HUBP;

   procedure Try_Set_Mode
     (Req    : OM.Mode_Request;
      Status : out DP.Status_Code)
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

      if Match_Idx = Live_Mode_Idx then
         Status := DP.Success;
         return;
      end if;

      declare
         Plan : MS.Mode_Plan renames Mode_Plans (Match_Idx);
         T    : EDID.Timing  renames Mode_List.Items (Match_Idx).Timing;
         Snap : constant MS.Pipe_Snapshot := Capture_Pipe_Snapshot;
      begin
         if Plan.Requires_PHY_Link then
            Log ("radeon-gpu: Set_Mode " & Img (Natural (T.Width)) & "x" &
                 Img (Natural (T.Height)) & "@" & Img64 (Unsigned_64 (Plan.Refresh_mHz / 1_000)) &
                 "Hz planned via " &
                 (if Plan.Transport = MS.HDMI_FRL
                  then "FRL" & Img (Plan.FRL_Rate)
                  else "TMDS") &
                 (if Plan.Use_DSC then "+DSC" & Img (Plan.DSC_BPP) & "bpp" else "") &
                 " (awaiting Phase 3 DMCUB/PHY PLL retrain; keeping live mode)");
            Status := DP.Unsupported;
            return;
         end if;

         --  Same-link timing update with snapshot & automatic latch rollback.
         if not Snap.Valid then
            Status := DP.Bad_State;
            return;
         end if;
         MS.Begin_Modeset
           (Modeset_State, Snap,
            MMIO.Read_Reg (DMU_Base_2, Regs.OTG_Reg (Active_Pipe, Regs.OTG0_STATUS_FRAME_COUNT)));
         Write_OTG_And_HUBP
           (Active_Pipe, Plan.OTG, Plan.HUBP.Pitch_Reg,
            Plan.HUBP.Viewport_Start, Plan.HUBP.Viewport_Dim);
         MS.Enter_Verify (Modeset_State);

         declare
            Deadline   : constant Unsigned_64 := Now_Ms + 100;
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
               Write_OTG_And_HUBP
                 (Snap.Pipe, Snap.OTG, Snap.HUBP_Pitch, Snap.HUBP_Start, Snap.HUBP_Dim);
               MS.Mark_Rolled_Back (Modeset_State);
               Log ("radeon-gpu: Set_Mode failed to latch; rolled back to " &
                    Img (Snap.Width) & "x" & Img (Snap.Height),
                    CuBit.Log_Records.Warning);
               Status := DP.Bad_State;
            else
               Live_Mode_Idx := Match_Idx;
               Screen_Width  := Natural (T.Width);
               Screen_Height := Natural (T.Height);
               Screen_Pitch  := Plan.HUBP.Pitch_Bytes;
               Frame_Bytes   := Plan.HUBP.Frame_Bytes;
               Frame_Pages   := (Frame_Bytes + Page_Bytes - 1) / Page_Bytes;
               Log ("radeon-gpu: Set_Mode committed " & Img (Screen_Width) & "x" &
                    Img (Screen_Height) & "@" & Img64 (Unsigned_64 (Plan.Refresh_mHz / 1_000)) & "Hz");
               Status := DP.Success;
            end if;
         end;
      end;
   end Try_Set_Mode;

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
           (Enable_Ring => True, Enable_Intr => True, Enable_MSI_Rearm => True, Clear_Overflow => False);
         MMIO.Write_Reg (OSS_Base_0, Regs.IH_Reg_RB_CNTL, RB_Cntl);
         --  Write RPTR once to arm MSI delivery cleanly.
         MMIO.Write_Reg (OSS_Base_0, Regs.IH_Reg_RB_RPTR, IH_RPTR_Bytes);
         Arm_HPD_Interrupts;
         Log ("radeon-gpu: [stage 3] PCI MSI enabled via devmgr; IH 5.2.1 RPTR_REARM armed rb_cntl=" &
              Hex (Unsigned_64 (RB_Cntl), 8));
      elsif MSI_Attempts = 40 then
         Log ("radeon-gpu: [stage 3] devmgr MSI enable timed out; staying on IH/EARLIEST_INUSE poll",
              CuBit.Log_Records.Warning);
      end if;
   end Service_MSI_Bringup;

   procedure Service_Hotplug is
   begin
      if not HPD_Reprobe_Due then
         return;
      end if;
      HPD_Reprobe_Due := False;
      Refresh_EDID_Catalog;
      if Output_Rev < OD.Catalog_Revision'Last then
         Output_Rev := Output_Rev + 1;
      end if;
      Notify_Watchers;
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

      --  Acknowledge CuBit MSI notification if pending.
      if CuBit.Device_Interrupts.Is_Open (Device_IRQ) then
         declare
            Bits : constant Unsigned_64 := CuBit.Device_Interrupts.Poll (Device_IRQ);
         begin
            if Bits /= 0 then
               MSI_Notifs := MSI_Notifs + 1;
            end if;
         end;
      end if;

      MMIO.Read_Fence;
      WPTR_Bytes := MMIO.Read_DMA_U32 (Boot.IH_DMA_Virtual + Boot.IH_WPTR_Offset) and Ring_Mask;
      if WPTR_Bytes = IH_RPTR_Bytes then
         --  Also check MMIO WPTR in case writeback lags or is inhibited.
         WPTR_Bytes := MMIO.Read_Reg (OSS_Base_0, Regs.IH_Reg_RB_WPTR) and Ring_Mask;
      end if;
      while IH_RPTR_Bytes /= WPTR_Bytes and then Processed < 128 loop
         declare
            Base : constant Unsigned_64 :=
              Boot.IH_DMA_Virtual + Boot.IH_Ring_Offset + Unsigned_64 (IH_RPTR_Bytes);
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
         else
            declare
               HPD : constant DDC.HPD_IRQ_Match := DDC.Decode_HPD_IRQ (Entry_IV);
            begin
               if HPD.Matched and then not HPD.Is_RX then
                  declare
                     Stat : constant Unsigned_32 :=
                       MMIO.Read_Reg (0, DDC.HPD_Int_Status_Reg (DMU_Base_2, HPD.Pin));
                     Conn : constant Boolean := DDC.HPD_Connected (Stat);
                     Filt : DDC.HPD_Filter_Result;
                  begin
                     HPD_IRQs := HPD_IRQs + 1;
                     DDC.Note_HPD_Event (HPD_States (HPD.Pin), Conn, Now_Ms, Filt);
                     MMIO.Write_Reg
                       (0, DDC.HPD_Int_Control_Reg (DMU_Base_2, HPD.Pin),
                        DDC.Encode_HPD_Int_Control
                          (Currently_Connected => Conn,
                           Enable_IRQ          => not HPD_States (HPD.Pin).Masked,
                           Ack                 => True));
                     if Filt.Storm_Mask then
                        Log ("radeon-gpu: HPD" & Img (HPD.Pin) & " storm detected; masking IRQ",
                             CuBit.Log_Records.Warning);
                     elsif Filt.Changed then
                        Log ("radeon-gpu: HPD" & Img (HPD.Pin) & " edge connected=" &
                             Boolean'Image (Conn));
                        HPD_Reprobe_Due := True;
                     end if;
                  end;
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

      Target_MC := FQ.Slot_MC_Address (FB_MC_Base, Flip_State.Armed_Slot);
      Inuse_MC  := Read_Earliest_MC (Active_Pipe);

      if Saw_IRQ or else Inuse_MC = Target_MC then
         FQ.Complete (Flip_State, From_IRQ => Saw_IRQ, Latched => Latched_Id);
         declare
            Delta_Us : Unsigned_64;
            Timing   : PT.Timing;
         begin
            if Last_Latch_Us /= 0 and then Now > Last_Latch_Us then
               Delta_Us := Now - Last_Latch_Us;
               if Delta_Us in 2_000 .. 50_000 then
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
      if Flip_State.Total_Flips > 0 or else Cursor_Moves > 0 then
         declare
            Wptr_MMIO : constant Unsigned_32 :=
              (if IH_Armed then MMIO.Read_Reg (OSS_Base_0, Regs.IH_Reg_RB_WPTR) else 0);
            Wptr_WB   : constant Unsigned_32 :=
              (if IH_Armed then MMIO.Read_DMA_U32 (Boot.IH_DMA_Virtual + Boot.IH_WPTR_Offset) else 0);
            Flip_Int  : constant Unsigned_32 :=
              (if Pipe_Found
               then MMIO.Read_Reg (DMU_Base_2, Regs.HUBP_Reg (Active_Pipe, Regs.HUBPREQ0_SURFACE_FLIP_INT))
               else 0);
         begin
            Log ("radeon-gpu: stats flips=" & Img64 (Flip_State.Total_Flips) &
                 " irq=" & Img64 (Flip_State.IRQ_Completions) &
                 " poll=" & Img64 (Flip_State.Poll_Completions) &
                 " msi=" & Img64 (MSI_Notifs) &
                 " copy_us=" & Img64 (Last_Copy_Us) & "/" & Img64 (Max_Copy_Us) &
                 " cursor=" & Img64 (Cursor_Moves) &
                 " ih_ivs=" & Img64 (IH_Total_IVs) &
                 " wptr=" & Hex (Unsigned_64 (Wptr_MMIO), 4) & "/" & Hex (Unsigned_64 (Wptr_WB), 4) &
                 " fint=" & Hex (Unsigned_64 (Flip_Int), 6));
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
      end if;
      return C;
   end Current_Catalog;

   procedure Handle_Request (Sender : Process_ID; Request : Message) is
      Label   : constant Unsigned_32 := Request.tag.label;
      Msg     : Message := NULL_MESSAGE;
      Ignored : Boolean;
      pragma Unreferenced (Ignored);
   begin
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
            Wire   : constant DP.Wire_Message :=
              DSP.Without_Output (CuBit.Desktop_Messages.To_Wire (Request));
            Wanted : constant OM.Index_Decoding := OM.Decode_List_Request (OD.GPU_Backend, Wire);
            Resp   : DP.Wire_Message;
         begin
            if Wanted.Valid and then EDID_Valid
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
                         Pixel_kHz          => P.PixClk_kHz,
                         Verdict            => To_OM_Admission (P.Verdict),
                         Preferred          => Mode_List.Items (Idx).Preferred,
                         Current            => Idx = Live_Mode_Idx)));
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
            Wire : constant DP.Wire_Message :=
              DSP.Without_Output (CuBit.Desktop_Messages.To_Wire (Request));
            Resp : DP.Wire_Message;
         begin
            if EDID_Valid and then Wire = OM.Identify_Request (OD.GPU_Backend) then
               Resp := OM.Encode_Identity (OD.GPU_Backend, To_OM_Identity (Monitor_ID));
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
               Try_Set_Mode (Wanted.Value, Status);
            end if;
            Resp := OM.Encode_Result
              (OD.GPU_Backend, (Status, (OD.Extent (Screen_Width), OD.Extent (Screen_Height))));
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
               MMIO.Fill_32 (Boot.VRAM_Virtual + FQ.Slot_VRAM_Offset (I), Frame_Bytes, Color);
               Slot_Dirty (I) := False;
            end loop;
         end;
         Reply_Status (Sender, OP_GPU_Clear, GPU_Status_OK);
         return;
      elsif Label = OP_GPU_Present_Buffer then
         if not Flip_State.Ready or else Request.tag.length /= 4
           or else Request.words (0) > Unsigned_64 (FQ.Buffer_Index'Last)
           or else Request.words (3) /= 0
         then
            Reply_Status (Sender, OP_GPU_Present_Buffer, GPU_Error_Unsupported);
            return;
         end if;
         declare
            Idx        : constant FQ.Buffer_Index := FQ.Buffer_Index (Request.words (0));
            XY         : constant Unsigned_64 := Request.words (1);
            WH         : constant Unsigned_64 := Request.words (2);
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

            --  Copy dirty 2D rect (union of this frame's damage and any area
            --  changed on other slots since Idx was last copied) from cacheable
            --  WB RAM buffer into WC VRAM slot using ERMS rep movsq + sfence.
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
            begin
               if Slot_Dirty (Idx) then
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
               MMIO.Copy_Rect_To_WC
                 (Src_Base    => Scanout_VA (Idx),
                  Dst_Base    => Boot.VRAM_Virtual + FQ.Slot_VRAM_Offset (Idx),
                  Pitch_Bytes => Screen_Pitch,
                  Start_X     => Copy_X0,
                  Start_Y     => Copy_Y0,
                  Width_Px    => Copy_X1 - Copy_X0 + 1,
                  Row_Count   => Copy_Y1 - Copy_Y0 + 1);
               T1 := Now_Us;
            end;
            if T1 >= T0 then
               Last_Copy_Us := T1 - T0;
               if Last_Copy_Us > Max_Copy_Us then
                  Max_Copy_Us := Last_Copy_Us;
               end if;
            end if;

            FQ.Submit (Flip_State, Idx, T1, Outcome, Superseded);
            if Outcome /= FQ.Armed then
               Reply_Status (Sender, OP_GPU_Present_Buffer, GPU_Error_Bad_State);
               return;
            end if;

            --  Mailbox: immediately retire any prior unlatched flip.
            if Superseded and then Present_Reply_Owed then
               Answer_Present (GPU_Status_Superseded);
            end if;

            --  Program atomic DCN 3.1.5 HUBP primary flip.
            Arm_HUBP_Flip (Active_Pipe, FQ.Slot_MC_Address (FB_MC_Base, Idx));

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

   ---------------------------------------------------------------------------
   --  Main driver lifecycle
   ---------------------------------------------------------------------------
   Incoming : Message;
   Sender_W : Unsigned_64;
begin
   HIPC.Accept_Handles (4);
   --  ABI-002: queue boot logs until devmgr introduces logstore via late
   --  introduction, then flush every Stage 0..5 line into logstore.
   CuBit.Console_Route.Route_Named ("logstore");

   Log ("radeon-gpu: starting (pure-Ada/SPARK DCN 3.1.5 + IH 5.2.1 bring-up)");

   --  Wait up to 5 seconds for devmgr's one-way bootstrap Configure message.
   loop
      Sender_W := HIPC.Receive_Request (Incoming, Deadline_After (5_000));
      if not Endpoint_ABI.Received (Sender_W) then
         Log ("radeon-gpu: timed out waiting for devmgr bootstrap Configure",
              CuBit.Log_Records.Warning);
         exit;
      elsif Incoming.authorityTag = Boot.Broker_Tag
        and then Incoming.tag.label = Boot.Configure_Label
      then
         Config := Boot.Decode_Config
           ([Incoming.words (0), Incoming.words (1), Incoming.words (2), Incoming.words (3)]);
         exit;
      end if;
   end loop;

   if Config.Valid then
      Init_Stage_0_Mappings;
      if MMIO_Mapped then
         Init_Stage_1_IP_Discovery;
         Init_Stage_2_Scan_DCN_Pipes;
         Init_Stage_3_IH_And_MSI;
         Init_Stage_4_Scanout_And_Cursor;
         Init_Stage_5_DDC_HPD_And_Modes;
      end if;
   else
      Log ("radeon-gpu: invalid bootstrap configuration; idle", CuBit.Log_Records.Warning);
   end if;

   --  Register as the system GPU driver (role 17) so display.svc discovers us.
   if Startup.Registration.Present then
      declare
         Reg_Res : constant Unsigned_64 := HDev.Register (DRIVER_GPU, Startup.Registration.Value);
      begin
         Log ("radeon-gpu: registered DRIVER_GPU status=" & Img64 (Reg_Res) &
              " ready=" & Boolean'Image (Flip_State.Ready) &
              " cursor=" & Boolean'Image (Cursor_Ready));
      end;
   else
      Log ("radeon-gpu: registration capability absent (another GPU owns DRIVER_GPU)");
   end if;

   --  Main event loop: short 1 ms wake cadence while a flip is in flight (so
   --  both IH MSI wakeups and poll fallback stay sub-millisecond), and 25 ms
   --  idle cadence otherwise.
   loop
      declare
         Wait_Ms : constant Unsigned_64 := (if Flip_State.Owed then 1 else 25);
      begin
         Sender_W := HIPC.Receive_Request (Incoming, Deadline_After (Wait_Ms));
      end;

      if Endpoint_ABI.Received (Sender_W) and then Sender_W /= 0 then
         Handle_Request (From_Word (Sender_W), Incoming);
      end if;

      Service_MSI_Bringup;
      Service_Flips;
      Service_Hotplug;
      Maybe_Log_Stats;
   end loop;
end Main;
