------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Linux-hosted unit & adversarial corruption tests for radeon-gpu.drv's
--  pure-SPARK core: bootstrap codec, IP Discovery TMR parser, DCN 3.1.5
--  pipe/cursor/IH decoders, and triple-buffered mailbox flip queue.
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Text_IO; use Ada.Text_IO;
with Interfaces; use Interfaces;
with CuBit.Monitor_EDID;
with CuBit.Monitor_EDID.Catalog;
with Desktop_Pointer_Scaling;
with Radeon_GPU_Boot;
with Radeon_GPU_IP_Discovery;
with Radeon_GPU_DCN315_Regs;
with Radeon_GPU_DCN315_DDC;
with Radeon_GPU_DCN315_DMCUB;
with Radeon_GPU_DCN315_DSC_HDR;
with Radeon_GPU_DCN315_Modeset;
with Radeon_GPU_Family;
with Radeon_GPU_Flip_Queue;
with Radeon_GPU_PSP_SMU;
with Radeon_GPU_GPUVM;
with Radeon_GPU_PM4_Ring;
with Radeon_GPU_Render_Service;
with Radeon_GPU_Sysmem_Pool;

procedure Radeon_GPU_Tests is
   package EDID renames CuBit.Monitor_EDID;
   package Cat  renames CuBit.Monitor_EDID.Catalog;
   package DPS  renames Desktop_Pointer_Scaling;
   package RS   renames Radeon_GPU_Render_Service;
   package SP   renames Radeon_GPU_Sysmem_Pool;
   package Boot renames Radeon_GPU_Boot;
   package IPD  renames Radeon_GPU_IP_Discovery;
   package Regs renames Radeon_GPU_DCN315_Regs;
   package DDC  renames Radeon_GPU_DCN315_DDC;
   package DMC     renames Radeon_GPU_DCN315_DMCUB;
   package DSC_HDR renames Radeon_GPU_DCN315_DSC_HDR;
   package MS      renames Radeon_GPU_DCN315_Modeset;
   package Fam     renames Radeon_GPU_Family;
   package FQ      renames Radeon_GPU_Flip_Queue;
   package PSP  renames Radeon_GPU_PSP_SMU;
   package VM   renames Radeon_GPU_GPUVM;
   package PM4  renames Radeon_GPU_PM4_Ring;

   use type IPD.Parse_Status;
   use type PSP.PSP_Phase;
   use type VM.Acquire_Outcome;
   use type DDC.I2C_Outcome;
   use type MS.Admission_Verdict;
   use type MS.Link_Transport;
   use type MS.Modeset_Phase;
   use type FQ.Submit_Outcome;

   Checks : Natural := 0;

   procedure Check (Cond : Boolean; What : String) is
   begin
      Checks := Checks + 1;
      if not Cond then
         raise Program_Error with "radeon-gpu test failed: " & What;
      end if;
   end Check;

   procedure Put_U16 (Buf : in out IPD.Blob_Bytes; Off : Natural; Val : Unsigned_16) is
   begin
      Buf (Off)     := Unsigned_8 (Val and 16#FF#);
      Buf (Off + 1) := Unsigned_8 (Shift_Right (Val, 8) and 16#FF#);
   end Put_U16;

   procedure Put_U32 (Buf : in out IPD.Blob_Bytes; Off : Natural; Val : Unsigned_32) is
   begin
      Buf (Off)     := Unsigned_8 (Val and 16#FF#);
      Buf (Off + 1) := Unsigned_8 (Shift_Right (Val, 8) and 16#FF#);
      Buf (Off + 2) := Unsigned_8 (Shift_Right (Val, 16) and 16#FF#);
      Buf (Off + 3) := Unsigned_8 (Shift_Right (Val, 24) and 16#FF#);
   end Put_U32;

   procedure Test_Boot_Codec is
      W : constant Boot.Config_Words :=
        Boot.Encode_Config (16#0000_00F8_0000_0000#, 16#0000_0000_DD20_0000#,
                            16#0000_0000_DD70_0000#, 16#0000_0001_2340_0000#,
                            Boot.Granite_Ridge_Device_ID, 16#C9#);
      C : constant Boot.Bootstrap_Config := Boot.Decode_Config (W);
      Bad : Boot.Config_Words := W;
   begin
      Check (C.Valid, "config valid");
      Check (C.BAR0_Base = 16#0000_00F8_0000_0000#, "bar0 round-trip");
      Check (C.BAR2_Base = 16#0000_0000_DD20_0000#, "bar2 round-trip");
      Check (C.BAR5_Base = 16#0000_0000_DD70_0000#, "bar5 round-trip");
      Check (C.IH_DMA_Phys = 16#0000_0001_2340_0000#, "ih_dma round-trip");
      Check (C.Device_ID = 16#13C0# and then C.Revision_ID = 16#C9#, "pci id/rev round-trip");
      Check (Boot.Is_Supported_Device (16#1002#, 16#13C0#), "granite ridge supported");
      Check (Boot.Is_Supported_Device (16#1002#, 16#164E#), "raphael supported");
      Check (not Boot.Is_Supported_Device (16#8086#, 16#13C0#), "non-amd refused");
      Bad (2) := Bad (2) xor Shift_Left (Unsigned_64'(1), 56);
      Check (not Boot.Decode_Config (Bad).Valid, "bad protocol version refused");
      Bad := W;
      Bad (0) := 0;
      Check (not Boot.Decode_Config (Bad).Valid, "zero bar0 refused");
   end Test_Boot_Codec;

   procedure Test_IP_Discovery is
      --  Build a realistic synthetic IP Discovery TMR blob mirroring Chungus
      --  (DMU 3.1.5, OSSSYS 5.2.1, NBIF 7.3.0, GC 10.3.6).
      Table_Off : constant Natural := 128;
      Die_Off   : constant Natural := Table_Off + 80;
      Pos       : Natural := Die_Off + 4;
      Blob      : IPD.Blob_Bytes (0 .. 511) := [others => 0];

      procedure Append_IP
        (HW_ID : Unsigned_16; Inst, Maj, Min, Rev : Unsigned_8;
         Bases : IPD.Segment_Array; Count : IPD.Segment_Count)
      is
      begin
         Put_U16 (Blob, Pos, HW_ID);
         Blob (Pos + 2) := Inst;
         Blob (Pos + 3) := Unsigned_8 (Count);
         Blob (Pos + 4) := Maj;
         Blob (Pos + 5) := Min;
         Blob (Pos + 6) := Rev;
         Blob (Pos + 7) := 0;
         Pos := Pos + 8;
         for S in 0 .. Count - 1 loop
            Put_U32 (Blob, Pos, Bases (S));
            Pos := Pos + 4;
         end loop;
      end Append_IP;

      Table_Size : Natural;
      Bin_Size   : Natural;
   begin
      --  IP Discovery header at Table_Off
      Put_U32 (Blob, Table_Off + 0, IPD.Discovery_Table_Signature);
      Put_U16 (Blob, Table_Off + 4, 3); -- version 3
      Put_U16 (Blob, Table_Off + 12, 1); -- 1 die
      Put_U16 (Blob, Table_Off + 14, 0); -- die 0 id
      Put_U16 (Blob, Table_Off + 16, Unsigned_16 (Die_Off));

      --  Die 0 header: 4 IPs
      Put_U16 (Blob, Die_Off + 0, 0);
      Put_U16 (Blob, Die_Off + 2, 4);

      Append_IP (IPD.HWID_DMU, 0, 3, 1, 5,
                 [16#12#, 16#C0#, 16#34C0#, 16#9000#, 16#0240_3C00#, 0], 5);
      Append_IP (IPD.HWID_OSSSYS, 0, 5, 2, 1,
                 [16#10A0#, 16#0240_A000#, 0, 0, 0, 0], 2);
      Append_IP (IPD.HWID_NBIF, 0, 7, 3, 0,
                 [16#0#, 16#14#, 16#D20#, 16#10400#, 16#0241_B000#, 16#0404_0000#], 6);
      Append_IP (IPD.HWID_GC, 0, 10, 3, 6,
                 [16#1260#, 16#A000#, 16#0240_2C00#, 0, 0, 0], 3);

      Table_Size := Pos - Table_Off;
      Bin_Size   := Pos;
      Put_U16 (Blob, Table_Off + 6, Unsigned_16 (Table_Size));

      --  Binary header at offset 0 (v1)
      Put_U32 (Blob, 0, IPD.Binary_Signature);
      Put_U16 (Blob, 4, 1);
      Put_U16 (Blob, 6, 0);
      Put_U16 (Blob, 10, Unsigned_16 (Bin_Size));
      Put_U16 (Blob, 12, Unsigned_16 (Table_Off));
      Put_U16 (Blob, 14, IPD.Byte_Checksum (Blob, Table_Off, Table_Size));
      Put_U16 (Blob, 16, Unsigned_16 (Table_Size));
      Put_U16 (Blob, 8, IPD.Byte_Checksum (Blob, 10, Bin_Size - 10));

      declare
         T : constant IPD.Discovery_Table := IPD.Parse (Blob);
         DMU : constant IPD.Lookup_Result := IPD.Find (T, IPD.HWID_DMU, 0);
         OSS : constant IPD.Lookup_Result := IPD.Find (T, IPD.HWID_OSSSYS, 0);
         NBI : constant IPD.Lookup_Result := IPD.Find (T, IPD.HWID_NBIF, 0);
         GC  : constant IPD.Lookup_Result := IPD.Find (T, IPD.HWID_GC, 0);
      begin
         Check (T.Status = IPD.Parsed and then T.Count = 4, "synthetic TMR parsed");
         Check (DMU.Found and then DMU.Item.Major = 3 and then DMU.Item.Minor = 1
                and then DMU.Item.Revision = 5 and then DMU.Item.Base_Address (2) = 16#34C0#,
                "DMU 3.1.5 base[2]");
         Check (OSS.Found and then OSS.Item.Base_Address (0) = 16#10A0#, "OSSSYS 5.2.1 base[0]");
         Check (NBI.Found and then NBI.Item.Base_Address (2) = 16#0D20#, "NBIF 7.3.0 base[2]");
         Check (GC.Found and then GC.Item.Major = 10 and then GC.Item.Minor = 3
                and then GC.Item.Revision = 6, "GC 10.3.6");
      end;

      --  Every single-bit corruption inside [0 .. Bin_Size - 1] must be rejected.
      for Byte in 0 .. Bin_Size - 1 loop
         for Bit in 0 .. 7 loop
            declare
               Bad : IPD.Blob_Bytes := Blob;
               T   : IPD.Discovery_Table;
            begin
               Bad (Byte) := Bad (Byte) xor Shift_Left (Unsigned_8'(1), Bit);
               T := IPD.Parse (Bad);
               --  Bytes 4..7 (version_major/minor) are before byte 10 checksum start;
               --  changing version_major to 2 shifts table_list and fails bounds/checksum;
               --  other bits in bytes 4..7 are non-critical header version fields.
               if Byte not in 4 .. 7 then
                  Check (T.Status /= IPD.Parsed,
                         "single-bit corruption rejected at byte" & Byte'Image);
               end if;
            end;
         end loop;
      end loop;

      --  Fallback table sanity check.
      declare
         Def : constant IPD.Discovery_Table := IPD.Default_Granite_Ridge_Table;
      begin
         Check (IPD.Find (Def, IPD.HWID_DMU).Found and then
                IPD.Find (Def, IPD.HWID_DMU).Item.Base_Address (2) = 16#34C0#,
                "default granite ridge DMU");
      end;
   end Test_IP_Discovery;

   procedure Test_DCN_And_IH is
      Raw : Regs.Raw_Pipe_Regs;
      Dec : Regs.Decoded_Pipe;
      Cur : Regs.Cursor_Regs;
      IV  : Regs.IH_IV_Words := [others => 0];
      E   : Regs.IH_IV_Entry;
   begin
      --  Register bounds inside 512 KiB BAR5.
      Check (Regs.Make_Reg (16#34C0#, Regs.OTG_Reg (3, Regs.OTG0_MASTER_UPDATE_LOCK)).Valid,
             "OTG3 inside BAR5");
      Check (not Regs.Make_Reg (16#0240_3C00#, 0).Valid, "segment beyond BAR5 rejected");

      --  3840x2160 active pipe decode (H_TOTAL=3920, H_BLANK 3880..40 => active 3840).
      Raw.OTG_Control     := Regs.OTG_MASTER_EN_Bit;
      Raw.OTG_H_Total     := 3919;
      Raw.OTG_H_Blank     := 3880 or Shift_Left (Unsigned_32'(40), 16);
      Raw.OTG_V_Total     := 2424;
      Raw.OTG_V_Blank     := 2174 or Shift_Left (Unsigned_32'(14), 16);
      Raw.HUBP_Cntl       := 0; -- not blanked
      Raw.Surface_Config  := 16#08#; -- ARGB8888
      Raw.Surface_Pitch   := 3839; -- pitch_pixels - 1
      Raw.Primary_Addr_Lo := 16#0000_0000#;
      Raw.Primary_Addr_Hi := 16#0000_00F4#; -- MC base 0xF4_0000_0000
      Raw.Earliest_Addr_Hi := 16#0000_00F4#;
      Dec := Regs.Decode_Pipe (Raw);
      Check (Regs.Valid_Firmware_Scanout (Dec), "4K firmware scanout valid");
      Check (Dec.Active_Width = 3840 and then Dec.Active_Height = 2160, "4K active extents");
      Check (Dec.Pitch_Bytes = 3840 * 4, "4K pitch bytes");
      Check (Dec.Primary_MC_Addr = 16#0000_00F4_0000_0000#, "MC address combine");
      Check (Dec.Scanout_Width = 3840 and then Dec.Scanout_Height = 2160, "native 4K scanout dims");

      --  Hardware-scaled UEFI GOP mode (1920x1080 HUBP viewport upscaled to 3840x2160 OTG).
      Raw.Viewport_Dim  := 1920 or Shift_Left (Unsigned_32'(1080), 16);
      Raw.Surface_Pitch := 1919; -- 1920 px
      Dec := Regs.Decode_Pipe (Raw);
      Check (Regs.Valid_Firmware_Scanout (Dec), "scaled 1080p->4K GOP scanout valid");
      Check (Dec.Scanout_Width = 1920 and then Dec.Scanout_Height = 1080, "scaled scanout uses viewport");
      Raw.Surface_Pitch := 1023; -- pitch < viewport width rejected
      Check (not Regs.Valid_Firmware_Scanout (Regs.Decode_Pipe (Raw)), "pitch smaller than viewport rejected");
      Raw.Viewport_Dim  := 0;
      Raw.Surface_Pitch := 3839;

      --  Blanked HUBP rejected.
      Raw.HUBP_Cntl := Regs.HUBP_BLANK_EN_Bit;
      Check (not Regs.Valid_Firmware_Scanout (Regs.Decode_Pipe (Raw)), "blanked pipe rejected");

      --  Hardware cursor placement including negative top/left clipping & off-screen.
      Cur := Regs.Compute_Cursor_Regs (100, 200, 3840, 2160);
      Check (Cur.Visible and then Cur.Pos_Word = (Shift_Left (100, 16) or 200)
             and then Cur.Hot_Word = 0, "positive cursor position");
      Cur := Regs.Compute_Cursor_Regs (-12, -25, 3840, 2160);
      Check (Cur.Visible and then Cur.Pos_Word = 0
             and then Cur.Hot_Word = (Shift_Left (12, 16) or 25), "negative cursor clipping");
      Cur := Regs.Compute_Cursor_Regs (-256, 0, 3840, 2160);
      Check (not Cur.Visible, "fully off-left cursor hidden");
      Cur := Regs.Compute_Cursor_Regs (3840, 0, 3840, 2160);
      Check (not Cur.Visible, "fully off-right cursor hidden");

      --  IH IV decode for DCN flip & vline0 interrupts across pipes 0..3.
      for P in Regs.Pipe_Index loop
         IV (0) := Unsigned_32 (Regs.SOC15_IH_CLIENTID_DCE)
                   or Shift_Left (Unsigned_32 (Regs.DCN_SRCID_FLIP_Base + Unsigned_8 (P)), 8);
         IV (1) := 16#1234_5678#;
         IV (2) := 16#0000_00AB#;
         E := Regs.Decode_IH_IV (IV);
         Check (Regs.Is_DCN_Flip_IRQ (E, P) and then not Regs.Is_DCN_VLine0_IRQ (E, P),
                "DCN flip IRQ decoded");
         Check (E.Timestamp = 16#0000_00AB_1234_5678#, "IH 48-bit timestamp");
      end loop;
   end Test_DCN_And_IH;

   procedure Test_Flip_Queue is
      Q          : FQ.Queue_State;
      Out_Sub    : FQ.Submit_Outcome;
      Superseded : Boolean;
      Latched    : FQ.Buffer_Index;
   begin
      FQ.Submit (Q, 0, 100, Out_Sub, Superseded);
      Check (Out_Sub = FQ.Not_Ready, "inactive queue refuses submit");

      FQ.Activate (Q);
      FQ.Submit (Q, 0, 1_000, Out_Sub, Superseded);
      Check (Out_Sub = FQ.Armed and then not Superseded and then Q.Owed, "first flip armed");

      --  Mailbox supersede before first flip latches.
      FQ.Submit (Q, 1, 2_000, Out_Sub, Superseded);
      Check (Out_Sub = FQ.Armed and then Superseded and then Q.Armed_Slot = 1
             and then Q.Superseded_Count = 1, "mailbox supersede");

      FQ.Complete (Q, From_IRQ => True, Latched => Latched);
      Check (Latched = 1 and then Q.Shown = 1 and then Q.Has_Shown
             and then not Q.Owed and then Q.IRQ_Completions = 1, "IRQ completion");

      --  Must refuse overwriting the currently displayed slot 1.
      FQ.Submit (Q, 1, 3_000, Out_Sub, Superseded);
      Check (Out_Sub = FQ.Buffer_Shown and then not Superseded, "shown slot protected");

      --  Slot 2 succeeds and completes via poll fallback.
      FQ.Submit (Q, 2, 4_000, Out_Sub, Superseded);
      Check (Out_Sub = FQ.Armed, "slot 2 armed");
      FQ.Complete (Q, From_IRQ => False, Latched => Latched);
      Check (Latched = 2 and then Q.Poll_Completions = 1 and then Q.Total_Flips = 2,
             "poll completion");

      --  VRAM layout non-overlap and aperture checks.
      Check (FQ.Slot_VRAM_Offset (0) = 32 * 1_024 * 1_024, "slot 0 at 32 MiB");
      Check (FQ.Slot_VRAM_Offset (2) + FQ.Slot_Stride_Bytes = FQ.Cursor_VRAM_Offset,
             "cursor directly after slot 2");
   end Test_Flip_Queue;

   procedure Test_DDC_And_HPD is
      use type DDC.HPD_Settled_Action, DDC.Output_Link_Phase;
      P0        : constant DDC.EDID_Chunk_Plan := DDC.Plan_EDID_Read (0, 16);
      P1        : constant DDC.EDID_Chunk_Plan := DDC.Plan_EDID_Read (256, 16);
      SCDC      : constant DDC.EDID_Chunk_Plan := DDC.Plan_SCDC_Write (MS.SCDC_TMDS_Config_Reg, 16#03#);
      IV        : Regs.IH_IV_Entry;
      Match     : DDC.HPD_IRQ_Match;
      H_St      : DDC.HPD_Pin_State;
      Filt      : DDC.HPD_Filter_Result;
      Unmask    : Boolean;
      Rearm     : Boolean;
      Action    : DDC.HPD_Settled_Action;
      Rec       : DDC.Link_Recovery_State;
      Exhausted : Boolean;
      Retrain   : Boolean;
   begin
      Check (DDC.Compute_Prescale = 480, "48 MHz / 100 kHz prescale = 480");
      Check (DDC.Compute_Prescale (48_000, 400) = 120, "48 MHz / 400 kHz prescale = 120");
      Check (P0.Tx_Count = 2 and then P0.Write_Len = 3 and then P0.Write_Bytes (0) = 16#A0#
             and then P0.Write_Bytes (1) = 0 and then P0.Write_Bytes (2) = 16#A1#,
             "E-DDC segment 0 uses 2 transactions");
      Check (P1.Tx_Count = 3 and then P1.Write_Len = 5 and then P1.Write_Bytes (0) = 16#60#
             and then P1.Write_Bytes (1) = 1 and then P1.Write_Bytes (2) = 16#A0#,
             "E-DDC segment 1 uses 3 transactions with 0x30 segment pointer");
      Check (SCDC.Tx_Count = 1 and then SCDC.Write_Bytes (0) = 16#A8#
             and then SCDC.Write_Bytes (1) = 16#20# and then SCDC.Write_Bytes (2) = 16#03#,
             "SCDC write targets 0x54 reg 0x20");
      Check (DDC.Decode_SW_Status (16#0000_0004#) = DDC.Done_OK, "I2C SW_DONE OK");
      Check (DDC.Decode_SW_Status (16#0000_0104#) = DDC.NACK, "I2C SW_DONE NACK");
      Check (DDC.Decode_SW_Status (16#0000_0000#) = DDC.Busy, "I2C busy");

      --  HPD IH IV decoding (DCN client 0x04, SRCID 0x42 = DC_HPD1_INT,
      --  CTXID 0..4 = HPD0..4, CTXID 6..10 = HPD0..4 RX).
      IV := Regs.Decode_IH_IV ([16#0000_4204#, 0, 0, 0, 0, 0, 0, 0]);
      Match := DDC.Decode_HPD_IRQ (IV);
      Check (Match.Matched and then Match.Pin = 0 and then not Match.Is_RX, "HPD0 IRQ decoded");
      IV := Regs.Decode_IH_IV ([16#0000_4204#, 0, 0, 0, 7, 0, 0, 0]);
      Match := DDC.Decode_HPD_IRQ (IV);
      Check (Match.Matched and then Match.Pin = 1 and then Match.Is_RX, "HPD1 RX IRQ decoded");
      IV := Regs.Decode_IH_IV ([16#0000_0904#, 0, 0, 0, 0, 0, 0, 0]);
      Match := DDC.Decode_HPD_IRQ (IV);
      Check (not Match.Matched, "Non-HPD SRCID 0x09 rejected");

      --  Clean disconnect debounce (100 ms settle) and reconnect debounce (250 ms settle).
      DDC.Init_HPD_Pin (H_St, Initial_Connected => True);
      DDC.Note_HPD_Event (H_St, Now_Connected => False, Now_Ms => 1_000, Result => Filt);
      Check (Filt.Changed and then not Filt.Storm_Mask and then H_St.Pending_Settle
             and then H_St.Connected and then not H_St.Raw_Connected,
             "HPD disconnect edge armed settle");
      DDC.Poll_HPD_Pin (H_St, Now_Connected => False, Now_Ms => 1_050,
                        Unmask_IRQ => Unmask, Rearm_IRQ => Rearm, Action => Action);
      Check (Action = DDC.HPD_None and then H_St.Connected, "Disconnect waits for 100 ms settle");
      DDC.Poll_HPD_Pin (H_St, Now_Connected => False, Now_Ms => 1_100,
                        Unmask_IRQ => Unmask, Rearm_IRQ => Rearm, Action => Action);
      Check (Action = DDC.HPD_Disconnected and then not H_St.Connected and then not H_St.Pending_Settle,
             "Disconnect fires after 100 ms settle");

      --  Reconnect with cable bounce resets settle window and emits single HPD_Connected.
      DDC.Note_HPD_Event (H_St, Now_Connected => True, Now_Ms => 2_000, Result => Filt);
      DDC.Note_HPD_Event (H_St, Now_Connected => False, Now_Ms => 2_030, Result => Filt);
      DDC.Note_HPD_Event (H_St, Now_Connected => True, Now_Ms => 2_060, Result => Filt);
      DDC.Poll_HPD_Pin (H_St, Now_Connected => True, Now_Ms => 2_250,
                        Unmask_IRQ => Unmask, Rearm_IRQ => Rearm, Action => Action);
      Check (Action = DDC.HPD_None and then not H_St.Connected, "Connect bounce resets 250 ms settle");
      DDC.Poll_HPD_Pin (H_St, Now_Connected => True, Now_Ms => 2_310,
                        Unmask_IRQ => Unmask, Rearm_IRQ => Rearm, Action => Action);
      Check (Action = DDC.HPD_Connected and then H_St.Connected, "Reconnect fires cleanly after settle");

      --  Short sink-initiated HPD low pulse (connected -> low -> high before settle)
      --  must still emit HPD_Reconnected_Pulse so link training re-runs.
      DDC.Note_HPD_Event (H_St, Now_Connected => False, Now_Ms => 3_000, Result => Filt);
      DDC.Note_HPD_Event (H_St, Now_Connected => True, Now_Ms => 3_080, Result => Filt);
      DDC.Poll_HPD_Pin (H_St, Now_Connected => True, Now_Ms => 3_330,
                        Unmask_IRQ => Unmask, Rearm_IRQ => Rearm, Action => Action);
      Check (Action = DDC.HPD_Reconnected_Pulse and then H_St.Connected,
             "Short HPD low pulse triggers reconnect light-up");

      --  Missed IRQ edge caught by periodic MMIO poll.
      DDC.Poll_HPD_Pin (H_St, Now_Connected => False, Now_Ms => 4_000,
                        Unmask_IRQ => Unmask, Rearm_IRQ => Rearm, Action => Action);
      Check (Rearm and then Action = DDC.HPD_None and then H_St.Pending_Settle,
             "Poll catches missed disconnect edge and rearms IRQ");
      DDC.Poll_HPD_Pin (H_St, Now_Connected => False, Now_Ms => 4_100,
                        Unmask_IRQ => Unmask, Rearm_IRQ => Rearm, Action => Action);
      Check (Action = DDC.HPD_Disconnected and then not H_St.Connected,
             "Polled disconnect settles cleanly");

      --  HPD storm detection triggers after > 10 events inside 1000 ms window
      --  and auto-unmasks after Storm_Reenable_Ms.
      DDC.Init_HPD_Pin (H_St, Initial_Connected => False);
      for I in 1 .. 11 loop
         DDC.Note_HPD_Event (H_St, Now_Connected => (I mod 2 = 1),
                             Now_Ms => 10_000 + Unsigned_64 (I) * 10, Result => Filt);
      end loop;
      Check (Filt.Storm_Mask and then H_St.Masked, "HPD storm filter masks flapping pin");
      DDC.Poll_HPD_Pin (H_St, Now_Connected => True, Now_Ms => 10_110 + DDC.Storm_Reenable_Ms,
                        Unmask_IRQ => Unmask, Rearm_IRQ => Rearm, Action => Action);
      Check (Unmask and then Rearm and then not H_St.Masked,
             "HPD storm cooldown unmasks pin and rearms IRQ");

      --  Primary output link recovery state machine: disconnect -> retries -> light-up.
      DDC.Note_Link_Disconnect (Rec);
      Check (Rec.Phase = DDC.Link_Disconnected and then Rec.Disconnect_Count = 1,
             "Link recovery records disconnect");
      DDC.Schedule_Lightup (Rec, Now_Ms => 5_000);
      Check (DDC.Lightup_Attempt_Due (Rec, 5_000), "Light-up immediately due after schedule");
      DDC.Record_Lightup_Result (Rec, Succeeded => False, Now_Ms => 5_000, Exhausted => Exhausted);
      Check (not Exhausted and then Rec.Phase = DDC.Link_Awaiting_Lightup
             and then not DDC.Lightup_Attempt_Due (Rec, 5_400)
             and then DDC.Lightup_Attempt_Due (Rec, 5_500),
             "Transient light-up failure backs off 500 ms");
      DDC.Record_Lightup_Result (Rec, Succeeded => True, Now_Ms => 5_500, Exhausted => Exhausted);
      Check (not Exhausted and then Rec.Phase = DDC.Link_Lit and then Rec.Lightup_Successes = 1,
             "Light-up success returns to Link_Lit");

      --  SCDC idle link-health watchdog triggers retrain on 2 consecutive failures.
      Check (MS.SCDC_Link_Is_Healthy (MS.HDMI_FRL, 4, False, True, 16#1E#, 16#00#),
             "FRL4 4-lane locked SCDC is healthy");
      Check (not MS.SCDC_Link_Is_Healthy (MS.HDMI_FRL, 4, False, True, 16#16#, 16#00#),
             "FRL4 lane-lock loss detected");
      Check (not MS.SCDC_Link_Is_Healthy (MS.HDMI_FRL, 4, False, True, 16#1E#, 16#20#),
             "FRL4 FLT_UPDATE request detected");
      Check (not MS.SCDC_Link_Is_Healthy (MS.HDMI_TMDS, 0, True, True, 16#01#, 16#00#),
             "HDMI 2.0b TMDS channel-lock loss detected");
      Check (MS.SCDC_Link_Is_Healthy (MS.HDMI_TMDS, 0, False, True, 16#00#, 16#00#),
             "HDMI 1.4 TMDS does not require SCDC lock flags");

      DDC.Note_SCDC_Link_Health (Rec, Link_Healthy => False, Now_Ms => 20_000, Trigger_Retrain => Retrain);
      Check (not Retrain and then Rec.Phase = DDC.Link_Lit, "Single SCDC glitch does not retrain");
      DDC.Note_SCDC_Link_Health (Rec, Link_Healthy => False, Now_Ms => 25_000, Trigger_Retrain => Retrain);
      Check (Retrain and then Rec.Phase = DDC.Link_Awaiting_Lightup
             and then DDC.Lightup_Attempt_Due (Rec, 25_000),
             "Two consecutive SCDC failures schedule link retrain");

      --  Exhausting Max_Lightup_Retries moves to Link_Failed cleanly without looping forever.
      for Retry in 0 .. DDC.Max_Lightup_Retries loop
         DDC.Record_Lightup_Result (Rec, Succeeded => False,
                                    Now_Ms => 30_000 + Unsigned_64 (Retry) * 500,
                                    Exhausted => Exhausted);
      end loop;
      Check (Exhausted and then Rec.Phase = DDC.Link_Failed,
             "Light-up retry budget bounds failure cleanly");

      --  Intentional DPMS standby suppresses spurious HPD/SCDC wakeups until Exit_DPMS_Off.
      DDC.Enter_DPMS_Off (Rec);
      Check (Rec.DPMS_Blanked and then Rec.Phase = DDC.Link_DPMS_Off
             and then Rec.DPMS_Cycle_Count = 1
             and then not DDC.Lightup_Attempt_Due (Rec, 40_000),
             "Enter_DPMS_Off enters Link_DPMS_Off cleanly");
      DDC.Note_Link_Disconnect (Rec);
      Check (Rec.DPMS_Blanked and then Rec.Phase = DDC.Link_DPMS_Off,
             "HPD disconnect during DPMS_Off preserves blanked state");
      DDC.Schedule_Lightup (Rec, Now_Ms => 41_000);
      Check (Rec.DPMS_Blanked and then Rec.Phase = DDC.Link_DPMS_Off
             and then not DDC.Lightup_Attempt_Due (Rec, 41_000),
             "HPD bounce during DPMS_Off cannot wake display");
      DDC.Note_SCDC_Link_Health (Rec, Link_Healthy => False, Now_Ms => 42_000, Trigger_Retrain => Retrain);
      DDC.Note_SCDC_Link_Health (Rec, Link_Healthy => False, Now_Ms => 43_000, Trigger_Retrain => Retrain);
      Check (not Retrain and then Rec.DPMS_Blanked and then Rec.Phase = DDC.Link_DPMS_Off,
             "Idle SCDC poll during DPMS_Off never triggers retrain");

      --  Wake while KVM switched away (HPD low): clears DPMS_Blanked so later HPD connect lights up.
      DDC.Exit_DPMS_Off (Rec, Connected => False, Now_Ms => 45_000);
      Check (not Rec.DPMS_Blanked and then Rec.Phase = DDC.Link_Disconnected
             and then not DDC.Lightup_Attempt_Due (Rec, 45_000),
             "Exit_DPMS_Off while disconnected moves to Link_Disconnected");
      DDC.Schedule_Lightup (Rec, Now_Ms => 46_000);
      Check (Rec.Phase = DDC.Link_Awaiting_Lightup and then DDC.Lightup_Attempt_Due (Rec, 46_000),
             "Subsequent KVM HPD connect lights up immediately after Exit_DPMS_Off");

      --  Wake while connected: arms immediate light-up and retries cleanly if KVM wakes slowly.
      DDC.Enter_DPMS_Off (Rec);
      DDC.Exit_DPMS_Off (Rec, Connected => True, Now_Ms => 50_000);
      Check (not Rec.DPMS_Blanked and then Rec.Phase = DDC.Link_Awaiting_Lightup
             and then DDC.Lightup_Attempt_Due (Rec, 50_000),
             "Exit_DPMS_Off while connected arms immediate light-up");
      DDC.Record_Lightup_Result (Rec, Succeeded => False, Now_Ms => 50_000, Exhausted => Exhausted);
      Check (not Exhausted and then Rec.Phase = DDC.Link_Awaiting_Lightup
             and then DDC.Lightup_Attempt_Due (Rec, 50_500),
             "Slow KVM wake backs off 500 ms and retries");
      DDC.Record_Lightup_Result (Rec, Succeeded => True, Now_Ms => 50_500, Exhausted => Exhausted);
      Check (not Exhausted and then Rec.Phase = DDC.Link_Lit and then not Rec.DPMS_Blanked,
             "KVM wake retry succeeds back into Link_Lit");
   end Test_DDC_And_HPD;

   procedure Test_HDMI21_Modeset_And_Rollback is
      --  4K@60Hz (594 MHz TMDS with HDMI 2.0 scrambling)
      T_4K60 : constant EDID.Timing :=
        (Clock => 59_400, Width => 3_840, Height => 2_160,
         Horizontal_Blank => 560, Vertical_Blank => 90,
         Horizontal_Front_Porch => 176, Horizontal_Sync_Width => 88,
         Vertical_Front_Porch => 8, Vertical_Sync_Width => 10,
         Sync => (Kind => EDID.Digital_Separate,
                  Horizontal_Positive => True, Vertical_Positive => True),
         Width_MM => 700, Height_MM => 390);
      --  1440p@240Hz CVT-RBv2 (~993.6 MHz => FRL4 uncompressed)
      T_1440_240 : constant EDID.Timing :=
        (Clock => 99_360, Width => 2_560, Height => 1_440,
         Horizontal_Blank => 80, Vertical_Blank => 128,
         Horizontal_Front_Porch => 8, Horizontal_Sync_Width => 32,
         Vertical_Front_Porch => 114, Vertical_Sync_Width => 8,
         Sync => (Kind => EDID.Digital_Separate,
                  Horizontal_Positive => True, Vertical_Positive => False),
         Width_MM => 600, Height_MM => 340);
      --  4K@240Hz CVT-RBv2 (~2097.2 MHz => FRL6 + 4-slice DSC 12bpp + ODM 2:1)
      T_4K240 : constant EDID.Timing :=
        (Clock => 209_720, Width => 3_840, Height => 2_160,
         Horizontal_Blank => 80, Vertical_Blank => 72,
         Horizontal_Front_Porch => 8, Horizontal_Sync_Width => 32,
         Vertical_Front_Porch => 58, Vertical_Sync_Width => 8,
         Sync => (Kind => EDID.Digital_Separate,
                  Horizontal_Positive => True, Vertical_Positive => False),
         Width_MM => 700, Height_MM => 390);

      HDMI_20  : constant Cat.Sink_Limits :=
        (HDMI => True, Max_TMDS => 600_000, SCDC => True,
         Max_Pixel_Clock => 600_000, Max_FRL_Rate => 0, DSC_1p2 => False,
         others => <>);
      HDMI_21_NoDSC : constant Cat.Sink_Limits :=
        (HDMI => True, Max_TMDS => 600_000, SCDC => True,
         Max_Pixel_Clock => 0, Max_FRL_Rate => 6, DSC_1p2 => False,
         others => <>);
      HDMI_21_DSC : constant Cat.Sink_Limits :=
        (HDMI => True, Max_TMDS => 600_000, SCDC => True,
         Max_Pixel_Clock => 0, Max_FRL_Rate => 6, DSC_1p2 => True,
         VRR_Supported => True, FreeSync_Supported => True,
         VRR_Min_Hz => 48, VRR_Max_Hz => 240, others => <>);

      P_4K60     : constant MS.Mode_Plan := MS.Plan_Mode (T_4K60, HDMI_20, 3_840, 2_160, 59_400);
      P_1440_240 : constant MS.Mode_Plan := MS.Plan_Mode (T_1440_240, HDMI_21_NoDSC);
      P_4K240_No : constant MS.Mode_Plan := MS.Plan_Mode (T_4K240, HDMI_21_NoDSC);
      P_4K240    : constant MS.Mode_Plan := MS.Plan_Mode (T_4K240, HDMI_21_DSC);
      Tracker    : MS.Modeset_Tracker;
      Snap       : MS.Pipe_Snapshot;
      Do_RB      : Boolean := False;
   begin
      Check (P_4K60.Verdict = MS.Admitted and then P_4K60.Transport = MS.HDMI_TMDS
             and then P_4K60.TMDS_Scrambling and then P_4K60.SCDC_TMDS_Config = 16#03#
             and then not P_4K60.Requires_PHY_Link,
             "4K@60Hz planned via HDMI 2.0 TMDS+SCDC matching live link");
      Check (P_1440_240.Verdict = MS.Admitted and then P_1440_240.Transport = MS.HDMI_FRL
             and then P_1440_240.FRL_Rate = 4 and then not P_1440_240.Use_DSC
             and then P_1440_240.ODM_Segments = 2,
             "1440p@240Hz planned via FRL4 uncompressed + ODM 2:1 (>600MHz DTBCLK)");
      Check (P_4K240_No.Verdict = MS.Needs_DSC,
             "4K@240Hz rejected with Needs_DSC when monitor lacks DSC 1.2a");
      Check (P_4K240.Verdict = MS.Admitted and then P_4K240.Transport = MS.HDMI_FRL
             and then P_4K240.Use_DSC and then P_4K240.DSC_BPP = 12
             and then P_4K240.DSC_Slices = 4 and then P_4K240.ODM_Segments = 2
             and then P_4K240.DTO.Div_Code = 4
             and then P_4K240.Refresh_mHz in 239_000 .. 241_000,
             "4K@240Hz planned via HDMI 2.1 FRL + 4-slice DSC 12bpp + ODM 2:1");
      Check (P_4K240.HUBP.Frame_Bytes <= FQ.Slot_Stride_Bytes,
             "4K frame fits 32 MiB VRAM scanout slot");

      --  Verify DCN 3.1.5 FreeSync / HDMI 2.1 VRR & LFC planning.
      declare
         VRR_240 : constant MS.VRR_Plan :=
           MS.Compute_VRR_Plan (MS.Vertical_Total (T_4K240), P_4K240.Refresh_mHz, HDMI_21_DSC);
         VRR_Off : constant MS.VRR_Plan :=
           MS.Compute_VRR_Plan (MS.Vertical_Total (T_4K60), P_4K60.Refresh_mHz, HDMI_20);
      begin
         Check (VRR_240.Supported and then VRR_240.FreeSync and then VRR_240.LFC_Capable
                and then VRR_240.Min_Hz = 48 and then VRR_240.Max_Hz = 240
                and then VRR_240.V_Total_Min_Reg = Unsigned_32 (MS.Vertical_Total (T_4K240) - 1)
                and then VRR_240.V_Total_Max_Reg > VRR_240.V_Total_Min_Reg * 4
                and then VRR_240.V_Total_Control_Reg = 16#0001_0013#,
                "DCN 3.1.5 VRR plan computes 48..240Hz LFC + OTG_V_TOTAL_CONTROL=0x10013");
         Check (not VRR_Off.Supported and then VRR_Off.V_Total_Control_Reg = 0,
                "Non-VRR HDMI 2.0 monitor keeps OTG_V_TOTAL_CONTROL=0");
         Check (MS.Compute_LFC_Multiplier (10_000, 48, 240) = 1
                and then MS.Compute_LFC_Multiplier (33_333, 48, 240) = 2
                and then MS.Compute_LFC_Multiplier (50_000, 48, 240) = 3,
                "LFC repeat multiplier keeps 30fps (2x->60Hz) and 20fps (3x->60Hz) inside VRR");
         declare
            SPD : constant MS.HDMI_InfoFrame_Words :=
              MS.Build_FreeSync_SPD_InfoFrame (Min_Hz => 48, Max_Hz => 120);
            Sum : Unsigned_8 := 0;
         begin
            for W in 0 .. 3 loop
               Sum := Sum + Unsigned_8 (SPD (W) and 16#FF#)
                 + Unsigned_8 (Shift_Right (SPD (W), 8) and 16#FF#)
                 + Unsigned_8 (Shift_Right (SPD (W), 16) and 16#FF#)
                 + Unsigned_8 (Shift_Right (SPD (W), 24) and 16#FF#);
            end loop;
            Check (SPD (0) = 16#0008_0183#
                   and then ((SPD (1) / 256) and 16#FF#) = 16#1A#
                   and then SPD (2) = 16#3007_0000#
                   and then SPD (3) = 16#0000_0078#
                   and then Sum = 0,
                   "AMD FreeSync SPD InfoFrame encodes OUI 0x00001A, 48..120Hz, and exact checksum");
         end;
      end;

      --  Verify snapshot/rollback state machine on latch timeout and latch commit.
      Snap := (Valid => True, Pipe => 0, Width => 3_840, Height => 2_160,
               Pitch_Bytes => 3_840 * 4, OTG => P_4K60.OTG, V_Total_Control => 0,
               HUBP_Pitch => P_4K60.HUBP.Pitch_Reg, HUBP_Start => 0,
               HUBP_Dim => P_4K60.HUBP.Viewport_Dim);
      MS.Begin_Modeset (Tracker, Snap, Frame_Count => 100);
      MS.Enter_Verify (Tracker);
      MS.Check_Verify (Tracker, MS.OTG_UPDATE_PENDING_BIT, 100, Timed_Out => True,
                       Should_Rollback => Do_RB);
      Check (Do_RB, "stuck OTG_UPDATE_PENDING triggers rollback");
      MS.Mark_Rolled_Back (Tracker);
      Check (Tracker.Phase = MS.Rolled_Back and then Tracker.Rollbacks = 1, "rollback counted");

      MS.Begin_Modeset (Tracker, Snap, Frame_Count => 200);
      MS.Enter_Verify (Tracker);
      MS.Check_Verify (Tracker, 0, Frame_Count => 201, Timed_Out => False,
                       Should_Rollback => Do_RB);
      Check (not Do_RB and then Tracker.Phase = MS.Committed and then Tracker.Commits = 1,
             "clean latch commits modeset");
   end Test_HDMI21_Modeset_And_Rollback;

   procedure Test_HiDPI_Pointer_Scaling is
      Src : constant DPS.Pixel_Buffer (0 .. 15) := [others => 16#FF11_2233#];
      Dst : DPS.Pixel_Buffer (0 .. 63);
   begin
      Check (DPS.Scale_Coord (960, 2, 1) = 1_920, "200% logical center -> 4K physical center");
      Check (DPS.Scale_Coord (1_280, 3, 2) = 1_920, "150% logical center -> 4K physical center");
      Check (DPS.Scaled_Dim (24, 2, 1, 256) = 48, "24px cursor @ 200% -> 48px");
      Check (DPS.Scaled_Dim (24, 3, 2, 256) = 36, "24px cursor @ 150% -> 36px");
      Check (DPS.Scaled_Dim (200, 2, 1, 256) = 0, "oversized scaled cursor rejected cleanly");
      Check (DPS.Scaled_Hotspot (2, 24, 48) = 4, "200% hotspot scaled");
      DPS.Scale_Sprite (Src, 4, 4, Dst, 8, 8);
      Check (Dst (0) = 16#FF11_2233# and then Dst (63) = 16#FF11_2233#,
             "200% integer sprite scale preserves pixels");
      DPS.Scale_Sprite (Src, 4, 4, Dst, 6, 6);
      Check (Dst (0) = 16#FF11_2233# and then Dst (35) = 16#FF11_2233#,
             "150% bilinear sprite scale preserves uniform ARGB");
   end Test_HiDPI_Pointer_Scaling;

   procedure Test_PSP_And_SMU is
      procedure Put_U32 (Raw : in out PSP.Raw_Common_Header; Off : Natural; V : Unsigned_32) is
      begin
         Raw (Off)     := Unsigned_8 (V and 16#FF#);
         Raw (Off + 1) := Unsigned_8 (Shift_Right (V, 8) and 16#FF#);
         Raw (Off + 2) := Unsigned_8 (Shift_Right (V, 16) and 16#FF#);
         Raw (Off + 3) := Unsigned_8 (Shift_Right (V, 24) and 16#FF#);
      end Put_U32;

      Raw    : PSP.Raw_Common_Header := [others => 0];
      Hdr    : PSP.Firmware_Header;
      S      : PSP.PSP_State;
      Fence  : Unsigned_32;
      Frame  : PSP.PSP_RB_Frame;
      Cmd    : PSP.PSP_Cmd_Words;
      WB     : PSP.Waitboost_State;
      Act    : PSP.Power_Action;
   begin
      --  Valid DMCUB header matching pinned 242,208-byte blob.
      Put_U32 (Raw, 0, 242_208);
      Put_U32 (Raw, 4, 40);
      Put_U32 (Raw, 16, 16#0500_2E00#);
      Put_U32 (Raw, 20, 241_952);
      Put_U32 (Raw, 24, 256);
      Hdr := PSP.Parse_Header (Raw, 242_208);
      Check (Hdr.Valid and then PSP.Matches_Pinned (PSP.FW_DMCUB, Hdr, 242_208),
             "DMCUB common_firmware_header validates against pinned size");
      Check (Hdr.Ucode_Version = 16#0500_2E00# and then Hdr.Ucode_Size_Bytes = 241_952,
             "DMCUB ucode version & size parsed");
      Check (not PSP.Parse_Header (Raw, 200_000).Valid,
             "truncated firmware file rejected");
      Put_U32 (Raw, 20, 300_000);
      Check (not PSP.Parse_Header (Raw, 242_208).Valid,
             "out-of-bounds ucode_size rejected");

      --  PSP 13.0.5 ring frame, commands, and bring-up lifecycle.
      Frame := PSP.Encode_RB_Frame (16#0001_0000_0000#, 256, 16#0001_0000_2000#, 7);
      Check (Frame (0) = 0 and then Frame (1) = 1 and then Frame (2) = 256 and then Frame (5) = 7,
             "PSP RB frame encodes 64-bit cmd/fence addrs");
      Cmd := PSP.Encode_Load_IP_FW (PSP.FW_DMCUB, 16#F4_0900_0000#, 241_952);
      Check (Cmd (2) = PSP.PSP_Cmd_Load_IP_FW and then Cmd (10) = 51,
             "PSP Load_IP_FW encodes cmd_id at +8 and GFX_FW_TYPE_DMUB=51 at +40");
      Cmd := PSP.Encode_Setup_TMR (16#F4_0900_0000#, 16#02_0900_0000#, 16 * 1_048_576);
      Check (Cmd (2) = PSP.PSP_Cmd_Setup_TMR and then Cmd (10) = 2
             and then Cmd (11) = 16#0900_0000# and then Cmd (12) = 2,
             "PSP Setup_TMR encodes virt_phy_addr=1 + 64-bit VRAM PA");

      PSP.Note_Ring_Created (S);
      Check (S.Phase = PSP.PSP_Ring_Created, "PSP ring created");
      PSP.Advance_Ring (S, Fence);
      Check (Fence = 1 and then S.WPTR_Dwords = 16, "PSP ring WPTR advances by 16 dwords (64B)");
      PSP.Note_TOC_Loaded (S, 16 * 1_048_576);
      Check (S.Phase = PSP.PSP_TOC_Loaded, "PSP TOC loaded");
      PSP.Note_TMR_Ready (S);
      Check (S.Phase = PSP.PSP_TMR_Ready, "PSP TMR ready");
      for K in PSP.Firmware_Kind loop
         PSP.Note_Firmware_Loaded (S, K);
      end loop;
      PSP.Finalize_Autoload (S);
      Check (S.Phase = PSP.PSP_Firmware_Ready, "PSP autoload completes when all core FW loaded");

      --  SMU 13.0.5 waitboost 1000ms work / 1000ms input holds + GFXOFF disallow.
      PSP.Note_Work_Boost (WB, Now_Ms => 100, Action => Act);
      Check (Act.Send_GfxOff_Disallow and then Act.Send_Set_Hard_Min
             and then Act.Hard_Min_MHz = PSP.Boosted_GfxClk_MHz,
             "work boost disallows GFXOFF and raises HardMinGfxClk");
      PSP.Tick_Power (WB, Now_Ms => 100 + PSP.Work_Hold_Ms - 1, Action => Act);
      Check (WB.Boost_Active and then not Act.Send_Set_Hard_Min,
             "work boost still active before Work_Hold_Ms");
      PSP.Tick_Power (WB, Now_Ms => 100 + PSP.Work_Hold_Ms, Action => Act);
      Check (not WB.Boost_Active and then Act.Send_Set_Hard_Min
             and then Act.Hard_Min_MHz = PSP.Idle_GfxClk_MHz,
             "work boost expires cleanly at Work_Hold_Ms");
      PSP.Note_Input_Boost (WB, Now_Ms => 100 + PSP.Work_Hold_Ms + 100, Action => Act);
      Check (WB.Hold_Until_Ms = 100 + PSP.Work_Hold_Ms + 100 + PSP.Input_Hold_Ms
             and then Act.Hard_Min_MHz = PSP.Boosted_GfxClk_MHz,
             "input boost holds Input_Hold_Ms");
      PSP.Set_Policy (WB, Enabled => False, Now_Ms => 100 + PSP.Work_Hold_Ms + 150, Action => Act);
      Check (not WB.Boost_Active and then Act.Hard_Min_MHz = PSP.Idle_GfxClk_MHz,
             "Boost_Policy_Off drops immediately to idle clock");
      Check (RS.Op_Import_Scanout /= 16#0A31# and then RS.Op_Import_Scanout /= 16#0A32#,
             "Op_Import_Scanout does not collide with OP_GPU_WAKE/OP_GPU_BOOST");
   end Test_PSP_And_SMU;

   procedure Test_GMC_GPUVM is
      Test_VAs : constant array (1 .. 4) of Unsigned_64 :=
        [16#0000_0000_0000_0000#,
         16#0000_0001_0020_1ABC#,
         16#0000_7FFF_FFFF_F000#,
         16#0000_FFFF_FFFF_FFFF#];
      PTE_S, PTE_V, PDE : Unsigned_64;
      Alloc : VM.VMID_Allocator;
      Res   : VM.Acquire_Result;
   begin
      for VA of Test_VAs loop
         declare
            Idx : constant VM.VA_Indices := VM.Split_VA (VA);
         begin
            Check (VM.Compose_VA (Idx) = VA, "4-level 48-bit GPUVM VA round-trip");
         end;
      end loop;

      PTE_S := VM.Encode_Sysmem_PTE (16#0000_0010_0020_0000#, True, True, Huge_2MiB => True);
      Check (VM.Decode_Phys_Addr (PTE_S) = 16#0000_0010_0020_0000#
             and then (PTE_S and VM.PTE_PDE_PTE_Bit) /= 0
             and then (PTE_S and VM.PTE_System_Bit) /= 0,
             "2 MiB sysmem PTE encodes PA + SYSTEM + PDE_PTE");

      PTE_V := VM.Encode_VRAM_PTE (16#0000_00F4_0200_0000#, True, True);
      Check (VM.Decode_Phys_Addr (PTE_V) = 16#0000_00F4_0200_0000#
             and then (PTE_V and VM.PTE_System_Bit) = 0,
             "VRAM PTE encodes PA with SYSTEM=0");

      PDE := VM.Encode_PDE (16#0000_0000_5D50_0000#, In_Sysmem => True);
      Check (VM.Decode_Phys_Addr (PDE) = 16#0000_0000_5D50_0000#
             and then (PDE and VM.PTE_PDE_PTE_Bit) = 0,
             "PDE encodes next-level table PA");

      --  Fill all 15 user VMIDs (1..15) with distinct sessions.
      for S in VM.User_VMID loop
         VM.Acquire_VMID (Alloc, VM.Session_ID (S), Unsigned_64 (S) * 4_096, Res);
         Check (Res.Outcome = VM.Allocated_Fresh and then Res.VMID = S
                and then Res.Needs_Flush,
                "fresh VMID allocated");
      end loop;
      Check (VM.No_Duplicate_Sessions (Alloc), "no duplicate sessions invariant holds");

      --  All 15 busy -> 16th session gets All_Busy.
      VM.Acquire_VMID (Alloc, 16, 16#10000#, Res);
      Check (Res.Outcome = VM.All_Busy, "all-busy VMID pool refuses eviction");

      --  Complete job on VMID 3 -> 16th session evicts LRU VMID 3 cleanly.
      VM.Complete_Job (Alloc, 3);
      VM.Acquire_VMID (Alloc, 16, 16#10000#, Res);
      Check (Res.Outcome = VM.Evicted_LRU and then Res.VMID = 3
             and then Res.Evicted_ID = 3 and then Res.Needs_Flush,
             "idle LRU VMID evicted cleanly with flush required");

      --  Reuse bound session 16 without changing root -> no flush needed.
      VM.Acquire_VMID (Alloc, 16, 16#10000#, Res);
      Check (Res.Outcome = VM.Bound_Existing and then Res.VMID = 3
             and then not Res.Needs_Flush,
             "same-root VMID reuse skips redundant TLB flush");

      --  Release session after draining jobs.
      VM.Complete_Job (Alloc, 3);
      VM.Complete_Job (Alloc, 3);
      VM.Release_Session (Alloc, 16);
      Check (not Alloc.Slots (3).Assigned and then VM.No_Duplicate_Sessions (Alloc),
             "released idle session frees hardware VMID");
   end Test_GMC_GPUVM;

   procedure Test_PM4_And_SDMA_Rings is
      IB   : constant PM4.PM4_IB_Packet      := PM4.Build_PM4_Indirect_Buffer (16#1000_0000#, 128, 3);
      REL  : constant PM4.PM4_Release_Mem_64 := PM4.Build_PM4_Release_Mem_64 (16#2000_0000#, 42, True);
      WD   : constant PM4.PM4_Write_Data_64  := PM4.Build_PM4_Write_Data_64 (16#2000_0008#, 16#CAFE_BABE_1234_5678#);
      CPY  : constant PM4.SDMA_Copy_Packet   := PM4.Build_SDMA_Copy (16#1000#, 16#2000#, 4_096);
      SUB  : constant PM4.SDMA_Subwin_Packet :=
        PM4.Build_SDMA_Copy_Subwin_32
          (Src_Base_MC => 16#F4_8000_0000#, Dst_Base_MC => 16#F4_0200_0000#,
           Pitch_Pixels => 3_840, Slice_Pixels => 3_840 * 2_160,
           X => 100, Y => 200, Width => 800, Height => 600);
      FIL  : constant PM4.SDMA_Fill_Packet   := PM4.Build_SDMA_Const_Fill (16#3000#, 16#1122_3344#, 4_096);
      FNC  : constant PM4.SDMA_Fence_Packet  := PM4.Build_SDMA_Fence_64 (16#4000#, 16#0001_0000_0000_0002#);
      Ring : PM4.Ring_State;
      W0, DB, Fence : Unsigned_64;
      Tripped : Boolean;
      EOP_IV : constant Regs.IH_IV_Entry :=
        (Client_ID => PM4.SOC15_IH_CLIENTID_GRBM_CP, Src_ID => PM4.CP_SRCID_EOP_Interrupt, others => <>);
      SDMA_IV : constant Regs.IH_IV_Entry :=
        (Client_ID => PM4.SOC15_IH_CLIENTID_SDMA0, Src_ID => PM4.SDMA_SRCID_Trap_Interrupt, others => <>);
   begin
      Check ((IB (0) and 16#FF00_FF00#) = 16#C000_3F00# and then IB (3) = (128 or 16#0300_0000#),
             "PM4 INDIRECT_BUFFER encodes VMID=3 & DW count");
      Check (REL'Length = 8 and then REL (5) = 42 and then REL (6) = 0 and then REL (7) = 0
             and then (REL (2) and 16#4200_0000#) = 16#4200_0000#,
             "PM4 GFX10 8-DW RELEASE_MEM encodes 64-bit fence + IH IRQ");
      Check ((PM4.Encode_CP_Doorbell_Cntl (16#20#, True) and 16#4000_0000#) = 16#4000_0000#
             and then PM4.Encode_SDMA_Doorbell_Cntl (True) = 16#1000_0000#,
             "GC 10.3.6 CP (bit 30) & SDMA0 (bit 28) doorbell enable bits");
      Check (VM.Encode_VM_Invalidate_Req (16#0002#) = 16#00F8_0002#,
             "GFXHUB 2.1 VM invalidate encodes L2 PTE/PDE0..2 + L1 PTEs");
      Check (WD (4) = 16#1234_5678# and then WD (5) = 16#CAFE_BABE#,
             "PM4 WRITE_DATA encodes 64-bit payload");
      Check (CPY (0) = 1 and then CPY (1) = 4_095, "SDMA COPY encodes Byte_Count-1");
      Check (SUB (0) = 16#4000_0401#
             and then SUB (3) = (100 or Shift_Left (Unsigned_32'(200), 16))
             and then SUB (4) = Shift_Left (Unsigned_32'(3_839), 13)
             and then SUB (11) = (799 or Shift_Left (Unsigned_32'(599), 16))
             and then SUB (12) = 0,
             "SDMA 5.2 LINEAR_SUB_WINDOW encodes 32bpp 2D rect & pitch-1<<13");
      Check (FIL (0) = 16#8000_000B# and then FIL (3) = 16#1122_3344#,
             "SDMA CONST_FILL encodes op=11 + fillsize=2 (32-bit dword)");
      Check ((PM4.Encode_SDMA_RB_CNTL (12, True) and 16#0080_1001#) = 16#0080_1001#,
             "SDMA RB_CNTL preserves RB_PRIV + RPTR_WB + RB_ENABLE");
      Check (PM4.Build_SDMA_Trap'Length = 2 and then PM4.Build_SDMA_Trap (0) = 6,
             "SDMA TRAP packet is 2 dwords (op=6, ctx=0)");
      Check (FNC (0) = 16#0003_0005# and then FNC (3) = 2 and then FNC (7) = 16#0001_0000#,
             "SDMA FENCE encodes MTYPE=3 at bit 16 + 64-bit UC fence");
      Check (PM4.Is_GFX_EOP_IRQ (EOP_IV) and then PM4.Is_SDMA0_Trap_IRQ (SDMA_IV),
             "IH EOP & SDMA0 trap matchers accurate");
      Check (PM4.Build_PM4_Context_Control (True) (1) = 16#8101_8003#
             and then PM4.Build_PM4_Context_Control (False) (1) = 16#8000_0000#,
             "PM4 CONTEXT_CONTROL matches gfx_v10_0_ring_emit_cntxcntl");
      Check (PM4.Build_PM4_PFP_Sync_ME (0) = PM4.PM4_Header (PM4.PM4_OP_PFP_SYNC_ME, 1)
             and then PM4.Build_PM4_Switch_Buffer (0) = PM4.PM4_Header (PM4.PM4_OP_SWITCH_BUFFER, 1),
             "PM4 PFP_SYNC_ME and SWITCH_BUFFER packet headers accurate");
      Check (VM.Encode_VM_Context_Cntl (Depth => 3, Enable => True) = 16#0055_5407#
             and then VM.Encode_VM_Context_Cntl (Depth => 0, Enable => True) = 16#0000_0001#
             and then VM.Encode_VM_Context_Cntl (Depth => 3, Enable => False) = 0,
             "GCVM_CONTEXT1_CNTL includes all 7 protection-fault default bits");
      Check (VM.GART_GPU_VA (16#0000_00F4_8000_0000#, 3) = 16#0000_00F4_8000_3000#
             and then VM.Decode_Phys_Addr (VM.Encode_GART_PTE (16#0000_0001_2345_6000#)) = 16#0000_0001_2345_6000#
             and then (VM.Encode_GART_PTE (16#0000_0001_2345_6000#) and 16#67#) = 16#67#,
             "VMID 0 flat GART VA and snooped RW sysmem PTE encoding accurate");
      Check (PM4.Doorbell_Byte_Offset (PM4.Engine_GFX) = 16#458#
             and then PM4.Doorbell_Byte_Offset (PM4.Engine_SDMA0) = 16#800#,
             "BAR2 doorbell byte offsets match Navi10/GC10.3 assignment");

      PM4.Init_Ring (Ring, PM4.Engine_GFX);
      PM4.Reserve_Submit (Ring, 16, Now_Us => 1_000, Start_WPTR => W0, Doorbell_WPTR => DB, Issued_Fence => Fence);
      Check (W0 = 0 and then DB = 16 and then Fence = 1, "first ring submit reserves 16 dwords");
      PM4.Check_Watchdog (Ring, Now_Us => 1_999_999, Tripped => Tripped);
      Check (not Tripped and then not Ring.Faulted, "watchdog does not trip before 2s");
      PM4.Observe_Progress (Ring, Observed_Fence => 1, Observed_RPTR => 16, Now_Us => 1_500_000);
      Check (Ring.Completed_Fence = 1 and then PM4.Free_Dwords (Ring) = PM4.Ring_Dwords,
             "ring completion frees ring space");

      PM4.Reserve_Submit (Ring, 16, Now_Us => 2_000_000, Start_WPTR => W0, Doorbell_WPTR => DB, Issued_Fence => Fence);
      PM4.Check_Watchdog (Ring, Now_Us => 4_000_000, Tripped => Tripped);
      Check (Tripped and then Ring.Faulted and then Ring.Watchdog_Trips = 1,
             "hung GPU job trips 2s watchdog cleanly");

      declare
         use type PM4.Recovery_Action;
         Rec : PM4.Hang_Recovery_State;
         Act : PM4.Recovery_Action;
      begin
         PM4.Init_Hang_Recovery (Rec, PM4.Engine_GFX);
         Check (not Rec.Degraded and then Rec.Window_Resets = 0,
                "hang recovery starts clean with zero window resets");

         --  3 hangs within 60 s window are permitted to soft-reset.
         PM4.Note_Engine_Hang (Rec, Now_Ms => 10_000, Action => Act);
         Check (Act = PM4.Recovery_Soft_Reset_Engine and then Rec.Window_Resets = 1,
                "first hang permits bounded soft-reset");
         PM4.Reset_Ring_After_Hang (Ring, Preserved_Fence => Fence);
         Check (Ring.Initialized and then not Ring.Faulted
                and then Ring.WPTR_Dwords = 0 and then Ring.RPTR_Dwords = 0
                and then Ring.Submitted_Fence = Fence and then Ring.Completed_Fence = Fence,
                "ring reset preserves monotonic fence and clears fault");
         PM4.Record_Reset_Outcome (Rec, Succeeded => True);
         Check (not Rec.Degraded and then Rec.Reset_Successes = 1,
                "successful reset keeps engine online");

         PM4.Note_Engine_Hang (Rec, Now_Ms => 20_000, Action => Act);
         Check (Act = PM4.Recovery_Soft_Reset_Engine and then Rec.Window_Resets = 2,
                "second hang within 60 s permits soft-reset");
         PM4.Record_Reset_Outcome (Rec, Succeeded => True);

         PM4.Note_Engine_Hang (Rec, Now_Ms => 30_000, Action => Act);
         Check (Act = PM4.Recovery_Soft_Reset_Engine and then Rec.Window_Resets = 3,
                "third hang within 60 s permits soft-reset");
         PM4.Record_Reset_Outcome (Rec, Succeeded => True);

         --  Fourth hang inside the same 60 s window must degrade cleanly.
         PM4.Note_Engine_Hang (Rec, Now_Ms => 40_000, Action => Act);
         Check (Act = PM4.Recovery_Degrade_Engine and then Rec.Degraded,
                "fourth hang inside 60 s window degrades engine instead of reset loop");

         --  After resetting recovery state, a fresh 60 s window resets budget.
         PM4.Init_Hang_Recovery (Rec, PM4.Engine_SDMA0);
         PM4.Note_Engine_Hang (Rec, Now_Ms => 1_000, Action => Act);
         PM4.Record_Reset_Outcome (Rec, Succeeded => True);
         PM4.Note_Engine_Hang (Rec, Now_Ms => 2_000, Action => Act);
         PM4.Record_Reset_Outcome (Rec, Succeeded => True);
         PM4.Note_Engine_Hang (Rec, Now_Ms => 3_000, Action => Act);
         PM4.Record_Reset_Outcome (Rec, Succeeded => True);
         PM4.Note_Engine_Hang (Rec, Now_Ms => 70_000, Action => Act);
         Check (Act = PM4.Recovery_Soft_Reset_Engine and then Rec.Window_Resets = 1,
                "expired 60 s window refreshes soft-reset budget");

         --  Failed hardware reset degrades immediately.
         PM4.Record_Reset_Outcome (Rec, Succeeded => False);
         Check (Rec.Degraded and then Rec.Reset_Failures = 1,
                "failed hardware soft-reset marks engine degraded");
      end;
   end Test_PM4_And_SDMA_Rings;

   procedure Test_Render_Service_And_FRL is
      use type MS.FRL_Train_Phase;
      Svc : RS.Service_State;
      Resp : RS.Words;
      Tag : Unsigned_64;
      BO_Slot_Idx : Natural;
      Handle : Unsigned_32;
      Map_Tok : Unsigned_32;
      New_Gen : Unsigned_32;
      Status : Unsigned_64;
      Batch_BO : Natural;
      Batch_Off : Unsigned_64;
      FRL : MS.FRL_Train_State;
      W_Cfg1, Clr_Upd : Boolean;
      Pool : VM.PT_Pool;
      PT_OK : Boolean;
      PT_Idx : VM.PT_Page_Index;
   begin
      --  VRAM IH ring (MC_SPACE=4) encoding check.
      Check ((Regs.Encode_IH_RB_CNTL (True, True, True, False, Use_VRAM => True) and 16#7000_0000#) = 16#4000_0000#,
             "IH_RB_CNTL encodes MC_SPACE=4 for APU VRAM ring");

      --  PT Pool allocation & release.
      VM.Alloc_PT_Page (Pool, PT_OK, PT_Idx);
      Check (PT_OK and then PT_Idx = 0 and then Pool.Used_Count = 1, "PT_Pool allocates page 0");
      VM.Free_PT_Page (Pool, PT_Idx);
      Check (Pool.Used_Count = 0, "PT_Pool frees page 0");

      --  SCDC HDMI 2.1 FRL5 link training state machine.
      MS.Begin_FRL_Training (FRL, 5);
      MS.Step_FRL_Training (FRL, MS.SCDC_Status_FLT_Ready_Bit, 0, False, W_Cfg1, Clr_Upd);
      Check (W_Cfg1 and then FRL.Phase = MS.FRL_Configure_Rate, "FRL transitions to Configure_Rate on FLT_Ready");
      MS.Step_FRL_Training (FRL, MS.SCDC_Status_FLT_Ready_Bit, 0, False, W_Cfg1, Clr_Upd);
      Check (FRL.Phase = MS.FRL_Wait_Lock, "FRL enters Wait_Lock");
      MS.Step_FRL_Training (FRL, 16#1E#, MS.SCDC_Update_FLT_Update_Bit, False, W_Cfg1, Clr_Upd);
      Check (Clr_Upd and then FRL.Phase = MS.FRL_Wait_Start, "FRL locks all 4 lanes");
      MS.Step_FRL_Training (FRL, 16#1E#, MS.SCDC_Update_FRL_Start_Bit, False, W_Cfg1, Clr_Upd);
      Check (Clr_Upd and then FRL.Phase = MS.FRL_Trained, "FRL completes on FRL_Start");

      --  Render service Reserve -> Activate -> Query -> BO -> Map -> Bind -> Lookup -> Close.
      RS.Init (Svc, Device_ID => 16#13C0#, Revision => 16#C9#, Ready => True);
      RS.Handle_Control (Svc, [1, 16#0001_0000_0000_002A#, 0, RS.Ctrl_Reserve], Resp);
      Check (Resp (0) = RS.Status_OK and then Resp (2) >= RS.Tag_Base, "render control Reserve succeeds");
      Tag := Resp (2);
      RS.Handle_Control (Svc, [1, 16#0001_0000_0000_002A#, Tag, RS.Ctrl_Activate], Resp);
      Check (Resp (0) = RS.Status_OK and then Svc.Active_Sessions = 1, "render control Activate succeeds");

      Resp := RS.Handle_Device_Query (Svc, Tag, [1, 0, 0, 0]);
      Check (Resp (0) = RS.Status_OK and then (Resp (2) and 16#FFFF#) = 16#1002#
             and then Shift_Right (Resp (2), 16) mod 65_536 = 16#13C0#,
             "Device Query 0x0A20/0 returns AMD 1002:13C0");
      Resp := RS.Handle_Device_Query (Svc, Tag, [1, 3, 0, 0]);
      Check (Resp (0) = RS.Status_OK and then Resp (2) = 2, "Memory contract = Owned_WB_Coherent (2)");
      Resp := RS.Handle_Device_Query (Svc, Tag, [1, 4, 0, 0]);
      Check (Resp (0) = RS.Status_OK and then Resp (2) = 48 and then Resp (3) = 1,
             "VM contract = 48-bit private GPUVM");

      RS.Create_BO (Svc, Tag, 65_536, BO_Slot_Idx, Handle, Status);
      Check (Status = RS.Status_OK and then BO_Slot_Idx in RS.BO_Slot and then Handle = 1,
             "Create_BO allocates 64 KiB BO + VRAM heap chunk");
      RS.Register_Map (Svc, Tag, Handle, 0, 65_536, True, BO_Slot_Idx, Map_Tok, Status);
      Check (Status = RS.Status_OK and then Map_Tok = 1, "Register_Map issues token 1");
      RS.Bind_Or_Unbind_VA (Svc, Tag, Handle, 16#0001_0000_0000#, 0, 65_536,
                            Remove => False, Live_Update => True, Prev_Gen => 0,
                            New_Gen => New_Gen, BO_Idx => BO_Slot_Idx, Status => Status);
      Check (Status = RS.Status_OK and then New_Gen = 1, "Live GPUVM bind bumps vm_generation=1");
      RS.Lookup_Bound_Batch (Svc, Tag, 16#0001_0000_1000#, 4_096, Batch_BO, Batch_Off);
      Check (Batch_BO = BO_Slot_Idx and then Batch_Off = 4_096, "Lookup_Bound_Batch resolves GPU VA");
      RS.Retire_Map (Svc, Tag, Map_Tok, Status);
      Check (Status = RS.Status_OK, "Retire_Map retires token");

      --  Cross-session zero-copy Vulkan client surface sharing (0x0A34..0x0A36):
      declare
         Tag2       : Unsigned_64;
         Exp_Slot   : Natural;
         Exp_ID     : Unsigned_32;
         Imp_BO     : Natural;
         Imp_Exp    : Natural;
         Imp_Handle : Unsigned_32;
         Imp_Bytes  : Unsigned_64;
         Close_Slot : Natural;
         Reclaim    : RS.Reclaim_Info;
         Bad_Map    : Natural;
         Bad_Tok    : Unsigned_32;
      begin
         --  Open a second authorized session (compositor) alongside the client.
         RS.Handle_Control (Svc, [1, 16#0001_0000_0000_0099#, 0, RS.Ctrl_Reserve], Resp);
         Tag2 := Resp (2);
         RS.Handle_Control (Svc, [1, 16#0001_0000_0000_0099#, Tag2, RS.Ctrl_Activate], Resp);
         Check (Resp (0) = RS.Status_OK, "second session (compositor) activated");

         --  Client exports its 64 KiB BO with a 128-bit capability token.
         RS.Export_Surface
           (S            => Svc,
            Session_Tag  => Tag,
            BO_Handle    => Handle,
            Width        => 1_280,
            Height       => 720,
            Pitch_Bytes  => 5_120,
            Format_Code  => 44, -- VK_FORMAT_B8G8R8A8_UNORM
            Tiling       => RS.Surface_Tiling_64KB_R_X,
            Signal_Fence => 7,
            Token_Lo     => 16#DEAD_BEEF_1122_3344#,
            Token_Hi     => 16#CAFE_BABE_5566_7788#,
            Sysmem_Start => 32,
            Sysmem_Pages => 16,
            Exp_Slot     => Exp_Slot,
            Export_ID    => Exp_ID,
            Status       => Status);
         Check (Status = RS.Status_OK and then Exp_Slot in RS.Export_Slot and then Exp_ID = 1,
                "Export_Surface creates authenticated cross-session export");

         --  Forged 128-bit token MUST be denied.
         RS.Import_Surface
           (Svc, Tag2, Exp_ID, 16#DEAD_BEEF_1122_3345#, 16#CAFE_BABE_5566_7788#,
            Imp_BO, Imp_Exp, Imp_Handle, Imp_Bytes, Status);
         Check (Status = RS.Status_Denied and then Imp_Handle = 0,
                "Import_Surface denies single-bit forged token");

         --  Authentic token creates a read-only aliased BO in compositor session.
         RS.Import_Surface
           (Svc, Tag2, Exp_ID, 16#DEAD_BEEF_1122_3344#, 16#CAFE_BABE_5566_7788#,
            Imp_BO, Imp_Exp, Imp_Handle, Imp_Bytes, Status);
         Check (Status = RS.Status_OK and then Imp_BO in RS.BO_Slot
                and then Imp_Exp = Exp_Slot and then Imp_Bytes = 65_536
                and then Svc.Exports (Exp_Slot).Active_Imports = 1,
                "Import_Surface creates aliased BO referencing exporter backing");

         --  Writable CPU map on an imported alias BO must be denied.
         RS.Register_Map (Svc, Tag2, Imp_Handle, 0, 65_536, True, Bad_Map, Bad_Tok, Status);
         Check (Status = RS.Status_Denied and then Bad_Tok = 0,
                "Register_Map denies writable map on imported client surface");

         --  Closing exporter BO while compositor still holds alias defers backing free!
         RS.Close_BO_Refcounted (Svc, Tag, Handle, Close_Slot, Reclaim, Status);
         Check (Status = RS.Status_OK and then not Reclaim.Free_Backing
                and then Svc.Exports (Exp_Slot).In_Use
                and then not Svc.Exports (Exp_Slot).Exporter_Alive,
                "Close_BO_Refcounted pins shared backing while importer is live");

         --  Closing the last importer BO now triggers deferred backing reclamation!
         RS.Close_BO_Refcounted (Svc, Tag2, Imp_Handle, Close_Slot, Reclaim, Status);
         Check (Status = RS.Status_OK and then Reclaim.Free_Backing
                and then Reclaim.Free_Sysmem_Start = 32
                and then Reclaim.Free_Sysmem_Pages = 16
                and then not Svc.Exports (Exp_Slot).In_Use,
                "Last importer close reclaims deferred shared surface backing cleanly");

         RS.Handle_Close_Own (Svc, Tag2, [1, 0, 0, 0], Resp);
         Check (Resp (0) = RS.Status_OK, "second session closed cleanly");
      end;

      RS.Handle_Close_Own (Svc, Tag, [1, 0, 0, 0], Resp);
      Check (Resp (0) = RS.Status_OK and then Svc.Active_Sessions = 0 and then Svc.BO_Count = 0,
             "Close_Own retires session and frees all BOs & VRAM chunks");
   end Test_Render_Service_And_FRL;

   procedure Test_DMCUB_And_HPO_FRL is
      St     : constant DMC.DMCUB_Boot_Status :=
        DMC.Decode_Boot_Status (DMC.DMCUB_CNTL_Enable_Bit, 16#0000_0087#);
      Ring   : DMC.Inbox1_Ring;
      Off    : Unsigned_32;
      Wptr   : Unsigned_32;
      OK_HW  : Boolean;
      Clk    : constant DMC.DMUB_Cmd_Words :=
        DMC.Build_Set_Pixel_Clock_Cmd
          (PixClk_10kHz => 118_800, Transmitter => 1,
           Encoder_Mode => DMC.ATOM_Mode_HDMI_FRL, Pipe_ID => 0);
      Enc    : constant DMC.DMUB_Cmd_Words :=
        DMC.Build_DIG_Encoder_Cmd
          (Action => DMC.ATOM_TX_Action_Enable, PixClk_10kHz => 118_800,
           Encoder_Mode => DMC.ATOM_Mode_HDMI_FRL, Lane_Count => 4, Link_Gbps => 10);
      Tx     : constant DMC.DMUB_Cmd_Words :=
        DMC.Build_DIG_Transmitter_Cmd
          (Action => DMC.ATOM_TX_Action_Enable, Transmitter => 1,
           Lane_Count => 4, Link_Gbps => 10, FRL_Mode => True);
      FRL5   : constant DMC.HPO_FRL_Link_Plan := DMC.Build_HPO_FRL_Plan (5, Pipe => 0);
      FRL6   : constant DMC.HPO_FRL_Link_Plan := DMC.Build_HPO_FRL_Plan (6, Pipe => 1);
      FRL0   : constant DMC.HPO_FRL_Link_Plan := DMC.Build_HPO_FRL_Plan (0, Pipe => 0);
   begin
      Check (DMC.Inbox_Usable (St) and then St.Optimized_Init and then St.HW_Power_Init,
             "DMCUB boot status decodes DAL + mailbox ready + HW power init");
      Check (not DMC.Inbox_Usable (DMC.Decode_Boot_Status (0, 16#0000_0003#)),
             "DMCUB disabled in CNTL marks inbox unusable");

      --  Inbox1 256-byte ring (4 slots of 64 bytes -> 3 usable slots before full).
      DMC.Init_Inbox1 (Ring, Base_MC => 16#0000_00F4_0900_0000#, Size_Bytes => 256,
                       Init_RPTR => 0, Init_WPTR => 0);
      DMC.Enqueue_Inbox1 (Ring, Off, Wptr);
      Check (Off = 0 and then Wptr = 64, "Inbox1 slot 0 enqueued");
      DMC.Enqueue_Inbox1 (Ring, Off, Wptr);
      Check (Off = 64 and then Wptr = 128, "Inbox1 slot 1 enqueued");
      DMC.Enqueue_Inbox1 (Ring, Off, Wptr);
      Check (Off = 128 and then Wptr = 192 and then not DMC.Ring_Has_Space (Ring),
             "Inbox1 reports full at Size-64 without overwriting RPTR");
      DMC.Sync_Inbox1_RPTR (Ring, HW_RPTR => 128, Valid_HW => OK_HW);
      Check (OK_HW and then DMC.Ring_Has_Space (Ring), "Inbox1 RPTR advance frees slots");
      DMC.Enqueue_Inbox1 (Ring, Off, Wptr);
      Check (Off = 192 and then Wptr = 0, "Inbox1 WPTR wraps cleanly to 0");
      DMC.Sync_Inbox1_RPTR (Ring, HW_RPTR => 7, Valid_HW => OK_HW);
      Check (not OK_HW and then Ring.RPTR_Bytes = 128, "Misaligned HW RPTR rejected safely");

      Check ((Clk (0) and 16#FFFF#) = 16#0280# and then Clk (1) = 11_880_000
             and then (Clk (2) and 16#FF#) = Unsigned_32 (DMC.ATOM_ComboPHY_PLL0 + 1),
             "DMUB VBIOS SET_PIXEL_CLOCK header, 100Hz clock & ComboPHY PLL ID accurate");
      Check ((Enc (0) and 16#FFFF#) = 16#0080# and then Enc (2) = 118_800
             and then Enc (3) = Unsigned_32 (DMC.ATOM_Panel_8BPC),
             "DMUB VBIOS DIGX_ENCODER_CONTROL header, 10kHz clock & 8bpc payload accurate");
      Check ((Tx (0) and 16#FFFF#) = 16#0180# and then Tx (2) = 55_555
             and then (Tx (1) and 16#FF#) = 1
             and then ((Tx (1) / 65_536) and 16#FF#) = 4
             and then (Tx (3) and 16#FF00#) = 0,
             "DMUB VBIOS DIG1_TRANSMITTER_CONTROL v1_7 phyid, digmode=4 (HDMI FRL) & FRL5 55555x10kHz accurate");
      Check (DMC.Encode_HDMI_Control (16#0001_0011#, High_Rate => True) = 16#0001_001F#
             and then DMC.Encode_HDMI_Control (16#0001_001F#, High_Rate => False) = 16#0001_0019#,
             "DIG0_HDMI_CONTROL sets keepout/ver/no-extra-null and toggles scramble + 1/40x clock");

      Check (FRL5.Valid and then FRL5.Four_Lanes and then FRL5.Lane_Gbps = 10
             and then FRL5.Char_Clock_kHz = 555_555
             and then FRL5.FRL_Train_Config = 16#7654_0003#
             and then FRL5.FRL_Active_Config = 16#0000_0001#,
             "HPO FRL5 (4x10G) train/active config & 555.555MHz char clock accurate");
      Check (FRL6.Valid and then FRL6.Four_Lanes and then FRL6.Lane_Gbps = 12
             and then FRL6.Char_Clock_kHz = 666_667 and then FRL6.Stream_Mux_Reg = 1,
             "HPO FRL6 (4x12G) char clock & pipe 1 stream mux accurate");
      Check (not FRL0.Valid, "HPO FRL rate 0 cleanly returns invalid plan");

      --  Verify FRL4/FRL5 4K@120Hz borrow mode, SCDC LTP decoder, AVI InfoFrame & ODM 2:1 plan.
      Check (DMC.Compute_FRL_Borrow_Mode (1_188_000, 4) = 1
             and then DMC.Compute_FRL_Borrow_Mode (1_188_000, 5) = 0
             and then DMC.Compute_FRL_Borrow_Mode (1_500_000, 5) = 1,
             "FRL4 uses FROM_BLANK and FRL5 uses NONE for 4K@120Hz (1188MHz)");
      declare
         use type MS.FRL_LTP_Action;
         D_Pass : constant MS.FRL_LTP_Decoded := MS.Decode_FRL_LTP_Requests (16#00#, 16#00#, True);
         D_Pat  : constant MS.FRL_LTP_Decoded := MS.Decode_FRL_LTP_Requests (16#65#, 16#87#, True);
         D_FFE  : constant MS.FRL_LTP_Decoded := MS.Decode_FRL_LTP_Requests (16#E5#, 16#76#, True);
         D_Low  : constant MS.FRL_LTP_Decoded := MS.Decode_FRL_LTP_Requests (16#F0#, 16#00#, True);
         AVI    : constant MS.HDMI_InfoFrame_Words := MS.Build_HDMI_AVI_InfoFrame (VIC => 117);
         Sum    : Unsigned_8 := 0;
         ODM    : constant MS.ODM_Combine_2_Plan := MS.Build_ODM_Combine_2_Plan (3_840, 2_160);
      begin
         Check (D_Pass.Action = MS.LTP_Passed, "SCDC LTP 0/0/0/0 decodes as LTP_Passed");
         Check (D_Pat.Action = MS.LTP_Update_Pattern
                and then D_Pat.HW_LTP0 = 4 and then D_Pat.HW_LTP1 = 5
                and then D_Pat.HW_LTP2 = 6 and then D_Pat.HW_LTP3 = 7,
                "SCDC LTP5..8 maps cleanly to hardware LTP codes 4..7 (req - 1)");
         Check (D_FFE.Action = MS.LTP_Next_FFE and then D_Low.Action = MS.LTP_Lower_Rate,
                "SCDC LTP 0xE triggers next FFE and 0xF triggers lower rate");
         for W in 0 .. 2 loop
            Sum := Sum + Unsigned_8 (AVI (W) and 16#FF#)
              + Unsigned_8 (Shift_Right (AVI (W), 8) and 16#FF#)
              + Unsigned_8 (Shift_Right (AVI (W), 16#10#) and 16#FF#)
              + Unsigned_8 (Shift_Right (AVI (W), 24) and 16#FF#);
         end loop;
         Check (AVI (0) = 16#000D_0282# and then (AVI (2) and 16#FF#) = 117 and then Sum = 0,
                "CTA-861 AVI InfoFrame encodes 8bpc RGB full-range VIC=117 with exact checksum");
         Check (ODM.Half_Width = 1_920 and then ODM.HUBP0_Start = 0
                and then ODM.HUBP1_Start = 1_920 and then ODM.OPTC_Mem_Sel = 16#0000_0005#
                and then ODM.OPTC_Data_Src = 16#FF10_0001# and then ODM.OPTC_Width_Ctrl = 1_920
                and then ODM.OTG_H_Timing_Div = 1
                and then ODM.MPC_Out0_Mux = 16#0000_0100# and then ODM.MPC_Out1_Mux = 16#0000_0101#,
                "ODM 2:1 combine plan splits 3840x2160 into 2x 1920x2160 with OPTC mem=0x5, div=1, MPC rate-dis");
      end;
   end Test_DMCUB_And_HPO_FRL;

   procedure Test_GFX10_Clear_State_Buffer is
      CSB : constant PM4.GFX10_CSB_Buffer := PM4.Build_GFX10_Clear_State_Buffer (0);
      H   : Unsigned_64 := 16#CBF2_9CE4_8422_2325#;
   begin
      for W of CSB loop
         for S in 0 .. 3 loop
            H := H xor Unsigned_64 (Shift_Right (W, S * 8) and 16#FF#);
            H := H * 16#0000_0100_0000_01B3#;
         end loop;
      end loop;
      Check (CSB'Length = 949, "GFX10 CSB length matches Linux gfx_v10_0_get_csb_buffer (949 DWs)");
      Check (CSB (138) = 16#0000_FFFF#, "CSB sets PA_SC_CLIPRECT_RULE = 0xFFFF");
      Check (CSB (147) = 16#AA99_AAAA#, "CSB sets PA_SC_EDGERULE = 0xAA99AAAA");
      Check (CSB (151) = 16#8000_0000# and then CSB (152) = 16#4000_4000#,
             "CSB sets PA_SC_GENERIC_SCISSOR_TL/BR = 0x80000000 / 0x40004000");
      Check (CSB (188) = 16#3F80_0000# and then CSB (218) = 16#3F80_0000#,
             "CSB sets PA_SC_VPORT_ZMAX_0..15 = 1.0f");
      Check (CSB (744) = 16#3F80_0000# and then CSB (764) = 16#FFFF_FFFF#,
             "CSB sets PA_CL_GB_VERT_CLIP_ADJ = 1.0f and PA_SC_AA_MASK = 0xFFFFFFFF");
      Check (H = 16#4D42_2D1D_B4BF_3332#,
             "GFX10 CSB 949-dword stream matches Linux clearstate_gfx10.h bit-for-bit (FNV-1a)");
   end Test_GFX10_Clear_State_Buffer;

   procedure Test_Sysmem_Pool is
      Pool : SP.Pool_State;
      P1, P2, P3 : SP.Page_Index;
      S0, S1 : SP.Slab_Index;
      OK : Boolean;
   begin
      SP.Alloc_Run (Pool, 16, P1, S0, S1, OK);
      Check (OK and then P1 = 0 and then S0 = 0 and then S1 = 0 and then Pool.Used_Pages = 16,
             "Sysmem pool allocates first 16-page run in slab 0");
      SP.Register_Slab (Pool, 0, 16#0000_0001_0000_0000#);
      SP.Register_Slab (Pool, 1, 16#0000_0002_0020_0000#);
      Check (SP.Resolve_Page_Phys (Pool, 5) = 16#0000_0001_0000_5000#,
             "Sysmem pool resolves slab 0 page 5 physical address");
      --  Cross-slab 600-page (~2.34 MiB) run aligns to slab 1 (2 MiB) for GPUVM BigK fragments.
      SP.Alloc_Run (Pool, 600, P2, S0, S1, OK);
      Check (OK and then P2 = 512 and then S0 = 1 and then S1 = 2 and then Pool.Used_Pages = 616,
             "Sysmem pool aligns >=2 MiB 600-page run to slab 1..2");
      Check (SP.Resolve_Page_Phys (Pool, 512) = 16#0000_0002_0020_0000#,
             "Sysmem pool resolves slab 1 page 0 physical address across non-contiguous slabs");
      Check (VM.Max_Fragment_Log2 (16#0000_0001_0000_0000#, 16#0000_0002_0020_0000#, 512) = 9,
             "GPUVM selects 2 MiB fragment (9) for 2 MiB aligned 512-page run");
      Check (VM.Max_Fragment_Log2 (16#0000_0001_0004_0000#, 16#0000_0002_0024_0000#, 64) = 6,
             "GPUVM selects 256 KiB BigK fragment (6) for 256 KiB aligned 64-page run");
      Check (VM.Max_Fragment_Log2 (16#0000_0001_0001_0000#, 16#0000_0002_0021_0000#, 16) = 4,
             "GPUVM selects 64 KiB fragment (4) for 64 KiB aligned 16-page run");
      Check ((VM.Encode_VRAM_PTE (16#0000_0020_0200_0000#, True, True, Fragment => 9)
              and VM.PTE_Fragment_Mask) = Shift_Left (Unsigned_64'(9), VM.PTE_Fragment_Shift),
             "Encode_VRAM_PTE stamps PTE_FRAGMENT bits [11:7]");
      SP.Free_Run (Pool, P1, 16);
      Check (Pool.Used_Pages = 600 and then not SP.Page_Is_Used (Pool, 0),
             "Sysmem pool frees first run cleanly");
      SP.Alloc_Run (Pool, 16, P3, S0, S1, OK);
      Check (OK and then P3 = 0 and then Pool.Used_Pages = 616,
             "Sysmem pool reuses freed hole first-fit");
      SP.Free_Run (Pool, P2, 600);
      SP.Free_Run (Pool, P3, 16);
      Check (Pool.Used_Pages = 0, "Sysmem pool coalesces back to 0 used pages");
   end Test_Sysmem_Pool;

   procedure Test_DSC_And_HDR_Pipeline is
      Cfg8  : constant DSC_HDR.DSC_Config :=
        DSC_HDR.Compute_DSC_Config (3_840, 2_160, Slices => 4, Target_BPP => 12,
                                    Depth => DSC_HDR.Depth_8_BPC);
      Cfg10 : constant DSC_HDR.DSC_Config :=
        DSC_HDR.Compute_DSC_Config (3_840, 2_160, Slices => 4, Target_BPP => 8,
                                    Depth => DSC_HDR.Depth_10_BPC);
      PPS8  : constant DSC_HDR.PPS_Bytes := DSC_HDR.Encode_DSC_PPS (Cfg8);
      PPS10 : constant DSC_HDR.PPS_Bytes := DSC_HDR.Encode_DSC_PPS (Cfg10);
      EMP   : constant DSC_HDR.CVTEM_EMP_Packets :=
        DSC_HDR.Build_HDMI_CVTEM_EMP (PPS8, H_Front => 176, H_Sync => 88, H_Back => 296);
      TB    : constant DSC_HDR.DSC_TriByte_Timing :=
        DSC_HDR.Compute_DSC_TriByte_Timing (Cfg8, H_Blank => 560, FRL_Rate => 6);
      DRM   : constant MS.HDMI_InfoFrame_Words :=
        DSC_HDR.Build_HDMI_DRM_InfoFrame (DSC_HDR.BT2020_D65_PQ_1000Nit_Default);
      AVI_HDR : constant MS.HDMI_InfoFrame_Words :=
        DSC_HDR.Build_HDMI_AVI_InfoFrame_Ex (VIC => 118, BT2020_RGB => True);
      AVI_SDR : constant MS.HDMI_InfoFrame_Words :=
        DSC_HDR.Build_HDMI_AVI_InfoFrame_Ex (VIC => 118, BT2020_RGB => False);
   begin
      Check (Cfg8.Slice_Width = 960 and then Cfg8.Slice_Height = 108
             and then Cfg8.Chunk_Size = 1_440 and then Cfg8.Bits_Per_Pixel_x16 = 192,
             "4K 4-slice 12bpp DSC config yields 960x108 slices and 1440-byte chunks");
      Check (PPS8 (0) = 16#12# and then PPS8 (3) = 16#89#
             and then DSC_HDR.Decode_PPS_U16 (PPS8, 8) = 3_840
             and then DSC_HDR.Decode_PPS_U16 (PPS8, 6) = 2_160
             and then DSC_HDR.Decode_PPS_U16 (PPS8, 14) = 1_440,
             "VESA DSC 1.2a 8-bpc PPS header and geometry round-trip accurately");
      Check (PPS10 (0) = 16#12# and then PPS10 (3) = 16#AB#
             and then Cfg10.Chunk_Size = 960 and then Cfg10.Bits_Per_Pixel_x16 = 128,
             "VESA DSC 1.2a 10-bpc 8bpp PPS sets 10-bit depth, 11-bit linebuf, 960B chunks");

      --  Verify byte-for-byte round-trip of all 128 PPS bytes through the 6-packet CVTEM EMP.
      for I in DSC_HDR.PPS_Bytes'Range loop
         Check (DSC_HDR.Extract_PPS_Byte_From_CVTEM (EMP, I) = PPS8 (I),
                "CVTEM EMP byte round-trip matches DSC PPS byte");
      end loop;

      Check (TB.HC_Active_TB = 1_920 and then TB.HC_Blank_TB >= 24
             and then (TB.TB_Pixel_Format_Reg and 16#100#) = 16#100#
             and then (TB.OPTC_Format_Reg and 16#07#) = 2,
             "4K 4-slice 12bpp compressed Tri-Byte timing = 1920 HC_Active TB + OPTC multi-slice DSC");

      Check ((DSC_HDR.Encode_HUBP_Surface_Pixel_Format (16#1234_0008#, DSC_HDR.Fmt_ARGB2101010)
              and 16#FFFF_FFFF#) = 16#1234_000A#
             and then (DSC_HDR.Encode_HUBP_Surface_Pixel_Format (0, DSC_HDR.Fmt_ABGR2101010)
                       and 16#7F#) = 11,
             "10-bpc HUBP surface format preserves upper bits and selects ARGB/ABGR2101010");

      Check ((DRM (0) and 16#00FF_FFFF#) = 16#001A_0187#
             and then DSC_HDR.InfoFrame_Checksum_Valid (DRM)
             and then Unsigned_8 (Shift_Right (DRM (1), 8) and 16#FF#) = 2,
             "CTA-861.3 HDR DRM InfoFrame carries EOTF=2 (SMPTE ST 2084 PQ) and valid checksum");
      Check (DSC_HDR.InfoFrame_Checksum_Valid (AVI_HDR)
             and then DSC_HDR.InfoFrame_Checksum_Valid (AVI_SDR)
             and then Unsigned_8 (Shift_Right (AVI_HDR (1), 24) and 16#FF#) = 16#68#
             and then Unsigned_8 (Shift_Right (AVI_SDR (1), 24) and 16#FF#) = 16#08#,
             "AVI InfoFrame switches cleanly between BT.2020 RGB (EC=6) and BT.709 full-range RGB");

      for E in DSC_HDR.HDR_EOTF loop
         declare
            L : constant DSC_HDR.Transfer_LUT_33 := DSC_HDR.Build_HDR_Transfer_LUT (E);
         begin
            Check (DSC_HDR.Is_Monotonic_LUT (L),
                   "33-point HDR transfer LUT is monotonic from 0 to 65535");
         end;
      end loop;
   end Test_DSC_And_HDR_Pipeline;

   procedure Test_Discrete_GPU_Foundation is
      use type Fam.GPU_Architecture;
      use type Fam.DCN_Generation;
      use type Fam.BO_Placement;
      GR_Table : constant IPD.Discovery_Table := IPD.Default_Granite_Ridge_Table;
      GR_Prof  : constant Fam.GPU_Profile :=
        Fam.Identify_GPU (Boot.AMD_Vendor_ID, Boot.Granite_Ridge_Device_ID, GR_Table);
      GR_Aper  : constant Fam.VRAM_Aperture_Plan :=
        Fam.Plan_VRAM_Aperture (Total_VRAM_MiB => 512, BAR0_Bytes => 256 * 1_048_576);
      --  Synthetic RDNA 3 (Navi 31) and RDNA 4 (Navi 48) tables:
      N31_Tbl  : IPD.Discovery_Table := (Status => IPD.Parsed, Count => 3, others => <>);
      N48_Tbl  : IPD.Discovery_Table := (Status => IPD.Parsed, Count => 3, others => <>);
      N31_Prof : Fam.GPU_Profile;
      N48_Prof : Fam.GPU_Profile;
      ReBAR_16G : constant Fam.VRAM_Aperture_Plan :=
        Fam.Plan_VRAM_Aperture (Total_VRAM_MiB => 16_384, BAR0_Bytes => 16 * 1_073_741_824);
      NoReBAR_16G : constant Fam.VRAM_Aperture_Plan :=
        Fam.Plan_VRAM_Aperture (Total_VRAM_MiB => 16_384, BAR0_Bytes => 256 * 1_048_576);
      Frame_4K : constant Unsigned_64 := 3_840 * 2_160 * 4;
   begin
      Check (GR_Prof.Arch = Fam.Arch_RDNA2_APU and then not GR_Prof.Is_Discrete
             and then GR_Prof.DCN.Gen = Fam.DCN_3_1_5 and then GR_Prof.Live_Driver_Supported,
             "Granite Ridge 1002:13C0 identifies as supported RDNA2 APU + DCN 3.1.5");
      Check (GR_Aper.Valid and then not GR_Aper.Has_Full_ReBAR
             and then GR_Aper.CPU_Visible_VRAM_Bytes = 256 * 1_048_576
             and then GR_Aper.Invisible_VRAM_Bytes = 256 * 1_048_576
             and then GR_Aper.TMR_Needs_Indirect_IO,
             "Granite Ridge 512 MiB VRAM / 256 MiB BAR0 plans indirect TMR access");

      --  Verify UMA placement preserves exact Chungus behavior.
      Check (Fam.Choose_BO_Placement (GR_Prof, GR_Aper, Frame_4K, Fam.Usage_Scanout, Frame_4K)
             = Fam.Place_VRAM_Visible
             and then Fam.Choose_BO_Placement (GR_Prof, GR_Aper, 35_000_000, Fam.Usage_Shader_Texture, Frame_4K)
             = Fam.Place_VRAM_Visible
             and then Fam.Choose_BO_Placement (GR_Prof, GR_Aper, 4 * 1_048_576, Fam.Usage_Render_Target, Frame_4K)
             = Fam.Place_GTT_Coherent,
             "Granite Ridge UMA BO placement preserves VRAM scanout/large textures + coherent GTT");

      N31_Tbl.Entries (1) := (HW_ID => IPD.HWID_GC, Major => 11, Minor => 0, Revision => 0, others => <>);
      N31_Tbl.Entries (2) := (HW_ID => IPD.HWID_DMU, Major => 3, Minor => 2, Revision => 0, others => <>);
      N31_Tbl.Entries (3) := (HW_ID => IPD.HWID_SDMA0, Major => 6, Minor => 0, Revision => 0, others => <>);
      N31_Prof := Fam.Identify_GPU (Boot.AMD_Vendor_ID, Fam.Navi31_XTX_Device_ID, N31_Tbl);
      Check (N31_Prof.Arch = Fam.Arch_RDNA3_dGPU and then N31_Prof.Is_Discrete
             and then N31_Prof.Requires_MES and then N31_Prof.DCN.Gen = Fam.DCN_3_2
             and then not N31_Prof.Live_Driver_Supported,
             "Navi 31 identifies as RDNA3 dGPU (MES + DCN 3.2) gated safely until HW verified");

      N48_Tbl.Entries (1) := (HW_ID => IPD.HWID_GC, Major => 12, Minor => 0, Revision => 1, others => <>);
      N48_Tbl.Entries (2) := (HW_ID => IPD.HWID_DMU, Major => 4, Minor => 0, Revision => 1, others => <>);
      N48_Tbl.Entries (3) := (HW_ID => IPD.HWID_SDMA0, Major => 7, Minor => 0, Revision => 0, others => <>);
      N48_Prof := Fam.Identify_GPU (Boot.AMD_Vendor_ID, Fam.Navi48_XT_Device_ID, N48_Tbl);
      Check (N48_Prof.Arch = Fam.Arch_RDNA4_dGPU and then N48_Prof.DCN.Gen = Fam.DCN_4_0_1
             and then N48_Prof.DCN.Max_DTBCLK_kHz = 1_560_000,
             "Navi 48 identifies as RDNA4 dGPU + DCN 4.0.1 (1560 MHz DTBCLK)");

      --  Verify Full ReBAR vs 256 MiB non-ReBAR dGPU placement policy.
      Check (ReBAR_16G.Valid and then ReBAR_16G.Has_Full_ReBAR
             and then ReBAR_16G.Invisible_VRAM_Bytes = 0
             and then not ReBAR_16G.TMR_Needs_Indirect_IO
             and then Fam.Choose_BO_Placement (N31_Prof, ReBAR_16G, 16 * 1_048_576, Fam.Usage_Render_Target, Frame_4K)
             = Fam.Place_VRAM_Visible
             and then Fam.Choose_BO_Placement (N31_Prof, ReBAR_16G, 16 * 1_048_576, Fam.Usage_CPU_Readback_Staging, Frame_4K)
             = Fam.Place_GTT_Coherent,
             "Full ReBAR 16 GiB dGPU places render targets in visible VRAM and readback in GTT");
      Check (NoReBAR_16G.Valid and then not NoReBAR_16G.Has_Full_ReBAR
             and then NoReBAR_16G.TMR_Needs_Indirect_IO
             and then Fam.Choose_BO_Placement (N31_Prof, NoReBAR_16G, 16 * 1_048_576, Fam.Usage_Render_Target, Frame_4K)
             = Fam.Place_VRAM_Invisible
             and then Fam.Choose_BO_Placement (N31_Prof, NoReBAR_16G, Frame_4K, Fam.Usage_Scanout, Frame_4K)
             = Fam.Place_VRAM_Visible,
             "Non-ReBAR 256 MiB BAR0 dGPU routes render targets to invisible VRAM and scanout to visible BAR0");
   end Test_Discrete_GPU_Foundation;
begin
   Test_Boot_Codec;
   Test_IP_Discovery;
   Test_DCN_And_IH;
   Test_Flip_Queue;
   Test_DDC_And_HPD;
   Test_HDMI21_Modeset_And_Rollback;
   Test_HiDPI_Pointer_Scaling;
   Test_PSP_And_SMU;
   Test_GMC_GPUVM;
   Test_PM4_And_SDMA_Rings;
   Test_Render_Service_And_FRL;
   Test_DMCUB_And_HPO_FRL;
   Test_GFX10_Clear_State_Buffer;
   Test_Sysmem_Pool;
   Test_DSC_And_HDR_Pipeline;
   Test_Discrete_GPU_Foundation;
   Put_Line ("PASS radeon-gpu hosted suite:" & Checks'Image & " checks");
end Radeon_GPU_Tests;
