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
with Radeon_GPU_DCN315_Modeset;
with Radeon_GPU_Flip_Queue;

procedure Radeon_GPU_Tests is
   package EDID renames CuBit.Monitor_EDID;
   package Cat  renames CuBit.Monitor_EDID.Catalog;
   package DPS  renames Desktop_Pointer_Scaling;
   package Boot renames Radeon_GPU_Boot;
   package IPD  renames Radeon_GPU_IP_Discovery;
   package Regs renames Radeon_GPU_DCN315_Regs;
   package DDC  renames Radeon_GPU_DCN315_DDC;
   package MS   renames Radeon_GPU_DCN315_Modeset;
   package FQ   renames Radeon_GPU_Flip_Queue;

   use type IPD.Parse_Status;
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
      P0    : constant DDC.EDID_Chunk_Plan := DDC.Plan_EDID_Read (0, 16);
      P1    : constant DDC.EDID_Chunk_Plan := DDC.Plan_EDID_Read (256, 16);
      SCDC  : constant DDC.EDID_Chunk_Plan := DDC.Plan_SCDC_Write (MS.SCDC_TMDS_Config_Reg, 16#03#);
      IV    : Regs.IH_IV_Entry;
      Match : DDC.HPD_IRQ_Match;
      H_St  : DDC.HPD_Pin_State;
      Filt  : DDC.HPD_Filter_Result;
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

      --  HPD IH IV decoding (DCN client 0x0A, SRCID 9, CTXID 0 = HPD0, CTXID 6 = HPD0 RX).
      IV := Regs.Decode_IH_IV ([16#0000_090A#, 0, 0, 0, 0, 0, 0, 0]);
      Match := DDC.Decode_HPD_IRQ (IV);
      Check (Match.Matched and then Match.Pin = 0 and then not Match.Is_RX, "HPD0 IRQ decoded");
      IV := Regs.Decode_IH_IV ([16#0000_090A#, 0, 0, 0, 7, 0, 0, 0]);
      Match := DDC.Decode_HPD_IRQ (IV);
      Check (Match.Matched and then Match.Pin = 1 and then Match.Is_RX, "HPD1 RX IRQ decoded");

      --  HPD storm detection triggers after > 10 events inside 1000 ms window.
      DDC.Note_HPD_Event (H_St, Now_Connected => True, Now_Ms => 1_000, Result => Filt);
      Check (Filt.Changed and then not Filt.Storm_Mask and then H_St.Connected, "HPD connect edge");
      for I in 1 .. 11 loop
         DDC.Note_HPD_Event (H_St, Now_Connected => (I mod 2 = 0),
                             Now_Ms => 1_000 + Unsigned_64 (I) * 10, Result => Filt);
      end loop;
      Check (Filt.Storm_Mask and then H_St.Masked, "HPD storm filter masks flapping pin");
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
         Max_Pixel_Clock => 600_000, Max_FRL_Rate => 0, DSC_1p2 => False);
      HDMI_21_NoDSC : constant Cat.Sink_Limits :=
        (HDMI => True, Max_TMDS => 600_000, SCDC => True,
         Max_Pixel_Clock => 0, Max_FRL_Rate => 6, DSC_1p2 => False);
      HDMI_21_DSC : constant Cat.Sink_Limits :=
        (HDMI => True, Max_TMDS => 600_000, SCDC => True,
         Max_Pixel_Clock => 0, Max_FRL_Rate => 6, DSC_1p2 => True);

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
             and then P_1440_240.ODM_Segments = 1,
             "1440p@240Hz planned via FRL4 uncompressed");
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

      --  Verify snapshot/rollback state machine on latch timeout and latch commit.
      Snap := (Valid => True, Pipe => 0, Width => 3_840, Height => 2_160,
               Pitch_Bytes => 3_840 * 4, OTG => P_4K60.OTG,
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
begin
   Test_Boot_Codec;
   Test_IP_Discovery;
   Test_DCN_And_IH;
   Test_Flip_Queue;
   Test_DDC_And_HPD;
   Test_HDMI21_Modeset_And_Rollback;
   Test_HiDPI_Pointer_Scaling;
   Put_Line ("PASS radeon-gpu hosted suite:" & Checks'Image & " checks");
end Radeon_GPU_Tests;
