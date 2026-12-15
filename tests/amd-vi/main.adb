------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  Hosted regression tests for Firmware_Tables.IVRS and AMD_VI_Tables.
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Command_Line;
with Ada.Text_IO; use Ada.Text_IO;
with Interfaces;  use Interfaces;

with AMD_VI_Tables;
with Firmware_Tables;
with Firmware_Tables.IVRS;

procedure Main is
   package FT renames Firmware_Tables;
   package IV renames Firmware_Tables.IVRS;
   package T  renames AMD_VI_Tables;

   Checks   : Natural := 0;
   Failures : Natural := 0;

   procedure Check (Condition : Boolean; Label : String) is
   begin
      Checks := Checks + 1;
      if not Condition then
         Failures := Failures + 1;
         Put_Line ("FAIL: " & Label);
      end if;
   end Check;

   procedure Put_U16 (Buf : in out FT.Bytes; Pos : Positive; V : Unsigned_16) is
   begin
      Buf (Pos)     := FT.Byte (V and 16#FF#);
      Buf (Pos + 1) := FT.Byte (Shift_Right (V, 8) and 16#FF#);
   end Put_U16;

   procedure Put_U32 (Buf : in out FT.Bytes; Pos : Positive; V : Unsigned_32) is
   begin
      Buf (Pos)     := FT.Byte (V and 16#FF#);
      Buf (Pos + 1) := FT.Byte (Shift_Right (V, 8) and 16#FF#);
      Buf (Pos + 2) := FT.Byte (Shift_Right (V, 16) and 16#FF#);
      Buf (Pos + 3) := FT.Byte (Shift_Right (V, 24) and 16#FF#);
   end Put_U32;

   procedure Put_U64 (Buf : in out FT.Bytes; Pos : Positive; V : Unsigned_64) is
   begin
      Put_U32 (Buf, Pos, Unsigned_32 (V and 16#FFFF_FFFF#));
      Put_U32 (Buf, Pos + 4, Unsigned_32 (Shift_Right (V, 32) and 16#FFFF_FFFF#));
   end Put_U64;

   procedure Finalize_ACPI_Checksum (Buf : in out FT.Bytes) is
      Sum : Unsigned_8 := 0;
   begin
      Buf (10) := 0;
      for I in Buf'Range loop
         Sum := Sum + Unsigned_8 (Buf (I));
      end loop;
      Buf (10) := FT.Byte (0 - Sum);
   end Finalize_ACPI_Checksum;

   procedure Test_IVRS_Valid_Dedup_And_IVMD is
      --  48-byte IVRS header + 24-byte legacy IVHD 0x10 + 40-byte ext IVHD 0x11
      --  (same MMIO base -> deduped to 0x11) + 32-byte IVMD 0x22 = 144 bytes.
      Buf : FT.Bytes (1 .. 144) := [others => 0];
      F   : IV.IVRS_Facts;
      use type IV.Parse_Status;
      use type IV.IVMD_Kind;
   begin
      Buf (1) := Character'Pos ('I');
      Buf (2) := Character'Pos ('V');
      Buf (3) := Character'Pos ('R');
      Buf (4) := Character'Pos ('S');
      Put_U32 (Buf, 5, 144);
      Buf (9) := 2; -- Revision 2
      --  IVinfo at offset 36 (1-based index 37):
      --  VAsize=48 (bits 21:15), PAsize=48 (bits 14:8), EFRSup=1 (bit 0).
      Put_U32 (Buf, 37, Shift_Left (48, 15) or Shift_Left (48, 8) or 1);

      --  Block 1 (offset 48 -> index 49): Legacy IVHD 0x10, len 24
      Buf (49) := IV.Block_IVHD_Legacy;
      Buf (50) := 16#30#;
      Put_U16 (Buf, 51, 24);
      Put_U16 (Buf, 53, 16#0002#); -- Device ID 00:00.2
      Put_U16 (Buf, 55, 16#0040#); -- Cap offset
      Put_U64 (Buf, 57, 16#FD20_0000#); -- 16 KiB aligned MMIO base
      Put_U16 (Buf, 65, 0);        -- Segment 0
      Put_U16 (Buf, 67, 16#0001#); -- IOMMU info

      --  Block 2 (offset 72 -> index 73): Extended IVHD 0x11, len 40 (same MMIO base)
      Buf (73) := IV.Block_IVHD_Ext11;
      Buf (74) := 16#30#;
      Put_U16 (Buf, 75, 40);
      Put_U16 (Buf, 77, 16#0002#);
      Put_U16 (Buf, 79, 16#0040#);
      Put_U64 (Buf, 81, 16#FD20_0000#);
      Put_U16 (Buf, 89, 0);
      Put_U16 (Buf, 91, 16#0001#);

      --  Block 3 (offset 112 -> index 113): IVMD range 0x22, len 32
      Buf (113) := IV.Block_IVMD_Range;
      Buf (114) := 16#07#; -- Unity + IR + IW
      Put_U16 (Buf, 115, 32);
      Put_U16 (Buf, 117, 16#00C0#); -- Start device
      Put_U16 (Buf, 119, 16#00C7#); -- End device (AuxData)
      Put_U64 (Buf, 129, 16#7F00_0000#); -- Start addr
      Put_U64 (Buf, 137, 16#0010_0000#); -- 1 MiB length

      Finalize_ACPI_Checksum (Buf);
      F := IV.Parse (Buf);

      Check (F.Status = IV.Accepted, "IVRS valid accepted");
      Check (F.VA_Bits = 48, "IVRS VA_Bits=48");
      Check (F.PA_Bits = 48, "IVRS PA_Bits=48");
      Check (F.EFR_Sup, "IVRS EFR_Sup=True");
      Check (F.Unit_Total = 1, "IVRS deduped 0x10+0x11 into 1 unit");
      Check (F.Units (1).Block_Type = IV.Block_IVHD_Ext11, "IVRS preferred ext 0x11 over 0x10");
      Check (F.Units (1).Extended_EFR, "IVRS unit has Extended_EFR");
      Check (F.Units (1).MMIO_Base = 16#FD20_0000#, "IVRS MMIO base");
      Check (F.Units (1).Device_ID = 16#0002#, "IVRS device ID");
      Check (F.Region_Total = 1, "IVRS parsed 1 IVMD");
      Check (F.Regions (1).Kind = IV.IVMD_Device_Range, "IVMD range kind");
      Check (F.Regions (1).Unity_Mapped and F.Regions (1).Readable and F.Regions (1).Writable,
             "IVMD unity/RW flags");
      Check (F.Regions (1).Device_ID = 16#00C0# and F.Regions (1).End_Device = 16#00C7#,
             "IVMD device range");
      Check (F.Regions (1).Start_Addr = 16#7F00_0000# and F.Regions (1).Length_Bytes = 16#0010_0000#,
             "IVMD address/length");

      --  Corrupt checksum -> Invalid_Header.
      Buf (10) := Buf (10) xor 1;
      F := IV.Parse (Buf);
      Check (F.Status = IV.Invalid_Header, "IVRS bad checksum rejected");
   end Test_IVRS_Valid_Dedup_And_IVMD;

   procedure Test_IVRS_Rejections is
      use type IV.Parse_Status;
      Short_Buf : constant FT.Bytes (1 .. 32) := [others => 0];
      F         : IV.IVRS_Facts;
   begin
      F := IV.Parse (Short_Buf);
      Check (F.Status = IV.Invalid_Header, "IVRS short table rejected");

      --  Valid header, no IVHD units -> No_IVHD_Units.
      declare
         Empty_IVRS : FT.Bytes (1 .. 48) := [others => 0];
      begin
         Empty_IVRS (1) := Character'Pos ('I');
         Empty_IVRS (2) := Character'Pos ('V');
         Empty_IVRS (3) := Character'Pos ('R');
         Empty_IVRS (4) := Character'Pos ('S');
         Put_U32 (Empty_IVRS, 5, 48);
         Finalize_ACPI_Checksum (Empty_IVRS);
         F := IV.Parse (Empty_IVRS);
         Check (F.Status = IV.No_IVHD_Units, "IVRS with zero IVHD rejected");
      end;

      --  Unaligned IVHD MMIO base -> Malformed_Block.
      declare
         Bad_Align : FT.Bytes (1 .. 72) := [others => 0];
      begin
         Bad_Align (1) := Character'Pos ('I');
         Bad_Align (2) := Character'Pos ('V');
         Bad_Align (3) := Character'Pos ('R');
         Bad_Align (4) := Character'Pos ('S');
         Put_U32 (Bad_Align, 5, 72);
         Bad_Align (49) := IV.Block_IVHD_Legacy;
         Put_U16 (Bad_Align, 51, 24);
         Put_U64 (Bad_Align, 57, 16#FD20_1000#); -- only 4 KiB aligned, not 16 KiB
         Finalize_ACPI_Checksum (Bad_Align);
         F := IV.Parse (Bad_Align);
         Check (F.Status = IV.Malformed_Block, "IVRS unaligned MMIO rejected");
      end;
   end Test_IVRS_Rejections;

   procedure Test_AMD_VI_Encoders_And_Decoders is
      DT_Base : constant Unsigned_64 := T.Encode_Device_Table_Base (16#0001_2000_0000#, 512);
      Ring_B  : constant Unsigned_64 := T.Encode_Ring_Base (16#0001_2020_0000#, 8);
      PT_DTE  : constant T.DTE_Words := T.Encode_DTE_Pass_Through (16#FFFE#);
      Blk_DTE : constant T.DTE_Words := T.Encode_DTE_Blocked (16#FFFD#);
      Tr_DTE  : constant T.DTE_Words := T.Encode_DTE_Translated (16#0002_0000_1000#, 16#0005#);
      PDE     : constant Unsigned_64 := T.Encode_IO_PDE (16#0002_0000_2000#, 3);
      PTE_RO  : constant Unsigned_64 := T.Encode_IO_PTE (16#0003_4567_8000#, True, False);
      PTE_RW  : constant Unsigned_64 := T.Encode_IO_PTE (16#0003_4567_8000#, True, True);
      CW      : constant T.Cmd_Words := T.Build_Completion_Wait (16#0001_2020_2000#, 42);
      IDTE    : constant T.Cmd_Words := T.Build_Invalidate_Devtab_Entry (16#0C00#);
      IIP     : constant T.Cmd_Words := T.Build_Invalidate_IOMMU_Pages (16#0005#);
      IALL    : constant T.Cmd_Words := T.Build_Invalidate_All;
      Evt_Lo  : constant Unsigned_64 :=
        Shift_Left (Unsigned_64 (T.Event_IO_Page_Fault), 60)
        or Shift_Left (16#0060#, 48) -- PR + RW (Write)
        or Shift_Left (16#0005#, 32)
        or 16#0C00#;
      Evt     : constant T.Decoded_Event := T.Decode_Event (Evt_Lo, 16#0000_1234_5000#);
   begin
      Check (DT_Base = 16#0001_2000_01FF#, "Encode_Device_Table_Base 512 pages");
      Check (Ring_B = 16#0800_0001_2020_0000#, "Encode_Ring_Base 256 entries");
      Check ((PT_DTE (0) and (T.DTE_V_Bit or T.DTE_TV_Bit or T.DTE_IR_Bit or T.DTE_IW_Bit)) =
               (T.DTE_V_Bit or T.DTE_TV_Bit or T.DTE_IR_Bit or T.DTE_IW_Bit),
             "Pass-through DTE bits");
      Check (PT_DTE (1) = 16#FFFE#, "Pass-through DTE DomainID");
      Check ((Blk_DTE (0) and (T.DTE_IR_Bit or T.DTE_IW_Bit)) = 0
             and (Blk_DTE (0) and (T.DTE_V_Bit or T.DTE_TV_Bit)) = (T.DTE_V_Bit or T.DTE_TV_Bit),
             "Blocked DTE bits");
      Check ((Tr_DTE (0) and T.Addr_Mask_52) = 16#0002_0000_1000#
             and Shift_Right (Tr_DTE (0), 9) mod 8 = 4
             and Tr_DTE (1) = 16#0005#,
             "Translated 4L DTE");
      Check ((PDE and T.Addr_Mask_52) = 16#0002_0000_2000#
             and Shift_Right (PDE, 9) mod 8 = 3
             and (PDE and T.PTE_PR_Bit) /= 0,
             "4L IO PDE level 3");
      Check ((PTE_RO and T.PTE_IR_Bit) /= 0 and (PTE_RO and T.PTE_IW_Bit) = 0, "IO PTE RO");
      Check ((PTE_RW and T.PTE_IR_Bit) /= 0 and (PTE_RW and T.PTE_IW_Bit) /= 0, "IO PTE RW");
      Check (Shift_Right (CW (0), 60) = Unsigned_64 (T.Cmd_Completion_Wait)
             and (CW (0) and 1) = 1
             and CW (1) = 42,
             "Completion Wait command");
      Check (Shift_Right (IDTE (0), 60) = Unsigned_64 (T.Cmd_Invalidate_Devtab_Entry)
             and (IDTE (0) and 16#FFFF#) = 16#0C00#,
             "Invalidate Devtab Entry command");
      Check (Shift_Right (IIP (0), 60) = Unsigned_64 (T.Cmd_Invalidate_IOMMU_Pages)
             and Shift_Right (IIP (0), 32) mod 65536 = 16#0005#
             and IIP (1) = 16#7FFF_FFFF_FFFF_F003#,
             "Invalidate IOMMU Pages flush-all command");
      Check (Shift_Right (IALL (0), 60) = Unsigned_64 (T.Cmd_Invalidate_All),
             "Invalidate All command");
      Check (Evt.Code = T.Event_IO_Page_Fault
             and Evt.Device_ID = 16#0C00#
             and Evt.Domain_ID = 16#0005#
             and Evt.Address = 16#0000_1234_5000#
             and Evt.Is_Write and Evt.Is_PR and not Evt.Is_NX,
             "Decode Event Log IO Page Fault");
   end Test_AMD_VI_Encoders_And_Decoders;
begin
   Test_IVRS_Valid_Dedup_And_IVMD;
   Test_IVRS_Rejections;
   Test_AMD_VI_Encoders_And_Decoders;
   Put_Line ("amd-vi:" & Natural'Image (Checks) & " checks," & Natural'Image (Failures) & " failures");
   if Failures /= 0 then
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end Main;
