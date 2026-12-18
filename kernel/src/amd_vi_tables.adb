------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure-SPARK AMD-Vi table, command, and event-log implementation.
------------------------------------------------------------------------------
pragma Ada_2022;

package body AMD_VI_Tables with SPARK_Mode is
   function Encode_Device_Table_Base
     (Table_Phys : Unsigned_64;
      Num_Pages  : Positive) return Unsigned_64 is
     (Table_Phys or Unsigned_64 (Num_Pages - 1));

   function Encode_Ring_Base
     (Ring_Phys    : Unsigned_64;
      Log2_Entries : Natural) return Unsigned_64 is
     (Ring_Phys or Shift_Left (Unsigned_64 (Log2_Entries), 56));

   function Encode_DTE_Pass_Through (Domain_ID : Unsigned_16) return DTE_Words is
     ([0 => DTE_V_Bit or DTE_TV_Bit or DTE_IR_Bit or DTE_IW_Bit,
       1 => Unsigned_64 (Domain_ID),
       2 => 0,
       3 => 0]);

   function Encode_DTE_Blocked (Domain_ID : Unsigned_16) return DTE_Words is
     ([0 => DTE_V_Bit or DTE_TV_Bit,
       1 => Unsigned_64 (Domain_ID),
       2 => 0,
       3 => 0]);

   function Encode_DTE_Translated
     (Root_PT_Phys : Unsigned_64;
      Domain_ID    : Unsigned_16) return DTE_Words is
     ([0 => DTE_V_Bit or DTE_TV_Bit
            or Shift_Left (DTE_Mode_4L, 9)
            or Root_PT_Phys
            or DTE_IR_Bit or DTE_IW_Bit,
       1 => Unsigned_64 (Domain_ID),
       2 => 0,
       3 => 0]);

   function Encode_IO_PDE
     (Next_Table_Phys : Unsigned_64;
      Next_Level      : Positive) return Unsigned_64 is
     (PTE_PR_Bit
      or Shift_Left (Unsigned_64 (Next_Level), 9)
      or Next_Table_Phys
      or PTE_IR_Bit or PTE_IW_Bit);

   function Encode_IO_PTE
     (Frame_Phys : Unsigned_64;
      Readable   : Boolean;
      Writable   : Boolean) return Unsigned_64 is
     (PTE_PR_Bit
      or Frame_Phys
      or (if Readable then PTE_IR_Bit else 0)
      or (if Writable then PTE_IW_Bit else 0));

   function Build_Completion_Wait
     (Store_Phys : Unsigned_64;
      Store_Val  : Unsigned_64) return Cmd_Words
   is
      --  DW0[0] = S (Store=1), DW0[31:3] = StoreAddr[31:3],
      --  DW1[19:0] = StoreAddr[51:32], DW1[31:28] = Op (0x01).
      DW0 : constant Unsigned_64 := (Store_Phys and 16#FFFF_FFF8#) or 1;
      DW1 : constant Unsigned_64 :=
        (Shift_Right (Store_Phys, 32) and 16#000F_FFFF#)
        or Shift_Left (Unsigned_64 (Cmd_Completion_Wait), 28);
   begin
      return [0 => DW0 or Shift_Left (DW1, 32), 1 => Store_Val];
   end Build_Completion_Wait;

   function Build_Invalidate_Devtab_Entry (Device_ID : Unsigned_16) return Cmd_Words is
     ([0 => Unsigned_64 (Device_ID)
            or Shift_Left (Unsigned_64 (Cmd_Invalidate_Devtab_Entry), 60),
       1 => 0]);

   function Build_Invalidate_IOMMU_Pages
     (Domain_ID : Unsigned_16;
      Address   : Unsigned_64 := 16#7FFF_FFFF_FFFF_F000#;
      Flush_All : Boolean := True) return Cmd_Words
   is
      --  Word 0: DW1[15:0] = DomainID, DW1[31:28] = Op (0x03).
      --  Word 1: Address[63:12] | PDE (bit 1) | S (bit 0).
      W0 : constant Unsigned_64 :=
        Shift_Left (Unsigned_64 (Domain_ID), 32)
        or Shift_Left (Unsigned_64 (Cmd_Invalidate_IOMMU_Pages), 60);
      W1 : constant Unsigned_64 :=
        (if Flush_All
         then 16#7FFF_FFFF_FFFF_F003# -- S=1, PDE=1, all addresses
         else (Address and 16#FFFF_FFFF_FFFF_F000#) or 16#02#);
   begin
      return [0 => W0, 1 => W1];
   end Build_Invalidate_IOMMU_Pages;

   function Build_Invalidate_All return Cmd_Words is
     ([0 => Shift_Left (Unsigned_64 (Cmd_Invalidate_All), 60), 1 => 0]);

   function Decode_Event (Lo, Hi : Unsigned_64) return Decoded_Event is
      Code   : constant Unsigned_8  := Unsigned_8 (Shift_Right (Lo, 60) and 16#0F#);
      Dev_ID : constant Unsigned_16 := Unsigned_16 (Lo and 16#FFFF#);
      Dom_ID : constant Unsigned_16 := Unsigned_16 (Shift_Right (Lo, 32) and 16#FFFF#);
      Flags  : constant Unsigned_16 := Unsigned_16 (Shift_Right (Lo, 48) and 16#0FFF#);
   begin
      return
        (Code      => Code,
         Device_ID => Dev_ID,
         Domain_ID => Dom_ID,
         Address   => Hi,
         Is_Write  => (Flags and 16#0020#) /= 0, -- RW bit 53 (Flags bit 5)
         Is_NX     => (Flags and 16#0010#) /= 0, -- NX bit 52
         Is_PR     => (Flags and 16#0040#) /= 0); -- PR bit 54
   end Decode_Event;
end AMD_VI_Tables;
