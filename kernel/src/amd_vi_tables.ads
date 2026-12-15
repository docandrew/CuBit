------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure-SPARK AMD-Vi (I/O Virtualization Technology, Spec rev 3.09)
--  hardware register offsets, 32-byte Device Table Entry (DTE) encoder,
--  4-level AMD v1 I/O page-table PDE/PTE encoder, 16-byte Command Buffer
--  packet builders, and 16-byte Event Log decoder.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package AMD_VI_Tables with SPARK_Mode, Pure is
   ---------------------------------------------------------------------------
   --  AMD-Vi MMIO Register Offsets (16 KiB aperture, Spec Table 72)
   ---------------------------------------------------------------------------
   Reg_Device_Table_Base : constant Unsigned_64 := 16#0000#;
   Reg_Cmd_Buf_Base      : constant Unsigned_64 := 16#0008#;
   Reg_Event_Log_Base    : constant Unsigned_64 := 16#0010#;
   Reg_Control           : constant Unsigned_64 := 16#0018#;
   Reg_Exclusion_Base    : constant Unsigned_64 := 16#0020#;
   Reg_Exclusion_Limit   : constant Unsigned_64 := 16#0028#;
   Reg_Ext_Feature       : constant Unsigned_64 := 16#0030#;
   Reg_Cmd_Buf_Head      : constant Unsigned_64 := 16#2000#;
   Reg_Cmd_Buf_Tail      : constant Unsigned_64 := 16#2008#;
   Reg_Event_Log_Head    : constant Unsigned_64 := 16#2010#;
   Reg_Event_Log_Tail    : constant Unsigned_64 := 16#2018#;
   Reg_Status            : constant Unsigned_64 := 16#2020#;

   --  MMIO Control register bits (Offset 0x0018).
   Ctrl_IOMMU_En         : constant Unsigned_64 := 2 ** 0;
   Ctrl_HT_Tun_En        : constant Unsigned_64 := 2 ** 1;
   Ctrl_Event_Log_En     : constant Unsigned_64 := 2 ** 2;
   Ctrl_Event_Int_En     : constant Unsigned_64 := 2 ** 3;
   Ctrl_Com_Wait_Int_En  : constant Unsigned_64 := 2 ** 4;
   Ctrl_Pass_PW          : constant Unsigned_64 := 2 ** 8;
   Ctrl_Res_Pass_PW      : constant Unsigned_64 := 2 ** 9;
   Ctrl_Coherent         : constant Unsigned_64 := 2 ** 10;
   Ctrl_Isoc             : constant Unsigned_64 := 2 ** 11;
   Ctrl_Cmd_Buf_En       : constant Unsigned_64 := 2 ** 12;

   --  MMIO Status register bits (Offset 0x2020).
   Status_Event_Overflow : constant Unsigned_64 := 2 ** 0;
   Status_Event_Log_Int  : constant Unsigned_64 := 2 ** 1;
   Status_Com_Wait_Int   : constant Unsigned_64 := 2 ** 2;
   Status_Event_Log_Run  : constant Unsigned_64 := 2 ** 3;
   Status_Cmd_Buf_Run    : constant Unsigned_64 := 2 ** 4;

   Page_Bytes            : constant Unsigned_64 := 4_096;
   Addr_Mask_52          : constant Unsigned_64 := 16#000F_FFFF_FFFF_F000#;

   --  Encode Device Table Base Register (Spec 3.09 Section 3.3.1):
   --  DevTabBase[51:12] | Size[8:0] where Size = (Table_Bytes / 4096) - 1.
   function Encode_Device_Table_Base
     (Table_Phys : Unsigned_64;
      Num_Pages  : Positive) return Unsigned_64
     with Pre  => (Table_Phys and not Addr_Mask_52) = 0
                  and then Num_Pages <= 512,
          Post => (Encode_Device_Table_Base'Result and Addr_Mask_52) = Table_Phys;

   --  Encode Command Buffer / Event Log Base Register (Spec 3.09 Section 3.3.2/3):
   --  ComBase[51:12] | ComLen[59:56] where ComLen = log2(Entry_Count), 8 = 256 entries (4 KiB).
   function Encode_Ring_Base
     (Ring_Phys   : Unsigned_64;
      Log2_Entries : Natural) return Unsigned_64
     with Pre  => (Ring_Phys and not Addr_Mask_52) = 0
                  and then Log2_Entries in 8 .. 15,
          Post => (Encode_Ring_Base'Result and Addr_Mask_52) = Ring_Phys;

   ---------------------------------------------------------------------------
   --  32-byte Device Table Entry (DTE) (Spec 3.09 Section 2.2.2.1)
   ---------------------------------------------------------------------------
   DTE_Bytes : constant := 32;
   type DTE_Words is array (0 .. 3) of Unsigned_64;

   DTE_V_Bit   : constant Unsigned_64 := 2 ** 0;
   DTE_TV_Bit  : constant Unsigned_64 := 2 ** 1;
   DTE_IR_Bit  : constant Unsigned_64 := 2 ** 61;
   DTE_IW_Bit  : constant Unsigned_64 := 2 ** 62;
   DTE_Mode_4L : constant Unsigned_64 := 4; -- 4-level 48-bit AMD v1 I/O page table

   --  Pass-through DTE (V=1, TV=1, Mode=0, IR=1, IW=1): DMA passes untranslated
   --  (used for UEFI GOP / AMD iGPU scanout and xHCI handoff).
   function Encode_DTE_Pass_Through (Domain_ID : Unsigned_16) return DTE_Words
     with Post => (Encode_DTE_Pass_Through'Result (0) and (DTE_V_Bit or DTE_TV_Bit)) =
                    (DTE_V_Bit or DTE_TV_Bit)
                  and then (Encode_DTE_Pass_Through'Result (0) and (DTE_IR_Bit or DTE_IW_Bit)) =
                    (DTE_IR_Bit or DTE_IW_Bit)
                  and then Unsigned_16 (Encode_DTE_Pass_Through'Result (1) and 16#FFFF#) = Domain_ID;

   --  Blocked DTE (V=1, TV=1, Mode=0, IR=0, IW=0): all DMA from this device faults.
   function Encode_DTE_Blocked (Domain_ID : Unsigned_16) return DTE_Words
     with Post => (Encode_DTE_Blocked'Result (0) and (DTE_IR_Bit or DTE_IW_Bit)) = 0;

   --  4-level translated DTE pointing to Root_PT_Phys.
   function Encode_DTE_Translated
     (Root_PT_Phys : Unsigned_64;
      Domain_ID    : Unsigned_16) return DTE_Words
     with Pre  => (Root_PT_Phys and not Addr_Mask_52) = 0,
          Post => (Encode_DTE_Translated'Result (0) and Addr_Mask_52) = Root_PT_Phys
                  and then Unsigned_16 (Encode_DTE_Translated'Result (1) and 16#FFFF#) = Domain_ID;

   ---------------------------------------------------------------------------
   --  AMD v1 4-level I/O Page Table PDE / PTE (Spec 3.09 Section 2.2.3)
   ---------------------------------------------------------------------------
   PTE_PR_Bit : constant Unsigned_64 := 2 ** 0;
   PTE_IR_Bit : constant Unsigned_64 := 2 ** 61;
   PTE_IW_Bit : constant Unsigned_64 := 2 ** 62;

   function Encode_IO_PDE
     (Next_Table_Phys : Unsigned_64;
      Next_Level      : Positive) return Unsigned_64
     with Pre  => (Next_Table_Phys and not Addr_Mask_52) = 0
                  and then Next_Level in 1 .. 3,
          Post => (Encode_IO_PDE'Result and Addr_Mask_52) = Next_Table_Phys
                  and then (Encode_IO_PDE'Result and PTE_PR_Bit) /= 0;

   function Encode_IO_PTE
     (Frame_Phys : Unsigned_64;
      Readable   : Boolean;
      Writable   : Boolean) return Unsigned_64
     with Pre  => (Frame_Phys and not Addr_Mask_52) = 0,
          Post => (Encode_IO_PTE'Result and Addr_Mask_52) = Frame_Phys
                  and then (Encode_IO_PTE'Result and PTE_PR_Bit) /= 0;

   ---------------------------------------------------------------------------
   --  16-byte Command Buffer Packets (Spec 3.09 Section 2.4)
   ---------------------------------------------------------------------------
   Cmd_Bytes : constant := 16;
   type Cmd_Words is array (0 .. 1) of Unsigned_64;

   Cmd_Completion_Wait           : constant Unsigned_8 := 16#01#;
   Cmd_Invalidate_Devtab_Entry   : constant Unsigned_8 := 16#02#;
   Cmd_Invalidate_IOMMU_Pages    : constant Unsigned_8 := 16#03#;
   Cmd_Invalidate_All            : constant Unsigned_8 := 16#08#;

   function Build_Completion_Wait
     (Store_Phys : Unsigned_64;
      Store_Val  : Unsigned_64) return Cmd_Words
     with Pre => Store_Phys mod 8 = 0 and then Store_Phys < 2 ** 52;

   function Build_Invalidate_Devtab_Entry (Device_ID : Unsigned_16) return Cmd_Words;

   function Build_Invalidate_IOMMU_Pages
     (Domain_ID : Unsigned_16;
      Address   : Unsigned_64 := 16#7FFF_FFFF_FFFF_F000#;
      Flush_All : Boolean := True) return Cmd_Words;

   function Build_Invalidate_All return Cmd_Words;

   ---------------------------------------------------------------------------
   --  16-byte Event Log Entry Decoder (Spec 3.09 Section 2.5)
   ---------------------------------------------------------------------------
   Event_Bytes : constant := 16;

   Event_Illegal_Dev_Table_Entry : constant Unsigned_8 := 16#01#;
   Event_IO_Page_Fault           : constant Unsigned_8 := 16#02#;
   Event_Dev_Tab_HW_Error        : constant Unsigned_8 := 16#03#;
   Event_Page_Tab_HW_Error       : constant Unsigned_8 := 16#04#;
   Event_Illegal_Command         : constant Unsigned_8 := 16#05#;

   type Decoded_Event is record
      Code      : Unsigned_8  := 0;
      Device_ID : Unsigned_16 := 0;
      Domain_ID : Unsigned_16 := 0;
      Address   : Unsigned_64 := 0;
      Is_Write  : Boolean     := False;
      Is_NX     : Boolean     := False;
      Is_PR     : Boolean     := False;
   end record;

   function Decode_Event (Lo, Hi : Unsigned_64) return Decoded_Event;
end AMD_VI_Tables;
