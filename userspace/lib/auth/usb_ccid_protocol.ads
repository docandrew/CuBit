------------------------------------------------------------------------------
--  CuBit Auth / USB CCID
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  System-only IPC protocol for USB Class 0x0B (CCID) hardware security key
--  bulk transport between hwkey.svc, devmgr, and xhci.drv (Slice C).
--
--  @description
--  xhci.drv never exposes raw USB access to user apps. devmgr mints a badged
--  copy of each live xhci.drv endpoint with CCID_Badge exclusively for the
--  System-domain hwkey.svc service. xhci.drv checks BOTH the unforgeable
--  CCID_Badge authorityTag AND kernel-stamped senderDomain = System_Domain.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package USB_CCID_Protocol with
   Pure,
   SPARK_Mode => On
is
   --  Unforgeable endpoint badge minted only by devmgr for hwkey.svc.
   --  ASCII "CCID" in the high 32 bits, disjoint from Block_Unit_Badges
   --  ("BLKU") and Write_Authority_Tag ("BLKW").
   CCID_Badge : constant Unsigned_64 := 16#4343_4944_0000_0001#;

   --  Maximum single CCID bulk transfer frame (one 4 KiB loaned page).
   Max_Frame_Bytes : constant := 4096;

   --  Fixed CTAPHID (FIDO2 USB HID Usage Page 0xF1D0) interrupt report size.
   FIDO_Report_Bytes : constant := 64;

   --  devmgr discovery opcode: returns a badged xhci.drv endpoint for the
   --  requested xHCI controller ordinal (words(0) = 0, 1, ...).
   Op_Devmgr_Get_CCID : constant Unsigned_32 := 16#5C01#;

   --  xhci.drv CCID bulk transport opcodes (require CCID_Badge + System_Domain).
   Op_CCID_Status   : constant Unsigned_32 := 16#5C10#;
   Op_CCID_Bulk_Out : constant Unsigned_32 := 16#5C11#;
   Op_CCID_Bulk_In  : constant Unsigned_32 := 16#5C12#;

   --  xhci.drv FIDO2/CTAPHID interrupt report opcodes (same System-only badge).
   Op_FIDO_Status   : constant Unsigned_32 := 16#5C20#;
   Op_FIDO_Out      : constant Unsigned_32 := 16#5C21#;
   Op_FIDO_In       : constant Unsigned_32 := 16#5C22#;

   Reply_OK    : constant Unsigned_32 := 16#F000#;
   Reply_Error : constant Unsigned_32 := 16#F001#;

   --  Error codes in words(0) of Reply_Error.
   Err_Unauthorized : constant Unsigned_64 := 1;
   Err_No_Device    : constant Unsigned_64 := 2;
   Err_Busy         : constant Unsigned_64 := 3;
   Err_Bad_Length   : constant Unsigned_64 := 4;
   Err_Bad_Loan     : constant Unsigned_64 := 5;
   Err_Transfer     : constant Unsigned_64 := 6;
end USB_CCID_Protocol;
