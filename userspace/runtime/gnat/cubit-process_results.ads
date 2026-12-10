------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Child-side typed process result publication (called by generated
--  package Process_Result).
--
--  @description
--  Finds the launcher-owned result page in this process's launch-block ring
--  table (CuBit.Process_Result_Buffers.Ring_Index), maps it writable on first
--  use, and writes the canonical CCL source and signature identity into it.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Result_Signatures;

package CuBit.Process_Results is

   --  Write Canonical (already encoded for Expected) into the launcher's lent
   --  result page. Published is False if this process was launched without a
   --  result page or if Canonical is invalid / too long.
   procedure Publish
     (Expected  : CuBit.Result_Signatures.Identity;
      Canonical : String;
      Published : out Boolean);

   --  End this process cleanly with status 0 (after Publish).
   procedure Exit_Success with No_Return;

end CuBit.Process_Results;
