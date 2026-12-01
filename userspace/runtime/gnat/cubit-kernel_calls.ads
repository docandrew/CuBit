------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  The system-call instruction, for code without an Ada run-time library
--  (the libc's Ada, docs/c-removal.md).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Kernel_ABI;

package CuBit.Kernel_Calls with Preelaborate is

   --  System call Number with up to seven arguments (A6 in R12: REPLY_RECV's
   --  flags); what RAX holds after.
   function Call
     (Number : CuBit.Kernel_ABI.System_Call;
      A0, A1, A2, A3, A4, A5, A6 : Unsigned_64 := 0) return Unsigned_64
   with Inline;

end CuBit.Kernel_Calls;
