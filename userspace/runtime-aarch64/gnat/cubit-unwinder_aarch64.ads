------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  AArch64 libgcc unwinder support symbols for -nostdlib Ada links.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package CuBit.Unwinder_AArch64 with Preelaborate is

   --  libgcc's outline-atomic helpers (cas_8_4.o, swp_8_4.o) read this flag
   --  to pick LSE vs LL/SC (ldaxr/stlxr). Keep it zero so baseline ARMv8-A
   --  LL/SC runs everywhere without needing glibc/musl auxval init.
   Have_LSE_Atomics : constant Unsigned_8 := 0
     with Export, Convention => C, External_Name => "__aarch64_have_lse_atomics";

end CuBit.Unwinder_AArch64;
