------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Memory barriers, spin-wait pause, and HVF-safe MMIO register access.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;

package CuBit.Barriers with Preelaborate, SPARK_Mode is

   procedure Full_Barrier
     with Inline, Global => null, Always_Terminates;
   procedure Read_Barrier
     with Inline, Global => null, Always_Terminates;
   procedure Write_Barrier
     with Inline, Global => null, Always_Terminates;
   procedure Compiler_Barrier
     with Inline, Global => null, Always_Terminates;
   procedure Pause
     with Inline, Global => null, Always_Terminates;

   --  Single-register, non-writeback MMIO accesses (required on AArch64
   --  under Apple Silicon HVF / KVM so Stage-2 Data Aborts always carry
   --  ESR_EL2.ISV = 1).
   function MMIO_Read8 (Addr : System.Address) return Unsigned_8
     with Inline, Global => null;
   procedure MMIO_Write8 (Addr : System.Address; Value : Unsigned_8)
     with Inline, Global => null, Always_Terminates;

   function MMIO_Read16 (Addr : System.Address) return Unsigned_16
     with Inline, Global => null;
   procedure MMIO_Write16 (Addr : System.Address; Value : Unsigned_16)
     with Inline, Global => null, Always_Terminates;

   function MMIO_Read32 (Addr : System.Address) return Unsigned_32
     with Inline, Global => null;
   procedure MMIO_Write32 (Addr : System.Address; Value : Unsigned_32)
     with Inline, Global => null, Always_Terminates;

   function MMIO_Read64 (Addr : System.Address) return Unsigned_64
     with Inline, Global => null;
   procedure MMIO_Write64 (Addr : System.Address; Value : Unsigned_64)
     with Inline, Global => null, Always_Terminates;

end CuBit.Barriers;
