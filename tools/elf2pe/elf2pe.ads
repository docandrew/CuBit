------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  Root package for the SPARK-proved ELF64-PIE to PE32+ (UEFI) converter.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces;

package ELF2PE with SPARK_Mode, Pure is
   subtype Byte is Interfaces.Unsigned_8;
   type Byte_Array is array (Natural range <>) of Byte;
end ELF2PE;
