------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Architecture-specific spin-wait pause and thread token for CuAlloc.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package CuAlloc_Arch with Pure, SPARK_Mode is

   procedure Pause
     with Inline, Global => null, Always_Terminates;

   procedure Get_Token (Me : out Unsigned_64)
     with Inline, Global => null;

end CuAlloc_Arch;
