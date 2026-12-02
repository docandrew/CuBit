------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  This process's typed parameter value, from its launch block: the part
--  of CuBit.Launch_Parameters that needs nothing but the block, so the libc
--  (cubit_launch_parameters, C programs) links it too.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Parameter_Sections;
with CuBit.Parameter_Signatures;

package CuBit.Launch_Parameter_Values is

   --  As CuBit.Launch_Parameters.Outcome, less the binding's own verdict.
   type Outcome is (Found, No_Launch_Block, No_Parameters, Malformed_Section, Other_Signature);

   procedure Get
     (Expected : CuBit.Parameter_Signatures.Identity;
      Value    : out String;
      Length   : out Natural;
      Result   : out Outcome)
   with Pre  => Value'First = 1 and then Value'Length = CuBit.Parameter_Sections.Maximum_Value_Bytes,
        Post => Length <= Value'Length and then (if Result /= Found then Length = 0);

end CuBit.Launch_Parameter_Values;
