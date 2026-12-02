------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  A C program's typed parameters (docs/ccl-launch-parameters.md):
--  cubit_launch_parameters (<cubit/parameters.h>) gives the canonical CCL
--  source of the value its launcher passed, checked against the identity
--  of the signature the program was built with (ccl-manifest --c-output
--  emits it), as CuBit.Launch_Parameters does for Ada programs.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces.C;
with System;

package CuBit.Libc_Parameters is

   --  Copies the value into Value (Maximum bytes, not terminated) and
   --  returns its length, or a negative CUBIT_PARAMETERS_* outcome.
   function Launch_Parameters
     (Identity : System.Address; Value : System.Address; Maximum : Interfaces.C.size_t)
      return Interfaces.C.long
   with Export, Convention => C, External_Name => "cubit_launch_parameters";

end CuBit.Libc_Parameters;
