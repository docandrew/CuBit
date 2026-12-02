------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  <cubit/confinement.h>: what this process holds, for a program that
--  confines itself (WEB-006: Ladybird's helpers refuse to run with more
--  than they expect).
--
--  @description
--  cubit_confinement_read fills a struct cubit_confinement
--  (CuBit.Libc_Confinement_Views.View, proved) from the startup table the
--  libc loaded and from the filesystem service's access profile for this
--  process, asked afresh on every call. It fails rather than report a
--  partial view: no startup table, no filesystem profile (no "filesystem"
--  endpoint, or the service refused), or a profile it cannot carry.
--  Known limits (also in WEB-006): capabilities that arrive later over IPC
--  (introductions, channels) are not listed, and an endpoint is known by
--  its binding name and kind, not the service role behind it.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces.C;
with System;

package CuBit.Libc_Confinement is

   --  The outcomes (CUBIT_CONFINEMENT_* in <cubit/confinement.h>).
   type Outcome is (Malformed_Profile, No_Filesystem_Profile, No_Startup_Table, Read_Whole);
   for Outcome use
     (Malformed_Profile => -3, No_Filesystem_Profile => -2, No_Startup_Table => -1,
      Read_Whole => 0);

   --  Fills Into (a struct cubit_confinement); Outcome'Enum_Rep. On any
   --  outcome but Read_Whole, Into reports nothing held (both counts 0):
   --  the caller must treat it as unknown, never as empty.
   function Read (Into : System.Address) return Interfaces.C.int
   with Export, Convention => C, External_Name => "cubit_confinement_read";

end CuBit.Libc_Confinement;
