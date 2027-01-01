------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Static BSS volume table and directory scratch for fat32.svc (keeps large
--  structures out of _ada_main's stack frame).
------------------------------------------------------------------------------
pragma Ada_2022;
with Fat32;

package Fat32_State is
   Max_Mounts : constant := 16;
   type Mount_Slot is range 1 .. Max_Mounts;

   Volumes     : array (Mount_Slot) of Fat32.Volume;
   Dir_Records : Fat32.Listed_Records;
end Fat32_State;
