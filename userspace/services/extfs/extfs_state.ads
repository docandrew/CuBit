------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Static BSS volume table and directory scratch for extfs.svc (keeps large
--  structures out of _ada_main's stack frame).
------------------------------------------------------------------------------
pragma Ada_2022;
with Ext2;

package Extfs_State is
   Max_Mounts : constant := 16;
   type Mount_Slot is range 1 .. Max_Mounts;

   Volumes     : array (Mount_Slot) of Ext2.Filesystem;
   Dir_Records : Ext2.Listed_Records;
end Extfs_State;
