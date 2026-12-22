------------------------------------------------------------------------------
--  CuBit Desktop
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure host-testable Trust Zone Desktop path canonicalization, traversal
--  guard, file-type -> CVIF Stock_Icons mapping, and default file handler
--  routing for CuBit Desktop Icons.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.UI.Icon_Catalogs;
with Desktop_Icons;

package Desktop_Icon_Types is
   package IC renames CuBit.UI.Icon_Catalogs;

   --  Validate that Name is a single safe directory entry name (no '/', '\',
   --  NUL, ".", "..", or empty string).
   function Valid_Entry_Name (Name : String) return Boolean;

   --  Validate that Zone_Slug is a safe lowercase/alphanumeric Trust Zone slug.
   function Valid_Zone_Slug (Slug : String) return Boolean;

   --  Build "@system/zones/<slug>/Desktop" (or empty on invalid slug).
   function Zone_Desktop_Dir (Slug : String) return String;

   --  Build "<desktop_dir>/<name>" if and only if Entry_Name is strictly a
   --  single safe child name inside Desktop_Dir (fails closed to "" on any
   --  traversal attempt).
   function Safe_Child_Path (Desktop_Dir, Entry_Name : String) return String;

   --  Map a Desktop_Icons.Icon_ID (from Desktop_Launch) to the matching CVIF
   --  Stock_Icons.Icon_Ref for unified 32/48/64 px vector rendering.
   function Stock_Ref_For_App (Icon : Desktop_Icons.Icon_ID; Program : String := "") return IC.Icon_Ref;

   --  Map a file name (by case-insensitive extension) or directory to its
   --  CVIF Stock_Icons.Icon_Ref.
   function Stock_Ref_For_File (Name : String; Is_Folder : Boolean) return IC.Icon_Ref;

   --  Map a volume locator ("@usb:0", "@cd:0/", "@nvme:1/", etc.) to its
   --  CVIF Stock_Icons.Icon_Ref.
   function Stock_Ref_For_Volume (Locator : String) return IC.Icon_Ref;

   --  Default CuBit application to open a desktop file/folder/volume.
   function Default_Handler_For_File (Name : String; Is_Folder : Boolean) return String;
end Desktop_Icon_Types;
