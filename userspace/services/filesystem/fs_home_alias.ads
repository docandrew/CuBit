------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  SPARK-proved native "@home" / "@home/..." locator alias canonicalization
--  for filesystem.svc (CTX-003.1).
--
--  @description
--  Expands leading "@home" / "@home/<subpath>" against the caller's active
--  Trust Domain home root BEFORE ACL, Domain Ceiling, and Volume_Lists
--  checks:
--    * Non-"@home" paths (including "@home2/..." or "@system/...") pass
--      through unchanged.
--    * System_Domain expands "@home" -> "@system" and "@home/x" -> "@system/x".
--    * Any non-System Trust Domain with a valid configured Home_Root (e.g.
--      "@system/zones/home", "@system/zones/work") expands "@home" -> Home_Root
--      and "@home/x" -> Home_Root & "/x".
--    * Zero-storage Trust Domains (empty or invalid Home_Root) ALWAYS fail
--      closed (OK = False).
--    * Traversal ("..") components in "@home/..." ALWAYS fail closed.
--    * Overflow beyond Out_Buf'Length ALWAYS fails closed (never truncates).
--    * Canonicalized output NEVER starts with "@home" (no double expansion).
------------------------------------------------------------------------------
pragma Ada_2022;
with Fs_Path_Checks;

package Fs_Home_Alias with SPARK_Mode, Pure is

   Home_Prefix : constant String := "@home";
   System_Root : constant String := "@system";

   function Is_Home_Path (Path : String) return Boolean is
     (Path = Home_Prefix
      or else (Path'Length >= Home_Prefix'Length + 1
               and then Path (Path'First .. Path'First + Home_Prefix'Length - 1) = Home_Prefix
               and then Path (Path'First + Home_Prefix'Length) = '/'));

   function Valid_Home_Root (Root : String) return Boolean is
     (Root'Length >= 2
      and then Root (Root'First) = '@'
      and then Root (Root'Last) /= '/'
      and then not Is_Home_Path (Root)
      and then not Fs_Path_Checks.Has_Traversal (Root));

   procedure Expand_Home_Path
     (Path      : String;
      Home_Root : String;
      Is_System : Boolean;
      Out_Buf   : out String;
      Out_Len   : out Natural;
      OK        : out Boolean)
   with Pre  => Path'Last < Positive'Last
                and then Home_Root'Last < Positive'Last
                and then Out_Buf'First = 1
                and then Out_Buf'Last < Positive'Last,
        Post => Out_Len <= Out_Buf'Length
                and then (if not OK then Out_Len = 0)
                and then (if not Is_Home_Path (Path) and then Path'Length <= Out_Buf'Length then
                            OK and then Out_Len = Path'Length
                            and then Out_Buf (1 .. Out_Len) = Path)
                and then (if Is_Home_Path (Path) and then Fs_Path_Checks.Has_Traversal (Path) then
                            not OK)
                and then (if Is_Home_Path (Path)
                            and then not Is_System
                            and then not Valid_Home_Root (Home_Root)
                          then not OK)
                and then (if OK and then Is_Home_Path (Path) then
                            not Is_Home_Path (Out_Buf (1 .. Out_Len))
                            and then not Fs_Path_Checks.Has_Traversal (Out_Buf (1 .. Out_Len)));

end Fs_Home_Alias;
