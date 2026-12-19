------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Implementation of SPARK-proved "@home" locator canonicalization (CTX-003.1).
------------------------------------------------------------------------------
pragma Ada_2022;

package body Fs_Home_Alias with SPARK_Mode is

   procedure Expand_Home_Path
     (Path      : String;
      Home_Root : String;
      Is_System : Boolean;
      Out_Buf   : out String;
      Out_Len   : out Natural;
      OK        : out Boolean)
   is
      Suffix_Len : Natural;
   begin
      Out_Buf := [others => ' '];
      Out_Len := 0;
      OK := False;

      if not Is_Home_Path (Path) then
         if Path'Length > Out_Buf'Length then
            return;
         end if;
         if Path'Length > 0 then
            Out_Buf (1 .. Path'Length) := Path;
         end if;
         Out_Len := Path'Length;
         OK := True;
         return;
      end if;

      if Fs_Path_Checks.Has_Traversal (Path) then
         return;
      end if;

      --  Path is either "@home" (length 5) or "@home/<rest>" (length >= 6).
      Suffix_Len := Path'Length - Home_Prefix'Length;

      declare
         Effective_Root : constant String :=
           (if Is_System then System_Root else Home_Root);
      begin
         if not Valid_Home_Root (Effective_Root) then
            return;
         end if;

         if Effective_Root'Length > Out_Buf'Length
           or else Suffix_Len > Out_Buf'Length - Effective_Root'Length
         then
            return;
         end if;

         Out_Buf (1 .. Effective_Root'Length) := Effective_Root;
         if Suffix_Len > 0 then
            Out_Buf (Effective_Root'Length + 1 .. Effective_Root'Length + Suffix_Len) :=
              Path (Path'First + Home_Prefix'Length .. Path'Last);
         end if;

         declare
            Total : constant Natural := Effective_Root'Length + Suffix_Len;
         begin
            if Is_Home_Path (Out_Buf (1 .. Total))
              or else Fs_Path_Checks.Has_Traversal (Out_Buf (1 .. Total))
            then
               Out_Buf := [others => ' '];
               return;
            end if;
            Out_Len := Total;
            OK := True;
         end;
      end;
   end Expand_Home_Path;

end Fs_Home_Alias;
