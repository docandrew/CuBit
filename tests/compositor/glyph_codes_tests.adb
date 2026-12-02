--  tests/compositor: the code a character's glyph is drawn as
--  (Compositor_Glyph_Layout.Code_Of): printable ASCII and the Windows-1252
--  upper half keep their own, so a window title's em dash (16#97#) draws
--  its glyph, not '?'; controls and DEL are '?'.
--  SPDX-License-Identifier: GPL-3.0-or-later
with Ada.Text_IO;
with Compositor_Glyph_Layout;
procedure Glyph_Codes_Tests is
   package L renames Compositor_Glyph_Layout;
   Failures : Natural := 0;
   procedure Check (Ok : Boolean; What : String) is
   begin
      if not Ok then
         Failures := Failures + 1;
         Ada.Text_IO.Put_Line ("FAIL: " & What);
      end if;
   end Check;
begin
   Check (L.Code_Of ('A') = Character'Pos ('A'), "ASCII keeps its code");
   Check (L.Code_Of (' ') = Character'Pos (' '), "space keeps its code");
   Check (L.Code_Of (Character'Val (16#97#)) = 16#97#, "the em dash keeps its code");
   Check (L.Code_Of (Character'Val (16#E9#)) = 16#E9#, "e acute keeps its code");
   Check (L.Code_Of (Character'Val (16#FF#)) = 16#FF#, "the last code keeps its code");
   Check (L.Code_Of (Character'Val (16#7F#)) = L.Fallback_Code, "DEL is '?'");
   Check (L.Code_Of (Character'Val (0)) = L.Fallback_Code, "NUL is '?'");
   Check (L.Code_Of (ASCII.LF) = L.Fallback_Code, "a control is '?'");
   Ada.Text_IO.Put_Line (if Failures = 0 then "PASS: glyph codes" else "FAIL: glyph codes");
end Glyph_Codes_Tests;
