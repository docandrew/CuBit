------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Reusable 3D-beveled CuBit.UI Terminal widget backed by VT_Screen.
--
--  @description
--  Renders VT_Screen's cell grid inside a sunken CuBit viewport with a 3D
--  vertical scrollbar, batched span text drawing, block cursor, selection
--  highlight, OSC 8 hyperlink hover underline, and VT100/xterm key encoding.
--  Reusable by CuSSH, VMM guest console, and future native CLI tools.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Keys;
with CuBit.UI_Metrics;
with VT_Scanner;
with VT_Screen;

package CuBit.UI.Terminal is

   Scroll_Bar_Width : constant := CuBit.UI_Metrics.Glyph_Box;
   Padding_X        : constant := 6;
   Padding_Y        : constant := 4;
   Gutter_Width     : constant := 4;

   --  Default dark terminal palette (can be overridden per Zone/profile).
   Default_BG : constant Color := 16#151922#;
   Default_FG : constant Color := 16#E4E9F2#;
   Cursor_BG  : constant Color := 16#68B5FF#;
   Cursor_FG  : constant Color := 16#10141C#;
   Select_BG  : constant Color := 16#2C5282#;

   type Selection_Range is record
      Active    : Boolean := False;
      Start_Row : Natural := 0;
      Start_Col : Natural := 0;
      End_Row   : Natural := 0;
      End_Col   : Natural := 0;
   end record;

   function Cell_Width return Positive;
   function Cell_Height return Positive;

   --  Inner text area (excluding 3D frame and vertical scrollbar) and scrollbar rect.
   function Grid_Box (Box : Rect) return Rect;
   function Bar_Box (Box : Rect) return Rect;

   --  Compute (Cols, Rows) that fit cleanly inside Box.
   procedure Grid_Dimensions
     (Box  : Rect;
      Cols : out Positive;
      Rows : out Positive);

   --  Hit-test pixel coordinates (X, Y) into viewport (Row, Col).
   procedure Cell_At_Pixel
     (Box   : Rect;
      S     : VT_Screen.Screen;
      X, Y  : Integer;
      Row   : out Natural;
      Col   : out Natural;
      Valid : out Boolean);

   --  Draw the sunken 3D terminal viewport, batched cell runs, cursor,
   --  selection, optional hover highlight, and 3D vertical scrollbar.
   procedure Draw
     (C           : Canvas;
      Box         : Rect;
      Colors      : Theme;
      S           : VT_Screen.Screen;
      Focused     : Boolean;
      Selection   : Selection_Range := (others => <>);
      Hover_Link  : Unsigned_16 := 0;
      BG_Color    : Color := Default_BG;
      FG_Color    : Color := Default_FG);

   --  Encode a CuBit keypress + printable codepoint into VT100/xterm bytes
   --  ready to send over an SSH channel or PTY.
   procedure Encode_Key
     (Key       : CuBit.Keys.Key;
      Codepoint : Unsigned_32;
      Shift     : Boolean;
      Ctrl      : Boolean;
      Alt       : Boolean;
      App_Keys  : Boolean;
      Out_Buf   : out VT_Scanner.Byte_Array;
      Out_Len   : out Natural)
   with Pre => Out_Buf'Length >= 16;

   --  Extract selected text across rows into Out_Text (trimmed trailing spaces).
   procedure Extract_Selection
     (S         : VT_Screen.Screen;
      Selection : Selection_Range;
      Out_Text  : out String;
      Out_Len   : out Natural);

end CuBit.UI.Terminal;
