------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  High-throughput VT100/xterm-256color/truecolor terminal screen model with
--  O(1) ring-buffer scrollback, alternate screen, semantic OSC metadata
--  (OSC 7 CWD, OSC 8 hyperlinks, OSC 133 command blocks, OSC 52 clipboard),
--  and right-click token/path:line:col extraction for CuSSH.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with VT_Scanner; use VT_Scanner;
with VT_Parser;

package VT_Screen is

   Max_Cols         : constant := 256;
   Max_Rows         : constant := 128;
   Default_History  : constant := 4_096;  --  power of 2 for O(1) bitmask wrap
   History_Mask     : constant := Default_History - 1;

   Max_Title_Bytes  : constant := 256;
   Max_CWD_Bytes    : constant := 1_024;
   Max_Clip_Bytes   : constant := 1_536;
   Max_Hyperlinks   : constant := 256;
   Max_URI_Bytes    : constant := 512;

   --  Cell style flags (packed into Unsigned_16).
   Flag_Bold          : constant Unsigned_16 := 16#0001#;
   Flag_Dim           : constant Unsigned_16 := 16#0002#;
   Flag_Italic        : constant Unsigned_16 := 16#0004#;
   Flag_Underline     : constant Unsigned_16 := 16#0008#;
   Flag_Blink         : constant Unsigned_16 := 16#0010#;
   Flag_Inverse       : constant Unsigned_16 := 16#0020#;
   Flag_Hidden        : constant Unsigned_16 := 16#0040#;
   Flag_Strikethrough : constant Unsigned_16 := 16#0080#;
   Flag_Wide_Lead     : constant Unsigned_16 := 16#0100#;
   Flag_Wide_Trail    : constant Unsigned_16 := 16#0200#;

   --  Color encoding in Unsigned_32:
   --    High byte 0x00 = Default terminal FG/BG
   --    High byte 0x01 = 256-color palette index in low byte
   --    High byte 0xFF = 24-bit Truecolor (0xFF_RR_GG_BB)
   Color_Default : constant Unsigned_32 := 16#0000_0000#;

   function Indexed_Color (Index : Unsigned_8) return Unsigned_32 is
     (16#0100_0000# or Unsigned_32 (Index));

   function True_Color (R, G, B : Unsigned_8) return Unsigned_32 is
     (16#FF00_0000# or Shift_Left (Unsigned_32 (R), 16)
      or Shift_Left (Unsigned_32 (G), 8) or Unsigned_32 (B));

   --  Resolve any Color encoding to ARGB 0xFF_RR_GG_BB given theme defaults.
   function Resolve_Color
     (Encoded      : Unsigned_32;
      Default_ARGB : Unsigned_32) return Unsigned_32;

   --  16-byte cache-aligned cell (4 cells per 64-byte x86-64 cache line).
   type Cell is record
      Codepoint    : Unsigned_32 := 32;  --  ' '
      FG           : Unsigned_32 := Color_Default;
      BG           : Unsigned_32 := Color_Default;
      Flags        : Unsigned_16 := 0;
      Hyperlink_ID : Unsigned_16 := 0;
   end record;
   for Cell'Size use 128;

   type Cell_Row is array (0 .. Max_Cols - 1) of Cell;

   --  OSC 133 semantic prompt/command marker per line.
   type Semantic_Mark is (Mark_None, Mark_Prompt, Mark_Command, Mark_Output);

   type Row_Record is record
      Cells     : Cell_Row;
      --  High-water mark of populated cells in this row: O(1) Clear_Row sets
      --  Used_Cols := 0 instead of zeroing 4 KiB per newline on scroll!
      Used_Cols : Natural := 0;
      Fill_BG   : Unsigned_32 := Color_Default;
      Dirty     : Boolean := True;
      Wrapped   : Boolean := False;
      Mark      : Semantic_Mark := Mark_None;
   end record;

   type History_Ring is array (0 .. Default_History - 1) of Row_Record;
   type History_Ring_Access is access History_Ring;

   type Alt_Buffer is array (0 .. Max_Rows - 1) of Row_Record;
   type Alt_Buffer_Access is access Alt_Buffer;

   type Hyperlink_Entry is record
      URI : String (1 .. Max_URI_Bytes) := [others => ' '];
      Len : Natural range 0 .. Max_URI_Bytes := 0;
   end record;
   type Hyperlink_Table is array (1 .. Max_Hyperlinks) of Hyperlink_Entry;
   type Hyperlink_Table_Access is access Hyperlink_Table;

   type Saved_Cursor is record
      Row          : Natural := 0;
      Col          : Natural := 0;
      FG           : Unsigned_32 := Color_Default;
      BG           : Unsigned_32 := Color_Default;
      Flags        : Unsigned_16 := 0;
      Pending_Wrap : Boolean := False;
      Origin_Mode  : Boolean := False;
   end record;

   type Mouse_Mode_Kind is (Mouse_Off, Mouse_X10, Mouse_Normal, Mouse_Button, Mouse_Any);

   type Screen is limited record
      Cols            : Positive := 80;
      Rows            : Positive := 24;
      Cursor_Row      : Natural := 0;
      Cursor_Col      : Natural := 0;
      Pending_Wrap    : Boolean := False;
      Cursor_Visible  : Boolean := True;
      Auto_Wrap       : Boolean := True;
      Origin_Mode     : Boolean := False;
      App_Cursor_Keys : Boolean := False;
      Bracketed_Paste : Boolean := False;
      Mouse_Mode      : Mouse_Mode_Kind := Mouse_Off;
      Mouse_SGR       : Boolean := False;

      --  Current pen style (pre-baked into Blank_Cell for fast bulk fills).
      FG              : Unsigned_32 := Color_Default;
      BG              : Unsigned_32 := Color_Default;
      Flags           : Unsigned_16 := 0;
      Active_Link     : Unsigned_16 := 0;

      --  Scroll region (0-based inclusive).
      Scroll_Top      : Natural := 0;
      Scroll_Bottom   : Natural := 23;

      --  Primary ring buffer (O(1) scroll: zero row memmoves!).
      Primary         : History_Ring_Access := null;
      Ring_Top        : Natural := 0;  --  ring index of viewport row 0
      Scrollback_Used : Natural := 0;  --  lines stored above Ring_Top
      View_Offset     : Natural := 0;  --  0 = live bottom, >0 = scrolled back

      --  Alternate screen buffer (?1049h / ?1049l for vim, htop, jj, less).
      Alt             : Alt_Buffer_Access := null;
      In_Alt_Screen   : Boolean := False;
      Saved_Primary   : Saved_Cursor;
      Saved_Alt       : Saved_Cursor;

      --  OSC metadata (CWD, title, hyperlinks, semantic exit status, clipboard).
      Title           : String (1 .. Max_Title_Bytes) := [others => ' '];
      Title_Len       : Natural range 0 .. Max_Title_Bytes := 0;
      Title_Gen       : Unsigned_64 := 0;

      CWD             : String (1 .. Max_CWD_Bytes) := [others => ' '];
      CWD_Len         : Natural range 0 .. Max_CWD_Bytes := 0;
      CWD_Gen         : Unsigned_64 := 0;

      Last_Exit_Code  : Integer := 0;
      Exit_Code_Gen   : Unsigned_64 := 0;

      Clip_Buf        : String (1 .. Max_Clip_Bytes) := [others => ' '];
      Clip_Len        : Natural range 0 .. Max_Clip_Bytes := 0;
      Clip_Gen        : Unsigned_64 := 0;

      Links           : Hyperlink_Table_Access := null;
      Next_Link_ID    : Unsigned_16 := 1;

      --  Embedded VT500 parser state.
      Parser          : VT_Parser.Parser_State;

      --  Pending terminal query replies (DA1/DA2/DSR/CPR) to send back to PTY/SSH.
      Reply_Buf       : String (1 .. 256) := [others => ' '];
      Reply_Len       : Natural range 0 .. 256 := 0;

      --  Statistics & dirty tracking.
      Any_Dirty       : Boolean := True;
      Bell_Count      : Unsigned_64 := 0;
   end record;

   procedure Initialize (S : in out Screen; Cols, Rows : Positive);
   procedure Resize (S : in out Screen; Cols, Rows : Positive);
   procedure Reset (S : in out Screen);

   --  Feed raw bytes from SSH / PTY into the AVX2 + jump-table VT500 engine.
   procedure Write (S : in out Screen; Data : Byte_Array);
   procedure Write_String (S : in out Screen; Text : String);

   --  Drain pending DA1 / DA2 / DSR / CPR responses to write back to the host.
   procedure Take_Reply
     (S       : in out Screen;
      Out_Str : out    String;
      Out_Len : out    Natural);

   --  Read visible cell at viewport (Row, Col), honoring View_Offset scrollback.
   function Cell_At (S : Screen; Row, Col : Natural) return Cell;

   --  Scroll viewport up (positive Delta) or down (negative Delta).
   procedure Scroll_View (S : in out Screen; Delta_Lines : Integer);
   procedure Snap_To_Bottom (S : in out Screen);

   --  Read metadata strings.
   function Current_Title (S : Screen) return String is
     (S.Title (1 .. S.Title_Len));
   function Current_CWD (S : Screen) return String is
     (S.CWD (1 .. S.CWD_Len));
   function Hyperlink_URI (S : Screen; ID : Unsigned_16) return String;

   --  CuSSH right-click / Ctrl+Hover token extractor: extracts the path-like
   --  token under viewport (Row, Col), peeling optional :line[:col] suffixes
   --  (e.g. "src/main.adb:42:10") or returning the exact OSC 8 hyperlink URI!
   type Extracted_Token is record
      Text        : String (1 .. Max_URI_Bytes) := [others => ' '];
      Len         : Natural range 0 .. Max_URI_Bytes := 0;
      Line_No     : Natural := 0;  --  0 if none
      Col_No      : Natural := 0;  --  0 if none
      Is_OSC8_URI : Boolean := False;
   end record;

   procedure Extract_Token_At
     (S      : Screen;
      Row    : Natural;
      Col    : Natural;
      Result : out Extracted_Token);

end VT_Screen;
