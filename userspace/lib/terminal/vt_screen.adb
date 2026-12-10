------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body VT_Screen is

   --  Standard 256-color xterm palette (first 16 ANSI colors + 6x6x6 cube + 24 grays).
   ANSI_16 : constant array (Unsigned_8 range 0 .. 15) of Unsigned_32 :=
     [0  => 16#FF1C_1E24#,  --  Black
      1  => 16#FFCC_3E44#,  --  Red
      2  => 16#FF4E_A854#,  --  Green
      3  => 16#FFD4_A035#,  --  Yellow
      4  => 16#FF48_84D4#,  --  Blue
      5  => 16#FFA8_5EC4#,  --  Magenta
      6  => 16#FF3A_A8B8#,  --  Cyan
      7  => 16#FFD0_D4DC#,  --  White
      8  => 16#FF5A_606E#,  --  Bright Black
      9  => 16#FFFF_646A#,  --  Bright Red
      10 => 16#FF74_D67A#,  --  Bright Green
      11 => 16#FFFF_D45E#,  --  Bright Yellow
      12 => 16#FF70_AEFF#,  --  Bright Blue
      13 => 16#FFD4_8CF0#,  --  Bright Magenta
      14 => 16#FF62_D8E8#,  --  Bright Cyan
      15 => 16#FFFF_FFFF#]; --  Bright White

   Cube_Steps : constant array (0 .. 5) of Unsigned_8 := [0, 95, 135, 175, 215, 255];

   function Resolve_Color
     (Encoded      : Unsigned_32;
      Default_ARGB : Unsigned_32) return Unsigned_32
   is
      Tag : constant Unsigned_32 := Shift_Right (Encoded, 24);
   begin
      if Tag = 16#FF# then
         return Encoded;
      elsif Tag = 16#00# then
         return Default_ARGB;
      else
         declare
            Idx : constant Unsigned_8 := Unsigned_8 (Encoded and 16#FF#);
         begin
            if Idx < 16 then
               return ANSI_16 (Idx);
            elsif Idx < 232 then
               declare
                  C : constant Natural := Natural (Idx - 16);
                  R : constant Unsigned_8 := Cube_Steps (C / 36);
                  G : constant Unsigned_8 := Cube_Steps ((C / 6) mod 6);
                  B : constant Unsigned_8 := Cube_Steps (C mod 6);
               begin
                  return True_Color (R, G, B);
               end;
            else
               declare
                  Gray : constant Unsigned_8 := Unsigned_8 (8 + Natural (Idx - 232) * 10);
               begin
                  return True_Color (Gray, Gray, Gray);
               end;
            end if;
         end;
      end if;
   end Resolve_Color;

   function Blank_Cell (S : Screen) return Cell is
     ((Codepoint    => 32,
       FG           => S.FG,
       BG           => S.BG,
       Flags        => 0,
       Hyperlink_ID => 0))
   with Inline;

   function Row_Index (S : Screen; Viewport_Row : Natural) return Natural is
     ((S.Ring_Top + Viewport_Row) mod Default_History)
   with Inline;

   --  O(1) lazy row clear: zero memory writes to Cells on newline/scroll!
   procedure Clear_Row (R : in out Row_Record; Cols : Positive; Fill : Cell)
   with Inline is
      pragma Unreferenced (Cols);
   begin
      R.Used_Cols := 0;
      R.Fill_BG := Fill.BG;
      R.Dirty := True;
      R.Wrapped := False;
      R.Mark := Mark_None;
   end Clear_Row;

   procedure Materialize_Gap (R : in out Row_Record; Up_To : Natural)
   with Inline is
      Gap_Cell : constant Cell :=
        (Codepoint => 32, FG => Color_Default, BG => R.Fill_BG, Flags => 0, Hyperlink_ID => 0);
   begin
      if R.Used_Cols < Up_To then
         for C in R.Used_Cols .. Up_To - 1 loop
            R.Cells (C) := Gap_Cell;
         end loop;
         R.Used_Cols := Up_To;
      end if;
   end Materialize_Gap;

   procedure Clear_Active_Row (S : in out Screen; Row : Natural)
   with Inline is
      Fill : constant Cell := Blank_Cell (S);
   begin
      if S.In_Alt_Screen then
         Clear_Row (S.Alt (Row), S.Cols, Fill);
      else
         Clear_Row (S.Primary (Row_Index (S, Row)), S.Cols, Fill);
      end if;
   end Clear_Active_Row;

   procedure Clear_Active_Span (S : in out Screen; Row, From_Col, To_Col : Natural)
   with Inline is
      Fill : constant Cell := Blank_Cell (S);
      Last : constant Natural := Natural'Min (To_Col, S.Cols - 1);
   begin
      if From_Col > Last then
         return;
      end if;
      if S.In_Alt_Screen then
         if Last = S.Cols - 1 and then Fill.BG = S.Alt (Row).Fill_BG then
            if From_Col < S.Alt (Row).Used_Cols then
               S.Alt (Row).Used_Cols := From_Col;
            end if;
         else
            Materialize_Gap (S.Alt (Row), Last + 1);
            for C in From_Col .. Last loop
               S.Alt (Row).Cells (C) := Fill;
            end loop;
         end if;
         S.Alt (Row).Dirty := True;
      else
         declare
            RI : constant Natural := Row_Index (S, Row);
         begin
            if Last = S.Cols - 1 and then Fill.BG = S.Primary (RI).Fill_BG then
               if From_Col < S.Primary (RI).Used_Cols then
                  S.Primary (RI).Used_Cols := From_Col;
               end if;
            else
               Materialize_Gap (S.Primary (RI), Last + 1);
               for C in From_Col .. Last loop
                  S.Primary (RI).Cells (C) := Fill;
               end loop;
            end if;
            S.Primary (RI).Dirty := True;
         end;
      end if;
      S.Any_Dirty := True;
   end Clear_Active_Span;

   --  O(1) scroll up when scrolling the full primary viewport (zero row copies!).
   procedure Scroll_Up (S : in out Screen; Lines : Positive) is
      Fill : constant Cell := Blank_Cell (S);
      N    : constant Natural := Natural'Min (Lines, S.Scroll_Bottom - S.Scroll_Top + 1);
   begin
      if not S.In_Alt_Screen and then S.Scroll_Top = 0 and then S.Scroll_Bottom = S.Rows - 1 then
         --  Pure O(1) ring advance: ZERO row copies, ZERO blank-cell fills, ZERO 40-row dirty loop!
         for K in 1 .. N loop
            pragma Unreferenced (K);
            S.Ring_Top := (S.Ring_Top + 1) mod Default_History;
            if S.Scrollback_Used < Default_History - S.Rows then
               S.Scrollback_Used := S.Scrollback_Used + 1;
            end if;
            Clear_Row (S.Primary (Row_Index (S, S.Rows - 1)), S.Cols, Fill);
         end loop;
         S.Any_Dirty := True;
         return;
      end if;

      --  Sub-region or alternate-screen scroll.
      if S.In_Alt_Screen then
         for R in S.Scroll_Top .. S.Scroll_Bottom - N loop
            S.Alt (R).Cells (0 .. S.Cols - 1) := S.Alt (R + N).Cells (0 .. S.Cols - 1);
            S.Alt (R).Used_Cols := S.Alt (R + N).Used_Cols;
            S.Alt (R).Fill_BG := S.Alt (R + N).Fill_BG;
            S.Alt (R).Wrapped := S.Alt (R + N).Wrapped;
            S.Alt (R).Mark := S.Alt (R + N).Mark;
            S.Alt (R).Dirty := True;
         end loop;
         for R in S.Scroll_Bottom - N + 1 .. S.Scroll_Bottom loop
            Clear_Row (S.Alt (R), S.Cols, Fill);
         end loop;
      else
         for R in S.Scroll_Top .. S.Scroll_Bottom - N loop
            declare
               Dst : constant Natural := Row_Index (S, R);
               Src : constant Natural := Row_Index (S, R + N);
            begin
               S.Primary (Dst).Cells (0 .. S.Cols - 1) := S.Primary (Src).Cells (0 .. S.Cols - 1);
               S.Primary (Dst).Used_Cols := S.Primary (Src).Used_Cols;
               S.Primary (Dst).Fill_BG := S.Primary (Src).Fill_BG;
               S.Primary (Dst).Wrapped := S.Primary (Src).Wrapped;
               S.Primary (Dst).Mark := S.Primary (Src).Mark;
               S.Primary (Dst).Dirty := True;
            end;
         end loop;
         for R in S.Scroll_Bottom - N + 1 .. S.Scroll_Bottom loop
            Clear_Row (S.Primary (Row_Index (S, R)), S.Cols, Fill);
         end loop;
      end if;
      S.Any_Dirty := True;
   end Scroll_Up;

   procedure Scroll_Down (S : in out Screen; Lines : Positive) is
      Fill : constant Cell := Blank_Cell (S);
      N    : constant Natural := Natural'Min (Lines, S.Scroll_Bottom - S.Scroll_Top + 1);
   begin
      if S.In_Alt_Screen then
         for R in reverse S.Scroll_Top + N .. S.Scroll_Bottom loop
            S.Alt (R).Cells (0 .. S.Cols - 1) := S.Alt (R - N).Cells (0 .. S.Cols - 1);
            S.Alt (R).Used_Cols := S.Alt (R - N).Used_Cols;
            S.Alt (R).Fill_BG := S.Alt (R - N).Fill_BG;
            S.Alt (R).Wrapped := S.Alt (R - N).Wrapped;
            S.Alt (R).Mark := S.Alt (R - N).Mark;
            S.Alt (R).Dirty := True;
         end loop;
         for R in S.Scroll_Top .. S.Scroll_Top + N - 1 loop
            Clear_Row (S.Alt (R), S.Cols, Fill);
         end loop;
      else
         for R in reverse S.Scroll_Top + N .. S.Scroll_Bottom loop
            declare
               Dst : constant Natural := Row_Index (S, R);
               Src : constant Natural := Row_Index (S, R - N);
            begin
               S.Primary (Dst).Cells (0 .. S.Cols - 1) := S.Primary (Src).Cells (0 .. S.Cols - 1);
               S.Primary (Dst).Used_Cols := S.Primary (Src).Used_Cols;
               S.Primary (Dst).Fill_BG := S.Primary (Src).Fill_BG;
               S.Primary (Dst).Wrapped := S.Primary (Src).Wrapped;
               S.Primary (Dst).Mark := S.Primary (Src).Mark;
               S.Primary (Dst).Dirty := True;
            end;
         end loop;
         for R in S.Scroll_Top .. S.Scroll_Top + N - 1 loop
            Clear_Row (S.Primary (Row_Index (S, R)), S.Cols, Fill);
         end loop;
      end if;
      S.Any_Dirty := True;
   end Scroll_Down;

   procedure Line_Feed (S : in out Screen) with Inline is
   begin
      S.Pending_Wrap := False;
      if S.Cursor_Row = S.Scroll_Bottom then
         Scroll_Up (S, 1);
      elsif S.Cursor_Row + 1 < S.Rows then
         S.Cursor_Row := S.Cursor_Row + 1;
      end if;
   end Line_Feed;

   procedure Reverse_Index (S : in out Screen) is
   begin
      S.Pending_Wrap := False;
      if S.Cursor_Row = S.Scroll_Top then
         Scroll_Down (S, 1);
      elsif S.Cursor_Row > 0 then
         S.Cursor_Row := S.Cursor_Row - 1;
      end if;
   end Reverse_Index;

   --  HOT PATH: Bulk-blast a pure-printable ASCII run directly into rows with
   --  pre-baked style stamp and ONE dirty-mark per row!
   procedure Put_ASCII_Run
     (S    : in out Screen;
      Data : Byte_Array;
      From : Natural;
      Len  : Positive)
   is
      Pos       : Natural := From;
      Remaining : Natural := Len;
      Template  : constant Cell :=
        (Codepoint    => 32,
         FG           => S.FG,
         BG           => S.BG,
         Flags        => S.Flags,
         Hyperlink_ID => S.Active_Link);
      Chunk     : Natural;
   begin
      while Remaining > 0 loop
         if S.Pending_Wrap then
            if S.Auto_Wrap then
               if S.In_Alt_Screen then
                  S.Alt (S.Cursor_Row).Wrapped := True;
               else
                  S.Primary (Row_Index (S, S.Cursor_Row)).Wrapped := True;
               end if;
               S.Cursor_Col := 0;
               Line_Feed (S);
            else
               S.Pending_Wrap := False;
            end if;
         end if;

         Chunk := Natural'Min (Remaining, S.Cols - S.Cursor_Col);
         if S.In_Alt_Screen then
            declare
               Row_Ref : Row_Record renames S.Alt (S.Cursor_Row);
               Base_C  : constant Natural := S.Cursor_Col;
            begin
               if Base_C > Row_Ref.Used_Cols then
                  Materialize_Gap (Row_Ref, Base_C);
               end if;
               for K in 0 .. Chunk - 1 loop
                  Row_Ref.Cells (Base_C + K) :=
                    (Codepoint    => Unsigned_32 (Data (Pos + K)),
                     FG           => Template.FG,
                     BG           => Template.BG,
                     Flags        => Template.Flags,
                     Hyperlink_ID => Template.Hyperlink_ID);
               end loop;
               if Base_C + Chunk > Row_Ref.Used_Cols then
                  Row_Ref.Used_Cols := Base_C + Chunk;
               end if;
               Row_Ref.Dirty := True;
            end;
         else
            declare
               RI      : constant Natural := Row_Index (S, S.Cursor_Row);
               Row_Ref : Row_Record renames S.Primary (RI);
               Base_C  : constant Natural := S.Cursor_Col;
            begin
               if Base_C > Row_Ref.Used_Cols then
                  Materialize_Gap (Row_Ref, Base_C);
               end if;
               for K in 0 .. Chunk - 1 loop
                  Row_Ref.Cells (Base_C + K) :=
                    (Codepoint    => Unsigned_32 (Data (Pos + K)),
                     FG           => Template.FG,
                     BG           => Template.BG,
                     Flags        => Template.Flags,
                     Hyperlink_ID => Template.Hyperlink_ID);
               end loop;
               if Base_C + Chunk > Row_Ref.Used_Cols then
                  Row_Ref.Used_Cols := Base_C + Chunk;
               end if;
               Row_Ref.Dirty := True;
            end;
         end if;

         Pos := Pos + Chunk;
         Remaining := Remaining - Chunk;
         if S.Cursor_Col + Chunk >= S.Cols then
            S.Cursor_Col := S.Cols - 1;
            S.Pending_Wrap := True;
         else
            S.Cursor_Col := S.Cursor_Col + Chunk;
         end if;
      end loop;
      S.Any_Dirty := True;
   end Put_ASCII_Run;

   procedure Put_Codepoint (S : in out Screen; CP : Unsigned_32) is
   begin
      if S.Pending_Wrap then
         if S.Auto_Wrap then
            if S.In_Alt_Screen then
               S.Alt (S.Cursor_Row).Wrapped := True;
            else
               S.Primary (Row_Index (S, S.Cursor_Row)).Wrapped := True;
            end if;
            S.Cursor_Col := 0;
            Line_Feed (S);
         else
            S.Pending_Wrap := False;
         end if;
      end if;

      declare
         C : constant Cell :=
           (Codepoint    => CP,
            FG           => S.FG,
            BG           => S.BG,
            Flags        => S.Flags,
            Hyperlink_ID => S.Active_Link);
      begin
         if S.In_Alt_Screen then
            if S.Cursor_Col > S.Alt (S.Cursor_Row).Used_Cols then
               Materialize_Gap (S.Alt (S.Cursor_Row), S.Cursor_Col);
            end if;
            S.Alt (S.Cursor_Row).Cells (S.Cursor_Col) := C;
            if S.Cursor_Col + 1 > S.Alt (S.Cursor_Row).Used_Cols then
               S.Alt (S.Cursor_Row).Used_Cols := S.Cursor_Col + 1;
            end if;
            S.Alt (S.Cursor_Row).Dirty := True;
         else
            declare
               RI : constant Natural := Row_Index (S, S.Cursor_Row);
            begin
               if S.Cursor_Col > S.Primary (RI).Used_Cols then
                  Materialize_Gap (S.Primary (RI), S.Cursor_Col);
               end if;
               S.Primary (RI).Cells (S.Cursor_Col) := C;
               if S.Cursor_Col + 1 > S.Primary (RI).Used_Cols then
                  S.Primary (RI).Used_Cols := S.Cursor_Col + 1;
               end if;
               S.Primary (RI).Dirty := True;
            end;
         end if;
      end;

      if S.Cursor_Col + 1 >= S.Cols then
         S.Pending_Wrap := True;
      else
         S.Cursor_Col := S.Cursor_Col + 1;
      end if;
      S.Any_Dirty := True;
   end Put_Codepoint;

   procedure Handle_Execute (S : in out Screen; B : Unsigned_8) is
   begin
      case B is
         when 16#07# =>  --  BEL
            S.Bell_Count := S.Bell_Count + 1;
         when 16#08# =>  --  BS
            S.Pending_Wrap := False;
            if S.Cursor_Col > 0 then
               S.Cursor_Col := S.Cursor_Col - 1;
            end if;
         when 16#09# =>  --  HT (8-column tab stop)
            S.Pending_Wrap := False;
            declare
               Next_Tab : constant Natural := ((S.Cursor_Col / 8) + 1) * 8;
            begin
               S.Cursor_Col := Natural'Min (Next_Tab, S.Cols - 1);
            end;
         when 16#0A# | 16#0B# | 16#0C# =>  --  LF / VT / FF
            Line_Feed (S);
         when 16#0D# =>  --  CR
            S.Pending_Wrap := False;
            S.Cursor_Col := 0;
         when others =>
            null;
      end case;
   end Handle_Execute;

   procedure Save_Cursor_State (S : in out Screen) is
      Snap : constant Saved_Cursor :=
        (Row          => S.Cursor_Row,
         Col          => S.Cursor_Col,
         FG           => S.FG,
         BG           => S.BG,
         Flags        => S.Flags,
         Pending_Wrap => S.Pending_Wrap,
         Origin_Mode  => S.Origin_Mode);
   begin
      if S.In_Alt_Screen then
         S.Saved_Alt := Snap;
      else
         S.Saved_Primary := Snap;
      end if;
   end Save_Cursor_State;

   procedure Restore_Cursor_State (S : in out Screen) is
      Snap : constant Saved_Cursor :=
        (if S.In_Alt_Screen then S.Saved_Alt else S.Saved_Primary);
   begin
      S.Cursor_Row := Natural'Min (Snap.Row, S.Rows - 1);
      S.Cursor_Col := Natural'Min (Snap.Col, S.Cols - 1);
      S.FG := Snap.FG;
      S.BG := Snap.BG;
      S.Flags := Snap.Flags;
      S.Pending_Wrap := Snap.Pending_Wrap;
      S.Origin_Mode := Snap.Origin_Mode;
   end Restore_Cursor_State;

   procedure Handle_Esc
     (S             : in out Screen;
      Intermediates : VT_Parser.Intermediate_Array;
      Inter_Len     : VT_Parser.Intermediate_Count;
      Final         : Unsigned_8)
   is
      pragma Unreferenced (Intermediates);
   begin
      if Inter_Len = 0 then
         case Final is
            when Character'Pos ('7') => Save_Cursor_State (S);     --  DECSC
            when Character'Pos ('8') => Restore_Cursor_State (S);  --  DECRC
            when Character'Pos ('D') => Line_Feed (S);             --  IND
            when Character'Pos ('E') =>                            --  NEL
               S.Cursor_Col := 0;
               Line_Feed (S);
            when Character'Pos ('M') => Reverse_Index (S);         --  RI
            when Character'Pos ('c') => Reset (S);                 --  RIS
            when others => null;
         end case;
      end if;
   end Handle_Esc;

   function Param_Or
     (Params : VT_Parser.Param_Array;
      Len    : VT_Parser.Param_Count;
      Idx    : Natural;
      Def    : Natural) return Natural
   with Inline is
   begin
      if Idx >= Len or else Params (Idx) = 0 then
         return Def;
      end if;
      return Natural (Params (Idx));
   end Param_Or;

   procedure Apply_SGR
     (S           : in out Screen;
      Params      : VT_Parser.Param_Array;
      Is_Subparam : VT_Parser.Param_Flag_Array;
      Len         : VT_Parser.Param_Count)
   is
      pragma Unreferenced (Is_Subparam);
      I : Natural := 0;
      P : Unsigned_16;
   begin
      if Len = 0 then
         S.FG := Color_Default;
         S.BG := Color_Default;
         S.Flags := 0;
         return;
      end if;

      while I < Len loop
         P := Params (I);
         case P is
            when 0 =>
               S.FG := Color_Default;
               S.BG := Color_Default;
               S.Flags := 0;
            when 1 => S.Flags := S.Flags or Flag_Bold;
            when 2 => S.Flags := S.Flags or Flag_Dim;
            when 3 => S.Flags := S.Flags or Flag_Italic;
            when 4 => S.Flags := S.Flags or Flag_Underline;
            when 5 => S.Flags := S.Flags or Flag_Blink;
            when 7 => S.Flags := S.Flags or Flag_Inverse;
            when 8 => S.Flags := S.Flags or Flag_Hidden;
            when 9 => S.Flags := S.Flags or Flag_Strikethrough;
            when 21 | 22 => S.Flags := S.Flags and not (Flag_Bold or Flag_Dim);
            when 23 => S.Flags := S.Flags and not Flag_Italic;
            when 24 => S.Flags := S.Flags and not Flag_Underline;
            when 25 => S.Flags := S.Flags and not Flag_Blink;
            when 27 => S.Flags := S.Flags and not Flag_Inverse;
            when 28 => S.Flags := S.Flags and not Flag_Hidden;
            when 29 => S.Flags := S.Flags and not Flag_Strikethrough;
            when 30 .. 37 => S.FG := Indexed_Color (Unsigned_8 (P - 30));
            when 38 =>
               if I + 2 < Len and then Params (I + 1) = 5 then
                  S.FG := Indexed_Color (Unsigned_8 (Params (I + 2) and 16#FF#));
                  I := I + 2;
               elsif I + 4 < Len and then Params (I + 1) = 2 then
                  S.FG := True_Color
                    (Unsigned_8 (Params (I + 2) and 16#FF#),
                     Unsigned_8 (Params (I + 3) and 16#FF#),
                     Unsigned_8 (Params (I + 4) and 16#FF#));
                  I := I + 4;
               end if;
            when 39 => S.FG := Color_Default;
            when 40 .. 47 => S.BG := Indexed_Color (Unsigned_8 (P - 40));
            when 48 =>
               if I + 2 < Len and then Params (I + 1) = 5 then
                  S.BG := Indexed_Color (Unsigned_8 (Params (I + 2) and 16#FF#));
                  I := I + 2;
               elsif I + 4 < Len and then Params (I + 1) = 2 then
                  S.BG := True_Color
                    (Unsigned_8 (Params (I + 2) and 16#FF#),
                     Unsigned_8 (Params (I + 3) and 16#FF#),
                     Unsigned_8 (Params (I + 4) and 16#FF#));
                  I := I + 4;
               end if;
            when 49 => S.BG := Color_Default;
            when 90 .. 97 => S.FG := Indexed_Color (Unsigned_8 (P - 90 + 8));
            when 100 .. 107 => S.BG := Indexed_Color (Unsigned_8 (P - 100 + 8));
            when others => null;
         end case;
         I := I + 1;
      end loop;
   end Apply_SGR;

   procedure Set_Private_Mode (S : in out Screen; Mode : Unsigned_16; Enable : Boolean) is
   begin
      case Mode is
         when 1 => S.App_Cursor_Keys := Enable;
         when 6 =>
            S.Origin_Mode := Enable;
            S.Cursor_Row := (if Enable then S.Scroll_Top else 0);
            S.Cursor_Col := 0;
            S.Pending_Wrap := False;
         when 7 => S.Auto_Wrap := Enable;
         when 25 => S.Cursor_Visible := Enable;
         when 1000 => S.Mouse_Mode := (if Enable then Mouse_Normal else Mouse_Off);
         when 1002 => S.Mouse_Mode := (if Enable then Mouse_Button else Mouse_Off);
         when 1003 => S.Mouse_Mode := (if Enable then Mouse_Any else Mouse_Off);
         when 1006 => S.Mouse_SGR := Enable;
         when 1049 | 1047 | 47 =>
            if Enable and then not S.In_Alt_Screen then
               if Mode = 1049 then
                  Save_Cursor_State (S);
               end if;
               S.In_Alt_Screen := True;
               S.View_Offset := 0;
               for R in 0 .. S.Rows - 1 loop
                  Clear_Active_Row (S, R);
               end loop;
               S.Cursor_Row := 0;
               S.Cursor_Col := 0;
               S.Pending_Wrap := False;
            elsif not Enable and then S.In_Alt_Screen then
               S.In_Alt_Screen := False;
               if Mode = 1049 then
                  Restore_Cursor_State (S);
               end if;
               for R in 0 .. S.Rows - 1 loop
                  S.Primary (Row_Index (S, R)).Dirty := True;
               end loop;
               S.Any_Dirty := True;
            end if;
         when 2004 => S.Bracketed_Paste := Enable;
         when others => null;
      end case;
   end Set_Private_Mode;

   procedure Queue_Reply (S : in out Screen; Text : String) is
      Room : constant Natural := S.Reply_Buf'Length - S.Reply_Len;
      Take : constant Natural := Natural'Min (Text'Length, Room);
   begin
      if Take > 0 then
         S.Reply_Buf (S.Reply_Len + 1 .. S.Reply_Len + Take) :=
           Text (Text'First .. Text'First + Take - 1);
         S.Reply_Len := S.Reply_Len + Take;
      end if;
   end Queue_Reply;

   procedure Take_Reply
     (S       : in out Screen;
      Out_Str : out    String;
      Out_Len : out    Natural)
   is
      N : constant Natural := Natural'Min (S.Reply_Len, Out_Str'Length);
   begin
      Out_Str := [others => ' '];
      Out_Len := N;
      if N > 0 then
         Out_Str (Out_Str'First .. Out_Str'First + N - 1) := S.Reply_Buf (1 .. N);
         if N < S.Reply_Len then
            declare
               Rem_N : constant Natural := S.Reply_Len - N;
            begin
               S.Reply_Buf (1 .. Rem_N) := S.Reply_Buf (N + 1 .. S.Reply_Len);
               S.Reply_Len := Rem_N;
            end;
         else
            S.Reply_Len := 0;
         end if;
      end if;
   end Take_Reply;

   function Trim_Nat (V : Natural) return String is
      Img : constant String := Natural'Image (V);
   begin
      return Img (Img'First + 1 .. Img'Last);
   end Trim_Nat;

   procedure Handle_CSI
     (S              : in out Screen;
      Private_Marker : Unsigned_8;
      Params         : VT_Parser.Param_Array;
      Is_Subparam    : VT_Parser.Param_Flag_Array;
      Param_Len      : VT_Parser.Param_Count;
      Intermediates  : VT_Parser.Intermediate_Array;
      Inter_Len      : VT_Parser.Intermediate_Count;
      Final          : Unsigned_8)
   is
      pragma Unreferenced (Intermediates);
   begin
      if Inter_Len > 0 then
         return;
      end if;

      --  Private DEC modes (?h / ?l)
      if Private_Marker = Character'Pos ('?') then
         if Final = Character'Pos ('h') or else Final = Character'Pos ('l') then
            declare
               Enable : constant Boolean := (Final = Character'Pos ('h'));
            begin
               for I in 0 .. Param_Len - 1 loop
                  Set_Private_Mode (S, Params (I), Enable);
               end loop;
            end;
         end if;
         return;
      elsif Private_Marker = Character'Pos ('>') then
         --  DA2 (Secondary Device Attributes): CSI > c / CSI > 0 c
         if Final = Character'Pos ('c')
           and then (Param_Len = 0 or else Params (0) = 0)
         then
            Queue_Reply (S, ASCII.ESC & "[>0;10;1c");
         end if;
         return;
      elsif Private_Marker /= 0 then
         return;
      end if;

      case Final is
         when Character'Pos ('m') =>  --  SGR
            Apply_SGR (S, Params, Is_Subparam, Param_Len);

         when Character'Pos ('A') =>  --  CUU (cursor up)
            declare
               N   : constant Natural := Param_Or (Params, Param_Len, 0, 1);
               Top : constant Natural := (if S.Cursor_Row >= S.Scroll_Top then S.Scroll_Top else 0);
            begin
               S.Pending_Wrap := False;
               S.Cursor_Row := (if S.Cursor_Row >= Top + N then S.Cursor_Row - N else Top);
            end;

         when Character'Pos ('B') | Character'Pos ('e') =>  --  CUD / VPR
            declare
               N   : constant Natural := Param_Or (Params, Param_Len, 0, 1);
               Bot : constant Natural :=
                 (if S.Cursor_Row <= S.Scroll_Bottom then S.Scroll_Bottom else S.Rows - 1);
            begin
               S.Pending_Wrap := False;
               S.Cursor_Row := Natural'Min (S.Cursor_Row + N, Bot);
            end;

         when Character'Pos ('C') | Character'Pos ('a') =>  --  CUF / HPR
            declare
               N : constant Natural := Param_Or (Params, Param_Len, 0, 1);
            begin
               S.Pending_Wrap := False;
               S.Cursor_Col := Natural'Min (S.Cursor_Col + N, S.Cols - 1);
            end;

         when Character'Pos ('D') =>  --  CUB
            declare
               N : constant Natural := Param_Or (Params, Param_Len, 0, 1);
            begin
               S.Pending_Wrap := False;
               S.Cursor_Col := (if S.Cursor_Col >= N then S.Cursor_Col - N else 0);
            end;

         when Character'Pos ('E') =>  --  CNL
            declare
               N : constant Natural := Param_Or (Params, Param_Len, 0, 1);
            begin
               S.Pending_Wrap := False;
               S.Cursor_Row := Natural'Min (S.Cursor_Row + N, S.Rows - 1);
               S.Cursor_Col := 0;
            end;

         when Character'Pos ('F') =>  --  CPL
            declare
               N : constant Natural := Param_Or (Params, Param_Len, 0, 1);
            begin
               S.Pending_Wrap := False;
               S.Cursor_Row := (if S.Cursor_Row >= N then S.Cursor_Row - N else 0);
               S.Cursor_Col := 0;
            end;

         when Character'Pos ('G') | Character'Pos ('`') =>  --  CHA / HPA
            declare
               Col1 : constant Natural := Param_Or (Params, Param_Len, 0, 1);
            begin
               S.Pending_Wrap := False;
               S.Cursor_Col := Natural'Min (Col1 - 1, S.Cols - 1);
            end;

         when Character'Pos ('d') =>  --  VPA
            declare
               Row1 : constant Natural := Param_Or (Params, Param_Len, 0, 1);
            begin
               S.Pending_Wrap := False;
               S.Cursor_Row := Natural'Min (Row1 - 1, S.Rows - 1);
            end;

         when Character'Pos ('H') | Character'Pos ('f') =>  --  CUP / HVP
            declare
               Row1 : constant Natural := Param_Or (Params, Param_Len, 0, 1);
               Col1 : constant Natural := Param_Or (Params, Param_Len, 1, 1);
               Base : constant Natural := (if S.Origin_Mode then S.Scroll_Top else 0);
               MaxR : constant Natural := (if S.Origin_Mode then S.Scroll_Bottom else S.Rows - 1);
            begin
               S.Pending_Wrap := False;
               S.Cursor_Row := Natural'Min (Base + Row1 - 1, MaxR);
               S.Cursor_Col := Natural'Min (Col1 - 1, S.Cols - 1);
            end;

         when Character'Pos ('J') =>  --  ED (Erase in Display)
            declare
               Mode : constant Natural := (if Param_Len > 0 then Natural (Params (0)) else 0);
            begin
               case Mode is
                  when 0 =>
                     Clear_Active_Span (S, S.Cursor_Row, S.Cursor_Col, S.Cols - 1);
                     for R in S.Cursor_Row + 1 .. S.Rows - 1 loop
                        Clear_Active_Row (S, R);
                     end loop;
                  when 1 =>
                     for R in 0 .. S.Cursor_Row - 1 loop
                        Clear_Active_Row (S, R);
                     end loop;
                     Clear_Active_Span (S, S.Cursor_Row, 0, S.Cursor_Col);
                  when 2 =>
                     for R in 0 .. S.Rows - 1 loop
                        Clear_Active_Row (S, R);
                     end loop;
                  when 3 =>
                     S.Scrollback_Used := 0;
                     S.View_Offset := 0;
                  when others => null;
               end case;
               S.Any_Dirty := True;
            end;

         when Character'Pos ('K') =>  --  EL (Erase in Line)
            declare
               Mode : constant Natural := (if Param_Len > 0 then Natural (Params (0)) else 0);
            begin
               case Mode is
                  when 0 => Clear_Active_Span (S, S.Cursor_Row, S.Cursor_Col, S.Cols - 1);
                  when 1 => Clear_Active_Span (S, S.Cursor_Row, 0, S.Cursor_Col);
                  when 2 => Clear_Active_Row (S, S.Cursor_Row);
                  when others => null;
               end case;
            end;

         when Character'Pos ('X') =>  --  ECH (Erase Characters)
            declare
               N : constant Natural := Param_Or (Params, Param_Len, 0, 1);
            begin
               Clear_Active_Span (S, S.Cursor_Row, S.Cursor_Col, S.Cursor_Col + N - 1);
            end;

         when Character'Pos ('L') =>  --  IL (Insert Lines)
            if S.Cursor_Row in S.Scroll_Top .. S.Scroll_Bottom then
               declare
                  Old_Top : constant Natural := S.Scroll_Top;
                  N       : constant Positive := Positive (Param_Or (Params, Param_Len, 0, 1));
               begin
                  S.Scroll_Top := S.Cursor_Row;
                  Scroll_Down (S, N);
                  S.Scroll_Top := Old_Top;
               end;
            end if;

         when Character'Pos ('M') =>  --  DL (Delete Lines)
            if S.Cursor_Row in S.Scroll_Top .. S.Scroll_Bottom then
               declare
                  Old_Top : constant Natural := S.Scroll_Top;
                  N       : constant Positive := Positive (Param_Or (Params, Param_Len, 0, 1));
               begin
                  S.Scroll_Top := S.Cursor_Row;
                  Scroll_Up (S, N);
                  S.Scroll_Top := Old_Top;
               end;
            end if;

         when Character'Pos ('@') =>  --  ICH (Insert Blank Characters)
            declare
               N    : constant Natural := Natural'Min (Param_Or (Params, Param_Len, 0, 1), S.Cols - S.Cursor_Col);
               Fill : constant Cell := Blank_Cell (S);
            begin
               if N > 0 then
                  if S.In_Alt_Screen then
                     for C in reverse S.Cursor_Col + N .. S.Cols - 1 loop
                        S.Alt (S.Cursor_Row).Cells (C) := S.Alt (S.Cursor_Row).Cells (C - N);
                     end loop;
                     for C in S.Cursor_Col .. S.Cursor_Col + N - 1 loop
                        S.Alt (S.Cursor_Row).Cells (C) := Fill;
                     end loop;
                     S.Alt (S.Cursor_Row).Dirty := True;
                  else
                     declare
                        RI : constant Natural := Row_Index (S, S.Cursor_Row);
                     begin
                        for C in reverse S.Cursor_Col + N .. S.Cols - 1 loop
                           S.Primary (RI).Cells (C) := S.Primary (RI).Cells (C - N);
                        end loop;
                        for C in S.Cursor_Col .. S.Cursor_Col + N - 1 loop
                           S.Primary (RI).Cells (C) := Fill;
                        end loop;
                        S.Primary (RI).Dirty := True;
                     end;
                  end if;
                  S.Any_Dirty := True;
               end if;
            end;

         when Character'Pos ('P') =>  --  DCH (Delete Characters)
            declare
               N    : constant Natural := Natural'Min (Param_Or (Params, Param_Len, 0, 1), S.Cols - S.Cursor_Col);
               Fill : constant Cell := Blank_Cell (S);
            begin
               if N > 0 then
                  if S.In_Alt_Screen then
                     for C in S.Cursor_Col .. S.Cols - 1 - N loop
                        S.Alt (S.Cursor_Row).Cells (C) := S.Alt (S.Cursor_Row).Cells (C + N);
                     end loop;
                     for C in S.Cols - N .. S.Cols - 1 loop
                        S.Alt (S.Cursor_Row).Cells (C) := Fill;
                     end loop;
                     S.Alt (S.Cursor_Row).Dirty := True;
                  else
                     declare
                        RI : constant Natural := Row_Index (S, S.Cursor_Row);
                     begin
                        for C in S.Cursor_Col .. S.Cols - 1 - N loop
                           S.Primary (RI).Cells (C) := S.Primary (RI).Cells (C + N);
                        end loop;
                        for C in S.Cols - N .. S.Cols - 1 loop
                           S.Primary (RI).Cells (C) := Fill;
                        end loop;
                        S.Primary (RI).Dirty := True;
                     end;
                  end if;
                  S.Any_Dirty := True;
               end if;
            end;

         when Character'Pos ('S') =>  --  SU (Scroll Up)
            Scroll_Up (S, Positive (Param_Or (Params, Param_Len, 0, 1)));

         when Character'Pos ('T') =>  --  SD (Scroll Down)
            Scroll_Down (S, Positive (Param_Or (Params, Param_Len, 0, 1)));

         when Character'Pos ('r') =>  --  DECSTBM (Set Top and Bottom Margins)
            declare
               Top1 : constant Natural := Param_Or (Params, Param_Len, 0, 1);
               Bot1 : constant Natural := Param_Or (Params, Param_Len, 1, S.Rows);
               T    : constant Natural := Natural'Min (Top1 - 1, S.Rows - 1);
               B    : constant Natural := Natural'Min (Bot1 - 1, S.Rows - 1);
            begin
               if T < B then
                  S.Scroll_Top := T;
                  S.Scroll_Bottom := B;
                  S.Cursor_Row := (if S.Origin_Mode then T else 0);
                  S.Cursor_Col := 0;
                  S.Pending_Wrap := False;
               end if;
            end;

         when Character'Pos ('c') =>  --  DA1 (Primary Device Attributes)
            if Param_Len = 0 or else Params (0) = 0 then
               --  VT220 + ANSI color (accepted immediately by fish, zsh, neovim, tmux).
               Queue_Reply (S, ASCII.ESC & "[?62;22c");
            end if;

         when Character'Pos ('n') =>  --  DSR (Device Status Report / Cursor Position Report)
            if Param_Len > 0 then
               if Params (0) = 5 then
                  Queue_Reply (S, ASCII.ESC & "[0n");
               elsif Params (0) = 6 then
                  Queue_Reply
                    (S,
                     ASCII.ESC & "[" & Trim_Nat (S.Cursor_Row + 1)
                     & ";" & Trim_Nat (S.Cursor_Col + 1) & "R");
               end if;
            end if;

         when Character'Pos ('s') => Save_Cursor_State (S);
         when Character'Pos ('u') => Restore_Cursor_State (S);
         when others => null;
      end case;
   end Handle_CSI;

   function Hex_Val (B : Unsigned_8) return Integer is
   begin
      if B in Character'Pos ('0') .. Character'Pos ('9') then
         return Integer (B - Character'Pos ('0'));
      elsif B in Character'Pos ('a') .. Character'Pos ('f') then
         return 10 + Integer (B - Character'Pos ('a'));
      elsif B in Character'Pos ('A') .. Character'Pos ('F') then
         return 10 + Integer (B - Character'Pos ('A'));
      else
         return -1;
      end if;
   end Hex_Val;

   --  Parse OSC 0/2 (title), OSC 7 (file://host/path CWD), OSC 8 (hyperlinks),
   --  OSC 52 (clipboard), and OSC 133 (semantic prompt/command/exit marks).
   procedure Handle_OSC
     (S   : in out Screen;
      Buf : VT_Parser.OSC_Buffer;
      Len : VT_Parser.OSC_Length)
   is
      Pos  : Natural := 0;
      Code : Natural := 0;
   begin
      if Len = 0 then
         return;
      end if;
      while Pos < Len and then Buf (Pos) in Character'Pos ('0') .. Character'Pos ('9') loop
         if Code < 10_000 then
            Code := Code * 10 + Natural (Buf (Pos) - Character'Pos ('0'));
         end if;
         Pos := Pos + 1;
      end loop;
      if Pos >= Len or else Buf (Pos) /= Character'Pos (';') then
         return;
      end if;
      Pos := Pos + 1;  --  skip ';'

      case Code is
         when 0 | 2 =>  --  Window / Pane Title
            declare
               Take : constant Natural := Natural'Min (Len - Pos, Max_Title_Bytes);
            begin
               for I in 0 .. Take - 1 loop
                  S.Title (I + 1) := Character'Val (Buf (Pos + I));
               end loop;
               S.Title_Len := Take;
               S.Title_Gen := S.Title_Gen + 1;
            end;

         when 7 =>  --  OSC 7: file://hostname/percent-encoded/path
            declare
               Start_P : Natural := Pos;
               Out_Len : Natural := 0;
            begin
               --  Skip "file://" and hostname up to first '/'
               if Len - Start_P >= 7
                 and then Buf (Start_P) = Character'Pos ('f')
                 and then Buf (Start_P + 1) = Character'Pos ('i')
                 and then Buf (Start_P + 2) = Character'Pos ('l')
                 and then Buf (Start_P + 3) = Character'Pos ('e')
                 and then Buf (Start_P + 4) = Character'Pos (':')
                 and then Buf (Start_P + 5) = Character'Pos ('/')
                 and then Buf (Start_P + 6) = Character'Pos ('/')
               then
                  Start_P := Start_P + 7;
                  while Start_P < Len and then Buf (Start_P) /= Character'Pos ('/') loop
                     Start_P := Start_P + 1;
                  end loop;
               end if;
               --  Percent-decode into S.CWD
               while Start_P < Len and then Out_Len < Max_CWD_Bytes loop
                  if Buf (Start_P) = Character'Pos ('%') and then Start_P + 2 < Len then
                     declare
                        Hi : constant Integer := Hex_Val (Buf (Start_P + 1));
                        Lo : constant Integer := Hex_Val (Buf (Start_P + 2));
                     begin
                        if Hi >= 0 and then Lo >= 0 then
                           Out_Len := Out_Len + 1;
                           S.CWD (Out_Len) := Character'Val (Hi * 16 + Lo);
                           Start_P := Start_P + 3;
                        else
                           Out_Len := Out_Len + 1;
                           S.CWD (Out_Len) := '%';
                           Start_P := Start_P + 1;
                        end if;
                     end;
                  else
                     Out_Len := Out_Len + 1;
                     S.CWD (Out_Len) := Character'Val (Buf (Start_P));
                     Start_P := Start_P + 1;
                  end if;
               end loop;
               if Out_Len > 0 then
                  S.CWD_Len := Out_Len;
                  S.CWD_Gen := S.CWD_Gen + 1;
               end if;
            end;

         when 8 =>  --  OSC 8: params;URI (empty URI closes link)
            declare
               Sep : Natural := Pos;
            begin
               while Sep < Len and then Buf (Sep) /= Character'Pos (';') loop
                  Sep := Sep + 1;
               end loop;
               if Sep >= Len then
                  return;
               end if;
               Sep := Sep + 1;  --  start of URI
               if Sep >= Len then
                  S.Active_Link := 0;
               elsif S.Links /= null then
                  declare
                     ID   : constant Unsigned_16 := S.Next_Link_ID;
                     Take : constant Natural := Natural'Min (Len - Sep, Max_URI_Bytes);
                  begin
                     for I in 0 .. Take - 1 loop
                        S.Links (Positive (ID)).URI (I + 1) := Character'Val (Buf (Sep + I));
                     end loop;
                     S.Links (Positive (ID)).Len := Take;
                     S.Active_Link := ID;
                     S.Next_Link_ID := (if ID = Max_Hyperlinks then 1 else ID + 1);
                  end;
               end if;
            end;

         when 52 =>  --  OSC 52: c;base64-payload (forwarded to CuSSH policy gate)
            declare
               Sep : Natural := Pos;
            begin
               while Sep < Len and then Buf (Sep) /= Character'Pos (';') loop
                  Sep := Sep + 1;
               end loop;
               if Sep + 1 < Len then
                  declare
                     Take : constant Natural := Natural'Min (Len - (Sep + 1), Max_Clip_Bytes);
                  begin
                     for I in 0 .. Take - 1 loop
                        S.Clip_Buf (I + 1) := Character'Val (Buf (Sep + 1 + I));
                     end loop;
                     S.Clip_Len := Take;
                     S.Clip_Gen := S.Clip_Gen + 1;
                  end;
               end if;
            end;

         when 133 =>  --  OSC 133: FinalTerm / Shell Integration (A/B/C/D;exit)
            if Pos < Len then
               declare
                  Kind : constant Character := Character'Val (Buf (Pos));
               begin
                  case Kind is
                     when 'A' =>
                        if not S.In_Alt_Screen then
                           S.Primary (Row_Index (S, S.Cursor_Row)).Mark := Mark_Prompt;
                        end if;
                     when 'B' =>
                        if not S.In_Alt_Screen then
                           S.Primary (Row_Index (S, S.Cursor_Row)).Mark := Mark_Command;
                        end if;
                     when 'C' =>
                        if not S.In_Alt_Screen then
                           S.Primary (Row_Index (S, S.Cursor_Row)).Mark := Mark_Output;
                        end if;
                     when 'D' =>
                        declare
                           P2  : Natural := Pos + 1;
                           Val : Integer := 0;
                        begin
                           if P2 < Len and then Buf (P2) = Character'Pos (';') then
                              P2 := P2 + 1;
                              while P2 < Len and then Buf (P2) in Character'Pos ('0') .. Character'Pos ('9') loop
                                 if Val < 100_000 then
                                    Val := Val * 10 + Integer (Buf (P2) - Character'Pos ('0'));
                                 end if;
                                 P2 := P2 + 1;
                              end loop;
                           end if;
                           S.Last_Exit_Code := Val;
                           S.Exit_Code_Gen := S.Exit_Code_Gen + 1;
                        end;
                     when others => null;
                  end case;
               end;
            end if;

         when others => null;
      end case;
   end Handle_OSC;

   --  Inlined instantiation of the jump-forward VT500 parser directly onto Screen!
   procedure Feed_Screen is new VT_Parser.Feed
     (Consumer_State => Screen,
      On_ASCII_Run   => Put_ASCII_Run,
      On_Print       => Put_Codepoint,
      On_Execute     => Handle_Execute,
      On_Esc         => Handle_Esc,
      On_CSI         => Handle_CSI,
      On_OSC         => Handle_OSC);

   procedure Initialize (S : in out Screen; Cols, Rows : Positive) is
   begin
      if S.Primary = null then
         S.Primary := new History_Ring;
      end if;
      if S.Alt = null then
         S.Alt := new Alt_Buffer;
      end if;
      if S.Links = null then
         S.Links := new Hyperlink_Table;
      end if;
      S.Cols := Positive'Min (Cols, Max_Cols);
      S.Rows := Positive'Min (Rows, Max_Rows);
      Reset (S);
   end Initialize;

   procedure Reset (S : in out Screen) is
      Fill : constant Cell := (others => <>);
   begin
      S.Cursor_Row := 0;
      S.Cursor_Col := 0;
      S.Pending_Wrap := False;
      S.Cursor_Visible := True;
      S.Auto_Wrap := True;
      S.Origin_Mode := False;
      S.App_Cursor_Keys := False;
      S.Bracketed_Paste := False;
      S.Mouse_Mode := Mouse_Off;
      S.Mouse_SGR := False;
      S.FG := Color_Default;
      S.BG := Color_Default;
      S.Flags := 0;
      S.Active_Link := 0;
      S.Scroll_Top := 0;
      S.Scroll_Bottom := S.Rows - 1;
      S.Ring_Top := 0;
      S.Scrollback_Used := 0;
      S.View_Offset := 0;
      S.In_Alt_Screen := False;
      S.Title_Len := 0;
      S.CWD_Len := 0;
      S.Clip_Len := 0;
      S.Reply_Len := 0;
      VT_Parser.Reset (S.Parser);
      if S.Primary /= null then
         for R in 0 .. S.Rows - 1 loop
            Clear_Row (S.Primary (R), S.Cols, Fill);
         end loop;
      end if;
      if S.Alt /= null then
         for R in 0 .. S.Rows - 1 loop
            Clear_Row (S.Alt (R), S.Cols, Fill);
         end loop;
      end if;
      S.Any_Dirty := True;
   end Reset;

   procedure Resize (S : in out Screen; Cols, Rows : Positive) is
      New_Cols : constant Positive := Positive'Min (Cols, Max_Cols);
      New_Rows : constant Positive := Positive'Min (Rows, Max_Rows);
      Fill     : constant Cell := Blank_Cell (S);
   begin
      if New_Cols > S.Cols and then S.Primary /= null then
         for R in 0 .. S.Rows - 1 loop
            declare
               RI : constant Natural := Row_Index (S, R);
            begin
               for C in S.Cols .. New_Cols - 1 loop
                  S.Primary (RI).Cells (C) := Fill;
               end loop;
               S.Primary (RI).Dirty := True;
            end;
            if S.Alt /= null then
               for C in S.Cols .. New_Cols - 1 loop
                  S.Alt (R).Cells (C) := Fill;
               end loop;
               S.Alt (R).Dirty := True;
            end if;
         end loop;
      end if;
      if New_Rows > S.Rows and then S.Primary /= null then
         for R in S.Rows .. New_Rows - 1 loop
            Clear_Row (S.Primary (Row_Index (S, R)), New_Cols, Fill);
            if S.Alt /= null then
               Clear_Row (S.Alt (R), New_Cols, Fill);
            end if;
         end loop;
      end if;
      S.Cols := New_Cols;
      S.Rows := New_Rows;
      S.Scroll_Top := 0;
      S.Scroll_Bottom := New_Rows - 1;
      S.Cursor_Row := Natural'Min (S.Cursor_Row, New_Rows - 1);
      S.Cursor_Col := Natural'Min (S.Cursor_Col, New_Cols - 1);
      S.Pending_Wrap := False;
      S.Any_Dirty := True;
   end Resize;

   procedure Write (S : in out Screen; Data : Byte_Array) is
   begin
      Feed_Screen (S.Parser, S, Data);
   end Write;

   procedure Write_String (S : in out Screen; Text : String) is
   begin
      if Text'Length = 0 then
         return;
      end if;
      declare
         Buf : Byte_Array (0 .. Text'Length - 1);
      begin
         for I in Text'Range loop
            Buf (I - Text'First) := Unsigned_8 (Character'Pos (Text (I)));
         end loop;
         Feed_Screen (S.Parser, S, Buf);
      end;
   end Write_String;

   function Cell_At (S : Screen; Row, Col : Natural) return Cell is
   begin
      if Row >= S.Rows or else Col >= S.Cols then
         return (others => <>);
      end if;
      if S.In_Alt_Screen then
         if Col >= S.Alt (Row).Used_Cols then
            return (Codepoint => 32, FG => Color_Default, BG => S.Alt (Row).Fill_BG,
                    Flags => 0, Hyperlink_ID => 0);
         end if;
         return S.Alt (Row).Cells (Col);
      else
         declare
            Offset : constant Natural := Natural'Min (S.View_Offset, S.Scrollback_Used);
            RI     : constant Natural :=
              ((S.Ring_Top + Default_History - Offset + Row) mod Default_History);
         begin
            if Col >= S.Primary (RI).Used_Cols then
               return (Codepoint => 32, FG => Color_Default, BG => S.Primary (RI).Fill_BG,
                       Flags => 0, Hyperlink_ID => 0);
            end if;
            return S.Primary (RI).Cells (Col);
         end;
      end if;
   end Cell_At;

   procedure Scroll_View (S : in out Screen; Delta_Lines : Integer) is
   begin
      if S.In_Alt_Screen then
         S.View_Offset := 0;
         return;
      end if;
      if Delta_Lines > 0 then
         S.View_Offset := Natural'Min (S.View_Offset + Delta_Lines, S.Scrollback_Used);
      elsif Delta_Lines < 0 then
         declare
            Back : constant Natural := Natural (-Delta_Lines);
         begin
            S.View_Offset := (if S.View_Offset > Back then S.View_Offset - Back else 0);
         end;
      end if;
      S.Any_Dirty := True;
   end Scroll_View;

   procedure Snap_To_Bottom (S : in out Screen) is
   begin
      if S.View_Offset /= 0 then
         S.View_Offset := 0;
         S.Any_Dirty := True;
      end if;
   end Snap_To_Bottom;

   function Hyperlink_URI (S : Screen; ID : Unsigned_16) return String is
   begin
      if S.Links = null or else ID = 0 or else Natural (ID) > Max_Hyperlinks then
         return "";
      end if;
      declare
         E : Hyperlink_Entry renames S.Links (Positive (ID));
      begin
         return E.URI (1 .. E.Len);
      end;
   end Hyperlink_URI;

   function Is_Path_Char (CP : Unsigned_32) return Boolean is
   begin
      if CP < 33 or else CP > 126 then
         return False;
      end if;
      declare
         Ch : constant Character := Character'Val (CP);
      begin
         return Ch in 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9'
           | '/' | '.' | '_' | '-' | '~' | ':' | '+' | '@' | '=' | '%';
      end;
   end Is_Path_Char;

   procedure Extract_Token_At
     (S      : Screen;
      Row    : Natural;
      Col    : Natural;
      Result : out Extracted_Token)
   is
      Clicked : Cell;
      Left    : Natural;
      Right   : Natural;
      Raw_Len : Natural := 0;
   begin
      Result := (others => <>);
      if Row >= S.Rows or else Col >= S.Cols then
         return;
      end if;

      Clicked := Cell_At (S, Row, Col);
      --  Priority 1: Exact OSC 8 hyperlink URI (ls --hyperlink, rg, cargo, jj)!
      if Clicked.Hyperlink_ID /= 0 then
         declare
            URI : constant String := Hyperlink_URI (S, Clicked.Hyperlink_ID);
         begin
            if URI'Length > 0 then
               Result.Text (1 .. URI'Length) := URI;
               Result.Len := URI'Length;
               Result.Is_OSC8_URI := True;
               return;
            end if;
         end;
      end if;

      --  Priority 2: Scan contiguous path-like token around (Row, Col) and
      --  peel optional ":line" or ":line:col" compiler diagnostic suffixes.
      if not Is_Path_Char (Clicked.Codepoint) then
         return;
      end if;

      Left := Col;
      while Left > 0 and then Is_Path_Char (Cell_At (S, Row, Left - 1).Codepoint) loop
         Left := Left - 1;
      end loop;
      Right := Col;
      while Right + 1 < S.Cols and then Is_Path_Char (Cell_At (S, Row, Right + 1).Codepoint) loop
         Right := Right + 1;
      end loop;

      --  Trim trailing ':' or '.' punctuation
      while Right > Left and then Cell_At (S, Row, Right).Codepoint in Character'Pos (':') | Character'Pos ('.') loop
         Right := Right - 1;
      end loop;

      for C in Left .. Right loop
         exit when Raw_Len >= Max_URI_Bytes;
         Raw_Len := Raw_Len + 1;
         Result.Text (Raw_Len) := Character'Val (Cell_At (S, Row, C).Codepoint);
      end loop;
      Result.Len := Raw_Len;

      --  Parse trailing ":line" or ":line:col" (e.g. "src/main.adb:42:10")
      declare
         Last_Colon : Natural := 0;
         Prev_Colon : Natural := 0;
         function Parse_Pos (From, To : Natural) return Natural is
            V : Natural := 0;
         begin
            if From > To or else To - From + 1 > 7 then
               return 0;
            end if;
            for K in From .. To loop
               if Result.Text (K) not in '0' .. '9' then
                  return 0;
               end if;
               V := V * 10 + (Character'Pos (Result.Text (K)) - Character'Pos ('0'));
            end loop;
            return V;
         end Parse_Pos;
      begin
         for K in reverse 1 .. Raw_Len loop
            if Result.Text (K) = ':' then
               if Last_Colon = 0 then
                  Last_Colon := K;
               elsif Prev_Colon = 0 then
                  Prev_Colon := K;
                  exit;
               end if;
            end if;
         end loop;

         if Last_Colon > 1 then
            declare
               N1 : constant Natural := Parse_Pos (Last_Colon + 1, Raw_Len);
            begin
               if N1 > 0 then
                  if Prev_Colon > 1 then
                     declare
                        N0 : constant Natural := Parse_Pos (Prev_Colon + 1, Last_Colon - 1);
                     begin
                        if N0 > 0 then
                           Result.Line_No := N0;
                           Result.Col_No := N1;
                           Result.Len := Prev_Colon - 1;
                           return;
                        end if;
                     end;
                  end if;
                  Result.Line_No := N1;
                  Result.Len := Last_Colon - 1;
               end if;
            end;
         end if;
      end;
   end Extract_Token_At;

end VT_Screen;
