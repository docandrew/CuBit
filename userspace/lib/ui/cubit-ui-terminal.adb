------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.UI.Terminal is

   function Cell_Width return Positive is
      W : constant Natural := Code_Text_Width ("M");
   begin
      return (if W > 0 then W else 8);
   end Cell_Width;

   function Cell_Height return Positive is
      H : constant Natural := Code_Text_Height + 2;
   begin
      return (if H > 0 then H else 16);
   end Cell_Height;

   function Grid_Box (Box : Rect) return Rect is
      Inner_W : constant Natural :=
        (if Box.w > Scroll_Bar_Width + 4 then Box.w - Scroll_Bar_Width - 4 else 0);
      Inner_H : constant Natural := (if Box.h > 4 then Box.h - 4 else 0);
   begin
      return (x => Box.x + 2, y => Box.y + 2, w => Inner_W, h => Inner_H);
   end Grid_Box;

   function Bar_Box (Box : Rect) return Rect is
      Bar_X : constant Integer :=
        Box.x + Integer (if Box.w > Scroll_Bar_Width + 2 then Box.w - Scroll_Bar_Width - 2 else 0);
      Bar_H : constant Natural := (if Box.h > 4 then Box.h - 4 else 0);
   begin
      return (x => Bar_X, y => Box.y + 2, w => Scroll_Bar_Width, h => Bar_H);
   end Bar_Box;

   procedure Grid_Dimensions
     (Box  : Rect;
      Cols : out Positive;
      Rows : out Positive)
   is
      G  : constant Rect := Grid_Box (Box);
      CW : constant Positive := Cell_Width;
      CH : constant Positive := Cell_Height;
      Usable_W : constant Natural :=
        (if G.w > Padding_X * 2 + Gutter_Width then G.w - Padding_X * 2 - Gutter_Width else CW);
      Usable_H : constant Natural :=
        (if G.h > Padding_Y * 2 then G.h - Padding_Y * 2 else CH);
   begin
      Cols := Positive'Min (Positive'Max (1, Usable_W / CW), VT_Screen.Max_Cols);
      Rows := Positive'Min (Positive'Max (1, Usable_H / CH), VT_Screen.Max_Rows);
   end Grid_Dimensions;

   procedure Cell_At_Pixel
     (Box   : Rect;
      S     : VT_Screen.Screen;
      X, Y  : Integer;
      Row   : out Natural;
      Col   : out Natural;
      Valid : out Boolean)
   is
      G  : constant Rect := Grid_Box (Box);
      X0 : constant Integer := G.x + Padding_X + Gutter_Width;
      Y0 : constant Integer := G.y + Padding_Y;
      CW : constant Positive := Cell_Width;
      CH : constant Positive := Cell_Height;
   begin
      Row := 0;
      Col := 0;
      Valid := False;
      if X < X0 or else Y < Y0
        or else X >= G.x + Integer (G.w)
        or else Y >= G.y + Integer (G.h)
      then
         return;
      end if;
      Col := Natural (X - X0) / CW;
      Row := Natural (Y - Y0) / CH;
      if Row < S.Rows and then Col < S.Cols then
         Valid := True;
      else
         Row := Natural'Min (Row, S.Rows - 1);
         Col := Natural'Min (Col, S.Cols - 1);
      end if;
   end Cell_At_Pixel;

   function Cell_Selected (Sel : Selection_Range; Row, Col : Natural) return Boolean is
      R1, C1, R2, C2 : Natural;
   begin
      if not Sel.Active then
         return False;
      end if;
      if Sel.Start_Row < Sel.End_Row
        or else (Sel.Start_Row = Sel.End_Row and then Sel.Start_Col <= Sel.End_Col)
      then
         R1 := Sel.Start_Row; C1 := Sel.Start_Col;
         R2 := Sel.End_Row;   C2 := Sel.End_Col;
      else
         R1 := Sel.End_Row;   C1 := Sel.End_Col;
         R2 := Sel.Start_Row; C2 := Sel.Start_Col;
      end if;
      if Row < R1 or else Row > R2 then
         return False;
      elsif R1 = R2 then
         return Col in C1 .. C2;
      elsif Row = R1 then
         return Col >= C1;
      elsif Row = R2 then
         return Col <= C2;
      else
         return True;
      end if;
   end Cell_Selected;

   procedure Draw
     (C           : Canvas;
      Box         : Rect;
      Colors      : Theme;
      S           : VT_Screen.Screen;
      Focused     : Boolean;
      Selection   : Selection_Range := (others => <>);
      Hover_Link  : Unsigned_16 := 0;
      BG_Color    : Color := Default_BG;
      FG_Color    : Color := Default_FG)
   is
      G   : constant Rect := Grid_Box (Box);
      Bar : constant Rect := Bar_Box (Box);
      CW  : constant Positive := Cell_Width;
      CH  : constant Positive := Cell_Height;
      X0  : constant Integer := G.x + Padding_X + Gutter_Width;
      Y0  : constant Integer := G.y + Padding_Y;
      Span_Text : String (1 .. VT_Screen.Max_Cols);
   begin
      --  1. Fill terminal backdrop & 3D sunken CuBit viewport bevel.
      Fill_Rect (C, G, BG_Color);
      Draw_Table_Viewport_Frame (C, Box, Colors);

      --  2. Draw visible rows with batched same-style span rendering.
      for Row in 0 .. S.Rows - 1 loop
         declare
            Y   : constant Integer := Y0 + Row * CH;
            Col : Natural := 0;
         begin
            exit when Y + CH > G.y + Integer (G.h);
            while Col < S.Cols loop
               exit when X0 + (Col + 1) * CW > G.x + Integer (G.w);
               declare
                  First_Cell : constant VT_Screen.Cell := VT_Screen.Cell_At (S, Row, Col);
                  Is_Cur     : constant Boolean :=
                    S.Cursor_Visible and then S.View_Offset = 0
                    and then Row = S.Cursor_Row and then Col = S.Cursor_Col;
                  Is_Sel     : constant Boolean := Cell_Selected (Selection, Row, Col);
                  Inverse    : constant Boolean :=
                    (First_Cell.Flags and VT_Screen.Flag_Inverse) /= 0;
                  Raw_FG     : Color :=
                    Color (VT_Screen.Resolve_Color (First_Cell.FG, Unsigned_32 (FG_Color)));
                  Raw_BG     : Color :=
                    Color (VT_Screen.Resolve_Color (First_Cell.BG, Unsigned_32 (BG_Color)));
                  FG, BG     : Color;
                  Run_Len    : Natural := 1;
                  Under      : constant Boolean :=
                    (First_Cell.Flags and VT_Screen.Flag_Underline) /= 0
                    or else (Hover_Link /= 0 and then First_Cell.Hyperlink_ID = Hover_Link);
               begin
                  if Inverse then
                     FG := Raw_BG;
                     BG := Raw_FG;
                  else
                     FG := Raw_FG;
                     BG := Raw_BG;
                  end if;
                  if Is_Sel then
                     BG := Select_BG;
                  end if;
                  if Is_Cur then
                     if Focused then
                        BG := Cursor_BG;
                        FG := Cursor_FG;
                     end if;
                  end if;

                  Span_Text (1) :=
                    (if First_Cell.Codepoint in 32 .. 126
                     then Character'Val (First_Cell.Codepoint)
                     else (if First_Cell.Codepoint > 126 then '?' else ' '));

                  --  Batch adjacent ASCII cells sharing identical style/selection/cursor!
                  if not Is_Cur then
                     while Col + Run_Len < S.Cols
                       and then X0 + (Col + Run_Len + 1) * CW <= G.x + Integer (G.w)
                     loop
                        declare
                           NC : constant VT_Screen.Cell :=
                             VT_Screen.Cell_At (S, Row, Col + Run_Len);
                           Next_Cur : constant Boolean :=
                             S.Cursor_Visible and then S.View_Offset = 0
                             and then Row = S.Cursor_Row and then Col + Run_Len = S.Cursor_Col;
                        begin
                           exit when Next_Cur
                             or else Cell_Selected (Selection, Row, Col + Run_Len) /= Is_Sel
                             or else NC.FG /= First_Cell.FG
                             or else NC.BG /= First_Cell.BG
                             or else NC.Flags /= First_Cell.Flags
                             or else NC.Hyperlink_ID /= First_Cell.Hyperlink_ID;
                           Run_Len := Run_Len + 1;
                           Span_Text (Run_Len) :=
                             (if NC.Codepoint in 32 .. 126
                              then Character'Val (NC.Codepoint)
                              else (if NC.Codepoint > 126 then '?' else ' '));
                        end;
                     end loop;
                  end if;

                  declare
                     RX : constant Integer := X0 + Col * CW;
                     RW : constant Natural := Run_Len * CW;
                  begin
                     if BG /= BG_Color then
                        Fill_Rect (C, (x => RX, y => Y, w => RW, h => CH), BG);
                     end if;
                     --  Skip drawing pure-space spans unless underlined.
                     if (for some K in 1 .. Run_Len => Span_Text (K) /= ' ') then
                        Draw_Code_Text_Transparent
                          (C, Natural (RX), Natural (Y + 1), Span_Text (1 .. Run_Len), FG);
                     end if;
                     if Under then
                        Fill_Rect (C, (x => RX, y => Y + CH - 2, w => RW, h => 1), FG);
                     end if;
                     if Is_Cur and then not Focused then
                        --  Hollow outline cursor when pane is unfocused.
                        Fill_Rect (C, (x => RX, y => Y, w => CW, h => 1), Cursor_BG);
                        Fill_Rect (C, (x => RX, y => Y + CH - 1, w => CW, h => 1), Cursor_BG);
                        Fill_Rect (C, (x => RX, y => Y, w => 1, h => CH), Cursor_BG);
                        Fill_Rect (C, (x => RX + CW - 1, y => Y, w => 1, h => CH), Cursor_BG);
                     end if;
                  end;

                  Col := Col + Run_Len;
               end;
            end loop;
         end;
      end loop;

      --  3. 3D beveled vertical scrollbar showing scrollback position.
      declare
         Max_Scroll : constant Natural :=
           (if S.In_Alt_Screen then 0 else S.Scrollback_Used);
         Thumb_Pos  : constant Natural :=
           (if Max_Scroll > S.View_Offset then Max_Scroll - S.View_Offset else 0);
      begin
         Draw_Vertical_Scrollbar
           (C, Bar, Colors,
            minValue => 0,
            maxValue => Max_Scroll,
            value    => Thumb_Pos,
            hot      => False,
            active   => False,
            pageSize => S.Rows);
      end;

      if Focused then
         Draw_Focus_Ring (C, Box, Colors);
      end if;
   end Draw;

   procedure Encode_Key
     (Key       : CuBit.Keys.Key;
      Codepoint : Unsigned_32;
      Shift     : Boolean;
      Ctrl      : Boolean;
      Alt       : Boolean;
      App_Keys  : Boolean;
      Out_Buf   : out VT_Scanner.Byte_Array;
      Out_Len   : out Natural)
   is
      First : constant Natural := Out_Buf'First;
      procedure Emit (B : Unsigned_8) is
      begin
         Out_Buf (First + Out_Len) := B;
         Out_Len := Out_Len + 1;
      end Emit;

      procedure Emit_Str (S : String) is
      begin
         for Ch of S loop
            Emit (Unsigned_8 (Character'Pos (Ch)));
         end loop;
      end Emit_Str;

      Mod_Param : constant Natural :=
        1 + (if Shift then 1 else 0) + (if Alt then 2 else 0) + (if Ctrl then 4 else 0);

      procedure Emit_CSI_Key (Final : Character) is
      begin
         if Mod_Param > 1 then
            Emit_Str (ASCII.ESC & "[1;" & Character'Val (Character'Pos ('0') + Mod_Param) & Final);
         elsif App_Keys then
            Emit_Str (ASCII.ESC & "O" & Final);
         else
            Emit_Str (ASCII.ESC & "[" & Final);
         end if;
      end Emit_CSI_Key;

      procedure Emit_Tilde (Code : String) is
      begin
         if Mod_Param > 1 then
            Emit_Str (ASCII.ESC & "[" & Code & ";" &
                      Character'Val (Character'Pos ('0') + Mod_Param) & "~");
         else
            Emit_Str (ASCII.ESC & "[" & Code & "~");
         end if;
      end Emit_Tilde;
   begin
      Out_Len := 0;
      case Key is
         when CuBit.Keys.Enter     => Emit (13); return;
         when CuBit.Keys.Tab       =>
            if Shift then Emit_Str (ASCII.ESC & "[Z"); else Emit (9); end if;
            return;
         when CuBit.Keys.Backspace =>
            if Alt then Emit (27); end if;
            Emit (16#7F#);
            return;
         when CuBit.Keys.Escape    => Emit (27); return;
         when CuBit.Keys.Up        => Emit_CSI_Key ('A'); return;
         when CuBit.Keys.Down      => Emit_CSI_Key ('B'); return;
         when CuBit.Keys.Right     => Emit_CSI_Key ('C'); return;
         when CuBit.Keys.Left      => Emit_CSI_Key ('D'); return;
         when CuBit.Keys.Home      => Emit_CSI_Key ('H'); return;
         when CuBit.Keys.End_Key   => Emit_CSI_Key ('F'); return;
         when CuBit.Keys.Insert    => Emit_Tilde ("2"); return;
         when CuBit.Keys.Delete    => Emit_Tilde ("3"); return;
         when CuBit.Keys.Page_Up   => Emit_Tilde ("5"); return;
         when CuBit.Keys.Page_Down => Emit_Tilde ("6"); return;
         when CuBit.Keys.F1        => Emit_Str (ASCII.ESC & "OP"); return;
         when CuBit.Keys.F2        => Emit_Str (ASCII.ESC & "OQ"); return;
         when CuBit.Keys.F3        => Emit_Str (ASCII.ESC & "OR"); return;
         when CuBit.Keys.F4        => Emit_Str (ASCII.ESC & "OS"); return;
         when CuBit.Keys.F5        => Emit_Tilde ("15"); return;
         when CuBit.Keys.F6        => Emit_Tilde ("17"); return;
         when CuBit.Keys.F7        => Emit_Tilde ("18"); return;
         when CuBit.Keys.F8        => Emit_Tilde ("19"); return;
         when CuBit.Keys.F9        => Emit_Tilde ("20"); return;
         when CuBit.Keys.F10       => Emit_Tilde ("21"); return;
         when CuBit.Keys.F11       => Emit_Tilde ("23"); return;
         when CuBit.Keys.F12       => Emit_Tilde ("24"); return;
         when others => null;
      end case;

      --  Ctrl + key (works both from Codepoint and from raw CuBit.Keys on KEY_DOWN
      --  where Codepoint is 0, e.g. Ctrl+L, Ctrl+C, Ctrl+D, Ctrl+R, Ctrl+Z).
      if Ctrl then
         declare
            Ch : Character := ASCII.NUL;
         begin
            if Codepoint in 16#20# .. 16#7E# then
               Ch := Character'Val (Codepoint);
            else
               case Key is
                  when CuBit.Keys.A .. CuBit.Keys.Z =>
                     Ch := Character'Val
                       (Character'Pos ('a') + (CuBit.Keys.Key'Pos (Key) - CuBit.Keys.Key'Pos (CuBit.Keys.A)));
                  when CuBit.Keys.Left_Bracket  => Ch := '[';
                  when CuBit.Keys.Backslash     => Ch := '\';
                  when CuBit.Keys.Right_Bracket => Ch := ']';
                  when CuBit.Keys.Digit_6       => Ch := '^';
                  when CuBit.Keys.Minus         => Ch := '_';
                  when CuBit.Keys.Slash         => Ch := '/';
                  when CuBit.Keys.Space         => Ch := ' ';
                  when CuBit.Keys.Digit_2       => Ch := '@';
                  when others                   => Ch := ASCII.NUL;
               end case;
            end if;
            if Ch /= ASCII.NUL then
               if Alt then Emit (27); end if;
               if Ch in 'a' .. 'z' then
                  Emit (Unsigned_8 (Character'Pos (Ch) - Character'Pos ('a') + 1));
                  return;
               elsif Ch in 'A' .. 'Z' then
                  Emit (Unsigned_8 (Character'Pos (Ch) - Character'Pos ('A') + 1));
                  return;
               elsif Ch = '[' then Emit (27); return;
               elsif Ch = '\' then Emit (28); return;
               elsif Ch = ']' then Emit (29); return;
               elsif Ch = '^' or else Ch = '6' then Emit (30); return;
               elsif Ch = '_' or else Ch = '/' then Emit (31); return;
               elsif Ch = ' ' or else Ch = '@' then Emit (0); return;
               end if;
            end if;
         end;
      end if;

      --  Alt + key on KEY_DOWN where Codepoint is 0 (e.g. Alt+B, Alt+F, Alt+D, Alt+.)
      if Alt and then not Ctrl and then Codepoint = 0 then
         declare
            Ch : Character := ASCII.NUL;
         begin
            case Key is
               when CuBit.Keys.A .. CuBit.Keys.Z =>
                  Ch := Character'Val
                    ((if Shift then Character'Pos ('A') else Character'Pos ('a'))
                     + (CuBit.Keys.Key'Pos (Key) - CuBit.Keys.Key'Pos (CuBit.Keys.A)));
               when CuBit.Keys.Digit_0 .. CuBit.Keys.Digit_9 =>
                  Ch := Character'Val
                    (Character'Pos ('0') + (CuBit.Keys.Key'Pos (Key) - CuBit.Keys.Key'Pos (CuBit.Keys.Digit_0)));
               when CuBit.Keys.Period => Ch := (if Shift then '>' else '.');
               when CuBit.Keys.Comma  => Ch := (if Shift then '<' else ',');
               when CuBit.Keys.Slash  => Ch := (if Shift then '?' else '/');
               when CuBit.Keys.Minus  => Ch := (if Shift then '_' else '-');
               when others => Ch := ASCII.NUL;
            end case;
            if Ch /= ASCII.NUL then
               Emit (27);
               Emit (Unsigned_8 (Character'Pos (Ch)));
               return;
            end if;
         end;
      end if;

      --  Printable UTF-8 codepoint (with optional Alt ESC prefix)
      if Codepoint in 16#20# .. 16#10_FFFF# then
         if Alt then Emit (27); end if;
         if Codepoint < 16#80# then
            Emit (Unsigned_8 (Codepoint));
         elsif Codepoint < 16#800# then
            Emit (16#C0# or Unsigned_8 (Shift_Right (Codepoint, 6)));
            Emit (16#80# or Unsigned_8 (Codepoint and 16#3F#));
         elsif Codepoint < 16#1_0000# then
            Emit (16#E0# or Unsigned_8 (Shift_Right (Codepoint, 12)));
            Emit (16#80# or Unsigned_8 (Shift_Right (Codepoint, 6) and 16#3F#));
            Emit (16#80# or Unsigned_8 (Codepoint and 16#3F#));
         else
            Emit (16#F0# or Unsigned_8 (Shift_Right (Codepoint, 18)));
            Emit (16#80# or Unsigned_8 (Shift_Right (Codepoint, 12) and 16#3F#));
            Emit (16#80# or Unsigned_8 (Shift_Right (Codepoint, 6) and 16#3F#));
            Emit (16#80# or Unsigned_8 (Codepoint and 16#3F#));
         end if;
      end if;
   end Encode_Key;

   procedure Extract_Selection
     (S         : VT_Screen.Screen;
      Selection : Selection_Range;
      Out_Text  : out String;
      Out_Len   : out Natural)
   is
      R1, C1, R2, C2 : Natural;
      Pos            : Natural := 0;
   begin
      Out_Text := [others => ' '];
      Out_Len := 0;
      if not Selection.Active then
         return;
      end if;
      if Selection.Start_Row < Selection.End_Row
        or else (Selection.Start_Row = Selection.End_Row
                 and then Selection.Start_Col <= Selection.End_Col)
      then
         R1 := Selection.Start_Row; C1 := Selection.Start_Col;
         R2 := Selection.End_Row;   C2 := Selection.End_Col;
      else
         R1 := Selection.End_Row;   C1 := Selection.End_Col;
         R2 := Selection.Start_Row; C2 := Selection.Start_Col;
      end if;

      for R in R1 .. Natural'Min (R2, S.Rows - 1) loop
         declare
            Col_Start : constant Natural := (if R = R1 then C1 else 0);
            Col_End   : constant Natural :=
              Natural'Min ((if R = R2 then C2 else S.Cols - 1), S.Cols - 1);
            Line_Start : constant Natural := Pos;
         begin
            for C in Col_Start .. Col_End loop
               exit when Pos >= Out_Text'Length;
               declare
                  CP : constant Unsigned_32 := VT_Screen.Cell_At (S, R, C).Codepoint;
               begin
                  Pos := Pos + 1;
                  Out_Text (Out_Text'First + Pos - 1) :=
                    (if CP in 32 .. 126 then Character'Val (CP) else ' ');
               end;
            end loop;
            --  Trim trailing spaces on line
            while Pos > Line_Start and then Out_Text (Out_Text'First + Pos - 1) = ' ' loop
               Pos := Pos - 1;
            end loop;
            if R < R2 and then Pos < Out_Text'Length then
               Pos := Pos + 1;
               Out_Text (Out_Text'First + Pos - 1) := ASCII.LF;
            end if;
         end;
      end loop;
      Out_Len := Pos;
   end Extract_Selection;

end CuBit.UI.Terminal;
