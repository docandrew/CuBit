------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.UI_Metrics;

package body CuBit.UI.Multiline_Edits is
   package M renames CuBit.UI_Metrics;

   Pad_X : constant Natural := 8;
   Pad_Y : constant Natural := 6;

   --  Iterate word-wrapped visual lines of Text fitting in Max_W pixels.
   --  Explicit ASCII.LF starts a new visual line.
   generic
      with procedure On_Line (First, Last : Natural; Has_LF : Boolean);
   procedure Walk_Lines (Text : String; Max_W : Natural);

   procedure Walk_Lines (Text : String; Max_W : Natural) is
      Pos  : Natural := Text'First;
      Lim  : constant Natural := Text'Last;
      CapW : constant Natural := Natural'Max (16, Max_W);
   begin
      if Text'Length = 0 then
         On_Line (1, 0, False);
         return;
      end if;

      while Pos <= Lim loop
         declare
            Para_End : Natural := Pos;
         begin
            while Para_End <= Lim and then Text (Para_End) /= ASCII.LF loop
               Para_End := Para_End + 1;
            end loop;

            declare
               Line_Start : Natural := Pos;
               Line_Lim   : constant Natural := Para_End - 1;
               Hit_LF     : constant Boolean := Para_End <= Lim and then Text (Para_End) = ASCII.LF;
            begin
               if Line_Start > Line_Lim then
                  On_Line (Line_Start, Line_Start - 1, Hit_LF);
               else
                  while Line_Start <= Line_Lim loop
                     declare
                        Cur       : Natural := Line_Start;
                        Last_Fit  : Natural := Line_Start;
                        Last_Spc  : Natural := 0;
                        Fitted    : Boolean := False;
                     begin
                        while Cur <= Line_Lim loop
                           declare
                              W : constant Natural := UI_Text_Width (Text (Line_Start .. Cur));
                           begin
                              if W <= CapW then
                                 Last_Fit := Cur;
                                 Fitted := True;
                                 if Text (Cur) = ' ' then
                                    Last_Spc := Cur;
                                 end if;
                                 Cur := Cur + 1;
                              else
                                 exit;
                              end if;
                           end;
                        end loop;

                        if Cur > Line_Lim then
                           On_Line (Line_Start, Line_Lim, Hit_LF);
                           exit;
                        elsif Last_Spc > Line_Start then
                           On_Line (Line_Start, Last_Spc - 1, False);
                           Line_Start := Last_Spc + 1;
                        elsif Fitted then
                           On_Line (Line_Start, Last_Fit, False);
                           Line_Start := Last_Fit + 1;
                        else
                           On_Line (Line_Start, Line_Start, False);
                           Line_Start := Line_Start + 1;
                        end if;
                     end;
                  end loop;
               end if;

               if Hit_LF and then Para_End = Lim then
                  On_Line (Lim + 1, Lim, False);
               end if;
               Pos := Para_End + 1;
            end;
         end;
      end loop;
   end Walk_Lines;

   procedure Initialize
     (State    : out Edit_State;
      Text     : String;
      Accepted : out Boolean;
      Kind     : Sensitivity := Store.Ordinary)
   is
   begin
      Store.Initialize (State.Buffer, Text, Accepted, Kind);
      State.Scroll_Y := 0;
      State.Content_H := 0;
      State.Preferred_Col := 0;
   end Initialize;

   procedure Wipe (State : in out Edit_State) is
   begin
      Store.Wipe (State.Buffer);
      State.Scroll_Y := 0;
      State.Content_H := 0;
      State.Preferred_Col := 0;
   end Wipe;

   procedure Insert (State : in out Edit_State; Text : String; Changed : out Boolean) is
   begin
      Store.Insert (State.Buffer, Text, Changed);
   end Insert;

   procedure Insert_Newline (State : in out Edit_State; Changed : out Boolean) is
      NL : constant String (1 .. 1) := [1 => ASCII.LF];
   begin
      Store.Insert (State.Buffer, NL, Changed);
   end Insert_Newline;

   procedure Backspace (State : in out Edit_State; Changed : out Boolean) is
   begin
      Store.Backspace (State.Buffer, Changed);
   end Backspace;

   procedure Delete_Forward (State : in out Edit_State; Changed : out Boolean) is
   begin
      Store.Delete_Forward (State.Buffer, Changed);
   end Delete_Forward;

   procedure Move
     (State            : in out Edit_State;
      Direction        : Movement;
      Extend_Selection : Boolean := False)
   is
   begin
      Store.Move (State.Buffer, Direction, Extend_Selection);
   end Move;

   procedure Move_Vertical
     (State            : in out Edit_State;
      Down             : Boolean;
      Extend_Selection : Boolean := False)
   is
      Txt      : constant String := Store.Content (State.Buffer);
      Cur      : constant Natural := Store.Cursor (State.Buffer);
      Line_Beg : Natural := 1;
      Col      : Natural := 0;
   begin
      if Txt'Length = 0 then
         return;
      end if;
      --  Find start of current logical line.
      for I in reverse 1 .. Natural'Min (Cur - 1, Txt'Last) loop
         if Txt (I) = ASCII.LF then
            Line_Beg := I + 1;
            exit;
         end if;
      end loop;
      Col := Saturating_Sub (Cur, Line_Beg);

      if not Down then
         if Line_Beg <= 1 then
            Store.Place_Cursor (State.Buffer, 1, Extend_Selection);
            return;
         end if;
         declare
            Prev_End : constant Natural := Line_Beg - 2; -- char before LF
            Prev_Beg : Natural := 1;
            Target   : Natural;
         begin
            for I in reverse 1 .. Prev_End loop
               if Txt (I) = ASCII.LF then
                  Prev_Beg := I + 1;
                  exit;
               end if;
            end loop;
            Target := Natural'Min (Prev_Beg + Col, Line_Beg - 1);
            Store.Place_Cursor (State.Buffer, Text_Position (Target), Extend_Selection);
         end;
      else
         declare
            Next_LF : Natural := 0;
         begin
            for I in Cur .. Txt'Last loop
               if Txt (I) = ASCII.LF then
                  Next_LF := I;
                  exit;
               end if;
            end loop;
            if Next_LF = 0 then
               Store.Place_Cursor (State.Buffer, Text_Position (Txt'Last + 1), Extend_Selection);
               return;
            end if;
            declare
               Next_Beg : constant Natural := Next_LF + 1;
               Next_End : Natural := Txt'Last + 1;
               Target   : Natural;
            begin
               for I in Next_Beg .. Txt'Last loop
                  if Txt (I) = ASCII.LF then
                     Next_End := I;
                     exit;
                  end if;
               end loop;
               Target := Natural'Min (Next_Beg + Col, Next_End);
               Store.Place_Cursor (State.Buffer, Text_Position (Target), Extend_Selection);
            end;
         end;
      end if;
   end Move_Vertical;

   procedure Select_All (State : in out Edit_State) is
   begin
      Store.Select_All (State.Buffer);
   end Select_All;

   procedure Place_Cursor
     (State            : in out Edit_State;
      Position         : Text_Position;
      Extend_Selection : Boolean := False)
   is
   begin
      Store.Place_Cursor (State.Buffer, Position, Extend_Selection);
   end Place_Cursor;

   procedure Draw
     (C           : Canvas;
      Bounds      : Rect;
      Colors      : Theme;
      State       : in out Edit_State;
      Placeholder : String := "";
      Focused     : Boolean := False;
      Hot         : Boolean := False;
      Enabled     : Boolean := True)
   is
      Inner  : constant Rect := Inset (Bounds, Pad_X, Pad_Y, Pad_X, Pad_Y);
      LH     : constant Positive := Positive'Max (1, M.Line_Height);
      Bg     : constant Color := (if Enabled then Colors.field else Colors.panel);
      Txt    : constant String := Store.Content (State.Buffer);
      Cur    : constant Natural := Store.Cursor (State.Buffer);
      Sel_A  : constant Natural := Store.Selection_First (State.Buffer);
      Sel_B  : constant Natural := Store.Selection_Last (State.Buffer);
      Has_Sel : constant Boolean := Sel_B > Sel_A;
      Lines_Total : Natural := 0;
      Caret_Row   : Natural := 0;
      Caret_Found : Boolean := False;
   begin
      if Is_Empty (Bounds) then
         return;
      end if;

      Draw_Sunken_Box (C, Bounds, Bg, Colors);
      if Focused then
         Stroke_Rect (C, Bounds, Colors.accent, Colors.accent);
      elsif Hot and then Enabled then
         Stroke_Rect (C, Bounds, Blend (Colors.accent, Colors.edge, 110), Colors.edge);
      end if;

      if Is_Empty (Inner) then
         return;
      end if;

      if Txt'Length = 0 then
         State.Content_H := LH;
         State.Scroll_Y := 0;
         declare
            Clip_C  : constant Canvas := With_Clip (C, Inner);
            Place_X : constant Natural :=
              (if Focused and then Enabled then Inner.x + 4 else Inner.x);
            Avail_W : constant Natural :=
              Saturating_Sub (Saturating_Add (Inner.x, Inner.w), Place_X);
         begin
            if Placeholder'Length > 0 and then Avail_W > 0 then
               Draw_UI_Text_Transparent
                 (Clip_C, Place_X, Inner.y, Fit_UI_Text (Placeholder, Avail_W), Colors.muted);
            end if;
            if Focused and then Enabled then
               Fill_Rect
                 (Clip_C,
                  (Inner.x, Inner.y + 2, 2, Saturating_Sub (Natural'Min (LH, Inner.h), 4)),
                  Colors.accent);
            end if;
         end;
         return;
      end if;

      --  Pass 1: measure line count & locate caret row to keep caret visible.
      declare
         procedure Measure_Line (First, Last : Natural; Has_LF : Boolean) is
            pragma Unreferenced (Has_LF);
         begin
            if not Caret_Found then
               if Cur >= First and then Cur <= Last + 1 then
                  Caret_Row := Lines_Total;
                  Caret_Found := True;
               end if;
            end if;
            Lines_Total := Lines_Total + 1;
         end Measure_Line;
         procedure Do_Measure is new Walk_Lines (Measure_Line);
      begin
         Do_Measure (Txt, Inner.w);
      end;

      State.Content_H := Lines_Total * LH;
      declare
         Max_Scroll : constant Natural := Saturating_Sub (State.Content_H, Inner.h);
      begin
         if Focused and then Caret_Found then
            declare
               Caret_Top : constant Natural := Caret_Row * LH;
               Caret_Bot : constant Natural := Caret_Top + LH;
            begin
               if Caret_Top < State.Scroll_Y then
                  State.Scroll_Y := Caret_Top;
               elsif Caret_Bot > State.Scroll_Y + Inner.h then
                  State.Scroll_Y := Saturating_Sub (Caret_Bot, Inner.h);
               end if;
            end;
         end if;
         if State.Scroll_Y > Max_Scroll then
            State.Scroll_Y := Max_Scroll;
         end if;
      end;

      --  Pass 2: paint visible lines, selection highlight, and caret.
      declare
         Clip_C     : constant Canvas := With_Clip (C, Inner);
         Row        : Natural := 0;
         Caret_Draw : Boolean := False;
         Ink        : constant Color := (if Enabled then Colors.text else Colors.muted);

         procedure Paint_Line (First, Last : Natural; Has_LF : Boolean) is
            pragma Unreferenced (Has_LF);
            Top_Rel : constant Integer := Integer (Row * LH) - Integer (State.Scroll_Y);
            Bot_Rel : constant Integer := Top_Rel + Integer (LH);
         begin
            if Bot_Rel > 0 and then Top_Rel < Integer (Inner.h) then
               declare
                  Y : constant Natural :=
                    (if Top_Rel >= 0 then Inner.y + Natural (Top_Rel) else Inner.y);
                  Line_Str : constant String :=
                    (if Last >= First and then First >= Txt'First and then Last <= Txt'Last
                     then Txt (First .. Last)
                     else "");
               begin
                  if Has_Sel and then Line_Str'Length > 0 then
                     declare
                        S0 : constant Natural := Natural'Max (Sel_A, First);
                        S1 : constant Natural := Natural'Min (Sel_B - 1, Last);
                     begin
                        if S1 >= S0 then
                           declare
                              X0 : constant Natural :=
                                Inner.x + UI_Text_Caret_X (Line_Str, S0 - First);
                              X1 : constant Natural :=
                                Inner.x + UI_Text_Caret_X (Line_Str, S1 - First + 1);
                              SW : constant Natural := Saturating_Sub (X1, X0);
                           begin
                              if SW > 0 then
                                 Fill_Rect (Clip_C, (X0, Y, SW, LH), Colors.selection);
                              end if;
                           end;
                        end if;
                     end;
                  end if;

                  if Line_Str'Length > 0 then
                     Draw_UI_Text_Transparent (Clip_C, Inner.x, Y, Line_Str, Ink);
                  end if;

                  if Focused and then Enabled and then not Caret_Draw
                    and then Cur >= First and then Cur <= Last + 1
                  then
                     declare
                        CX : constant Natural :=
                          Natural'Min
                            (Saturating_Sub (Saturating_Add (Inner.x, Inner.w), 2),
                             Inner.x + UI_Text_Caret_X (Line_Str, Saturating_Sub (Cur, First)));
                     begin
                        Fill_Rect (Clip_C, (CX, Y + 2, 2, Saturating_Sub (LH, 4)), Colors.accent);
                        Caret_Draw := True;
                     end;
                  end if;
               end;
            end if;
            Row := Row + 1;
         end Paint_Line;

         procedure Do_Paint is new Walk_Lines (Paint_Line);
      begin
         Do_Paint (Txt, Inner.w);
      end;
   end Draw;

   function Position_At
     (Bounds : Rect;
      State  : Edit_State;
      X, Y   : Natural) return Text_Position
   is
      Inner  : constant Rect := Inset (Bounds, Pad_X, Pad_Y, Pad_X, Pad_Y);
      LH     : constant Positive := Positive'Max (1, M.Line_Height);
      Txt    : constant String := Store.Content (State.Buffer);
      Rel_Y  : constant Natural := Saturating_Sub (Y, Inner.y) + State.Scroll_Y;
      Target : constant Natural := Rel_Y / LH;
      Rel_X  : constant Natural := Saturating_Sub (X, Inner.x);
      Row    : Natural := 0;
      Result : Text_Position := 1;
      Found  : Boolean := False;

      procedure Visit_Line (First, Last : Natural; Has_LF : Boolean) is
         pragma Unreferenced (Has_LF);
      begin
         if not Found then
            declare
               Line_Str : constant String :=
                 (if Last >= First and then First >= Txt'First and then Last <= Txt'Last
                  then Txt (First .. Last)
                  else "");
               Off : constant Natural := UI_Text_Position_At (Line_Str, Rel_X);
               Pos : constant Natural := Natural'Min (Txt'Last + 1, First + Off);
            begin
               Result := Text_Position (Natural'Max (1, Pos));
               if Row = Target then
                  Found := True;
               end if;
            end;
         end if;
         Row := Row + 1;
      end Visit_Line;

      procedure Do_Walk is new Walk_Lines (Visit_Line);
   begin
      if Txt'Length = 0 or else Is_Empty (Inner) then
         return 1;
      end if;
      Do_Walk (Txt, Inner.w);
      return Result;
   end Position_At;

end CuBit.UI.Multiline_Edits;
