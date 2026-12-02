------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
with Client_Text_Encoding;
with CuBit.UI.Keycaps;
with CuBit.UI.Standard_Keys;
with CuBit.UI.Widgets;

package body CuBit.UI.Message_Dialogs is
   package Keys renames CuBit.Keys;
   package Ed renames CuBit.UI.Editor;
   use type Keys.Chord, Keys.Key;
   use type CuBit.UI.Controls.Pointer_Action;

   OK_CAPTION : constant String := "OK";
   CANCEL_CAPTION : constant String := "Cancel";
   ELLIPSIS : constant String := "...";
   LINE_GAP : constant := CuBit.UI_Metrics.Space_XS;

   function Has_Cancel (D : Dialog) return Boolean is (D.Kind /= Alert);

   --  Text's first Count bytes, cut back so no character is split.
   function Whole (Text : String; Count : Natural) return String is
     (Text (Text'First .. Text'First + Client_Text_Encoding.Whole_Characters (Text, Count) - 1));

   --  A control is a space, but a line break (LF, CR LF or CR), which is
   --  kept as one LF: the message's own lines start new lines.
   function Spaced (Text : String) return String is
      Result : String (1 .. Text'Length) := [others => ' '];
      Last : Natural := 0;
   begin
      for I in Text'Range loop
         if Text (I) = ASCII.LF and then I > Text'First and then Text (I - 1) = ASCII.CR then
            null;   --  CR LF: the CR made it
         elsif Text (I) in ASCII.LF | ASCII.CR then
            Last := Last + 1;
            Result (Last) := ASCII.LF;
         else
            Last := Last + 1;
            Result (Last) := (if Text (I) < ' ' or else Text (I) = ASCII.DEL then ' ' else Text (I));
         end if;
      end loop;
      return Result (1 .. Last);
   end Spaced;

   function One_Line_Of (Text : String) return String is
     ([for C of Text => (if C < ' ' or else C = ASCII.DEL then ' ' else C)]);

   procedure Open (D : out Dialog; Kind : Dialog_Kind; Title, Message : String; Default_Text : String := "") is
      --  The title is one line.
      One_Line : constant String := One_Line_Of (Title);
      Kept_Title : constant String := Whole (One_Line, MAXIMUM_TITLE);
      Kept : constant String := Whole (Spaced (Message), MAXIMUM_MESSAGE);
      Accepted_Text : Boolean;
   begin
      D := (others => <>);
      D.Open_Now := True;
      D.Kind := Kind;
      D.Title_Length := Kept_Title'Length;
      D.Title (1 .. D.Title_Length) := Kept_Title;
      D.Text_Length := Kept'Length;
      D.Text (1 .. D.Text_Length) := Kept;
      if Kind = Prompt then
         Ed.Initialize (D.Field, Whole (One_Line_Of (Default_Text), Ed.MAX_TEXT_LENGTH), Accepted_Text);
         Ed.Select_All (D.Field);
         D.Focus_On := Field_Focus;
      else
         D.Focus_On := Accept_Focus;
      end if;
   end Open;

   procedure Close (D : in out Dialog) is
   begin
      D.Open_Now := False;
      D.Pressed := No_Press;
   end Close;

   function Is_Open (D : Dialog) return Boolean is (D.Open_Now);
   function Kind_Of (D : Dialog) return Dialog_Kind is (D.Kind);
   function Focused (D : Dialog) return Focus is (D.Focus_On);
   function Title (D : Dialog) return String is (D.Title (1 .. D.Title_Length));
   function Message (D : Dialog) return String is (D.Text (1 .. D.Text_Length));
   function Line_Count (D : Dialog) return Natural is (D.Lines_Shown);
   function Response (D : Dialog) return String is (if D.Kind = Prompt then Ed.Content (D.Field) else "");
   function Area (D : Dialog) return Rect is (if D.Open_Now then D.Box else (others => 0));

   --  The focus order: the field (a prompt's), OK, Cancel (not an alert's).
   function Next (D : Dialog; From : Focus) return Focus is
     (case From is
        when Field_Focus => Accept_Focus,
        when Accept_Focus => (if Has_Cancel (D) then Cancel_Focus elsif D.Kind = Prompt then Field_Focus
                              else Accept_Focus),
        when Cancel_Focus => (if D.Kind = Prompt then Field_Focus else Accept_Focus));
   function Previous (D : Dialog; From : Focus) return Focus is
     (case From is
        when Field_Focus => (if Has_Cancel (D) then Cancel_Focus else Accept_Focus),
        when Accept_Focus => (if D.Kind = Prompt then Field_Focus elsif Has_Cancel (D) then Cancel_Focus
                              else Accept_Focus),
        when Cancel_Focus => Accept_Focus);

   procedure Handle_Key (D : in out Dialog; Pressed : Keys.Chord; Result : out Answer) is
      Changed : Boolean;
      Shift : constant Boolean := Pressed.Modifiers (Keys.Shift);
      Control : constant Boolean := Pressed.Modifiers (Keys.Ctrl);
   begin
      Result := No_Answer;
      if not D.Open_Now then
         return;
      end if;
      if Pressed = CuBit.UI.Standard_Keys.Accept_Default then
         Result := Accepted;
      elsif Pressed = CuBit.UI.Standard_Keys.Cancel then
         Result := (if Has_Cancel (D) then Cancelled else Accepted);
      elsif Pressed.Pressed = Keys.Tab and then not Control then
         D.Focus_On := (if Shift then Previous (D, D.Focus_On) else Next (D, D.Focus_On));
      elsif D.Focus_On = Field_Focus then
         case Pressed.Pressed is
            when Keys.Backspace => Ed.Backspace (D.Field, Changed);
            when Keys.Delete => Ed.Delete_Forward (D.Field, Changed);
            when Keys.Left => Ed.Move (D.Field, (if Control then Ed.Move_Word_Left else Ed.Move_Left), Shift);
            when Keys.Right => Ed.Move (D.Field, (if Control then Ed.Move_Word_Right else Ed.Move_Right), Shift);
            when Keys.Home => Ed.Move (D.Field, Ed.Move_Start, Shift);
            when Keys.End_Key => Ed.Move (D.Field, Ed.Move_End, Shift);
            when Keys.A => if Control then Ed.Select_All (D.Field); end if;
            when others => null;
         end case;
      elsif Pressed = (+Keys.Space) then
         Result := (if D.Focus_On = Cancel_Focus then Cancelled else Accepted);
      elsif Pressed.Pressed in Keys.Left | Keys.Right and then Has_Cancel (D) then
         --  Between the two buttons, as the arrows move along a row.
         D.Focus_On := (if D.Focus_On = Accept_Focus then Cancel_Focus else Accept_Focus);
      end if;
      if Result /= No_Answer then
         Close (D);
      end if;
   end Handle_Key;

   procedure Handle_Text (D : in out Dialog; Text : String) is
      Changed : Boolean;
   begin
      if D.Open_Now and then D.Kind = Prompt and then D.Focus_On = Field_Focus then
         --  UTF-8 as typed, on one line.
         Ed.Insert (D.Field, One_Line_Of (Text), Changed);
      end if;
   end Handle_Text;

   procedure Handle_Pointer
     (D : in out Dialog; Action : CuBit.UI.Controls.Pointer_Action; X, Y : Natural; Result : out Answer)
   is
      On_Accept : constant Boolean := Point_In_Rect (X, Y, D.Accept_Box);
      On_Cancel : constant Boolean := Has_Cancel (D) and then Point_In_Rect (X, Y, D.Cancel_Box);
   begin
      Result := No_Answer;
      if not D.Open_Now then
         return;
      end if;
      case Action is
         when CuBit.UI.Controls.Pointer_Press =>
            D.Pressed := (if On_Accept then Accept_Press elsif On_Cancel then Cancel_Press else No_Press);
            if D.Kind = Prompt and then Point_In_Rect (X, Y, D.Field_Box) then
               D.Focus_On := Field_Focus;
            elsif D.Pressed = Accept_Press then
               D.Focus_On := Accept_Focus;
            elsif D.Pressed = Cancel_Press then
               D.Focus_On := Cancel_Focus;
            end if;
         when CuBit.UI.Controls.Pointer_Release =>
            if D.Pressed = Accept_Press and then On_Accept then
               Result := Accepted;
            elsif D.Pressed = Cancel_Press and then On_Cancel then
               Result := Cancelled;
            end if;
            D.Pressed := No_Press;
         when CuBit.UI.Controls.Pointer_Cancel =>
            D.Pressed := No_Press;
         when CuBit.UI.Controls.Pointer_Move =>
            null;
      end case;
      if Result /= No_Answer then
         Close (D);
      end if;
   end Handle_Pointer;

   function Button_Width (Caption : String; Hint : Keys.Chord) return Natural is
     (CuBit.UI.Widgets.Button_Width (Caption, Hint));

   procedure Layout (D : in out Dialog; Window : Rect) is
      Text_Width : constant Natural := WIDTH - 2 * PADDING;
      Line_Height : constant Natural := UI_Text_Height + LINE_GAP;
      Start : Positive := 1;
   begin
      --  Word-wrap the message: break at its own line breaks, at the last
      --  space that fits, or between characters when one word is wider
      --  than a line.
      D.Lines_Shown := 0;
      D.Cut := False;
      while Start <= D.Text_Length loop
         if D.Lines_Shown = MAXIMUM_LINES then
            D.Cut := True;
            exit;
         end if;
         declare
            Text : String renames D.Text (1 .. D.Text_Length);
            --  The line so far is Start .. Last (Start - 1: empty).
            Last : Natural := Start - 1;
            Break : Natural := 0;
            Next : Natural;
            Ended : Boolean := False;
         begin
            while Last < D.Text_Length loop
               if Text (Last + 1) = ASCII.LF then
                  Ended := True;
                  exit;
               end if;
               Next := Client_Text_Encoding.Character_Last (Text, Last + 1);
               --  The first character goes in whatever its width.
               exit when Last >= Start and then UI_Text_Width (Text (Start .. Next)) > Text_Width;
               Last := Next;
               if Text (Last) = ' ' then
                  Break := Last;
               end if;
            end loop;
            if not Ended and then Last < D.Text_Length and then Break > Start then
               Last := Break - 1;
            end if;
            D.Lines_Shown := D.Lines_Shown + 1;
            D.Lines (D.Lines_Shown) := (Start, Last);
            Start := Last + 1;
            if Ended then
               Start := Start + 1;   --  past the LF
            else
               while Start <= D.Text_Length and then Text (Start) = ' ' loop
                  Start := Start + 1;
               end loop;
            end if;
         end;
      end loop;
      declare
         Field_Height : constant Natural := (if D.Kind = Prompt then BUTTON_HEIGHT + PADDING else 0);
         Height : constant Natural :=
           TITLE_HEIGHT + PADDING + Natural'Max (D.Lines_Shown, 1) * Line_Height + PADDING + Field_Height
           + BUTTON_HEIGHT + PADDING;
         Box_Width : constant Natural := Natural'Min (WIDTH, Window.w);
         X : constant Natural := Window.x + (Window.w - Box_Width) / 2;
         Y : constant Natural := Window.y + (if Window.h > Height then (Window.h - Height) / 3 else 0);
         Buttons_Y : constant Natural := Y + Height - PADDING - BUTTON_HEIGHT;
         OK_Width : constant Natural := Button_Width (OK_CAPTION, CuBit.UI.Standard_Keys.Accept_Default);
         Cancel_Width : constant Natural := Button_Width (CANCEL_CAPTION, CuBit.UI.Standard_Keys.Cancel);
         Right : constant Natural := X + Box_Width - PADDING;
      begin
         D.Box := (X, Y, Box_Width, Height);
         --  The default button on the right; Cancel to its left.
         D.Accept_Box := (Right - OK_Width, Buttons_Y, OK_Width, BUTTON_HEIGHT);
         D.Cancel_Box :=
           (if Has_Cancel (D) then (D.Accept_Box.x - BUTTON_GAP - Cancel_Width, Buttons_Y, Cancel_Width, BUTTON_HEIGHT)
            else (others => 0));
         D.Field_Box :=
           (if D.Kind = Prompt
            then (X + PADDING, Buttons_Y - PADDING - BUTTON_HEIGHT, Box_Width - 2 * PADDING, BUTTON_HEIGHT)
            else (others => 0));
      end;
   end Layout;

   procedure Draw_Dialog_Button
     (C : Canvas; R : Rect; Colors : Theme; Caption : String; Hint : Keys.Chord; Pressed, Hot, Focused : Boolean)
   is
      Text_Width : constant Natural := UI_Text_Width (Caption);
      Group : constant Natural := Text_Width + CuBit.UI.Widgets.HINT_GAP + CuBit.UI.Keycaps.Width (Hint);
      X : constant Natural := R.x + (if R.w > Group then (R.w - Group) / 2 else 0);
      Clipped : constant Canvas := With_Clip (C, R);
   begin
      Draw_Button_Frame
        (C, R, Colors, (if Pressed then Button_Pressed elsif Hot then Button_Hot else Button_Normal));
      Draw_UI_Text_Transparent (Clipped, X, R.y + (R.h - Natural'Min (R.h, UI_Text_Height)) / 2, Caption, Colors.text);
      CuBit.UI.Keycaps.Draw
        (Clipped, X + Text_Width + CuBit.UI.Widgets.HINT_GAP,
         R.y + (R.h - Natural'Min (R.h, CuBit.UI.Keycaps.Height)) / 2, CuBit.UI.Keycaps.Persistent (Hint), Colors);
      if Focused then
         Draw_Focus_Ring (C, R, Colors);
      end if;
   end Draw_Dialog_Button;

   procedure Draw (C : Canvas; D : in out Dialog; Window : Rect; Colors : Theme; Hot_X, Hot_Y : Natural) is
      Line_Height : constant Natural := UI_Text_Height + LINE_GAP;
   begin
      if not D.Open_Now then
         return;
      end if;
      Layout (D, Window);
      --  A shadow, the box and its title.
      Fill_Rect (C, (D.Box.x + 2, D.Box.y + 2, D.Box.w, D.Box.h), Colors.darkShadow);
      Draw_Pane (C, D.Box, Colors, D.Title (1 .. D.Title_Length));
      for K in 1 .. D.Lines_Shown loop
         declare
            Span : constant Line_Span := D.Lines (K);
            Text : constant String :=
              D.Text (Span.First .. Span.Last) & (if K = D.Lines_Shown and then D.Cut then ELLIPSIS else "");
         begin
            Draw_UI_Text_Transparent
              (With_Clip (C, D.Box), D.Box.x + PADDING, D.Box.y + TITLE_HEIGHT + PADDING + (K - 1) * Line_Height,
               Text, Colors.text);
         end;
      end loop;
      if D.Kind = Prompt then
         Draw_Text_Edit_Field
           (C, D.Field_Box, Colors, Ed.Content (D.Field), Ed.Cursor (D.Field) - 1, Ed.Selection_First (D.Field) - 1,
            Ed.Selection_Last (D.Field) - 1, D.Focus_On = Field_Focus, False);
      end if;
      Draw_Dialog_Button
        (C, D.Accept_Box, Colors, OK_CAPTION, CuBit.UI.Standard_Keys.Accept_Default, D.Pressed = Accept_Press,
         Point_In_Rect (Hot_X, Hot_Y, D.Accept_Box), D.Focus_On = Accept_Focus);
      if Has_Cancel (D) then
         Draw_Dialog_Button
           (C, D.Cancel_Box, Colors, CANCEL_CAPTION, CuBit.UI.Standard_Keys.Cancel, D.Pressed = Cancel_Press,
            Point_In_Rect (Hot_X, Hot_Y, D.Cancel_Box), D.Focus_On = Cancel_Focus);
      end if;
   end Draw;
end CuBit.UI.Message_Dialogs;
