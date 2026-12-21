--  Hosted tests for the toolkit's layout containers (UI-033): the proved
--  distribution (Box_Distribution) against random inputs, including what
--  is tested rather than proved (expanding children fill the box exactly);
--  rows, columns, grids and wrapping labels measured with the real UI font
--  (CuBit.UI.Boxes) at narrow and wide sizes and with long labels; and the
--  read-only text field (CuBit.UI.Text_Views): scrolling, following the
--  end, selecting by pointer and keys.
with Ada.Text_IO;
with Interfaces;
with Ada.Numerics.Discrete_Random;
with CuBit.Keys;
with CuBit.Locale;
with CuBit.UI; use CuBit.UI;
with CuBit.UI.Boxes;
with CuBit.UI.Text_Views;
with CuBit.UI_Metrics;
with Box_Distribution;
procedure Layout_Tests is
   package BD renames Box_Distribution;
   package B renames CuBit.UI.Boxes;
   package TV renames CuBit.UI.Text_Views;
   package M renames CuBit.UI_Metrics;
   use type BD.Fit, BD.Policy;
   Checks : Natural := 0;
   procedure Check (Condition : Boolean; What : String) is
   begin
      if not Condition then
         raise Program_Error with "FAIL: " & What;
      end if;
      Checks := Checks + 1;
   end Check;
   function Inside (Inner, Outer : Rect) return Boolean is
     (Inner.x >= Outer.x and then Inner.y >= Outer.y and then
      Inner.x + Inner.w <= Outer.x + Outer.w and then Inner.y + Inner.h <= Outer.y + Outer.h);

   ---------------------------------------------------------------------------
   --  Box_Distribution, random inputs
   ---------------------------------------------------------------------------
   procedure Random_Distributions is
      subtype Small is Natural range 0 .. 400;
      package Random_Small is new Ada.Numerics.Discrete_Random (Small);
      G : Random_Small.Generator;
      function Draw (Limit : Natural) return Natural is (Random_Small.Random (G) mod (Limit + 1));
      Cases : constant := 20_000;
      Maximum_Children : constant := 12;
   begin
      Random_Small.Reset (G, 33);
      for Case_Number in 1 .. Cases loop
         declare
            Count : constant Natural := Draw (Maximum_Children);
            Hints : BD.Hint_Array (1 .. Count);
            Spans : BD.Span_Array (1 .. Count);
            Status : BD.Fit;
            Start : constant Natural := Draw (100);
            Spacing : constant Natural := Draw (12);
            Available : constant Natural := Draw (400) * 3;
            Expanding_Children : Boolean := False;
            Preferred_Total : Natural := 0;
         begin
            for I in Hints'Range loop
               declare
                  Least : constant Natural := Draw (60);
                  Kind : constant BD.Policy := BD.Policy'Val (Draw (2));
                  Wanted : constant Natural := (if Kind = BD.Fixed then Least else Least + Draw (80));
               begin
                  Hints (I) := (Least, Wanted, Kind, 1 + Draw (4));
                  Expanding_Children := Expanding_Children or else Kind = BD.Expanding;
                  Preferred_Total := Preferred_Total + Wanted + (if I > 1 then Spacing else 0);
               end;
            end loop;
            BD.Distribute (Hints, Start, Available, Spacing, Spans, Status);
            Check ((Status = BD.Fits) = (BD.Required (Hints, Spacing) <= Available), "fit verdict");
            for I in Spans'Range loop
               Check (Spans (I).Length >= Hints (I).Minimum, "minimum kept");
               if Hints (I).Kind /= BD.Expanding then
                  Check (Spans (I).Length <= Hints (I).Preferred, "no growth past preferred");
               end if;
               if I > Spans'First then
                  Check (Spans (I).Offset = Spans (I - 1).Offset + Spans (I - 1).Length + Spacing, "no overlap");
               end if;
            end loop;
            if Count > 0 and then Status = BD.Fits then
               Check (Spans (Count).Offset + Spans (Count).Length <= Start + Available, "inside the box");
               --  Tested, not proved: expanding children fill the box; and
               --  with room for everyone's preferred length, the others get it.
               if Expanding_Children and then Preferred_Total <= Available then
                  Check (Spans (Count).Offset + Spans (Count).Length = Start + Available, "expanding fills");
               end if;
               if Preferred_Total <= Available then
                  for I in Spans'Range loop
                     if Hints (I).Kind /= BD.Expanding then
                        Check (Spans (I).Length = Hints (I).Preferred, "preferred given when room");
                     end if;
                  end loop;
               end if;
            end if;
         end;
      end loop;
      --  Stretch factors share the rest 1 : 3.
      declare
         Hints : constant BD.Hint_Array :=
           [(0, 0, BD.Expanding, 1), (0, 0, BD.Expanding, 3)];
         Spans : BD.Span_Array (1 .. 2);
         Status : BD.Fit;
      begin
         BD.Distribute (Hints, 0, 400, 0, Spans, Status);
         Check (Spans (1).Length = 100 and Spans (2).Length = 300, "stretch 1:3");
      end;
   end Random_Distributions;

   ---------------------------------------------------------------------------
   --  Boxes
   ---------------------------------------------------------------------------
   Status_Id : constant := 1;
   Apply_Id : constant := 2;
   Revert_Id : constant := 3;
   Page_Id : constant := 4;
   List_Id : constant := 5;
   Title_Id : constant := 6;
   Long_Text : constant String :=
     "Best mode 1920 x 1080; Auto keeps the firmware mode at startup (desktop.display.mode = Auto)";

   --  A page: a title, a list that expands, a wrapping note, and a row of
   --  a status line with two buttons pushed right.
   procedure Page (T : in out B.Tree; Title : String) is
   begin
      B.Clear (T);
      B.Begin_Column (T, Page_Id, Margin => M.Space_XL, Width_Growth => B.Fill, Height_Growth => B.Fill);
      B.Add_Label (T, Title, Id => Title_Id);
      B.Add_Block (T, List_Id, (200, 300, BD.Expanding, 1), (100, 150, BD.Expanding, 1));
      B.Add_Wrapping_Label (T, Long_Text, B.Muted_Text);
      B.Begin_Row (T);
      B.Add_Wrapping_Label (T, "Choose a mode and Apply; refused modes show why", Id => Status_Id);
      B.Add_Button (T, "Apply", Apply_Id);
      B.Add_Button (T, "Revert", Revert_Id);
      B.End_Box (T);
      B.End_Box (T);
   end Page;

   procedure Boxes_Tests is
      T : B.Tree (32, 1024);
      Least, Wanted : B.Size;
   begin
      Page (T, "Monitor");
      Check (not B.Overflowed (T), "balanced tree");
      B.Measure (T, Least, Wanted);
      Check (Least.Width > 0 and Wanted.Width >= Least.Width and Wanted.Height >= Least.Height, "sizes");
      Check (Least.Width >= 200 + 2 * M.Space_XL, "the list's minimum counts");
      --  Narrow (the minimum), natural and wide windows all fit; every
      --  widget inside the window, the buttons side by side at the right.
      for Shape in 1 .. 3 loop
         declare
            Window : constant Rect :=
              (case Shape is
                 when 1 => (10, 20, Least.Width, Least.Height),
                 when 2 => (10, 20, Wanted.Width, Wanted.Height),
                 when others => (10, 20, 2 * Wanted.Width, 2 * Wanted.Height));
            Apply : Rect;
            Revert : Rect;
            Status : Rect;
         begin
            B.Arrange (T, Window);
            Check (B.Fits (T), "fits at shape" & Shape'Image);
            Apply := B.Bounds (T, Apply_Id);
            Revert := B.Bounds (T, Revert_Id);
            Status := B.Bounds (T, Status_Id);
            for Id in Status_Id .. Title_Id loop
               Check (Inside (B.Bounds (T, Id), Window), "inside at shape" & Shape'Image);
            end loop;
            Check (Apply.x + Apply.w + M.Space_M = Revert.x, "buttons a gap apart");
            Check (Revert.x + Revert.w = Window.x + Window.w - M.Space_XL, "pushed to the right margin");
            Check (Status.x + Status.w + M.Space_M = Apply.x, "status takes the rest");
            Check (Apply.w >= UI_Text_Width ("Apply") + 2 * BUTTON_TEXT_INSET and Apply.h = M.Control_Height,
                   "a button sized from its label");
            Check (B.Hit (T, Apply.x + 1, Apply.y + 1) = Apply_Id and B.Hit (T, Window.x, Window.y) = B.No_Id,
                   "hit by identity");
            if Shape = 3 then
               Check (B.Bounds (T, List_Id).w = Window.w - 2 * M.Space_XL, "the list expands to the window");
            end if;
         end;
      end loop;
      --  One pixel narrower than the minimum: a typed "too small", not an overlap.
      B.Arrange (T, (0, 0, Least.Width - 1, Least.Height));
      Check (not B.Fits (T), "too small reported");
      --  Wrapping: narrower means more lines, each fitting its width.
      declare
         Wide_Lines : constant Natural := B.Line_Count (Long_Text, B.Body_Text, 2_000);
         Narrow_Lines : constant Natural := B.Line_Count (Long_Text, B.Body_Text, B.Wrap_Minimum_Width);
         Joined : Natural := 0;
         procedure Line (First, Last : Natural) is
         begin
            Check (B.Text_Width (Long_Text (First .. Last), B.Body_Text) <= B.Wrap_Minimum_Width, "line fits");
            Check (Long_Text (First) /= ' ' and Long_Text (Last) /= ' ', "lines trimmed");
            Joined := Joined + (Last - First + 1);
         end Line;
         procedure Lines is new B.Wrap (Line);
      begin
         Check (Wide_Lines = 1 and Narrow_Lines > 2, "wraps when narrow");
         Lines (Long_Text, B.Body_Text, B.Wrap_Minimum_Width);
         Check (Joined + Narrow_Lines - 1 = Long_Text'Length, "no characters lost");
         --  A word wider than the line breaks between characters.
         Check (B.Line_Count ("Supercalifragilistic", B.Body_Text, M.Base_Em) > 1, "long word broken");
         Check (B.Line_Count ("", B.Body_Text, M.Base_Em) = 0, "empty text, no lines");
      end;
      --  The wrapped label's height at the minimum width: whole lines.
      B.Arrange (T, (0, 0, Least.Width, Least.Height));
      --  A long one-line label raises the minimum width (never cut).
      B.Clear (T);
      B.Begin_Column (T, Page_Id);
      B.Add_Label (T, Long_Text, Id => Title_Id);
      B.End_Box (T);
      B.Measure (T, Least, Wanted);
      Check (Least.Width = UI_Text_Width (Long_Text), "a label's width is its text's");
      --  Grids: columns as wide as their widest cell, rows aligned.
      B.Clear (T);
      B.Begin_Grid (T, Columns => 2, Id => Page_Id, Spacing => M.Space_L);
      B.Add_Label (T, "HDMI", Id => 11);
      B.Add_Label (T, "LG ULTRAGEAR+", Id => 12);
      B.Add_Label (T, "DisplayPort", Id => 13);
      B.Add_Label (T, "U2720Q", Id => 14);
      B.End_Box (T);
      B.Measure (T, Least, Wanted);
      B.Arrange (T, (0, 0, Wanted.Width, Wanted.Height));
      Check (B.Bounds (T, 12).x = B.Bounds (T, 14).x, "a grid column lines up");
      Check (B.Bounds (T, 12).x = UI_Text_Width ("DisplayPort") + M.Space_L, "measured column");
      Check (B.Bounds (T, 13).y = B.Bounds (T, 11).y + M.Line_Height + M.Space_XS, "rows a gap apart");
      Check (Least.Width = UI_Text_Width ("DisplayPort") + M.Space_L + UI_Text_Width ("LG ULTRAGEAR+"),
             "grid width");
      --  Shrink-wrapped columns of filling buttons are as wide as the widest.
      B.Clear (T);
      B.Begin_Row (T, Spacing => 0, Align => B.Align_Start);
      B.Begin_Column (T, Page_Id, Width_Growth => B.Shrink_Wrap);
      B.Add_Tab (T, "Appearance", 21);
      B.Add_Tab (T, "Date & Time", 22);
      B.End_Box (T);
      B.Add_Glue (T);
      B.End_Box (T);
      B.Arrange (T, (0, 0, 800, 200));
      Check (B.Bounds (T, 21).w = B.Bounds (T, 22).w and B.Bounds (T, Page_Id).w < 800 / 2,
             "tabs share the sidebar's width, which does not grow");
      Check (B.Bounds (T, 22).w >= UI_Text_Width ("Date & Time") + TAB_TEXT_LEFT + TAB_TEXT_INSET,
             "a tab shows its whole label");
      --  UI-035: the wheel goes to the scrolling block under the pointer.
      B.Clear (T);
      B.Begin_Row (T, Spacing => 0);
      B.Add_Block (T, 31, BD.Fixed_Hint (100), BD.Fixed_Hint (50), Scrolls => True);
      B.Add_Block (T, 32, BD.Fixed_Hint (100), BD.Fixed_Hint (50));
      B.End_Box (T);
      B.Arrange (T, (0, 0, 200, 50));
      Check (B.Scroll_Target (T, 10, 10) = 31, "the scrolling block takes the wheel");
      Check (B.Scroll_Target (T, 110, 10) = B.No_Id, "a block that does not scroll does not");
      Check (B.Scroll_Target (T, 10, 60) = B.No_Id, "nor does empty space");
      declare
         Named : Natural := 0;
         procedure Count (Id : B.Widget_Id; Box : Rect) is
         begin
            Check (Box = B.Bounds (T, Id), "visited at its place");
            Named := Named + 1;
         end Count;
         procedure Each is new B.Visit_Named (Count);
      begin
         Each (T);
         Check (Named = 2, "every named widget visited");
      end;
      --  Capacity is refused, never silently cut; unbalanced boxes too.
      declare
         Tiny : B.Tree (2, 8);
      begin
         B.Clear (Tiny);
         B.Begin_Column (Tiny);
         B.Add_Label (Tiny, "one");
         B.Add_Label (Tiny, "two");
         B.End_Box (Tiny);
         Check (B.Overflowed (Tiny), "node capacity refused");
         B.Clear (Tiny);
         B.Begin_Column (Tiny);
         B.Add_Label (Tiny, "a label longer than eight");
         B.End_Box (Tiny);
         Check (B.Overflowed (Tiny), "text capacity refused");
         B.Clear (Tiny);
         B.Begin_Column (Tiny);
         Check (B.Overflowed (Tiny), "an open box is incomplete");
      end;
   end Boxes_Tests;

   ---------------------------------------------------------------------------
   --  Text views
   ---------------------------------------------------------------------------
   procedure Text_View_Tests is
      Lines : constant := 40;
      function Log (Count : Natural) return String is
        (if Count = 0 then "" elsif Count = 1 then "0:00:01  evaluate (logs.recent): ok"
         else Log (Count - 1) & ASCII.LF & "0:00:" & (if Count < 10 then "0" else "") &
              Count'Image (2 .. Count'Image'Length) & "  evaluate: ok");
      Text : constant String := Log (Lines);
      Box : constant Rect := (10, 10, 400, TV.Height_Hint (8, 8).Minimum);
      V : TV.View;
      Handled : Boolean;
      Pitch : constant Positive := TV.Line_Pitch;
      Text_Left : constant Natural := Box.x + Multiline_Text_Left;
      Text_Top : constant Natural := Box.y + Multiline_Text_Top;
   begin
      Check (TV.Line_Count (Text) = Lines and TV.Visible_Lines (Box) = 8, "lines and the view's height");
      TV.Sync (V, Text, Box);
      Check (V.First_Line = Lines - 7 and V.Follow_End, "a log opens at its end");
      --  New text at the end scrolls into view while following...
      TV.Sync (V, Text & ASCII.LF & "0:01:00  build: ok", Box);
      Check (V.First_Line = Lines - 6, "follows the end");
      --  ... not once scrolled back (the wheel, keys).
      TV.Wheel (V, Text & ASCII.LF & "0:01:00  build: ok", Box, 1);
      Check (V.First_Line = Lines - 6 - TV.Wheel_Lines and not V.Follow_End, "the wheel scrolls up");
      TV.Sync (V, Text & ASCII.LF & "0:01:00  build: ok" & ASCII.LF & "0:01:01  build: ok", Box);
      Check (V.First_Line = Lines - 6 - TV.Wheel_Lines, "a scrolled view keeps its place");
      TV.Key (V, Text, Box, CuBit.Keys.Home, False, False, Handled);
      Check (Handled and V.First_Line = 1, "Home");
      TV.Key (V, Text, Box, CuBit.Keys.Up, False, False, Handled);
      Check (V.First_Line = 1, "stops at the start");
      TV.Key (V, Text, Box, CuBit.Keys.End_Key, False, False, Handled);
      Check (V.First_Line = Lines - 7 and V.Follow_End, "End follows again");
      --  Drag-select the first two lines' start: from line 1 column 0 to line 2 column 4.
      TV.Key (V, Text, Box, CuBit.Keys.Home, False, False, Handled);
      TV.Pointer (V, Text, Box, Text_Left, Text_Top + 1, True, True, False, False);
      TV.Pointer (V, Text, Box, Text_Left + 4 * M.Mono_Advance, Text_Top + Pitch + 1, True, False, False, False);
      TV.Pointer (V, Text, Box, Text_Left + 4 * M.Mono_Advance, Text_Top + Pitch + 1, False, False, True, False);
      Check (TV.Selection (V, Text) = "0:00:01  evaluate (logs.recent): ok" & ASCII.LF & "0:00",
             "drag selects across lines: " & TV.Selection (V, Text));
      --  Shift+Down extends by a line, Ctrl+A takes it all.
      TV.Key (V, Text, Box, CuBit.Keys.Down, True, False, Handled);
      Check (TV.Selection (V, Text)'Length > 40, "Shift+Down extends");
      TV.Key (V, Text, Box, CuBit.Keys.A, False, True, Handled);
      Check (TV.Selection (V, Text) = Text, "Ctrl+A");
      --  A press in the scroll bar below the thumb pages down.
      TV.Key (V, Text, Box, CuBit.Keys.Home, False, False, Handled);
      declare
         Bar : constant Rect := TV.Bar_Box (Box);
      begin
         TV.Pointer (V, Text, Box, Bar.x + Bar.w / 2, Bar.y + Bar.h - M.Space_XS - CuBit.UI_Metrics.Glyph_Box,
                     True, True, False, False);
         Check (V.First_Line = 1 + TV.Visible_Lines (Box), "the bar pages");
      end;
      --  Text that shrinks clamps the selection.
      TV.Sync (V, "short", Box);
      Check (TV.Selection_Last (V) <= 6 and V.First_Line = 1, "clamped");
   end Text_View_Tests;
   ---------------------------------------------------------------------------
   --  Text views: repainting only what changed (UI-043)
   ---------------------------------------------------------------------------
   procedure Text_View_Repaint_Tests is
      use type Interfaces.Unsigned_32;
      W : constant := 420;
      H : constant := 200;
      type Pixels is array (0 .. W * H - 1) of Interfaces.Unsigned_32;
      Previous, Target, Expected : aliased Pixels;
      function On (P : access Pixels) return Canvas is
        (addr => P.all'Address, width => W, height => H, pitch => W * 4, others => <>);
      Colors : constant Theme := Current_Theme;
      Box : constant Rect := (10, 10, 400, TV.Height_Hint (8, 8).Minimum);
      function Log (From, To : Natural) return String is
        (if From > To then ""
         elsif From = To then "record" & From'Image & "  devmgr: bound device" & From'Image
         else Log (From, To - 1) & ASCII.LF & Log (To, To));
      Old_Text : constant String := Log (1, 20);
      Old, V : TV.View;
      function Same_Pixels return Boolean is (Target = Expected);
      Dirty : Rect;
   begin
      TV.Sync (Old, Old_Text, Box);
      --  Following the end, a new record moves every row up one: every row
      --  changes, and all but the new one can be copied.
      declare
         New_Text : constant String := Log (1, 21);
      begin
         V := Old;
         TV.Sync (V, New_Text, Box);
         Dirty := TV.Changed (Box, Old, Old_Text, V, New_Text);
         Check (Dirty.y <= Box.y + Multiline_Text_Top and Dirty.h >= 8 * TV.Line_Pitch,
                "a scrolled view repaints its rows");
         Check (TV.Moved_Lines (Box, Old, Old_Text, V, New_Text) = 1, "one line moved");
         --  The copy plus the new row is the full drawing, pixel for pixel.
         Previous := [others => 16#FF00_00FF#];
         TV.Draw (On (Previous'Access), Box, Colors, Old, Old_Text, False);
         Target := [others => 16#FF00_FF00#];
         TV.Draw_Moved (On (Target'Access), On (Previous'Access), Box, Colors, Old, Old_Text, V, New_Text, False);
         Expected := [others => 16#FF00_FF00#];
         TV.Draw (On (Expected'Access), Box, Colors, V, New_Text, False);
         Check (TV.Last_Copied_Rows = 7, "seven rows copied");
         Check (Same_Pixels, "scroll-by-copy draws what drawing everything draws");
         --  The copy really comes from the previous frame: from a wrong one
         --  the result differs (the test would catch a broken copy).
         Previous := [others => 16#FF12_3456#];
         Target := [others => 16#FF00_FF00#];
         TV.Draw_Moved (On (Target'Access), On (Previous'Access), Box, Colors, Old, Old_Text, V, New_Text, False);
         Check (not Same_Pixels, "the rows came from the previous frame");
         --  No previous frame: everything is drawn.
         Target := [others => 16#FF00_FF00#];
         TV.Draw_Moved (On (Target'Access), (others => <>), Box, Colors, Old, Old_Text, V, New_Text, False);
         Check (TV.Last_Copied_Rows = 0 and Same_Pixels, "without a previous frame it draws everything");
      end;
      --  Scrolled back, a new record at the end changes no row: only the
      --  scroll bar.
      declare
         New_Text : constant String := Log (1, 21);
         Back : TV.View := Old;
      begin
         TV.Scroll (Back, Old_Text, Box, -5);
         V := Back;
         TV.Sync (V, New_Text, Box);
         Dirty := TV.Changed (Box, Back, Old_Text, V, New_Text);
         Check (Dirty = TV.Bar_Box (Box), "an unseen record repaints only the scroll bar");
      end;
      --  One shown line changes: only its row.
      declare
         New_Text : String := Old_Text;
      begin
         V := Old;
         New_Text (New_Text'Last) := 'X';
         Dirty := TV.Changed (Box, Old, Old_Text, V, New_Text);
         Check (Dirty.h = TV.Line_Pitch and Dirty.y = Box.y + Multiline_Text_Top + 7 * TV.Line_Pitch,
                "one changed line repaints one row");
         Check (TV.Moved_Lines (Box, Old, Old_Text, V, New_Text) = 0, "nothing moved");
      end;
      --  Draw hands the grid only the shown lines: the same pixels as the
      --  whole text with a selection reaching across the slice's edges.
      V := Old;
      V.Anchor := 30;
      V.Cursor := Old_Text'Length - 10;
      Target := [others => 0];
      TV.Draw (On (Target'Access), Box, Colors, V, Old_Text, False);
      Expected := [others => 0];
      Draw_Multiline_Text_Edit
        (On (Expected'Access), TV.Text_Box (Box), Colors, Old_Text, V.First_Line, TV.Visible_Lines (Box),
         V.Cursor, TV.Selection_First (V), TV.Selection_Last (V), focused => False, hot => False);
      Draw_Vertical_Scrollbar
        (On (Expected'Access), TV.Bar_Box (Box), Colors, 1, TV.Line_Count (Old_Text) - TV.Visible_Lines (Box) + 1,
         V.First_Line, hot => False, active => False, pageSize => TV.Visible_Lines (Box));
      Check (Same_Pixels, "drawing the shown lines only is drawing the whole text");
   end Text_View_Repaint_Tests;
   procedure Container_Kit_Tests is
      T : B.Tree (Capacity => 128, Text_Capacity => 4_096);
      Shell_ID   : constant B.Widget_Id := 1;
      Toolbar_ID : constant B.Widget_Id := 2;
      Refresh_ID : constant B.Widget_Id := 3;
      Badge_ID   : constant B.Widget_Id := 4;
      Split_ID   : constant B.Widget_Id := 5;
      Left_ID    : constant B.Widget_Id := 6;
      Scroll_ID  : constant B.Widget_Id := 7;
      Status_ID  : constant B.Widget_Id := 8;
      First_Btn  : constant B.Widget_Id := 100;
      Last_Btn   : constant B.Widget_Id := 119;

      procedure Build_App (Scroll_Y, Split_Pos : Natural) is
      begin
         B.Clear (T);
         B.Begin_App_Shell (T, Id => Shell_ID);
            B.Begin_Toolbar (T, Id => Toolbar_ID);
               B.Add_Button (T, "Refresh", Refresh_ID);
               B.Add_Label (T, "Inspector", B.Heading_Text, Fill => True);
               B.Add_Glue (T);
               B.Add_Badge (T, "Read only", B.Badge_Neutral, Id => Badge_ID);
            B.End_Box (T);
            B.Begin_Split (T, Split_ID, Position => Split_Pos, Min_First => 180, Min_Second => 220);
               B.Begin_Section (T, "Devices", Id => Left_ID, Height_Growth => B.Fill);
                  B.Add_Label (T, "PCI Host", B.Body_Text);
                  B.Add_Separator (T);
                  B.Add_Checkbox (T, "Show hidden", True, Id => 50);
               B.End_Box (T);
               B.Begin_Section (T, "Details", Height_Growth => B.Fill);
                  B.Begin_Scroll (T, Scroll_ID, Scroll_Y => Scroll_Y, Min_Height => 80);
                     for I in 0 .. 19 loop
                        B.Add_Key_Value (T, "Field" & Natural'Image (I), "Value" & Natural'Image (I),
                                         Key_Width => 90);
                        B.Add_Button (T, "Inspect" & Natural'Image (I), First_Btn + I);
                     end loop;
                  B.End_Box (T);
               B.End_Box (T);
            B.End_Box (T);
            B.Add_Status_Bar (T, Status_ID);
         B.End_Box (T);
      end Build_App;

      TB, SP, SB, Left_B, Left_C, View, Bar, Div : Rect;
      Content_H, Max_S, Clamped : Natural;
      Needs_Bar, Vert : Boolean;
      Orig, Pos, Min_P, Max_P : Natural;
   begin
      --  1. Full App_Shell + Split + overflowing Scroll_Box
      Build_App (Scroll_Y => 0, Split_Pos => 240);
      Check (not B.Overflowed (T), "container kit tree fits capacity");
      B.Arrange (T, (0, 0, 800, 480));
      TB := B.Bounds (T, Toolbar_ID);
      SP := B.Bounds (T, Split_ID);
      SB := B.Bounds (T, Status_ID);
      Left_B := B.Bounds (T, Left_ID);
      Left_C := B.Content_Bounds (T, Left_ID);
      Check (TB.y + TB.h < SP.y, "toolbar sits cleanly above split workspace");
      Check (SP.y + SP.h < SB.y, "split workspace never overlaps status bar");
      Check (SB.y + SB.h <= 480, "status bar stays inside window height");
      Check (Left_C.y >= Left_B.y + CuBit.UI_Metrics.Line_Height, "section insets children below title");

      --  Split_Box metrics
      B.Split_Info (T, Split_ID, Div, Orig, Pos, Min_P, Max_P, Vert);
      Check (Vert and Pos = 240 and Div.w = 6 and Div.x = Left_B.x + Left_B.w,
             "split positions divider flush after left pane");

      --  Scroll_Box overflow, scrollbar, and viewport hit clipping
      B.Scroll_Info (T, Scroll_ID, View, Bar, Content_H, Max_S, Clamped, Needs_Bar);
      Check (Needs_Bar and Max_S > 0 and Clamped = 0, "overflowing scroll pane activates scrollbar");
      Check (Bar.w = B.Scrollbar_Track_Width and View.x + View.w <= Bar.x,
             "scroll viewport stays clear of scrollbar track");
      Check (B.Scroll_Target (T, View.x + 10, View.y + 10) = Scroll_ID,
             "wheel over scroll pane targets Scroll_ID");
      declare
         B0 : constant Rect := B.Bounds (T, First_Btn);
         B19 : constant Rect := B.Bounds (T, Last_Btn);
      begin
         Check (not Is_Empty (B0) and B.Hit (T, B0.x + 4, B0.y + 4) = First_Btn,
                "top button visible and clickable at scroll 0");
         Check (Is_Empty (B19), "scrolled-off bottom button is clipped out at scroll 0");
      end;

      --  Scrolled to bottom: last button becomes visible, top button clipped out
      Build_App (Scroll_Y => Max_S + 500, Split_Pos => 9999);
      B.Arrange (T, (0, 0, 800, 480));
      B.Scroll_Info (T, Scroll_ID, View, Bar, Content_H, Max_S, Clamped, Needs_Bar);
      Check (Clamped = Max_S, "excess scroll offset clamps to Max_Scroll");
      B.Split_Info (T, Split_ID, Div, Orig, Pos, Min_P, Max_P, Vert);
      Check (Pos = Max_P, "excess split position clamps to Max_Pos");
      declare
         B0 : constant Rect := B.Bounds (T, First_Btn);
         B19 : constant Rect := B.Bounds (T, Last_Btn);
      begin
         Check (Is_Empty (B0), "top button clipped out at bottom scroll");
         Check (not Is_Empty (B19) and B.Hit (T, B19.x + 4, B19.y + 4) = Last_Btn,
                "bottom button visible and clickable at bottom scroll");
      end;

      --  Scroll_Box with enough height hides scrollbar automatically
      B.Clear (T);
      B.Begin_Scroll (T, Scroll_ID, Scroll_Y => 0);
         B.Add_Label (T, "Short content");
      B.End_Box (T);
      B.Arrange (T, (0, 0, 400, 300));
      B.Scroll_Info (T, Scroll_ID, View, Bar, Content_H, Max_S, Clamped, Needs_Bar);
      Check (not Needs_Bar and Max_S = 0 and Is_Empty (Bar),
             "non-overflowing scroll pane hides scrollbar");

      --  Modal auto-sizing and clamping inside a small parent window
      declare
         Modal_ID : constant B.Widget_Id := 200;
         Ok_ID    : constant B.Widget_Id := 201;
         MBox     : Rect;
      begin
         B.Clear (T);
         B.Begin_Modal (T, "Confirm action", Id => Modal_ID, Danger => True, Min_Width => 340);
            B.Add_Wrapping_Label (T, "Are you sure you want to remove this credential permanently from the vault?");
            B.Begin_Row (T, Width_Growth => B.Fill);
               B.Add_Glue (T);
               B.Add_Button (T, "Cancel", 202);
               B.Add_Button (T, "Delete", Ok_ID, Tone => B.Button_Danger);
            B.End_Box (T);
         B.End_Box (T);
         B.Arrange_Modal (T, (0, 0, 300, 200), MBox);
         Check (MBox.w <= 300 - 2 * CuBit.UI_Metrics.Space_L and MBox.h <= 200 - 2 * CuBit.UI_Metrics.Space_L,
                "modal clamps cleanly inside small parent window");
         Check (B.Bounds (T, Ok_ID).y + B.Bounds (T, Ok_ID).h <= MBox.y + MBox.h,
                "modal buttons stay inside modal bounds");
      end;

      --  RTL horizontal row mirroring (CuBit.Locale.Direction_RTL)
      declare
         First_ID  : constant B.Widget_Id := 301;
         Second_ID : constant B.Widget_Id := 302;
      begin
         B.Clear (T);
         B.Set_Direction (T, CuBit.Locale.Direction_RTL);
         B.Begin_Row (T, Spacing => 8, Margin => 10, Width_Growth => B.Fill);
            B.Add_Button (T, "First", First_ID);
            B.Add_Button (T, "Second", Second_ID);
         B.End_Box (T);
         B.Arrange (T, (0, 0, 400, 60));
         Check (B.Bounds (T, First_ID).x > B.Bounds (T, Second_ID).x,
                "RTL Row places first child to the right of second child");
         Check (B.Bounds (T, First_ID).x + B.Bounds (T, First_ID).w = 390,
                "RTL Row aligns first child flush to right margin");
         Check (B.Bounds (T, Second_ID).x + B.Bounds (T, Second_ID).w + 8 = B.Bounds (T, First_ID).x,
                "RTL Row preserves exact inter-child spacing");
         B.Set_Direction (T, CuBit.Locale.Direction_LTR);
      end;
   end Container_Kit_Tests;

   procedure Form_And_Flow_Tests is
      T : B.Tree (128, 4096);
      Form_ID    : constant B.Widget_Id := 400;
      Row1_ID    : constant B.Widget_Id := 401;
      Row2_ID    : constant B.Widget_Id := 402;
      Row3_ID    : constant B.Widget_Id := 403;
      Spin_ID    : constant B.Widget_Id := 410;
      Help_ID    : constant B.Widget_Id := 412;
      Slider_ID  : constant B.Widget_Id := 413;
      Field_ID   : constant B.Widget_Id := 414;
      Seg_ID     : constant B.Widget_Id := 415;
      Icon_B_ID  : constant B.Widget_Id := 420;
      Icon_ID    : constant B.Widget_Id := 421;
      Radio_Base : constant B.Widget_Id := 430;
      Bar_Btn1   : constant B.Widget_Id := 440;
      Bar_Btn2   : constant B.Widget_Id := 441;

      function Overlaps (A, C : Rect) return Boolean is
        (not Is_Empty (A) and then not Is_Empty (C)
         and then A.x < C.x + C.w and then C.x < A.x + A.w
         and then A.y < C.y + C.h and then C.y < A.y + A.h);
   begin
      --  1. Flow_Row wraps on narrow width and fits on one line when wide
      B.Clear (T);
      B.Begin_Column (T, Margin => 10, Width_Growth => B.Fill, Height_Growth => B.Fill);
         B.Begin_Flow_Row (T, Spacing => 8, Row_Spacing => 6);
            B.Add_Radio (T, "None", False, Radio_Base + 0);
            B.Add_Radio (T, "Clock", True, Radio_Base + 1);
            B.Add_Radio (T, "Starfield", False, Radio_Base + 2);
            B.Add_Radio (T, "Plasma", False, Radio_Base + 3);
            B.Add_Radio (T, "Bouncing Logo", False, Radio_Base + 4);
            B.Add_Radio (T, "Matrix Rain", False, Radio_Base + 5);
         B.End_Box (T);
      B.End_Box (T);
      Check (not B.Overflowed (T), "flow row tree fits capacity");

      --  Wide: all 6 radios fit on 1 line
      B.Arrange (T, (0, 0, 760, 200));
      Check (B.Fits (T), "flow row fits wide");
      for I in 1 .. 5 loop
         Check (B.Bounds (T, Radio_Base + I).y = B.Bounds (T, Radio_Base).y,
                "wide flow row keeps radios on one line");
      end loop;

      --  Narrow: radios wrap cleanly onto >= 2 lines with zero overlaps
      B.Arrange (T, (0, 0, 280, 200));
      Check (B.Fits (T), "flow row fits narrow by wrapping");
      Check (B.Bounds (T, Radio_Base + 5).y > B.Bounds (T, Radio_Base).y,
             "narrow flow row wraps last radio onto a lower line");
      for I in 0 .. 5 loop
         declare
            RI : constant Rect := B.Bounds (T, Radio_Base + I);
         begin
            Check (Inside (RI, (0, 0, 280, 200)), "wrapped radio inside bounds");
            for J in I + 1 .. 5 loop
               Check (not Overlaps (RI, B.Bounds (T, Radio_Base + J)),
                      "wrapped radios never overlap");
            end loop;
         end;
      end loop;

      --  2. Form + Form_Row shared label spine + new leaves + Action_Bar
      B.Clear (T);
      B.Begin_Column (T, Margin => 12, Spacing => 10, Width_Growth => B.Fill, Height_Growth => B.Fill);
         B.Begin_Form (T, Id => Form_ID);
            B.Begin_Form_Row (T, "Theme", Id => Row1_ID);
               B.Add_Segmented (T, "Light|Dark", 0, Seg_ID);
               B.Add_Context_Help (T, Help_ID, "Theme", "Choose Light or Dark.");
            B.End_Box (T);
            B.Begin_Form_Row (T, "Interface Scale", Id => Row2_ID);
               B.Add_Spinner (T, "100%", Spin_ID, Width => 120);
               B.Add_Slider (T, 50, 0, 100, Slider_ID, Min_Width => 100, Pref_Width => 140);
            B.End_Box (T);
            B.Begin_Form_Row (T, "Host", Id => Row3_ID);
               B.Add_Text_Field (T, "cubit-box", Field_ID, Min_Width => 100, Pref_Width => 180);
               B.Add_Icon (T, Icon_Slot => 1, Edge => 20, Id => Icon_ID);
            B.End_Box (T);
         B.End_Box (T);
         B.Begin_Action_Bar (T, Spacing => 8, Trailing => True);
            B.Add_Icon_Button (T, "Preview", Icon_B_ID, Icon_Slot => 2, Icon_Size => 16);
            B.Add_Button (T, "Revert", Bar_Btn1);
            B.Add_Button (T, "Apply", Bar_Btn2, Tone => B.Button_Accent);
         B.End_Box (T);
      B.End_Box (T);
      Check (not B.Overflowed (T), "form tree fits capacity");

      B.Arrange (T, (0, 0, 640, 320));
      Check (B.Fits (T), "form fits 640x320");
      --  All 3 form rows share the exact same control-column X spine!
      Check (B.Bounds (T, Seg_ID).x = B.Bounds (T, Spin_ID).x
             and then B.Bounds (T, Spin_ID).x = B.Bounds (T, Field_ID).x,
             "form rows align controls on one shared label spine");
      Check (B.Bounds (T, Seg_ID).x >= 12 + B.Text_Width ("Interface Scale", B.Body_Text) + M.Space_L,
             "form spine reserves full width of widest label");
      Check (B.Bounds (T, Help_ID).x = B.Bounds (T, Seg_ID).x + B.Bounds (T, Seg_ID).w + M.Space_S,
             "context help bubble sits right beside its control");
      Check (B.Bounds (T, Help_ID).w = B.Context_Help_Target_Size
             and then B.Bounds (T, Help_ID).h = B.Context_Help_Target_Size,
             "context help has 30x30 target size");
      Check (B.Bounds (T, Bar_Btn2).x + B.Bounds (T, Bar_Btn2).w = 640 - 12,
             "trailing action bar aligns flush to right margin");
      Check (B.Hit (T, B.Bounds (T, Spin_ID).x + 4, B.Bounds (T, Spin_ID).y + 4) = Spin_ID,
             "spinner hit by identity");
      Check (B.Hit (T, B.Bounds (T, Help_ID).x + 4, B.Bounds (T, Help_ID).y + 4) = Help_ID,
             "context help hit by identity");
      Check (B.Hit (T, B.Bounds (T, Icon_B_ID).x + 4, B.Bounds (T, Icon_B_ID).y + 4) = Icon_B_ID,
             "icon button hit by identity");
   end Form_And_Flow_Tests;
begin
   Random_Distributions;
   Boxes_Tests;
   Container_Kit_Tests;
   Form_And_Flow_Tests;
   Text_View_Tests;
   Text_View_Repaint_Tests;
   Ada.Text_IO.Put_Line ("PASS layout containers (UI-033):" & Checks'Image & " checks");
end Layout_Tests;
