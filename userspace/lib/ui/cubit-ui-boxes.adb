package body CuBit.UI.Boxes is
   use type BD.Policy;
   use type BD.Fit;
   package M renames CuBit.UI_Metrics;

   procedure Set_Direction (T : in out Tree; Dir : CuBit.Locale.Writing_Direction) is
   begin
      T.Direction := Dir;
   end Set_Direction;

   function Direction_Of (T : Tree) return CuBit.Locale.Writing_Direction is (T.Direction);

   --  A sum of extents, saturating at the ceiling.
   function Plus (Left, Right : Natural) return Extent is
     (Extent (Long_Long_Integer'Min (Long_Long_Integer (BD.MAXIMUM_EXTENT),
                                     Long_Long_Integer (Left) + Long_Long_Integer (Right))));
   function Minus (Left, Right : Natural) return Extent is
     (if Left > Right then Natural'Min (Left - Right, BD.MAXIMUM_EXTENT) else 0);
   function To_Extent (Value : Natural) return Extent is (Natural'Min (Value, BD.MAXIMUM_EXTENT));

   function Text_Width (Text : String; Style : Text_Style) return Natural is
     (case Style is
        when Body_Text | Muted_Text => UI_Text_Width (Text),
        when Heading_Text => Emphasis_Text_Width (Text),
        when Code_Text => Code_Text_Width (Text));

   procedure Wrap (Text : String; Style : Text_Style; Width : Natural) is
      Start, Fit_Last, Cursor, Word_End : Natural;
   begin
      Start := Text'First;
      while Start <= Text'Last and then Text (Start) = ' ' loop
         Start := Start + 1;
      end loop;
      while Start <= Text'Last loop
         Fit_Last := Start - 1;
         Cursor := Start;
         loop
            Word_End := Cursor;
            while Word_End < Text'Last and then Text (Word_End + 1) /= ' ' loop
               Word_End := Word_End + 1;
            end loop;
            if Text_Width (Text (Start .. Word_End), Style) > Width then
               if Fit_Last < Start then
                  --  One word wider than the line: break it between characters,
                  --  at least one per line.
                  Fit_Last := Start;
                  while Fit_Last < Word_End
                    and then Text_Width (Text (Start .. Fit_Last + 1), Style) <= Width
                  loop
                     Fit_Last := Fit_Last + 1;
                  end loop;
               end if;
               exit;
            end if;
            Fit_Last := Word_End;
            Cursor := Word_End + 1;
            while Cursor <= Text'Last and then Text (Cursor) = ' ' loop
               Cursor := Cursor + 1;
            end loop;
            exit when Cursor > Text'Last;
         end loop;
         Line (Start, Fit_Last);
         Start := Fit_Last + 1;
         while Start <= Text'Last and then Text (Start) = ' ' loop
            Start := Start + 1;
         end loop;
      end loop;
   end Wrap;

   function Line_Count (Text : String; Style : Text_Style; Width : Natural) return Natural is
      Count : Natural := 0;
      procedure Counted (First, Last : Natural) is
         pragma Unreferenced (First, Last);
      begin
         Count := Count + 1;
      end Counted;
      procedure Count_Lines is new Wrap (Counted);
   begin
      Count_Lines (Text, Style, Width);
      return Count;
   end Line_Count;

   function Longest_Word (Text : String; Style : Text_Style) return Natural is
      Widest : Natural := 0;
      I : Natural := Text'First;
      Word_End : Natural;
   begin
      while I <= Text'Last loop
         if Text (I) = ' ' then
            I := I + 1;
         else
            Word_End := I;
            while Word_End < Text'Last and then Text (Word_End + 1) /= ' ' loop
               Word_End := Word_End + 1;
            end loop;
            Widest := Natural'Max (Widest, Text_Width (Text (I .. Word_End), Style));
            I := Word_End + 1;
         end if;
      end loop;
      return Widest;
   end Longest_Word;

   ---------------------------------------------------------------------------
   --  Building
   ---------------------------------------------------------------------------
   procedure Clear (T : in out Tree) is
   begin
      T.Used := 0;
      T.Text_Used := 0;
      T.Open := No_Node;
      T.Refused := False;
      T.Short := False;
   end Clear;

   function Overflowed (T : Tree) return Boolean is (T.Refused or else T.Open /= No_Node);
   function Fits (T : Tree) return Boolean is (not T.Short);

   --  A new node under the open container (the root when the tree is
   --  empty); No_Node when refused.
   procedure Add_Node (T : in out Tree; Kind : Node_Kind; Id : Widget_Id; Added : out Node_Ref) is
   begin
      Added := No_Node;
      if T.Used >= T.Capacity
        or else (T.Open = No_Node and then T.Used > 0)
        or else (T.Open /= No_Node and then T.Nodes (T.Open).Children >= BD.MAXIMUM_ITEMS)
      then
         T.Refused := True;
         return;
      end if;
      T.Used := T.Used + 1;
      Added := T.Used;
      T.Nodes (Added) := (Kind => Kind, Id => Id, Parent => T.Open, others => <>);
      if T.Open /= No_Node then
         declare
            P : Node renames T.Nodes (T.Open);
         begin
            if P.Last_Child = No_Node then
               P.First_Child := Added;
            else
               T.Nodes (P.Last_Child).Next := Added;
            end if;
            P.Last_Child := Added;
            P.Children := P.Children + 1;
         end;
      end if;
   end Add_Node;

   procedure Store (T : in out Tree; N : Node_Ref; Text : String) is
   begin
      if Text'Length = 0 then
         T.Nodes (N).Text_First := 1;
         T.Nodes (N).Text_Last := 0;
         return;
      end if;
      if Text'Length > T.Text_Capacity - T.Text_Used then
         T.Refused := True;
         return;
      end if;
      T.Nodes (N).Text_First := T.Text_Used + 1;
      T.Nodes (N).Text_Last := T.Text_Used + Text'Length;
      T.Text (T.Text_Used + 1 .. T.Text_Used + Text'Length) := Text;
      T.Text_Used := T.Text_Used + Text'Length;
   end Store;

   procedure Store2 (T : in out Tree; N : Node_Ref; Text : String) is
   begin
      if Text'Length = 0 then
         T.Nodes (N).Text2_First := 1;
         T.Nodes (N).Text2_Last := 0;
         return;
      end if;
      if Text'Length > T.Text_Capacity - T.Text_Used then
         T.Refused := True;
         return;
      end if;
      T.Nodes (N).Text2_First := T.Text_Used + 1;
      T.Nodes (N).Text2_Last := T.Text_Used + Text'Length;
      T.Text (T.Text_Used + 1 .. T.Text_Used + Text'Length) := Text;
      T.Text_Used := T.Text_Used + Text'Length;
   end Store2;

   function Text_Of (T : Tree; N : Node_Ref) return String is
     (if T.Nodes (N).Text_Last >= T.Nodes (N).Text_First
      then T.Text (T.Nodes (N).Text_First .. T.Nodes (N).Text_Last)
      else "");

   procedure Begin_Container
     (T : in out Tree; Kind : Container_Kind; Id : Widget_Id;
      Spacing, Row_Spacing : Extent;
      Pad_Left, Pad_Top, Pad_Right, Pad_Bottom : Extent;
      Columns : Positive; Align : Alignment;
      Width_Growth, Height_Growth : Growth;
      Chrome : Chrome_Kind := No_Chrome;
      Added : out Node_Ref)
   is
   begin
      Add_Node (T, Kind, Id, Added);
      if Added /= No_Node then
         T.Nodes (Added).Spacing := Spacing;
         T.Nodes (Added).Row_Spacing := Row_Spacing;
         T.Nodes (Added).Pad_Left := Pad_Left;
         T.Nodes (Added).Pad_Top := Pad_Top;
         T.Nodes (Added).Pad_Right := Pad_Right;
         T.Nodes (Added).Pad_Bottom := Pad_Bottom;
         T.Nodes (Added).Columns := Natural'Min (Columns, BD.MAXIMUM_ITEMS);
         T.Nodes (Added).Align := Align;
         T.Nodes (Added).Width_Growth := Width_Growth;
         T.Nodes (Added).Height_Growth := Height_Growth;
         T.Nodes (Added).Chrome := Chrome;
         T.Open := Added;
      else
         T.Refused := True;
      end if;
   end Begin_Container;

   procedure Begin_Row
     (T : in out Tree; Id : Widget_Id := No_Id;
      Spacing : Extent := CuBit.UI_Metrics.Space_M; Margin : Extent := 0;
      Align : Alignment := Align_Center;
      Width_Growth, Height_Growth : Growth := From_Content)
   is
      N : Node_Ref;
   begin
      Begin_Container (T, Row_Box, Id, Spacing, 0, Margin, Margin, Margin, Margin,
                       1, Align, Width_Growth, Height_Growth, No_Chrome, N);
   end Begin_Row;

   procedure Begin_Column
     (T : in out Tree; Id : Widget_Id := No_Id;
      Spacing : Extent := CuBit.UI_Metrics.Space_S; Margin : Extent := 0;
      Align : Alignment := Align_Start;
      Width_Growth, Height_Growth : Growth := From_Content)
   is
      N : Node_Ref;
   begin
      Begin_Container (T, Column_Box, Id, Spacing, 0, Margin, Margin, Margin, Margin,
                       1, Align, Width_Growth, Height_Growth, No_Chrome, N);
   end Begin_Column;

   procedure Begin_Grid
     (T : in out Tree; Columns : Positive; Id : Widget_Id := No_Id;
      Spacing : Extent := CuBit.UI_Metrics.Space_L;
      Row_Spacing : Extent := CuBit.UI_Metrics.Space_XS; Margin : Extent := 0;
      Width_Growth, Height_Growth : Growth := From_Content)
   is
      N : Node_Ref;
   begin
      Begin_Container (T, Grid_Box, Id, Spacing, Row_Spacing, Margin, Margin, Margin, Margin,
                       Columns, Align_Start, Width_Growth, Height_Growth, No_Chrome, N);
   end Begin_Grid;

   procedure Begin_App_Shell
     (T : in out Tree; Id : Widget_Id := No_Id;
      Margin : Extent := CuBit.UI_Metrics.Space_M;
      Spacing : Extent := CuBit.UI_Metrics.Space_S)
   is
      N : Node_Ref;
   begin
      Begin_Container (T, Column_Box, Id, Spacing, 0, Margin, Margin, Margin, Margin,
                       1, Align_Start, Fill, Fill, No_Chrome, N);
   end Begin_App_Shell;

   procedure Begin_Toolbar
     (T : in out Tree; Id : Widget_Id := No_Id;
      Spacing : Extent := CuBit.UI_Metrics.Space_S;
      Pad_X : Extent := CuBit.UI_Metrics.Space_M;
      Pad_Y : Extent := CuBit.UI_Metrics.Space_S + 1)
   is
      N : Node_Ref;
   begin
      Begin_Container (T, Row_Box, Id, Spacing, 0, Pad_X, Pad_Y, Pad_X, Pad_Y,
                       1, Align_Center, Fill, Shrink_Wrap, Toolbar_Chrome, N);
   end Begin_Toolbar;

   procedure Begin_Section
     (T : in out Tree; Title : String; Id : Widget_Id := No_Id;
      Padding : Extent := CuBit.UI_Metrics.Space_M;
      Spacing : Extent := CuBit.UI_Metrics.Space_S;
      Width_Growth : Growth := Fill; Height_Growth : Growth := From_Content)
   is
      N : Node_Ref;
      Top_Pad : constant Extent := Plus (Padding, M.Line_Height);
   begin
      Begin_Container (T, Column_Box, Id, Spacing, 0, Padding, Top_Pad, Padding, Padding,
                       1, Align_Start, Width_Growth, Height_Growth, Section_Chrome, N);
      if N /= No_Node then
         Store (T, N, Title);
         if Title'Length > 0 then
            T.Nodes (N).Min_Width_Floor :=
              Plus (To_Extent (Emphasis_Text_Width (Title)), Plus (2 * Padding, 12));
         end if;
      end if;
   end Begin_Section;

   procedure Begin_Panel
     (T : in out Tree; Id : Widget_Id := No_Id;
      Sunken : Boolean := False;
      Padding : Extent := CuBit.UI_Metrics.Space_M;
      Spacing : Extent := CuBit.UI_Metrics.Space_S;
      Width_Growth : Growth := Fill; Height_Growth : Growth := From_Content)
   is
      N : Node_Ref;
   begin
      Begin_Container (T, Column_Box, Id, Spacing, 0, Padding, Padding, Padding, Padding,
                       1, Align_Start, Width_Growth, Height_Growth,
                       (if Sunken then Sunken_Chrome else Panel_Chrome), N);
   end Begin_Panel;

   procedure Begin_Card
     (T : in out Tree; Id : Widget_Id := No_Id;
      Selected : Boolean := False;
      Padding : Extent := CuBit.UI_Metrics.Space_M;
      Spacing : Extent := CuBit.UI_Metrics.Space_XS;
      Width_Growth : Growth := Fill; Height_Growth : Growth := From_Content)
   is
      N : Node_Ref;
   begin
      Begin_Container (T, Column_Box, Id, Spacing, 0, Padding, Padding, Padding, Padding,
                       1, Align_Start, Width_Growth, Height_Growth, Card_Chrome, N);
      if N /= No_Node then
         T.Nodes (N).Selected := Selected;
      end if;
   end Begin_Card;

   procedure Begin_Modal
     (T : in out Tree; Title : String; Id : Widget_Id := No_Id;
      Danger : Boolean := False;
      Padding : Extent := CuBit.UI_Metrics.Space_L;
      Spacing : Extent := CuBit.UI_Metrics.Space_M;
      Min_Width : Extent := 320)
   is
      N : Node_Ref;
      Top_Pad : constant Extent := Plus (32, Padding);
   begin
      Begin_Container (T, Column_Box, Id, Spacing, 0, Padding, Top_Pad, Padding, Padding,
                       1, Align_Start, Shrink_Wrap, Shrink_Wrap, Modal_Chrome, N);
      if N /= No_Node then
         Store (T, N, Title);
         T.Nodes (N).Danger := Danger;
         T.Nodes (N).Min_Width_Floor :=
           Natural'Max (Min_Width, Plus (To_Extent (Emphasis_Text_Width (Title)), 32));
      end if;
   end Begin_Modal;

   procedure Begin_Scroll
     (T : in out Tree; Id : Widget_Id;
      Scroll_Y : Natural := 0;
      Min_Height : Extent := 4 * CuBit.UI_Metrics.Default_Row_Height;
      Padding : Extent := CuBit.UI_Metrics.Space_S;
      Spacing : Extent := CuBit.UI_Metrics.Space_XS;
      Sunken : Boolean := False;
      Width_Growth : Growth := Fill; Height_Growth : Growth := Fill)
   is
      N : Node_Ref;
   begin
      Begin_Container (T, Scroll_Box, Id, Spacing, 0, Padding, Padding, Padding, Padding,
                       1, Align_Start, Width_Growth, Height_Growth,
                       (if Sunken then Sunken_Chrome else No_Chrome), N);
      if N /= No_Node then
         T.Nodes (N).Scroll_Y := Scroll_Y;
         T.Nodes (N).Min_Scroll_H := Min_Height;
         T.Nodes (N).Scrolls := True;
      end if;
   end Begin_Scroll;

   procedure Begin_Split
     (T : in out Tree; Id : Widget_Id;
      Position : Natural;
      Vertical : Boolean := True;
      Min_First : Extent := 120;
      Min_Second : Extent := 120;
      Divider_Size : Extent := 6;
      Width_Growth : Growth := Fill; Height_Growth : Growth := Fill)
   is
      N : Node_Ref;
   begin
      Begin_Container (T, Split_Box, Id, 0, 0, 0, 0, 0, 0,
                       1, Align_Start, Width_Growth, Height_Growth, No_Chrome, N);
      if N /= No_Node then
         T.Nodes (N).Split_Vertical := Vertical;
         T.Nodes (N).Split_Pos := Position;
         T.Nodes (N).Split_Min := Min_First;
         T.Nodes (N).Split_Min_Second := Min_Second;
         T.Nodes (N).Split_Divider := Divider_Size;
      end if;
   end Begin_Split;

   procedure Begin_Flow_Row
     (T : in out Tree; Id : Widget_Id := No_Id;
      Spacing : Extent := CuBit.UI_Metrics.Space_M;
      Row_Spacing : Extent := CuBit.UI_Metrics.Space_XS;
      Margin : Extent := 0;
      Align : Alignment := Align_Center;
      Trailing : Boolean := False;
      Width_Growth : Growth := Fill;
      Height_Growth : Growth := From_Content)
   is
      N : Node_Ref;
   begin
      Begin_Container (T, Flow_Row_Box, Id, Spacing, Row_Spacing, Margin, Margin, Margin, Margin,
                       1, Align, Width_Growth, Height_Growth, No_Chrome, N);
      if N /= No_Node then
         T.Nodes (N).Trailing := Trailing;
      end if;
   end Begin_Flow_Row;

   procedure Begin_Action_Bar
     (T : in out Tree; Id : Widget_Id := No_Id;
      Spacing : Extent := CuBit.UI_Metrics.Space_S;
      Row_Spacing : Extent := CuBit.UI_Metrics.Space_XS;
      Trailing : Boolean := True)
   is
   begin
      Begin_Flow_Row
        (T, Id => Id, Spacing => Spacing, Row_Spacing => Row_Spacing,
         Margin => 0, Align => Align_Center, Trailing => Trailing,
         Width_Growth => Fill, Height_Growth => From_Content);
   end Begin_Action_Bar;

   procedure Begin_Form
     (T : in out Tree; Id : Widget_Id := No_Id;
      Row_Spacing : Extent := CuBit.UI_Metrics.Space_S;
      Label_Gap : Extent := CuBit.UI_Metrics.Space_L;
      Min_Label_Width : Extent := 0;
      Margin : Extent := 0;
      Width_Growth : Growth := Fill;
      Height_Growth : Growth := From_Content)
   is
      N : Node_Ref;
   begin
      Begin_Container (T, Form_Box, Id, Row_Spacing, Label_Gap, Margin, Margin, Margin, Margin,
                       1, Align_Start, Width_Growth, Height_Growth, No_Chrome, N);
      if N /= No_Node then
         T.Nodes (N).Key_Width := Min_Label_Width;
      end if;
   end Begin_Form;

   procedure Begin_Form_Row
     (T : in out Tree; Label : String;
      Id : Widget_Id := No_Id;
      Label_Style : Text_Style := Body_Text;
      Spacing : Extent := CuBit.UI_Metrics.Space_S)
   is
      Parent_Gap : constant Extent :=
        (if T.Open /= No_Node and then T.Nodes (T.Open).Kind = Form_Box
         then T.Nodes (T.Open).Row_Spacing
         else M.Space_L);
      N : Node_Ref;
   begin
      Begin_Container (T, Form_Row_Box, Id, Spacing, Parent_Gap, 0, 0, 0, 0,
                       1, Align_Center, Fill, From_Content, No_Chrome, N);
      if N /= No_Node then
         Store (T, N, Label);
         T.Nodes (N).Style := Label_Style;
      end if;
   end Begin_Form_Row;

   procedure End_Box (T : in out Tree) is
   begin
      if T.Open = No_Node then
         T.Refused := True;
      else
         T.Open := T.Nodes (T.Open).Parent;
      end if;
   end End_Box;

   procedure Add_Text_Leaf
     (T : in out Tree; Kind : Node_Kind; Text : String; Style : Text_Style;
      Id : Widget_Id; Fill_Text : Boolean := False)
   is
      N : Node_Ref;
   begin
      Add_Node (T, Kind, Id, N);
      if N /= No_Node then
         T.Nodes (N).Style := Style;
         T.Nodes (N).Fill_Text := Fill_Text;
         Store (T, N, Text);
      end if;
   end Add_Text_Leaf;

   procedure Add_Label
     (T : in out Tree; Text : String; Style : Text_Style := Body_Text;
      Id : Widget_Id := No_Id; Fill : Boolean := False) is
   begin
      Add_Text_Leaf (T, Label, Text, Style, Id, Fill);
   end Add_Label;

   procedure Add_Wrapping_Label
     (T : in out Tree; Text : String; Style : Text_Style := Body_Text; Id : Widget_Id := No_Id) is
   begin
      Add_Text_Leaf (T, Wrapping_Label, Text, Style, Id);
   end Add_Wrapping_Label;

   procedure Add_Sized_Button
     (T : in out Tree; Label : String; Id : Widget_Id; Fill : Boolean; Insets : Natural;
      Tone : Button_Tone := Button_Normal; Enabled : Boolean := True;
      Selected : Boolean := False; Shortcut : CuBit.Keys.Chord := CuBit.Keys.No_Chord;
      Hint_Width : Extent := 0)
   is
      N : Node_Ref;
   begin
      Add_Node (T, Button, Id, N);
      if N /= No_Node then
         Store (T, N, Label);
         T.Nodes (N).Btn_Tone := Tone;
         T.Nodes (N).Enabled := Enabled;
         T.Nodes (N).Selected := Selected;
         T.Nodes (N).Shortcut := Shortcut;
         declare
            Hint_Extra : constant Natural :=
              (if Hint_Width > 0 then M.Space_S + Hint_Width else 0);
            W : constant Extent := To_Extent
              (Natural'Max (Button_Minimum_Width,
                            Text_Width (Label, Body_Text) + Hint_Extra + Insets + 2 * M.Space_XS));
         begin
            T.Nodes (N).Width := (W, W, (if Fill then Expanding else Fixed), 1);
            T.Nodes (N).Height := BD.Fixed_Hint (M.Control_Height);
         end;
      end if;
   end Add_Sized_Button;

   procedure Add_Button
     (T : in out Tree; Label : String; Id : Widget_Id;
      Fill : Boolean := False;
      Tone : Button_Tone := Button_Normal;
      Enabled : Boolean := True;
      Selected : Boolean := False;
      Shortcut : CuBit.Keys.Chord := CuBit.Keys.No_Chord;
      Hint_Width : Extent := 0) is
   begin
      Add_Sized_Button (T, Label, Id, Fill, 2 * BUTTON_TEXT_INSET,
                        Tone, Enabled, Selected, Shortcut, Hint_Width);
   end Add_Button;

   procedure Add_Tab (T : in out Tree; Label : String; Id : Widget_Id) is
   begin
      Add_Sized_Button (T, Label, Id, True, TAB_TEXT_LEFT + TAB_TEXT_INSET);
   end Add_Tab;

   procedure Add_Badge
     (T : in out Tree; Text : String; Tone : Badge_Tone := Badge_Neutral;
      Id : Widget_Id := No_Id)
   is
      N : Node_Ref;
   begin
      Add_Node (T, Badge, Id, N);
      if N /= No_Node then
         Store (T, N, Text);
         T.Nodes (N).Badge_Style := Tone;
         declare
            W : constant Extent := To_Extent (Natural'Max (36, UI_Text_Width (Text) + 16));
         begin
            T.Nodes (N).Width := BD.Fixed_Hint (W);
            T.Nodes (N).Height := BD.Fixed_Hint (M.Default_Badge_Height);
         end;
      end if;
   end Add_Badge;

   procedure Add_Key_Value
     (T : in out Tree; Key, Value : String;
      Key_Width : Extent := 0; Muted : Boolean := False;
      Id : Widget_Id := No_Id)
   is
      N : Node_Ref;
   begin
      Add_Node (T, Key_Value, Id, N);
      if N /= No_Node then
         Store (T, N, Key);
         Store2 (T, N, Value);
         T.Nodes (N).Key_Width := Key_Width;
         T.Nodes (N).Style := (if Muted then Muted_Text else Body_Text);
         declare
            KW : constant Natural :=
              (if Key_Width > 0 then Key_Width else Natural'Max (80, UI_Text_Width (Key) + 12));
            VW : constant Natural := UI_Text_Width (Value);
            Min_W : constant Extent := To_Extent (Natural'Min (KW + 40, KW + VW + 12));
            Pref_W : constant Extent := To_Extent (Natural'Max (Min_W, KW + VW + 16));
         begin
            T.Nodes (N).Width := (Min_W, Pref_W, Expanding, 1);
            T.Nodes (N).Height := BD.Fixed_Hint (M.Default_Row_Height);
         end;
      end if;
   end Add_Key_Value;

   procedure Add_Checkbox
     (T : in out Tree; Label : String; Checked : Boolean; Id : Widget_Id;
      Enabled : Boolean := True)
   is
      N : Node_Ref;
   begin
      Add_Node (T, Checkbox, Id, N);
      if N /= No_Node then
         Store (T, N, Label);
         T.Nodes (N).Checked := Checked;
         T.Nodes (N).Enabled := Enabled;
         declare
            W : constant Extent := To_Extent
              (M.Default_Checkbox_Size +
                 (if Label'Length > 0 then M.Space_S + UI_Text_Width (Label) + M.Space_XS else 0));
         begin
            T.Nodes (N).Width := BD.Fixed_Hint (W);
            T.Nodes (N).Height := BD.Fixed_Hint (M.Control_Height);
         end;
      end if;
   end Add_Checkbox;

   procedure Add_Radio
     (T : in out Tree; Label : String; Selected : Boolean; Id : Widget_Id;
      Enabled : Boolean := True)
   is
      N : Node_Ref;
   begin
      Add_Node (T, Radio, Id, N);
      if N /= No_Node then
         Store (T, N, Label);
         T.Nodes (N).Selected := Selected;
         T.Nodes (N).Enabled := Enabled;
         declare
            W : constant Extent := To_Extent
              (M.Default_Checkbox_Size +
                 (if Label'Length > 0 then M.Space_S + UI_Text_Width (Label) + M.Space_XS else 0));
         begin
            T.Nodes (N).Width := BD.Fixed_Hint (W);
            T.Nodes (N).Height := BD.Fixed_Hint (M.Control_Height);
         end;
      end if;
   end Add_Radio;

   procedure Add_Spinner
     (T : in out Tree; Value_Text : String; Id : Widget_Id;
      Can_Down : Boolean := True; Can_Up : Boolean := True;
      Enabled : Boolean := True;
      Width : Extent := 148;
      Accessible_Name : String := "")
   is
      N : Node_Ref;
   begin
      Add_Node (T, Spinner, Id, N);
      if N /= No_Node then
         Store (T, N, Value_Text);
         Store2 (T, N, Accessible_Name);
         T.Nodes (N).Checked := Can_Down;
         T.Nodes (N).Selected := Can_Up;
         T.Nodes (N).Enabled := Enabled;
         T.Nodes (N).Step_Dir := 0;
         declare
            W : constant Extent :=
              To_Extent (Natural'Max (Width, UI_Text_Width (Value_Text) + 42));
         begin
            T.Nodes (N).Width := BD.Fixed_Hint (W);
            T.Nodes (N).Height := BD.Fixed_Hint (M.Control_Height);
         end;
      end if;
   end Add_Spinner;

   procedure Add_Slider
     (T : in out Tree; Value, Min_Value, Max_Value : Natural; Id : Widget_Id;
      Enabled : Boolean := True;
      Min_Width : Extent := 120; Pref_Width : Extent := 180;
      Fill : Boolean := False;
      Accessible_Name : String := "")
   is
      N : Node_Ref;
   begin
      Add_Node (T, Slider, Id, N);
      if N /= No_Node then
         Store2 (T, N, Accessible_Name);
         T.Nodes (N).Val_Min := Min_Value;
         T.Nodes (N).Val_Max := Natural'Max (Min_Value, Max_Value);
         T.Nodes (N).Val_Current := Natural'Max (Min_Value, Natural'Min (T.Nodes (N).Val_Max, Value));
         T.Nodes (N).Enabled := Enabled;
         T.Nodes (N).Width :=
           (Min_Width, Natural'Max (Min_Width, Pref_Width),
            (if Fill then Expanding else Preferred), 1);
         T.Nodes (N).Height := BD.Fixed_Hint (M.Control_Height);
      end if;
   end Add_Slider;

   procedure Add_Text_Field
     (T : in out Tree; Text : String; Id : Widget_Id;
      Enabled : Boolean := True;
      Min_Width : Extent := 120; Pref_Width : Extent := 220;
      Fill : Boolean := True;
      Accessible_Name : String := "")
   is
      N : Node_Ref;
   begin
      Add_Node (T, Text_Field, Id, N);
      if N /= No_Node then
         Store (T, N, Text);
         Store2 (T, N, Accessible_Name);
         T.Nodes (N).Enabled := Enabled;
         T.Nodes (N).Width :=
           (Min_Width, Natural'Max (Min_Width, Pref_Width),
            (if Fill then Expanding else Preferred), 1);
         T.Nodes (N).Height := BD.Fixed_Hint (M.Control_Height);
      end if;
   end Add_Text_Field;

   procedure Add_Segmented
     (T : in out Tree; Options : String; Selected_Index : Natural; First_Id : Widget_Id;
      Enabled : Boolean := True)
   is
      N : Node_Ref;
      Count : Natural := 0;
      Max_Label_W : Natural := 0;
      Start : Positive := Options'First;
   begin
      if Options'Length = 0 then
         return;
      end if;
      for I in Options'Range loop
         if Options (I) = '|' or else I = Options'Last then
            declare
               Last : constant Natural := (if Options (I) = '|' then I - 1 else I);
               W : constant Natural :=
                 (if Last >= Start then UI_Text_Width (Options (Start .. Last)) else 0);
            begin
               Count := Count + 1;
               Max_Label_W := Natural'Max (Max_Label_W, W);
            end;
            if I < Options'Last then
               Start := I + 1;
            end if;
         end if;
      end loop;
      Add_Node (T, Segmented, First_Id, N);
      if N /= No_Node then
         Store (T, N, Options);
         T.Nodes (N).Val_Current := Selected_Index;
         T.Nodes (N).Val_Max := (if Count > 0 then Count - 1 else 0);
         T.Nodes (N).Enabled := Enabled;
         declare
            Seg_W : constant Natural := Natural'Max (48, Max_Label_W + 2 * BUTTON_TEXT_INSET + 4);
            Total_W : constant Extent := To_Extent (Natural'Max (1, Count) * Seg_W);
         begin
            T.Nodes (N).Width := BD.Fixed_Hint (Total_W);
            T.Nodes (N).Height := BD.Fixed_Hint (M.Control_Height);
         end;
      end if;
   end Add_Segmented;

   procedure Add_Toggle_Button
     (T : in out Tree; Label : String; Active : Boolean; Id : Widget_Id;
      Fill : Boolean := False;
      Enabled : Boolean := True;
      Shortcut : CuBit.Keys.Chord := CuBit.Keys.No_Chord;
      Hint_Width : Extent := 0)
   is
      N : Node_Ref;
      W : Natural := Natural'Max (36, UI_Text_Width (Label) + 26);
   begin
      if Hint_Width > 0 then
         W := W + M.Space_S + Hint_Width;
      end if;
      Add_Node (T, Toggle_Button, Id, N);
      if N /= No_Node then
         Store (T, N, Label);
         T.Nodes (N).Selected := Active;
         T.Nodes (N).Enabled := Enabled;
         T.Nodes (N).Shortcut := Shortcut;
         declare
            Width : constant Extent := To_Extent (Natural'Max (W, Button_Minimum_Width));
         begin
            T.Nodes (N).Width := (Width, Width, (if Fill then Expanding else Fixed), 1);
            T.Nodes (N).Height := BD.Fixed_Hint (M.Control_Height);
         end;
      end if;
   end Add_Toggle_Button;

   procedure Add_Tab_Strip
     (T : in out Tree; Tabs : String; Selected_Index : Natural; First_Id : Widget_Id;
      Enabled : Boolean := True;
      Fill : Boolean := True)
   is
      N : Node_Ref;
      Count : Natural := 0;
      Sum_W : Natural := 0;
      Start : Positive := Tabs'First;
   begin
      if Tabs'Length = 0 then
         return;
      end if;
      for I in Tabs'Range loop
         if Tabs (I) = '|' or else I = Tabs'Last then
            declare
               Last : constant Natural := (if Tabs (I) = '|' then I - 1 else I);
               W : constant Natural :=
                 (if Last >= Start then UI_Text_Width (Tabs (Start .. Last)) else 0);
            begin
               Count := Count + 1;
               Sum_W := Sum_W + Natural'Max (64, W + 2 * BUTTON_TEXT_INSET + 12);
            end;
            if I < Tabs'Last then
               Start := I + 1;
            end if;
         end if;
      end loop;
      Add_Node (T, Tab_Strip, First_Id, N);
      if N /= No_Node then
         Store (T, N, Tabs);
         T.Nodes (N).Val_Current := Selected_Index;
         T.Nodes (N).Val_Max := (if Count > 0 then Count - 1 else 0);
         T.Nodes (N).Enabled := Enabled;
         declare
            Min_W : constant Extent := To_Extent (Natural'Min (Sum_W, Natural'Max (120, Count * 48)));
            Pref_W : constant Extent := To_Extent (Natural'Max (Min_W, Sum_W));
         begin
            T.Nodes (N).Width := (Min_W, Pref_W, (if Fill then Expanding else Preferred), 1);
            T.Nodes (N).Height := BD.Fixed_Hint (M.Control_Height + 2);
         end;
      end if;
   end Add_Tab_Strip;

   procedure Add_Text_Input
     (T : in out Tree; Placeholder : String; Id : Widget_Id;
      Enabled : Boolean := True;
      Min_Width : Extent := 120; Pref_Width : Extent := 220;
      Fill : Boolean := True;
      Accessible_Name : String := "")
   is
      N : Node_Ref;
   begin
      Add_Node (T, Text_Input, Id, N);
      if N /= No_Node then
         Store (T, N, Placeholder);
         Store2 (T, N, Accessible_Name);
         T.Nodes (N).Enabled := Enabled;
         T.Nodes (N).Width :=
           (Min_Width, Natural'Max (Min_Width, Pref_Width),
            (if Fill then Expanding else Preferred), 1);
         T.Nodes (N).Height := BD.Fixed_Hint (M.Control_Height);
      end if;
   end Add_Text_Input;

   procedure Add_Multiline_Input
     (T : in out Tree; Placeholder : String; Id : Widget_Id;
      Min_Height : Extent := 72; Pref_Height : Extent := 110;
      Enabled : Boolean := True;
      Fill_Height : Boolean := True;
      Accessible_Name : String := "")
   is
      N : Node_Ref;
   begin
      Add_Node (T, Multiline_Input, Id, N);
      if N /= No_Node then
         Store (T, N, Placeholder);
         Store2 (T, N, Accessible_Name);
         T.Nodes (N).Enabled := Enabled;
         T.Nodes (N).Scrolls := True;
         T.Nodes (N).Width := (120, 260, Expanding, 1);
         T.Nodes (N).Height :=
           (Min_Height, Natural'Max (Min_Height, Pref_Height),
            (if Fill_Height then Expanding else Preferred), 1);
      end if;
   end Add_Multiline_Input;

   procedure Add_Table
     (T : in out Tree; Id : Widget_Id;
      Row_Count : Natural;
      Selected_Row : Natural := 0;
      Scroll_Row : Natural := 0;
      Row_Height : Extent := CuBit.UI_Metrics.Default_Row_Height;
      Min_Height : Extent := 120;
      Header_Base_Id : Widget_Id := No_Id;
      Scrollbar_Id : Widget_Id := No_Id;
      Fill : Boolean := True)
   is
      N : Node_Ref;
   begin
      Add_Node (T, Table_View, Id, N);
      if N /= No_Node then
         T.Nodes (N).Val_Max := Row_Count;
         T.Nodes (N).Val_Current := Selected_Row;
         T.Nodes (N).Scroll_Y := Scroll_Row;
         T.Nodes (N).Table_Row_H := Natural'Max (16, Row_Height);
         T.Nodes (N).Table_Header_Id := Header_Base_Id;
         T.Nodes (N).Table_Scroll_Id := Scrollbar_Id;
         T.Nodes (N).Scrolls := True;
         T.Nodes (N).Width := (160, 420, (if Fill then Expanding else Preferred), 1);
         T.Nodes (N).Height := (Min_Height, Natural'Max (Min_Height, 240), (if Fill then Expanding else Preferred), 1);
      end if;
   end Add_Table;

   procedure Add_Icon_Button
     (T : in out Tree; Label : String; Id : Widget_Id;
      Icon_Slot : Natural;
      Icon_Size : Positive := 16;
      Use_Tint : Boolean := False;
      Fill : Boolean := False;
      Tone : Button_Tone := Button_Normal;
      Enabled : Boolean := True;
      Selected : Boolean := False;
      Shortcut : CuBit.Keys.Chord := CuBit.Keys.No_Chord;
      Hint_Width : Extent := 0;
      Accessible_Name : String := "")
   is
      N : Node_Ref;
      Pad : constant Natural := 8;
      Gap : constant Natural := M.Space_S;
      W : Natural := 2 * Pad + Icon_Size;
   begin
      if Label'Length > 0 then
         W := W + Gap + UI_Text_Width (Label);
      end if;
      if Hint_Width > 0 then
         W := W + Gap + Hint_Width;
      end if;
      Add_Node (T, Icon_Button, Id, N);
      if N /= No_Node then
         Store (T, N, Label);
         Store2 (T, N, Accessible_Name);
         T.Nodes (N).Icon_Slot := Icon_Slot;
         T.Nodes (N).Icon_Size := Icon_Size;
         T.Nodes (N).Use_Tint := Use_Tint;
         T.Nodes (N).Btn_Tone := Tone;
         T.Nodes (N).Enabled := Enabled;
         T.Nodes (N).Selected := Selected;
         T.Nodes (N).Shortcut := Shortcut;
         declare
            Width : constant Extent :=
              To_Extent (Natural'Max (W, (if Label'Length > 0 then Button_Minimum_Width else Icon_Size + 12)));
            Height : constant Extent :=
              To_Extent (Natural'Max (M.Control_Height, Icon_Size + 10));
         begin
            T.Nodes (N).Width := (Width, Width, (if Fill then Expanding else Fixed), 1);
            T.Nodes (N).Height := BD.Fixed_Hint (Height);
         end;
      end if;
   end Add_Icon_Button;

   procedure Add_Icon
     (T : in out Tree; Icon_Slot : Natural; Edge : Positive := 24;
      Id : Widget_Id := No_Id;
      Extra_Width : Extent := 0)
   is
      N : Node_Ref;
   begin
      Add_Node (T, Icon, Id, N);
      if N /= No_Node then
         T.Nodes (N).Icon_Slot := Icon_Slot;
         T.Nodes (N).Icon_Size := Edge;
         T.Nodes (N).Width := BD.Fixed_Hint (Plus (To_Extent (Edge), Extra_Width));
         T.Nodes (N).Height := BD.Fixed_Hint (To_Extent (Edge));
      end if;
   end Add_Icon;

   procedure Add_Context_Help
     (T : in out Tree; Id : Widget_Id;
      Title : String; Text : String)
   is
      N : Node_Ref;
   begin
      if Text'Length = 0 then
         return;
      end if;
      Add_Node (T, Context_Help, Id, N);
      if N /= No_Node then
         Store (T, N, Text);
         Store2 (T, N, Title);
         T.Nodes (N).Width := BD.Fixed_Hint (Context_Help_Target_Size);
         T.Nodes (N).Height := BD.Fixed_Hint (Context_Help_Target_Size);
      end if;
   end Add_Context_Help;

   procedure Add_Separator (T : in out Tree; Id : Widget_Id := No_Id) is
      N : Node_Ref;
      In_Row : constant Boolean := T.Open /= No_Node and then T.Nodes (T.Open).Kind = Row_Box;
   begin
      Add_Node (T, Separator, Id, N);
      if N /= No_Node then
         if In_Row then
            T.Nodes (N).Width := BD.Fixed_Hint (2 * M.Space_XS + 1);
            T.Nodes (N).Height := BD.Fixed_Hint (Natural'Max (12, M.Control_Height - 4));
         else
            T.Nodes (N).Width := (0, 0, Expanding, 1);
            T.Nodes (N).Height := BD.Fixed_Hint (M.Separator_Height);
         end if;
      end if;
   end Add_Separator;

   procedure Add_Status_Bar (T : in out Tree; Id : Widget_Id) is
      N : Node_Ref;
   begin
      Add_Node (T, Status_Bar, Id, N);
      if N /= No_Node then
         T.Nodes (N).Chrome := Status_Chrome;
         T.Nodes (N).Width := (0, 0, Expanding, 1);
         T.Nodes (N).Height := BD.Fixed_Hint (M.Compact_Row_Height);
      end if;
   end Add_Status_Bar;

   procedure Add_Block
     (T : in out Tree; Id : Widget_Id; Width, Height : Size_Hint; Scrolls : Boolean := False)
   is
      N : Node_Ref;
   begin
      Add_Node (T, Block, Id, N);
      if N /= No_Node then
         T.Nodes (N).Width := Width;
         T.Nodes (N).Height := Height;
         T.Nodes (N).Scrolls := Scrolls;
      end if;
   end Add_Block;

   procedure Add_Glue (T : in out Tree; Stretch : BD.Stretch_Factor := 1) is
      N : Node_Ref;
      Along_Row : constant Boolean :=
        T.Open /= No_Node and then T.Nodes (T.Open).Kind in Row_Box | Form_Row_Box;
      Grows : constant Size_Hint := (0, 0, Expanding, Stretch);
      Still : constant Size_Hint := (0, 0, Preferred, 1);
   begin
      Add_Node (T, Glue, No_Id, N);
      if N /= No_Node then
         T.Nodes (N).Width := (if Along_Row then Grows else Still);
         T.Nodes (N).Height := (if Along_Row then Still else Grows);
      end if;
   end Add_Glue;

   procedure Add_Gap (T : in out Tree; Length : Extent) is
      N : Node_Ref;
   begin
      Add_Node (T, Gap, No_Id, N);
      if N /= No_Node then
         T.Nodes (N).Width := BD.Fixed_Hint (Length);
         T.Nodes (N).Height := BD.Fixed_Hint (Length);
      end if;
   end Add_Gap;

   ---------------------------------------------------------------------------
   --  Measuring and arranging
   ---------------------------------------------------------------------------
   type Axis is (Horizontal, Vertical);

   function Hint_Of (T : Tree; N : Node_Ref; Along : Axis) return Size_Hint is
     (if Along = Horizontal then T.Nodes (N).Width else T.Nodes (N).Height);

   function Pad_Sum (T : Tree; N : Node_Ref; Along : Axis) return Extent is
     (if Along = Horizontal then Plus (T.Nodes (N).Pad_Left, T.Nodes (N).Pad_Right)
      else Plus (T.Nodes (N).Pad_Top, T.Nodes (N).Pad_Bottom));

   --  The hint of children laid end to end along an axis: sums of their
   --  minimums and preferred lengths, with spacing and asymmetric pads;
   --  expanding if any child does.
   function Sum_Hint (Hints : BD.Hint_Array; Spacing, Pads : Extent) return Size_Hint is
      Minimum, Natural_Length : Extent := Pads;
      Kind : Policy := Fixed;
      Stretch : BD.Stretch_Factor := 1;
   begin
      for I in Hints'Range loop
         if I > Hints'First then
            Minimum := Plus (Minimum, Spacing);
            Natural_Length := Plus (Natural_Length, Spacing);
         end if;
         Minimum := Plus (Minimum, Hints (I).Minimum);
         Natural_Length := Plus (Natural_Length, Hints (I).Preferred);
         if Hints (I).Kind = Expanding then
            Kind := Expanding;
            Stretch := Natural'Max (Stretch, Hints (I).Stretch);
         elsif Hints (I).Kind = Preferred and then Kind = Fixed then
            Kind := Preferred;
         end if;
      end loop;
      if Kind = Fixed and then Minimum /= Natural_Length then
         Kind := Preferred;
      end if;
      return (Minimum, Natural_Length, Kind, Stretch);
   end Sum_Hint;

   --  The hint of children side by side across an axis: the largest.
   function Max_Hint (Hints : BD.Hint_Array; Pads : Extent) return Size_Hint is
      Result : Size_Hint := (0, 0, Fixed, 1);
   begin
      for I in Hints'Range loop
         Result := (if I = Hints'First then Hints (I) else BD.Merge (Result, Hints (I)));
      end loop;
      Result.Minimum := Plus (Result.Minimum, Pads);
      Result.Preferred := Plus (Result.Preferred, Pads);
      return Result;
   end Max_Hint;

   --  The children's hints along an axis, in order.
   procedure Child_Hints (T : Tree; N : Node_Ref; Along : Axis; Hints : out BD.Hint_Array) is
      C : Node_Ref := T.Nodes (N).First_Child;
   begin
      for I in Hints'Range loop
         Hints (I) := Hint_Of (T, C, Along);
         C := T.Nodes (C).Next;
      end loop;
   end Child_Hints;

   --  A grid's per-column (Horizontal) or per-row (Vertical) hints.
   procedure Track_Hints (T : Tree; N : Node_Ref; Along : Axis; Hints : out BD.Hint_Array) is
      Columns : constant Positive := T.Nodes (N).Columns;
      C : Node_Ref := T.Nodes (N).First_Child;
      Index : Natural := 0;
      Seen : array (Hints'Range) of Boolean := [others => False];
   begin
      Hints := [others => (0, 0, Fixed, 1)];
      while C /= No_Node loop
         declare
            Track : constant Positive :=
              (if Along = Horizontal then Index mod Columns + 1 else Index / Columns + 1);
            H : constant Size_Hint := Hint_Of (T, C, Along);
         begin
            Hints (Track) := (if Seen (Track) then BD.Merge (Hints (Track), H) else H);
            Seen (Track) := True;
         end;
         Index := Index + 1;
         C := T.Nodes (C).Next;
      end loop;
   end Track_Hints;

   function Track_Count (T : Tree; N : Node_Ref; Along : Axis) return BD.Item_Count is
     (if Along = Horizontal then Natural'Min (T.Nodes (N).Columns, T.Nodes (N).Children)
      else (T.Nodes (N).Children + T.Nodes (N).Columns - 1) / T.Nodes (N).Columns);

   procedure Set_Hint (T : in out Tree; N : Node_Ref; Along : Axis; Measured : Size_Hint) is
      Rule : constant Growth :=
        (if Along = Horizontal then T.Nodes (N).Width_Growth else T.Nodes (N).Height_Growth);
      Hint : Size_Hint := Measured;
   begin
      if Along = Horizontal and then T.Nodes (N).Min_Width_Floor > 0 then
         Hint.Minimum := Natural'Max (Hint.Minimum, T.Nodes (N).Min_Width_Floor);
         Hint.Preferred := Natural'Max (Hint.Preferred, Hint.Minimum);
         if Hint.Kind = Fixed and then Hint.Minimum /= Hint.Preferred then
            Hint.Kind := Preferred;
         end if;
      end if;
      case Rule is
         when From_Content => null;
         when Shrink_Wrap =>
            if Hint.Kind = Expanding then
               Hint.Kind := Preferred;
            end if;
         when Fill =>
            Hint.Kind := Expanding;
      end case;
      if Along = Horizontal then
         T.Nodes (N).Width := Hint;
      else
         T.Nodes (N).Height := Hint;
      end if;
   end Set_Hint;

   --  Child width when packed inside a Flow_Row_Box of inner width Inner_W.
   function Flow_Child_Width (T : Tree; C : Node_Ref; Inner_W : Extent) return Extent is
      Pref : constant Extent := T.Nodes (C).Width.Preferred;
      Min : constant Extent := T.Nodes (C).Width.Minimum;
   begin
      if Pref <= Inner_W then
         return Pref;
      elsif Min <= Inner_W then
         return Inner_W;
      else
         return Min;
      end if;
   end Flow_Child_Width;

   --  Refresh a Form_Row_Box's horizontal Size_Hint from its Key_Width and children.
   procedure Update_Form_Row_Width (T : in out Tree; N : Node_Ref) is
      Pads : constant Extent := Pad_Sum (T, N, Horizontal);
      LW : constant Extent := T.Nodes (N).Key_Width;
      Gap : constant Extent :=
        (if LW > 0 and then T.Nodes (N).Children > 0 then T.Nodes (N).Row_Spacing else 0);
      Prefix : constant Extent := Plus (LW, Gap);
   begin
      if T.Nodes (N).Children = 0 then
         Set_Hint (T, N, Horizontal, BD.Fixed_Hint (Plus (Prefix, Pads)));
      else
         declare
            Hints : BD.Hint_Array (1 .. T.Nodes (N).Children);
            CH : Size_Hint;
            Min_W, Pref_W : Extent;
         begin
            Child_Hints (T, N, Horizontal, Hints);
            CH := Sum_Hint (Hints, T.Nodes (N).Spacing, 0);
            Min_W := Plus (Prefix, Plus (CH.Minimum, Pads));
            Pref_W := Plus (Prefix, Plus (CH.Preferred, Pads));
            Set_Hint (T, N, Horizontal, (Min_W, Natural'Max (Min_W, Pref_W), Expanding, 1));
         end;
      end if;
   end Update_Form_Row_Width;

   --  Post-order: a node's hint along the axis from its children's. Leaf
   --  widths come from their text; heights need the arranged width.
   procedure Measure_Axis (T : in out Tree; N : Node_Ref; Along : Axis) is
      Item : Node renames T.Nodes (N);
   begin
      case Item.Kind is
         when Label =>
            if Along = Horizontal then
               declare
                  W : constant Extent := To_Extent (Text_Width (Text_Of (T, N), Item.Style));
               begin
                  if Item.Fill_Text then
                     Item.Width := (Natural'Min (W, 40), W, Expanding, 1);
                  else
                     Item.Width := BD.Fixed_Hint (W);
                  end if;
               end;
            else
               Item.Height := BD.Fixed_Hint (M.Line_Height);
            end if;
         when Wrapping_Label =>
            declare
               Text : constant String := Text_Of (T, N);
            begin
               if Along = Horizontal then
                  declare
                     Whole : constant Extent := To_Extent (Text_Width (Text, Item.Style));
                     Least : constant Extent := Natural'Min
                       (Whole, To_Extent (Natural'Max (Wrap_Minimum_Width, Longest_Word (Text, Item.Style))));
                  begin
                     Item.Width := (Least, Natural'Max (Least, Natural'Min (Whole, Wrap_Preferred_Width)),
                                    Expanding, 1);
                  end;
               else
                  Item.Height := BD.Fixed_Hint
                    (To_Extent (Line_Count (Text, Item.Style, Item.Box.w) * M.Line_Height));
               end if;
            end;
         when Button | Block | Glue | Gap | Badge | Key_Value | Checkbox | Radio | Separator | Status_Bar
            | Spinner | Slider | Text_Field | Segmented | Icon_Button | Icon | Context_Help
            | Toggle_Button | Tab_Strip | Text_Input | Multiline_Input | Table_View =>
            null;
         when Flow_Row_Box =>
            declare
               C : Node_Ref := Item.First_Child;
            begin
               while C /= No_Node loop
                  Measure_Axis (T, C, Along);
                  C := T.Nodes (C).Next;
               end loop;
            end;
            declare
               Pads : constant Extent := Pad_Sum (T, N, Along);
            begin
               if Item.Children = 0 then
                  Set_Hint (T, N, Along, BD.Fixed_Hint (Pads));
               elsif Along = Horizontal then
                  declare
                     Hints : BD.Hint_Array (1 .. Item.Children);
                     Max_Min : Extent := 0;
                     Sum_Pref : Extent := Pads;
                  begin
                     Child_Hints (T, N, Horizontal, Hints);
                     for I in Hints'Range loop
                        Max_Min := Natural'Max (Max_Min, Hints (I).Minimum);
                        if I > Hints'First then
                           Sum_Pref := Plus (Sum_Pref, Item.Spacing);
                        end if;
                        Sum_Pref := Plus (Sum_Pref, Hints (I).Preferred);
                     end loop;
                     declare
                        Min_W : constant Extent := Plus (Max_Min, Pads);
                        Pref_W : constant Extent := Natural'Max (Min_W, Sum_Pref);
                     begin
                        Set_Hint (T, N, Horizontal,
                          (Min_W, Pref_W, (if Min_W = Pref_W then Fixed else Preferred), 1));
                     end;
                  end;
               else
                  declare
                     Inner_W : constant Extent :=
                       Minus (Item.Box.w, Pad_Sum (T, N, Horizontal));
                     C : Node_Ref := Item.First_Child;
                     Line_W : Extent := 0;
                     Line_H : Extent := 0;
                     Total_H : Extent := 0;
                     Line_Num : Natural := 0;
                  begin
                     while C /= No_Node loop
                        declare
                           CW : constant Extent := Flow_Child_Width (T, C, Inner_W);
                           CH : constant Extent := T.Nodes (C).Height.Preferred;
                        begin
                           if Line_W > 0 and then Plus (Line_W, Plus (Item.Spacing, CW)) > Inner_W then
                              Line_Num := Line_Num + 1;
                              if Line_Num > 1 then
                                 Total_H := Plus (Total_H, Item.Row_Spacing);
                              end if;
                              Total_H := Plus (Total_H, Line_H);
                              Line_W := CW;
                              Line_H := CH;
                           else
                              if Line_W > 0 then
                                 Line_W := Plus (Line_W, Plus (Item.Spacing, CW));
                              else
                                 Line_W := CW;
                              end if;
                              Line_H := Natural'Max (Line_H, CH);
                           end if;
                        end;
                        C := T.Nodes (C).Next;
                     end loop;
                     if Line_W > 0 or else Line_H > 0 then
                        Line_Num := Line_Num + 1;
                        if Line_Num > 1 then
                           Total_H := Plus (Total_H, Item.Row_Spacing);
                        end if;
                        Total_H := Plus (Total_H, Line_H);
                     end if;
                     Set_Hint (T, N, Vertical, BD.Fixed_Hint (Plus (Total_H, Pads)));
                  end;
               end if;
            end;
         when Form_Box =>
            declare
               C : Node_Ref := Item.First_Child;
            begin
               while C /= No_Node loop
                  Measure_Axis (T, C, Along);
                  C := T.Nodes (C).Next;
               end loop;
            end;
            declare
               Pads : constant Extent := Pad_Sum (T, N, Along);
            begin
               if Along = Horizontal then
                  declare
                     Shared_W : Extent := Item.Key_Width;
                     C : Node_Ref := Item.First_Child;
                  begin
                     while C /= No_Node loop
                        if T.Nodes (C).Kind = Form_Row_Box then
                           declare
                              LW : constant Extent :=
                                To_Extent (Text_Width (Text_Of (T, C), T.Nodes (C).Style));
                           begin
                              Shared_W := Natural'Max (Shared_W, LW);
                           end;
                        end if;
                        C := T.Nodes (C).Next;
                     end loop;
                     C := Item.First_Child;
                     while C /= No_Node loop
                        if T.Nodes (C).Kind = Form_Row_Box then
                           T.Nodes (C).Key_Width := Shared_W;
                           T.Nodes (C).Row_Spacing := Item.Row_Spacing;
                           Update_Form_Row_Width (T, C);
                        end if;
                        C := T.Nodes (C).Next;
                     end loop;
                  end;
                  declare
                     Hints : BD.Hint_Array (1 .. Item.Children);
                  begin
                     Child_Hints (T, N, Horizontal, Hints);
                     Set_Hint (T, N, Horizontal, Max_Hint (Hints, Pads));
                  end;
               else
                  declare
                     Hints : BD.Hint_Array (1 .. Item.Children);
                  begin
                     Child_Hints (T, N, Vertical, Hints);
                     Set_Hint (T, N, Vertical, Sum_Hint (Hints, Item.Spacing, Pads));
                  end;
               end if;
            end;
         when Form_Row_Box =>
            declare
               C : Node_Ref := Item.First_Child;
            begin
               while C /= No_Node loop
                  Measure_Axis (T, C, Along);
                  C := T.Nodes (C).Next;
               end loop;
            end;
            if Along = Horizontal then
               declare
                  Self_W : constant Extent :=
                    To_Extent (Text_Width (Text_Of (T, N), Item.Style));
               begin
                  T.Nodes (N).Key_Width := Natural'Max (T.Nodes (N).Key_Width, Self_W);
               end;
               Update_Form_Row_Width (T, N);
            else
               declare
                  Pads : constant Extent := Pad_Sum (T, N, Vertical);
                  Min_H : Extent := M.Line_Height;
                  Pref_H : Extent := M.Line_Height;
               begin
                  if Item.Children > 0 then
                     declare
                        Hints : BD.Hint_Array (1 .. Item.Children);
                        MH : Size_Hint;
                     begin
                        Child_Hints (T, N, Vertical, Hints);
                        MH := Max_Hint (Hints, 0);
                        Min_H := Natural'Max (Min_H, MH.Minimum);
                        Pref_H := Natural'Max (Min_H, MH.Preferred);
                     end;
                  end if;
                  Min_H := Plus (Min_H, Pads);
                  Pref_H := Plus (Pref_H, Pads);
                  Set_Hint (T, N, Vertical,
                    (Min_H, Pref_H, (if Min_H = Pref_H then Fixed else Preferred), 1));
               end;
            end if;
         when Row_Box | Column_Box | Grid_Box =>
            declare
               C : Node_Ref := Item.First_Child;
            begin
               while C /= No_Node loop
                  Measure_Axis (T, C, Along);
                  C := T.Nodes (C).Next;
               end loop;
            end;
            declare
               Pads : constant Extent := Pad_Sum (T, N, Along);
            begin
               if Item.Kind = Grid_Box then
                  declare
                     Hints : BD.Hint_Array (1 .. Track_Count (T, N, Along));
                  begin
                     Track_Hints (T, N, Along, Hints);
                     Set_Hint (T, N, Along, Sum_Hint
                       (Hints, (if Along = Horizontal then Item.Spacing else Item.Row_Spacing), Pads));
                  end;
               else
                  declare
                     Hints : BD.Hint_Array (1 .. Item.Children);
                     Main : constant Axis := (if Item.Kind = Row_Box then Horizontal else Vertical);
                  begin
                     Child_Hints (T, N, Along, Hints);
                     Set_Hint (T, N, Along,
                       (if Along = Main then Sum_Hint (Hints, Item.Spacing, Pads)
                        else Max_Hint (Hints, Pads)));
                  end;
               end if;
            end;
         when Scroll_Box =>
            declare
               C : Node_Ref := Item.First_Child;
            begin
               while C /= No_Node loop
                  Measure_Axis (T, C, Along);
                  C := T.Nodes (C).Next;
               end loop;
            end;
            declare
               Hints : BD.Hint_Array (1 .. Item.Children);
               Pads : constant Extent := Pad_Sum (T, N, Along);
            begin
               Child_Hints (T, N, Along, Hints);
               if Along = Horizontal then
                  declare
                     MH : Size_Hint := Max_Hint (Hints, Pads);
                  begin
                     --  Allow a Fill scroll pane to fit narrow windows cleanly.
                     if Item.Width_Growth = Fill then
                        MH.Minimum := Natural'Min (MH.Minimum, Plus (80, Pads));
                        MH.Preferred := Natural'Max (MH.Minimum, MH.Preferred);
                     end if;
                     Set_Hint (T, N, Horizontal, MH);
                  end;
               else
                  declare
                     SH : constant Size_Hint := Sum_Hint (Hints, Item.Spacing, 0);
                     Inner_H : constant Extent := SH.Preferred;
                     Total_H : constant Extent := Plus (Inner_H, Pads);
                     Min_H : constant Extent :=
                       Natural'Min (Plus (Item.Min_Scroll_H, Pads), Total_H);
                  begin
                     T.Nodes (N).Content_H := Inner_H;
                     Set_Hint (T, N, Vertical,
                       (Minimum => Min_H,
                        Preferred => Natural'Max (Min_H, Total_H),
                        Kind => Expanding, Stretch => 1));
                  end;
               end if;
            end;
         when Split_Box =>
            declare
               C : Node_Ref := Item.First_Child;
            begin
               while C /= No_Node loop
                  Measure_Axis (T, C, Along);
                  C := T.Nodes (C).Next;
               end loop;
            end;
            declare
               Pads : constant Extent := Pad_Sum (T, N, Along);
               Main : constant Axis := (if Item.Split_Vertical then Horizontal else Vertical);
            begin
               if Along = Main then
                  declare
                     Min_Span : constant Extent :=
                       Plus (Plus (Item.Split_Min, Item.Split_Min_Second),
                             Plus (Item.Split_Divider, Pads));
                  begin
                     Set_Hint (T, N, Along, (Min_Span, Min_Span, Expanding, 1));
                  end;
               else
                  declare
                     Hints : BD.Hint_Array (1 .. Item.Children);
                  begin
                     Child_Hints (T, N, Along, Hints);
                     Set_Hint (T, N, Along, Max_Hint (Hints, Pads));
                  end;
               end if;
            end;
      end case;
   end Measure_Axis;

   procedure Place (T : in out Tree; N : Node_Ref; Along : Axis; Offset, Length : Natural) is
   begin
      if Along = Horizontal then
         T.Nodes (N).Box.x := Offset;
         T.Nodes (N).Box.w := Length;
      else
         T.Nodes (N).Box.y := Offset;
         T.Nodes (N).Box.h := Length;
         T.Nodes (N).Signed_Y := Integer (Offset);
         T.Nodes (N).Clipped_Out := False;
      end if;
   end Place;

   --  A child across a cell from Offset, Length long: its length (all of
   --  it when it expands) placed by Align.
   procedure Place_Across
     (T : in out Tree; C : Node_Ref; Along : Axis; Offset, Length : Natural; Align : Alignment)
   is
      Taken : Extent;
      Status : BD.Fit;
   begin
      BD.Cross (Hint_Of (T, C, Along), To_Extent (Length), Taken, Status);
      if Status = BD.Too_Small then
         T.Short := True;
      end if;
      declare
         use type CuBit.Locale.Writing_Direction;
         Slack : constant Natural := Minus (Length, Taken);
         Eff_Align : constant Alignment :=
           (if Along = Horizontal and then T.Direction = CuBit.Locale.Direction_RTL then
              (case Align is
                  when Align_Start  => Align_End,
                  when Align_Center => Align_Center,
                  when Align_End    => Align_Start)
            else Align);
      begin
         Place (T, C, Along, Offset + (case Eff_Align is when Align_Start => 0, when Align_Center => Slack / 2,
                                                            when Align_End => Slack), Taken);
      end;
   end Place_Across;

   --  Recursively translate descendants of a Scroll_Box by -Scroll_Delta,
   --  marking nodes completely outside [Clip_Y, Clip_Bottom] as Clipped_Out.
   procedure Shift_Subtree_Y
     (T : in out Tree; N : Node_Ref; Delta_Y : Natural; Clip_Y, Clip_Bottom : Natural)
   is
      New_Y : constant Integer := T.Nodes (N).Signed_Y - Integer (Delta_Y);
      H : constant Natural := T.Nodes (N).Box.h;
      End_Y : constant Integer := New_Y + Integer (H);
      C : Node_Ref := T.Nodes (N).First_Child;
   begin
      T.Nodes (N).Signed_Y := New_Y;
      if End_Y <= Integer (Clip_Y) or else New_Y >= Integer (Clip_Bottom) then
         T.Nodes (N).Clipped_Out := True;
      else
         T.Nodes (N).Clipped_Out := False;
         if New_Y >= 0 then
            T.Nodes (N).Box.y := Natural (New_Y);
         else
            T.Nodes (N).Box.y := 0;
         end if;
      end if;
      if T.Nodes (N).Kind = Scroll_Box then
         if T.Nodes (N).View_Box.y >= Delta_Y then
            T.Nodes (N).View_Box.y := T.Nodes (N).View_Box.y - Delta_Y;
         end if;
         if T.Nodes (N).Aux_Box.y >= Delta_Y then
            T.Nodes (N).Aux_Box.y := T.Nodes (N).Aux_Box.y - Delta_Y;
         end if;
      elsif T.Nodes (N).Kind in Split_Box | Form_Row_Box then
         if T.Nodes (N).Aux_Box.y >= Delta_Y then
            T.Nodes (N).Aux_Box.y := T.Nodes (N).Aux_Box.y - Delta_Y;
         end if;
      end if;
      while C /= No_Node loop
         Shift_Subtree_Y (T, C, Delta_Y, Clip_Y, Clip_Bottom);
         C := T.Nodes (C).Next;
      end loop;
   end Shift_Subtree_Y;

   --  Top-down: the node already has its place along the axis; place its
   --  children within it, then theirs.
   procedure Arrange_Axis (T : in out Tree; N : Node_Ref; Along : Axis) is
      Kind : constant Node_Kind := T.Nodes (N).Kind;
      Pad_Start : constant Extent :=
        (if Along = Horizontal then T.Nodes (N).Pad_Left else T.Nodes (N).Pad_Top);
      Pad_End : constant Extent :=
        (if Along = Horizontal then T.Nodes (N).Pad_Right else T.Nodes (N).Pad_Bottom);
      Start : constant Natural :=
        (if Along = Horizontal then T.Nodes (N).Box.x else T.Nodes (N).Box.y) + Pad_Start;
      Inner : constant Extent :=
        Minus ((if Along = Horizontal then T.Nodes (N).Box.w else T.Nodes (N).Box.h),
               Plus (Pad_Start, Pad_End));
   begin
      if Kind not in Container_Kind then
         return;
      end if;

      if Kind = Scroll_Box then
         if Along = Horizontal then
            declare
               C : Node_Ref := T.Nodes (N).First_Child;
            begin
               while C /= No_Node loop
                  Place_Across (T, C, Horizontal, Start, Inner, T.Nodes (N).Align);
                  Arrange_Axis (T, C, Horizontal);
                  C := T.Nodes (C).Next;
               end loop;
            end;
            return;
         else
            --  Vertical pass on Scroll_Box: detect overflow, reserve scrollbar
            --  and reflow children horizontally if needed, lay out children at
            --  their natural heights, and shift by Clamped_Scroll.
            declare
               Box : constant Rect := T.Nodes (N).Box;
               Inner_W : constant Extent :=
                 Minus (Box.w, Plus (T.Nodes (N).Pad_Left, T.Nodes (N).Pad_Right));
               Avail_H : constant Extent := Inner;
               Bar_W : constant Extent := Scrollbar_Track_Width;
               Bar_Gap : constant Extent := M.Space_XS;
               Content_W : Extent := Inner_W;
               Content_H : Natural := T.Nodes (N).Content_H;
               Needs_Bar : Boolean := Content_H > Avail_H;
            begin
               if Needs_Bar and then Inner_W > Plus (Bar_W, Plus (Bar_Gap, 24)) then
                  Content_W := Minus (Inner_W, Plus (Bar_W, Bar_Gap));
                  --  Reflow children to narrower width so wrapping text stays clear of scrollbar.
                  declare
                     C : Node_Ref := T.Nodes (N).First_Child;
                     Hints : BD.Hint_Array (1 .. T.Nodes (N).Children);
                  begin
                     while C /= No_Node loop
                        Place_Across (T, C, Horizontal, Box.x + T.Nodes (N).Pad_Left,
                                      Content_W, T.Nodes (N).Align);
                        Arrange_Axis (T, C, Horizontal);
                        Measure_Axis (T, C, Vertical);
                        C := T.Nodes (C).Next;
                     end loop;
                     Child_Hints (T, N, Vertical, Hints);
                     Content_H := Sum_Hint (Hints, T.Nodes (N).Spacing, 0).Preferred;
                     T.Nodes (N).Content_H := Content_H;
                     Needs_Bar := Content_H > Avail_H;
                  end;
               end if;

               T.Nodes (N).Needs_Bar := Needs_Bar;
               T.Nodes (N).View_Box :=
                 (x => Box.x + T.Nodes (N).Pad_Left,
                  y => Start,
                  w => (if Needs_Bar then Content_W else Inner_W),
                  h => Avail_H);
               if Needs_Bar and then Box.w > Bar_W + 2 and then Box.h > 4 then
                  T.Nodes (N).Aux_Box :=
                    (x => Box.x + Box.w - Bar_W - (if T.Nodes (N).Chrome /= No_Chrome then 2 else 0),
                     y => Box.y + (if T.Nodes (N).Chrome /= No_Chrome then 2 else 0),
                     w => Bar_W,
                     h => Minus (Box.h, (if T.Nodes (N).Chrome /= No_Chrome then 4 else 0)));
               else
                  T.Nodes (N).Aux_Box := (others => 0);
               end if;

               declare
                  Max_Scroll : constant Natural :=
                    (if Content_H > Avail_H then Content_H - Avail_H else 0);
                  Clamped : constant Natural := Natural'Min (T.Nodes (N).Scroll_Y, Max_Scroll);
               begin
                  T.Nodes (N).Clamped_Scroll := Clamped;
                  if T.Nodes (N).Children > 0 then
                     declare
                        Hints : BD.Hint_Array (1 .. T.Nodes (N).Children);
                        Spans : BD.Span_Array (Hints'Range);
                        Status : BD.Fit;
                        C : Node_Ref := T.Nodes (N).First_Child;
                        Layout_H : constant Extent := To_Extent (Natural'Max (Avail_H, Content_H));
                     begin
                        Child_Hints (T, N, Vertical, Hints);
                        BD.Distribute (Hints, To_Extent (Start), Layout_H, T.Nodes (N).Spacing,
                                       Spans, Status);
                        for I in Spans'Range loop
                           Place (T, C, Vertical, Spans (I).Offset, Spans (I).Length);
                           Arrange_Axis (T, C, Vertical);
                           if Clamped > 0 or else
                              Spans (I).Offset + Spans (I).Length > Start + Avail_H
                           then
                              Shift_Subtree_Y (T, C, Clamped, Start, Start + Avail_H);
                           end if;
                           C := T.Nodes (C).Next;
                        end loop;
                     end;
                  end if;
               end;
            end;
            return;
         end if;
      end if;

      if Kind = Form_Row_Box then
         if Along = Horizontal then
            declare
               use type CuBit.Locale.Writing_Direction;
               RTL : constant Boolean := T.Direction = CuBit.Locale.Direction_RTL;
               LW : constant Extent := Natural'Min (Inner, T.Nodes (N).Key_Width);
               Gap : constant Extent :=
                 (if LW > 0 then Natural'Min (Minus (Inner, LW), T.Nodes (N).Row_Spacing) else 0);
               Ctrl_W : constant Extent := Minus (Inner, Plus (LW, Gap));
               Label_X : constant Natural := (if RTL then Start + Inner - LW else Start);
               Ctrl_X : constant Natural := (if RTL then Start else Start + LW + Gap);
            begin
               T.Nodes (N).Aux_Box.x := Label_X;
               T.Nodes (N).Aux_Box.w := LW;
               if T.Nodes (N).Children > 0 then
                  declare
                     Hints : BD.Hint_Array (1 .. T.Nodes (N).Children);
                     Spans : BD.Span_Array (Hints'Range);
                     Status : BD.Fit;
                     C : Node_Ref := T.Nodes (N).First_Child;
                  begin
                     Child_Hints (T, N, Horizontal, Hints);
                     BD.Distribute (Hints, To_Extent (Ctrl_X), Ctrl_W, T.Nodes (N).Spacing, Spans, Status);
                     if Status = BD.Too_Small then
                        T.Short := True;
                     end if;
                     for I in Spans'Range loop
                        declare
                           Off : Natural := Spans (I).Offset;
                        begin
                           if RTL then
                              declare
                                 Rel_End : constant Natural := Minus (Spans (I).Offset, Ctrl_X) + Spans (I).Length;
                              begin
                                 Off := (if Rel_End <= Ctrl_W then Ctrl_X + (Ctrl_W - Rel_End) else Ctrl_X);
                              end;
                           end if;
                           Place (T, C, Horizontal, Off, Spans (I).Length);
                        end;
                        Arrange_Axis (T, C, Horizontal);
                        C := T.Nodes (C).Next;
                     end loop;
                  end;
               end if;
            end;
         else
            declare
               Label_H : constant Extent := Natural'Min (Inner, M.Control_Height);
               Row_V_Align : constant Alignment :=
                 (if Inner > Context_Help_Target_Size then Align_Start else Align_Center);
               C : Node_Ref := T.Nodes (N).First_Child;
            begin
               T.Nodes (N).Aux_Box.y := Start;
               T.Nodes (N).Aux_Box.h := Label_H;
               while C /= No_Node loop
                  Place_Across (T, C, Vertical, Start, Inner, Row_V_Align);
                  Arrange_Axis (T, C, Vertical);
                  C := T.Nodes (C).Next;
               end loop;
            end;
         end if;
         return;
      end if;

      if T.Nodes (N).Children = 0 then
         return;
      end if;

      if Kind = Split_Box then
         declare
            Main : constant Axis := (if T.Nodes (N).Split_Vertical then Horizontal else Vertical);
            First : constant Node_Ref := T.Nodes (N).First_Child;
            Second : constant Node_Ref := (if First /= No_Node then T.Nodes (First).Next else No_Node);
         begin
            if Along = Main then
               declare
                  Div : constant Extent := T.Nodes (N).Split_Divider;
                  Min1 : constant Extent := T.Nodes (N).Split_Min;
                  Min2 : constant Extent := T.Nodes (N).Split_Min_Second;
                  First_Len, Second_Len, Max1, Lo1 : Natural;
               begin
                  if Inner <= Div then
                     Lo1 := 0;
                     Max1 := 0;
                     First_Len := 0;
                     Second_Len := 0;
                  elsif Inner < Plus (Min1, Plus (Div, Min2)) then
                     Lo1 := 0;
                     Max1 := Inner - Div;
                     First_Len := (Inner - Div) / 2;
                     Second_Len := Inner - Div - First_Len;
                  else
                     Lo1 := Min1;
                     Max1 := Inner - Div - Min2;
                     First_Len := Natural'Max (Lo1, Natural'Min (Max1, T.Nodes (N).Split_Pos));
                     Second_Len := Inner - Div - First_Len;
                  end if;
                  T.Nodes (N).Split_Origin := Start;
                  T.Nodes (N).Split_Min := To_Extent (Lo1);
                  T.Nodes (N).Split_Max := To_Extent (Max1);
                  T.Nodes (N).Split_Pos := First_Len;
                  if Along = Horizontal then
                     T.Nodes (N).Aux_Box.x := Start + First_Len;
                     T.Nodes (N).Aux_Box.w := (if Inner > Div then Div else 0);
                  else
                     T.Nodes (N).Aux_Box.y := Start + First_Len;
                     T.Nodes (N).Aux_Box.h := (if Inner > Div then Div else 0);
                  end if;
                  if First /= No_Node then
                     Place (T, First, Along, Start, First_Len);
                     Arrange_Axis (T, First, Along);
                  end if;
                  if Second /= No_Node then
                     Place (T, Second, Along, Start + First_Len + Div, Second_Len);
                     Arrange_Axis (T, Second, Along);
                  end if;
               end;
            else
               if Along = Horizontal then
                  T.Nodes (N).Aux_Box.x := Start;
                  T.Nodes (N).Aux_Box.w := Inner;
               else
                  T.Nodes (N).Aux_Box.y := Start;
                  T.Nodes (N).Aux_Box.h := Inner;
               end if;
               if First /= No_Node then
                  Place (T, First, Along, Start, Inner);
                  Arrange_Axis (T, First, Along);
               end if;
               if Second /= No_Node then
                  Place (T, Second, Along, Start, Inner);
                  Arrange_Axis (T, Second, Along);
               end if;
            end if;
         end;
         return;
      end if;

      if Kind = Flow_Row_Box then
         declare
            use type CuBit.Locale.Writing_Direction;
            Inner_W : constant Extent :=
              Minus (T.Nodes (N).Box.w, Pad_Sum (T, N, Horizontal));
            Spacing : constant Extent := T.Nodes (N).Spacing;
            Row_Gap : constant Extent := T.Nodes (N).Row_Spacing;
            RTL : constant Boolean := T.Direction = CuBit.Locale.Direction_RTL;
            Align_Right : constant Boolean :=
              (if RTL then not T.Nodes (N).Trailing else T.Nodes (N).Trailing);
            C : Node_Ref := T.Nodes (N).First_Child;
            Cur_Y : Natural := Start;
         begin
            while C /= No_Node loop
               declare
                  Line_First : constant Node_Ref := C;
                  Line_Last : Node_Ref := C;
                  CW : Extent := Flow_Child_Width (T, C, Inner_W);
                  Line_W : Extent := CW;
                  Line_H : Extent := T.Nodes (C).Height.Preferred;
                  Next_C : Node_Ref := T.Nodes (C).Next;
               begin
                  if Along = Horizontal and then CW > Inner_W then
                     T.Short := True;
                  end if;
                  while Next_C /= No_Node loop
                     declare
                        Next_W : constant Extent := Flow_Child_Width (T, Next_C, Inner_W);
                     begin
                        exit when Plus (Line_W, Plus (Spacing, Next_W)) > Inner_W;
                        Line_W := Plus (Line_W, Plus (Spacing, Next_W));
                        Line_H := Natural'Max (Line_H, T.Nodes (Next_C).Height.Preferred);
                        Line_Last := Next_C;
                        Next_C := T.Nodes (Next_C).Next;
                     end;
                  end loop;

                  if Along = Horizontal then
                     declare
                        Slack : constant Natural := Minus (Inner_W, Line_W);
                        Line_X : constant Natural := Start + (if Align_Right then Slack else 0);
                        Cur : Node_Ref := Line_First;
                        Pos : Natural := (if RTL then Line_X + Line_W else Line_X);
                     begin
                        loop
                           CW := Flow_Child_Width (T, Cur, Inner_W);
                           if RTL then
                              Pos := Minus (Pos, CW);
                              Place (T, Cur, Horizontal, Pos, CW);
                              Arrange_Axis (T, Cur, Horizontal);
                              Pos := Minus (Pos, Spacing);
                           else
                              Place (T, Cur, Horizontal, Pos, CW);
                              Arrange_Axis (T, Cur, Horizontal);
                              Pos := Pos + CW + Spacing;
                           end if;
                           exit when Cur = Line_Last;
                           Cur := T.Nodes (Cur).Next;
                        end loop;
                     end;
                  else
                     declare
                        Cur : Node_Ref := Line_First;
                     begin
                        loop
                           Place_Across (T, Cur, Vertical, Cur_Y, Line_H, T.Nodes (N).Align);
                           Arrange_Axis (T, Cur, Vertical);
                           exit when Cur = Line_Last;
                           Cur := T.Nodes (Cur).Next;
                        end loop;
                     end;
                     Cur_Y := Cur_Y + Line_H + Row_Gap;
                  end if;
                  C := T.Nodes (Line_Last).Next;
               end;
            end loop;
         end;
         return;
      end if;

      if Kind = Grid_Box then
         declare
            Hints : BD.Hint_Array (1 .. Track_Count (T, N, Along));
            Spans : BD.Span_Array (Hints'Range);
            Status : BD.Fit;
            Columns : constant Positive := T.Nodes (N).Columns;
            C : Node_Ref := T.Nodes (N).First_Child;
            Index : Natural := 0;
         begin
            Track_Hints (T, N, Along, Hints);
            BD.Distribute (Hints, To_Extent (Start), Inner,
              (if Along = Horizontal then T.Nodes (N).Spacing else T.Nodes (N).Row_Spacing), Spans, Status);
            if Status = BD.Too_Small then
               T.Short := True;
            end if;
            while C /= No_Node loop
               declare
                  Track : constant Positive :=
                    (if Along = Horizontal then Index mod Columns + 1 else Index / Columns + 1);
               begin
                  Place_Across (T, C, Along, Spans (Track).Offset, Spans (Track).Length,
                                (if Along = Horizontal then Align_Start else Align_Center));
               end;
               Arrange_Axis (T, C, Along);
               Index := Index + 1;
               C := T.Nodes (C).Next;
            end loop;
         end;
      elsif (Kind = Row_Box) = (Along = Horizontal) then
         --  Along the box's own axis: share the length out.
         declare
            Hints : BD.Hint_Array (1 .. T.Nodes (N).Children);
            Spans : BD.Span_Array (Hints'Range);
            Status : BD.Fit;
            C : Node_Ref := T.Nodes (N).First_Child;
         begin
            Child_Hints (T, N, Along, Hints);
            BD.Distribute (Hints, To_Extent (Start), Inner, T.Nodes (N).Spacing, Spans, Status);
            if Status = BD.Too_Small then
               T.Short := True;
            end if;
            declare
               use type CuBit.Locale.Writing_Direction;
               RTL : constant Boolean := Along = Horizontal and then T.Direction = CuBit.Locale.Direction_RTL;
            begin
               for I in Spans'Range loop
                  declare
                     Off : Natural := Spans (I).Offset;
                  begin
                     if RTL then
                        declare
                           Rel_End : constant Natural := Minus (Spans (I).Offset, Start) + Spans (I).Length;
                        begin
                           Off := (if Rel_End <= Inner then Start + (Inner - Rel_End) else Start);
                        end;
                     end if;
                     Place (T, C, Along, Off, Spans (I).Length);
                  end;
                  Arrange_Axis (T, C, Along);
                  C := T.Nodes (C).Next;
               end loop;
            end;
         end;
      else
         --  Across it: each child within the whole inner length.
         declare
            C : Node_Ref := T.Nodes (N).First_Child;
         begin
            while C /= No_Node loop
               Place_Across (T, C, Along, Start, Inner, T.Nodes (N).Align);
               Arrange_Axis (T, C, Along);
               C := T.Nodes (C).Next;
            end loop;
         end;
      end if;
   end Arrange_Axis;

   Root : constant Node_Ref := 1;

   procedure Lay_Out_Width (T : in out Tree; X, Width : Natural) is
   begin
      Measure_Axis (T, Root, Horizontal);
      Place (T, Root, Horizontal, X, Width);
      Arrange_Axis (T, Root, Horizontal);
      Measure_Axis (T, Root, Vertical);
   end Lay_Out_Width;

   procedure Measure (T : in out Tree; Minimum, Natural_Size : out Size) is
   begin
      Minimum := (0, 0);
      Natural_Size := (0, 0);
      if T.Used = 0 then
         return;
      end if;
      Measure_Axis (T, Root, Horizontal);
      Minimum.Width := T.Nodes (Root).Width.Minimum;
      Natural_Size.Width := T.Nodes (Root).Width.Preferred;
      Lay_Out_Width (T, 0, Minimum.Width);
      Minimum.Height := T.Nodes (Root).Height.Minimum;
      Lay_Out_Width (T, 0, Natural_Size.Width);
      Natural_Size.Height := Natural'Max (Minimum.Height, T.Nodes (Root).Height.Preferred);
   end Measure;

   procedure Arrange (T : in out Tree; Bounds : Rect) is
   begin
      T.Short := False;
      if T.Used = 0 then
         return;
      end if;
      Lay_Out_Width (T, Bounds.x, Bounds.w);
      if Bounds.w < T.Nodes (Root).Width.Minimum then
         T.Short := True;
      end if;
      if Bounds.h < T.Nodes (Root).Height.Minimum then
         T.Short := True;
      end if;
      Place (T, Root, Vertical, Bounds.y, Bounds.h);
      Arrange_Axis (T, Root, Vertical);
   end Arrange;

   procedure Arrange_Modal
     (T : in out Tree; Parent : Rect; Modal_Box : out Rect;
      Margin : Extent := CuBit.UI_Metrics.Space_L)
   is
      Min_S, Nat_S : Size;
      Max_W : constant Natural := Minus (Parent.w, 2 * Margin);
      Max_H : constant Natural := Minus (Parent.h, 2 * Margin);
      W, H : Natural;
   begin
      Measure (T, Min_S, Nat_S);
      W := Natural'Min (Max_W, Natural'Max (Min_S.Width, Nat_S.Width));
      --  Re-measure height at the clamped modal width so wrapping text fits!
      if T.Used > 0 then
         Lay_Out_Width (T, 0, W);
         H := Natural'Min (Max_H, T.Nodes (Root).Height.Preferred);
      else
         H := 0;
      end if;
      Modal_Box :=
        (x => Parent.x + (if Parent.w > W then (Parent.w - W) / 2 else 0),
         y => Parent.y + (if Parent.h > H then (Parent.h - H) / 2 else 0),
         w => W,
         h => H);
      Arrange (T, Modal_Box);
   end Arrange_Modal;

   function Find_Node (T : Tree; Id : Widget_Id) return Node_Ref is
   begin
      if Id /= No_Id then
         for N in 1 .. T.Used loop
            if T.Nodes (N).Id = Id then
               return N;
            end if;
         end loop;
      end if;
      return No_Node;
   end Find_Node;

   function Bounds (T : Tree; Id : Widget_Id) return Rect is
      N : constant Node_Ref := Find_Node (T, Id);
   begin
      if N /= No_Node and then not T.Nodes (N).Clipped_Out then
         return T.Nodes (N).Box;
      end if;
      return (others => 0);
   end Bounds;

   function Content_Bounds (T : Tree; Id : Widget_Id) return Rect is
      N : constant Node_Ref := Find_Node (T, Id);
   begin
      if N = No_Node or else T.Nodes (N).Clipped_Out then
         return (others => 0);
      end if;
      if T.Nodes (N).Kind = Scroll_Box then
         return T.Nodes (N).View_Box;
      end if;
      declare
         Item : Node renames T.Nodes (N);
         B : constant Rect := Item.Box;
      begin
         return (x => B.x + Natural'Min (Item.Pad_Left, B.w),
                 y => B.y + Natural'Min (Item.Pad_Top, B.h),
                 w => Minus (B.w, Plus (Item.Pad_Left, Item.Pad_Right)),
                 h => Minus (B.h, Plus (Item.Pad_Top, Item.Pad_Bottom)));
      end;
   end Content_Bounds;

   procedure Scroll_Info
     (T : Tree; Id : Widget_Id;
      Viewport, Scrollbar : out Rect;
      Content_Height, Max_Scroll, Clamped_Scroll : out Natural;
      Needs_Scrollbar : out Boolean)
   is
      N : constant Node_Ref := Find_Node (T, Id);
   begin
      Viewport := (others => 0);
      Scrollbar := (others => 0);
      Content_Height := 0;
      Max_Scroll := 0;
      Clamped_Scroll := 0;
      Needs_Scrollbar := False;
      if N /= No_Node and then T.Nodes (N).Kind = Scroll_Box then
         Viewport := T.Nodes (N).View_Box;
         Scrollbar := T.Nodes (N).Aux_Box;
         Content_Height := T.Nodes (N).Content_H;
         Max_Scroll := (if Content_Height > Viewport.h then Content_Height - Viewport.h else 0);
         Clamped_Scroll := T.Nodes (N).Clamped_Scroll;
         Needs_Scrollbar := T.Nodes (N).Needs_Bar;
      end if;
   end Scroll_Info;

   procedure Split_Info
     (T : Tree; Id : Widget_Id;
      Divider : out Rect;
      Origin, Position, Min_Pos, Max_Pos : out Natural;
      Vertical : out Boolean)
   is
      N : constant Node_Ref := Find_Node (T, Id);
   begin
      Divider := (others => 0);
      Origin := 0;
      Position := 0;
      Min_Pos := 0;
      Max_Pos := 0;
      Vertical := True;
      if N /= No_Node and then T.Nodes (N).Kind = Split_Box then
         Divider := T.Nodes (N).Aux_Box;
         Origin := T.Nodes (N).Split_Origin;
         Position := T.Nodes (N).Split_Pos;
         Min_Pos := T.Nodes (N).Split_Min;
         Max_Pos := T.Nodes (N).Split_Max;
         Vertical := T.Nodes (N).Split_Vertical;
      end if;
   end Split_Info;

   function Point_Visible_In_Ancestors (T : Tree; N : Node_Ref; X, Y : Natural) return Boolean is
      P : Node_Ref := T.Nodes (N).Parent;
   begin
      while P /= No_Node loop
         if T.Nodes (P).Kind = Scroll_Box then
            if not Point_In_Rect (X, Y, T.Nodes (P).View_Box) then
               return False;
            end if;
         end if;
         P := T.Nodes (P).Parent;
      end loop;
      return True;
   end Point_Visible_In_Ancestors;

   function Hit (T : Tree; X, Y : Natural) return Widget_Id is
   begin
      --  Walk in reverse so nested interactive children (e.g. a button inside
      --  a card) win over their enclosing container.
      for N in reverse 1 .. T.Used loop
         declare
            Item : Node renames T.Nodes (N);
         begin
            if Item.Id /= No_Id and then not Item.Clipped_Out
              and then (Item.Kind in Button | Block | Checkbox | Radio | Spinner | Slider
                                   | Text_Field | Segmented | Icon_Button | Context_Help
                                   | Toggle_Button | Tab_Strip | Text_Input | Multiline_Input | Table_View
                        or else (Item.Kind = Column_Box and then Item.Chrome = Card_Chrome))
              and then Point_In_Rect (X, Y, Item.Box)
              and then Point_Visible_In_Ancestors (T, N, X, Y)
            then
               return Item.Id;
            end if;
         end;
      end loop;
      return No_Id;
   end Hit;

   procedure Visit_Named (T : Tree) is
   begin
      for N in 1 .. T.Used loop
         if T.Nodes (N).Id /= No_Id and then not T.Nodes (N).Clipped_Out then
            Visit (T.Nodes (N).Id, T.Nodes (N).Box);
         end if;
      end loop;
   end Visit_Named;

   function Scroll_Target (T : Tree; X, Y : Natural) return Widget_Id is
   begin
      --  Reverse order: innermost nested Scroll_Box or scrolling Block wins.
      for N in reverse 1 .. T.Used loop
         declare
            Item : Node renames T.Nodes (N);
         begin
            if Item.Id /= No_Id and then not Item.Clipped_Out
              and then (Item.Kind in Scroll_Box | Multiline_Input | Table_View
                        or else (Item.Kind = Block and then Item.Scrolls))
              and then Point_In_Rect (X, Y, Item.Box)
              and then Point_Visible_In_Ancestors (T, N, X, Y)
            then
               return Item.Id;
            end if;
         end;
      end loop;
      return No_Id;
   end Scroll_Target;

   procedure Draw (T : Tree) is
   begin
      for N in 1 .. T.Used loop
         declare
            Item : Node renames T.Nodes (N);
         begin
            if not Item.Clipped_Out then
               case Item.Kind is
                  when Label =>
                     Draw_Text (Item.Box.x, Item.Box.y, Text_Of (T, N), Item.Style, Item.Id);
                  when Wrapping_Label =>
                     declare
                        Text : constant String := Text_Of (T, N);
                        Row : Natural := 0;
                        procedure Line (First, Last : Natural) is
                        begin
                           Draw_Text (Item.Box.x, Item.Box.y + Row * M.Line_Height, Text (First .. Last),
                                      Item.Style, Item.Id);
                           Row := Row + 1;
                        end Line;
                        procedure Lines is new Wrap (Line);
                     begin
                        Lines (Text, Item.Style, Item.Box.w);
                     end;
                  when Button =>
                     Draw_Button (Item.Box, Text_Of (T, N), Item.Id);
                  when others =>
                     null;
               end case;
            end if;
         end;
      end loop;
   end Draw;
end CuBit.UI.Boxes;
