with CuBit.UI.Keycaps;
with CuBit.UI.Widgets;
with CuBit.UI_Metrics;

package body CuBit.UI.Boxes.Render is
   package M renames CuBit.UI_Metrics;
   package W renames CuBit.UI.Widgets;
   package Ctl renames CuBit.UI.Controls;

   function Text_Of (T : Tree; N : Node_Ref) return String is
     (if T.Nodes (N).Text_Last >= T.Nodes (N).Text_First
      then T.Text (T.Nodes (N).Text_First .. T.Nodes (N).Text_Last)
      else "");

   function Text2_Of (T : Tree; N : Node_Ref) return String is
     (if T.Nodes (N).Text2_Last >= T.Nodes (N).Text2_First
      then T.Text (T.Nodes (N).Text2_First .. T.Nodes (N).Text2_Last)
      else "");

   procedure Add_Button
     (T : in out Tree; Label : String; Id : Widget_Id;
      Fill : Boolean := False;
      Tone : Button_Tone := Button_Normal;
      Enabled : Boolean := True;
      Selected : Boolean := False;
      Shortcut : CuBit.Keys.Chord := CuBit.Keys.No_Chord)
   is
      HW : constant Natural := CuBit.UI.Keycaps.Width (Shortcut);
   begin
      CuBit.UI.Boxes.Add_Button
        (T, Label, Id, Fill => Fill, Tone => Tone, Enabled => Enabled,
         Selected => Selected, Shortcut => Shortcut,
         Hint_Width => Natural'Min (HW, BD.MAXIMUM_EXTENT));
   end Add_Button;

   procedure Draw_Styled_Line
     (C : Canvas; X, Y, Max_W : Natural; Text : String;
      Style : Text_Style; Colors : Theme)
   is
      Shown : constant String :=
        (if Style = Code_Text then Text else Fit_UI_Text (Text, Max_W));
   begin
      if Text'Length = 0 or else Max_W = 0 then
         return;
      end if;
      case Style is
         when Body_Text =>
            Draw_UI_Text_Transparent (C, X, Y, Shown, Colors.text);
         when Muted_Text =>
            Draw_UI_Text_Transparent (C, X, Y, Shown, Colors.muted);
         when Heading_Text =>
            Draw_Emphasis_Text_Transparent (C, X, Y, Shown, Colors.text);
         when Code_Text =>
            Draw_Code_Text_Transparent (C, X, Y, Text, Colors.text);
      end case;
   end Draw_Styled_Line;

   procedure Draw_Split_Divider
     (C : Canvas; UI : CuBit.UI.State.UI_State;
      Map : in out Ctl.Control_Map;
      Item : Node; Colors : Theme; Damage : Rect;
      Retained_Input : Boolean)
   is
      Div : constant Rect := Item.Aux_Box;
      Dark : constant Boolean := Is_Dark_Theme (Colors);
      Hot, Active : Boolean := False;
      Light_Edge : Color := Colors.edge;
      Dark_Edge : Color := Colors.shadow;
      Grip : Color;
   begin
      if Is_Empty (Div) then
         return;
      end if;
      if Item.Id /= No_Id and then Item.Split_Max > Item.Split_Min then
         if Retained_Input and then Item.Split_Vertical then
            Ctl.Add_Horizontal_Drag
              (Map, Ctl.Control_ID (Item.Id), Div, Damage,
               Item.Split_Pos, Item.Split_Min, Item.Split_Max, Item.Split_Origin);
            Active := Ctl.Is_Active (Map, Ctl.Control_ID (Item.Id));
         else
            Ctl.Add
              (Map, Ctl.Control_ID (Item.Id), Div, Damage,
               (if Item.Split_Vertical then Pointer_Resize_Horizontal
                else Pointer_Resize_Vertical),
               continuousAction => True);
         end if;
         Hot := UI.pointer.enabled and then Point_In_Rect (UI.pointer.x, UI.pointer.y, Div);
      end if;

      if Active then
         Light_Edge := Colors.accent;
         Dark_Edge := Colors.accent;
      elsif Hot then
         Light_Edge := Blend (Colors.accent, Colors.highlight, 130);
         Dark_Edge := Blend (Colors.accent, Colors.shadow, 110);
      end if;
      Grip := (if Active then Colors.accent
               elsif Hot then Blend (Colors.accent, Colors.muted, 160)
               elsif Dark then Blend (Colors.highlight, Colors.face, 70)
               else Colors.shadow);

      Fill_Rect (C, Div, Colors.face);
      if Item.Split_Vertical and then Div.w >= 4 and then Div.h >= 24 then
         declare
            CX : constant Natural := Div.x + Div.w / 2;
            CY : constant Natural := Div.y + Div.h / 2;
         begin
            Fill_Rect (C, (Div.x + 1, Div.y + 4, 1, Div.h - 8), Light_Edge);
            Fill_Rect (C, (Div.x + Div.w - 2, Div.y + 4, 1, Div.h - 8), Dark_Edge);
            for Offset in -1 .. 1 loop
               Fill_Rect (C, (CX - 1, Natural (Integer (CY) + Offset * 6), 2, 2), Grip);
            end loop;
         end;
      elsif not Item.Split_Vertical and then Div.h >= 4 and then Div.w >= 24 then
         declare
            CX : constant Natural := Div.x + Div.w / 2;
            CY : constant Natural := Div.y + Div.h / 2;
         begin
            Fill_Rect (C, (Div.x + 4, Div.y + 1, Div.w - 8, 1), Light_Edge);
            Fill_Rect (C, (Div.x + 4, Div.y + Div.h - 2, Div.w - 8, 1), Dark_Edge);
            for Offset in -1 .. 1 loop
               Fill_Rect (C, (Natural (Integer (CX) + Offset * 6), CY - 1, 2, 2), Grip);
            end loop;
         end;
      end if;
   end Draw_Split_Divider;

   procedure Draw_Card_Chrome
     (C : Canvas; UI : CuBit.UI.State.UI_State;
      Map : in out Ctl.Control_Map;
      Item : Node; Colors : Theme; Damage : Rect)
   is
      R : constant Rect := Item.Box;
      Dark : constant Boolean := Is_Dark_Theme (Colors);
      Hot : constant Boolean :=
        Item.Id /= No_Id and then UI.pointer.enabled
        and then Point_In_Rect (UI.pointer.x, UI.pointer.y, R);
      Top_Col, Bot_Col, Edge_Col, Hi_Col : Color;
   begin
      if Is_Empty (R) then
         return;
      end if;
      if Item.Id /= No_Id then
         Ctl.Add_Button (Map, Ctl.Control_ID (Item.Id), R, Damage);
      end if;
      if Item.Selected then
         Top_Col := Blend (Colors.accent, Colors.panel, (if Dark then 48 else 28));
         Bot_Col := Blend (Colors.accent, Colors.panel, (if Dark then 34 else 18));
         Edge_Col := Blend (Colors.accent, Colors.edge, 140);
         Hi_Col := Blend (Colors.highlight, Top_Col, (if Dark then 55 else 150));
      elsif Hot then
         Top_Col := Blend (Colors.highlight, Colors.panel, (if Dark then 24 else 120));
         Bot_Col := Colors.panel;
         Edge_Col := Blend (Colors.accent, Colors.edge, 100);
         Hi_Col := Blend (Colors.highlight, Top_Col, (if Dark then 50 else 170));
      else
         Top_Col := Colors.panel;
         Bot_Col := Blend (Colors.face, Colors.panel, (if Dark then 60 else 90));
         Edge_Col := (if Dark then Colors.edge else Colors.shadow);
         Hi_Col := Blend (Colors.highlight, Top_Col, (if Dark then 30 else 150));
      end if;
      Fill_Vertical_Gradient (C, R, Top_Col, Bot_Col);
      Stroke_Rect (C, R, Edge_Col, Edge_Col);
      if R.w > 2 and then R.h > 2 then
         Fill_Rect (C, (R.x + 1, R.y + 1, R.w - 2, 1), Hi_Col);
      end if;
      if Item.Selected and then R.w > 4 and then R.h > 4 then
         Fill_Rect (C, (R.x + 1, R.y + 2, 3, R.h - 4), Colors.accent);
      end if;
   end Draw_Card_Chrome;

   procedure Draw_Node
     (C : Canvas;
      UI : in out CuBit.UI.State.UI_State;
      Map : in out Ctl.Control_Map;
      T : in out Tree;
      N : Node_Ref;
      Colors : Theme;
      Damage : Rect;
      Retained_Input : Boolean)
   is
      Item : Node renames T.Nodes (N);
      Child_Canvas : Canvas := C;
      Ignored : Rect;
      Res : Widget_Result;
   begin
      Item.Activated := False;
      if Item.Clipped_Out or else Is_Empty (Item.Box) then
         return;
      end if;

      --  1. Container chrome
      case Item.Chrome is
         when No_Chrome | Status_Chrome =>
            null;
         when Toolbar_Chrome =>
            W.Toolbar (C, Item.Box, Colors);
         when Panel_Chrome =>
            W.Panel (C, Item.Box, Colors, Ignored, 0);
         when Sunken_Chrome =>
            Draw_Sunken_Box (C, Item.Box, Colors.field, Colors);
         when Section_Chrome =>
            W.Group_Box (C, Item.Box, Colors, Text_Of (T, N), Ignored, 0);
         when Modal_Chrome =>
            Draw_Modal_Frame
              (C, Item.Box, Colors, Item.Box.w, Item.Box.h,
               Text_Of (T, N), Ignored, Danger => Item.Danger);
         when Card_Chrome =>
            Draw_Card_Chrome (C, UI, Map, Item, Colors, Damage);
      end case;

      --  2. Scroll_Box viewport clipping & auto-hiding scrollbar
      if Item.Kind = Scroll_Box then
         if Item.Needs_Bar and then Item.Id /= No_Id and then not Is_Empty (Item.Aux_Box) then
            declare
               Scroll_Val : Natural := Item.Clamped_Scroll;
               Page_H : constant Positive := Positive'Max (1, Item.View_Box.h);
               Max_V : constant Natural :=
                 (if Item.Content_H > 0 then Item.Content_H - 1 else 0);
            begin
               W.Vertical_Scrollbar
                 (C, UI, Map, Ctl.Control_ID (Item.Id), Item.Aux_Box, Item.Box,
                  Colors, 0, Max_V, Scroll_Val, Res,
                  pageSize => Page_H,
                  retainedInput => Retained_Input,
                  wheelArea => Item.Box,
                  wheelStep => 3 * M.Default_Row_Height);
            end;
         end if;
         if Is_Empty (Item.View_Box) then
            return;
         end if;
         Child_Canvas := With_Clip (C, Item.View_Box);
      end if;

      --  3. Leaves & container children
      case Item.Kind is
         when Container_Kind =>
            declare
               Ch : Node_Ref := Item.First_Child;
            begin
               while Ch /= No_Node loop
                  Draw_Node (Child_Canvas, UI, Map, T, Ch, Colors, Damage, Retained_Input);
                  Ch := T.Nodes (Ch).Next;
               end loop;
            end;
            if Item.Kind = Split_Box then
               Draw_Split_Divider (C, UI, Map, Item, Colors, Damage, Retained_Input);
            end if;

         when Label =>
            declare
               Text_Y : constant Natural :=
                 Item.Box.y + (if Item.Box.h > UI_Text_Height then (Item.Box.h - UI_Text_Height) / 2 else 0);
            begin
               Draw_Styled_Line
                 (With_Clip (C, Item.Box), Item.Box.x, Text_Y, Item.Box.w,
                  Text_Of (T, N), Item.Style, Colors);
            end;

         when Wrapping_Label =>
            declare
               Text : constant String := Text_Of (T, N);
               Clipped : constant Canvas := With_Clip (C, Item.Box);
               Row : Natural := 0;
               procedure Line (First, Last : Natural) is
               begin
                  Draw_Styled_Line
                    (Clipped, Item.Box.x, Item.Box.y + Row * M.Line_Height,
                     Item.Box.w, Text (First .. Last), Item.Style, Colors);
                  Row := Row + 1;
               end Line;
               procedure Lines is new Wrap (Line);
            begin
               Lines (Text, Item.Style, Item.Box.w);
            end;

         when Button =>
            declare
               Lbl : constant String := Text_Of (T, N);
            begin
               if not Item.Enabled then
                  W.Disabled_Button (C, Item.Box, Colors, Lbl);
               elsif Item.Id /= No_Id then
                  declare
                     Shade : constant CuBit.UI.Keycaps.Tone :=
                       (case Item.Btn_Tone is
                          when Button_Accent => CuBit.UI.Keycaps.Accent,
                          when Button_Danger => CuBit.UI.Keycaps.Danger,
                          when Button_Normal | Button_Quiet => CuBit.UI.Keycaps.Neutral);
                     Quiet : constant Boolean := Item.Btn_Tone = Button_Quiet;
                  begin
                     W.Button
                       (C, UI, Map, Ctl.Control_ID (Item.Id), Item.Box, Damage,
                        Colors, Lbl, Res,
                        retainedInput => Retained_Input,
                        quiet => Quiet,
                        hint => Item.Shortcut,
                        shade => Shade);
                     Item.Activated := Res.activated;
                  end;
               else
                  W.Disabled_Button (C, Item.Box, Colors, Lbl);
               end if;
            end;

         when Badge =>
            declare
               Style : constant W.Badge_Style :=
                 (case Item.Badge_Style is
                    when Badge_Neutral => W.Badge_Neutral,
                    when Badge_Good => W.Badge_Good,
                    when Badge_Danger => W.Badge_Danger);
            begin
               W.Badge (C, Item.Box, Colors, Text_Of (T, N), Style);
            end;

         when Key_Value =>
            declare
               K : constant String := Text_Of (T, N);
               V : constant String := Text2_Of (T, N);
               Muted : constant Boolean := Item.Style = Muted_Text;
            begin
               if Item.Key_Width = 0 then
                  W.Key_Value (C, Item.Box, Colors, K, V, mutedValue => Muted);
               else
                  declare
                     R : constant Rect := Item.Box;
                     KW : constant Natural := Natural'Min (Item.Key_Width, R.w);
                     Gap : constant Natural := M.Space_S;
                     VX : constant Natural := R.x + KW + (if R.w > KW + Gap then Gap else 0);
                     VW : constant Natural := (if R.x + R.w > VX then R.x + R.w - VX else 0);
                     TY : constant Natural :=
                       R.y + (if R.h > UI_Text_Height then (R.h - UI_Text_Height) / 2 else 0);
                  begin
                     Draw_UI_Text_Transparent
                       (With_Clip (C, (R.x, R.y, KW, R.h)), R.x, TY,
                        Fit_UI_Text (K, KW), Colors.muted);
                     if VW > 0 then
                        Draw_UI_Text_Transparent
                          (With_Clip (C, (VX, R.y, VW, R.h)), VX, TY,
                           Fit_UI_Text (V, VW), (if Muted then Colors.muted else Colors.text));
                     end if;
                  end;
               end if;
            end;

         when Checkbox =>
            declare
               Lbl : constant String := Text_Of (T, N);
            begin
               if not Item.Enabled or else Item.Id = No_Id then
                  Draw_Checkbox (C, Item.Box, Colors, Item.Checked, False, False,
                                 enabled => False, label => Lbl);
               elsif Retained_Input then
                  Ctl.Add_Button (Map, Ctl.Control_ID (Item.Id), Item.Box, Damage);
                  declare
                     Hot : constant Boolean :=
                       UI.pointer.enabled and then Point_In_Rect (UI.pointer.x, UI.pointer.y, Item.Box);
                     Act : constant Boolean := Ctl.Is_Active (Map, Ctl.Control_ID (Item.Id));
                  begin
                     Draw_Checkbox (C, Item.Box, Colors, Item.Checked, Hot, Act,
                                    enabled => True, label => Lbl);
                  end;
               else
                  declare
                     Checked_Copy : Boolean := Item.Checked;
                  begin
                     W.Checkbox
                       (C, UI, Map, Ctl.Control_ID (Item.Id), Item.Box, Damage,
                        Colors, Checked_Copy, Res,
                        enabled => True, label => Lbl);
                     Item.Activated := Res.activated;
                  end;
               end if;
            end;

         when Radio =>
            declare
               Lbl : constant String := Text_Of (T, N);
            begin
               if not Item.Enabled or else Item.Id = No_Id then
                  Draw_Radio_Button (C, Item.Box, Colors, Item.Selected, False, False,
                                     Lbl, enabled => False);
               elsif Retained_Input then
                  Ctl.Add_Button (Map, Ctl.Control_ID (Item.Id), Item.Box, Damage);
                  declare
                     Hot : constant Boolean :=
                       UI.pointer.enabled and then Point_In_Rect (UI.pointer.x, UI.pointer.y, Item.Box);
                     Act : constant Boolean := Ctl.Is_Active (Map, Ctl.Control_ID (Item.Id));
                  begin
                     Draw_Radio_Button (C, Item.Box, Colors, Item.Selected, Hot, Act,
                                        Lbl, enabled => True);
                  end;
               else
                  declare
                     Dummy : Natural := (if Item.Selected then 1 else 0);
                  begin
                     W.Radio_Button
                       (C, UI, Map, Ctl.Control_ID (Item.Id), Item.Box, Damage,
                        Colors, Lbl, 1, Dummy, Res, enabled => True);
                     Item.Activated := Res.activated;
                  end;
               end if;
            end;

         when Separator =>
            declare
               R : constant Rect := Item.Box;
               Dark : constant Boolean := Is_Dark_Theme (Colors);
               Top_Rule : constant Color := (if Dark then Colors.edge else Colors.shadow);
               Bot_Rule : constant Color :=
                 Blend (Colors.highlight, Colors.panel, (if Dark then 28 else 160));
            begin
               if R.w >= R.h then
                  declare
                     Y : constant Natural := R.y + R.h / 2;
                  begin
                     Fill_Rect (C, (R.x, Y, R.w, 1), Top_Rule);
                     if Y + 1 < R.y + R.h then
                        Fill_Rect (C, (R.x, Y + 1, R.w, 1), Bot_Rule);
                     end if;
                  end;
               else
                  declare
                     X : constant Natural := R.x + R.w / 2;
                  begin
                     Fill_Rect (C, (X, R.y, 1, R.h), Top_Rule);
                     if X + 1 < R.x + R.w then
                        Fill_Rect (C, (X + 1, R.y, 1, R.h), Bot_Rule);
                     end if;
                  end;
               end if;
            end;

         when Block | Glue | Gap | Status_Bar =>
            null;
      end case;
   end Draw_Node;

   procedure Draw
     (C : Canvas;
      UI : in out CuBit.UI.State.UI_State;
      Map : in out Ctl.Control_Map;
      T : in out Tree;
      Colors : Theme;
      Damage : Rect;
      Retained_Input : Boolean := True)
   is
   begin
      if T.Used = 0 then
         return;
      end if;
      Draw_Node (C, UI, Map, T, 1, Colors, Damage, Retained_Input);
   end Draw;

   function Clipped_Canvas (C : Canvas; T : Tree; Id : Widget_Id) return Canvas is
      Res : Canvas := C;
      Found : Node_Ref := No_Node;
   begin
      if Id /= No_Id then
         for N in 1 .. T.Used loop
            if T.Nodes (N).Id = Id then
               Found := N;
               exit;
            end if;
         end loop;
      end if;
      if Found = No_Node or else T.Nodes (Found).Clipped_Out then
         return With_Clip (C, (0, 0, 0, 0));
      end if;
      Res := With_Clip (Res, T.Nodes (Found).Box);
      declare
         P : Node_Ref := T.Nodes (Found).Parent;
      begin
         while P /= No_Node loop
            if T.Nodes (P).Kind = Scroll_Box then
               Res := With_Clip (Res, T.Nodes (P).View_Box);
            end if;
            P := T.Nodes (P).Parent;
         end loop;
      end;
      return Res;
   end Clipped_Canvas;

   function Pull_Value
     (Map : in out Ctl.Control_Map;
      Id : Widget_Id; Value : in out Natural) return Boolean
   is
      Val : Natural;
      Avail : Boolean;
      Old : constant Natural := Value;
   begin
      Ctl.Take_Value (Map, Ctl.Control_ID (Id), Val, Avail);
      if Avail then
         Value := Val;
      end if;
      return Value /= Old;
   end Pull_Value;

   procedure Clamp_Scroll
     (T : Tree; Id : Widget_Id; Scroll_Y : in out Natural)
   is
      View, Bar : Rect;
      Content_H, Max_S, Clamped : Natural;
      Needs_B : Boolean;
   begin
      Scroll_Info (T, Id, View, Bar, Content_H, Max_S, Clamped, Needs_B);
      if Scroll_Y > Max_S then
         Scroll_Y := Max_S;
      end if;
   end Clamp_Scroll;

   function Sync_Scroll
     (T : Tree; Map : in out Ctl.Control_Map;
      Id : Widget_Id; Scroll_Y : in out Natural) return Boolean
   is
      View, Bar : Rect;
      Content_H, Max_S, Clamped : Natural;
      Needs_B : Boolean;
      Val : Natural;
      Avail : Boolean;
      Old : constant Natural := Scroll_Y;
   begin
      Scroll_Info (T, Id, View, Bar, Content_H, Max_S, Clamped, Needs_B);
      Ctl.Take_Value (Map, Ctl.Control_ID (Id), Val, Avail);
      if Avail then
         Scroll_Y := Natural'Min (Val, Max_S);
      elsif Scroll_Y > Max_S then
         Scroll_Y := Max_S;
      end if;
      return Scroll_Y /= Old;
   end Sync_Scroll;

   function Sync_Split
     (T : Tree; Map : in out Ctl.Control_Map;
      Id : Widget_Id; Position : in out Natural) return Boolean
   is
      Div : Rect;
      Origin, Pos, Min_P, Max_P : Natural;
      Vert : Boolean;
      Val : Natural;
      Avail : Boolean;
      Old : constant Natural := Position;
   begin
      Split_Info (T, Id, Div, Origin, Pos, Min_P, Max_P, Vert);
      Ctl.Take_Value (Map, Ctl.Control_ID (Id), Val, Avail);
      if Avail then
         if Max_P >= Min_P then
            Position := Natural'Max (Min_P, Natural'Min (Max_P, Val));
         else
            Position := Val;
         end if;
      end if;
      return Position /= Old;
   end Sync_Split;

   function Was_Clicked
     (Map : in out Ctl.Control_Map; Id : Widget_Id) return Boolean is
     (Ctl.Take_Activated (Map, Ctl.Control_ID (Id)));

   function Activated (T : Tree; Id : Widget_Id) return Boolean is
   begin
      if Id /= No_Id then
         for N in 1 .. T.Used loop
            if T.Nodes (N).Id = Id then
               return T.Nodes (N).Activated;
            end if;
         end loop;
      end if;
      return False;
   end Activated;
end CuBit.UI.Boxes.Render;
