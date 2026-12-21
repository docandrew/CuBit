with Ada.Text_IO; use Ada.Text_IO;
with CuBit.UI; use CuBit.UI;
with CuBit.UI.Combo_Boxes;
with CuBit.UI.Controls;
with CuBit.UI.Menus;
with CuBit.UI.State;
with CuBit.UI.Tables;
with CuBit.UI.Tooltips;
with CuBit.UI.Icon_Catalogs;
with CuBit.UI.Stock_Icons;
with CuBit.UI.Trees;
with CuBit.UI.Widgets;

procedure Popup_And_Overflow_Tests is
   package Stock renames CuBit.UI.Stock_Icons;
   Tree_Art : aliased CuBit.UI.Icon_Catalogs.Context (1);
   use type Color;
   use type CuBit.UI.Controls.Control_ID;

   Sentinel : constant Color := 16#A153CF#;
   W : constant Positive := 360;
   H : constant Positive := 220;
   type Surface is array (0 .. H - 1, 0 .. W - 1) of Color;
   Pixels : aliased Surface := [others => [others => Sentinel]];
   C : constant Canvas :=
     (addr => Pixels'Address, width => W, height => H, pitch => W * 4, others => <>);

   Short_Lbl : aliased constant String := "A";
   Long_Lbl  : aliased constant String := "Very Long Choice Caption That Auto-Widens Popup";
   File_Cap  : aliased constant String := "File";
   Item1     : aliased constant String := "Open Workspace Document";
   Item2     : aliased constant String := "Close";
   Seg0      : aliased constant String := "Map";
   Seg1      : aliased constant String := "List";
   Seg2      : aliased constant String := "Config";

   procedure Assert_Clean_Outside (Allowed : Rect; Context : String) is
   begin
      for Y in 0 .. H - 1 loop
         for X in 0 .. W - 1 loop
            if not Point_In_Rect (X, Y, Allowed) and then Pixels (Y, X) /= Sentinel then
               Put_Line ("FAIL outside bounds in " & Context & " at" & X'Image & "," & Y'Image);
               pragma Assert (False);
            end if;
         end loop;
      end loop;
   end Assert_Clean_Outside;

   procedure Assert_Clean_Outside_Two (A, B : Rect; Context : String) is
   begin
      for Y in 0 .. H - 1 loop
         for X in 0 .. W - 1 loop
            if not Point_In_Rect (X, Y, A) and then not Point_In_Rect (X, Y, B)
              and then Pixels (Y, X) /= Sentinel
            then
               Put_Line ("FAIL outside two rects in " & Context & " at" & X'Image & "," & Y'Image);
               pragma Assert (False);
            end if;
         end loop;
      end loop;
   end Assert_Clean_Outside_Two;

   Map : CuBit.UI.Controls.Control_Map;
   UI : CuBit.UI.State.UI_State;
   Tips : aliased CuBit.UI.Tooltips.Tip_Table;
   Tip_State : CuBit.UI.Tooltips.Tooltip;
   Tip_Dmg : Rect;
begin
   --  1. UI-065.4: Combo_Boxes auto-widened & right-edge-flipped stay inside Field U Popup_Bounds.
   declare
      package CB renames CuBit.UI.Combo_Boxes;
      Model : constant CB.Model :=
        (Choices => [1 => (Caption => Short_Lbl'Unchecked_Access, Enabled => True),
                     2 => (Caption => Long_Lbl'Unchecked_Access, Enabled => True),
                     others => <>],
         Count => 2);
      St : CB.Combo_State;
      Changed, Handled : Boolean;
      Narrow_Right : constant Rect := (x => W - 78, y => 24, w => 70, h => 28);
      Popup : Rect;
   begin
      CB.Set_Selection (St, Model, 1);
      CB.Handle_Key (St, Model, CB.Toggle, Changed, Handled);
      pragma Assert (Handled and then CB.Is_Open (St));
      Popup := CB.Popup_Bounds (St, Model, Narrow_Right, H, Canvas_Width => W);
      pragma Assert (Popup.w > Narrow_Right.w);
      pragma Assert (Popup.x < Narrow_Right.x);
      pragma Assert (Popup.x + Popup.w <= W);
      Pixels := [others => [others => Sentinel]];
      CuBit.UI.Controls.Clear (Map);
      CB.Draw (C, Map, St, Model, 10, Narrow_Right, CuBit_Alloy);
      Assert_Clean_Outside_Two (Narrow_Right, Popup, "Combo_Boxes right-flipped");
   end;

   --  2. UI-065.4: Menus.Draw stays inside Bar U Popup_Bounds.
   declare
      package M renames CuBit.UI.Menus;
      Model : M.Model;
      St : M.Menu_State;
      Bar : constant Rect := (x => 0, y => 0, w => W, h => 29);
      Whole : constant Rect := (x => 0, y => 0, w => W, h => H);
      Popup : Rect;
      Cmd : Natural;
      Handled : Boolean;
      Menu_W : constant Positive := 180;
      Row_H : constant Positive := 24;
   begin
      Model.Menu_Count := 1;
      Model.Menus (1) := (Caption => File_Cap'Unchecked_Access, Mnemonic => 'F');
      Model.Item_Count := 2;
      Model.Items (1) := (Parent => 1, Caption => Item1'Unchecked_Access, Command => 1, others => <>);
      Model.Items (2) := (Parent => 1, Caption => Item2'Unchecked_Access, Command => 2, others => <>);
      M.Handle_Key (St, Model, M.Activate, Cmd, Handled);
      pragma Assert (Handled and then M.Is_Open (St));
      Popup := M.Popup_Bounds (St, Model, Bar, Whole, Menu_W, Row_H);
      Pixels := [others => [others => Sentinel]];
      CuBit.UI.Controls.Clear (Map);
      M.Draw (C, Map, St, Model, 100, Bar, CuBit_Alloy, Menu_W, Row_H);
      Assert_Clean_Outside_Two (Bar, Popup, "Menus.Draw");
   end;

   --  3. UI-065.4: Tooltips.Draw stays inside Area_Of.
   declare
      Whole : constant Rect := (x => 0, y => 0, w => W, h => H);
      Box : constant Rect := (x => 20, y => 40, w => 80, h => 24);
   begin
      CuBit.UI.Tooltips.Clear (Tips);
      CuBit.UI.Controls.Clear (Map);
      CuBit.UI.Tooltips.Set_Region (Tips, Box, "Bounded tooltip check");
      CuBit.UI.Tooltips.Pointer_At (Tip_State, Tips, Map, Box.x + 10, Box.y + 10, 100, Tip_Dmg);
      CuBit.UI.Tooltips.Tick (Tip_State, Tips, 2_000, Tip_Dmg);
      pragma Assert (CuBit.UI.Tooltips.Visible (Tip_State));
      Pixels := [others => [others => Sentinel]];
      CuBit.UI.Tooltips.Draw (C, Tip_State, Tips, Whole, CuBit_Alloy);
      Assert_Clean_Outside (CuBit.UI.Tooltips.Area_Of (Tip_State), "Tooltips.Draw");
   end;

   --  4. UI-065.5: Overflow tooltips on Label, Tree_Item, and Tables.Draw_Columns_Row.
   declare
      Long_Label : constant String := "Very Long Label That Definitely Overflows Narrow Rect";
      Short_Label : constant String := "Ok";
      R_Long : constant Rect := (x => 10, y => 10, w => 60, h => 22);
      R_Short : constant Rect := (x => 10, y => 40, w => 60, h => 22);
   begin
      CuBit.UI.Tooltips.Clear (Tips);
      CuBit.UI.Controls.Clear (Map);
      CuBit.UI.Widgets.Label (C, R_Long, CuBit_Alloy, Long_Label, tips => Tips'Unchecked_Access);
      CuBit.UI.Widgets.Label (C, R_Short, CuBit_Alloy, Short_Label, tips => Tips'Unchecked_Access);

      CuBit.UI.Tooltips.Dismiss (Tip_State, Tip_Dmg);
      CuBit.UI.Tooltips.Pointer_At (Tip_State, Tips, Map, 0, 0, 2_500, Tip_Dmg);
      CuBit.UI.Tooltips.Pointer_At (Tip_State, Tips, Map, R_Long.x + 5, R_Long.y + 5, 3_000, Tip_Dmg);
      CuBit.UI.Tooltips.Tick (Tip_State, Tips, 5_000, Tip_Dmg);
      pragma Assert (CuBit.UI.Tooltips.Visible (Tip_State));
      pragma Assert (CuBit.UI.Tooltips.Text (Tip_State, Tips) = Long_Label);

      CuBit.UI.Tooltips.Pointer_At (Tip_State, Tips, Map, R_Short.x + 5, R_Short.y + 5, 5_100, Tip_Dmg);
      CuBit.UI.Tooltips.Tick (Tip_State, Tips, 7_100, Tip_Dmg);
      pragma Assert (not CuBit.UI.Tooltips.Visible (Tip_State));
   end;

   declare
      Long_Node : constant String := "Long Tree Branch Label That Truncates Cleanly";
      Short_Node : constant String := "Root";
      R_Long : constant Rect := (x => 10, y => 70, w => 90, h => 22);
      R_Short : constant Rect := (x => 10, y => 96, w => 90, h => 22);
      Sel : Natural := 0;
      WR : Widget_Result;
   begin
      CuBit.UI.State.Begin_Frame (UI);
      CuBit.UI.Tooltips.Clear (Tips);
      CuBit.UI.Controls.Clear (Map);
      Pixels := [others => [others => Sentinel]];
      CuBit.UI.Trees.Tree_Item
        (C, UI, Map, 200, R_Long, R_Long, CuBit_Alloy, Long_Node, 1, Sel,
         depth => 1, hasChildren => True, icon => Stock.Files,
         result => WR, tips => Tips'Unchecked_Access, Art => Tree_Art'Access);
      Assert_Clean_Outside (R_Long, "Tree_Item long");
      CuBit.UI.Trees.Tree_Item
        (C, UI, Map, 201, R_Short, R_Short, CuBit_Alloy, Short_Node, 2, Sel,
         depth => 0, result => WR, tips => Tips'Unchecked_Access);

      CuBit.UI.Tooltips.Dismiss (Tip_State, Tip_Dmg);
      CuBit.UI.Tooltips.Pointer_At (Tip_State, Tips, Map, 0, 0, 7_500, Tip_Dmg);
      CuBit.UI.Tooltips.Pointer_At (Tip_State, Tips, Map, R_Long.x + 12, R_Long.y + 10, 8_000, Tip_Dmg);
      CuBit.UI.Tooltips.Tick (Tip_State, Tips, 10_000, Tip_Dmg);
      pragma Assert (CuBit.UI.Tooltips.Visible (Tip_State));
      pragma Assert (CuBit.UI.Tooltips.Text (Tip_State, Tips) = Long_Node);

      CuBit.UI.Tooltips.Pointer_At (Tip_State, Tips, Map, R_Short.x + 12, R_Short.y + 10, 10_100, Tip_Dmg);
      CuBit.UI.Tooltips.Tick (Tip_State, Tips, 12_100, Tip_Dmg);
      pragma Assert (not CuBit.UI.Tooltips.Visible (Tip_State));
   end;

   declare
      package T renames CuBit.UI.Tables;
      Long_Cell : constant String := "very-long-filename-that-must-elide-and-tooltip.ccl";
      Short_Cell : constant String := "4 KB";
      Layout : T.Column_Layout :=
        (Count => 2, Width => [1 => 80, 2 => 80, others => 80],
         Minimum => [others => 32], Flexible => 2, others => <>);
      function Cell (Col : T.Column_Index) return String is
        (if Col = 1 then Long_Cell else Short_Cell);
      function Ink (Col : T.Column_Index; Default : Color) return Color is
         pragma Unreferenced (Col);
      begin
         return Default;
      end Ink;
      procedure Draw_Row is new T.Draw_Columns_Row (Cell, Ink);
      Row_R : constant Rect := (x => 10, y => 130, w => 160, h => 24);
   begin
      CuBit.UI.Tooltips.Clear (Tips);
      CuBit.UI.Controls.Clear (Map);
      Pixels := [others => [others => Sentinel]];
      Draw_Row (C, Row_R, CuBit_Alloy, Layout, selected => False, hot => False, Tips => Tips'Unchecked_Access);
      Assert_Clean_Outside (Row_R, "Tables.Draw_Columns_Row");

      CuBit.UI.Tooltips.Dismiss (Tip_State, Tip_Dmg);
      CuBit.UI.Tooltips.Pointer_At (Tip_State, Tips, Map, 0, 0, 12_500, Tip_Dmg);
      CuBit.UI.Tooltips.Pointer_At (Tip_State, Tips, Map, Row_R.x + 15, Row_R.y + 10, 13_000, Tip_Dmg);
      CuBit.UI.Tooltips.Tick (Tip_State, Tips, 15_000, Tip_Dmg);
      pragma Assert (CuBit.UI.Tooltips.Visible (Tip_State));
      pragma Assert (CuBit.UI.Tooltips.Text (Tip_State, Tips) = Long_Cell);

      CuBit.UI.Tooltips.Pointer_At (Tip_State, Tips, Map, Row_R.x + 100, Row_R.y + 10, 15_100, Tip_Dmg);
      CuBit.UI.Tooltips.Tick (Tip_State, Tips, 17_100, Tip_Dmg);
      pragma Assert (not CuBit.UI.Tooltips.Visible (Tip_State));
   end;

   --  5. UI-065.1: Segmented_Control click selection + pixel bounds.
   declare
      Seg_Labels : constant CuBit.UI.Widgets.Tab_Title_List :=
        [Seg0'Unchecked_Access, Seg1'Unchecked_Access, Seg2'Unchecked_Access];
      Seg_R : constant Rect := (x => 20, y => 170, w => 180, h => 28);
      Sel : Natural := 0;
      Changed : Boolean := False;
   begin
      Pixels := [others => [others => Sentinel]];
      CuBit.UI.State.Set_Pointer (UI, Seg_R.x + 90, Seg_R.y + 14, down => True, pressed => True);
      CuBit.UI.State.Begin_Frame (UI);
      CuBit.UI.Controls.Clear (Map);
      CuBit.UI.Widgets.Segmented_Control
        (C, UI, Map, 300, Seg_R, Seg_R, CuBit_Alloy, Seg_Labels, Sel, Changed);
      Assert_Clean_Outside (Seg_R, "Segmented_Control press");
      CuBit.UI.State.Finish_Frame (UI);

      CuBit.UI.State.Set_Pointer (UI, Seg_R.x + 90, Seg_R.y + 14, down => False, released => True);
      CuBit.UI.State.Begin_Frame (UI);
      CuBit.UI.Controls.Clear (Map);
      CuBit.UI.Widgets.Segmented_Control
        (C, UI, Map, 300, Seg_R, Seg_R, CuBit_Alloy, Seg_Labels, Sel, Changed);
      CuBit.UI.State.Finish_Frame (UI);
      pragma Assert (Changed and then Sel = 1);
   end;

   Put_Line ("PASS popup_and_overflow: combo/menu/tooltip bounds, label/tree/table overflow tips, segmented control");
end Popup_And_Overflow_Tests;
