------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  CuBit.UI.Tree_Tables: visible rows follow expansion, keys and clicks
--  turn into wishes, pagers ask for the next page, marks and notes draw.
------------------------------------------------------------------------------
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Command_Line;
with Interfaces; use Interfaces;
with CuBit.Keys;
with CuBit.UI; use CuBit.UI;
with CuBit.UI.Tree_Tables; use CuBit.UI.Tree_Tables;
with CuBit.UI.Tree_Tables.Rows;
with CuBit.UI.Instrument;

procedure Tree_Tables_Tests is
   Failures : Natural := 0;
   procedure Check (Condition : Boolean; What : String) is
   begin
      Put_Line ((if Condition then "PASS " else "FAIL ") & What);
      if not Condition then Failures := Failures + 1; end if;
   end Check;
   P : CuBit.UI.Instrument.Palette renames CuBit.UI.Instrument.Instrument;

   --  A record with two fields, then a scalar, then a pager.
   type Item is record
      Depth : Natural := 0;
      Open, Can_Open, Pager, Hot : Boolean := False;
   end record;
   type Items is array (1 .. 5) of Item;
   type Model is record
      I : Items := [(0, True, True, False, False), (1, False, False, False, True), (1, False, False, False, False),
                    (0, False, False, False, False), (0, False, False, True, False)];
   end record;
   function Item_Total (M : Model) return Item_Count is (M.I'Length);
   function Depth (M : Model; I : Item_Index) return Natural is (M.I (I).Depth);
   function Expandable (M : Model; I : Item_Index) return Boolean is (M.I (I).Can_Open);
   function Expanded (M : Model; I : Item_Index) return Boolean is (M.I (I).Open);
   function Is_Pager (M : Model; I : Item_Index) return Boolean is (M.I (I).Pager);
   function Cell (M : Model; I : Item_Index; Column : Column_Index) return String is
     ((if Column = 1 then "item" else "value") & Natural'Image (I));
   function Cell_Note (M : Model; I : Item_Index; Column : Column_Index) return String is
     (if Column = 2 then "(0 .. 9)" else "");
   function Cell_Tone (M : Model; I : Item_Index; Column : Column_Index) return Tone is
     (if Column = 3 then Type_Tone else Normal);
   function Square (M : Model; I : Item_Index; Has_Square : out Boolean) return Color is
   begin
      Has_Square := True;
      return P.Kind_Record;
   end Square;
   function Marked (M : Model; I : Item_Index) return Boolean is (M.I (I).Hot);
   package Table is new CuBit.UI.Tree_Tables.Rows
     (Model, Item_Total, Depth, Expandable, Expanded, Is_Pager, Cell, Cell_Note, Cell_Tone, Square, Marked);

   Down_Code  : constant Unsigned_64 := CuBit.Keys.Wire_Word_Of (CuBit.Keys.Down);
   Left_Code  : constant Unsigned_64 := CuBit.Keys.Wire_Word_Of (CuBit.Keys.Left);
   Right_Code : constant Unsigned_64 := CuBit.Keys.Wire_Word_Of (CuBit.Keys.Right);
   Enter_Code : constant Unsigned_64 := CuBit.Keys.Wire_Word_Of (CuBit.Keys.Enter);
   W : constant := 600;
   H : constant := 200;
   type Pixels is array (0 .. W * H - 1) of Color;
   type Pixels_Access is access Pixels;
   Buffer : constant Pixels_Access := new Pixels'(others => 0);
   C : constant Canvas := (addr => Buffer.all'Address, width => W, height => H, pitch => W * 4, others => <>);
   Area : constant Rect := (0, 0, W, H);
   M : Model;
   V : View;
   Result : Wish;
   Which : Item_Index;
   function Has (Col : Color) return Boolean is (for some X of Buffer.all => X = Col);
begin
   Table.Refresh (V, M);
   Check (V.Visible_Total = 5, "an open record shows its fields");
   M.I (1).Open := False;
   Table.Refresh (V, M);
   Check (V.Visible_Total = 3 and then V.Visible (2) = 4, "a closed one hides them");
   M.I (1).Open := True;
   Table.Refresh (V, M);
   Table.Key (V, M, Area, Down_Code, Result, Which);
   Check (Result = Moved and then V.Selected = 2, "Down moves");
   Table.Key (V, M, Area, Left_Code, Result, Which);
   Check (Result = Moved and then V.Selected = 1, "Left on a field goes to its record");
   Table.Key (V, M, Area, Left_Code, Result, Which);
   Check (Result = Collapse and then Which = 1, "Left on an open record asks to collapse it");
   V.Selected := 5;
   Table.Key (V, M, Area, Enter_Code, Result, Which);
   Check (Result = Next_Page and then Which = 5, "Enter on a pager asks for the next page");
   Table.Click (V, M, Area, 12, ROW_HEIGHT + ROW_HEIGHT / 2, Result, Which);
   Check (Result = Toggle and then Which = 1, "a click on the triangle toggles");
   Table.Draw (C, Area, M, V, "Name|Value|Type", True, P);
   Check (Has (P.Changed_Fill) and then Has (P.Kind_Record) and then Has (P.Selection), "marks, squares, selection");

   --  Regression checks: bounds-clamped wheel, Steps=0 no-op, out-of-bounds click,
   --  Right on empty expanded branch, double-click toggle, scrollbar drag/release, hover.
   declare
      Short_Area : constant Rect := (10, 20, 400, ROW_HEIGHT * 3); -- header + 2 visible rows
      Chg        : Boolean := False;
      Empty_M    : Model;
      Empty_V    : View;
   begin
      --  All 5 rows fit in Area (H=200): Wheel must stay clamped at 0 even for Steps=-1 or 0.
      V.Top := 0;
      Table.Wheel (V, Area, 0, Chg);
      Check (not Chg and then V.Top = 0, "Wheel(Steps=0) is a no-op");
      Table.Wheel (V, Area, -1, Chg);
      Check (not Chg and then V.Top = 0, "Wheel clamps at 0 when all rows fit");

      --  In Short_Area (2 visible rows, 5 total -> Max_Top = 3): wheel clamps cleanly.
      Table.Wheel (V, Short_Area, -1, Chg);
      Check (Chg and then V.Top = 3, "Wheel steps by WHEEL_STEP and clamps at Max_Top");
      Table.Wheel (V, Short_Area, -1, Chg);
      Check (not Chg and then V.Top = 3, "Wheel does not scroll past Max_Top into blank space");
      Table.Wheel (V, Short_Area, 1, Chg);
      Check (Chg and then V.Top = 0, "Wheel up restores Top=0");

      --  Out-of-bounds click (X outside left/right, Y below body) does not move selection.
      V.Selected := 2;
      Table.Click (V, M, Short_Area, 5, Short_Area.y + ROW_HEIGHT + 2, Result, Which);
      Check (Result = No_Wish and then V.Selected = 2, "Click outside X bounds ignored");
      Table.Click (V, M, Short_Area, 50, Short_Area.y + Short_Area.h + 4, Result, Which);
      Check (Result = No_Wish and then V.Selected = 2, "Click below Area.h ignored");

      --  Double-click on row label toggles expandable row without needing the triangle.
      Table.Click (V, M, Area, 120, ROW_HEIGHT + ROW_HEIGHT / 2, Result, Which, Now_Ms => 1_000);
      Check (Result = Moved and then Which = 1, "first label click selects");
      Table.Click (V, M, Area, 120, ROW_HEIGHT + ROW_HEIGHT / 2, Result, Which, Now_Ms => 1_200);
      Check (Result = Toggle and then Which = 1, "double-click on expandable row toggles");

      --  Scrollbar click + drag + release updates Top and clears Dragging_Scroll.
      Table.Click (V, M, Short_Area, Short_Area.x + Short_Area.w - 4,
                   Short_Area.y + Short_Area.h - 2, Result, Which);
      Check (V.Dragging_Scroll and then V.Top > 0, "scrollbar click starts drag and scrolls");
      Table.Pointer_Move (V, Short_Area, Short_Area.x + Short_Area.w - 4,
                          Short_Area.y + ROW_HEIGHT + 2, Chg);
      Check (Chg and then V.Top = 0, "scrollbar drag moves back to top");
      Table.Pointer_Release (V);
      Check (not V.Dragging_Scroll, "Pointer_Release stops scrollbar drag");

      --  Hover sets Hover_Item and clears when pointer leaves Area.
      Table.Pointer_Move (V, Area, 80, ROW_HEIGHT + ROW_HEIGHT / 2, Chg);
      Check (Chg and then V.Hover_Item = 1, "Pointer_Move tracks hovered row");
      Table.Pointer_Move (V, Area, 80, 2, Chg);
      Check (Chg and then V.Hover_Item = 0, "Pointer_Move clears hover outside rows");

      --  Right arrow on an expanded branch with no deeper child stays put instead of jumping to sibling.
      Empty_M.I := [(0, True, True, False, False),
                    (0, False, False, False, False),
                    (0, False, False, False, False),
                    (0, False, False, False, False),
                    (0, False, False, False, False)];
      Table.Refresh (Empty_V, Empty_M);
      Empty_V.Selected := 1;
      Table.Key (Empty_V, Empty_M, Area, Right_Code, Result, Which);
      Check (Result = No_Wish and then Empty_V.Selected = 1,
             "Right on empty expanded branch does not jump to sibling");
   end;

   if Failures > 0 then
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
   Put_Line ("tree tables:" & (if Failures = 0 then " all checks passed" else Natural'Image (Failures) & " FAILED"));
end Tree_Tables_Tests;
