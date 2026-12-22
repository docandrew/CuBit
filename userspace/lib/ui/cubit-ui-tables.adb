------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Table controls
------------------------------------------------------------------------------
package body CuBit.UI.Tables is
   DIVIDER_HIT_WIDTH : constant Positive := 7;

   function Clamp
      (value, minimum, maximum : Natural) return Natural
   is
   begin
      if maximum <= minimum then
         return minimum;
      end if;
      return Natural'Max (minimum, Natural'Min (value, maximum));
   end Clamp;

   function Divider_Bounds
      (header : CuBit.UI.Rect; offset : Natural) return CuBit.UI.Rect
   is
      center : constant Natural :=
        header.x + Natural'Min (offset, header.w);
      left : constant Natural :=
        (if center >= header.x + DIVIDER_HIT_WIDTH / 2
         then center - DIVIDER_HIT_WIDTH / 2 else header.x);
   begin
      if CuBit.UI.Is_Empty (header) or else left >= header.x + header.w then
         return (others => 0);
      end if;
      return
        (x => left, y => header.y,
         w => Natural'Min
           (DIVIDER_HIT_WIDTH, header.x + header.w - left),
         h => header.h);
   end Divider_Bounds;

   procedure Resizable_Header
      (c : CuBit.UI.Canvas;
       st : in out CuBit.UI.State.UI_State;
       controls : in out CuBit.UI.Controls.Control_Map;
       firstDividerId, secondDividerId : CuBit.UI.Controls.Control_ID;
       bounds : CuBit.UI.Rect;
       damage : CuBit.UI.Rect;
       colors : CuBit.UI.Theme;
       c1, c2, c3 : String;
       layout : in out CuBit.UI.Table_Column_Layout;
       minimumFirst, minimumSecond, minimumThird : Natural := 32;
       retainedInput : Boolean := False)
   is
      firstDivider, secondDivider : CuBit.UI.Rect := (others => 0);
      firstResult, secondResult : CuBit.UI.Widget_Result;
      desired, firstMaximum, secondMaximum : Natural := 0;
      retainedValue : Natural;
      retainedAvailable : Boolean;
      resizable : constant Boolean :=
        bounds.w >= minimumFirst + minimumSecond + minimumThird;

      procedure Draw_Hot_Divider
         (offset : Natural; result : CuBit.UI.Widget_Result)
      is
         x : constant Natural := bounds.x + Natural'Min (offset, bounds.w);
      begin
         if (result.hot or else result.active) and then
           x < bounds.x + bounds.w and then bounds.h > 4
         then
            CuBit.UI.Fill_Rect
              (c, (x => x, y => bounds.y + 2, w => 1, h => bounds.h - 4),
               colors.accent);
         end if;
      end Draw_Hot_Divider;
   begin
      if not resizable then
         CuBit.UI.Draw_Table_Header
           (c, bounds, colors, c1, c2, c3, layout);
         return;
      end if;

      firstMaximum := bounds.w - minimumSecond - minimumThird;
      layout.First_Width :=
        Clamp (layout.First_Width, minimumFirst, firstMaximum);
      secondMaximum := bounds.w - layout.First_Width - minimumThird;
      layout.Second_Width :=
        Clamp (layout.Second_Width, minimumSecond, secondMaximum);

      firstDivider := Divider_Bounds (bounds, layout.First_Width);
      if retainedInput then
         CuBit.UI.Controls.Add_Horizontal_Drag
           (controls, firstDividerId, firstDivider, damage,
            layout.First_Width, minimumFirst, firstMaximum, bounds.x);
         CuBit.UI.Controls.Take_Value
           (controls, firstDividerId, retainedValue, retainedAvailable);
         if retainedAvailable then
            layout.First_Width := retainedValue;
         end if;
         firstResult :=
           (hot => st.pointer.enabled and then
              CuBit.UI.Point_In_Rect
                (st.pointer.x, st.pointer.y,
                 CuBit.UI.Controls.Bounds (controls, firstDividerId)),
            active => CuBit.UI.Controls.Is_Active
              (controls, firstDividerId),
            activated => False);
      else
         CuBit.UI.Controls.Add
           (controls, firstDividerId, firstDivider, damage,
            CuBit.UI.Pointer_Resize_Horizontal,
            continuousAction => True);
         firstResult := CuBit.UI.State.Button
           (st, CuBit.UI.Controls.Bounds (controls, firstDividerId),
            CuBit.UI.State.Widget_ID (firstDividerId));
         if CuBit.UI.State.Is_Last_Widget_Captured (st) then
            firstResult.active := True;
            desired :=
              (if st.pointer.x <= bounds.x then 0
               else st.pointer.x - bounds.x);
            layout.First_Width :=
              Clamp (desired, minimumFirst, firstMaximum);
         end if;
      end if;
      if firstResult.active then
         secondMaximum := bounds.w - layout.First_Width - minimumThird;
         layout.Second_Width :=
           Clamp (layout.Second_Width, minimumSecond, secondMaximum);
      end if;

      secondDivider := Divider_Bounds
        (bounds, layout.First_Width + layout.Second_Width);
      if retainedInput then
         CuBit.UI.Controls.Add_Horizontal_Drag
           (controls, secondDividerId, secondDivider, damage,
            layout.Second_Width, minimumSecond, secondMaximum,
            bounds.x + layout.First_Width);
         CuBit.UI.Controls.Take_Value
           (controls, secondDividerId, retainedValue, retainedAvailable);
         if retainedAvailable then
            layout.Second_Width := retainedValue;
         end if;
         secondResult :=
           (hot => st.pointer.enabled and then
              CuBit.UI.Point_In_Rect
                (st.pointer.x, st.pointer.y,
                 CuBit.UI.Controls.Bounds (controls, secondDividerId)),
            active => CuBit.UI.Controls.Is_Active
              (controls, secondDividerId),
            activated => False);
      else
         CuBit.UI.Controls.Add
           (controls, secondDividerId, secondDivider, damage,
            CuBit.UI.Pointer_Resize_Horizontal,
            continuousAction => True);
         secondResult := CuBit.UI.State.Button
           (st, CuBit.UI.Controls.Bounds (controls, secondDividerId),
            CuBit.UI.State.Widget_ID (secondDividerId));
         if CuBit.UI.State.Is_Last_Widget_Captured (st) then
            secondResult.active := True;
            desired :=
              (if st.pointer.x <= bounds.x + layout.First_Width then 0
               else st.pointer.x - bounds.x - layout.First_Width);
            layout.Second_Width :=
              Clamp (desired, minimumSecond, secondMaximum);
         end if;
      end if;

      CuBit.UI.Draw_Table_Header
        (c, bounds, colors, c1, c2, c3, layout);
      Draw_Hot_Divider (layout.First_Width, firstResult);
      Draw_Hot_Divider
        (layout.First_Width + layout.Second_Width, secondResult);
   end Resizable_Header;

   procedure Row
      (c : CuBit.UI.Canvas;
       st : in out CuBit.UI.State.UI_State;
       controls : in out CuBit.UI.Controls.Control_Map;
       id : CuBit.UI.Controls.Control_ID;
       bounds : CuBit.UI.Rect;
       damage : CuBit.UI.Rect;
       colors : CuBit.UI.Theme;
       c1, c2, c3 : String;
       rowIndex : Natural;
       selectedIndex : in out Natural;
       result : out CuBit.UI.Widget_Result)
   is
   begin
      CuBit.UI.Controls.Add (controls, id, bounds, damage);
      result := CuBit.UI.State.Button
        (st, CuBit.UI.Controls.Bounds (controls, id),
         CuBit.UI.State.Widget_ID (id));
      if result.activated and then selectedIndex /= rowIndex then
         selectedIndex := rowIndex;
         CuBit.UI.State.Request_Followup_Render (st);
      end if;
      CuBit.UI.Draw_Table_Row
        (c, bounds, colors, selectedIndex = rowIndex, result.hot, c1, c2, c3);
   end Row;

   --  The width every column but the flexible one asks for.
   function Fixed_Total (Layout : Column_Layout) return Natural is
      Total : Natural := 0;
   begin
      for I in 1 .. Layout.Count loop
         if I /= Flexible_Column (Layout) then
            Total := Total + Layout.Width (I);
         end if;
      end loop;
      return Total;
   end Fixed_Total;

   --  How wide column I is before clipping at the table's right.
   function Wanted_Width (Layout : Column_Layout; I : Column_Index; Width : Natural) return Natural is
   begin
      if I /= Flexible_Column (Layout) then
         return Layout.Width (I);
      end if;
      declare
         Fixed : constant Natural := Fixed_Total (Layout);
      begin
         return Natural'Max (Layout.Minimum (I), (if Width > Fixed then Width - Fixed else 0));
      end;
   end Wanted_Width;

   function Column_Left (Layout : Column_Layout; Column : Column_Index; Width : Natural) return Natural is
      Left : Natural := 0;
   begin
      for I in 1 .. Column - 1 loop
         Left := Natural'Min (Left + Wanted_Width (Layout, I, Width), Width);
      end loop;
      return Left;
   end Column_Left;

   function Column_Width (Layout : Column_Layout; Column : Column_Index; Width : Natural) return Natural is
      Left : constant Natural := Column_Left (Layout, Column, Width);
   begin
      return Natural'Min (Wanted_Width (Layout, Column, Width), Width - Left);
   end Column_Width;

   function Cell_Rect
     (Layout : Column_Layout; Column : Column_Index; Row_Bounds : CuBit.UI.Rect) return CuBit.UI.Rect
   is
      Left : constant Natural := Column_Left (Layout, Column, Row_Bounds.w);
      W    : constant Natural := Column_Width (Layout, Column, Row_Bounds.w);
   begin
      return (x => Row_Bounds.x + Left, y => Row_Bounds.y, w => W, h => Row_Bounds.h);
   end Cell_Rect;

   procedure Toggle_Sort (Layout : in out Column_Layout; Column : Column_Index) is
   begin
      if Layout.Sort_Column = Column then
         Layout.Order := (if Layout.Order = Ascending then Descending else Ascending);
      else
         Layout.Sort_Column := Column;
         Layout.Order := Ascending;
      end if;
   end Toggle_Sort;

   function Edge_ID (Base : Column_ID_Base; Column : Column_Index) return CuBit.UI.Controls.Control_ID is
     (Base + Column - 1);
   function Header_ID (Base : Column_ID_Base; Column : Column_Index) return CuBit.UI.Controls.Control_ID is
     (Base + MAX_COLUMNS + Column - 1);

   procedure Handle_Header_Release
     (Layout : in out Column_Layout;
      controls : in out CuBit.UI.Controls.Control_Map;
      Base : Column_ID_Base;
      Target : CuBit.UI.Controls.Control_ID;
      Changed : out Boolean) is
   begin
      Changed := False;
      if Layout.Sortable and then Target >= Header_ID (Base, 1) and then
        Target <= Header_ID (Base, Column_Index'Max (1, Layout.Count)) and then Layout.Count > 0 and then
        CuBit.UI.Controls.Take_Activated (controls, Target)
      then
         Toggle_Sort (Layout, Target - Header_ID (Base, 1) + 1);
         Changed := True;
      end if;
   end Handle_Header_Release;

   --  A small filled triangle, apex up (ascending) or down, ending at Right.
   procedure Draw_Sort_Mark
     (c : CuBit.UI.Canvas; Right, Middle : Natural; Order : Sort_Order; Ink : CuBit.UI.Color)
   is
      HALF_BASE : constant := 4;
   begin
      if Right < 2 * HALF_BASE + 1 or else Middle < HALF_BASE then
         return;
      end if;
      for Step in 0 .. HALF_BASE loop
         declare
            Span : constant Natural := (if Order = Ascending then Step else HALF_BASE - Step);
            Y : constant Natural := Middle - HALF_BASE / 2 + Step;
         begin
            CuBit.UI.Fill_Rect
              (c, (x => Right - HALF_BASE - Span, y => Y, w => 2 * Span + 1, h => 1), Ink);
         end;
      end loop;
   end Draw_Sort_Mark;

   procedure Columns_Header
      (c : CuBit.UI.Canvas;
       st : CuBit.UI.State.UI_State;
       controls : in out CuBit.UI.Controls.Control_Map;
       Base : Column_ID_Base;
       bounds : CuBit.UI.Rect;
       damage : CuBit.UI.Rect;
       colors : CuBit.UI.Theme;
       Layout : in out Column_Layout;
       Scrollbar_Room : Natural := 0;
       Right_Aligned : Column_Flags := NO_COLUMNS;
       Tips : access CuBit.UI.Tooltips.Tip_Table := null)
   is
      --  The columns' part of the header; the rest is plain.
      Area : constant CuBit.UI.Rect :=
        (bounds.x, bounds.y, (if bounds.w > Scrollbar_Room then bounds.w - Scrollbar_Room else 0), bounds.h);
      HEADER_FRAME_WIDTH : constant Natural := 2;
      Edge : constant CuBit.UI.Color := CuBit.UI.Control_Edge (colors);
      Value : Natural;
      Available : Boolean;

      function Pointer_In (Area : CuBit.UI.Rect) return Boolean is
        (st.pointer.enabled and then CuBit.UI.Point_In_Rect (st.pointer.x, st.pointer.y, Area));
      Flexible : constant Column_Count := Flexible_Column (Layout);
      --  Left of the flexible column: the widest Column may be with the
      --  others kept and the flexible one at its minimum.
      function Widest (Column : Column_Index) return Natural is
         Others_Width : Natural := Layout.Minimum (Flexible);
      begin
         for I in 1 .. Layout.Count loop
            if I /= Column and then I /= Flexible then
               Others_Width := Others_Width + Layout.Width (I);
            end if;
         end loop;
         return (if Area.w > Others_Width then Area.w - Others_Width else 0);
      end Widest;
   begin
      if CuBit.UI.Is_Empty (bounds) or else Layout.Count = 0 then
         return;
      end if;
      --  Edges first: a drag this frame moves everything to its right.
      for Column in 1 .. Layout.Count - 1 loop
         if Column < Flexible then
            --  The flexible column, further right, gives or takes the width.
            declare
               Maximum : constant Natural := Natural'Max (Layout.Minimum (Column), Widest (Column));
               Left : constant Natural := Column_Left (Layout, Column, Area.w);
            begin
               Layout.Width (Column) := Clamp (Layout.Width (Column), Layout.Minimum (Column), Maximum);
               CuBit.UI.Controls.Add_Horizontal_Drag
                 (controls, Edge_ID (Base, Column),
                  Divider_Bounds (Area, Left + Layout.Width (Column)), damage,
                  Layout.Width (Column), Layout.Minimum (Column), Maximum, Area.x + Left);
               CuBit.UI.Controls.Take_Value (controls, Edge_ID (Base, Column), Value, Available);
               if Available then
                  Layout.Width (Column) := Clamp (Value, Layout.Minimum (Column), Maximum);
               end if;
            end;
         else
            --  The column after the edge trades width with this one.
            declare
               Left : constant Natural := Column_Left (Layout, Column, Area.w);
               Current : constant Natural := Column_Width (Layout, Column, Area.w);
               Next : constant Column_Index := Column + 1;
               Pair : constant Natural := Current + Layout.Width (Next);
               Maximum : constant Natural :=
                 Natural'Max (Layout.Minimum (Column),
                              (if Pair > Layout.Minimum (Next) then Pair - Layout.Minimum (Next) else 0));
            begin
               CuBit.UI.Controls.Add_Horizontal_Drag
                 (controls, Edge_ID (Base, Column),
                  Divider_Bounds (Area, Left + Current), damage,
                  Current, Layout.Minimum (Column), Maximum, Area.x + Left);
               CuBit.UI.Controls.Take_Value (controls, Edge_ID (Base, Column), Value, Available);
               if Available then
                  declare
                     Wanted : constant Natural := Clamp (Value, Layout.Minimum (Column), Maximum);
                  begin
                     Layout.Width (Next) := (if Pair > Wanted then Pair - Wanted else 0);
                     if Column /= Flexible then
                        Layout.Width (Column) := Wanted;
                     end if;
                  end;
               end if;
            end;
         end if;
      end loop;

      declare
         Dark : constant Boolean := CuBit.UI.Is_Dark_Theme (colors);
         Hdr_Top : constant CuBit.UI.Color :=
           CuBit.UI.Blend (colors.highlight, colors.panel, (if Dark then 22 else 115));
         Hdr_Bot : constant CuBit.UI.Color :=
           CuBit.UI.Blend (colors.shadow, colors.panel, (if Dark then 28 else 22));
      begin
         CuBit.UI.Fill_Vertical_Gradient (c, bounds, Hdr_Top, Hdr_Bot);
         if bounds.h > 2 then
            CuBit.UI.Fill_Rect
              (c, (bounds.x, bounds.y, bounds.w, 1),
               CuBit.UI.Blend (colors.highlight, Hdr_Top, (if Dark then 38 else 145)));
         end if;
      end;
      if bounds.h > 0 then
         CuBit.UI.Fill_Rect
           (c, (bounds.x, CuBit.UI.Saturating_Sub (CuBit.UI.Saturating_Add (bounds.y, bounds.h), 1),
                bounds.w, 1), Edge);
      end if;
      for Column in 1 .. Layout.Count loop
         declare
            Left : constant Natural := Column_Left (Layout, Column, Area.w);
            Width : constant Natural := Column_Width (Layout, Column, Area.w);
            Cell : constant CuBit.UI.Rect := (x => Area.x + Left, y => Area.y, w => Width, h => Area.h);
            Label_Area : constant CuBit.UI.Rect :=
              (if Area.h > HEADER_FRAME_WIDTH * 2
               then (Cell.x, Cell.y + HEADER_FRAME_WIDTH, Cell.w, Cell.h - HEADER_FRAME_WIDTH * 2) else Cell);
            Sorted : constant Boolean := Layout.Sortable and then Layout.Sort_Column = Column;
            Mark_Room : constant Natural := (if Sorted then SORT_MARK_ROOM else 0);
         begin
            if Layout.Sortable and then Width > 0 then
               --  The click target leaves the edges' grab areas to the edges.
               declare
                  Left_Edge : constant CuBit.UI.Rect :=
                    (if Column > 1 then Divider_Bounds (Area, Left) else (others => 0));
                  Right_Edge : constant CuBit.UI.Rect :=
                    (if Column < Layout.Count then Divider_Bounds (Area, Left + Width) else (others => 0));
                  Start : constant Natural :=
                    (if CuBit.UI.Is_Empty (Left_Edge) then Cell.x else Natural'Max (Cell.x, Left_Edge.x + Left_Edge.w));
                  Stop : constant Natural :=
                    (if CuBit.UI.Is_Empty (Right_Edge) then Cell.x + Cell.w
                     else Natural'Min (Cell.x + Cell.w, Right_Edge.x));
               begin
                  CuBit.UI.Controls.Add_Button
                    (controls, Header_ID (Base, Column),
                     (Start, Cell.y, (if Stop > Start then Stop - Start else 0), Cell.h), damage);
               end;
               if Pointer_In (Cell) or else CuBit.UI.Controls.Is_Active (controls, Header_ID (Base, Column)) then
                  CuBit.UI.Fill_Rect
                    (c, (Cell.x, Cell.y, Cell.w, (if Cell.h > 0 then Cell.h - 1 else 0)), colors.face);
               end if;
            end if;
            if Column < Layout.Count and then Width > 0 and then Left + Width < Area.w then
               CuBit.UI.Fill_Rect (c, (Area.x + Left + Width - 1, Area.y, 1, Area.h), Edge);
               if Pointer_In (CuBit.UI.Controls.Bounds (controls, Edge_ID (Base, Column))) or else
                 CuBit.UI.Controls.Is_Active (controls, Edge_ID (Base, Column))
               then
                  CuBit.UI.Fill_Rect
                    (c, (Area.x + Left + Width - 1, Area.y + 2, 1,
                         (if Area.h > 4 then Area.h - 4 else 0)), colors.accent);
               end if;
            end if;
            declare
               Text_Area : constant CuBit.UI.Rect := CuBit.UI.Content_Rect
                 ((Cell.x, Cell.y, (if Cell.w > Mark_Room then Cell.w - Mark_Room else 0), Cell.h),
                  Layout.Cell_Padding, HEADER_FRAME_WIDTH);
               Shown : constant String := CuBit.UI.Fit_UI_Text (Title (Column), Text_Area.w);
               Shown_W : constant Natural := CuBit.UI.UI_Text_Width (Shown);
               Text_X : constant Natural :=
                 (if Right_Aligned (Column) and then Text_Area.w > Shown_W
                  then Text_Area.x + Text_Area.w - Shown_W
                  else Text_Area.x);
            begin
               CuBit.UI.Draw_UI_Text_Transparent
                 (CuBit.UI.With_Clip (c, Text_Area), Text_X,
                  CuBit.UI.Center_Text_Y (Label_Area), Shown, colors.text);
               if Tips /= null and then Title (Column)'Length > 0
                 and then CuBit.UI.UI_Text_Width (Title (Column)) > Text_Area.w
               then
                  CuBit.UI.Tooltips.Set_Region (Tips.all, Cell, Title (Column));
               end if;
            end;
            if Sorted and then Width > Mark_Room and then Cell.w >= Layout.Cell_Padding then
               Draw_Sort_Mark
                 (CuBit.UI.With_Clip (c, Cell),
                  CuBit.UI.Saturating_Sub (CuBit.UI.Saturating_Add (Cell.x, Cell.w), Layout.Cell_Padding),
                  Cell.y + Cell.h / 2, Layout.Order, colors.muted);
            end if;
         end;
      end loop;
   end Columns_Header;

   procedure Draw_Columns_Row
      (c : CuBit.UI.Canvas;
       bounds : CuBit.UI.Rect;
       colors : CuBit.UI.Theme;
       Layout : Column_Layout;
       selected, hot : Boolean;
       textStyle : CuBit.UI.Table_Text_Style := CuBit.UI.Table_Interface_Text;
       Right_Aligned : Column_Flags := NO_COLUMNS;
       First_Indent : Natural := 0;
       Tips : access CuBit.UI.Tooltips.Tip_Table := null;
       Column_Indents : Column_Widths := NO_INDENTS)
   is
      Background : constant CuBit.UI.Color :=
        (if selected then colors.selection elsif hot then colors.panel else colors.field);
      Foreground : constant CuBit.UI.Color := (if selected then colors.selectionText else colors.text);
   begin
      if CuBit.UI.Is_Empty (bounds) then
         return;
      end if;
      CuBit.UI.Fill_Rect (c, bounds, Background);
      CuBit.UI.Fill_Rect
        (c, (bounds.x, CuBit.UI.Saturating_Sub (CuBit.UI.Saturating_Add (bounds.y, bounds.h), 1),
             bounds.w, 1), colors.edge);
      for Column in 1 .. Layout.Count loop
         declare
            Left : constant Natural := Column_Left (Layout, Column, bounds.w);
            Width : constant Natural := Column_Width (Layout, Column, bounds.w);
            Cell_Area : constant CuBit.UI.Rect := (bounds.x + Left, bounds.y, Width, bounds.h);
            Text_Box : constant CuBit.UI.Rect := CuBit.UI.Content_Rect (Cell_Area, Layout.Cell_Padding, 1);
            Text_Ink : constant CuBit.UI.Color := Ink (Column, Foreground);
            Text : constant String := Cell (Column);
            Text_Width : constant Natural :=
              (if textStyle = CuBit.UI.Table_Code_Text then CuBit.UI.Code_Text_Width (Text)
               else CuBit.UI.UI_Text_Width (Text));
            Indent : constant Natural :=
              (if Column = 1 and then First_Indent > 0 then First_Indent else Column_Indents (Column));
            --  Left at the padding + optional indent, or ending at the right
            --  padding when the column is right-aligned and the text fits.
            Text_X : constant Natural :=
              (if Right_Aligned (Column) and then Width > 2 * Layout.Cell_Padding + Text_Width
               then Cell_Area.x + Width - Layout.Cell_Padding - Text_Width
               else Cell_Area.x + Layout.Cell_Padding + Indent);
         begin
            if Column < Layout.Count and then Width > 0 and then Left + Width < bounds.w then
               CuBit.UI.Fill_Rect (c, (bounds.x + Left + Width - 1, bounds.y, 1, bounds.h), colors.edge);
            end if;
            if textStyle = CuBit.UI.Table_Code_Text then
               --  Text cells over the row's own colour: cached blended glyphs.
               CuBit.UI.Draw_Code_Text_Fitted
                 (c, Text_Box, Text_X,
                  (if Cell_Area.h > CuBit.UI.Code_Text_Height
                   then Cell_Area.y + (Cell_Area.h - CuBit.UI.Code_Text_Height) / 2 else Cell_Area.y),
                  Text, Text_Ink, Background);
            else
               CuBit.UI.Draw_UI_Text_Fitted
                 (c, Text_Box, Text_X, CuBit.UI.Center_Text_Y (Cell_Area), Text, Text_Ink, Background);
            end if;
            if Tips /= null and then Text'Length > 0 then
               declare
                  Avail_W : constant Natural :=
                    (if Text_Box.x + Text_Box.w > Text_X
                     then Text_Box.x + Text_Box.w - Text_X else 0);
               begin
                  if Text_Width > Avail_W then
                     CuBit.UI.Tooltips.Set_Region (Tips.all, Cell_Area, Text);
                  end if;
               end;
            end if;
         end;
      end loop;
   end Draw_Columns_Row;

   procedure Draw_Columns_Row_Rich
      (c : CuBit.UI.Canvas;
       bounds : CuBit.UI.Rect;
       colors : CuBit.UI.Theme;
       Layout : Column_Layout;
       selected, hot : Boolean;
       textStyle : CuBit.UI.Table_Text_Style := CuBit.UI.Table_Interface_Text;
       Right_Aligned : Column_Flags := NO_COLUMNS;
       First_Indent : Natural := 0;
       Tips : access CuBit.UI.Tooltips.Tip_Table := null;
       Column_Indents : Column_Widths := NO_INDENTS)
   is
      procedure Base_Row is new Draw_Columns_Row (Cell, Ink);
   begin
      if CuBit.UI.Is_Empty (bounds) then
         return;
      end if;
      Base_Row
        (c, bounds, colors, Layout, selected, hot, textStyle,
         Right_Aligned, First_Indent, Tips, Column_Indents);
      for Column in 1 .. Layout.Count loop
         declare
            Cell_Area : constant CuBit.UI.Rect := Cell_Rect (Layout, Column, bounds);
            Inner_W   : constant Natural :=
              (if Column < Layout.Count and then Cell_Area.w > 1 then Cell_Area.w - 1 else Cell_Area.w);
            Clip_Area : constant CuBit.UI.Rect := (Cell_Area.x, Cell_Area.y, Inner_W, Cell_Area.h);
         begin
            if not CuBit.UI.Is_Empty (Clip_Area) then
               Draw_Accessory (Column, CuBit.UI.With_Clip (c, Clip_Area), Clip_Area, selected);
            end if;
         end;
      end loop;
   end Draw_Columns_Row_Rich;
end CuBit.UI.Tables;
