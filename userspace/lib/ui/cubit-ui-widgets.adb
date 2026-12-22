------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Stateful widgets that draw themselves and register hit/damage metadata
------------------------------------------------------------------------------
with Interfaces;
with CuBit.UI.Accessibility;
with CuBit.UI.Widgets.Bluecurve;
with Icon_Edge_Choice;

package body CuBit.UI.Widgets is
   --  The Output box's header: its Clear button (CuBit.UI_Metrics).
   OUTPUT_HEADER : constant := CuBit.UI_Metrics.Compact_Row_Height;
   OUTPUT_CLEAR_WIDTH : constant := 4 * CuBit.UI_Metrics.Base_Em;
   function Parent_Canvas
      (c : CuBit.UI.Canvas;
       parent : CuBit.UI.Rect) return CuBit.UI.Canvas
   is
   begin
      if CuBit.UI.Is_Empty (parent) then
         return c;
      end if;
      return CuBit.UI.With_Clip (c, parent);
   end Parent_Canvas;

   procedure Output_Box
     (c : CuBit.UI.Canvas;
      st : in out CuBit.UI.State.UI_State;
      controls : in out CuBit.UI.Controls.Control_Map;
      clearId, verticalId, horizontalId : CuBit.UI.Controls.Control_ID;
      bounds : CuBit.UI.Rect; colors : CuBit.UI.Theme; text : String;
      firstLine, firstColumn : in out Natural;
      maxFirstLine : out Natural; cleared : out Boolean)
   is
      content, field : CuBit.UI.Rect;
      result : CuBit.UI.Widget_Result;
      lines, columns, column : Positive := 1;
      visibleLines, visibleColumns : Positive;
   begin
      cleared := False;
      maxFirstLine := 1;
      if bounds.w < 100 or else
        bounds.h < CuBit.UI.UI_Text_Height + 58
      then return; end if;
      Group_Box (c, bounds, colors, "Output", content, 8);
      Button (c, st, controls, clearId,
        (content.x + content.w - OUTPUT_CLEAR_WIDTH, content.y, OUTPUT_CLEAR_WIDTH, OUTPUT_HEADER), bounds,
        colors, "Clear", result);
      cleared := result.activated;
      field := (content.x, content.y + OUTPUT_HEADER + 3, content.w - 18,
                content.h - OUTPUT_HEADER - 21);
      for ch of text loop
         if ch = ASCII.LF then
            lines := lines + 1;
            columns := Positive'Max (columns, column);
            column := 1;
         else
            column := column + 1;
         end if;
      end loop;
      columns := Positive'Max (columns, column);
      visibleLines := Positive'Max (1,
        (field.h - Natural'Min (field.h, 10)) /
          (CuBit.UI.Code_Text_Height + 2));
      visibleColumns := Positive'Max (1,
        (field.w - Natural'Min (field.w, 12)) /
          Positive'Max (1, CuBit.UI.Code_Text_Width ("M")));
      maxFirstLine := lines - Natural'Min (lines, visibleLines) + 1;
      firstLine := Natural'Max (1, Natural'Min (firstLine, maxFirstLine));
      firstColumn := Natural'Max (1, Natural'Min (firstColumn,
        columns - Natural'Min (columns, visibleColumns) + 1));
      Vertical_Scrollbar (c, st, controls, verticalId,
        (field.x + field.w + 2, field.y, 16, field.h), bounds,
        colors, 1, lines, firstLine, result, pageSize => visibleLines,
        wheelArea => field);
      Horizontal_Scrollbar (c, st, controls, horizontalId,
        (field.x, field.y + field.h + 2, field.w, 16), bounds,
        colors, 1, columns, firstColumn, result, pageSize => visibleColumns);
      CuBit.UI.Draw_Multiline_Text_Edit
        (c, field, colors, text, Positive (firstLine), visibleLines,
         1, 1, 1, focused => False, hot => False,
         firstColumn => Positive (firstColumn));
   end Output_Box;

   procedure Activity_Grid
      (c : CuBit.UI.Canvas;
       bounds : CuBit.UI.Rect;
       colors : CuBit.UI.Theme;
       cells : CuBit.UI.Activity_Tier_Array;
       label : String := "";
       hot : Boolean := False)
   is
   begin
      CuBit.UI.Draw_Activity_Grid (c, bounds, colors, cells, label => label, hot => hot);
   end Activity_Grid;

   procedure Level_Meter
      (c : CuBit.UI.Canvas;
       bounds : CuBit.UI.Rect;
       colors : CuBit.UI.Theme;
       percent : Natural;
       tier : CuBit.UI.Activity_Tier;
       label : String := "";
       hot : Boolean := False)
   is
   begin
      CuBit.UI.Draw_Level_Meter (c, bounds, colors, percent, tier, label => label, hot => hot);
   end Level_Meter;

   procedure Label
      (c : CuBit.UI.Canvas;
       bounds : CuBit.UI.Rect;
       colors : CuBit.UI.Theme;
       text : String;
       muted : Boolean := False;
       tips : access CuBit.UI.Tooltips.Tip_Table := null)
   is
      fg : constant CuBit.UI.Color :=
         (if muted then colors.muted else colors.text);
      y : constant Natural := CuBit.UI.Center_Text_Y (bounds);
   begin
      if CuBit.UI.Is_Empty (bounds) then
         return;
      end if;

      CuBit.UI.Draw_UI_Text_Transparent
        (CuBit.UI.With_Clip (c, bounds), bounds.x, y,
         CuBit.UI.Fit_UI_Text (text, bounds.w), fg);
      if tips /= null and then text'Length > 0
        and then CuBit.UI.UI_Text_Width (text) > bounds.w
      then
         CuBit.UI.Tooltips.Set_Region (tips.all, bounds, text);
      end if;
   end Label;

   function Inner_Rect
      (r : CuBit.UI.Rect;
       left, top, right, bottom : Natural) return CuBit.UI.Rect
   is
      nx : constant Natural := r.x + Natural'Min (left, r.w);
      ny : constant Natural := r.y + Natural'Min (top, r.h);
      usedW : constant Natural := Natural'Min (left + right, r.w);
      usedH : constant Natural := Natural'Min (top + bottom, r.h);
   begin
      return (x => nx, y => ny, w => r.w - usedW, h => r.h - usedH);
   end Inner_Rect;

   function Clamp_Natural
      (value, lo, hi : Natural) return Natural
   is
   begin
      if value < lo then
         return lo;
      elsif value > hi then
         return hi;
      end if;
      return value;
   end Clamp_Natural;

   procedure Panel
      (c : CuBit.UI.Canvas;
       bounds : CuBit.UI.Rect;
       colors : CuBit.UI.Theme;
       content : out CuBit.UI.Rect;
       padding : Natural := 8)
   is
      dark : constant Boolean := CuBit.UI.Is_Dark_Theme (colors);
      hi : constant CuBit.UI.Color :=
        CuBit.UI.Blend (colors.highlight, colors.panel, (if dark then 36 else 160));
      edge : constant CuBit.UI.Color :=
        (if dark then colors.edge else colors.shadow);
   begin
      if not CuBit.UI.Is_Empty (bounds) then
         CuBit.UI.Fill_Rect (c, bounds, colors.panel);
         CuBit.UI.Stroke_Rect (c, bounds, edge, edge);
         if bounds.w > 2 and then bounds.h > 2 then
            CuBit.UI.Fill_Rect (c, (bounds.x + 1, bounds.y + 1, bounds.w - 2, 1), hi);
         end if;
      end if;
      content := Inner_Rect (bounds, padding, padding, padding, padding);
   end Panel;

   procedure Group_Box
      (c : CuBit.UI.Canvas;
       bounds : CuBit.UI.Rect;
       colors : CuBit.UI.Theme;
       title : String;
       content : out CuBit.UI.Rect;
       padding : Natural := 8)
   is
   begin
      CuBit.UI.Draw_Pane (c, bounds, colors, title);
      content :=
         Inner_Rect
           (bounds,
            padding,
            padding + CuBit.UI.UI_Text_Height,
            padding,
           padding);
   end Group_Box;

   function Badge_Width (label : String) return Natural is
      (Natural'Max (36, CuBit.UI.UI_Text_Width (label) + 16));

   procedure Badge
      (c : CuBit.UI.Canvas;
       bounds : CuBit.UI.Rect;
       colors : CuBit.UI.Theme;
       label : String;
       style : Badge_Style := Badge_Neutral)
   is
      dark : constant Boolean := CuBit.UI.Is_Dark_Theme (colors);
      --  A flat, subtly recessed status tag — intentionally distinct from
      --  raised 3D-beveled buttons so users never mistake status metadata
      --  for a clickable control.
      TINT_PERCENT : constant := 14;
      function Tint (Base, Toward : CuBit.UI.Color) return CuBit.UI.Color is
         Result : CuBit.UI.Color := 0;
      begin
         for Shift in 0 .. 2 loop
            declare
               Bits : constant Natural := 8 * Shift;
               B : constant Natural := Natural (Interfaces.Shift_Right (Base, Bits) and 16#FF#);
               T : constant Natural := Natural (Interfaces.Shift_Right (Toward, Bits) and 16#FF#);
            begin
               Result := Result or Interfaces.Shift_Left
                 (CuBit.UI.Color ((B * (100 - TINT_PERCENT) + T * TINT_PERCENT) / 100), Bits);
            end;
         end loop;
         return Result;
      end Tint;
      fill : CuBit.UI.Color := colors.panel;
      edge : CuBit.UI.Color := colors.edge;
      fg   : CuBit.UI.Color := colors.muted;
      inner : constant CuBit.UI.Rect :=
        (if bounds.w > 2 and then bounds.h > 2
         then (bounds.x + 1, bounds.y + 1, bounds.w - 2, bounds.h - 2)
         else bounds);
      tc : constant CuBit.UI.Canvas := CuBit.UI.With_Clip (c, inner);
      shown : constant String :=
        CuBit.UI.Fit_UI_Text (label, (if bounds.w > 12 then bounds.w - 12 else 0));
      textW : constant Natural := CuBit.UI.UI_Text_Width (shown);
      textX : constant Natural :=
        bounds.x + (if bounds.w > textW then (bounds.w - textW) / 2 else 4);
      textY : constant Natural := CuBit.UI.Center_Text_Y (bounds);
   begin
      if CuBit.UI.Is_Empty (bounds) then
         return;
      end if;

      case style is
         when Badge_Neutral =>
            fill := CuBit.UI.Blend (colors.shadow, colors.panel, (if dark then 28 else 14));
            edge := CuBit.UI.Blend (colors.edge, colors.panel, 110);
            fg   := colors.muted;
         when Badge_Good =>
            fill := Tint (colors.panel, colors.good);
            edge := CuBit.UI.Blend (colors.good, colors.panel, 130);
            fg   := (if dark then colors.text else CuBit.UI.Blend (colors.good, colors.text, 160));
         when Badge_Danger =>
            fill := Tint (colors.panel, colors.danger);
            edge := CuBit.UI.Blend (colors.danger, colors.panel, 130);
            fg   := (if dark then colors.text else CuBit.UI.Blend (colors.danger, colors.text, 160));
      end case;

      CuBit.UI.Fill_Rect (c, bounds, fill);
      CuBit.UI.Stroke_Rect (c, bounds, edge, edge);
      CuBit.UI.Draw_UI_Text_Transparent (tc, textX, textY, shown, fg);
   end Badge;

   function Metadata_Width
      (label    : String;
       with_dot : Boolean := False) return Natural
   is
      (CuBit.UI.UI_Text_Width (label) + (if with_dot then 14 else 4));

   procedure Metadata_Item
      (c         : CuBit.UI.Canvas;
       bounds    : CuBit.UI.Rect;
       colors    : CuBit.UI.Theme;
       label     : String;
       dot_color : CuBit.UI.Color := 0;
       with_dot  : Boolean := False;
       muted     : Boolean := True)
   is
      fg     : constant CuBit.UI.Color := (if muted then colors.muted else colors.text);
      textX  : Natural := bounds.x + 2;
      textW  : Natural;
      textY  : constant Natural := CuBit.UI.Center_Text_Y (bounds);
      dotY   : Natural;
      tc     : constant CuBit.UI.Canvas := CuBit.UI.With_Clip (c, bounds);
   begin
      if CuBit.UI.Is_Empty (bounds) then
         return;
      end if;
      if with_dot and then bounds.w >= 10 and then bounds.h >= 8 then
         dotY := bounds.y + (bounds.h - 6) / 2;
         CuBit.UI.Fill_Rect (tc, (bounds.x + 2, dotY, 6, 6), dot_color);
         CuBit.UI.Stroke_Rect
           (tc, (bounds.x + 2, dotY, 6, 6), colors.shadow, colors.shadow);
         textX := bounds.x + 12;
      end if;
      textW := CuBit.UI.Sub_Clamp (bounds.x + bounds.w, textX);
      if textW > 0 then
         CuBit.UI.Draw_UI_Text_Transparent
           (tc, textX, textY, CuBit.UI.Fit_UI_Text (label, textW), fg);
      end if;
   end Metadata_Item;

   --  Room for keys like "Inventory source" before the value column.
   KEY_COLUMN_WIDTH : constant := 9 * CuBit.UI_Metrics.Base_Em;
   procedure Key_Value
      (c : CuBit.UI.Canvas;
       bounds : CuBit.UI.Rect;
       colors : CuBit.UI.Theme;
       key : String;
       value : String;
       mutedValue : Boolean := False)
   is
      keyW : constant Natural := Natural'Min (KEY_COLUMN_WIDTH, bounds.w / 2);
      valueX : constant Natural := bounds.x + keyW + 8;
      valueW : constant Natural :=
        (if bounds.x + bounds.w > valueX then bounds.x + bounds.w - valueX else 0);
      fgValue : constant CuBit.UI.Color :=
         (if mutedValue then colors.muted else colors.text);
      y : constant Natural := CuBit.UI.Center_Text_Y (bounds);
   begin
      if CuBit.UI.Is_Empty (bounds) then
         return;
      end if;

      CuBit.UI.Draw_UI_Text_Transparent
        (CuBit.UI.With_Clip (c, (bounds.x, bounds.y, keyW, bounds.h)),
         bounds.x, y, CuBit.UI.Fit_UI_Text (key, keyW), colors.muted);
      if valueW > 0 then
         CuBit.UI.Draw_UI_Text_Transparent
           (CuBit.UI.With_Clip (c, (valueX, bounds.y, valueW, bounds.h)),
            valueX, y, CuBit.UI.Fit_UI_Text (value, valueW), fgValue);
      end if;
   end Key_Value;

   procedure Toolbar
      (c : CuBit.UI.Canvas;
       bounds : CuBit.UI.Rect;
       colors : CuBit.UI.Theme)
   is
      dark : constant Boolean := CuBit.UI.Is_Dark_Theme (colors);
      topCol : constant CuBit.UI.Color :=
        CuBit.UI.Blend (colors.highlight, colors.face, (if dark then 22 else 110));
      botCol : constant CuBit.UI.Color :=
        CuBit.UI.Blend (colors.panel, colors.face, (if dark then 90 else 75));
      hiLine : constant CuBit.UI.Color :=
        CuBit.UI.Blend (colors.highlight, topCol, (if dark then 42 else 165));
   begin
      if CuBit.UI.Is_Empty (bounds) then
         return;
      end if;
      CuBit.UI.Fill_Vertical_Gradient (c, bounds, topCol, botCol);
      if bounds.h > 2 then
         CuBit.UI.Fill_Rect (c, (bounds.x, bounds.y, bounds.w, 1), hiLine);
      end if;
      if bounds.h > 0 then
         CuBit.UI.Fill_Rect
           (c, (x => bounds.x, y => bounds.y + bounds.h - 1,
                w => bounds.w, h => 1), colors.shadow);
      end if;
   end Toolbar;

   procedure Toolbar_Button
      (c : CuBit.UI.Canvas;
       bounds : CuBit.UI.Rect;
       colors : CuBit.UI.Theme;
       icon : Toolbar_Icon;
       enabled : Boolean := True;
       pressed : Boolean := False)
   is
      Style : constant CuBit.UI.Button_Style :=
        (if not enabled then CuBit.UI.Button_Disabled
         elsif pressed then CuBit.UI.Button_Pressed
         else CuBit.UI.Button_Normal);
      Content : constant CuBit.UI.Rect := Inner_Rect (bounds, 2, 2, 2, 2);
      Icon_Canvas : constant CuBit.UI.Canvas := CuBit.UI.With_Clip (c, Content);
      Offset : constant Natural := 0;
      X : constant Natural := Content.x +
        Natural'Max (0, Integer (Content.w) - Bluecurve.Icon_Size) / 2 + Offset;
      Y : constant Natural := Content.y +
        Natural'Max (0, Integer (Content.h) - Bluecurve.Icon_Size) / 2 + Offset;
   begin
      CuBit.UI.Draw_Button (c, bounds, colors, Style, "");
      Draw_Stock_Icon (Icon_Canvas, X, Y, icon, enabled);
   end Toolbar_Button;

   --  Drawn 1:1 from the export nearest the canvas's density, never
   --  resampled (Icon_Edge_Choice, as CuBit.UI.Icons): a 16-pixel icon at
   --  125% stays the crisp 16-pixel artwork, not a stretched copy.
   Stock_Small_Edge : constant := 16;
   Stock_Large_Edge : constant := 32;
   Stock_Edges : constant Icon_Edge_Choice.Edge_List := [Stock_Small_Edge, Stock_Large_Edge];
   pragma Compile_Time_Error
     (Bluecurve.Icon_Size /= STOCK_ICON_SIZE or else Bluecurve.Pixels_16 (Open_Document)'Length (1) /= Stock_Small_Edge
      or else Bluecurve.Pixels_32 (Open_Document)'Length (1) /= Stock_Large_Edge,
      "the stock atlas holds the 16- and 32-pixel exports");

   procedure Draw_Stock_Icon
     (c : CuBit.UI.Canvas; x, y : Natural; icon : Toolbar_Icon;
      enabled : Boolean := True) is
   begin
      if c.densityNumerator = c.densityDenominator then
         CuBit.UI.Draw_Bitmap (c, x, y, Bluecurve.Pixels_16 (icon), enabled);
      elsif Stock_Edges (Icon_Edge_Choice.Nearest
                           (Stock_Edges, STOCK_ICON_SIZE, c.densityNumerator, c.densityDenominator)) =
            Stock_Large_Edge
      then
         CuBit.UI.Draw_Bitmap_Native
           (c, (x, y, STOCK_ICON_SIZE, STOCK_ICON_SIZE), Bluecurve.Pixels_32 (icon), enabled);
      else
         CuBit.UI.Draw_Bitmap_Native
           (c, (x, y, STOCK_ICON_SIZE, STOCK_ICON_SIZE), Bluecurve.Pixels_16 (icon), enabled);
      end if;
   end Draw_Stock_Icon;

   procedure Toolbar_Separator
      (c : CuBit.UI.Canvas;
       bounds : CuBit.UI.Rect;
       colors : CuBit.UI.Theme)
   is
      Middle : constant Natural := bounds.x + bounds.w / 2;
   begin
      if bounds.w > 0 and then bounds.h > 8 then
         CuBit.UI.Fill_Rect
           (c, (x => Middle, y => bounds.y + 4, w => 1, h => bounds.h - 8),
            colors.shadow);
         if Middle + 1 < bounds.x + bounds.w then
            CuBit.UI.Fill_Rect
              (c, (x => Middle + 1, y => bounds.y + 4,
                   w => 1, h => bounds.h - 8), colors.edge);
         end if;
      end if;
   end Toolbar_Separator;

   procedure Metric_Card
      (c : CuBit.UI.Canvas;
       bounds : CuBit.UI.Rect;
       colors : CuBit.UI.Theme;
       title : String;
       value : Natural)
   is
      content : CuBit.UI.Rect;
   begin
      Panel (c, bounds, colors, content, DEFAULT_PADDING);
      Label
        (c, (x => content.x, y => content.y,
             w => content.w, h => CuBit.UI.UI_Text_Height),
         colors, title, muted => True);
      CuBit.UI.Draw_Natural_Value
        (c, (x => content.x, y => content.y + 24,
             w => content.w, h => CuBit.UI.UI_Text_Height),
         colors, value);
   end Metric_Card;

   procedure Split_Pane
      (c : CuBit.UI.Canvas;
       st : in out CuBit.UI.State.UI_State;
       controls : in out CuBit.UI.Controls.Control_Map;
       id : CuBit.UI.Controls.Control_ID;
       bounds : CuBit.UI.Rect;
       damage : CuBit.UI.Rect;
       colors : CuBit.UI.Theme;
       vertical : Boolean;
       position : in out Natural;
       first : out CuBit.UI.Rect;
       second : out CuBit.UI.Rect;
       splitterSize : Natural := 6;
       minFirst : Natural := 96;
       minSecond : Natural := 96;
       retainedInput : Boolean := False)
   is
      usable : Natural;
      maxPos : Natural;
      split : CuBit.UI.Rect := (others => 0);
      result : CuBit.UI.Widget_Result;
      light : CuBit.UI.Color := colors.edge;
      dark : CuBit.UI.Color := colors.shadow;
      canResize : Boolean := False;
      retainedValue : Natural;
      retainedAvailable : Boolean;

      procedure Assign_Rects is
      begin
         if vertical then
            first := (x => bounds.x, y => bounds.y,
                      w => position, h => bounds.h);
            split := (x => bounds.x + position, y => bounds.y,
                      w => splitterSize, h => bounds.h);
            second := (x => split.x + split.w, y => bounds.y,
                       w => bounds.x + bounds.w - (split.x + split.w),
                       h => bounds.h);
         else
            first := (x => bounds.x, y => bounds.y,
                      w => bounds.w, h => position);
            split := (x => bounds.x, y => bounds.y + position,
                      w => bounds.w, h => splitterSize);
            second := (x => bounds.x, y => split.y + split.h,
                       w => bounds.w,
                       h => bounds.y + bounds.h - (split.y + split.h));
         end if;
      end Assign_Rects;
   begin
      first := (others => 0);
      second := (others => 0);
      if CuBit.UI.Is_Empty (bounds) then
         return;
      end if;

      if vertical then
         usable := (if bounds.w > splitterSize then bounds.w - splitterSize
                    else 0);
      else
         usable := (if bounds.h > splitterSize then bounds.h - splitterSize
                    else 0);
      end if;

      if minFirst >= usable or else minSecond >= usable - minFirst then
         position := usable / 2;
      else
         maxPos := usable - minSecond;
         position := Clamp_Natural (position, minFirst, maxPos);
         canResize := True;
      end if;

      Assign_Rects;

      result := (others => False);
      if canResize and then retainedInput and then vertical then
         CuBit.UI.Controls.Add_Horizontal_Drag
           (controls, id, split, damage, position,
            minFirst, maxPos, bounds.x);
         CuBit.UI.Controls.Take_Value
           (controls, id, retainedValue, retainedAvailable);
         if retainedAvailable then
            position := retainedValue;
            Assign_Rects;
         end if;
         result :=
            (hot => st.pointer.enabled and then
              CuBit.UI.Point_In_Rect
                (st.pointer.x, st.pointer.y,
                 CuBit.UI.Controls.Bounds (controls, id)),
            active => CuBit.UI.Controls.Is_Active (controls, id),
            activated => False);
      elsif canResize then
         CuBit.UI.Controls.Add
           (controls, id, split, damage,
            (if vertical then CuBit.UI.Pointer_Resize_Horizontal
             else CuBit.UI.Pointer_Resize_Vertical),
            continuousAction => True);
         result := CuBit.UI.State.Button
           (st, CuBit.UI.Controls.Bounds (controls, id),
            CuBit.UI.State.Widget_ID (id));
      end if;
      if canResize and then not (retainedInput and then vertical) and then
        CuBit.UI.State.Is_Last_Widget_Captured (st)
      then
         result.active := True;
         if vertical then
            if st.pointer.x > bounds.x then
               position := Clamp_Natural (st.pointer.x - bounds.x,
                                          minFirst,
                                          usable - minSecond);
            end if;
         else
            if st.pointer.y > bounds.y then
               position := Clamp_Natural (st.pointer.y - bounds.y,
                                          minFirst,
                                          usable - minSecond);
            end if;
         end if;
         Assign_Rects;
      end if;

      if canResize and then result.active then
         light := colors.shadow;
         dark := colors.edge;
      elsif result.hot then
         light := colors.accent;
         dark := colors.shadow;
      end if;

      CuBit.UI.Fill_Rect (c, split, colors.panel);
      CuBit.UI.Stroke_Rect (c, split, light, dark);
   end Split_Pane;

   procedure Scroll_Area
      (c : CuBit.UI.Canvas;
       st : in out CuBit.UI.State.UI_State;
       controls : in out CuBit.UI.Controls.Control_Map;
       id : CuBit.UI.Controls.Control_ID;
       bounds : CuBit.UI.Rect;
       damage : CuBit.UI.Rect;
       colors : CuBit.UI.Theme;
       contentHeight : Natural;
       scrollY : in out Natural;
       viewport : out CuBit.UI.Rect;
       contentOriginY : out Natural;
       padding : Natural := 4)
   is
      scrollBar : CuBit.UI.Rect := (others => 0);
      maxScroll : Natural := 0;
      result : CuBit.UI.Widget_Result;
   begin
      CuBit.UI.Draw_Table_Viewport (Parent_Canvas (c, damage), bounds, colors);
      declare
         inset : constant Natural := Natural'Max (2, padding);
      begin
         viewport := Inner_Rect (bounds, inset, inset, inset, inset);
      end;
      if viewport.w > 18 then
         viewport.w := viewport.w - 18;
         scrollBar :=
           (x => viewport.x + viewport.w + 4,
            y => viewport.y,
            w => 14,
            h => viewport.h);
      end if;

      if contentHeight > viewport.h then
         maxScroll := contentHeight - viewport.h;
      end if;
      if scrollY > maxScroll then
         scrollY := maxScroll;
      end if;

      Vertical_Scrollbar
        (c, st, controls, id, scrollBar, damage, colors,
         0,
         (if contentHeight > 0 then contentHeight - 1 else 0),
         scrollY, result,
         pageSize => Positive'Max (1, viewport.h),
         wheelArea => bounds, wheelStep => WHEEL_STEP * CuBit.UI_Metrics.Line_Height);

      contentOriginY := viewport.y;
      if scrollY < contentOriginY then
         contentOriginY := contentOriginY - scrollY;
      else
         contentOriginY := 0;
      end if;
   end Scroll_Area;

   function Button_Width (label : String; hint : CuBit.Keys.Chord := CuBit.Keys.No_Chord) return Natural is
     (2 * CuBit.UI.BUTTON_TEXT_INSET + CuBit.UI.UI_Text_Width (label)
      + (if CuBit.Keys.Is_Chord (CuBit.UI.Keycaps.Persistent (hint)) then HINT_GAP + CuBit.UI.Keycaps.Width (hint)
         else 0));

   procedure Button
      (c : CuBit.UI.Canvas;
       st : in out CuBit.UI.State.UI_State;
       controls : in out CuBit.UI.Controls.Control_Map;
       id : CuBit.UI.Controls.Control_ID;
       bounds : CuBit.UI.Rect;
       damage : CuBit.UI.Rect;
       colors : CuBit.UI.Theme;
       label : String;
       result : out CuBit.UI.Widget_Result;
       retainedInput : Boolean := False;
       quiet : Boolean := False;
       hint : CuBit.Keys.Chord := CuBit.Keys.No_Chord;
       shade : CuBit.UI.Keycaps.Tone := CuBit.UI.Keycaps.Neutral;
       selected : Boolean := False)
   is
      style : CuBit.UI.Button_Style;
      pc : constant CuBit.UI.Canvas := Parent_Canvas (c, damage);
   begin
      if retainedInput then
         CuBit.UI.Controls.Add_Button (controls, id, CuBit.UI.Input_Rect (pc, bounds), damage);
         result :=
           (hot => st.pointer.enabled and then
              CuBit.UI.Point_In_Rect
                (st.pointer.x, st.pointer.y,
                 CuBit.UI.Controls.Bounds (controls, id)),
            active => CuBit.UI.Controls.Is_Active (controls, id) and then
              st.pointer.enabled and then
              CuBit.UI.Point_In_Rect
                (st.pointer.x, st.pointer.y,
                 CuBit.UI.Controls.Bounds (controls, id)),
            activated => False);
      else
         CuBit.UI.Controls.Add (controls, id, CuBit.UI.Input_Rect (pc, bounds), damage);
         result := CuBit.UI.State.Button
           (st, CuBit.UI.Controls.Bounds (controls, id),
            CuBit.UI.State.Widget_ID (id));
         if result.activated then
            CuBit.UI.State.Request_Followup_Render (st);
         end if;
      end if;
      style :=
         (if result.active then CuBit.UI.Button_Pressed
          elsif selected then CuBit.UI.Button_Active
          elsif result.hot then CuBit.UI.Button_Hot
          else CuBit.UI.Button_Normal);
      if quiet and then not selected and then not result.hot and then not result.active then
         CuBit.UI.Draw_UI_Text
           (CuBit.UI.With_Clip (pc, bounds),
            bounds.x + (bounds.w - Natural'Min
              (bounds.w, CuBit.UI.UI_Text_Width (label))) / 2,
            CuBit.UI.Center_Text_Y (bounds),
            label, colors.muted, colors.face);
      elsif CuBit.Keys.Is_Chord (CuBit.UI.Keycaps.Persistent (hint)) then
         --  The label and its keycaps, centred together.
         declare
            capW : constant Natural := CuBit.UI.Keycaps.Width (hint);
            textW : constant Natural := CuBit.UI.UI_Text_Width (label);
            groupW : constant Natural := textW + HINT_GAP + capW;
            x : constant Natural := bounds.x + (if bounds.w > groupW then (bounds.w - groupW) / 2 else 0);
            clipped : constant CuBit.UI.Canvas := CuBit.UI.With_Clip (pc, bounds);
         begin
            CuBit.UI.Draw_Button_Frame (pc, bounds, colors, style);
            CuBit.UI.Draw_UI_Text_Transparent
              (clipped, x, CuBit.UI.Center_Text_Y (bounds), label,
               (if selected then colors.selectionText else colors.text));
            CuBit.UI.Keycaps.Draw
              (clipped, x + textW + HINT_GAP,
               bounds.y + (bounds.h - Natural'Min (bounds.h, CuBit.UI.Keycaps.Height)) / 2, hint, colors, shade);
         end;
      else
         CuBit.UI.Draw_Button (pc, bounds, colors, style, label);
      end if;
      CuBit.UI.Controls.Set_Shortcut (controls, id, hint);
      CuBit.UI.Controls.Record_Semantic
        (controls, id, CuBit.UI.Accessibility.Role_Button, bounds, label,
         state => (Focused  => not retainedInput and then CuBit.UI.State.Is_Last_Widget_Focused (st),
                   Selected => selected,
                   others   => False),
         shortcut => hint);

      --  Retained buttons do not participate in the legacy per-frame
      --  last-widget focus protocol. A fresh UI_State has both keyboardItem
      --  and lastWidget set to NO_ITEM, which otherwise leaves a misleading
      --  focus outline around every retained button.
      if not retainedInput and then
        CuBit.UI.State.Is_Last_Widget_Focused (st)
      then
         CuBit.UI.Stroke_Rect
           (pc, CuBit.UI.Inflate_Rect (bounds, 1),
            colors.accent,
            colors.accent);
      end if;
   end Button;

   function Toggle_Button_Width (label : String) return Natural is
      (Natural'Max (36, CuBit.UI.UI_Text_Width (label) + 26));

   procedure Toggle_Button
      (c        : CuBit.UI.Canvas;
       st       : in out CuBit.UI.State.UI_State;
       controls : in out CuBit.UI.Controls.Control_Map;
       id       : CuBit.UI.Controls.Control_ID;
       bounds   : CuBit.UI.Rect;
       damage   : CuBit.UI.Rect;
       colors   : CuBit.UI.Theme;
       label    : String;
       active   : Boolean;
       result   : out CuBit.UI.Widget_Result;
       hint     : CuBit.Keys.Chord := CuBit.Keys.No_Chord;
       retainedInput : Boolean := False)
   is
      pc    : constant CuBit.UI.Canvas := Parent_Canvas (c, damage);
      style : CuBit.UI.Button_Style;
      ledY  : Natural;
      ledC  : constant CuBit.UI.Color :=
        (if active then colors.good
         else CuBit.UI.Blend (colors.shadow, colors.panel, 160));
      tx    : Natural;
      tw    : Natural;
      ty    : constant Natural := CuBit.UI.Center_Text_Y (bounds);
      clip  : constant CuBit.UI.Canvas := CuBit.UI.With_Clip (pc, bounds);
   begin
      if CuBit.UI.Is_Empty (bounds) then
         result := (others => False);
         return;
      end if;
      if retainedInput then
         CuBit.UI.Controls.Add_Button (controls, id, CuBit.UI.Input_Rect (pc, bounds), damage);
         result :=
           (hot => st.pointer.enabled and then
              CuBit.UI.Point_In_Rect
                (st.pointer.x, st.pointer.y,
                 CuBit.UI.Controls.Bounds (controls, id)),
            active => CuBit.UI.Controls.Is_Active (controls, id) and then
              st.pointer.enabled and then
              CuBit.UI.Point_In_Rect
                (st.pointer.x, st.pointer.y,
                 CuBit.UI.Controls.Bounds (controls, id)),
            activated => False);
      else
         CuBit.UI.Controls.Add (controls, id, CuBit.UI.Input_Rect (pc, bounds), damage);
         result := CuBit.UI.State.Button
           (st, CuBit.UI.Controls.Bounds (controls, id),
            CuBit.UI.State.Widget_ID (id));
         if result.activated then
            CuBit.UI.State.Request_Followup_Render (st);
         end if;
      end if;
      style :=
        (if result.active then CuBit.UI.Button_Pressed
         elsif result.hot then CuBit.UI.Button_Hot
         else CuBit.UI.Button_Normal);
      CuBit.UI.Draw_Button_Frame (pc, bounds, colors, style);
      if bounds.w >= 16 and then bounds.h >= 10 then
         ledY := bounds.y + (bounds.h - 6) / 2;
         CuBit.UI.Fill_Rect (clip, (bounds.x + 7, ledY, 6, 6), ledC);
         CuBit.UI.Stroke_Rect
           (clip, (bounds.x + 7, ledY, 6, 6),
            (if active then colors.good else colors.shadow), colors.shadow);
         tx := bounds.x + 17;
      else
         tx := bounds.x + 4;
      end if;
      tw := CuBit.UI.Sub_Clamp (bounds.x + bounds.w, tx + 4);
      if tw > 0 then
         CuBit.UI.Draw_UI_Text_Transparent
           (clip, tx, ty, CuBit.UI.Fit_UI_Text (label, tw),
            (if active then colors.text else colors.muted));
      end if;
      CuBit.UI.Controls.Set_Shortcut (controls, id, hint);
      CuBit.UI.Controls.Record_Semantic
        (controls, id, CuBit.UI.Accessibility.Role_Button, bounds, label,
         state => (Checked => active,
                   Focused => not retainedInput and then CuBit.UI.State.Is_Last_Widget_Focused (st),
                   others  => False),
         shortcut => hint);
      if not retainedInput and then CuBit.UI.State.Is_Last_Widget_Focused (st) then
         CuBit.UI.Stroke_Rect
           (pc, CuBit.UI.Inflate_Rect (bounds, 1), colors.accent, colors.accent);
      end if;
   end Toggle_Button;

   procedure Navigation_Button
      (c : CuBit.UI.Canvas;
       st : in out CuBit.UI.State.UI_State;
       controls : in out CuBit.UI.Controls.Control_Map;
       id : CuBit.UI.Controls.Control_ID;
       bounds, damage : CuBit.UI.Rect;
       colors : CuBit.UI.Theme;
       icon : Navigation_Icon;
       caption : String;
       enabled : Boolean;
       result : out CuBit.UI.Widget_Result)
   is
      pc : constant CuBit.UI.Canvas := CuBit.UI.With_Clip
        (Parent_Canvas (c, damage), bounds);
      fg : constant CuBit.UI.Color :=
        (if enabled then colors.text else colors.muted);
      x, y, offset : Natural;
   begin
      result := (others => False);
      if enabled then
         Button (pc, st, controls, id, bounds, damage, colors, "", result,
           retainedInput => True);
      else
         CuBit.UI.Draw_Button (pc, bounds, colors,
           CuBit.UI.Button_Disabled, "");
      end if;
      if bounds.w < 20 or else bounds.h < 12 then return; end if;
      offset := 0;
      x := bounds.x + (if caption'Length = 0 then (bounds.w - 10) / 2 else 7) + offset;
      y := bounds.y + (bounds.h - 10) / 2 + offset;
      if icon = Navigate_Reload then
         -- Open clockwise ring, drawn with the same two-pixel stroke as arrows.
         CuBit.UI.Fill_Rect (pc, (x + 2, y, 6, 2), fg);
         CuBit.UI.Fill_Rect (pc, (x, y + 2, 2, 6), fg);
         CuBit.UI.Fill_Rect (pc, (x + 2, y + 8, 6, 2), fg);
         CuBit.UI.Fill_Rect (pc, (x + 8, y + 6, 2, 2), fg);
         CuBit.UI.Fill_Rect (pc, (x + 8, y, 2, 5), fg);
         CuBit.UI.Fill_Rect (pc, (x + 5, y + 3, 5, 2), fg);
      else
      CuBit.UI.Fill_Rect (pc, (x, y + 4, 10, 2), fg);
      for step in 0 .. 4 loop
         CuBit.UI.Fill_Rect
           (pc, (x + (if icon = Navigate_Back then step else 8 - step),
                 y + 4 - step, 2, 2), fg);
         CuBit.UI.Fill_Rect
           (pc, (x + (if icon = Navigate_Back then step else 8 - step),
                 y + 4 + step, 2, 2), fg);
      end loop;
      end if;
      if caption'Length > 0 and then bounds.w > 26 then
         CuBit.UI.Draw_UI_Text_Transparent
           (CuBit.UI.With_Clip
              (pc, (bounds.x + 22, bounds.y, bounds.w - 25, bounds.h)),
            bounds.x + 22 + offset,
            bounds.y + (bounds.h - Natural'Min
              (bounds.h, CuBit.UI.UI_Text_Height)) / 2 + offset,
            CuBit.UI.Fit_UI_Text (caption, bounds.w - 25), fg);
      end if;
   end Navigation_Button;

   procedure Disabled_Button
      (c : CuBit.UI.Canvas;
       bounds : CuBit.UI.Rect;
       colors : CuBit.UI.Theme;
       label : String)
   is
   begin
      CuBit.UI.Draw_Button
        (c, bounds, colors, CuBit.UI.Button_Disabled, label);
   end Disabled_Button;

   procedure Checkbox
      (c : CuBit.UI.Canvas;
       st : in out CuBit.UI.State.UI_State;
       controls : in out CuBit.UI.Controls.Control_Map;
       id : CuBit.UI.Controls.Control_ID;
       bounds : CuBit.UI.Rect;
       damage : CuBit.UI.Rect;
       colors : CuBit.UI.Theme;
       checked : in out Boolean;
       result : out CuBit.UI.Widget_Result;
       enabled : Boolean := True;
       label : String := "";
       retainedInput : Boolean := False)
   is
      pc : constant CuBit.UI.Canvas := Parent_Canvas (c, damage);
   begin
      if not enabled then
         result := (others => False);
         CuBit.UI.Draw_Checkbox
           (pc, bounds, colors, checked, False, False, enabled => False, label => label);
         return;
      end if;
      if retainedInput then
         CuBit.UI.Controls.Add_Button (controls, id, CuBit.UI.Input_Rect (pc, bounds), damage);
         result :=
           (hot => st.pointer.enabled and then
              CuBit.UI.Point_In_Rect
                (st.pointer.x, st.pointer.y,
                 CuBit.UI.Controls.Bounds (controls, id)),
            active => CuBit.UI.Controls.Is_Active (controls, id) and then
              st.pointer.enabled and then
              CuBit.UI.Point_In_Rect
                (st.pointer.x, st.pointer.y,
                 CuBit.UI.Controls.Bounds (controls, id)),
            activated => False);
      else
         CuBit.UI.Controls.Add (controls, id, bounds, damage);
         result := CuBit.UI.State.Checkbox
           (st, CuBit.UI.Controls.Bounds (controls, id), checked,
            CuBit.UI.State.Widget_ID (id));
         if result.activated then
            CuBit.UI.State.Request_Followup_Render (st);
         end if;
      end if;
      CuBit.UI.Draw_Checkbox
        (pc, bounds, colors, checked, result.hot, result.active, enabled => True, label => label);
      CuBit.UI.Controls.Record_Semantic
        (controls, id, CuBit.UI.Accessibility.Role_Checkbox, bounds, label,
         state => (Checked => checked,
                   Focused => not retainedInput and then CuBit.UI.State.Is_Last_Widget_Focused (st),
                   others  => False));
   end Checkbox;

   procedure Segmented_Control
      (c : CuBit.UI.Canvas;
       st : in out CuBit.UI.State.UI_State;
       controls : in out CuBit.UI.Controls.Control_Map;
       firstID : CuBit.UI.Controls.Control_ID;
       bounds : CuBit.UI.Rect;
       damage : CuBit.UI.Rect;
       colors : CuBit.UI.Theme;
       labels : Tab_Title_List;
       selectedIndex : in out Natural;
       changed : out Boolean;
       enabled : Boolean := True;
       retainedInput : Boolean := False)
   is
      pc : constant CuBit.UI.Canvas := Parent_Canvas (c, damage);
      count : constant Natural := labels'Length;
      segW : Natural;
      remW : Natural;
      x : Natural := bounds.x;
      res : CuBit.UI.Widget_Result;
      curSel : Natural := selectedIndex;
   begin
      changed := False;
      if count = 0 or else CuBit.UI.Is_Empty (bounds) then
         return;
      end if;
      if curSel >= count then
         curSel := 0;
         if not retainedInput then
            selectedIndex := 0;
         end if;
      end if;
      segW := bounds.w / count;
      remW := bounds.w mod count;
      for i in labels'Range loop
         declare
            idx : constant Natural := i - labels'First;
            w : constant Natural := segW + (if idx < remW then 1 else 0);
            segRect : constant CuBit.UI.Rect := (x, bounds.y, w, bounds.h);
            segID : constant CuBit.UI.Controls.Control_ID := firstID + idx;
            caption : constant String := (if labels (i) = null then "" else labels (i).all);
         begin
            if enabled then
               if retainedInput then
                  CuBit.UI.Controls.Add_Button
                    (controls, segID, CuBit.UI.Input_Rect (pc, segRect), damage);
                  res :=
                    (hot => st.pointer.enabled and then
                       CuBit.UI.Point_In_Rect
                         (st.pointer.x, st.pointer.y,
                          CuBit.UI.Controls.Bounds (controls, segID)),
                     active => CuBit.UI.Controls.Is_Active (controls, segID) and then
                       st.pointer.enabled and then
                       CuBit.UI.Point_In_Rect
                         (st.pointer.x, st.pointer.y,
                          CuBit.UI.Controls.Bounds (controls, segID)),
                     activated => False);
               else
                  CuBit.UI.Controls.Add (controls, segID, segRect, damage);
                  res := CuBit.UI.State.Button
                    (st, CuBit.UI.Controls.Bounds (controls, segID),
                     CuBit.UI.State.Widget_ID (segID));
                  if res.activated and then curSel /= idx then
                     curSel := idx;
                     selectedIndex := idx;
                     changed := True;
                     CuBit.UI.State.Request_Followup_Render (st);
                  end if;
               end if;
            else
               res := (others => False);
            end if;
            CuBit.UI.Draw_Segment
              (pc, segRect, colors, caption,
               selected => curSel = idx,
               hot => res.hot, active => res.active,
               isFirst => idx = 0, isLast => idx = count - 1,
               enabled => enabled);
            CuBit.UI.Controls.Record_Semantic
              (controls, segID, CuBit.UI.Accessibility.Role_Radio, segRect, caption,
               state => (Selected => curSel = idx,
                         Checked  => curSel = idx,
                         Disabled => not enabled,
                         others   => False));
            x := x + w;
         end;
      end loop;
   end Segmented_Control;

   procedure Radio_Button
      (c : CuBit.UI.Canvas;
       st : in out CuBit.UI.State.UI_State;
       controls : in out CuBit.UI.Controls.Control_Map;
       id : CuBit.UI.Controls.Control_ID;
       bounds : CuBit.UI.Rect;
       damage : CuBit.UI.Rect;
       colors : CuBit.UI.Theme;
       label : String;
       selectedValue : Natural;
       value : in out Natural;
       result : out CuBit.UI.Widget_Result;
       enabled : Boolean := True;
       retainedInput : Boolean := False)
   is
      pc : constant CuBit.UI.Canvas := Parent_Canvas (c, damage);
   begin
      if not enabled then
         result := (others => False);
         CuBit.UI.Draw_Radio_Button
           (pc, bounds, colors, value = selectedValue, False, False, label, enabled => False);
         return;
      end if;
      if retainedInput then
         CuBit.UI.Controls.Add_Button (controls, id, CuBit.UI.Input_Rect (pc, bounds), damage);
         result :=
           (hot => st.pointer.enabled and then
              CuBit.UI.Point_In_Rect
                (st.pointer.x, st.pointer.y,
                 CuBit.UI.Controls.Bounds (controls, id)),
            active => CuBit.UI.Controls.Is_Active (controls, id) and then
              st.pointer.enabled and then
              CuBit.UI.Point_In_Rect
                (st.pointer.x, st.pointer.y,
                 CuBit.UI.Controls.Bounds (controls, id)),
            activated => False);
      else
         CuBit.UI.Controls.Add (controls, id, bounds, damage);
         result := CuBit.UI.State.Button
           (st, CuBit.UI.Controls.Bounds (controls, id),
            CuBit.UI.State.Widget_ID (id));
         if result.activated then
            CuBit.UI.State.Request_Followup_Render (st);
         end if;
         if result.activated and then value /= selectedValue then
            value := selectedValue;
            CuBit.UI.State.Request_Followup_Render (st);
         end if;
      end if;
      CuBit.UI.Draw_Radio_Button
        (pc, bounds, colors, value = selectedValue,
         result.hot, result.active, label, enabled => True);
      CuBit.UI.Controls.Record_Semantic
        (controls, id, CuBit.UI.Accessibility.Role_Radio, bounds, label,
         state => (Checked  => value = selectedValue,
                   Selected => value = selectedValue,
                   Focused  => CuBit.UI.State.Is_Last_Widget_Focused (st),
                   others   => False));
   end Radio_Button;

   procedure List_Item
      (c : CuBit.UI.Canvas;
       st : in out CuBit.UI.State.UI_State;
       controls : in out CuBit.UI.Controls.Control_Map;
       id : CuBit.UI.Controls.Control_ID;
       bounds : CuBit.UI.Rect;
       damage : CuBit.UI.Rect;
       colors : CuBit.UI.Theme;
       label : String;
       itemIndex : Natural;
       selectedIndex : in out Natural;
       result : out CuBit.UI.Widget_Result)
   is
      pc : constant CuBit.UI.Canvas := Parent_Canvas (c, damage);
   begin
      CuBit.UI.Controls.Add (controls, id, bounds, damage);
      result := CuBit.UI.State.Button
        (st, CuBit.UI.Controls.Bounds (controls, id),
         CuBit.UI.State.Widget_ID (id));
      if result.activated then
         CuBit.UI.State.Request_Followup_Render (st);
      end if;
      if result.activated and then selectedIndex /= itemIndex then
         selectedIndex := itemIndex;
         CuBit.UI.State.Request_Followup_Render (st);
      end if;
      CuBit.UI.Draw_List_Item
        (pc, bounds, colors, selectedIndex = itemIndex, result.hot, label);
      CuBit.UI.Controls.Record_Semantic
        (controls, id, CuBit.UI.Accessibility.Role_List_Item, bounds, label,
         state => (Selected => selectedIndex = itemIndex, others => False));
   end List_Item;

   procedure Menu_Item
      (c : CuBit.UI.Canvas;
       st : in out CuBit.UI.State.UI_State;
       controls : in out CuBit.UI.Controls.Control_Map;
       id : CuBit.UI.Controls.Control_ID;
       bounds : CuBit.UI.Rect;
       damage : CuBit.UI.Rect;
       colors : CuBit.UI.Theme;
       label : String;
       enabled : Boolean;
       result : out CuBit.UI.Widget_Result)
   is
      pc : constant CuBit.UI.Canvas := Parent_Canvas (c, damage);
   begin
      if enabled then
         CuBit.UI.Controls.Add (controls, id, bounds, damage);
         result := CuBit.UI.State.Button
           (st, CuBit.UI.Controls.Bounds (controls, id),
            CuBit.UI.State.Widget_ID (id));
         if result.activated then
            CuBit.UI.State.Request_Followup_Render (st);
         end if;
      else
         result := (others => False);
      end if;
      CuBit.UI.Draw_Menu_Item
        (pc, bounds, colors, result.hot, result.active, enabled, label);
      CuBit.UI.Controls.Record_Semantic
        (controls, id, CuBit.UI.Accessibility.Role_Menu_Item, bounds, label,
         state => (Disabled => not enabled, others => False));
   end Menu_Item;

   procedure Menu_Title
      (c : CuBit.UI.Canvas;
       st : in out CuBit.UI.State.UI_State;
       controls : in out CuBit.UI.Controls.Control_Map;
       id : CuBit.UI.Controls.Control_ID;
       bounds : CuBit.UI.Rect;
       damage : CuBit.UI.Rect;
       colors : CuBit.UI.Theme;
       label : String;
       open : Boolean;
       result : out CuBit.UI.Widget_Result)
   is
      pc : constant CuBit.UI.Canvas := Parent_Canvas (c, damage);
   begin
      CuBit.UI.Controls.Add (controls, id, bounds, damage);
      result := CuBit.UI.State.Button
        (st, CuBit.UI.Controls.Bounds (controls, id),
         CuBit.UI.State.Widget_ID (id));
      if result.activated then
         CuBit.UI.State.Request_Followup_Render (st);
      end if;
      CuBit.UI.Draw_Menu_Title
        (pc, bounds, colors, result.hot, open or else result.active, label);
   end Menu_Title;

   procedure Table_Row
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
      pc : constant CuBit.UI.Canvas := Parent_Canvas (c, damage);
   begin
      CuBit.UI.Controls.Add (controls, id, bounds, damage);
      result := CuBit.UI.State.Button
        (st, CuBit.UI.Controls.Bounds (controls, id),
         CuBit.UI.State.Widget_ID (id));
      if result.activated then
         CuBit.UI.State.Request_Followup_Render (st);
      end if;
      if result.activated and then selectedIndex /= rowIndex then
         selectedIndex := rowIndex;
         CuBit.UI.State.Request_Followup_Render (st);
      end if;
      CuBit.UI.Draw_Table_Row
        (pc, bounds, colors, selectedIndex = rowIndex, result.hot, c1, c2, c3);
   end Table_Row;

   procedure Tab
      (c : CuBit.UI.Canvas;
       st : in out CuBit.UI.State.UI_State;
       controls : in out CuBit.UI.Controls.Control_Map;
       id : CuBit.UI.Controls.Control_ID;
       bounds : CuBit.UI.Rect;
       damage : CuBit.UI.Rect;
       colors : CuBit.UI.Theme;
       label : String;
       tabIndex : Natural;
       selectedIndex : in out Natural;
       result : out CuBit.UI.Widget_Result;
       orientation : CuBit.UI.Tab_Orientation := CuBit.UI.Horizontal)
   is
      pc : constant CuBit.UI.Canvas := Parent_Canvas (c, damage);
   begin
      CuBit.UI.Controls.Add (controls, id, bounds, damage);
      result := CuBit.UI.State.Button
        (st, CuBit.UI.Controls.Bounds (controls, id),
         CuBit.UI.State.Widget_ID (id));
      if result.activated then
         CuBit.UI.State.Request_Followup_Render (st);
      end if;
      if result.activated and then selectedIndex /= tabIndex then
         selectedIndex := tabIndex;
         CuBit.UI.State.Request_Followup_Render (st);
      end if;
      CuBit.UI.Draw_Tab
        (pc, bounds, colors, selectedIndex = tabIndex,
         result.hot, result.active, label, orientation);
      CuBit.UI.Controls.Record_Semantic
        (controls, id, CuBit.UI.Accessibility.Role_Tab, bounds, label,
         state => (Selected => selectedIndex = tabIndex,
                   Focused  => CuBit.UI.State.Is_Last_Widget_Focused (st),
                   others   => False));
   end Tab;

   procedure Tab
      (c : CuBit.UI.Canvas;
       st : in out CuBit.UI.State.UI_State;
       controls : in out CuBit.UI.Controls.Control_Map;
       id : CuBit.UI.Controls.Control_ID;
       bounds, damage : CuBit.UI.Rect;
       colors : CuBit.UI.Theme;
       selected : Boolean;
       content : out CuBit.UI.Canvas;
       contentColors : out CuBit.UI.Theme;
       result : out CuBit.UI.Widget_Result;
       orientation : CuBit.UI.Tab_Orientation := CuBit.UI.Horizontal;
       padding : Natural := 2)
   is
      pc : constant CuBit.UI.Canvas := Parent_Canvas (c, damage);
      visible : constant CuBit.UI.Rect := CuBit.UI.Input_Rect (pc, bounds);
   begin
      CuBit.UI.Controls.Add_Button (controls, id, visible, damage);
      result :=
        (hot => st.pointer.enabled and then
           CuBit.UI.Point_In_Rect (st.pointer.x, st.pointer.y, visible),
         active => CuBit.UI.Controls.Is_Active (controls, id) and then
           st.pointer.enabled and then
           CuBit.UI.Point_In_Rect (st.pointer.x, st.pointer.y, visible),
         activated => False);
      CuBit.UI.Draw_Tab
        (pc, bounds, colors, selected, result.hot, result.active, "",
         orientation);
      content := CuBit.UI.With_Clip
        (pc, Inner_Rect (bounds, padding, padding, padding, padding));
      contentColors := colors;
      contentColors.face :=
        (if result.active then colors.edge
         elsif selected then colors.face
         elsif result.hot then colors.edge else colors.panel);
   end Tab;

   procedure Tab_Panel
      (c : CuBit.UI.Canvas;
       st : in out CuBit.UI.State.UI_State;
       controls : in out CuBit.UI.Controls.Control_Map;
       firstID : CuBit.UI.Controls.Control_ID;
       bounds : CuBit.UI.Rect;
       damage : CuBit.UI.Rect;
       colors : CuBit.UI.Theme;
       labels : Tab_Title_List;
       selectedIndex : in out Natural;
       page : out CuBit.UI.Rect;
       changed : out Boolean;
       stripHeight : Natural := CuBit.UI_Metrics.Control_Height + 1)
   is
      padding : constant Natural := CuBit.UI_Metrics.Space_XL + CuBit.UI_Metrics.Space_M;
      stripH : constant Natural := Natural'Min (stripHeight, bounds.h);
      tabH : constant Natural :=
         (if stripH > 4 then stripH - 4 else stripH);
      tabY : constant Natural := bounds.y + (stripH - tabH);
      tabX : Natural := bounds.x + 2;
      strip : constant CuBit.UI.Rect :=
        (x => bounds.x, y => bounds.y, w => bounds.w, h => stripH);
      result : CuBit.UI.Widget_Result;
      id : CuBit.UI.Controls.Control_ID;
      index : Natural;
      tabBounds : CuBit.UI.Rect;
      tabW : Natural;
      pc : constant CuBit.UI.Canvas := Parent_Canvas (c, damage);
   begin
      changed := False;
      if labels'Length = 0 then
         selectedIndex := 0;
      elsif selectedIndex = 0 or else selectedIndex > labels'Length then
         selectedIndex := 1;
      end if;

      page := (others => 0);
      if bounds.h > stripH then
         page :=
           (x => bounds.x, y => bounds.y + stripH,
            w => bounds.w, h => bounds.h - stripH);
      end if;

      CuBit.UI.Draw_Tab_Strip (pc, strip, colors);
      CuBit.UI.Fill_Rect (pc, page, colors.face);
      CuBit.UI.Stroke_Rect (pc, page, colors.edge, colors.shadow);

      for i in labels'Range loop
         if labels (i) /= null and then tabX < bounds.x + bounds.w then
            index := Natural (i - labels'First) + 1;
            tabW := CuBit.UI.UI_Text_Width (labels (i).all) + padding;
            tabW := Natural'Min (tabW, bounds.x + bounds.w - tabX);
            tabBounds := (x => tabX, y => tabY, w => tabW, h => tabH);
            id := firstID + index - 1;

            CuBit.UI.Controls.Add (controls, id, tabBounds, damage);
            result :=
               CuBit.UI.State.Button
                 (st, CuBit.UI.Controls.Bounds (controls, id),
                  CuBit.UI.State.Widget_ID (id));
            if result.activated then
               if selectedIndex /= index then
                  selectedIndex := index;
                  changed := True;
                  CuBit.UI.State.Request_Followup_Render (st);
               end if;
            end if;
            CuBit.UI.Draw_Tab
              (pc, tabBounds, colors, selectedIndex = index,
               result.hot, result.active, labels (i).all);

            tabX := tabX + tabW;
         end if;
      end loop;
   end Tab_Panel;

   procedure Horizontal_Slider
      (c : CuBit.UI.Canvas;
       st : in out CuBit.UI.State.UI_State;
       controls : in out CuBit.UI.Controls.Control_Map;
       id : CuBit.UI.Controls.Control_ID;
       bounds : CuBit.UI.Rect;
       damage : CuBit.UI.Rect;
       colors : CuBit.UI.Theme;
       minValue, maxValue : Natural;
       value : in out Natural;
       result : out CuBit.UI.Widget_Result;
       accessibleName : String := "";
       retainedInput : Boolean := False)
   is
      fullDamage : constant CuBit.UI.Rect := CuBit.UI.Union_Rect (damage, bounds);
      pc : constant CuBit.UI.Canvas := Parent_Canvas (c, fullDamage);
   begin
      if retainedInput then
         CuBit.UI.Controls.Add_Horizontal_Slider
           (controls, id, CuBit.UI.Input_Rect (pc, bounds), fullDamage,
            value, minValue, maxValue);
         result :=
           (hot => st.pointer.enabled and then
              CuBit.UI.Point_In_Rect
                (st.pointer.x, st.pointer.y,
                 CuBit.UI.Controls.Bounds (controls, id)),
            active => CuBit.UI.Controls.Is_Active (controls, id),
            activated => False);
      else
         CuBit.UI.Controls.Add
           (controls, id, bounds, fullDamage, continuousAction => True);
         result :=
            CuBit.UI.State.Horizontal_Slider
              (st, CuBit.UI.Controls.Bounds (controls, id),
               value, minValue, maxValue,
               CuBit.UI.State.Widget_ID (id));
      end if;
      CuBit.UI.Draw_Horizontal_Slider
        (pc, bounds, colors, minValue, maxValue, value,
         result.hot, result.active);
      CuBit.UI.Controls.Record_Semantic
        (controls, id, CuBit.UI.Accessibility.Role_Slider, bounds, accessibleName,
         hasNumeric => True, numericMin => minValue, numericVal => value, numericMax => maxValue);
   end Horizontal_Slider;

   procedure Vertical_Slider
      (c : CuBit.UI.Canvas;
       st : in out CuBit.UI.State.UI_State;
       controls : in out CuBit.UI.Controls.Control_Map;
       id : CuBit.UI.Controls.Control_ID;
       bounds : CuBit.UI.Rect;
       damage : CuBit.UI.Rect;
       colors : CuBit.UI.Theme;
       minValue, maxValue : Natural;
       value : in out Natural;
       result : out CuBit.UI.Widget_Result;
       transparentBg : Boolean := False)
   is
      fullDamage : constant CuBit.UI.Rect := CuBit.UI.Union_Rect (damage, bounds);
      pc : constant CuBit.UI.Canvas := Parent_Canvas (c, fullDamage);
   begin
      CuBit.UI.Controls.Add
        (controls, id, bounds, fullDamage, continuousAction => True);
      result :=
         CuBit.UI.State.Vertical_Slider
           (st, CuBit.UI.Controls.Bounds (controls, id),
            value, minValue, maxValue,
            CuBit.UI.State.Widget_ID (id));
      CuBit.UI.Draw_Vertical_Slider
        (pc, bounds, colors, minValue, maxValue, value,
         result.hot, result.active, transparentBg => transparentBg);
      CuBit.UI.Controls.Record_Semantic
        (controls, id, CuBit.UI.Accessibility.Role_Slider, bounds, "",
         hasNumeric => True, numericMin => minValue, numericVal => value, numericMax => maxValue);
   end Vertical_Slider;

   procedure Vertical_Scrollbar
      (c : CuBit.UI.Canvas;
       st : in out CuBit.UI.State.UI_State;
       controls : in out CuBit.UI.Controls.Control_Map;
       id : CuBit.UI.Controls.Control_ID;
       bounds : CuBit.UI.Rect;
       damage : CuBit.UI.Rect;
       colors : CuBit.UI.Theme;
       minValue, maxValue : Natural;
       value : in out Natural;
       result : out CuBit.UI.Widget_Result;
       pageSize : Positive := 1;
       retainedInput : Boolean := False;
       wheelArea : CuBit.UI.Rect := (others => 0);
       wheelStep : Positive := WHEEL_STEP)
   is
      fullDamage : constant CuBit.UI.Rect := CuBit.UI.Union_Rect (damage, bounds);
      pc : constant CuBit.UI.Canvas := Parent_Canvas (c, fullDamage);
      retainedValue : Natural;
      available : Boolean;
   begin
      if retainedInput then
         CuBit.UI.Controls.Add_Vertical_Scrollbar
           (controls, id, bounds, fullDamage, value,
            minValue, maxValue, pageSize);
         if not CuBit.UI.Is_Empty (wheelArea) then
            CuBit.UI.Controls.Set_Wheel_Area (controls, id, wheelArea, wheelStep);
         end if;
         CuBit.UI.Controls.Take_Value
           (controls, id, retainedValue, available);
         if available then
            value := retainedValue;
         end if;
         result :=
           (hot => st.pointer.enabled and then
              CuBit.UI.Point_In_Rect
                (st.pointer.x, st.pointer.y,
                 CuBit.UI.Controls.Bounds (controls, id)),
            active => CuBit.UI.Controls.Is_Active (controls, id),
            activated => False);
      else
         CuBit.UI.Controls.Add
           (controls, id, bounds, damage, continuousAction => True);
         if not CuBit.UI.Is_Empty (wheelArea) then
            --  Notches the wheel routed here last frame move the value.
            CuBit.UI.Controls.Set_Wheel_Area (controls, id, wheelArea, wheelStep);
            declare
               notches : constant Integer := CuBit.UI.Controls.Take_Wheel (controls, id);
               top : constant Natural :=
                 CuBit.UI.Layout_Vertical_Scrollbar (bounds, minValue, maxValue, value, pageSize).maximumValue;
               moved : constant Long_Long_Integer :=
                 Long_Long_Integer (value) - Long_Long_Integer (notches) * Long_Long_Integer (wheelStep);
            begin
               if notches /= 0 then
                  value := Natural (Long_Long_Integer'Max (Long_Long_Integer (minValue),
                                    Long_Long_Integer'Min (Long_Long_Integer (Natural'Max (top, minValue)), moved)));
               end if;
            end;
         end if;
         result :=
            CuBit.UI.State.Vertical_Scrollbar
              (st, CuBit.UI.Controls.Bounds (controls, id),
               value, minValue, maxValue, pageSize,
               CuBit.UI.State.Widget_ID (id));
      end if;
      CuBit.UI.Draw_Vertical_Scrollbar
        (pc, bounds, colors, minValue, maxValue, value,
         result.hot, result.active, pageSize,
         (if retainedInput then
             CuBit.UI.Controls.Active_Scrollbar_Part (controls, id)
          else CuBit.UI.State.Active_Scrollbar_Part (st)));
   end Vertical_Scrollbar;

   procedure Horizontal_Scrollbar
      (c : CuBit.UI.Canvas;
       st : in out CuBit.UI.State.UI_State;
       controls : in out CuBit.UI.Controls.Control_Map;
       id : CuBit.UI.Controls.Control_ID;
       bounds : CuBit.UI.Rect;
       damage : CuBit.UI.Rect;
       colors : CuBit.UI.Theme;
       minValue, maxValue : Natural;
       value : in out Natural;
       result : out CuBit.UI.Widget_Result;
       pageSize : Positive := 1)
   is
      fullDamage : constant CuBit.UI.Rect := CuBit.UI.Union_Rect (damage, bounds);
      pc : constant CuBit.UI.Canvas := Parent_Canvas (c, fullDamage);
   begin
      CuBit.UI.Controls.Add
        (controls, id, bounds, fullDamage, continuousAction => True);
      result :=
         CuBit.UI.State.Horizontal_Scrollbar
           (st, CuBit.UI.Controls.Bounds (controls, id),
            value, minValue, maxValue, pageSize,
            CuBit.UI.State.Widget_ID (id));
      CuBit.UI.Draw_Horizontal_Scrollbar
        (pc, bounds, colors, minValue, maxValue, value,
         result.hot, result.active, pageSize,
         CuBit.UI.State.Active_Scrollbar_Part (st));
   end Horizontal_Scrollbar;

   procedure Text_Field
      (c : CuBit.UI.Canvas;
       st : in out CuBit.UI.State.UI_State;
       controls : in out CuBit.UI.Controls.Control_Map;
       id : CuBit.UI.Controls.Control_ID;
       bounds : CuBit.UI.Rect;
       damage : CuBit.UI.Rect;
       colors : CuBit.UI.Theme;
       text : String;
       result : out CuBit.UI.Widget_Result;
       accessibleName : String := "")
   is
      pc : constant CuBit.UI.Canvas := Parent_Canvas (c, damage);
   begin
      CuBit.UI.Controls.Add
        (controls, id, bounds, damage, CuBit.UI.Pointer_Text);
      result := CuBit.UI.State.Text_Field
        (st, CuBit.UI.Controls.Bounds (controls, id), text,
         CuBit.UI.State.Widget_ID (id));
      CuBit.UI.Draw_Text_Edit_Field
        (pc, bounds, colors, text,
         st.textCursor,
         st.textSelectionStart,
         st.textSelectionEnd,
         CuBit.UI.State.Is_Last_Widget_Focused (st),
         result.hot);
      declare
         Is_Focused : constant Boolean := CuBit.UI.State.Is_Last_Widget_Focused (st);
      begin
         CuBit.UI.Controls.Record_Semantic
           (controls, id, CuBit.UI.Accessibility.Role_Text_Field, bounds, accessibleName,
            value     => text,
            state     => (Focused => Is_Focused, others => False),
            inputHint => CuBit.UI.Accessibility.Hint_Plain_Text);
         if Is_Focused then
            CuBit.UI.Controls.Record_Text_Input
              (controls, id, CuBit.UI.Accessibility.Hint_Plain_Text,
               (bounds.x + 6, bounds.y + 4, 2, (if bounds.h > 8 then bounds.h - 8 else bounds.h)));
         end if;
      end;
   end Text_Field;

   procedure Spinner
      (c         : CuBit.UI.Canvas;
       st        : in out CuBit.UI.State.UI_State;
       controls  : in out CuBit.UI.Controls.Control_Map;
       baseID    : CuBit.UI.Controls.Control_ID;
       bounds    : CuBit.UI.Rect;
       damage    : CuBit.UI.Rect;
       colors    : CuBit.UI.Theme;
       valueText : String;
       step      : out Spinner_Step;
       canDown   : Boolean := True;
       canUp     : Boolean := True;
       enabled   : Boolean := True;
       accessibleName : String := "";
       retainedInput : Boolean := False)
   is
      pc      : constant CuBit.UI.Canvas := Parent_Canvas (c, damage);
      Btn_W   : constant Natural := 22;
      Val_W   : constant Natural := (if bounds.w > Btn_W + 8 then bounds.w - Btn_W else 0);
      Up_H    : constant Natural := bounds.h / 2;
      Down_H  : constant Natural := (if bounds.h > Up_H then bounds.h - Up_H else 0);
      Val_R   : constant CuBit.UI.Rect := (bounds.x, bounds.y, Val_W, bounds.h);
      Up_R    : constant CuBit.UI.Rect := (bounds.x + Val_W, bounds.y, Btn_W, Up_H);
      Down_R  : constant CuBit.UI.Rect := (bounds.x + Val_W, bounds.y + Up_H, Btn_W, Down_H);
      Up_ID   : constant CuBit.UI.Controls.Control_ID := baseID + 1;
      Down_ID : constant CuBit.UI.Controls.Control_ID := baseID;
      Up_Res  : CuBit.UI.Widget_Result := (others => False);
      Dn_Res  : CuBit.UI.Widget_Result := (others => False);
      Dark    : constant Boolean := CuBit.UI.Is_Dark_Theme (colors);
      Btn_Top : constant CuBit.UI.Color := (if Dark then 16#343F4D# else 16#F5F8FB#);
      Btn_Bot : constant CuBit.UI.Color := (if Dark then 16#262F3A# else 16#DCE3EC#);
      Btn_Hot : constant CuBit.UI.Color := (if Dark then 16#3E4C5E# else 16#FFFFFF#);
      Btn_Prs : constant CuBit.UI.Color := (if Dark then 16#202833# else 16#CFD8E3#);
      Rim_Def : constant CuBit.UI.Color := (if Dark then 16#445264# else 16#ADB8C6#);
      Hi_Line : constant CuBit.UI.Color := (if Dark then 16#455365# else 16#FFFFFF#);

      procedure Draw_Step_Cap
        (Box       : CuBit.UI.Rect;
         Up        : Boolean;
         Cap_En    : Boolean;
         Hot       : Boolean;
         Pressed   : Boolean)
      is
         CX  : constant Natural := Box.x + Box.w / 2;
         CY  : constant Natural := Box.y + Box.h / 2 + (if Pressed then 1 else 0);
         Ink : constant CuBit.UI.Color := (if Cap_En then colors.text else colors.muted);
         Rim : constant CuBit.UI.Color := (if Cap_En and then (Hot or else Pressed) then colors.accent else Rim_Def);
      begin
         if Box.w < 8 or else Box.h < 7 then
            return;
         end if;
         if not Cap_En then
            CuBit.UI.Fill_Rect (pc, Box, colors.panel);
         elsif Pressed then
            CuBit.UI.Fill_Rect (pc, Box, Btn_Prs);
         elsif Hot then
            CuBit.UI.Fill_Vertical_Gradient (pc, Box, Btn_Hot, Btn_Top);
         else
            CuBit.UI.Fill_Vertical_Gradient (pc, Box, Btn_Top, Btn_Bot);
         end if;
         CuBit.UI.Stroke_Rect (pc, Box, Rim, Rim);
         if Cap_En and then not Pressed and then Box.w > 2 and then Box.h > 2 then
            CuBit.UI.Fill_Rect (pc, (Box.x + 1, Box.y + 1, Box.w - 2, 1), Hi_Line);
         end if;
         --  Centered 5x3 directional triangle arrow
         if Up then
            CuBit.UI.Fill_Rect (pc, (CX, CY - 1, 1, 1), Ink);
            CuBit.UI.Fill_Rect (pc, (CX - 1, CY, 3, 1), Ink);
            CuBit.UI.Fill_Rect (pc, (CX - 2, CY + 1, 5, 1), Ink);
         else
            CuBit.UI.Fill_Rect (pc, (CX - 2, CY - 1, 5, 1), Ink);
            CuBit.UI.Fill_Rect (pc, (CX - 1, CY, 3, 1), Ink);
            CuBit.UI.Fill_Rect (pc, (CX, CY + 1, 1, 1), Ink);
         end if;
      end Draw_Step_Cap;
   begin
      step := Step_None;
      if Val_W = 0 or else bounds.h < 14 then
         return;
      end if;

      if enabled and then canUp then
         if retainedInput then
            CuBit.UI.Controls.Add_Button (controls, Up_ID, CuBit.UI.Input_Rect (pc, Up_R), damage);
            Up_Res :=
              (hot => st.pointer.enabled and then
                 CuBit.UI.Point_In_Rect
                   (st.pointer.x, st.pointer.y, CuBit.UI.Controls.Bounds (controls, Up_ID)),
               active => CuBit.UI.Controls.Is_Active (controls, Up_ID) and then
                 st.pointer.enabled and then
                 CuBit.UI.Point_In_Rect
                   (st.pointer.x, st.pointer.y, CuBit.UI.Controls.Bounds (controls, Up_ID)),
               activated => False);
         else
            CuBit.UI.Controls.Add (controls, Up_ID, CuBit.UI.Input_Rect (pc, Up_R), damage);
            Up_Res := CuBit.UI.State.Button
              (st, CuBit.UI.Controls.Bounds (controls, Up_ID),
               CuBit.UI.State.Widget_ID (Up_ID));
            if Up_Res.activated then
               CuBit.UI.State.Request_Followup_Render (st);
               step := Step_Up;
            end if;
         end if;
      end if;

      if enabled and then canDown then
         if retainedInput then
            CuBit.UI.Controls.Add_Button (controls, Down_ID, CuBit.UI.Input_Rect (pc, Down_R), damage);
            Dn_Res :=
              (hot => st.pointer.enabled and then
                 CuBit.UI.Point_In_Rect
                   (st.pointer.x, st.pointer.y, CuBit.UI.Controls.Bounds (controls, Down_ID)),
               active => CuBit.UI.Controls.Is_Active (controls, Down_ID) and then
                 st.pointer.enabled and then
                 CuBit.UI.Point_In_Rect
                   (st.pointer.x, st.pointer.y, CuBit.UI.Controls.Bounds (controls, Down_ID)),
               activated => False);
         else
            CuBit.UI.Controls.Add (controls, Down_ID, CuBit.UI.Input_Rect (pc, Down_R), damage);
            Dn_Res := CuBit.UI.State.Button
              (st, CuBit.UI.Controls.Bounds (controls, Down_ID),
               CuBit.UI.State.Widget_ID (Down_ID));
            if Dn_Res.activated then
               CuBit.UI.State.Request_Followup_Render (st);
               step := Step_Down;
            end if;
         end if;
      end if;

      --  Sunken value readout well
      CuBit.UI.Draw_Sunken_Box (pc, Val_R, (if enabled then colors.field else colors.panel), colors);
      declare
         Text_H : constant Natural := CuBit.UI.UI_Text_Height;
         TY     : constant Natural := Val_R.y + (if Val_R.h > Text_H then (Val_R.h - Text_H) / 2 else 0);
         Clip_R : constant CuBit.UI.Rect :=
           (Val_R.x + 6, Val_R.y + 1,
            (if Val_R.w > 12 then Val_R.w - 12 else 0),
            (if Val_R.h > 2 then Val_R.h - 2 else 0));
      begin
         if Clip_R.w > 0 and then Clip_R.h > 0 then
            CuBit.UI.Draw_UI_Text_Transparent
              (CuBit.UI.With_Clip (pc, Clip_R), Val_R.x + 8, TY, valueText,
               (if enabled then colors.text else colors.muted));
         end if;
      end;

      --  Stacked 3D-beveled up/down stepper buttons
      Draw_Step_Cap (Up_R, Up => True, Cap_En => enabled and then canUp,
                     Hot => Up_Res.hot, Pressed => Up_Res.active);
      Draw_Step_Cap (Down_R, Up => False, Cap_En => enabled and then canDown,
                     Hot => Dn_Res.hot, Pressed => Dn_Res.active);

      declare
         Base_Name : constant String :=
           (if accessibleName'Length > 0 then accessibleName else valueText);
      begin
         if enabled and then canUp then
            CuBit.UI.Controls.Record_Semantic
              (controls, Up_ID, CuBit.UI.Accessibility.Role_Button, Up_R,
               Base_Name & " (increase)", value => valueText);
         end if;
         if enabled and then canDown then
            CuBit.UI.Controls.Record_Semantic
              (controls, Down_ID, CuBit.UI.Accessibility.Role_Button, Down_R,
               Base_Name & " (decrease)", value => valueText);
         end if;
      end;
   end Spinner;
end CuBit.UI.Widgets;
