------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Tree controls with built-in selection, scrolling, disclosure/double-click
--  expand, hover tint, keyboard navigation, and accessibility semantics.
------------------------------------------------------------------------------
with CuBit.UI.Accessibility;
with CuBit.UI.Widgets;
package body CuBit.UI.Trees is
   procedure View_Frame
      (c : CuBit.UI.Canvas;
       bounds : CuBit.UI.Rect;
       colors : CuBit.UI.Theme;
       focused : Boolean;
       content : out CuBit.UI.Rect)
   is
   begin
      CuBit.UI.Fill_Rect (c, bounds, colors.field);
      CuBit.UI.Stroke_Rect (c, bounds, colors.darkShadow, colors.highlight);
      if bounds.w > 3 and then bounds.h > 3 then
         CuBit.UI.Stroke_Rect
           (c, (x => bounds.x + 1, y => bounds.y + 1,
                w => bounds.w - 2, h => bounds.h - 2),
            colors.shadow, colors.edge);
      end if;
      if focused and then bounds.w > 7 and then bounds.h > 7 then
         CuBit.UI.Stroke_Rect
           (c, (x => bounds.x + 3, y => bounds.y + 3,
                w => bounds.w - 6, h => bounds.h - 6),
            colors.accent, colors.accent);
      end if;
      if bounds.w > 8 and then bounds.h > 8 then
         content := (x => bounds.x + 4, y => bounds.y + 4,
                     w => bounds.w - 8, h => bounds.h - 8);
      else
         content := (others => 0);
      end if;
   end View_Frame;

   function Disclosure_Rect
      (Row_Bounds : CuBit.UI.Rect;
       Depth      : Natural) return CuBit.UI.Rect
   is
      Left : constant Natural := Row_Bounds.x + Depth * TREE_INDENT;
      W    : constant Natural :=
        (if Row_Bounds.x + Row_Bounds.w > Left
         then Natural'Min (18, Row_Bounds.x + Row_Bounds.w - Left)
         else 0);
   begin
      return (x => Left, y => Row_Bounds.y, w => W, h => Row_Bounds.h);
   end Disclosure_Rect;

   function In_Disclosure
      (Row_Bounds : CuBit.UI.Rect;
       Depth      : Natural;
       X          : Natural) return Boolean
   is
      R : constant CuBit.UI.Rect := Disclosure_Rect (Row_Bounds, Depth);
   begin
      return R.w > 0 and then X >= R.x and then X < R.x + R.w;
   end In_Disclosure;

   procedure Draw_Disclosure
      (c : CuBit.UI.Canvas;
       x, y : Natural;
       colors : CuBit.UI.Theme;
       expanded : Boolean)
   is
      box : constant CuBit.UI.Rect := (x => x, y => y, w => 9, h => 9);
   begin
      CuBit.UI.Fill_Rect (c, box, colors.field);
      CuBit.UI.Stroke_Rect (c, box, colors.muted, colors.muted);
      CuBit.UI.Fill_Rect
        (c, (x => x + 2, y => y + 4, w => 5, h => 1), colors.text);
      if not expanded then
         CuBit.UI.Fill_Rect
           (c, (x => x + 4, y => y + 2, w => 1, h => 5), colors.text);
      end if;
   end Draw_Disclosure;

   procedure Tree_Item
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
       depth : Natural := 0;
       expanded : Boolean := False;
       hasChildren : Boolean := False;
       icon : Icon_Catalogs.Icon_Ref := Icon_Catalogs.No_Icon;
       focused : Boolean := True;
       lastSibling : Boolean := False;
       ancestorBranches : Unsigned_64 := 0;
       result : out CuBit.UI.Widget_Result;
       retainedInput : Boolean := False;
       tips : access CuBit.UI.Tooltips.Tip_Table := null;
       Art : access Icon_Catalogs.Context := null)
   is
      dark : constant Boolean := CuBit.UI.Is_Dark_Theme (colors);
      bg : CuBit.UI.Color := colors.field;
      fg : CuBit.UI.Color := colors.text;
      indent : constant Natural := depth * TREE_INDENT;
      branchX : Natural;
      centerY : constant Natural := bounds.y + bounds.h / 2;
      iconX : Natural;
      textX : Natural;
      clipped : constant CuBit.UI.Canvas := CuBit.UI.With_Clip (c, bounds);
      isSelected : Boolean;
   begin
      if retainedInput then
         CuBit.UI.Controls.Add_Button (controls, id, bounds, damage);
         result :=
           (hot => st.pointer.enabled and then
              CuBit.UI.Point_In_Rect
                (st.pointer.x, st.pointer.y,
                 CuBit.UI.Controls.Bounds (controls, id)),
            active => CuBit.UI.Controls.Is_Active (controls, id),
            activated => False);
      else
         CuBit.UI.Controls.Add (controls, id, bounds, damage);
         result := CuBit.UI.State.Button
           (st, CuBit.UI.Controls.Bounds (controls, id),
            CuBit.UI.State.Widget_ID (id));
         if result.activated and then selectedIndex /= itemIndex then
            selectedIndex := itemIndex;
            CuBit.UI.State.Request_Followup_Render (st);
         end if;
      end if;

      isSelected := selectedIndex = itemIndex;
      if isSelected then
         if focused then
            bg := colors.selection;
            fg := colors.selectionText;
         else
            bg := colors.panel;
         end if;
      elsif result.hot then
         --  Theme-aware subtle hover tint (visible in both Light and Dark).
         bg := CuBit.UI.Blend (colors.accent, colors.field, (if dark then 38 else 24));
      end if;

      CuBit.UI.Fill_Rect (clipped, bounds, bg);

      --  Paint ancestor continuation lines first. The bit for depth N says
      --  that the branch at that depth has a following sibling.
      if depth > 0 then
         for level in 0 .. Natural'Min (depth - 1, 63) loop
            if (ancestorBranches and Shift_Left (Unsigned_64'(1), level)) /= 0
            then
               branchX := bounds.x + level * TREE_INDENT + 8;
               CuBit.UI.Fill_Rect
                 (clipped,
                  (x => branchX, y => bounds.y, w => 1, h => bounds.h),
                  colors.shadow);
            end if;
         end loop;

         branchX := bounds.x + (depth - 1) * TREE_INDENT + 8;
         CuBit.UI.Fill_Rect
           (clipped,
            (x => branchX, y => bounds.y, w => 1,
             h => (if lastSibling then bounds.h / 2 + 1 else bounds.h)),
            colors.shadow);
         CuBit.UI.Fill_Rect
           (clipped,
            (x => branchX, y => centerY, w => TREE_INDENT / 2 + 1, h => 1),
            colors.shadow);
      end if;

      if hasChildren then
         Draw_Disclosure
           (clipped, bounds.x + indent + 4, centerY - 4, colors, expanded);
      end if;

      --  Only branches reserve space for a disclosure box.
      iconX := bounds.x + indent + (if hasChildren then 17 else 4);
      textX := iconX;
      if icon /= Icon_Catalogs.No_Icon and then Art /= null
        and then Icon_Catalogs.Valid (Art.all, icon)
      then
         Icon_Catalogs.Draw_Native
           (Art.all, clipped,
            (iconX, bounds.y + (if bounds.h >= TREE_ICON_SIZE then (bounds.h - TREE_ICON_SIZE) / 2 else 0),
             TREE_ICON_SIZE, TREE_ICON_SIZE), icon);
         textX := iconX + TREE_ICON_SIZE + 4;
      end if;
      declare
         textAvailW : constant Natural :=
           (if bounds.x + bounds.w > textX + 4
            then bounds.x + bounds.w - textX - 4 else 0);
         textBox : constant CuBit.UI.Rect :=
           (x => textX, y => bounds.y, w => textAvailW, h => bounds.h);
         textY : constant Natural :=
           bounds.y +
             (if bounds.h > CuBit.UI.UI_Text_Height
              then (bounds.h - CuBit.UI.UI_Text_Height) / 2 else 0);
      begin
         CuBit.UI.Draw_UI_Text_Fitted
           (clipped, textBox, textX, textY, label, fg, bg);
         if tips /= null and then label'Length > 0
           and then CuBit.UI.UI_Text_Width (label) > textAvailW
         then
            CuBit.UI.Tooltips.Set_Region (tips.all, bounds, label);
         end if;
      end;

      CuBit.UI.Controls.Record_Semantic
        (controls, id, CuBit.UI.Accessibility.Role_Tree_Item, bounds, label,
         state =>
           (Focused  => focused and then isSelected,
            Selected => isSelected,
            Expanded => hasChildren and then expanded,
            others   => False));
   end Tree_Item;

   ---------------------------------------------------------------------------
   --  Batteries-included Tree View Controller
   ---------------------------------------------------------------------------
   procedure Begin_Tree
      (T             : in out Tree_State;
       C             : CuBit.UI.Canvas;
       St            : in out CuBit.UI.State.UI_State;
       Controls      : in out CuBit.UI.Controls.Control_Map;
       Bounds        : CuBit.UI.Rect;
       Colors        : CuBit.UI.Theme;
       Total_Rows    : Natural;
       Scroll_ID     : CuBit.UI.Controls.Control_ID;
       Wheel_Enabled : Boolean := True)
   is
      Frame      : CuBit.UI.Rect;
      Scroll_Bar : CuBit.UI.Rect := (others => 0);
      Max_S      : Natural;
      Scroll_Res : CuBit.UI.Widget_Result;
      pragma Warnings (Off, Scroll_Res);
   begin
      T.Bounds := Bounds;
      T.Total_Rows := Total_Rows;
      View_Frame (C, Bounds, Colors, T.Focused, Frame);
      if CuBit.UI.Is_Empty (Frame) then
         T.Viewport := (others => 0);
         T.Visible_Rows := 1;
         T.Scroll := 0;
         return;
      end if;

      T.Visible_Rows :=
        Positive'Max
          (1,
           Natural'Min
             (CuBit.UI.Controls.MAX_CONTROLS - 24,
              Frame.h / TREE_ROW_HEIGHT));
      Max_S := Max_Scroll (T);

      if Max_S > 0 and then Frame.w > SCROLLBAR_WIDTH + SCROLLBAR_GAP then
         T.Viewport :=
           (x => Frame.x,
            y => Frame.y,
            w => Frame.w - SCROLLBAR_WIDTH - SCROLLBAR_GAP,
            h => Frame.h);
         Scroll_Bar :=
           (x => Frame.x + Frame.w - SCROLLBAR_WIDTH,
            y => Frame.y,
            w => SCROLLBAR_WIDTH,
            h => Frame.h);
      else
         T.Viewport := Frame;
      end if;

      T.Scroll := Natural'Min (T.Scroll, Max_S);
      --  Consume any retained scrollbar drag/wheel BEFORE painting rows
      --  (preserves the hover-after-scroll consistency invariant).
      if Max_S > 0 and then not CuBit.UI.Is_Empty (Scroll_Bar) then
         CuBit.UI.Widgets.Vertical_Scrollbar
           (C, St, Controls, Scroll_ID, Scroll_Bar, Bounds, Colors,
            0, Total_Rows - 1, T.Scroll, Scroll_Res,
            pageSize      => T.Visible_Rows,
            retainedInput => True,
            wheelArea     => (if Wheel_Enabled then Bounds else (others => 0)),
            wheelStep     => WHEEL_STEP);
         T.Scroll := Natural'Min (T.Scroll, Max_S);
      end if;
   end Begin_Tree;

   procedure Draw_Row
      (T            : Tree_State;
       C            : CuBit.UI.Canvas;
       St           : in out CuBit.UI.State.UI_State;
       Controls     : in out CuBit.UI.Controls.Control_Map;
       Row_ID_Base  : CuBit.UI.Controls.Control_ID;
       Row_Ordinal  : Positive;
       Item_Key     : Natural;
       Label        : String;
       Selected_Key : in out Natural;
       Depth        : Natural := 0;
       Expanded     : Boolean := False;
       Has_Children : Boolean := False;
       Icon         : Icon_Catalogs.Icon_Ref := Icon_Catalogs.No_Icon;
       Last_Sibling : Boolean := False;
       Ancestors    : Unsigned_64 := 0;
       Colors       : CuBit.UI.Theme;
       Tips         : access CuBit.UI.Tooltips.Tip_Table := null;
       Art          : access Icon_Catalogs.Context := null)
   is
      Slot   : Natural;
      Row_R  : CuBit.UI.Rect;
      Result : CuBit.UI.Widget_Result;
      pragma Warnings (Off, Result);
   begin
      if CuBit.UI.Is_Empty (T.Viewport)
        or else Row_Ordinal <= T.Scroll
        or else Row_Ordinal > T.Scroll + T.Visible_Rows
      then
         return;
      end if;

      Slot := Row_Ordinal - T.Scroll - 1;
      Row_R :=
        (x => T.Viewport.x,
         y => T.Viewport.y + Slot * TREE_ROW_HEIGHT,
         w => T.Viewport.w,
         h => TREE_ROW_HEIGHT);

      Tree_Item
        (c                => C,
         st               => St,
         controls         => Controls,
         id               => Row_ID_Base + CuBit.UI.Controls.Control_ID (Slot),
         bounds           => Row_R,
         damage           => T.Viewport,
         colors           => Colors,
         label            => Label,
         itemIndex        => Item_Key,
         selectedIndex    => Selected_Key,
         depth            => Depth,
         expanded         => Expanded,
         hasChildren      => Has_Children,
         icon             => Icon,
         focused          => T.Focused,
         lastSibling      => Last_Sibling,
         ancestorBranches => Ancestors,
         result           => Result,
         retainedInput    => True,
         tips             => Tips,
         Art              => Art);
   end Draw_Row;

   procedure Reveal_Ordinal
      (T       : in out Tree_State;
       Ordinal : Positive;
       Center  : Boolean := False)
   is
      Max_S : constant Natural := Max_Scroll (T);
   begin
      if Ordinal <= T.Scroll or else Ordinal > T.Scroll + T.Visible_Rows then
         if Center then
            T.Scroll :=
              (if Ordinal > T.Visible_Rows / 2
               then Ordinal - T.Visible_Rows / 2 else 0);
         elsif Ordinal <= T.Scroll then
            T.Scroll := Ordinal - 1;
         else
            T.Scroll := Ordinal - T.Visible_Rows;
         end if;
      end if;
      T.Scroll := Natural'Min (T.Scroll, Max_S);
   end Reveal_Ordinal;

   procedure Handle_Pointer_Down
      (T             : in out Tree_State;
       X, Y          : Natural;
       Focus_Changed : out Boolean)
   is
      Now_Focused : constant Boolean := CuBit.UI.Point_In_Rect (X, Y, T.Bounds);
   begin
      Focus_Changed := (Now_Focused /= T.Focused);
      T.Focused := Now_Focused;
   end Handle_Pointer_Down;

   procedure Hit_Ordinal
      (T           : Tree_State;
       Controls    : in out CuBit.UI.Controls.Control_Map;
       Row_ID_Base : CuBit.UI.Controls.Control_ID;
       X, Y        : Natural;
       Found       : out Boolean;
       Ordinal     : out Natural)
   is
      Hit : constant CuBit.UI.Controls.Control_ID :=
        CuBit.UI.Controls.Hit (Controls, X, Y);
   begin
      Found := False;
      Ordinal := 0;
      if Hit >= Row_ID_Base
        and then Natural (Hit - Row_ID_Base) < T.Visible_Rows
        and then CuBit.UI.Controls.Take_Activated (Controls, Hit)
      then
         declare
            Ord : constant Natural := T.Scroll + Natural (Hit - Row_ID_Base) + 1;
         begin
            if Ord in 1 .. T.Total_Rows then
               Found := True;
               Ordinal := Ord;
            end if;
         end;
      end if;
   end Hit_Ordinal;

   procedure Classify_Click
      (T            : in out Tree_State;
       Item_Key     : Natural;
       Depth        : Natural;
       Has_Children : Boolean;
       X            : Natural;
       Now_Ms       : Unsigned_64;
       Action       : out Click_Action)
   is
      Is_Double : constant Boolean :=
        Has_Children
        and then T.Has_Click_Time
        and then T.Last_Click_Key = Item_Key
        and then Now_Ms >= T.Last_Click_Ms
        and then Now_Ms - T.Last_Click_Ms <= DOUBLE_CLICK_MS;
      On_Disclosure : constant Boolean :=
        Has_Children and then In_Disclosure (T.Viewport, Depth, X);
   begin
      if On_Disclosure or else Is_Double then
         Action := Click_Toggled;
         --  Reset double-click history so a third click selects cleanly.
         T.Last_Click_Key := 0;
         T.Has_Click_Time := False;
      else
         Action := Click_Selected;
         T.Last_Click_Key := Item_Key;
         T.Last_Click_Ms := Now_Ms;
         T.Has_Click_Time := (Now_Ms > 0);
      end if;
   end Classify_Click;

   procedure Handle_Wheel
      (T       : in out Tree_State;
       X, Y    : Natural;
       Delta_Y : Integer;
       Changed : out Boolean;
       Lines   : Positive := WHEEL_STEP)
   is
      Max_S : constant Natural := Max_Scroll (T);
      Next  : Integer;
   begin
      Changed := False;
      if Delta_Y = 0 or else Max_S = 0 or else not CuBit.UI.Point_In_Rect (X, Y, T.Bounds) then
         return;
      end if;
      Next := Integer (T.Scroll) - Delta_Y * Integer (Lines);
      if Next < 0 then
         Next := 0;
      elsif Next > Integer (Max_S) then
         Next := Integer (Max_S);
      end if;
      if Natural (Next) /= T.Scroll then
         T.Scroll := Natural (Next);
         Changed := True;
      end if;
   end Handle_Wheel;

   procedure Handle_Key
      (T                   : in out Tree_State;
       Key                 : CuBit.Keys.Key;
       Current_Ordinal     : Natural;
       Has_Children        : Boolean;
       Expanded            : Boolean;
       Parent_Ordinal      : Natural;
       First_Child_Ordinal : Natural;
       Next_Ordinal        : out Natural;
       Action              : out Key_Action)
   is
      package K renames CuBit.Keys;
      Page : constant Positive := Positive'Max (1, T.Visible_Rows - 1);
   begin
      Next_Ordinal := Current_Ordinal;
      Action := Key_None;
      if T.Total_Rows = 0 then
         return;
      end if;

      case Key is
         when K.Up =>
            if Current_Ordinal > 1 then
               Next_Ordinal := Current_Ordinal - 1;
               Action := Key_Moved;
            end if;
         when K.Down =>
            if Current_Ordinal < T.Total_Rows then
               Next_Ordinal := Current_Ordinal + 1;
               Action := Key_Moved;
            end if;
         when K.Home =>
            if Current_Ordinal /= 1 then
               Next_Ordinal := 1;
               Action := Key_Moved;
            end if;
         when K.End_Key =>
            if Current_Ordinal /= T.Total_Rows then
               Next_Ordinal := T.Total_Rows;
               Action := Key_Moved;
            end if;
         when K.Page_Up =>
            Next_Ordinal :=
              (if Current_Ordinal > Page then Current_Ordinal - Page else 1);
            if Next_Ordinal /= Current_Ordinal then
               Action := Key_Moved;
            end if;
         when K.Page_Down =>
            Next_Ordinal := Natural'Min (T.Total_Rows, Current_Ordinal + Page);
            if Next_Ordinal /= Current_Ordinal then
               Action := Key_Moved;
            end if;
         when K.Right =>
            if Has_Children and then not Expanded then
               Action := Key_Expand;
            elsif Has_Children and then Expanded
              and then First_Child_Ordinal in 1 .. T.Total_Rows
            then
               Next_Ordinal := First_Child_Ordinal;
               Action := Key_Moved;
            end if;
         when K.Left =>
            if Has_Children and then Expanded then
               Action := Key_Collapse;
            elsif Parent_Ordinal in 1 .. T.Total_Rows then
               Next_Ordinal := Parent_Ordinal;
               Action := Key_Moved;
            end if;
         when K.Enter | K.Space =>
            if Has_Children then
               Action := Key_Toggle;
            end if;
         when others =>
            null;
      end case;

      if Action = Key_Moved and then Next_Ordinal in 1 .. T.Total_Rows then
         Reveal_Ordinal (T, Next_Ordinal);
      end if;
   end Handle_Key;
end CuBit.UI.Trees;
