------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Tree controls
------------------------------------------------------------------------------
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
      bg : CuBit.UI.Color := colors.field;
      fg : CuBit.UI.Color := colors.text;
      indent : constant Natural := depth * TREE_INDENT;
      branchX : Natural;
      centerY : constant Natural := bounds.y + bounds.h / 2;
      iconX : Natural;
      textX : Natural;
      clipped : constant CuBit.UI.Canvas := CuBit.UI.With_Clip (c, bounds);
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

      if selectedIndex = itemIndex then
         if focused then
            bg := colors.selection;
            fg := colors.selectionText;
         else
            bg := colors.panel;
         end if;
      elsif result.hot then
         bg := colors.highlight;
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
   end Tree_Item;
end CuBit.UI.Trees;
