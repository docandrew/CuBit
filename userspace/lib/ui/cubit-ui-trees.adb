------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Tree controls
------------------------------------------------------------------------------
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

   procedure Draw_Item_Icon
      (c : CuBit.UI.Canvas;
       x, y : Natural;
       colors : CuBit.UI.Theme;
       icon : Tree_Item_Icon;
       bg : CuBit.UI.Color)
   is
      pragma Unreferenced (bg);
      dark : constant Boolean := CuBit.UI.Is_Dark_Theme (colors);
      rim  : constant CuBit.UI.Color :=
        (if dark then colors.darkShadow else colors.shadow);
      hi   : constant CuBit.UI.Color :=
        CuBit.UI.Blend (colors.highlight, colors.face, (if dark then 75 else 185));
      fill : constant CuBit.UI.Color :=
        CuBit.UI.Blend (colors.face, colors.panel, (if dark then 155 else 130));
      mid  : constant CuBit.UI.Color := colors.muted;
      acc  : constant CuBit.UI.Color := colors.accent;
   begin
      case icon is
         when No_Icon =>
            return;
         when Computer_Icon =>
            --  Machined workstation display + stand
            CuBit.UI.Fill_Rect (c, (x, y + 1, 12, 8), rim);
            CuBit.UI.Fill_Rect (c, (x + 1, y + 2, 10, 6), hi);
            CuBit.UI.Fill_Rect (c, (x + 2, y + 3, 8, 4), acc);
            CuBit.UI.Fill_Rect (c, (x + 5, y + 9, 2, 2), rim);
            CuBit.UI.Fill_Rect (c, (x + 3, y + 11, 6, 1), rim);
         when Bus_Icon =>
            --  PCI / system bus rail with 3 contact lanes
            CuBit.UI.Fill_Rect (c, (x + 1, y + 3, 10, 6), fill);
            CuBit.UI.Stroke_Rect (c, (x + 1, y + 3, 10, 6), rim, rim);
            CuBit.UI.Fill_Rect (c, (x + 2, y + 4, 8, 1), hi);
            CuBit.UI.Fill_Rect (c, (x + 3, y + 1, 1, 2), mid);
            CuBit.UI.Fill_Rect (c, (x + 6, y + 1, 1, 2), mid);
            CuBit.UI.Fill_Rect (c, (x + 9, y + 1, 1, 2), mid);
            CuBit.UI.Fill_Rect (c, (x + 3, y + 9, 1, 2), mid);
            CuBit.UI.Fill_Rect (c, (x + 6, y + 9, 1, 2), mid);
            CuBit.UI.Fill_Rect (c, (x + 9, y + 9, 1, 2), mid);
         when Device_Icon =>
            --  Silicon IC package with pins
            CuBit.UI.Fill_Rect (c, (x + 2, y + 2, 8, 8), fill);
            CuBit.UI.Stroke_Rect (c, (x + 2, y + 2, 8, 8), rim, rim);
            CuBit.UI.Fill_Rect (c, (x + 3, y + 3, 6, 1), hi);
            CuBit.UI.Fill_Rect (c, (x + 4, y + 5, 4, 3), mid);
            CuBit.UI.Fill_Rect (c, (x, y + 4, 2, 1), mid);
            CuBit.UI.Fill_Rect (c, (x, y + 7, 2, 1), mid);
            CuBit.UI.Fill_Rect (c, (x + 10, y + 4, 2, 1), mid);
            CuBit.UI.Fill_Rect (c, (x + 10, y + 7, 2, 1), mid);
         when Input_Icon =>
            --  Precision input / HID pointer & deck
            CuBit.UI.Fill_Rect (c, (x + 1, y + 3, 10, 7), fill);
            CuBit.UI.Stroke_Rect (c, (x + 1, y + 3, 10, 7), rim, rim);
            CuBit.UI.Fill_Rect (c, (x + 2, y + 4, 8, 1), hi);
            CuBit.UI.Fill_Rect (c, (x + 3, y + 6, 2, 1), acc);
            CuBit.UI.Fill_Rect (c, (x + 6, y + 6, 3, 1), mid);
            CuBit.UI.Fill_Rect (c, (x + 3, y + 8, 6, 1), mid);
         when Storage_Icon =>
            --  Machined NVMe / drive enclosure with activity LED
            CuBit.UI.Fill_Rect (c, (x + 1, y + 2, 10, 8), fill);
            CuBit.UI.Stroke_Rect (c, (x + 1, y + 2, 10, 8), rim, rim);
            CuBit.UI.Fill_Rect (c, (x + 2, y + 3, 8, 1), hi);
            CuBit.UI.Fill_Rect (c, (x + 2, y + 7, 8, 1), rim);
            CuBit.UI.Fill_Rect (c, (x + 8, y + 8, 2, 1), colors.good);
         when Network_Icon =>
            --  Machined RJ45 / link port with emerald status LED
            CuBit.UI.Fill_Rect (c, (x + 1, y + 2, 10, 8), fill);
            CuBit.UI.Stroke_Rect (c, (x + 1, y + 2, 10, 8), rim, rim);
            CuBit.UI.Fill_Rect (c, (x + 3, y + 4, 6, 4), rim);
            CuBit.UI.Fill_Rect (c, (x + 4, y + 4, 1, 2), acc);
            CuBit.UI.Fill_Rect (c, (x + 6, y + 4, 1, 2), acc);
            CuBit.UI.Fill_Rect (c, (x + 8, y + 4, 1, 2), acc);
            CuBit.UI.Fill_Rect (c, (x + 2, y + 8, 2, 1), colors.good);
         when Display_Icon =>
            --  GPU / monitor panel with calibrated teal viewport
            CuBit.UI.Fill_Rect (c, (x, y + 2, 12, 7), fill);
            CuBit.UI.Stroke_Rect (c, (x, y + 2, 12, 7), rim, rim);
            CuBit.UI.Fill_Rect (c, (x + 2, y + 4, 8, 3), acc);
            CuBit.UI.Fill_Rect (c, (x + 4, y + 9, 4, 1), rim);
            CuBit.UI.Fill_Rect (c, (x + 3, y + 10, 6, 1), mid);
         when Audio_Icon =>
            --  Machined speaker cone + sound arc
            CuBit.UI.Fill_Rect (c, (x + 1, y + 4, 3, 4), mid);
            CuBit.UI.Fill_Rect (c, (x + 4, y + 3, 2, 6), rim);
            CuBit.UI.Fill_Rect (c, (x + 6, y + 2, 1, 8), rim);
            CuBit.UI.Fill_Rect (c, (x + 8, y + 4, 1, 4), acc);
            CuBit.UI.Fill_Rect (c, (x + 10, y + 3, 1, 6), acc);
         when Service_Icon =>
            --  Service hub square with teal core
            CuBit.UI.Fill_Rect (c, (x + 1, y + 1, 10, 10), fill);
            CuBit.UI.Stroke_Rect (c, (x + 1, y + 1, 10, 10), rim, rim);
            CuBit.UI.Fill_Rect (c, (x + 2, y + 2, 8, 1), hi);
            CuBit.UI.Fill_Rect (c, (x + 4, y + 4, 4, 4), acc);
         when Warning_Icon =>
            --  High-contrast danger emblem
            CuBit.UI.Fill_Rect (c, (x + 1, y + 1, 10, 10), colors.danger);
            CuBit.UI.Stroke_Rect (c, (x + 1, y + 1, 10, 10), rim, rim);
            CuBit.UI.Fill_Rect (c, (x + 5, y + 3, 2, 4), colors.selectionText);
            CuBit.UI.Fill_Rect (c, (x + 5, y + 8, 2, 2), colors.selectionText);
         when Folder_Icon | Setting_Icon =>
            CuBit.UI.Widgets.Draw_Stock_Icon
              (c, x, y,
               (if icon = Folder_Icon then CuBit.UI.Widgets.Open_Document
                else CuBit.UI.Widgets.Compile_Program));
      end case;
   end Draw_Item_Icon;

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
       icon : Tree_Item_Icon := No_Icon;
       focused : Boolean := True;
       lastSibling : Boolean := False;
       ancestorBranches : Unsigned_64 := 0;
       result : out CuBit.UI.Widget_Result;
       retainedInput : Boolean := False;
       tips : access CuBit.UI.Tooltips.Tip_Table := null)
   is
      bg : CuBit.UI.Color := colors.field;
      fg : CuBit.UI.Color := colors.text;
      indent : constant Natural := depth * TREE_INDENT;
      branchX : Natural;
      centerY : constant Natural := bounds.y + bounds.h / 2;
      iconX : Natural;
      textX : Natural;
      iconHeight : constant Positive :=
        (if icon in Folder_Icon | Setting_Icon then CuBit.UI.Widgets.STOCK_ICON_SIZE else 12);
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
      if icon /= No_Icon then
         Draw_Item_Icon
           (clipped, iconX,
            bounds.y + (if bounds.h >= iconHeight then (bounds.h - iconHeight) / 2 else 0),
            colors, icon, bg);
         textX := iconX + 20;
      else
         textX := iconX;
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
