------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Tree controls with built-in selection, scrolling, disclosure/double-click
--  expand, hover tint, keyboard navigation, and accessibility semantics.
------------------------------------------------------------------------------
with CuBit.Keys;
with CuBit.UI.Controls;
with CuBit.UI.Icon_Catalogs;
with CuBit.UI.State;
with CuBit.UI.Tooltips;
with CuBit.UI_Metrics;

package CuBit.UI.Trees is
   use type Icon_Catalogs.Icon_Ref;
   TREE_ROW_HEIGHT : constant Positive := CuBit.UI_Metrics.Compact_Row_Height;
   TREE_INDENT     : constant Positive := CuBit.UI_Metrics.Indent;
   SCROLLBAR_WIDTH : constant Positive := 14;
   SCROLLBAR_GAP   : constant Positive := 2;
   DOUBLE_CLICK_MS : constant Unsigned_64 := 420;
   WHEEL_STEP      : constant Positive := 3;

   TREE_ICON_SIZE : constant Positive := 20;

   ---------------------------------------------------------------------------
   --  Low-level drawing primitives (preserved for direct callers)
   ---------------------------------------------------------------------------
   procedure View_Frame
      (c : CuBit.UI.Canvas;
       bounds : CuBit.UI.Rect;
       colors : CuBit.UI.Theme;
       focused : Boolean;
       content : out CuBit.UI.Rect);

   --  Generous hit box for a row's [+] / [-] disclosure toggle.
   function Disclosure_Rect
      (Row_Bounds : CuBit.UI.Rect;
       Depth      : Natural) return CuBit.UI.Rect;

   function In_Disclosure
      (Row_Bounds : CuBit.UI.Rect;
       Depth      : Natural;
       X          : Natural) return Boolean;

   --  Supply the owning catalog with an icon. Keep the context across
   --  frames so equal references share the same cached raster. Missing or
   --  unloaded icons leave the full label width available.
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
     with Pre => icon = Icon_Catalogs.No_Icon or else Art /= null;

   ---------------------------------------------------------------------------
   --  Batteries-included Tree View Controller ("just works" default)
   --
   --  Apps own a Tree_State and call:
   --    Begin_Tree -> Draw_Row (for each visible-order row)
   --    Handle_Pointer_Down / Hit_Ordinal + Classify_Click
   --    Handle_Wheel / Handle_Key / Reveal_Ordinal
   --  Gives auto-hiding scrollbar, bounds-clamped wheel & scrollbar drag,
   --  click-to-select, click-[+] or double-click to expand/collapse,
   --  full keyboard navigation, hover highlight, and Role_Tree_Item A11y.
   ---------------------------------------------------------------------------
   type Tree_State is record
      Bounds         : CuBit.UI.Rect := (others => 0);
      Viewport       : CuBit.UI.Rect := (others => 0);
      Scroll         : Natural := 0;
      Visible_Rows   : Positive := 1;
      Total_Rows     : Natural := 0;
      Focused        : Boolean := True;
      Last_Click_Key : Natural := 0;
      Last_Click_Ms  : Unsigned_64 := 0;
      Has_Click_Time : Boolean := False;
   end record;

   type Click_Action is (Click_None, Click_Selected, Click_Toggled);
   type Key_Action is (Key_None, Key_Moved, Key_Expand, Key_Collapse, Key_Toggle);

   function Max_Scroll (T : Tree_State) return Natural is
     (if T.Total_Rows > T.Visible_Rows then T.Total_Rows - T.Visible_Rows else 0);

   procedure Begin_Tree
      (T             : in out Tree_State;
       C             : CuBit.UI.Canvas;
       St            : in out CuBit.UI.State.UI_State;
       Controls      : in out CuBit.UI.Controls.Control_Map;
       Bounds        : CuBit.UI.Rect;
       Colors        : CuBit.UI.Theme;
       Total_Rows    : Natural;
       Scroll_ID     : CuBit.UI.Controls.Control_ID;
       Wheel_Enabled : Boolean := True);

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
     with Pre => Icon = Icon_Catalogs.No_Icon or else Art /= null;

   procedure Reveal_Ordinal
      (T       : in out Tree_State;
       Ordinal : Positive;
       Center  : Boolean := False);

   procedure Handle_Pointer_Down
      (T             : in out Tree_State;
       X, Y          : Natural;
       Focus_Changed : out Boolean);

   procedure Hit_Ordinal
      (T           : Tree_State;
       Controls    : in out CuBit.UI.Controls.Control_Map;
       Row_ID_Base : CuBit.UI.Controls.Control_ID;
       X, Y        : Natural;
       Found       : out Boolean;
       Ordinal     : out Natural);

   procedure Classify_Click
      (T            : in out Tree_State;
       Item_Key     : Natural;
       Depth        : Natural;
       Has_Children : Boolean;
       X            : Natural;
       Now_Ms       : Unsigned_64;
       Action       : out Click_Action);

   procedure Handle_Wheel
      (T       : in out Tree_State;
       X, Y    : Natural;
       Delta_Y : Integer;
       Changed : out Boolean;
       Lines   : Positive := WHEEL_STEP);

   procedure Handle_Key
      (T                   : in out Tree_State;
       Key                 : CuBit.Keys.Key;
       Current_Ordinal     : Natural;
       Has_Children        : Boolean;
       Expanded            : Boolean;
       Parent_Ordinal      : Natural;
       First_Child_Ordinal : Natural;
       Next_Ordinal        : out Natural;
       Action              : out Key_Action);
end CuBit.UI.Trees;
