------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Tree controls
------------------------------------------------------------------------------
with CuBit.UI.Controls;
with CuBit.UI.Icon_Catalogs;
with CuBit.UI.State;
with CuBit.UI.Tooltips;
with CuBit.UI_Metrics;

package CuBit.UI.Trees is
   use type Icon_Catalogs.Icon_Ref;
   TREE_ROW_HEIGHT : constant Positive := CuBit.UI_Metrics.Compact_Row_Height;
   TREE_INDENT     : constant Positive := CuBit.UI_Metrics.Indent;

   TREE_ICON_SIZE : constant Positive := 20;

   procedure View_Frame
      (c : CuBit.UI.Canvas;
       bounds : CuBit.UI.Rect;
       colors : CuBit.UI.Theme;
       focused : Boolean;
       content : out CuBit.UI.Rect);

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
end CuBit.UI.Trees;
