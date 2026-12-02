------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
with CuBit.UI.Icons;

package body CuBit.UI.Tab_Strips is
   --  A strip wider than the layout's coordinates is laid out at their
   --  ceiling (far wider than any screen).
   function Width_Of (Strip : Rect) return Layout.Coordinate is
     (Natural'Min (Strip.w, Layout.MAXIMUM_COORDINATE));

   function Placed (Strip : Rect; B : Layout.Box) return Rect is
     ((Strip.x + B.X, Strip.y + B.Y, B.W, B.H));

   function Tab_Rect (Strip : Rect; Count : Tab_Count; K : Tab_Index) return Rect is
     (Placed (Strip, Layout.Tab_Box (Width_Of (Strip), Count, K)));
   function Close_Rect (Strip : Rect; Count : Tab_Count; K : Tab_Index) return Rect is
     (Placed (Strip, Layout.Close_Box (Width_Of (Strip), Count, K)));
   function New_Tab_Rect (Strip : Rect; Count : Tab_Count) return Rect is
     (Placed (Strip, Layout.New_Tab_Box (Width_Of (Strip), Count)));
   function Shown (Strip : Rect; Count : Tab_Count; K : Tab_Index) return Boolean is
     (Layout.Shown (Width_Of (Strip), Count, K));

   function Tab_At (Strip : Rect; Count : Tab_Count; X, Y : Natural) return Tab_Count is
   begin
      if X < Strip.x or else Y < Strip.y or else X - Strip.x > Layout.MAXIMUM_COORDINATE
        or else Y - Strip.y > Layout.MAXIMUM_COORDINATE
      then
         return 0;
      end if;
      return Layout.Tab_At (Width_Of (Strip), Count, X - Strip.x, Y - Strip.y);
   end Tab_At;

   procedure Draw_Strip (C : Canvas; Strip : Rect; Colors : Theme) is
   begin
      Draw_Tab_Strip (C, Strip, Colors);
   end Draw_Strip;

   procedure Draw_Tab
     (C : Canvas; Strip : Rect; Count : Tab_Count; K : Tab_Index; Colors : Theme; Label : String;
      Selected, Hot : Boolean; Close : Close_Look)
   is
      Box : constant Rect := Tab_Rect (Strip, Count, K);
      Glyph : constant Rect := Close_Rect (Strip, Count, K);
      --  The label ends where the close box starts, less the tab's inset.
      Room : constant Natural := Box.w - Layout.CLOSE_SIZE - Layout.CLOSE_INSET;
      Label_Width : constant Natural :=
        (if Room > TAB_TEXT_LEFT + Layout.CLOSE_INSET then Room - TAB_TEXT_LEFT - Layout.CLOSE_INSET else 0);
   begin
      CuBit.UI.Draw_Tab (C, Box, Colors, Selected, Hot, False, Fit_UI_Text (Label, Label_Width));
      case Close is
         when Close_Hidden =>
            null;
         when Close_Shown | Close_Hot | Close_Pressed =>
            if Close = Close_Pressed then
               Fill_Rect (C, Glyph, Colors.shadow);
            elsif Close = Close_Hot then
               Fill_Rect (C, Glyph, Colors.edge);
            end if;
            CuBit.UI.Icons.Draw (C, Glyph.x + (Glyph.w - CuBit.UI.Icons.ICON_SIZE) / 2,
                                 Glyph.y + (Glyph.h - CuBit.UI.Icons.ICON_SIZE) / 2, CuBit.UI.Icons.Close);
      end case;
   end Draw_Tab;

   procedure Draw_New_Tab
     (C : Canvas; Strip : Rect; Count : Tab_Count; Colors : Theme; Enabled, Hot, Pressed : Boolean)
   is
      Box : Rect := New_Tab_Rect (Strip, Count);
      Look : Theme := Colors;
   begin
      --  Keep the 1px horizontal rule drawn by Draw_Tab_Strip along Strip's
      --  bottom edge intact, and match the strip's panel fill when idle.
      if Box.h > 1 then
         Box.h := Box.h - 1;
      end if;
      Look.face := Colors.panel;
      CuBit.UI.Icons.Draw_Tool_Button
        (C, Box, Look, CuBit.UI.Icons.Add, Enabled, Hot, Pressed);
   end Draw_New_Tab;
end CuBit.UI.Tab_Strips;
