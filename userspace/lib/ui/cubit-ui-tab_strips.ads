------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  A horizontal tab strip (WEB-006): tabs that share the strip's width,
--  each with its close box inside its own frame, and a new-tab button (a
--  "+", Icons.Add) on the tabs' baseline after the last one.
--
--  @description
--  Geometry is CuBit.UI.Tab_Strip_Layout's (proved), placed at the strip's
--  corner. The app keeps its tabs and their labels, asks where things are
--  (Tab_Rect, Close_Rect, New_Tab_Rect, Tab_At) for its pointer handling,
--  and sets the tooltips (it knows the commands and their keycaps). No
--  allocation, callbacks or IPC.
------------------------------------------------------------------------------
with CuBit.UI.Tab_Strip_Layout;

package CuBit.UI.Tab_Strips is
   package Layout renames CuBit.UI.Tab_Strip_Layout;
   subtype Tab_Count is Layout.Tab_Count;
   subtype Tab_Index is Layout.Tab_Index;
   MAXIMUM_TABS : constant := Layout.MAXIMUM_TABS;
   ROW_HEIGHT : constant := Layout.ROW_HEIGHT;

   --  Where tab K, its close box and the new-tab button are, for a strip
   --  of Count tabs in Strip (window coordinates).
   function Tab_Rect (Strip : Rect; Count : Tab_Count; K : Tab_Index) return Rect
   with Pre => K <= Count;
   function Close_Rect (Strip : Rect; Count : Tab_Count; K : Tab_Index) return Rect
   with Pre => K <= Count;
   function New_Tab_Rect (Strip : Rect; Count : Tab_Count) return Rect;
   --  Tab K fits before the new-tab button (one that doesn't is not drawn).
   function Shown (Strip : Rect; Count : Tab_Count; K : Tab_Index) return Boolean
   with Pre => K <= Count;
   --  The shown tab at (X, Y), else 0.
   function Tab_At (Strip : Rect; Count : Tab_Count; X, Y : Natural) return Tab_Count;

   --  The strip's face and its bottom rule.
   procedure Draw_Strip (C : Canvas; Strip : Rect; Colors : Theme);
   --  How a tab's close box looks: none (a background tab not under the
   --  pointer), its glyph, under the pointer, or pressed.
   type Close_Look is (Close_Hidden, Close_Shown, Close_Hot, Close_Pressed);
   --  Tab K: its frame, its label elided to stop short of the close box,
   --  and the close box inside the frame.
   procedure Draw_Tab
     (C : Canvas; Strip : Rect; Count : Tab_Count; K : Tab_Index; Colors : Theme; Label : String;
      Selected, Hot : Boolean; Close : Close_Look)
   with Pre => K <= Count;
   --  The new-tab button: a flat tool button with the "+".
   procedure Draw_New_Tab
     (C : Canvas; Strip : Rect; Count : Tab_Count; Colors : Theme; Enabled, Hot, Pressed : Boolean);
end CuBit.UI.Tab_Strips;
