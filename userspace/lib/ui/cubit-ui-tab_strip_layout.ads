------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Where a tab strip's parts go (CuBit.UI.Tab_Strips), in strip-relative
--  logical pixels: the tabs, each tab's close box, and the new-tab button.
--
--  @description
--  Tabs sit on the strip's bottom rule, share its width between Minimum
--  and Maximum, and end with the new-tab button: a square as tall as a
--  tab, on the same baseline, after the last tab (or at the strip's end
--  when the tabs run past it). A tab past that button is not shown.
--
--  Proved (tests/chrome, level 2): every tab is TAB_HEIGHT tall on TOP;
--  its close box lies inside it; shown tabs come in order and never
--  overlap one another or the new-tab button, which has the tabs' top and
--  height and ends inside a strip wide enough for it; Tab_At only finds a
--  shown tab that holds the point.
------------------------------------------------------------------------------
with CuBit.UI_Metrics;

package CuBit.UI.Tab_Strip_Layout with SPARK_Mode is
   MAXIMUM_COORDINATE : constant := 1_000_000;
   subtype Coordinate is Natural range 0 .. MAXIMUM_COORDINATE;
   --  A named ceiling: a window's tabs (the browser's MAXIMUM_TABS).
   MAXIMUM_TABS : constant := 64;
   subtype Tab_Count is Natural range 0 .. MAXIMUM_TABS;
   subtype Tab_Index is Tab_Count range 1 .. MAXIMUM_TABS;

   --  The strip's height; the tabs start TOP below its top edge.
   ROW_HEIGHT : constant := CuBit.UI_Metrics.Control_Height + CuBit.UI_Metrics.Space_XS;
   TOP : constant := CuBit.UI_Metrics.Space_XS;
   TAB_HEIGHT : constant := ROW_HEIGHT - TOP;
   --  Before the first tab, and between neighbours.
   INSET : constant := CuBit.UI_Metrics.Space_S;
   GAP : constant := CuBit.UI_Metrics.Space_XS;
   MINIMUM_TAB_WIDTH : constant := 4 * CuBit.UI_Metrics.Base_Em;
   MAXIMUM_TAB_WIDTH : constant := 15 * CuBit.UI_Metrics.Base_Em;
   --  A close box: a 16-pixel icon with a little room around it, inset
   --  from the tab's right edge.
   CLOSE_SIZE : constant := 16 + 2 * CuBit.UI_Metrics.Space_XS;
   CLOSE_INSET : constant := CuBit.UI_Metrics.Space_XS;
   NEW_TAB_WIDTH : constant := TAB_HEIGHT;

   type Box is record
      X, Y, W, H : Coordinate := 0;
   end record;

   function Inside (Inner, Outer : Box) return Boolean is
     (Inner.X >= Outer.X and then Inner.Y >= Outer.Y
      and then Inner.X + Inner.W <= Outer.X + Outer.W and then Inner.Y + Inner.H <= Outer.Y + Outer.H);

   --  Every tab's width in a strip Width wide holding Count tabs.
   function Tab_Width (Width : Coordinate; Count : Tab_Count) return Coordinate
   with Post => Tab_Width'Result in MINIMUM_TAB_WIDTH .. MAXIMUM_TAB_WIDTH;

   function Tab_Box (Width : Coordinate; Count : Tab_Count; K : Tab_Index) return Box
   with Pre => K <= Count,
        Post => Tab_Box'Result.Y = TOP and then Tab_Box'Result.H = TAB_HEIGHT
                and then Tab_Box'Result.W = Tab_Width (Width, Count)
                and then Tab_Box'Result.X = INSET + (K - 1) * (Tab_Width (Width, Count) + GAP);

   function Close_Box (Width : Coordinate; Count : Tab_Count; K : Tab_Index) return Box
   with Pre => K <= Count,
        Post => Inside (Close_Box'Result, Tab_Box (Width, Count, K))
                and then Close_Box'Result.W = CLOSE_SIZE and then Close_Box'Result.H = CLOSE_SIZE;

   function New_Tab_Box (Width : Coordinate; Count : Tab_Count) return Box
   with Post => New_Tab_Box'Result.Y = TOP and then New_Tab_Box'Result.H = TAB_HEIGHT
                and then New_Tab_Box'Result.W = NEW_TAB_WIDTH
                and then (if Width >= NEW_TAB_WIDTH then New_Tab_Box'Result.X + NEW_TAB_WIDTH <= Width)
                and then (if Count > 0 and then Width >= NEW_TAB_WIDTH
                            and then Tab_Box (Width, Count, Count).X + Tab_Width (Width, Count) + GAP
                                       + NEW_TAB_WIDTH <= Width
                          then New_Tab_Box'Result.X
                                 = Tab_Box (Width, Count, Count).X + Tab_Width (Width, Count) + GAP);

   --  Tab K is shown: it ends GAP before the new-tab button.
   function Shown (Width : Coordinate; Count : Tab_Count; K : Tab_Index) return Boolean is
     (Tab_Box (Width, Count, K).X + Tab_Width (Width, Count) + GAP <= New_Tab_Box (Width, Count).X)
   with Pre => K <= Count;

   --  Shown tabs never overlap: a later one starts GAP after an earlier
   --  one ends.
   procedure Lemma_In_Order (Width : Coordinate; Count : Tab_Count; J, K : Tab_Index)
   with Ghost, Pre => J < K and then K <= Count,
        Post => Tab_Box (Width, Count, J).X + Tab_Width (Width, Count) + GAP <= Tab_Box (Width, Count, K).X;

   --  The shown tab holding (X, Y), else 0.
   function Tab_At (Width : Coordinate; Count : Tab_Count; X, Y : Coordinate) return Tab_Count
   with Post => (if Tab_At'Result /= 0 then
                   Tab_At'Result <= Count and then Shown (Width, Count, Tab_At'Result)
                   and then X >= Tab_Box (Width, Count, Tab_At'Result).X
                   and then X < Tab_Box (Width, Count, Tab_At'Result).X + Tab_Width (Width, Count)
                   and then Y >= TOP and then Y < TOP + TAB_HEIGHT);
end CuBit.UI.Tab_Strip_Layout;
