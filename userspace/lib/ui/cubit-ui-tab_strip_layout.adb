------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
package body CuBit.UI.Tab_Strip_Layout with SPARK_Mode is

   function Tab_Width (Width : Coordinate; Count : Tab_Count) return Coordinate is
      Taken : constant Natural := 2 * INSET + NEW_TAB_WIDTH + GAP;
      Room : constant Coordinate := (if Width > Taken then Width - Taken else 0);
      Share : Natural;
   begin
      if Count = 0 then
         return MAXIMUM_TAB_WIDTH;
      end if;
      Share := Room / Count;
      Share := (if Share > GAP then Share - GAP else 0);
      return Natural'Max (MINIMUM_TAB_WIDTH, Natural'Min (MAXIMUM_TAB_WIDTH, Share));
   end Tab_Width;

   function Tab_Box (Width : Coordinate; Count : Tab_Count; K : Tab_Index) return Box is
     ((X => INSET + (K - 1) * (Tab_Width (Width, Count) + GAP), Y => TOP, W => Tab_Width (Width, Count),
       H => TAB_HEIGHT));

   function Close_Box (Width : Coordinate; Count : Tab_Count; K : Tab_Index) return Box is
      Tab : constant Box := Tab_Box (Width, Count, K);
   begin
      return (X => Tab.X + Tab.W - CLOSE_SIZE - CLOSE_INSET, Y => Tab.Y + (Tab.H - CLOSE_SIZE) / 2,
              W => CLOSE_SIZE, H => CLOSE_SIZE);
   end Close_Box;

   function New_Tab_Box (Width : Coordinate; Count : Tab_Count) return Box is
      After : constant Coordinate :=
        (if Count = 0 then INSET else Tab_Box (Width, Count, Count).X + Tab_Width (Width, Count) + GAP);
      Last : constant Coordinate := (if Width >= NEW_TAB_WIDTH then Width - NEW_TAB_WIDTH else 0);
   begin
      return (X => Natural'Min (After, Last), Y => TOP, W => NEW_TAB_WIDTH, H => TAB_HEIGHT);
   end New_Tab_Box;

   procedure Lemma_In_Order (Width : Coordinate; Count : Tab_Count; J, K : Tab_Index) is
   begin
      null;
   end Lemma_In_Order;

   function Tab_At (Width : Coordinate; Count : Tab_Count; X, Y : Coordinate) return Tab_Count is
   begin
      if Y < TOP or else Y >= TOP + TAB_HEIGHT then
         return 0;
      end if;
      for K in 1 .. Count loop
         if Shown (Width, Count, K) and then X >= Tab_Box (Width, Count, K).X
           and then X < Tab_Box (Width, Count, K).X + Tab_Width (Width, Count)
         then
            return K;
         end if;
      end loop;
      return 0;
   end Tab_At;
end CuBit.UI.Tab_Strip_Layout;
