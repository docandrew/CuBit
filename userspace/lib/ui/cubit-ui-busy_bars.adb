------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
package body CuBit.UI.Busy_Bars with SPARK_Mode is
   procedure Segment (Width : Strip_Width; Now_Ms : Unsigned_64; First, Length : out Natural) is
      Segment_Width : constant Natural := Width / SEGMENT_DIVISOR;
      --  The segment's left edge travels from -Segment_Width to Width.
      Travel : constant Natural := Width + Segment_Width;
      Phase : constant Natural := Natural (Now_Ms mod PERIOD_MS);
      Left : constant Integer := Integer (Long_Long_Integer (Phase) * Long_Long_Integer (Travel) / PERIOD_MS)
        - Segment_Width;
      Right : constant Integer := Left + Segment_Width;
   begin
      First := (if Left < 0 then 0 else Natural'Min (Left, Width));
      Length := (if Right <= First then 0 else Natural'Min (Right, Width) - First);
   end Segment;

   procedure Draw (C : Canvas; R : Rect; Colors : Theme; Now_Ms : Unsigned_64) with SPARK_Mode => Off is
      First, Length : Natural;
   begin
      Fill_Rect (C, R, Colors.face);
      Segment (Natural'Min (R.w, MAXIMUM_WIDTH), Now_Ms, First, Length);
      if Length > 0 then
         Fill_Rect (C, (R.x + First, R.y, Length, R.h), Colors.accent);
      end if;
   end Draw;
end CuBit.UI.Busy_Bars;
