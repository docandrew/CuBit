------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Busy bars: a thin strip that shows work of unknown length is under way
--  (a page loading in the browser, a listing being read), with a segment
--  sweeping across it. Indeterminate, so it promises no progress it does
--  not know; Draw_Progress_Bar is for work whose share done is known.
--
--  @description
--  The segment's place is a pure function of the time (Segment, proved
--  to stay inside the strip), so a repaint at any moment draws the same
--  strip and the app only asks for frames while it is busy: Next_Frame
--  says when the segment next moves by a pixel or more, at most every
--  FRAME_MS. No allocation, no state.
------------------------------------------------------------------------------
with CuBit.UI_Metrics;

package CuBit.UI.Busy_Bars with SPARK_Mode is
   --  The strip's height (logical pixels).
   HEIGHT : constant := CuBit.UI_Metrics.Space_XS;
   --  One sweep across the strip.
   PERIOD_MS : constant := 1_400;
   --  The segment is a quarter of the strip.
   SEGMENT_DIVISOR : constant := 4;
   --  At most this often while busy (30 frames a second).
   FRAME_MS : constant := 33;

   MAXIMUM_WIDTH : constant := 2 ** 16;
   subtype Strip_Width is Natural range 0 .. MAXIMUM_WIDTH;

   --  The segment's first column and width within a strip Width wide at
   --  Now_Ms: it enters at the left, leaves at the right, and never draws
   --  outside the strip.
   procedure Segment (Width : Strip_Width; Now_Ms : Unsigned_64; First, Length : out Natural)
     with Post => First <= Width and then Length <= Width - First;

   --  Draw the strip into R: the track in the face colour, the segment in
   --  the accent.
   procedure Draw (C : Canvas; R : Rect; Colors : Theme; Now_Ms : Unsigned_64)
     with SPARK_Mode => Off;

   --  When to draw it next while busy.
   function Next_Frame (Now_Ms : Unsigned_64) return Unsigned_64 is
     (if Now_Ms > Unsigned_64'Last - FRAME_MS then Unsigned_64'Last else Now_Ms + FRAME_MS);
end CuBit.UI.Busy_Bars;
