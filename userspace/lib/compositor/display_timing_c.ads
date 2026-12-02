------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  The display timing publication for C and C++ readers (the browser's
--  Compositor, WEB-006): cubit_display_timing_fire_at reads a display's
--  sample from the mapped page and says when a frame pending now should
--  start (Display_Timing_Publication.Fire_At).
--
--  int cubit_display_timing_fire_at(const void* page, uint32_t display,
--      uint64_t now_us, uint64_t cost_us, struct cubit_display_timing* out);
--  struct cubit_display_timing { uint64_t fire_us, latch_us, period_us, lead_us; };
--  Returns 1 with *out filled, or 0 when the page has no consistent sample
--  for the display (then the caller starts its frame at once).
------------------------------------------------------------------------------
with Interfaces; use Interfaces;
with Interfaces.C; use Interfaces.C;
with System;

package Display_Timing_C is
   type Timing is record
      Fire_Us, Latch_Us, Period_Us, Lead_Us : Unsigned_64 := 0;
   end record with Convention => C;

   function Fire_At
     (Page : System.Address; Display : unsigned; Now_Us, Cost_Us : Unsigned_64; Result : out Timing) return int
     with Export, Convention => C, External_Name => "cubit_display_timing_fire_at";
end Display_Timing_C;
