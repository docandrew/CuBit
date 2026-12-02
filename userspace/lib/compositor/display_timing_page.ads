------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  The display timing page as this program was given it, for C and C++
--  readers (the browser's Compositor): void const* cubit_display_timing_page(void),
--  null unless its manifest asked for (Request.Publication "display-timing")
--  and Desktop had offered it (CuBit.Service_Publications). Native only.
------------------------------------------------------------------------------
with System;

package Display_Timing_Page is
   function Page return System.Address
     with Export, Convention => C, External_Name => "cubit_display_timing_page";
end Display_Timing_Page;
