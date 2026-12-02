------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
with CuBit.Service_Publications;

package body Display_Timing_Page is
   function Page return System.Address is
     (CuBit.Service_Publications.Address (CuBit.Service_Publications.Display_Timing));
end Display_Timing_Page;
