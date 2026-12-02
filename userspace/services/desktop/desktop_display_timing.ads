------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Desktop's display timing publication (Display_Timing_Publication): the
--  page Desktop writes each display's latch, period and composition lead
--  into, for renderers in other processes to pace their frames by. Kept
--  out of main.adb (UI-060): main calls Latched where a frame's present
--  timing arrives.
--
--  @description
--  The page is Desktop's, page-aligned, never moved. Readers get it mapped
--  read-only (Offer: procmgr derives a grant for each program whose
--  manifest asks for it); nothing else is written there.
------------------------------------------------------------------------------
with Interfaces; use Interfaces;
with System;
with Display_Timing_Publication;

package Desktop_Display_Timing is
   package DTP renames Display_Timing_Publication;

   --  A frame on Output latched at Latch_Us on a refresh of Period_Us, and
   --  Desktop now composes Lead_Us before a latch (its cost and margin).
   procedure Latched (Output : Natural; Latch_Us, Period_Us, Lead_Us : Unsigned_64);

   --  Offer the page to procmgr (CuBit.Service_Publications), which maps it
   --  read-only into each program whose manifest asks for
   --  (Request.Publication "display-timing"). Logged when refused: readers
   --  then pace by their own grid.
   procedure Offer;

   function Page_Address return System.Address;
   Page_Bytes : constant := DTP.Page_Bytes;
end Desktop_Display_Timing;
