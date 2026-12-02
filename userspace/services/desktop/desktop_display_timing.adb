------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
with Compositor_Pacing;
with CuBit.Service_Publications;
with Desktop_Endpoints;
with Desktop_Logs;

package body Desktop_Display_Timing is
   Published : aliased DTP.Page with Alignment => DTP.Page_Bytes;

   procedure Latched (Output : Natural; Latch_Us, Period_Us, Lead_Us : Unsigned_64) is
      Value : constant DTP.Sample :=
        (Latch_Us => Latch_Us,
         Period_Us => (if Period_Us <= Compositor_Pacing.Maximum_Period_Us then Period_Us else 0),
         Lead_Us => Unsigned_64'Min (Lead_Us, DTP.Maximum_Lead_Us));
   begin
      if Output <= Natural (DTP.Display_Index'Last) then
         DTP.Publish (Published, DTP.Display_Index (Output), Value);
      end if;
   end Latched;

   procedure Offer is
      Accepted : Boolean;
   begin
      CuBit.Service_Publications.Offer
        (CuBit.Service_Publications.Display_Timing, Desktop_Endpoints.Process_Manager, Published'Address, Accepted);
      if not Accepted then
         Desktop_Logs.Warn ("desktop: procmgr refused the display timing publication; renderers keep their own grid");
      end if;
   end Offer;

   function Page_Address return System.Address is (Published'Address);
begin
   DTP.Initialize (Published);
end Desktop_Display_Timing;
