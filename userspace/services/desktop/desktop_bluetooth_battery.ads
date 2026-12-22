------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Deskbar Bluetooth Peripheral Battery Observer: polls bluetooth.svc's
--  optional endpoint (with late introduction) for live battery percentages
--  of connected/paired Bluetooth headphones, mice, keyboards, and sensors so
--  all device battery life is visible in one glance inside the Deskbar panel.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package Desktop_Bluetooth_Battery is
   procedure Poll (Now_Ms : Unsigned_64; Changed : out Boolean);
   function Has_Any return Boolean;
   function Row_Text return String;
end Desktop_Bluetooth_Battery;
