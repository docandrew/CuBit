------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  System Location persistence (system.location, system.location.auto-tz)
--  via Config. Outbound HTTPS Geo-IP detection lives exclusively in the
--  standalone settings.app process, never in the compositor.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Location;

package Desktop_Location_Setting is
   procedure Load
     (Loc     : out CuBit.Location.Location_Record;
      Auto_TZ : out Boolean;
      Known   : out Boolean);

   procedure Store
     (Loc     : CuBit.Location.Location_Record;
      Auto_TZ : Boolean;
      Saved   : out Boolean);
end Desktop_Location_Setting;
