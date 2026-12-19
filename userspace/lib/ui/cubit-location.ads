------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Shared bounded System Location library (userspace/lib/ui/cubit-location):
--  canonical config codec for system.location, instant offline US 5-digit ZIP
--  & world city/ICAO resolver, nearest-ICAO lookup, and bounded HTTPS Geo-IP
--  JSON parser (get.geojs.io / ipwho.is) shared by Settings > Region & Time,
--  weather.app, and calendar.app.
------------------------------------------------------------------------------
pragma Ada_2022;

package CuBit.Location is
   Max_Name_Len   : constant := 40;
   Max_Postal_Len : constant := 12;
   Max_TZ_Len     : constant := 40;

   type Location_Source is (Source_Manual, Source_ZIP, Source_GeoIP);

   type Location_Record is record
      Valid      : Boolean := False;
      Name       : String (1 .. Max_Name_Len) := [others => ' '];
      Name_Len   : Natural range 0 .. Max_Name_Len := 0;
      Postal     : String (1 .. Max_Postal_Len) := [others => ' '];
      Postal_Len : Natural range 0 .. Max_Postal_Len := 0;
      Lat_E2     : Integer := 3974;    --  hundredths of degree (3974 = 39.74 N)
      Lon_E2     : Integer := -10499;  --  hundredths of degree (-10499 = 104.99 W)
      ICAO       : String (1 .. 4) := "KDEN";
      TZ         : String (1 .. Max_TZ_Len) := [others => ' '];
      TZ_Len     : Natural range 0 .. Max_TZ_Len := 0;
      Source     : Location_Source := Source_Manual;
   end record;

   function Default_Location return Location_Record;

   function Name_Text (Loc : Location_Record) return String is
     (Loc.Name (1 .. Loc.Name_Len));

   function Postal_Text (Loc : Location_Record) return String is
     (Loc.Postal (1 .. Loc.Postal_Len));

   function TZ_Text (Loc : Location_Record) return String is
     (Loc.TZ (1 .. Loc.TZ_Len));

   function Source_Label (Src : Location_Source) return String;

   --  Canonical single-line config format for system.location:
   --  "Name|Postal|Lat_E2|Lon_E2|ICAO|IANA_TZ|Source"
   function Encode (Loc : Location_Record) return String;
   procedure Decode (Raw : String; Loc : out Location_Record; OK : out Boolean);

   --  Format a compact human-readable summary for Settings & status bars:
   --  e.g. "Denver, CO (80202) | KDEN | America/Denver"
   function Summary (Loc : Location_Record) return String;

   --  Instant zero-allocation resolver for:
   --   * Any 5-digit US ZIP code (00501 .. 99950)
   --   * Major US & international city names (e.g. "Denver", "Seattle", "Tokyo")
   --   * 4-letter ICAO airport identifiers (e.g. "KDEN", "KSEA", "KJFK", "EGLL")
   --   * Explicit pipe format: "Name|Lat|Lon|ICAO|IANA_TZ"
   procedure Resolve_Query
     (Query : String;
      Loc   : out Location_Record;
      OK    : out Boolean);

   --  Map arbitrary coordinates (Lat_E2, Lon_E2) to the nearest known METAR
   --  ICAO station and fallback IANA time zone when Geo-IP omits one.
   function Nearest_ICAO (Lat_E2, Lon_E2 : Integer) return String;

   --  Bounded zero-heap JSON parser for HTTPS Geo-IP endpoints:
   --  supports https://get.geojs.io/v1/ip/geo.json and https://ipwho.is/.
   procedure Parse_GeoIP_JSON
     (Body_Text : String;
      Loc       : out Location_Record;
      OK        : out Boolean);
end CuBit.Location;
