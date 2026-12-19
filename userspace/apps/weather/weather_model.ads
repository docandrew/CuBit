------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Pure, zero-heap-churn Weather & Aviation (METAR/TAF) data model and
--  bounded parsers for Open-Meteo JSON and NOAA AWC METAR feeds.
--
--  @description
--  Stores measurements in fixed-point integer units internally (tenths of
--  degrees C, tenths of km/h, tenths of hPa, hundredths of inHg) so unit
--  toggling (Imperial <-> Metric), hourly charting, and 7-day Calendar IPC
--  publishing execute in microseconds with zero floating-point drift and
--  zero per-frame heap allocations.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Location;

package Weather_Model is
   Max_Cities     : constant := 12;
   Max_Hourly     : constant := 24;
   Max_Daily      : constant := 7;
   Max_Name_Len   : constant := 40;
   Max_Cond_Len   : constant := 28;
   Max_Label_Len  : constant := 24;
   Max_METAR_Len  : constant := 160;
   Max_TAF_Len    : constant := 180;
   Max_Sun_Len    : constant := 16;

   type Unit_System is (Units_Imperial, Units_Metric);

   type Chart_Mode is (Chart_Temperature, Chart_Precip, Chart_Wind, Chart_Aviation);

   type Condition_Kind is
     (Cond_Clear,
      Cond_Mostly_Clear,
      Cond_Partly_Cloudy,
      Cond_Overcast,
      Cond_Fog,
      Cond_Drizzle,
      Cond_Rain,
      Cond_Heavy_Rain,
      Cond_Snow,
      Cond_Thunderstorm,
      Cond_Windy);

   type Flight_Category is (Cat_VFR, Cat_MVFR, Cat_IFR, Cat_LIFR);

   type Data_Freshness is (Fresh_Cached, Fresh_Live, Fresh_Updating, Fresh_Error);

   subtype City_Count is Natural range 0 .. Max_Cities;
   subtype City_Index is Positive range 1 .. Max_Cities;
   subtype Hour_Index is Positive range 1 .. Max_Hourly;
   subtype Day_Index  is Positive range 1 .. Max_Daily;

   type Hourly_Point is record
      Hour_Label : String (1 .. 8) := [others => ' '];
      Hour_Len   : Natural := 0;
      Temp_C10   : Integer := 0;    --  tenths of C (e.g. 90 = 9.0 C)
      Precip_Pct : Natural := 0;    --  0 .. 100
      Wind_Kph10 : Natural := 0;    --  tenths of km/h
      WMO_Code   : Natural := 0;
   end record;

   type Hourly_Array is array (Hour_Index) of Hourly_Point;

   type Daily_Forecast is record
      ISO_Date   : String (1 .. 10) := "2026-12-16";
      Day_Label  : String (1 .. Max_Label_Len) := [others => ' '];
      Day_Len    : Natural := 0;
      WMO_Code   : Natural := 0;
      Cond       : Condition_Kind := Cond_Partly_Cloudy;
      Low_C10    : Integer := 0;
      High_C10   : Integer := 0;
      Precip_Pct : Natural := 0;
      Wind_Kph10 : Natural := 0;
      Wind_Deg   : Natural := 0;
   end record;

   type Daily_Array is array (Day_Index) of Daily_Forecast;

   type Aviation_Report is record
      ICAO            : String (1 .. 4) := "KDEN";
      Flight_Cat      : Flight_Category := Cat_VFR;
      Ceiling_Ft      : Natural := 0;      --  0 = Unlimited / no BKN/OVC ceiling
      Sky_Code        : String (1 .. 12) := "FEW065      ";
      Sky_Len         : Natural := 6;
      Vis_SM10        : Natural := 100;    --  tenths of statute mile (100 = 10.0 SM)
      Wind_Deg        : Natural := 320;    --  0 .. 359
      Wind_Kt         : Natural := 8;
      Gust_Kt         : Natural := 13;
      Altimeter_In100 : Natural := 3015;   --  hundredths of inHg (3015 = 30.15 inHg)
      Temp_C          : Integer := 9;
      Dewpoint_C      : Integer := -4;
      Elevation_Ft    : Integer := 5434;
      Density_Alt_Ft  : Integer := 5120;
      Observed_UTC    : String (1 .. 8) := "161753Z ";
      Obs_Len         : Natural := 7;
      Raw_METAR       : String (1 .. Max_METAR_Len) := [others => ' '];
      Raw_METAR_Len   : Natural := 0;
      Raw_TAF         : String (1 .. Max_TAF_Len) := [others => ' '];
      Raw_TAF_Len     : Natural := 0;
   end record;

   type City_Weather is record
      Name            : String (1 .. Max_Name_Len) := [others => ' '];
      Name_Len        : Natural := 0;
      Lat_E2          : Integer := 3974;   --  hundredths of deg (3974 = 39.74 N)
      Lon_E2          : Integer := -10499; --  hundredths of deg (-10499 = 104.99 W)
      Temp_C10        : Integer := 89;
      Feels_C10       : Integer := 67;
      Dew_C10         : Integer := -44;
      Humidity_Pct    : Natural := 38;
      Precip_Pct      : Natural := 10;
      Pressure_Hpa    : Natural := 1021;
      Pressure_Trend  : String (1 .. 10) := "Steady    ";
      Trend_Len       : Natural := 6;
      Vis_Km10        : Natural := 161;    --  tenths of km (161 = 16.1 km ~ 10.0 mi)
      Wind_Kph10      : Natural := 145;    --  14.5 km/h ~ 9 mph
      Gust_Kph10      : Natural := 241;    --  24.1 km/h ~ 15 mph
      Wind_Deg        : Natural := 315;
      UV_Index        : Natural := 3;
      AQI             : Natural := 28;
      WMO_Code        : Natural := 2;
      Cond            : Condition_Kind := Cond_Partly_Cloudy;
      Sunrise         : String (1 .. 5) := "07:14";
      Sunset          : String (1 .. 5) := "16:37";
      Freshness       : Data_Freshness := Fresh_Cached;
      Age_Minutes     : Natural := 2;
      Source_Tag      : String (1 .. 32) := "Open-Meteo + NOAA AWC           ";
      Source_Len      : Natural := 21;
      Hourly          : Hourly_Array;
      Daily           : Daily_Array;
      Aviation        : Aviation_Report;
   end record;

   type City_Array is array (City_Index) of City_Weather;

   type Weather_State is record
      Cities        : City_Array;
      Count         : City_Count := 0;
      Active_City   : City_Index := 1;
      Units         : Unit_System := Units_Imperial;
      Chart         : Chart_Mode := Chart_Temperature;
      Selected_Day  : Day_Index := 1;
      Hovered_Hour  : Natural := 0;        --  0 = none, 1 .. 24 = hour index
      Last_Revision : Natural := 1;
   end record;

   --  Initialize with rich, offline-ready cached forecasts + METAR/TAF for
   --  5 default cities so startup is instantaneous (0 ms stall).
   procedure Init_Default (S : out Weather_State; Seed_Demo : Boolean := False);

   --  Navigation & state controls.
   procedure Select_City (S : in out Weather_State; Idx : City_Index);
   procedure Next_City (S : in out Weather_State);
   procedure Prev_City (S : in out Weather_State);
   procedure Toggle_Units (S : in out Weather_State);
   procedure Set_Units (S : in out Weather_State; U : Unit_System);
   procedure Set_Chart (S : in out Weather_State; M : Chart_Mode);

   --  Look up a built-in city by partial name or 4-letter ICAO code, or add
   --  explicit coordinates ("Name|lat_e2|lon_e2|ICAO"). Returns True if added
   --  or already present (setting Selected_Idx).
   procedure Add_City_By_Query
     (S            : in out Weather_State;
      Query        : String;
      Added        : out Boolean;
      Selected_Idx : out City_Index);

   --  Find an existing saved city by case-insensitive name prefix or ICAO.
   function Find_City (S : Weather_State; Query : String) return Natural;

   --  WMO weather code mapping & labels.
   function WMO_To_Condition (WMO : Natural) return Condition_Kind;
   function Condition_Label (C : Condition_Kind) return String;
   function Flight_Cat_Label (F : Flight_Category) return String;
   function Wind_Cardinal (Deg : Natural) return String;
   function UV_Label (UV : Natural) return String;
   function AQI_Label (AQI : Natural) return String;

   --  Integer unit conversions & concise formatters (zero heap allocations).
   function C10_To_F_Rounded (C10 : Integer) return Integer;
   function C10_To_C_Rounded (C10 : Integer) return Integer;
   function Kph10_To_Mph_Rounded (Kph10 : Natural) return Natural;
   function Kph10_To_Kph_Rounded (Kph10 : Natural) return Natural;

   function Format_Temp (C10 : Integer; U : Unit_System; Include_Unit : Boolean := True) return String;
   function Format_Wind (Kph10 : Natural; Deg : Natural; U : Unit_System) return String;
   function Format_Wind_Speed (Kph10 : Natural; U : Unit_System) return String;
   function Format_Visibility (Km10 : Natural; U : Unit_System) return String;
   function Format_Pressure (Hpa : Natural; In100 : Natural; U : Unit_System) return String;
   function Format_Coords (Lat_E2, Lon_E2 : Integer) return String;
   function Format_Altimeter (In100 : Natural) return String;
   function Format_Ceiling (Av : Aviation_Report) return String;

   --  Bounded public-data parsers (zero heap allocation, safe on malformed input).
   --  Parses an Open-Meteo /v1/forecast JSON body into City.
   procedure Parse_Open_Meteo_JSON
     (Body_Text : String;
      City      : in out City_Weather;
      Success   : out Boolean);

   --  Parses a NOAA Aviation Weather Center raw METAR line into City.Aviation.
   --  Automatically derives Flight Category (VFR/MVFR/IFR/LIFR), ceiling,
   --  visibility, wind, altimeter, temp/dewpoint, and density altitude.
   procedure Parse_METAR
     (Line    : String;
      Av      : in out Aviation_Report;
      Success : out Boolean);

   --  Store a raw TAF line safely into Av.
   procedure Set_Raw_TAF (Av : in out Aviation_Report; Line : String);

   --  Build the Open-Meteo & NOAA AWC HTTPS request paths for a city.
   function Open_Meteo_Path (City : City_Weather) return String;
   function NOAA_METAR_Path (City : City_Weather) return String;
   function NOAA_TAF_Path   (City : City_Weather) return String;

   --  Synchronize active city with the shared system.location setting.
   procedure Apply_System_Location
     (S       : in out Weather_State;
      Loc     : CuBit.Location.Location_Record;
      Changed : out Boolean);
end Weather_Model;
