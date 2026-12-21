------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Hosted regression tests, latency benchmark, CCL RPC/outlet checks, CVIF
--  vector icon verification, and real CuBit.UI PNG screenshot capture for
--  Weather (weather.app, APP-010.3).
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Calendar;
with Ada.Direct_IO;
with Ada.Strings.Fixed;
with Ada.Text_IO;
with Interfaces; use Interfaces;
with CuBit.Location;
with CuBit.UI;
with CuBit.UI.Accessibility;
with CuBit.UI.Controls;
with CuBit.UI.State;
with CuBit.UI.Test_Audit;
with Weather_CCL;
with Weather_Icons;
with Weather_Model;
with Weather_View;

procedure Weather_App_Tests is
   package M renames Weather_Model;
   package V renames Weather_View;
   use Ada.Text_IO;
   use type M.Condition_Kind, M.Flight_Category, M.Unit_System, M.Chart_Mode,
            M.Data_Freshness;

   Passed : Natural := 0;
   Failed : Natural := 0;

   procedure Check (Name : String; Cond : Boolean) is
   begin
      if Cond then
         Passed := Passed + 1;
         Put_Line ("  [PASS] " & Name);
      else
         Failed := Failed + 1;
         Put_Line ("  [FAIL] " & Name);
      end if;
   end Check;

   function Contains (Haystack, Needle : String) return Boolean is
   begin
      return Ada.Strings.Fixed.Index (Haystack, Needle) > 0;
   end Contains;

   --  Framebuffer & PPM writer for real CuBit.UI screenshots.
   W : constant Positive := 1040;
   H : constant Positive := 716;
   type Pixel_Array is array (0 .. W * H - 1) of aliased Unsigned_32;
   FB : aliased Pixel_Array := [others => 0];

   function Make_Canvas return CuBit.UI.Canvas is
     ((addr => FB (0)'Address,
       width => W, height => H, pitch => W * 4,
       clipEnabled => False, clip => (0, 0, W, H),
       others => <>));

   procedure Write_PPM (Path : String; IW : Positive := W; IH : Positive := H) is
      package Byte_IO is new Ada.Direct_IO (Unsigned_8);
      F : Byte_IO.File_Type;
      W_Img  : constant String := Positive'Image (IW);
      H_Img  : constant String := Positive'Image (IH);
      Header : constant String :=
        "P6" & ASCII.LF
        & W_Img (W_Img'First + 1 .. W_Img'Last) & " "
        & H_Img (H_Img'First + 1 .. H_Img'Last) & ASCII.LF
        & "255" & ASCII.LF;
   begin
      Byte_IO.Create (F, Byte_IO.Out_File, Path);
      for Ch of Header loop
         Byte_IO.Write (F, Unsigned_8 (Character'Pos (Ch)));
      end loop;
      for Y in 0 .. IH - 1 loop
         for X in 0 .. IW - 1 loop
            declare
               Pix : constant Unsigned_32 := FB (Y * W + X);
            begin
               Byte_IO.Write (F, Unsigned_8 (Shift_Right (Pix, 16) and 16#FF#));
               Byte_IO.Write (F, Unsigned_8 (Shift_Right (Pix, 8) and 16#FF#));
               Byte_IO.Write (F, Unsigned_8 (Pix and 16#FF#));
            end;
         end loop;
      end loop;
      Byte_IO.Close (F);
   end Write_PPM;

   procedure Render_Once
     (View   : aliased in out V.View_State;
      UI_St  : in out CuBit.UI.State.UI_State;
      Map    : in out CuBit.UI.Controls.Control_Map;
      Colors : CuBit.UI.Theme := CuBit.UI.CuBit_Alloy;
      AW     : Positive := W;
      AH     : Positive := H)
   is
      C      : constant CuBit.UI.Canvas :=
        (addr => FB (0)'Address,
         width => AW, height => AH, pitch => W * 4,
         clipEnabled => False, clip => (0, 0, AW, AH),
         others => <>);
      Bounds : constant CuBit.UI.Rect := (0, 0, AW, AH);
      Act    : V.Host_Action;
   begin
      CuBit.UI.State.Begin_Frame (UI_St);
      CuBit.UI.Controls.Clear (Map);
      V.Render (View, C, UI_St, Map, Bounds, Bounds, Colors, Act);
      CuBit.UI.State.Finish_Frame (UI_St);
      pragma Unreferenced (Act);
   end Render_Once;

   S     : M.Weather_State;
   View  : aliased V.View_State;
   UI_St : CuBit.UI.State.UI_State;
   Map   : CuBit.UI.Controls.Control_Map;
   A11y  : aliased CuBit.UI.Accessibility.Snapshot;
begin
   Put_Line ("=== Weather (weather.app, APP-010.3) Hosted Tests ===");

   --  0. Clean default loads only primary city (1)
   M.Init_Default (S, Seed_Demo => False);
   Check ("Clean default starts with only primary configured city", S.Count = 1 and then S.Active_City = 1);

   --  1. Multi-city fixture initialization & conversions
   M.Init_Default (S, Seed_Demo => True);
   Check ("Multi-city fixture loads 5 cities offline", S.Count = 5 and then S.Active_City = 1);
   Check ("Unit conversion 0C -> 32F and 100C -> 212F",
          M.C10_To_F_Rounded (0) = 32 and then M.C10_To_F_Rounded (1000) = 212);
   Check ("Unit conversion 89 C10 -> 48F", M.C10_To_F_Rounded (89) = 48);
   Check ("Wind conversion 145 kph10 -> 9 mph", M.Kph10_To_Mph_Rounded (145) = 9);

   --  2. NOAA METAR parser across all 4 FAA flight categories
   declare
      Av : M.Aviation_Report;
      Ok : Boolean;
   begin
      Av.Elevation_Ft := 5434;
      M.Parse_METAR ("KDEN 161753Z 31508G13KT 10SM FEW065 09/M04 A3015 RMK AO2", Av, Ok);
      Check ("METAR VFR parsed cleanly",
             Ok and then Av.ICAO = "KDEN" and then Av.Flight_Cat = M.Cat_VFR
             and then Av.Wind_Deg = 315 and then Av.Wind_Kt = 8 and then Av.Gust_Kt = 13
             and then Av.Altimeter_In100 = 3015 and then Av.Temp_C = 9 and then Av.Dewpoint_C = -4);

      M.Parse_METAR ("KSEA 161753Z 19511G17KT 4SM -RA BKN018 OVC026 08/06 A2977", Av, Ok);
      Check ("METAR MVFR ceiling & vis parsed",
             Ok and then Av.Flight_Cat = M.Cat_MVFR and then Av.Ceiling_Ft = 1800 and then Av.Vis_SM10 = 40);

      M.Parse_METAR ("KSFO 161756Z 28014KT 2SM BR OVC007 11/10 A2992", Av, Ok);
      Check ("METAR IFR ceiling 700ft parsed",
             Ok and then Av.Flight_Cat = M.Cat_IFR and then Av.Ceiling_Ft = 700 and then Av.Vis_SM10 = 20);

      M.Parse_METAR ("KORD 161751Z 04012KT 1/2SM FG VV003 M02/M03 A2980", Av, Ok);
      Check ("METAR LIFR 1/2SM & VV003 parsed",
             Ok and then Av.Flight_Cat = M.Cat_LIFR and then Av.Ceiling_Ft = 300 and then Av.Vis_SM10 = 5);

      M.Parse_METAR ("EGLL 161720Z 24010KT 9999 SCT035 07/04 Q1018", Av, Ok);
      Check ("METAR international QNH & 9999m parsed",
             Ok and then Av.ICAO = "EGLL" and then Av.Flight_Cat = M.Cat_VFR
             and then Av.Altimeter_In100 in 3000 .. 3012);

      M.Parse_METAR ("bad", Av, Ok);
      Check ("METAR rejects malformed input safely", not Ok);
   end;

   --  3. Open-Meteo JSON parser
   declare
      Sample_JSON : constant String :=
        "{""current"":{""temperature_2m"":14.5,""apparent_temperature"":13.2,"
        & """relative_humidity_2m"":45,""surface_pressure"":1019.4,""wind_speed_10m"":18.0,"
        & """wind_gusts_10m"":26.0,""wind_direction_10m"":270,""weather_code"":1},"
        & """hourly"":{""temperature_2m"":[14.5,15.0,15.8],""precipitation_probability"":[5,10,15],"
        & """wind_speed_10m"":[18.0,19.0,20.0]},"
        & """daily"":{""time"":[""2026-12-16"",""2026-12-17""],""weather_code"":[1,61],"
        & """temperature_2m_max"":[17.2,11.4],""temperature_2m_min"":[4.1,2.0],"
        & """precipitation_probability_max"":[10,75],""wind_speed_10m_max"":[22.0,30.0],"
        & """sunrise"":[""2026-12-16T07:12""],""sunset"":[""2026-12-16T16:39""]}}";
      City : M.City_Weather := S.Cities (1);
      Ok   : Boolean;
   begin
      M.Parse_Open_Meteo_JSON (Sample_JSON, City, Ok);
      Check ("Open-Meteo JSON parsed current/hourly/daily",
             Ok and then City.Temp_C10 = 145 and then City.Humidity_Pct = 45
             and then City.Pressure_Hpa = 1019 and then City.Wind_Deg = 270
             and then City.Cond = M.Cond_Mostly_Clear and then City.Daily (2).Precip_Pct = 75
             and then City.Sunrise = "07:12" and then City.Sunset = "16:39"
             and then City.Freshness = M.Fresh_Live);

      M.Parse_Open_Meteo_JSON ("{truncated", City, Ok);
      Check ("Open-Meteo JSON rejects truncated payload safely", not Ok);
   end;

   --  4. Add city by catalog name, ICAO code, and explicit coords
   declare
      Added : Boolean;
      Idx   : M.City_Index;
   begin
      M.Add_City_By_Query (S, "KORD", Added, Idx);
      Check ("Add_City_By_Query resolves ICAO KORD -> Chicago, IL",
             Added and then S.Count = 6
             and then S.Cities (Idx).Name (1 .. S.Cities (Idx).Name_Len) = "Chicago, IL");

      M.Add_City_By_Query (S, "London", Added, Idx);
      Check ("Add_City_By_Query resolves London -> EGLL",
             Added and then S.Count = 7 and then S.Cities (Idx).Aviation.ICAO = "EGLL");

      M.Add_City_By_Query (S, "Boulder, CO|40.01|-105.27|KBDU", Added, Idx);
      Check ("Add_City_By_Query parses explicit Name|lat|lon|ICAO",
             Added and then S.Count = 8 and then S.Cities (Idx).Aviation.ICAO = "KBDU");
   end;

   --  5. CCL RPC dispatch & Calendar forecast outlet contract
   declare
      Res : Weather_CCL.RPC_Result;
      Out_Buf : String (1 .. 2048);
      Out_Len : Natural;
   begin
      M.Select_City (S, 1);
      Weather_CCL.Dispatch (S, "weather.current", "", Res);
      Check ("CCL weather.current returns Denver & VFR",
             Res.OK and then Contains (Res.Body_Text (1 .. Res.Body_Len), "Denver, CO")
             and then Contains (Res.Body_Text (1 .. Res.Body_Len), "flight_cat=VFR"));

      Weather_CCL.Dispatch (S, "weather.aviation", "", Res);
      Check ("CCL weather.aviation returns METAR & TAF",
             Res.OK and then Contains (Res.Body_Text (1 .. Res.Body_Len), "icao=KDEN")
             and then Contains (Res.Body_Text (1 .. Res.Body_Len), "metar=KDEN")
             and then Contains (Res.Body_Text (1 .. Res.Body_Len), "taf=TAF KDEN"));

      Weather_CCL.Dispatch (S, "weather.set-units", "metric", Res);
      Check ("CCL weather.set-units switches to metric", Res.OK and then S.Units = M.Units_Metric);

      Weather_CCL.Dispatch (S, "weather.set-location", "KSEA", Res);
      Check ("CCL weather.set-location switches by ICAO KSEA",
             Res.OK and then S.Active_City = 2);

      Weather_CCL.Format_Forecast_Outlet (S, Out_Buf, Out_Len);
      Check ("com.cubit-os.weather.forecast outlet carries WEATHER_CITY + DAY + AVIATION",
             Out_Len > 120
             and then Contains (Out_Buf (1 .. Out_Len), "WEATHER_CITY|Seattle, WA|KSEA|MVFR|")
             and then Contains (Out_Buf (1 .. Out_Len), "DAY|2026-12-16|")
             and then Contains (Out_Buf (1 .. Out_Len), "AVIATION|KSEA|MVFR|1800|"));
   end;

   --  6. CVIF vector weather icon & wind compass rasterization
   declare
      Pix : Weather_Icons.Hero_Bitmap;
      Non_Zero : Natural := 0;
   begin
      for Cond in M.Condition_Kind loop
         Weather_Icons.Rasterize_Condition (Cond, Weather_Icons.Icon_Edge, Pix);
      end loop;
      Weather_Icons.Rasterize_Wind_Compass (315, M.Cat_VFR, Weather_Icons.Compass_Edge, Pix);
      for Y in Pix'Range (1) loop
         for X in Pix'Range (2) loop
            if Pix (Y, X) /= 0 then
               Non_Zero := Non_Zero + 1;
            end if;
         end loop;
      end loop;
      Check ("CVIF weather icons & wind compass rasterize crisp pixels", Non_Zero > 1500);
   end;

   --  7. Real CuBit.UI Alloy rendering, latency benchmark, and 3 screenshots
   V.Initialize (View, Seed_Demo => True);

   --  Screenshot 1: Default Denver view (warm up icon cache first, then benchmark)
   Render_Once (View, UI_St, Map);
   declare
      use Ada.Calendar;
      T0 : constant Time := Clock;
      N_Frames : constant := 20;
      Total_Us : Natural;
      Per_Frame_Us : Natural;
   begin
      for I in 1 .. N_Frames loop
         Render_Once (View, UI_St, Map);
      end loop;
      Total_Us := Natural ((Clock - T0) * 1_000_000.0);
      Per_Frame_Us := Total_Us / N_Frames;
      Put_Line ("  [BENCH] 1040x680 full Alloy Weather frame render:" & Natural'Image (Per_Frame_Us) & " us");
      Check ("Full 1040x680 Alloy frame renders under 2000 us", Per_Frame_Us < 2000);
   end;
   Write_PPM ("build/weather-default.ppm");

   --  Screenshot 2: Seattle, WA in Aviation METAR/TAF + CVIF Wind Compass view
   M.Select_City (View.Model, 2);
   V.Sync_Combo (View);
   M.Set_Chart (View.Model, M.Chart_Aviation);
   Render_Once (View, UI_St, Map);
   Write_PPM ("build/weather-aviation.ppm");

   --  Screenshot 3: Austin, TX in Metric units with interactive hourly readout
   M.Select_City (View.Model, 3);
   V.Sync_Combo (View);
   M.Set_Units (View.Model, M.Units_Metric);
   M.Set_Chart (View.Model, M.Chart_Temperature);
   View.Model.Hovered_Hour := 5;
   Render_Once (View, UI_St, Map);
   Write_PPM ("build/weather-metric.ppm");

   --  Screenshot 4: Default Denver view in Dark theme (CuBit_Alloy_Dark)
   M.Select_City (View.Model, 1);
   V.Sync_Combo (View);
   M.Set_Units (View.Model, M.Units_Imperial);
   M.Set_Chart (View.Model, M.Chart_Temperature);
   View.Model.Hovered_Hour := 0;
   View.Scroll_Y := 0;
   Render_Once (View, UI_St, Map, Colors => CuBit.UI.CuBit_Alloy_Dark);
   Write_PPM ("build/weather-after-dark.ppm", W, H);

   --  Screenshot 5: Narrow Light theme (720x480)
   FB := [others => 0];
   View.Scroll_Y := 0;
   Render_Once (View, UI_St, Map, Colors => CuBit.UI.CuBit_Alloy, AW => 720, AH => 480);
   Write_PPM ("build/weather-after-narrow.ppm", 720, 480);

   --  Restore full 1040x716 Light frame before partial-damage test.
   FB := [others => 0];
   M.Select_City (View.Model, 3);
   V.Sync_Combo (View);
   M.Set_Units (View.Model, M.Units_Metric);
   M.Set_Chart (View.Model, M.Chart_Temperature);
   View.Model.Hovered_Hour := 5;
   View.Scroll_Y := 0;
   Render_Once (View, UI_St, Map);

   --  8. Partial-damage hover on Precip % tab must NOT erase top toolbar or other widgets!
   declare
      Precip_R   : constant CuBit.UI.Rect := CuBit.UI.Controls.Bounds (Map, 31);
      Top_Before : Unsigned_64 := 0;
      Top_After  : Unsigned_64 := 0;
      Full       : constant CuBit.UI.Rect := (0, 0, W, H);
      Act        : V.Host_Action;
   begin
      for Y in 0 .. 44 loop
         for X in 0 .. W - 1 loop
            Top_Before := Top_Before + Unsigned_64 (FB (Y * W + X));
         end loop;
      end loop;
      CuBit.UI.State.Set_Pointer (UI_St, Precip_R.x + 10, Precip_R.y + 10, down => False);
      CuBit.UI.State.Begin_Frame (UI_St);
      CuBit.UI.Controls.Clear (Map);
      V.Render
        (View, CuBit.UI.With_Repair_Clip (Make_Canvas, Precip_R),
         UI_St, Map, Full, Full, CuBit.UI.CuBit_Alloy, Act);
      CuBit.UI.State.Finish_Frame (UI_St);
      pragma Unreferenced (Act);
      for Y in 0 .. 44 loop
         for X in 0 .. W - 1 loop
            Top_After := Top_After + Unsigned_64 (FB (Y * W + X));
         end loop;
      end loop;
      Check ("Partial-damage hover on Precip % preserves top toolbar pixels & Refresh hitbox",
             not CuBit.UI.Is_Empty (Precip_R)
             and then Top_After = Top_Before
             and then not CuBit.UI.Is_Empty (CuBit.UI.Controls.Bounds (Map, 11)));
   end;

   --  8b. Layer 1 viewport-matrix, non-blank Current Conditions, & full Layout_Healthy audit.
   declare
      procedure Audit_Size
        (AW, AH   : Positive;
         Theme    : CuBit.UI.Theme;
         Tag      : String;
         Chart    : M.Chart_Mode := M.Chart_Temperature;
         City     : M.City_Index := 1;
         Scroll_Y : Natural := 0)
      is
         Bounds : constant CuBit.UI.Rect := (0, 0, AW, AH);
         C      : constant CuBit.UI.Canvas :=
           (addr => FB (0)'Address, width => AW, height => AH, pitch => W * 4, others => <>);
         Act    : V.Host_Action;
         Colors : Natural;
         Res    : CuBit.UI.Test_Audit.Layout_Audit_Result;
      begin
         FB := [others => 0];
         M.Select_City (View.Model, City);
         V.Sync_Combo (View);
         M.Set_Units (View.Model, M.Units_Imperial);
         M.Set_Chart (View.Model, Chart);
         View.Model.Hovered_Hour := 0;
         View.Scroll_Y := Scroll_Y;
         View.Add_Modal := False;
         CuBit.UI.Accessibility.Reset (A11y);
         Map.a11y := A11y'Unchecked_Access;
         CuBit.UI.Reset_Truncation_Audit (Enable => True);
         CuBit.UI.State.Begin_Frame (UI_St);
         CuBit.UI.Controls.Clear (Map);
         V.Render (View, C, UI_St, Map, Bounds, Bounds, Theme, Act);
         CuBit.UI.State.Finish_Frame (UI_St);
         Res := CuBit.UI.Test_Audit.Audit_Layout (View.Layout, Map, A11y);
         Map.a11y := null;
         pragma Unreferenced (Act);
         --  Current Conditions hero interior (catches blank icon/temp regression!).
         Colors := CuBit.UI.Test_Audit.Region_Distinct_Colors
           (FB (0)'Address, W * 4, AW, AH, (18, 92, (AW * 44) / 100, 96));
         Put_Line
           ("  [AUDIT] Weather " & Tag & ": current_conditions_colors=" & Natural'Image (Colors)
            & " layout=" & CuBit.UI.Test_Audit.Layout_Audit_Summary (Res));
         CuBit.UI.Reset_Truncation_Audit (Enable => False);
         Check ("Weather " & Tag & " Layout_Healthy (0 overlaps, 0 truncations, fits, a11y)",
                CuBit.UI.Test_Audit.Healthy (Res));
         if Scroll_Y = 0 then
            Check ("Weather " & Tag & " Current Conditions renders weather graphic & temperature (non-blank)",
                   Colors >= 10);
         end if;
      end Audit_Size;
   begin
      Audit_Size (1040, 716, CuBit.UI.CuBit_Alloy,      "default 1040x716 Light");
      Audit_Size (1040, 716, CuBit.UI.CuBit_Alloy_Dark, "default 1040x716 Dark");
      Audit_Size (960,  640, CuBit.UI.CuBit_Alloy,      "default 960x640 Light");
      Audit_Size (960,  640, CuBit.UI.CuBit_Alloy_Dark, "default 960x640 Dark");
      Audit_Size (720,  480, CuBit.UI.CuBit_Alloy,      "narrow 720x480 Light");
      Audit_Size (720,  480, CuBit.UI.CuBit_Alloy_Dark, "narrow 720x480 Dark");
      Audit_Size (720,  480, CuBit.UI.CuBit_Alloy,      "narrow 720x480 Light scrolled",
                  Scroll_Y => 400);
      Audit_Size (960,  640, CuBit.UI.CuBit_Alloy,      "aviation 960x640 Light",
                  Chart => M.Chart_Aviation, City => 2);
      Audit_Size (720,  480, CuBit.UI.CuBit_Alloy_Dark, "aviation 720x480 Dark",
                  Chart => M.Chart_Aviation, City => 2);

      --  Verify Add Location modal layout & zero background overlap in Audit_Layout.
      declare
         Bounds : constant CuBit.UI.Rect := (0, 0, 960, 640);
         C      : constant CuBit.UI.Canvas :=
           (addr => FB (0)'Address, width => 960, height => 640, pitch => W * 4, others => <>);
         Act    : V.Host_Action;
         Res    : CuBit.UI.Test_Audit.Layout_Audit_Result;
      begin
         View.Add_Modal := True;
         CuBit.UI.Accessibility.Reset (A11y);
         Map.a11y := A11y'Unchecked_Access;
         CuBit.UI.Reset_Truncation_Audit (Enable => True);
         CuBit.UI.State.Begin_Frame (UI_St);
         CuBit.UI.Controls.Clear (Map);
         V.Render (View, C, UI_St, Map, Bounds, Bounds, CuBit.UI.CuBit_Alloy, Act);
         CuBit.UI.State.Finish_Frame (UI_St);
         Res := CuBit.UI.Test_Audit.Audit_Layout (View.Modal_Layout, Map, A11y);
         Map.a11y := null;
         View.Add_Modal := False;
         pragma Unreferenced (Act);
         Put_Line ("  [AUDIT] Weather Add-Location modal: layout=" & CuBit.UI.Test_Audit.Layout_Audit_Summary (Res));
         CuBit.UI.Reset_Truncation_Audit (Enable => False);
         Check ("Weather Add-Location modal Layout_Healthy (zero background overlap)",
                CuBit.UI.Test_Audit.Healthy (Res));
      end;
   end;

   --  9. CuBit.Location: ZIP code resolution, Geo-IP JSON parsing, Encode/Decode & Weather sync
   declare
      Loc, Loc2 : CuBit.Location.Location_Record;
      OK, Chg   : Boolean := False;
      Idx       : M.City_Index := 1;
      Added     : Boolean := False;
   begin
      CuBit.Location.Resolve_Query ("98101", Loc, OK);
      Check ("ZIP 98101 resolves to Seattle, WA / KSEA / America/Los_Angeles",
             OK and then CuBit.Location.Name_Text (Loc) = "Seattle, WA"
             and then Loc.ICAO = "KSEA"
             and then CuBit.Location.TZ_Text (Loc) = "America/Los_Angeles");

      CuBit.Location.Resolve_Query ("85001", Loc, OK);
      Check ("ZIP 85001 resolves to Phoenix, AZ / KPHX / America/Phoenix (no DST)",
             OK and then CuBit.Location.Name_Text (Loc) = "Phoenix, AZ"
             and then CuBit.Location.TZ_Text (Loc) = "America/Phoenix");

      CuBit.Location.Resolve_Query ("10001", Loc, OK);
      Check ("ZIP 10001 resolves to New York, NY / KJFK / America/New_York",
             OK and then CuBit.Location.Name_Text (Loc) = "New York, NY"
             and then CuBit.Location.TZ_Text (Loc) = "America/New_York");

      declare
         Wire : constant String := CuBit.Location.Encode (Loc);
      begin
         CuBit.Location.Decode (Wire, Loc2, OK);
         Check ("system.location Encode/Decode round-trips cleanly",
                OK and then CuBit.Location.Name_Text (Loc2) = "New York, NY"
                and then CuBit.Location.Postal_Text (Loc2) = "10001"
                and then Loc2.ICAO = "KJFK"
                and then CuBit.Location.TZ_Text (Loc2) = "America/New_York");
      end;

      CuBit.Location.Parse_GeoIP_JSON
        ("{""city"":""Boulder"",""region"":""Colorado"",""country_code"":""US"","
         & """latitude"":""40.0150"",""longitude"":""-105.2705"",""timezone"":""America/Denver""}",
         Loc, OK);
      Check ("Parse_GeoIP_JSON parses get.geojs.io payload + nearest ICAO KBJC",
             OK and then Contains (CuBit.Location.Name_Text (Loc), "Boulder")
             and then Loc.ICAO = "KBJC"
             and then CuBit.Location.TZ_Text (Loc) = "America/Denver");

      CuBit.Location.Parse_GeoIP_JSON ("{""invalid"":true}", Loc2, OK);
      Check ("Parse_GeoIP_JSON safely rejects malformed/missing coordinates", not OK);

      M.Apply_System_Location (S, Loc, Chg);
      Check ("Weather Apply_System_Location switches active city to Boulder",
             Chg and then Contains (S.Cities (S.Active_City).Name (1 .. S.Cities (S.Active_City).Name_Len), "Boulder")
             and then S.Cities (S.Active_City).Aviation.ICAO = "KBJC");

      M.Add_City_By_Query (S, "94102", Added, Idx);
      Check ("Weather Add_City_By_Query resolves 5-digit US ZIP 94102 -> San Francisco, CA",
             Added and then S.Cities (Idx).Aviation.ICAO = "KSFO");
   end;

   Put_Line ("=== Summary:" & Natural'Image (Passed) & " passed," & Natural'Image (Failed) & " failed ===");
   if Failed > 0 then
      raise Program_Error with "Weather_App_Tests failed";
   end if;
end Weather_App_Tests;
