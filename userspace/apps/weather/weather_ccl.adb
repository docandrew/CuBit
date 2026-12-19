------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Implementation of Weather_CCL RPC handlers and com.cubit-os.weather.forecast
--  outlet serialization.
------------------------------------------------------------------------------
pragma Ada_2022;

package body Weather_CCL is
   use Weather_Model;

   procedure Append (Buf : in out String; Len : in out Natural; Text : String) is
      Avail : constant Natural := (if Len < Buf'Length then Buf'Length - Len else 0);
      N     : constant Natural := Natural'Min (Avail, Text'Length);
   begin
      if N > 0 then
         Buf (Buf'First + Len .. Buf'First + Len + N - 1) := Text (Text'First .. Text'First + N - 1);
         Len := Len + N;
      end if;
   end Append;

   procedure Append_Line (Buf : in out String; Len : in out Natural; Text : String) is
   begin
      Append (Buf, Len, Text);
      Append (Buf, Len, [1 => ASCII.LF]);
   end Append_Line;

   function Int_Img (V : Integer) return String is
      Raw : constant String := Integer'Image (V);
   begin
      if Raw'Length > 0 and then Raw (Raw'First) = ' ' then
         return Raw (Raw'First + 1 .. Raw'Last);
      end if;
      return Raw;
   end Int_Img;

   function To_Lower (S : String) return String is
      R : String (S'Range) := S;
   begin
      for I in R'Range loop
         if R (I) in 'A' .. 'Z' then
            R (I) := Character'Val (Character'Pos (R (I)) + 32);
         end if;
      end loop;
      return R;
   end To_Lower;

   procedure Format_Forecast_Outlet
     (S      : Weather_Model.Weather_State;
      Buffer : out String;
      Length : out Natural)
   is
      C : City_Weather renames S.Cities (S.Active_City);
      U_Tag : constant String := (if S.Units = Units_Imperial then "imperial" else "metric");
   begin
      Buffer := [others => ' '];
      Length := 0;
      if S.Count = 0 then
         return;
      end if;

      Append_Line (Buffer, Length,
        "WEATHER_CITY|"
        & C.Name (1 .. C.Name_Len) & "|"
        & C.Aviation.ICAO & "|"
        & Flight_Cat_Label (C.Aviation.Flight_Cat) & "|"
        & U_Tag & "|"
        & Int_Img (C.Temp_C10) & "|"
        & Int_Img (C.WMO_Code) & "|"
        & Condition_Label (C.Cond));

      for I in Day_Index loop
         declare
            D : Daily_Forecast renames C.Daily (I);
         begin
            Append_Line (Buffer, Length,
              "DAY|"
              & D.ISO_Date & "|"
              & Int_Img (D.WMO_Code) & "|"
              & Condition_Label (D.Cond) & "|"
              & Int_Img (D.Low_C10) & "|"
              & Int_Img (D.High_C10) & "|"
              & Int_Img (D.Precip_Pct) & "|"
              & Int_Img (D.Wind_Kph10) & "|"
              & Int_Img (D.Wind_Deg));
         end;
      end loop;

      Append_Line (Buffer, Length,
        "AVIATION|"
        & C.Aviation.ICAO & "|"
        & Flight_Cat_Label (C.Aviation.Flight_Cat) & "|"
        & Int_Img (C.Aviation.Ceiling_Ft) & "|"
        & Int_Img (C.Aviation.Vis_SM10) & "|"
        & Int_Img (C.Aviation.Wind_Deg) & "|"
        & Int_Img (C.Aviation.Wind_Kt) & "|"
        & Int_Img (C.Aviation.Gust_Kt) & "|"
        & Int_Img (C.Aviation.Altimeter_In100) & "|"
        & C.Aviation.Raw_METAR (1 .. C.Aviation.Raw_METAR_Len));
   end Format_Forecast_Outlet;

   procedure Dispatch
     (S      : in out Weather_Model.Weather_State;
      Op     : String;
      Arg    : String;
      Result : out RPC_Result)
   is
      Op_L : constant String := To_Lower (Op);
      C    : City_Weather renames S.Cities (S.Active_City);
   begin
      Result := (OK => False, Refresh_Pending => False, Body_Text => [others => ' '], Body_Len => 0);

      if S.Count = 0 then
         Append_Line (Result.Body_Text, Result.Body_Len, "error: no locations configured");
         return;
      end if;

      if Op_L = "weather.current" then
         Result.OK := True;
         Append_Line (Result.Body_Text, Result.Body_Len,
           "city=" & C.Name (1 .. C.Name_Len));
         Append_Line (Result.Body_Text, Result.Body_Len,
           "temp=" & Format_Temp (C.Temp_C10, S.Units)
           & " feels=" & Format_Temp (C.Feels_C10, S.Units)
           & " cond=" & Condition_Label (C.Cond));
         Append_Line (Result.Body_Text, Result.Body_Len,
           "wind=" & Format_Wind (C.Wind_Kph10, C.Wind_Deg, S.Units)
           & " humidity=" & Int_Img (C.Humidity_Pct) & "%"
           & " precip=" & Int_Img (C.Precip_Pct) & "%"
           & " pressure=" & Format_Pressure (C.Pressure_Hpa, C.Aviation.Altimeter_In100, S.Units));
         Append_Line (Result.Body_Text, Result.Body_Len,
           "uv=" & UV_Label (C.UV_Index) & " aqi=" & AQI_Label (C.AQI)
           & " icao=" & C.Aviation.ICAO
           & " flight_cat=" & Flight_Cat_Label (C.Aviation.Flight_Cat));

      elsif Op_L = "weather.forecast" then
         Result.OK := True;
         Format_Forecast_Outlet (S, Result.Body_Text, Result.Body_Len);

      elsif Op_L = "weather.hourly" then
         Result.OK := True;
         for I in Hour_Index loop
            declare
               H : Hourly_Point renames C.Hourly (I);
            begin
               Append_Line (Result.Body_Text, Result.Body_Len,
                 H.Hour_Label (1 .. H.Hour_Len) & "|"
                 & Format_Temp (H.Temp_C10, S.Units) & "|"
                 & Int_Img (H.Precip_Pct) & "%|"
                 & Format_Wind_Speed (H.Wind_Kph10, S.Units));
            end;
         end loop;

      elsif Op_L = "weather.aviation" then
         Result.OK := True;
         Append_Line (Result.Body_Text, Result.Body_Len,
           "icao=" & C.Aviation.ICAO
           & " flight_cat=" & Flight_Cat_Label (C.Aviation.Flight_Cat)
           & " observed=" & C.Aviation.Observed_UTC (1 .. C.Aviation.Obs_Len));
         Append_Line (Result.Body_Text, Result.Body_Len,
           "ceiling=" & Format_Ceiling (C.Aviation)
           & " vis=" & Int_Img (C.Aviation.Vis_SM10 / 10) & "." & Int_Img (C.Aviation.Vis_SM10 mod 10) & "SM"
           & " altimeter=" & Format_Altimeter (C.Aviation.Altimeter_In100)
           & " density_alt=" & Int_Img (C.Aviation.Density_Alt_Ft) & "ft");
         Append_Line (Result.Body_Text, Result.Body_Len,
           "metar=" & C.Aviation.Raw_METAR (1 .. C.Aviation.Raw_METAR_Len));
         if C.Aviation.Raw_TAF_Len > 0 then
            Append_Line (Result.Body_Text, Result.Body_Len,
              "taf=" & C.Aviation.Raw_TAF (1 .. C.Aviation.Raw_TAF_Len));
         end if;

      elsif Op_L = "weather.locations" then
         Result.OK := True;
         for I in 1 .. S.Count loop
            Append_Line (Result.Body_Text, Result.Body_Len,
              (if I = S.Active_City then "*" else " ")
              & Int_Img (I) & "|"
              & S.Cities (I).Name (1 .. S.Cities (I).Name_Len) & "|"
              & S.Cities (I).Aviation.ICAO & "|"
              & Flight_Cat_Label (S.Cities (I).Aviation.Flight_Cat) & "|"
              & Format_Temp (S.Cities (I).Temp_C10, S.Units));
         end loop;

      elsif Op_L = "weather.add-location" then
         declare
            Added : Boolean;
            Idx   : City_Index;
         begin
            Add_City_By_Query (S, Arg, Added, Idx);
            if Added then
               Result.OK := True;
               Result.Refresh_Pending := True;
               Append_Line (Result.Body_Text, Result.Body_Len,
                 "selected=" & Int_Img (Idx) & "|"
                 & S.Cities (Idx).Name (1 .. S.Cities (Idx).Name_Len)
                 & "|" & S.Cities (Idx).Aviation.ICAO);
            else
               Append_Line (Result.Body_Text, Result.Body_Len, "error: could not add location");
            end if;
         end;

      elsif Op_L = "weather.set-location" then
         declare
            Idx : Natural := 0;
         begin
            --  Allow numeric 1-based index or city/ICAO substring.
            if Arg'Length = 1 and then Arg (Arg'First) in '1' .. '9' then
               Idx := Character'Pos (Arg (Arg'First)) - Character'Pos ('0');
            elsif Arg'Length = 2 and then Arg (Arg'First) in '1' .. '9'
              and then Arg (Arg'First + 1) in '0' .. '9'
            then
               Idx := (Character'Pos (Arg (Arg'First)) - Character'Pos ('0')) * 10
                    + (Character'Pos (Arg (Arg'First + 1)) - Character'Pos ('0'));
            else
               Idx := Find_City (S, Arg);
            end if;
            if Idx >= 1 and then Idx <= S.Count then
               Select_City (S, Idx);
               Result.OK := True;
               Append_Line (Result.Body_Text, Result.Body_Len,
                 "active=" & S.Cities (S.Active_City).Name (1 .. S.Cities (S.Active_City).Name_Len));
            else
               Append_Line (Result.Body_Text, Result.Body_Len, "error: unknown location");
            end if;
         end;

      elsif Op_L = "weather.set-units" then
         declare
            A : constant String := To_Lower (Arg);
         begin
            if A = "imperial" or else A = "f" or else A = "us" then
               Set_Units (S, Units_Imperial);
               Result.OK := True;
               Append_Line (Result.Body_Text, Result.Body_Len, "units=imperial");
            elsif A = "metric" or else A = "c" or else A = "si" then
               Set_Units (S, Units_Metric);
               Result.OK := True;
               Append_Line (Result.Body_Text, Result.Body_Len, "units=metric");
            else
               Append_Line (Result.Body_Text, Result.Body_Len, "error: expected 'imperial' or 'metric'");
            end if;
         end;

      elsif Op_L = "weather.refresh" then
         S.Cities (S.Active_City).Freshness := Fresh_Updating;
         S.Last_Revision := S.Last_Revision + 1;
         Result.OK := True;
         Result.Refresh_Pending := True;
         Append_Line (Result.Body_Text, Result.Body_Len,
           "refresh_queued=" & C.Name (1 .. C.Name_Len) & "|" & C.Aviation.ICAO);

      else
         Append_Line (Result.Body_Text, Result.Body_Len, "error: unknown operation '" & Op & "'");
      end if;
   end Dispatch;
end Weather_CCL;
