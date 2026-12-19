------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  CCL RPC dispatcher and typed outlet formatters for weather.app.
------------------------------------------------------------------------------
pragma Ada_2022;
with Weather_Model;

package Weather_CCL is
   Max_Response_Len : constant := 4096;

   type RPC_Result is record
      OK              : Boolean := False;
      Refresh_Pending : Boolean := False;
      Body_Text       : String (1 .. Max_Response_Len) := [others => ' '];
      Body_Len        : Natural := 0;
   end record;

   --  Dispatch one CCL RPC operation ("weather.current", "weather.forecast",
   --  "weather.hourly", "weather.aviation", "weather.locations",
   --  "weather.add-location", "weather.set-location", "weather.set-units",
   --  "weather.refresh").
   procedure Dispatch
     (S      : in out Weather_Model.Weather_State;
      Op     : String;
      Arg    : String;
      Result : out RPC_Result);

   --  Format the typed com.cubit-os.weather.forecast outlet payload consumed by
   --  calendar.app and CLI tools.
   procedure Format_Forecast_Outlet
     (S      : Weather_Model.Weather_State;
      Buffer : out String;
      Length : out Natural);
end Weather_CCL;
