------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Non-blocking background HTTPS worker for weather.app over tls.svc.
--
--  @description
--  Spawns a dedicated worker thread that sleeps at 0% CPU on a futex event
--  until Request_Refresh is called, then fetches live Open-Meteo JSON
--  (api.open-meteo.com:443) and NOAA Aviation Weather Center METAR/TAF
--  (aviationweather.gov:443) via tls.svc without ever blocking the UI thread.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Handles;
with Weather_Model;

package Weather_Net is
   procedure Start (TLS_Endpoint : CuBit.Handles.Endpoint; Started : out Boolean);
   procedure Stop;

   --  Queue a non-blocking live refresh for City_Idx. If the worker is busy
   --  or TLS is unavailable, returns immediately without stalling the UI.
   procedure Request_Refresh
     (City_Idx : Weather_Model.City_Index;
      Snapshot : Weather_Model.City_Weather);

   --  Poll for a completed background refresh (lock-free atomic check first,
   --  zero blocking). Copies updated City into Target when Ready = True.
   procedure Take_Completed
     (City_Idx : out Weather_Model.City_Index;
      Updated  : out Weather_Model.City_Weather;
      Ready    : out Boolean);
end Weather_Net;
