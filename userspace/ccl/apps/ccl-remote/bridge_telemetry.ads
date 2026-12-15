------------------------------------------------------------------------------
--  CuBit Bridge
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Live host CPU/RAM telemetry (CuBit.CPU_Times), default metrics.svc system
--  series publication (CuBit.Metrics), and live netstack.svc socket table
--  inspection (CuBit.Net_Management.Socket_List) for CuBit Bridge (BRIDGE-002 M3).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Bridge_Policy;

package Bridge_Telemetry is
   package BP renames Bridge_Policy;

   --  Sample live CPU/RAM/socket telemetry and publish default system series
   --  to metrics.svc (rate-limited to every 2s). Safe to call from main loop.
   procedure Tick (Zone_Count : Natural := 0; Proc_Count : Natural := 0);

   --  Append JSON object body for `"host_telemetry":{...}` and `"sockets":[...]`,
   --  filtering sockets server-side by SPARK-proved Bridge_Policy.Zone_Visible.
   procedure Append_Telemetry_And_Sockets_JSON
     (Buf        : in out String;
      Len        : in out Natural;
      Vis        : BP.Visibility_Mode;
      Viewer_Dom : Unsigned_64);

end Bridge_Telemetry;
