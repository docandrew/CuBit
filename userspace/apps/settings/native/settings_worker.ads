------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Non-blocking background worker for settings.app backed by
--  CuBit.UI.Async_Worker. Handles bounded HTTPS Geo-IP detection via tls.svc
--  (get.geojs.io:443), CPU power telemetry/profile via power.svc, system
--  snapshots via snapshots.svc, and local builder key status/init via
--  secrets.svc — keeping settings.app's UI loop strictly non-blocking.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Handles;
with CuBit.Location;
with Settings_Model;

package Settings_Worker is
   type Job_Kind is
     (Job_None,
      Job_Detect_GeoIP,
      Job_Refresh_Power,
      Job_Set_Power_Profile,
      Job_Refresh_System,
      Job_Snapshot_Record,
      Job_Snapshot_Star,
      Job_Snapshot_GC,
      Job_Init_Builder_Key);

   type Job_Request is record
      Kind        : Job_Kind := Job_None;
      Profile     : Settings_Model.Power_Profile := Settings_Model.Profile_Balanced;
      Snap_Number : Natural := 0;
   end record;

   Max_List_Text : constant := 2048;

   type Job_Result is record
      Kind           : Job_Kind := Job_None;
      OK             : Boolean := False;
      Geo_Loc        : CuBit.Location.Location_Record := CuBit.Location.Default_Location;
      Power          : Settings_Model.Power_Telemetry;
      Profile        : Settings_Model.Power_Profile := Settings_Model.Profile_Balanced;
      Snap_Available : Boolean := False;
      Snap_Control   : Boolean := False;
      Snap_Current   : Natural := 0;
      Snap_Text      : String (1 .. Max_List_Text) := [others => ' '];
      Snap_Text_Len  : Natural range 0 .. Max_List_Text := 0;
      Builder_Avail  : Boolean := False;
      Builder_Ready  : Boolean := False;
      Message        : Settings_Model.Short_Line;
   end record;

   procedure Bind_Endpoints
     (TLS_EP          : CuBit.Handles.Endpoint;
      Power_Prof_EP   : CuBit.Handles.Endpoint;
      Power_Src_EP    : CuBit.Handles.Endpoint;
      Snap_Obs_EP     : CuBit.Handles.Endpoint;
      Snap_Ctrl_EP    : CuBit.Handles.Endpoint;
      Secrets_EP      : CuBit.Handles.Endpoint);

   procedure Start (Started : out Boolean);
   procedure Stop;
   procedure Submit (Job : Job_Request; Accepted : out Boolean);
   procedure Take_Result (Res : out Job_Result; Available : out Boolean);
end Settings_Worker;
