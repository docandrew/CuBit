------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Native Weather & Aviation application (weather.app, APP-010.3):
--  instant offline-first cached startup, non-blocking Open-Meteo + NOAA AWC
--  METAR/TAF refresh via tls.svc, native CVIF vector weather icons & wind
--  compass, and typed com.cubit-os.weather.forecast outlet for calendar.app.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with CuBit.Console_Route;
with CuBit.Control_Events;
with CuBit.Foundation;
with CuBit.Foundation.App;
with CuBit.Foundation.Runtime;
with CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Handles.Services;
with CuBit.Handles.Startup;
with CuBit.Interface_Activation;
with CuBit.Interface_Client;
with CuBit.Kernel_ABI;
with CuBit.Location;
with CuBit.Logging;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Metrics;
with CuBit.Monotonic;
with CuBit.Process_Calls;
with CuBit.Settings;
with CuBit.Streams;
with CuBit.UI;
with CuBit.UI.App;
with CuBit.UI.Controls;
with CuBit.UI.Input;
with CuBit.UI.State;
with Startup;
with UI_Desktop_Service;
with Weather_CCL;
with Weather_Model;
with Weather_Net;
with Weather_View;

procedure Main is
   use ASCII;
   package M    renames Weather_Model;
   package V    renames Weather_View;
   package H    renames CuBit.Handles;
   package HIPC renames CuBit.Handles.IPC;
   package IA   renames CuBit.Interface_Activation;
   package ABI  renames CuBit.Kernel_ABI;
   package MO   renames CuBit.Handles.Memory_Objects;
   package RT   renames CuBit.Foundation.Runtime;
   package Units_Setting   renames Startup.Settings.Weather_App_Units;
   package City_Setting    renames Startup.Settings.Weather_App_City;
   package Sys_Loc_Setting renames Startup.Settings.System_Location;
   package Auto_TZ_Setting  renames Startup.Settings.System_Location_Auto_Tz;
   package TZ_Setting       renames Startup.Settings.Clock_Time_Zone;
   use type CuBit.Streams.StreamId, V.Host_Action, CuBit.Settings.Outcome,
            M.Unit_System, H.Endpoint, CuBit.UI.App.Open_Result,
            CuBit.UI.Input.Close_Reason, CuBit.Location.Location_Record,
            M.Data_Freshness, CuBit.Control_Events.Event_Kind,
            CuBit.Control_Events.Control_Kind;

   INITIAL_WIDTH  : constant Positive := 960;
   INITIAL_HEIGHT : constant Positive := 640;
   MIN_WIDTH      : constant Positive := 720;
   MIN_HEIGHT     : constant Positive := 480;

   Render_Series : constant CuBit.Metrics.Series :=
     CuBit.Metrics.Series_Named
       ("weather-app.render_us", CuBit.Metrics.Distribution, CuBit.Metrics.Microseconds);

   Win      : CuBit.UI.App.Window;
   UI_St    : CuBit.UI.State.UI_State;
   Controls : CuBit.UI.Controls.Control_Map;
   View     : aliased V.View_State;

   Forecast_Outlet  : CuBit.Streams.StreamId := CuBit.Streams.NO_STREAM;
   Events_Outlet    : CuBit.Streams.StreamId := CuBit.Streams.NO_STREAM;
   Net_Started      : Boolean := False;
   Refresh_Active   : Boolean := False;
   Pending_Action   : V.Host_Action := V.Action_None;
   Last_Sys_Loc     : CuBit.Location.Location_Record := CuBit.Location.Default_Location;
   Last_Loc_Poll_Ms : Unsigned_64 := 0;
   Procmgr_EP       : H.Endpoint := H.No_Endpoint;
   On_Demand_Mode   : Boolean := False;
   Promote_Pending  : Boolean := False;
   Stop_Requested   : Boolean := False;

   function Unwrap_Endpoint (Opt : H.Startup.Optional_Endpoint) return H.Endpoint is
     (if Opt.Present then Opt.Value else H.No_Endpoint);

   procedure Publish_Forecast_Outlet is
      Buf : String (1 .. 2048);
      Len : Natural := 0;
   begin
      Weather_CCL.Format_Forecast_Outlet (View.Model, Buf, Len);
      if Len > 0 and then Forecast_Outlet /= CuBit.Streams.NO_STREAM then
         CuBit.Streams.streamPrint (Forecast_Outlet, Buf (1 .. Len));
      end if;
   end Publish_Forecast_Outlet;

   procedure Emit_Event (Kind : String) is
      C : M.City_Weather renames View.Model.Cities (View.Model.Active_City);
   begin
      if Events_Outlet = CuBit.Streams.NO_STREAM then
         return;
      end if;
      CuBit.Streams.streamPrint
        (Events_Outlet,
         "event=" & Kind
         & " city=" & C.Name (1 .. C.Name_Len)
         & " icao=" & C.Aviation.ICAO
         & " cat=" & M.Flight_Cat_Label (C.Aviation.Flight_Cat) & LF);
   end Emit_Event;

   procedure Sync_From_System_Location (Changed : out Boolean) is
      S_Read : constant Sys_Loc_Setting.Reading := Sys_Loc_Setting.Read;
      Loc    : CuBit.Location.Location_Record;
      OK     : Boolean := False;
      App_Ch : Boolean := False;
   begin
      Changed := False;
      if S_Read.Kind = CuBit.Settings.Present then
         CuBit.Location.Decode (CuBit.Settings.Image (S_Read.Item), Loc, OK);
         if OK and then Loc /= Last_Sys_Loc then
            Last_Sys_Loc := Loc;
            M.Apply_System_Location (View.Model, Loc, App_Ch);
            V.Sync_Combo (View);
            Changed := App_Ch;
         end if;
      end if;
   end Sync_From_System_Location;

   procedure Load_Settings is
      U_Read  : constant Units_Setting.Reading := Units_Setting.Read;
      S_Read  : constant Sys_Loc_Setting.Reading := Sys_Loc_Setting.Read;
      C_Read  : constant City_Setting.Reading  := City_Setting.Read;
      Loc     : CuBit.Location.Location_Record;
      Loc_OK  : Boolean := False;
      Loc_Chg : Boolean := False;
   begin
      if U_Read.Kind = CuBit.Settings.Present then
         declare
            Val : constant String := CuBit.Settings.Image (U_Read.Item);
         begin
            if Val = "metric" then
               M.Set_Units (View.Model, M.Units_Metric);
            elsif Val = "imperial" then
               M.Set_Units (View.Model, M.Units_Imperial);
            end if;
         end;
      end if;

      --  Prefer the unified system.location (Settings > Region & Time) so
      --  Weather and Calendar always start on the exact same location.
      if S_Read.Kind = CuBit.Settings.Present then
         CuBit.Location.Decode (CuBit.Settings.Image (S_Read.Item), Loc, Loc_OK);
         if Loc_OK then
            Last_Sys_Loc := Loc;
            M.Apply_System_Location (View.Model, Loc, Loc_Chg);
            pragma Unreferenced (Loc_Chg);
            V.Sync_Combo (View);
            return;
         end if;
      end if;

      if C_Read.Kind = CuBit.Settings.Present then
         declare
            Val : constant String := CuBit.Settings.Image (C_Read.Item);
            Idx : constant Natural := M.Find_City (View.Model, Val);
         begin
            if Idx >= 1 and then Idx <= View.Model.Count then
               M.Select_City (View.Model, Idx);
               V.Sync_Combo (View);
            end if;
         end;
      end if;
   end Load_Settings;

   procedure Save_Units is
      Val    : constant String := (if View.Model.Units = M.Units_Imperial then "imperial" else "metric");
      Ignore : CuBit.Settings.Change_Outcome;
   begin
      Units_Setting.Write (CuBit.Settings.To_Text (Val), Ignore);
   end Save_Units;

   procedure Save_City is
      C      : M.City_Weather renames View.Model.Cities (View.Model.Active_City);
      Name_S : constant String := C.Name (1 .. C.Name_Len);
      Loc    : CuBit.Location.Location_Record;
      OK     : Boolean := False;
      A_Read : constant Auto_TZ_Setting.Reading := Auto_TZ_Setting.Read;
      Auto   : Boolean := True;
      Ignore : CuBit.Settings.Change_Outcome;
   begin
      City_Setting.Write (CuBit.Settings.To_Text (Name_S), Ignore);
      CuBit.Location.Resolve_Query (Name_S, Loc, OK);
      if not OK then
         CuBit.Location.Resolve_Query (C.Aviation.ICAO, Loc, OK);
      end if;
      if not OK then
         Loc := CuBit.Location.Default_Location;
         Loc.Lat_E2 := C.Lat_E2;
         Loc.Lon_E2 := C.Lon_E2;
         Loc.ICAO := C.Aviation.ICAO;
      end if;
      declare
         N : constant Natural := Natural'Min (Name_S'Length, Loc.Name'Length);
      begin
         Loc.Name := [others => ' '];
         if N > 0 then
            Loc.Name (1 .. N) := Name_S (Name_S'First .. Name_S'First + N - 1);
         end if;
         Loc.Name_Len := N;
         Loc.Lat_E2 := C.Lat_E2;
         Loc.Lon_E2 := C.Lon_E2;
         Loc.ICAO := C.Aviation.ICAO;
         Loc.Valid := True;
      end;
      Last_Sys_Loc := Loc;
      Sys_Loc_Setting.Write (CuBit.Settings.To_Text (CuBit.Location.Encode (Loc)), Ignore);

      if A_Read.Kind = CuBit.Settings.Present then
         declare
            V_S : constant String := CuBit.Settings.Image (A_Read.Item);
         begin
            Auto := (V_S /= "false" and then V_S /= "0" and then V_S /= "off");
         end;
      end if;
      if Auto and then Loc.TZ_Len > 0 then
         TZ_Setting.Write (CuBit.Settings.To_Text (CuBit.Location.TZ_Text (Loc)), Ignore);
      end if;
   end Save_City;

   procedure Handle_Host_Action (Act : V.Host_Action) is
   begin
      case Act is
         when V.Action_None =>
            null;
         when V.Action_Refresh_Requested =>
            Emit_Event ("refresh");
            if Net_Started then
               Refresh_Active := True;
               Weather_Net.Request_Refresh
                 (View.Model.Active_City, View.Model.Cities (View.Model.Active_City));
            else
               View.Model.Cities (View.Model.Active_City).Freshness := M.Fresh_Cached;
            end if;
         when V.Action_Units_Changed =>
            Save_Units;
            Publish_Forecast_Outlet;
            Emit_Event ("units_changed");
         when V.Action_City_Changed =>
            Save_City;
            Publish_Forecast_Outlet;
            Emit_Event ("city_changed");
            if Net_Started then
               Refresh_Active := True;
               Weather_Net.Request_Refresh
                 (View.Model.Active_City, View.Model.Cities (View.Model.Active_City));
            end if;
         when V.Action_State_Changed =>
            null;
         when V.Action_Close =>
            null;
      end case;
   end Handle_Host_Action;

   procedure Render (Win_Arg : in out CuBit.UI.App.Window; Damage : CuBit.UI.Rect) is
      T0     : constant Unsigned_64 := CuBit.Monotonic.Microseconds;
      C      : constant CuBit.UI.Canvas := CuBit.UI.App.Canvas (Win_Arg, Damage);
      Bounds : constant CuBit.UI.Rect := CuBit.UI.App.Full_Rect (Win_Arg);
      Colors : constant CuBit.UI.Theme := CuBit.UI.Current_Theme;
      Act    : V.Host_Action := V.Action_None;
   begin
      CuBit.UI.State.Begin_Frame (UI_St);
      CuBit.UI.Controls.Clear (Controls);
      V.Render (View, C, UI_St, Controls, Bounds, Bounds, Colors, Act);
      CuBit.UI.State.Finish_Frame (UI_St);
      if Act /= V.Action_None then
         Pending_Action := Act;
      end if;
      CuBit.Metrics.Observe (Render_Series, CuBit.Monotonic.Microseconds - T0);
   end Render;

   procedure Handle_Event
     (Win_Arg : in out CuBit.UI.App.Window;
      Event   : CuBit.UI.App.Input_Event;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
      Act      : V.Host_Action := V.Action_None;
      Changed  : Boolean := False;
      Consumed : Boolean := False;
      X, Y     : Natural;
   begin
      if Event.kind = CuBit.UI.Input.INPUT_CLOSE_REQUEST then
         if CuBit.UI.Input.Close_Reason_Of (Event) = CuBit.UI.Input.System_Shutdown then
            Stop_Requested := True;
         end if;
         Running := False;
         return;
      elsif Event.kind = CuBit.UI.App.INPUT_KEY_DOWN then
         V.Handle_Key (View, CuBit.UI.Input.Chord_Of (Event), UI_St, Changed, Act);
      elsif Event.kind = CuBit.UI.App.INPUT_TEXT then
         if Event.payload0 in 32 .. 126 then
            V.Handle_Text (View, [1 => Character'Val (Natural (Event.payload0))], Changed, Act);
         end if;
      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_MOVE then
         X := CuBit.UI.Input.Pointer_X (Event);
         Y := CuBit.UI.Input.Pointer_Y (Event);
         V.Handle_Pointer (View, Controls, UI_St, CuBit.UI.Controls.Pointer_Move, X, Y, Consumed, Changed, Act);
         declare
            Tip_Dmg : CuBit.UI.Rect;
         begin
            V.Pointer_Tooltip (View, Controls, X, Y, CuBit.Monotonic.Milliseconds, Tip_Dmg);
            if not CuBit.UI.Is_Empty (Tip_Dmg) then
               Changed := True;
            end if;
         end;
      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_WHEEL then
         V.Handle_Wheel (View, CuBit.UI.App.Pointer_Wheel_Delta (Event), Changed);
      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_DOWN then
         X := CuBit.UI.Input.Pointer_X (Event);
         Y := CuBit.UI.Input.Pointer_Y (Event);
         V.Handle_Pointer (View, Controls, UI_St, CuBit.UI.Controls.Pointer_Press, X, Y, Consumed, Changed, Act);
      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_UP then
         X := CuBit.UI.Input.Pointer_X (Event);
         Y := CuBit.UI.Input.Pointer_Y (Event);
         V.Handle_Pointer (View, Controls, UI_St, CuBit.UI.Controls.Pointer_Release, X, Y, Consumed, Changed, Act);
      end if;
      if Consumed then
         Changed := True;
      end if;

      if Act = V.Action_Close then
         Running := False;
         return;
      elsif Act /= V.Action_None then
         Handle_Host_Action (Act);
         Changed := True;
      end if;
      if Pending_Action = V.Action_Close then
         Pending_Action := V.Action_None;
         Running := False;
         return;
      elsif Pending_Action /= V.Action_None then
         declare
            P : constant V.Host_Action := Pending_Action;
         begin
            Pending_Action := V.Action_None;
            Handle_Host_Action (P);
            Changed := True;
         end;
      end if;
      if Changed then
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      end if;
   end Handle_Event;

   --  200ms check while live tls.svc refresh is in flight; gentle 3s poll to
   --  catch external system.location updates from Settings > Region & Time.
   function Next_Deadline return Unsigned_64 is
      Now     : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Tip_Due : constant Unsigned_64 := V.Next_Tooltip_Deadline (View);
      Base    : Unsigned_64;
   begin
      if Pending_Action /= V.Action_None then
         return 1;
      elsif Refresh_Active then
         Base := Now + 200;
      else
         Base := (if Last_Loc_Poll_Ms = 0 then Now + 3000 else Last_Loc_Poll_Ms + 3000);
      end if;
      if Tip_Due /= 0 and then Tip_Due < Base then
         return Tip_Due;
      end if;
      return Base;
   end Next_Deadline;

   procedure On_Deadline
     (Win_Arg : in out CuBit.UI.App.Window;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
      Now       : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Done_Idx  : M.City_Index := 1;
      Done_City : M.City_Weather;
      Ready     : Boolean := False;
      Sys_Chg   : Boolean := False;
      Tip_Dmg   : CuBit.UI.Rect;
   begin
      V.Tick_Tooltip (View, Now, Tip_Dmg);
      if not CuBit.UI.Is_Empty (Tip_Dmg) then
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      end if;
      if Pending_Action = V.Action_Close then
         Pending_Action := V.Action_None;
         Running := False;
         return;
      elsif Pending_Action /= V.Action_None then
         declare
            P : constant V.Host_Action := Pending_Action;
         begin
            Pending_Action := V.Action_None;
            Handle_Host_Action (P);
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         end;
      end if;

      Weather_Net.Take_Completed (Done_Idx, Done_City, Ready);
      if Ready and then Done_Idx <= View.Model.Count then
         Refresh_Active := False;
         View.Model.Cities (Done_Idx) := Done_City;
         Publish_Forecast_Outlet;
         Emit_Event ("live_updated");
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      end if;

      if Last_Loc_Poll_Ms = 0 or else Now >= Last_Loc_Poll_Ms + 3000 then
         Last_Loc_Poll_Ms := Now;
         Sync_From_System_Location (Sys_Chg);
         if Sys_Chg then
            Publish_Forecast_Outlet;
            if Net_Started then
               Refresh_Active := True;
               Weather_Net.Request_Refresh
                 (View.Model.Active_City, View.Model.Cities (View.Model.Active_City));
            end if;
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         end if;
      end if;
   end On_Deadline;

   --  COMP-001.3: Non-blocking mailbox RPC pump shared by Headless and GUI modes.
   --  Answers 0-parameter OP_WEATHER_GET_FORECAST (0-bit exfil Read_Only_Feed),
   --  accepts OP_ATTACH_UI desktop endpoint handoff for warm GUI promotion, and
   --  honors procmgr's Control_Events.Stop for graceful idle/shutdown reaping.
   procedure Pump_Mailbox_RPC (In_GUI : Boolean) is
      Sender   : Process_ID := No_Process;
      Req      : Message := NULL_MESSAGE;
      Received : Boolean := False;
   begin
      for I in 1 .. 8 loop
         exit when Stop_Requested or else RT.Stop_Requested;
         RT.Poll_Request (Sender, Req, Received);
         exit when not Received;

         if Req.tag.label = IA.OP_WEATHER_GET_FORECAST then
            declare
               Loan         : MO.Memory := MO.No_Memory;
               Mapped       : System.Address := System.Null_Address;
               Mapped_Bytes : Unsigned_64 := 0;
               Map_OK       : Boolean := False;
               Buf          : String (1 .. 2048);
               Len          : Natural := 0;
               Ans          : Message := NULL_MESSAGE;
            begin
               CuBit.Memory_Loans.Map_Offered
                 (Sender, 2048, True, Loan, Mapped, Mapped_Bytes, Map_OK);
               if Map_OK then
                  Weather_CCL.Format_Forecast_Outlet (View.Model, Buf, Len);
                  declare
                     N   : constant Natural := Natural'Min (Len, 2048);
                     Dst : array (1 .. 2048) of Unsigned_8 with Import, Address => Mapped;
                  begin
                     for K in 1 .. N loop
                        Dst (K) := Unsigned_8 (Character'Pos (Buf (K)));
                     end loop;
                     Ans.tag := (label => ABI.Reply_OK, length => 2,
                                 protocol => 0, ipc => <>, reserved => 0);
                     Ans.words (0) := Unsigned_64 (N);
                     Ans.words (1) :=
                       (if View.Model.Cities (View.Model.Active_City).Freshness = M.Fresh_Live
                        then 1 else 0);
                  end;
                  CuBit.Memory_Loans.Close_Mapped (Loan);
                  RT.Send_Reply (Sender, Ans);
               else
                  Ans.tag := (label => ABI.Reply_Error, length => 0,
                              protocol => 0, ipc => <>, reserved => 0);
                  RT.Send_Reply (Sender, Ans);
               end if;
            end;
            if Net_Started and then not Refresh_Active
              and then View.Model.Cities (View.Model.Active_City).Freshness /= M.Fresh_Live
            then
               Refresh_Active := True;
               Weather_Net.Request_Refresh
                 (View.Model.Active_City, View.Model.Cities (View.Model.Active_City));
            end if;

         elsif Req.tag.label = IA.OP_ATTACH_UI then
            declare
               Offered : constant HIPC.Received_Handles := HIPC.Take_Offered (Sender, 2);
               Ans     : Message := NULL_MESSAGE;
               Ign_C   : HIPC.Close_Result;
               pragma Unreferenced (Ign_C);
            begin
               if In_GUI then
                  for K in 1 .. Offered.Count loop
                     Ign_C := HIPC.Close (HIPC.Carried_At (Offered, K));
                  end loop;
                  Ans.tag := (label => ABI.Reply_OK, length => 0,
                              protocol => 0, ipc => <>, reserved => 0);
                  RT.Send_Reply (Sender, Ans);
               elsif Offered.Count >= 1 then
                  declare
                     Acc : constant HIPC.Accepted_Endpoint :=
                       HIPC.Accept_Endpoint (HIPC.Carried_At (Offered, 1));
                  begin
                     for K in 2 .. Offered.Count loop
                        Ign_C := HIPC.Close (HIPC.Carried_At (Offered, K));
                     end loop;
                     if Acc.OK then
                        UI_Desktop_Service.Attach (Acc.Value);
                        Promote_Pending := True;
                        Ans.tag := (label => ABI.Reply_OK, length => 0,
                                    protocol => 0, ipc => <>, reserved => 0);
                        debugPrint ("weather-app: received OP_ATTACH_UI; promoting to GUI" & LF);
                     else
                        Ign_C := HIPC.Close (HIPC.Carried_At (Offered, 1));
                        Ans.tag := (label => ABI.Reply_Error, length => 0,
                                    protocol => 0, ipc => <>, reserved => 0);
                     end if;
                     RT.Send_Reply (Sender, Ans);
                  end;
               else
                  Ans.tag := (label => ABI.Reply_Error, length => 0,
                              protocol => 0, ipc => <>, reserved => 0);
                  RT.Send_Reply (Sender, Ans);
               end if;
            end;

         else
            RT.Reply_Message (Sender, CuBit.Foundation.Operation_Label (ABI.Reply_Error));
         end if;
         RT.Drain_Carried_Handles (Sender, 2);
      end loop;
   end Pump_Mailbox_RPC;

   procedure On_Deadline_With_RPC
     (Win_Arg : in out CuBit.UI.App.Window;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
   begin
      Pump_Mailbox_RPC (In_GUI => True);
      if Stop_Requested then
         Running := False;
         return;
      end if;
      On_Deadline (Win_Arg, Dirty, Running);
   end On_Deadline_With_RPC;

   procedure On_Activity_RPC
     (Win_Arg : in out CuBit.UI.App.Window;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
      pragma Unreferenced (Win_Arg, Dirty);
   begin
      Pump_Mailbox_RPC (In_GUI => True);
      if Stop_Requested then
         Running := False;
      end if;
   end On_Activity_RPC;

   procedure Run_UI is new CuBit.UI.App.Run
     (ui            => UI_St,
      controls      => Controls,
      Render        => Render,
      Handle_Event  => Handle_Event,
      Next_Deadline => Next_Deadline,
      On_Deadline   => On_Deadline_With_RPC,
      Activity_Wait => True,
      On_Activity   => On_Activity_RPC);

   Announced    : Boolean;
   Open_Outcome : CuBit.UI.App.Open_Result;
   TLS_EP       : H.Endpoint := H.No_Endpoint;
   Strip_Net    : Boolean := False;
   Ready_OK     : Boolean := False;
   Flags        : constant Unsigned_64 :=
     CuBit.UI.App.WINDOW_FLAG_DECORATED or
     CuBit.UI.App.WINDOW_FLAG_RESIZABLE or
     CuBit.UI.App.WINDOW_FLAG_MINIMIZABLE or
     CuBit.UI.App.WINDOW_FLAG_MAXIMIZABLE or
     CuBit.UI.App.WINDOW_FLAG_CLOSEABLE;

   procedure Run_GUI_Session is
   begin
      CuBit.UI.App.Open
        (Win, INITIAL_WIDTH, INITIAL_HEIGHT, Flags, Open_Outcome,
         Title => "Weather",
         protected_frames => True,
         minimum_width => MIN_WIDTH,
         minimum_height => MIN_HEIGHT);
      if Open_Outcome /= CuBit.UI.App.Opened then
         debugPrint ("weather-app: failed to open window" & LF);
         return;
      end if;
      Run_UI (Win);
      CuBit.UI.App.Close (Win);
   end Run_GUI_Session;

   procedure Headless_On_Event
     (Item : CuBit.Control_Events.Event;
      Done : in out Boolean)
   is
   begin
      if Item.Kind = CuBit.Control_Events.Control
        and then Item.Control in CuBit.Control_Events.Stop | CuBit.Control_Events.Interrupt
      then
         Stop_Requested := True;
         Done := True;
      end if;
   end Headless_On_Event;

   procedure Headless_Step
     (Now  : CuBit.Foundation.Milliseconds;
      Done : in out Boolean)
   is
      Now_U64   : constant Unsigned_64 := Unsigned_64 (Now);
      Done_Idx  : M.City_Index := 1;
      Done_City : M.City_Weather;
      Ready     : Boolean := False;
      Sys_Chg   : Boolean := False;
   begin
      Pump_Mailbox_RPC (In_GUI => False);
      if Stop_Requested or else RT.Stop_Requested or else Promote_Pending then
         Done := True;
         return;
      end if;

      Weather_Net.Take_Completed (Done_Idx, Done_City, Ready);
      if Ready and then Done_Idx <= View.Model.Count then
         Refresh_Active := False;
         View.Model.Cities (Done_Idx) := Done_City;
         Publish_Forecast_Outlet;
         Emit_Event ("live_updated");
      end if;

      if Last_Loc_Poll_Ms = 0 or else Now_U64 >= Last_Loc_Poll_Ms + 3000 then
         Last_Loc_Poll_Ms := Now_U64;
         Sync_From_System_Location (Sys_Chg);
         if Sys_Chg then
            Publish_Forecast_Outlet;
            if Net_Started then
               Refresh_Active := True;
               Weather_Net.Request_Refresh
                 (View.Model.Active_City, View.Model.Cities (View.Model.Active_City));
            end if;
         end if;
      end if;
   end Headless_Step;

   function Headless_Next_Deadline
     (Now : CuBit.Foundation.Milliseconds) return CuBit.Foundation.Milliseconds
   is
      use type CuBit.Foundation.Milliseconds;
   begin
      if Refresh_Active then
         return Now + 200;
      elsif Last_Loc_Poll_Ms = 0 then
         return Now + 3000;
      else
         return CuBit.Foundation.Milliseconds (Last_Loc_Poll_Ms + 3000);
      end if;
   end Headless_Next_Deadline;

   procedure Headless_Quiesce is
   begin
      if not Promote_Pending then
         Weather_Net.Stop;
      end if;
   end Headless_Quiesce;

   package Headless_App is new CuBit.Foundation.App
     (Route_Console_To_Logstore => False,
      Max_Carried_Handles       => 2,
      Deliver_Control_Events    => True,
      Step                      => Headless_Step,
      On_Event                  => Headless_On_Event,
      Next_Deadline             => Headless_Next_Deadline,
      Quiesce                   => Headless_Quiesce);

begin
   CuBit.Console_Route.Route_Named ("logstore");
   HIPC.Accept_Handles (2);
   if Startup.Procmgr.Present then
      Procmgr_EP := CuBit.Handles.Services.Process_Manager.Handle (Startup.Procmgr.Value);
   end if;
   On_Demand_Mode := not H.Valid (UI_Desktop_Service.Endpoint);
   debugPrint ("weather-app: starting Weather (" &
               (if On_Demand_Mode then "headless on-demand" else "GUI") & ")" & LF);
   CuBit.Logging.Announce ("weather-app: started", Announced, Startup.Logstore);

   V.Initialize (View);
   Load_Settings;

   Forecast_Outlet := CuBit.Streams.Open_Outlet ("com.cubit-os.weather.forecast");
   Events_Outlet   := CuBit.Streams.Open_Outlet ("com.cubit-os.weather.events");
   Publish_Forecast_Outlet;

   TLS_EP := Unwrap_Endpoint (Startup.Tls);
   if TLS_EP /= H.No_Endpoint then
      Weather_Net.Start (TLS_EP, Net_Started);
      if Net_Started then
         Refresh_Active := True;
         Weather_Net.Request_Refresh
           (View.Model.Active_City, View.Model.Cities (View.Model.Active_City));
      end if;
   else
      debugPrint ("weather-app: running offline (no tls capability)" & LF);
   end if;

   if On_Demand_Mode then
      CuBit.Interface_Client.Notify_Ready (Procmgr_EP, As_GUI => False,
                                           Strip_Network => Strip_Net, OK => Ready_OK);
      debugPrint ("weather-app: notified procmgr Ready_Headless (ok=" &
                  Boolean'Image (Ready_OK) & ", strip_net=" & Boolean'Image (Strip_Net) & ")" & LF);
   else
      --  Register GUI-first instance so Calendar binds us directly (zero dup).
      CuBit.Interface_Client.Notify_Ready (Procmgr_EP, As_GUI => True,
                                           Strip_Network => Strip_Net, OK => Ready_OK);
      Promote_Pending := True;
   end if;

   loop
      if Promote_Pending then
         Promote_Pending := False;
         Run_GUI_Session;
         UI_Desktop_Service.Detach;
         declare
            Should_Drain : Boolean := True;
            Idle_S       : Unsigned_64 := 0;
            Dem_OK       : Boolean := False;
         begin
            CuBit.Interface_Client.Notify_Demote_GUI
              (Procmgr_EP, Should_Drain, Idle_S, Dem_OK);
            debugPrint ("weather-app: demoted from GUI (drain=" &
                        Boolean'Image (Should_Drain) & ")" & LF);
            exit when not Dem_OK or else Should_Drain or else Stop_Requested or else RT.Stop_Requested;
         end;
      end if;
      Headless_App.Run;
      exit when Stop_Requested or else RT.Stop_Requested or else not Promote_Pending;
   end loop;

   Weather_Net.Stop;
   CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Success);
end Main;
