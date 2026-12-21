------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Native Calendar application (calendar.app, APP-010.4): Month/Week/Agenda
--  views built on CuBit.UI.Calendar_Grids, RFC 5545 (.ics) support, live
--  weather.app + notes.app IPC integration, and com.cubit-os.calendar.reminders
--  typed outlet.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Calendar_CCL;
with Calendar_Model;
with Calendar_View;
with Civil_Time;
with CuBit.Clocks;
with CuBit.Console_Route;
with CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Handles.Services;
with CuBit.Handles.Startup;
with CuBit.Interface_Activation;
with CuBit.Interface_Client;
with CuBit.Location;
with CuBit.Logging;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Metrics;
with CuBit.Monotonic;
with CuBit.Process_Calls;
with CuBit.Settings;
with CuBit.Streams;
with CuBit.UI;
with CuBit.UI.App;
with CuBit.UI.Calendar_Grids;
with CuBit.UI.Controls;
with CuBit.UI.Input;
with CuBit.UI.State;
with CuBit.Zone_Storage;
with Startup;
with Time_Zone_Rules;
with Time_Zones;

procedure Main is
   use ASCII;
   package M  renames Calendar_Model;
   package V  renames Calendar_View;
   package CG   renames CuBit.UI.Calendar_Grids;
   package H    renames CuBit.Handles;
   package HIPC renames CuBit.Handles.IPC;
   package IA   renames CuBit.Interface_Activation;
   package ZS   renames CuBit.Zone_Storage;
   package Locale_Setting  renames Startup.Settings.System_Locale;
   package TZ_Setting      renames Startup.Settings.Clock_Time_Zone;
   package Sys_Loc_Setting renames Startup.Settings.System_Location;
   package Units_Setting   renames Startup.Settings.Weather_App_Units;
   package Holiday_Setting renames Startup.Settings.Calendar_App_Holidays;
   use type CuBit.Streams.StreamId, V.Host_Action, CuBit.UI.App.Open_Result,
            CuBit.Settings.Outcome, CuBit.Location.Location_Record,
            Time_Zones.Time_Zone, CG.Calendar_Date, M.Holiday_Pref,
            IA.Activation_Status;

   INITIAL_WIDTH  : constant Positive := 980;
   INITIAL_HEIGHT : constant Positive := 640;
   MIN_WIDTH      : constant Positive := 740;
   MIN_HEIGHT     : constant Positive := 480;

   Render_Series : constant CuBit.Metrics.Series :=
     CuBit.Metrics.Series_Named
       ("calendar-app.render_us", CuBit.Metrics.Distribution, CuBit.Metrics.Microseconds);

   Win      : CuBit.UI.App.Window;
   UI_St    : CuBit.UI.State.UI_State;
   Controls : CuBit.UI.Controls.Control_Map;
   View     : aliased V.View_State;

   Reminders_Outlet  : CuBit.Streams.StreamId := CuBit.Streams.NO_STREAM;
   Events_Outlet     : CuBit.Streams.StreamId := CuBit.Streams.NO_STREAM;
   Pending_Action    : V.Host_Action := V.Action_None;
   Last_Loc          : CuBit.Location.Location_Record := CuBit.Location.Default_Location;
   Has_Last_Loc      : Boolean := False;
   Last_Zone         : Time_Zones.Time_Zone := Time_Zones.Zone_UTC;
   Has_Last_Zone     : Boolean := False;
   Last_Forecast_Len : Natural := 0;
   Last_Forecast_Sum : Unsigned_64 := 0;
   Last_Todos_Len    : Natural := 0;
   Last_Todos_Sum    : Unsigned_64 := 0;
   Last_Locale_Sum   : Unsigned_64 := 0;
   Has_Last_Locale   : Boolean := False;
   Last_Hol_Pref     : M.Holiday_Pref := M.Pref_Auto;
   Has_Last_Hol_Pref : Boolean := False;
   Last_Sync_Ms           : Unsigned_64 := 0;
   Procmgr_EP             : H.Endpoint := H.No_Endpoint;
   FS_EP                  : H.Endpoint := H.No_Endpoint;
   ICS_Storage_Buf        : String (1 .. ZS.Max_File_Bytes) := [others => ' '];
   Weather_EP             : H.Endpoint := H.No_Endpoint;
   Weather_EP_Dynamic     : Boolean := False;
   Weather_Bind_Attempted : Boolean := False;
   Weather_Unavailable    : Boolean := False;
   Notes_EP               : H.Endpoint := H.No_Endpoint;
   Notes_EP_Dynamic       : Boolean := False;
   Notes_Bind_Attempted   : Boolean := False;
   Notes_Unavailable      : Boolean := False;
   Initial_Sync_Done      : Boolean := False;

   procedure Save_Events_To_Zone is
      Len : Natural := 0;
      OK  : Boolean := False;
   begin
      if not H.Valid (FS_EP) then
         return;
      end if;
      M.Export_ICS (View.Model, ICS_Storage_Buf, Len);
      ZS.Ensure_Dir (FS_EP, "@home/Calendar");
      ZS.Write_Text_File (FS_EP, "@home/Calendar/events.ics", ICS_Storage_Buf (1 .. Len), OK);
      if OK then
         debugPrint ("calendar-app: saved events to @home/Calendar/events.ics" & LF);
      end if;
   end Save_Events_To_Zone;

   procedure Load_Events_From_Zone is
      Len      : Natural := 0;
      OK       : Boolean := False;
      Imported : Natural := 0;
   begin
      if not H.Valid (FS_EP) then
         return;
      end if;
      ZS.Read_Text_File (FS_EP, "@home/Calendar/events.ics", ICS_Storage_Buf, Len, OK);
      if OK and then Len > 0 then
         M.Import_ICS (View.Model, ICS_Storage_Buf (1 .. Len), Imported);
         if Imported > 0 then
            debugPrint ("calendar-app: loaded" & Natural'Image (Imported) &
                        " event(s) from @home/Calendar/events.ics" & LF);
         end if;
      end if;
   end Load_Events_From_Zone;

   function Unwrap_Endpoint (Opt : H.Startup.Optional_Endpoint) return H.Endpoint is
     (if Opt.Present then Opt.Value else H.No_Endpoint);

   function Text_Checksum (S : String) return Unsigned_64 is
      Acc : Unsigned_64 := 14_695_981_039_346_656_037;
   begin
      for Ch of S loop
         Acc := (Acc xor Unsigned_64 (Character'Pos (Ch))) * 1_099_511_628_211;
      end loop;
      return Acc;
   end Text_Checksum;

   procedure Sync_Today_From_Clock (Jump_To_Today : Boolean; Changed : out Boolean) is
      Clock_EP : constant H.Endpoint := Unwrap_Endpoint (Startup.Clock);
      Snap     : CuBit.Clocks.Snapshot;
      Ok       : Boolean := False;
      Civil    : Civil_Time.Date_Time;
   begin
      Changed := False;
      if H.Valid (Clock_EP) then
         CuBit.Clocks.Read (Clock_EP, Within_Ms => 150, Value => Snap, Success => Ok);
         if Ok and then Snap.UTC_Seconds > 0
           and then Integer_64 (Snap.UTC_Seconds) in Civil_Time.Timestamp
         then
            declare
               UTC     : constant Integer_64 := Integer_64 (Snap.UTC_Seconds);
               Off     : constant Integer_64 :=
                 (if Time_Zone_Rules.Supported (UTC)
                  then Integer_64 (Time_Zone_Rules.Offset (Last_Zone, UTC))
                  else 0);
               Shifted : constant Integer_64 := UTC + Off;
               Clamped : constant Civil_Time.Timestamp :=
                 (if Shifted < Civil_Time.Timestamp'First then Civil_Time.Timestamp'First
                  elsif Shifted > Civil_Time.Timestamp'Last then Civil_Time.Timestamp'Last
                  else Shifted);
               New_Day : CG.Calendar_Date;
            begin
               Civil := Civil_Time.Split (Clamped);
               if Civil.Year in CG.Year_Number
                 and then Civil.Month in CG.Month_Number
                 and then Civil.Day in CG.Day_Number
               then
                  New_Day := (Year => Civil.Year, Month => Civil.Month, Day => Civil.Day);
                  if New_Day /= View.Model.Today then
                     View.Model.Today := New_Day;
                     if Jump_To_Today then
                        M.Go_Today (View.Model);
                     end if;
                     Changed := True;
                  elsif Jump_To_Today then
                     M.Go_Today (View.Model);
                  end if;
               end if;
            end;
         end if;
      end if;
   end Sync_Today_From_Clock;

   procedure Sync_Location_And_Weather (Changed : out Boolean) is
      Loc_Rd  : constant Locale_Setting.Reading  := Locale_Setting.Read;
      Hol_Rd  : constant Holiday_Setting.Reading := Holiday_Setting.Read;
      TZ_Read : constant TZ_Setting.Reading      := TZ_Setting.Read;
      S_Read  : constant Sys_Loc_Setting.Reading := Sys_Loc_Setting.Read;
      U_Read  : constant Units_Setting.Reading   := Units_Setting.Read;
      Loc     : CuBit.Location.Location_Record;
      Loc_OK  : Boolean := False;
      Loc_Chg : Boolean := False;
      Day_Chg : Boolean := False;
      Hol_Chg : Boolean := False;
      Z       : Time_Zones.Time_Zone := Last_Zone;
      Z_Found : Boolean := False;
      Days    : Natural := 0;
      Todos   : Natural := 0;
   begin
      Changed := False;

      --  0a. Honor stable Home Locale (system.locale) & explicit calendar-app.holidays
      --      selection so traveling never overwrites the user's holiday calendar.
      if Loc_Rd.Kind = CuBit.Settings.Present then
         declare
            Tag : constant String := CuBit.Settings.Image (Loc_Rd.Item);
            Sum : constant Unsigned_64 := Text_Checksum (Tag);
         begin
            if not Has_Last_Locale or else Sum /= Last_Locale_Sum then
               Last_Locale_Sum := Sum;
               Has_Last_Locale := True;
               M.Apply_Home_Locale (View.Model, Tag, Hol_Chg);
               if Hol_Chg then
                  V.Rebuild_Agenda (View);
                  Changed := True;
               end if;
            end if;
         end;
      end if;

      if Hol_Rd.Kind = CuBit.Settings.Present then
         declare
            P : constant M.Holiday_Pref := M.Parse_Holiday_Pref (CuBit.Settings.Image (Hol_Rd.Item));
         begin
            if not Has_Last_Hol_Pref or else P /= Last_Hol_Pref then
               Last_Hol_Pref := P;
               Has_Last_Hol_Pref := True;
               M.Set_Holiday_Pref (View.Model, P, Hol_Chg);
               if Hol_Chg then
                  V.Sync_Holiday_Combo (View);
                  V.Rebuild_Agenda (View);
                  Changed := True;
               end if;
            end if;
         end;
      end if;

      --  0b. Honor system time zone (Settings > Region & Time / Weather Auto-TZ)
      --     so "Today" always reflects the user's local calendar date.
      if TZ_Read.Kind = CuBit.Settings.Present then
         declare
            TZ_Val : constant String := CuBit.Settings.Image (TZ_Read.Item);
         begin
            if TZ_Val'Length > 0 then
               Time_Zones.Find (TZ_Val, Z, Z_Found);
               if Z_Found and then (not Has_Last_Zone or else Z /= Last_Zone) then
                  Last_Zone := Z;
                  Has_Last_Zone := True;
                  Sync_Today_From_Clock (Jump_To_Today => False, Changed => Day_Chg);
                  if Day_Chg then
                     Changed := True;
                  end if;
               end if;
            end if;
         end;
      end if;

      --  1. Bind optional com.cubit-os.weather.forecast@1 on-demand (zero tls
      --     caps in Calendar!) and pull live/cached forecast via 0-param RPC.
      if not Weather_Unavailable and then not H.Valid (Weather_EP)
        and then not Weather_Bind_Attempted
      then
         Weather_Bind_Attempted := True;
         if H.Valid (Procmgr_EP) then
            declare
               Prov_PID  : Unsigned_64 := 0;
               Bind_Stat : IA.Activation_Status := IA.Status_Not_Available;
               Bound_EP  : H.Endpoint := H.No_Endpoint;
            begin
               CuBit.Interface_Client.Bind
                 (Procmgr_EP   => Procmgr_EP,
                  Contract     => IA.Weather_Forecast_Contract,
                  Timeout_Ms   => 3_500,
                  Provider_EP  => Bound_EP,
                  Provider_PID => Prov_PID,
                  Status       => Bind_Stat);
               if Bind_Stat = IA.Status_OK and then H.Valid (Bound_EP) then
                  Weather_EP := Bound_EP;
                  Weather_EP_Dynamic := True;
                  debugPrint ("calendar-app: bound " & IA.Weather_Forecast_Contract &
                              " on-demand (pid=" & Unsigned_64'Image (Prov_PID) & ")" & LF);
               elsif Bind_Stat in IA.Status_Not_Available | IA.Status_Denied_Offline_Zone
                                  | IA.Status_Denied_Authority_Amplification
               then
                  Weather_Unavailable := True;
                  debugPrint ("calendar-app: optional weather interface unavailable (" &
                              IA.Activation_Status'Image (Bind_Stat) &
                              "); continuing without weather" & LF);
               else
                  debugPrint ("calendar-app: weather bind deferred (" &
                              IA.Activation_Status'Image (Bind_Stat) & ")" & LF);
               end if;
            end;
         end if;
      end if;

      if H.Valid (Weather_EP) then
         declare
            Buf     : String (1 .. 2048);
            Len     : Natural := 0;
            Is_Live : Boolean := False;
            F_OK    : Boolean := False;
            Sum     : Unsigned_64;
         begin
            CuBit.Interface_Client.Fetch_Weather_Forecast
              (Weather_EP => Weather_EP,
               Output     => Buf,
               Length     => Len,
               Is_Live    => Is_Live,
               OK         => F_OK,
               Timeout_Ms => 250);
            if F_OK and then Len > 0 then
               Sum := Text_Checksum (Buf (1 .. Len));
               if Len /= Last_Forecast_Len or else Sum /= Last_Forecast_Sum then
                  Last_Forecast_Len := Len;
                  Last_Forecast_Sum := Sum;
                  M.Ingest_Weather_Forecast (View.Model, Buf (1 .. Len), Days);
                  if Days > 0 then
                     Changed := True;
                  end if;
               end if;
            elsif not F_OK and then Weather_EP_Dynamic then
               --  Provider exited or reaped cleanly; drop stale handle.
               declare
                  Ign : constant HIPC.Close_Result := HIPC.Close (Weather_EP);
                  pragma Unreferenced (Ign);
               begin
                  Weather_EP := H.No_Endpoint;
                  Weather_EP_Dynamic := False;
               end;
            end if;
         end;
      end if;

      --  2. Keep unit system (imperial/metric) matched with weather.app.
      if U_Read.Kind = CuBit.Settings.Present then
         declare
            U_Val : constant String := CuBit.Settings.Image (U_Read.Item);
            Want_Metric : constant Boolean := (U_Val = "metric");
         begin
            if View.Model.Use_Metric /= Want_Metric then
               View.Model.Use_Metric := Want_Metric;
               Changed := True;
            end if;
         end;
      end if;

      --  3. Always honor shared system.location (Settings > Region & Time).
      if S_Read.Kind = CuBit.Settings.Present then
         CuBit.Location.Decode (CuBit.Settings.Image (S_Read.Item), Loc, Loc_OK);
         if Loc_OK and then (not Has_Last_Loc or else Loc /= Last_Loc) then
            Last_Loc := Loc;
            Has_Last_Loc := True;
            M.Apply_System_Location (View.Model, Loc, Loc_Chg);
            if Loc_Chg then
               Changed := True;
            end if;
         end if;
      end if;

      --  4. Bind optional com.cubit-os.notes.todos@1 on-demand (Domain_Local)
      --     and pull live To-Dos directly from notes.app over IPC (zero config cache!).
      if not Notes_Unavailable and then not H.Valid (Notes_EP)
        and then not Notes_Bind_Attempted
      then
         Notes_Bind_Attempted := True;
         if H.Valid (Procmgr_EP) then
            declare
               Prov_PID  : Unsigned_64 := 0;
               Bind_Stat : IA.Activation_Status := IA.Status_Not_Available;
               Bound_EP  : H.Endpoint := H.No_Endpoint;
            begin
               CuBit.Interface_Client.Bind
                 (Procmgr_EP   => Procmgr_EP,
                  Contract     => ZS.Notes_Todos_Contract,
                  Timeout_Ms   => 3_500,
                  Provider_EP  => Bound_EP,
                  Provider_PID => Prov_PID,
                  Status       => Bind_Stat);
               if Bind_Stat = IA.Status_OK and then H.Valid (Bound_EP) then
                  Notes_EP := Bound_EP;
                  Notes_EP_Dynamic := True;
                  debugPrint ("calendar-app: bound " & ZS.Notes_Todos_Contract &
                              " on-demand (pid=" & Unsigned_64'Image (Prov_PID) & ")" & LF);
               elsif Bind_Stat in IA.Status_Not_Available | IA.Status_Denied_Offline_Zone
                                  | IA.Status_Denied_Authority_Amplification
               then
                  Notes_Unavailable := True;
                  debugPrint ("calendar-app: optional notes interface unavailable (" &
                              IA.Activation_Status'Image (Bind_Stat) &
                              "); continuing without notes" & LF);
               else
                  debugPrint ("calendar-app: notes bind deferred (" &
                              IA.Activation_Status'Image (Bind_Stat) & ")" & LF);
               end if;
            end;
         end if;
      end if;

      if H.Valid (Notes_EP) then
         declare
            Buf  : String (1 .. 4_096);
            Len  : Natural := 0;
            N_OK : Boolean := False;
            Sum  : Unsigned_64;
         begin
            ZS.Fetch_Notes_Todos
              (Notes_EP   => Notes_EP,
               Output     => Buf,
               Length     => Len,
               OK         => N_OK,
               Timeout_Ms => 250);
            if N_OK then
               Sum := Text_Checksum (Buf (1 .. Len));
               if Len /= Last_Todos_Len or else Sum /= Last_Todos_Sum then
                  Last_Todos_Len := Len;
                  Last_Todos_Sum := Sum;
                  M.Ingest_Notes_Todos (View.Model, Buf (1 .. Len), Todos);
                  Changed := True;
               end if;
            elsif Notes_EP_Dynamic then
               declare
                  Ign : constant HIPC.Close_Result := HIPC.Close (Notes_EP);
                  pragma Unreferenced (Ign);
               begin
                  Notes_EP := H.No_Endpoint;
                  Notes_EP_Dynamic := False;
                  Notes_Bind_Attempted := False;
               end;
            end if;
         end;
      end if;
   end Sync_Location_And_Weather;

   procedure Publish_Reminders is
      Buf : String (1 .. 2048);
      Len : Natural := 0;
   begin
      if Reminders_Outlet = CuBit.Streams.NO_STREAM then
         return;
      end if;
      Calendar_CCL.Format_Reminders_Outlet (View.Model, Buf, Len);
      if Len > 0 then
         CuBit.Streams.streamPrint (Reminders_Outlet, Buf (1 .. Len));
      end if;
   end Publish_Reminders;

   procedure Emit_Event (Line : String) is
   begin
      if Events_Outlet = CuBit.Streams.NO_STREAM then
         return;
      end if;
      CuBit.Streams.streamPrint (Events_Outlet, Line & LF);
   end Emit_Event;

   procedure Execute_Action (Act : V.Host_Action) is
   begin
      case Act is
         when V.Action_None =>
            null;
         when V.Action_Events_Changed =>
            Save_Events_To_Zone;
            Publish_Reminders;
            Emit_Event ("event=events_changed date=" & CG.Format_ISO (View.Model.Selected_Date));
         when V.Action_Todo_Toggled =>
            Publish_Reminders;
            declare
               Idx_Raw : constant String := Natural'Image (View.Model.Last_Toggled_Todo_Idx);
            begin
               Emit_Event ("event=notes.toggle-todo index=" & Idx_Raw (Idx_Raw'First + 1 .. Idx_Raw'Last));
            end;
         when V.Action_Holiday_Changed =>
            declare
               Write : CuBit.Settings.Change_Outcome;
            begin
               Holiday_Setting.Write
                 (CuBit.Settings.To_Text (M.Format_Holiday_Pref (View.Model.Holiday_Setting)), Write);
               Last_Hol_Pref := View.Model.Holiday_Setting;
               Has_Last_Hol_Pref := True;
               pragma Unreferenced (Write);
            end;
            Publish_Reminders;
            Emit_Event ("event=holidays_changed pref=" & M.Format_Holiday_Pref (View.Model.Holiday_Setting));
         when V.Action_Export_ICS =>
            declare
               Buf : String (1 .. 4096);
               Len : Natural := 0;
            begin
               M.Export_ICS (View.Model, Buf, Len);
               if Len > 0 then
                  Emit_Event ("event=export_ics bytes=" & Natural'Image (Len));
               end if;
            end;
         when V.Action_Close =>
            null;
      end case;
   end Execute_Action;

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
         declare
            Tip_Dmg     : CuBit.UI.Rect;
            Tip_Changed : Boolean := False;
         begin
            V.Pointer_Moved (View, Controls, X, Y, CuBit.Monotonic.Milliseconds, Tip_Dmg);
            Tip_Changed := not CuBit.UI.Is_Empty (Tip_Dmg);
            V.Handle_Pointer
              (View, Controls, UI_St, CuBit.UI.Controls.Pointer_Move, X, Y, Consumed, Changed, Act);
            if Tip_Changed then
               Changed := True;
            end if;
         end;
      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_WHEEL then
         X := CuBit.UI.Input.Pointer_X (Event);
         Y := CuBit.UI.Input.Pointer_Y (Event);
         V.Handle_Wheel (View, X, Y, -CuBit.UI.App.Pointer_Wheel_Delta (Event), Changed);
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
         Execute_Action (Act);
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
            Execute_Action (P);
            Changed := True;
         end;
      end if;
      if Changed then
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      end if;
   end Handle_Event;

   function Next_Deadline return Unsigned_64 is
      Now     : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Tip_Due : constant Unsigned_64 := V.Next_Tooltip_Deadline (View);
      Base    : Unsigned_64;
   begin
      if Pending_Action /= V.Action_None then
         return 1;
      elsif not Initial_Sync_Done then
         Base := Now + 200;
      else
         Base := (if Last_Sync_Ms = 0 then Now + 3000 else Last_Sync_Ms + 5000);
      end if;
      if Tip_Due > 0 and then Tip_Due < Base then
         return Tip_Due;
      end if;
      return Base;
   end Next_Deadline;

   procedure On_Deadline
     (Win_Arg : in out CuBit.UI.App.Window;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
      Now     : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Sys_Chg : Boolean := False;
      Tip_Dmg : CuBit.UI.Rect;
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
            Execute_Action (P);
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         end;
      end if;
      if Last_Sync_Ms = 0
        or else not Initial_Sync_Done
        or else Now >= Last_Sync_Ms + 5000
      then
         Initial_Sync_Done := True;
         Last_Sync_Ms := Now;
         Sync_Location_And_Weather (Sys_Chg);
         if Sys_Chg then
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         end if;
      end if;
   end On_Deadline;

   procedure Run_UI is new CuBit.UI.App.Run
     (ui            => UI_St,
      controls      => Controls,
      Render        => Render,
      Handle_Event  => Handle_Event,
      Next_Deadline => Next_Deadline,
      On_Deadline   => On_Deadline,
      Activity_Wait => True);

   Announced    : Boolean;
   Open_Outcome : CuBit.UI.App.Open_Result;
   Flags        : constant Unsigned_64 :=
     CuBit.UI.App.WINDOW_FLAG_DECORATED or
     CuBit.UI.App.WINDOW_FLAG_RESIZABLE or
     CuBit.UI.App.WINDOW_FLAG_MINIMIZABLE or
     CuBit.UI.App.WINDOW_FLAG_MAXIMIZABLE or
     CuBit.UI.App.WINDOW_FLAG_CLOSEABLE;
begin
   CuBit.Console_Route.Route_Named ("logstore");
   HIPC.Accept_Handles (2);
   if Startup.Procmgr.Present then
      Procmgr_EP := CuBit.Handles.Services.Process_Manager.Handle (Startup.Procmgr.Value);
   end if;
   if Startup.Filesystem.Present then
      FS_EP := Startup.Filesystem.Value;
   end if;
   Weather_EP := Unwrap_Endpoint (Startup.Weather);
   if H.Valid (Weather_EP) then
      Weather_Bind_Attempted := True;
   end if;
   Notes_EP := Unwrap_Endpoint (Startup.Notes);
   if H.Valid (Notes_EP) then
      Notes_Bind_Attempted := True;
   end if;
   debugPrint ("calendar-app: starting Calendar" & LF);
   CuBit.Logging.Announce ("calendar-app: started", Announced, Startup.Logstore);

   V.Initialize (View, Seed_Examples => False);
   declare
      Init_Chg : Boolean := False;
   begin
      Load_Events_From_Zone;
      --  Wait to bind on-demand weather & notes until the window is already
      --  painted (first On_Deadline at +200ms) so Calendar opens instantaneously.
      Weather_Bind_Attempted := True;
      Notes_Bind_Attempted := True;
      Sync_Location_And_Weather (Init_Chg);
      Weather_Bind_Attempted := H.Valid (Weather_EP);
      Notes_Bind_Attempted := H.Valid (Notes_EP);
      Sync_Today_From_Clock (Jump_To_Today => True, Changed => Init_Chg);
      pragma Unreferenced (Init_Chg);
   end;

   Reminders_Outlet := CuBit.Streams.Open_Outlet ("com.cubit-os.calendar.reminders");
   Events_Outlet    := CuBit.Streams.Open_Outlet ("com.cubit-os.calendar.events");
   Publish_Reminders;

   CuBit.UI.App.Open
     (Win, INITIAL_WIDTH, INITIAL_HEIGHT, Flags, Open_Outcome,
      Title => "Calendar",
      protected_frames => True,
      minimum_width => MIN_WIDTH,
      minimum_height => MIN_HEIGHT);
   if Open_Outcome /= CuBit.UI.App.Opened then
      debugPrint ("calendar-app: failed to open window" & LF);
      CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Failure);
   end if;

   Run_UI (Win);
   Save_Events_To_Zone;
   CuBit.UI.App.Close (Win);
   CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Success);
end Main;
