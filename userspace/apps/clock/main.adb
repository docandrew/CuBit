------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Native Clock application (clock.app, APP-010.1): World Clock, concurrent
--  Timers, millisecond Stopwatch, and Alarms.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Clock_CCL;
with Clock_Model;
with Clock_View;
with CuBit.Clocks;
with CuBit.Console_Route;
with CuBit.Handles;
with CuBit.Handles.Startup;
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
with CuBit.UI.Clipboard;
with CuBit.UI.Controls;
with CuBit.UI.Input;
with CuBit.UI.State;
with Startup;
with Time_Zones;

procedure Main is
   use ASCII;
   package M renames Clock_Model;
   package V renames Clock_View;
   package H renames CuBit.Handles;
   package TZ_Setting  renames Startup.Settings.Clock_Time_Zone;
   package Loc_Setting renames Startup.Settings.System_Location;
   package Fmt_Setting renames Startup.Settings.Clock_App_Use_24h;
   use type CuBit.Streams.StreamId, M.Event_Kind, V.Host_Action,
            CuBit.UI.Clipboard.Outcome, CuBit.Settings.Outcome,
            Time_Zones.Time_Zone, CuBit.Location.Location_Record;

   INITIAL_WIDTH  : constant Positive := 980;
   INITIAL_HEIGHT : constant Positive := 640;
   MIN_WIDTH      : constant Positive := 720;
   MIN_HEIGHT     : constant Positive := 480;

   Render_Series : constant CuBit.Metrics.Series :=
     CuBit.Metrics.Series_Named ("clock-app.render_us", CuBit.Metrics.Distribution, CuBit.Metrics.Microseconds);

   type View_Access is access V.View_State;

   Win      : CuBit.UI.App.Window;
   UI_St    : CuBit.UI.State.UI_State;
   Controls : CuBit.UI.Controls.Control_Map;
   View     : constant View_Access := new V.View_State;

   Clock_EP            : H.Endpoint := H.No_Endpoint;
   Events_Outlet       : CuBit.Streams.StreamId := CuBit.Streams.NO_STREAM;
   Next_Tick_Ms        : Unsigned_64 := 0;
   Last_Config_Sync_Ms : Unsigned_64 := 0;
   Last_Zone           : Time_Zones.Time_Zone := Time_Zones.Zone_UTC;
   Has_Last_Zone       : Boolean := False;
   Last_Loc            : CuBit.Location.Location_Record := CuBit.Location.Default_Location;
   Has_Last_Loc        : Boolean := False;
   Pending_Action      : V.Host_Action := V.Action_None;

   function Unwrap_Endpoint (Opt : H.Startup.Optional_Endpoint) return H.Endpoint is
     (if Opt.Present then Opt.Value else H.No_Endpoint);

   function Map_Quality (Q : CuBit.Clocks.Time_Quality) return M.Sync_Quality is
     (case Q is
        when CuBit.Clocks.Network_Authenticated   => M.Quality_NTS_Verified,
        when CuBit.Clocks.Network_Unauthenticated => M.Quality_SNTP,
        when CuBit.Clocks.RTC_Only                => M.Quality_RTC_Only,
        when others                               => M.Quality_Unknown);

   procedure Emit_CCL_Event (Event : M.Triggered_Event) is
      Buf : String (1 .. 512);
      Len : Natural := 0;
   begin
      if Events_Outlet = CuBit.Streams.NO_STREAM then
         return;
      end if;
      Clock_CCL.Format_Event_Record (View.Model, Event, Buf, Len);
      if Len > 0 then
         CuBit.Streams.streamPrint (Events_Outlet, Buf (1 .. Len) & LF);
      end if;
   end Emit_CCL_Event;

   function Friendly_Zone_Label (ZName : String) return String is
      Start : Integer := ZName'First;
   begin
      for I in reverse ZName'Range loop
         if ZName (I) = '/' then
            Start := I + 1;
            exit;
         end if;
      end loop;
      declare
         Raw : String := ZName (Start .. ZName'Last);
      begin
         for Ch of Raw loop
            if Ch = '_' then
               Ch := ' ';
            end if;
         end loop;
         return Raw;
      end;
   end Friendly_Zone_Label;

   procedure Apply_Home_City_Label (Label_Text : String) is
      N : constant Natural := Natural'Min (Label_Text'Length, M.Max_Label);
   begin
      if View.Model.City_Total >= 1 and then N > 0 then
         View.Model.Cities (1).Label := [others => ' '];
         View.Model.Cities (1).Label (1 .. N) :=
           Label_Text (Label_Text'First .. Label_Text'First + N - 1);
         View.Model.Cities (1).Label_Len := N;
      end if;
   end Apply_Home_City_Label;

   procedure Sync_Live_Config (Changed : out Boolean) is
      TZ_Read  : constant TZ_Setting.Reading  := TZ_Setting.Read;
      Loc_Read : constant Loc_Setting.Reading := Loc_Setting.Read;
      Z        : Time_Zones.Time_Zone;
      Found    : Boolean := False;
      Loc      : CuBit.Location.Location_Record;
      Loc_OK   : Boolean := False;
   begin
      Changed := False;

      if TZ_Read.Kind = CuBit.Settings.Present then
         declare
            Val : constant String := CuBit.Settings.Image (TZ_Read.Item);
         begin
            if Val'Length > 0 then
               Time_Zones.Find (Val, Z, Found);
               if Found and then (not Has_Last_Zone or else Z /= Last_Zone) then
                  Last_Zone := Z;
                  Has_Last_Zone := True;
                  View.Model.Local_Zone := Z;
                  if View.Model.City_Total >= 1 then
                     View.Model.Cities (1).Zone := Z;
                     if not Has_Last_Loc then
                        Apply_Home_City_Label (Friendly_Zone_Label (Time_Zones.Name (Z)));
                     end if;
                  end if;
                  Changed := True;
               end if;
            end if;
         end;
      end if;

      if Loc_Read.Kind = CuBit.Settings.Present then
         CuBit.Location.Decode (CuBit.Settings.Image (Loc_Read.Item), Loc, Loc_OK);
         if Loc_OK and then (not Has_Last_Loc or else Loc /= Last_Loc) then
            Last_Loc := Loc;
            Has_Last_Loc := True;
            if Loc.Name_Len > 0 then
               Apply_Home_City_Label (CuBit.Location.Name_Text (Loc));
               Changed := True;
            end if;
         end if;
      end if;
   end Sync_Live_Config;

   procedure Load_Config is
      Fmt_Read : constant Fmt_Setting.Reading := Fmt_Setting.Read;
      Dummy    : Boolean := False;
   begin
      Sync_Live_Config (Dummy);
      pragma Unreferenced (Dummy);

      if Fmt_Read.Kind = CuBit.Settings.Present then
         declare
            Val : constant String := CuBit.Settings.Image (Fmt_Read.Item);
         begin
            View.Model.Use_24h := (Val = "true" or else Val = "1");
         end;
      end if;
   end Load_Config;

   procedure Save_Prefs is
      Ignore : CuBit.Settings.Change_Outcome;
      Val    : constant String := (if View.Model.Use_24h then "true" else "false");
   begin
      Fmt_Setting.Write (CuBit.Settings.To_Text (Val), Ignore);
   end Save_Prefs;

   procedure Sync_Wall_And_Tick is
      Snap    : CuBit.Clocks.Snapshot;
      Success : Boolean := False;
      UTC     : Integer_64 := View.Model.Now_UTC;
      Fired   : M.Triggered_Event;
   begin
      if H.Valid (Clock_EP) then
         CuBit.Clocks.Read (Clock_EP, Within_Ms => 200, Value => Snap, Success => Success);
         if Success then
            UTC := Integer_64 (Snap.UTC_Seconds);
            View.Model.Quality := Map_Quality (Snap.Quality);
         end if;
      end if;
      M.Tick (View.Model, CuBit.Monotonic.Microseconds, UTC, Fired);
      if Fired.Kind /= M.Event_None then
         V.Notify_Event (View.all, Fired);
         Emit_CCL_Event (Fired);
      end if;
   end Sync_Wall_And_Tick;

   procedure Execute_Action (Act : V.Host_Action) is
   begin
      case Act is
         when V.Action_None =>
            null;
         when V.Action_Save_Prefs =>
            Save_Prefs;
         when V.Action_Copy_Summary =>
            declare
               Clip     : constant String := M.Format_Clipboard_Summary (View.Model);
               Clip_Res : CuBit.UI.Clipboard.Outcome := CuBit.UI.Clipboard.Unavailable;
            begin
               CuBit.UI.Clipboard.Copy_Text
                 (CuBit.UI.App.Surface_ID (Win), Clip, CuBit.UI.Clipboard.Ordinary, Clip_Res);
               V.Set_Notice
                 (View.all,
                  (if Clip_Res = CuBit.UI.Clipboard.Done
                   then "Copied to clipboard: " & Clip
                   else "Clipboard copy " & CuBit.UI.Clipboard.Image (Clip_Res) & "."));
            end;
         when V.Action_Close =>
            null;
      end case;
   end Execute_Action;

   procedure Render (Win_Arg : in out CuBit.UI.App.Window; Damage : CuBit.UI.Rect) is
      Start_Us : constant Unsigned_64 := CuBit.Monotonic.Microseconds;
      Colors   : constant CuBit.UI.Theme := CuBit.UI.Current_Theme;
      Full     : constant CuBit.UI.Rect := CuBit.UI.App.Full_Rect (Win_Arg);
      Canvas   : constant CuBit.UI.Canvas :=
        CuBit.UI.With_Repair_Clip (CuBit.UI.App.Canvas (Win_Arg), Damage);
      Act      : V.Host_Action := V.Action_None;
   begin
      CuBit.UI.State.Begin_Frame (UI_St);
      V.Render (View.all, Canvas, UI_St, Controls, Full, Full, Colors, Act);
      CuBit.UI.State.Finish_Frame (UI_St);
      if Act /= V.Action_None then
         Pending_Action := Act;
      end if;
      CuBit.Metrics.Observe (Render_Series, CuBit.Monotonic.Microseconds - Start_Us);
   end Render;

   procedure Handle_Event
     (Win_Arg : in out CuBit.UI.App.Window;
      Event   : CuBit.UI.App.Input_Event;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
      Changed  : Boolean := False;
      Consumed : Boolean := False;
      Act      : V.Host_Action := V.Action_None;
      X, Y     : Natural;
   begin
      if Event.kind = CuBit.UI.Input.INPUT_CLOSE_REQUEST then
         Running := False;
         return;
      elsif Event.kind = CuBit.UI.App.INPUT_KEY_DOWN then
         V.Handle_Key (View.all, CuBit.UI.Input.Chord_Of (Event), Changed, Act);
      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_MOVE then
         declare
            Tip_Dmg : CuBit.UI.Rect;
         begin
            X := CuBit.UI.Input.Pointer_X (Event);
            Y := CuBit.UI.Input.Pointer_Y (Event);
            V.Handle_Pointer (View.all, Controls, CuBit.UI.Controls.Pointer_Move, X, Y, Consumed, Changed, Act);
            V.Pointer_Moved (View.all, Controls, X, Y, CuBit.Monotonic.Milliseconds, Tip_Dmg);
            if not CuBit.UI.Is_Empty (Tip_Dmg) then
               Changed := True;
            end if;
         end;
      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_DOWN then
         X := CuBit.UI.Input.Pointer_X (Event);
         Y := CuBit.UI.Input.Pointer_Y (Event);
         V.Handle_Pointer (View.all, Controls, CuBit.UI.Controls.Pointer_Press, X, Y, Consumed, Changed, Act);
      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_UP then
         X := CuBit.UI.Input.Pointer_X (Event);
         Y := CuBit.UI.Input.Pointer_Y (Event);
         V.Handle_Pointer (View.all, Controls, CuBit.UI.Controls.Pointer_Release, X, Y, Consumed, Changed, Act);
      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_WHEEL then
         X := CuBit.UI.Input.Pointer_X (Event);
         Y := CuBit.UI.Input.Pointer_Y (Event);
         V.Handle_Wheel (View.all, X, Y, CuBit.UI.Input.Pointer_Wheel_Delta (Event), Changed);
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
         Next_Tick_Ms := CuBit.Monotonic.Milliseconds + M.Next_Wake_Delta_Ms (View.Model);
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      end if;
   end Handle_Event;

   function Next_Deadline return Unsigned_64 is
      Tip_Ms : constant Unsigned_64 := V.Next_Tooltip_Deadline (View.all);
   begin
      if Pending_Action /= V.Action_None then
         return 1;
      elsif Tip_Ms > 0 and then (Next_Tick_Ms = 0 or else Tip_Ms < Next_Tick_Ms) then
         return Tip_Ms;
      else
         return Next_Tick_Ms;
      end if;
   end Next_Deadline;

   procedure On_Deadline
     (Win_Arg : in out CuBit.UI.App.Window;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
      Now_Ms  : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Tip_Dmg : CuBit.UI.Rect;
   begin
      V.Tick_Tooltip (View.all, Now_Ms, Tip_Dmg);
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
      if Now_Ms >= Next_Tick_Ms then
         Sync_Wall_And_Tick;
         if Last_Config_Sync_Ms = 0 or else Now_Ms >= Last_Config_Sync_Ms + 3000 then
            declare
               Cfg_Chg : Boolean := False;
            begin
               Last_Config_Sync_Ms := Now_Ms;
               Sync_Live_Config (Cfg_Chg);
               pragma Unreferenced (Cfg_Chg);
            end;
         end if;
         Next_Tick_Ms := Now_Ms + M.Next_Wake_Delta_Ms (View.Model);
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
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
   debugPrint ("clock-app: starting Clock" & LF);
   CuBit.Logging.Announce ("clock-app: started", Announced, Startup.Logstore);

   Clock_EP := Unwrap_Endpoint (H.Startup.Optional_Endpoint_Named ("clock"));
   Events_Outlet := CuBit.Streams.Open_Outlet ("com.cubit-os.clock.events");

   V.Initialize (View.all);
   Load_Config;
   Sync_Wall_And_Tick;
   Emit_CCL_Event ((others => <>));
   Next_Tick_Ms := CuBit.Monotonic.Milliseconds + M.Next_Wake_Delta_Ms (View.Model);

   CuBit.UI.App.Open
     (Win, INITIAL_WIDTH, INITIAL_HEIGHT, Flags, Open_Outcome,
      title            => "Clock",
      protected_frames => True,
      minimum_width    => MIN_WIDTH,
      minimum_height   => MIN_HEIGHT);
   if Open_Outcome not in CuBit.UI.App.Opened then
      CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Failure);
   end if;

   debugPrint ("clock-app: window ready" & LF);
   Run_UI (Win);
   CuBit.UI.App.Close (Win);
   CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Success);
end Main;
