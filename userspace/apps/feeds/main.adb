------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Native entry point for CuBit Daily Brief & Feeds (feeds.app, APP-010.17).
--  Zero-exec sandbox (no may_launch), 0% idle CPU (`Activity_Wait => True`),
--  toggleable VIP Desktop Notifications, Newspaper PDF 1.4 export, contextual
--  help/tooltips, wheel scrolling, and `com.cubit-os.feeds.updates` +
--  `com.cubit-os.notes.todos` CCL outlets.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Console_Route;
with CuBit.Desktop_Protocol;
with CuBit.Feeds;
with CuBit.Keys;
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
with CuBit.UI.Controls;
with CuBit.UI.Input;
with CuBit.UI.State;
with Feeds_CCL;
with Feeds_Model;
with Feeds_View;
with Startup;

procedure Main is
   use ASCII;
   package FM renames Feeds_Model;
   package FV renames Feeds_View;
   package Sys_Loc_Setting  renames Startup.Settings.System_Location;
   package Units_Setting    renames Startup.Settings.Weather_App_Units;
   package Forecast_Setting renames Startup.Settings.Weather_App_Forecast_Cache;
   use type CuBit.Streams.StreamId, FV.Host_Action, CuBit.UI.App.Open_Result,
            CuBit.Settings.Outcome, CuBit.Location.Location_Record;

   INITIAL_WIDTH  : constant Positive := 980;
   INITIAL_HEIGHT : constant Positive := 640;
   MIN_WIDTH      : constant Positive := 760;
   MIN_HEIGHT     : constant Positive := 480;

   Render_Series : constant CuBit.Metrics.Series :=
     CuBit.Metrics.Series_Named
       ("feeds-app.render_us", CuBit.Metrics.Distribution, CuBit.Metrics.Microseconds);

   type View_Access is access FV.View_State;

   Win      : CuBit.UI.App.Window;
   UI_St    : CuBit.UI.State.UI_State;
   Controls : CuBit.UI.Controls.Control_Map;
   View     : constant View_Access := new FV.View_State;

   Updates_Outlet : CuBit.Streams.StreamId := CuBit.Streams.NO_STREAM;
   Todos_Outlet   : CuBit.Streams.StreamId := CuBit.Streams.NO_STREAM;
   Pending_Action : FV.Host_Action := FV.Action_None;
   Last_Pod_Ms    : Unsigned_64 := 0;
   Last_Sync_Ms   : Unsigned_64 := 0;
   Last_Loc       : CuBit.Location.Location_Record := CuBit.Location.Default_Location;
   Has_Last_Loc   : Boolean := False;

   procedure Sync_Weather_Banner (Changed : out Boolean) is
      S_Read : constant Sys_Loc_Setting.Reading  := Sys_Loc_Setting.Read;
      U_Read : constant Units_Setting.Reading    := Units_Setting.Read;
      F_Read : constant Forecast_Setting.Reading := Forecast_Setting.Read;
      Loc    : CuBit.Location.Location_Record := CuBit.Location.Default_Location;
      Loc_OK : Boolean := False;
      Metric : Boolean := False;
   begin
      Changed := False;
      if U_Read.Kind = CuBit.Settings.Present then
         Metric := (CuBit.Settings.Image (U_Read.Item) = "metric");
      end if;
      if S_Read.Kind = CuBit.Settings.Present then
         CuBit.Location.Decode (CuBit.Settings.Image (S_Read.Item), Loc, Loc_OK);
      end if;
      if Loc_OK and then (not Has_Last_Loc or else Loc /= Last_Loc) then
         Last_Loc := Loc;
         Has_Last_Loc := True;
         declare
            City_S : constant String := CuBit.Location.Name_Text (Loc);
            Banner : String (1 .. 48) := [others => ' '];
            BLen   : Natural := 0;
            procedure Set_B (S : String) is
               N : constant Natural := Natural'Min (S'Length, Banner'Length);
            begin
               Banner := [others => ' '];
               if N > 0 then Banner (1 .. N) := S (S'First .. S'First + N - 1); end if;
               BLen := N;
            end Set_B;
         begin
            Set_B (City_S & " (" & Loc.ICAO & ")");
            if F_Read.Kind = CuBit.Settings.Present then
               declare
                  Wire : constant String := CuBit.Settings.Image (F_Read.Item);
                  Pos  : Integer := Wire'First;
               begin
                  while Pos <= Wire'Last loop
                     declare
                        Eol : Integer := Pos;
                     begin
                        while Eol <= Wire'Last and then Wire (Eol) /= LF loop
                           Eol := Eol + 1;
                        end loop;
                        if Eol - Pos >= 4 and then Wire (Pos .. Pos + 3) = "DAY|" then
                           declare
                              Line : constant String := Wire (Pos .. Eol - 1);
                              F_Start, F_End : array (1 .. 6) of Integer := [others => 0];
                              Field : Natural := 1;
                              P     : Integer := Line'First;
                           begin
                              F_Start (1) := P;
                              while P <= Line'Last and then Field <= 6 loop
                                 if Line (P) = '|' then
                                    F_End (Field) := P - 1;
                                    Field := Field + 1;
                                    if Field <= 6 then F_Start (Field) := P + 1; end if;
                                 end if;
                                 P := P + 1;
                              end loop;
                              if Field = 6 and then F_End (6) = 0 then F_End (6) := Line'Last; end if;
                              if Field >= 6 and then F_End (4) >= F_Start (4) and then F_End (6) >= F_Start (6) then
                                 declare
                                    Cond_S : constant String := Line (F_Start (4) .. F_End (4));
                                    Hi_Str : constant String := Line (F_Start (6) .. F_End (6));
                                    Hi_C10 : Integer := 0;
                                    Neg    : Boolean := False;
                                    OK_N   : Boolean := False;
                                 begin
                                    for Ch of Hi_Str loop
                                       if Ch = '-' and then not OK_N then Neg := True;
                                       elsif Ch in '0' .. '9' then
                                          Hi_C10 := Hi_C10 * 10 + (Character'Pos (Ch) - Character'Pos ('0'));
                                          OK_N := True;
                                       end if;
                                    end loop;
                                    if Neg then Hi_C10 := -Hi_C10; end if;
                                    if OK_N then
                                       declare
                                          Temp_V : constant Integer :=
                                            (if Metric then (Hi_C10 + (if Hi_C10 >= 0 then 5 else -5)) / 10
                                             else (Hi_C10 * 9 + (if Hi_C10 >= 0 then 25 else -25)) / 50 + 32);
                                          Raw_T  : constant String := Integer'Image (Temp_V);
                                          T_Img  : constant String :=
                                            (if Raw_T (Raw_T'First) = ' '
                                             then Raw_T (Raw_T'First + 1 .. Raw_T'Last) else Raw_T);
                                          Unit_S : constant String := (if Metric then " C " else " F ");
                                       begin
                                          Set_B (T_Img & Unit_S & Cond_S & " (" & City_S & ")");
                                       end;
                                    end if;
                                 end;
                              end if;
                           end;
                           exit;
                        end if;
                        Pos := Eol + 1;
                     end;
                  end loop;
               end;
            end if;
            if BLen > 0 then
               FM.Set_Weather_Banner (View.Model, Banner (1 .. BLen));
               Changed := True;
            end if;
         end;
      end if;
   end Sync_Weather_Banner;

   type PDF_Buf_Ptr is access CuBit.Feeds.Byte_Array (1 .. 16_384);
   PDF_Buf : PDF_Buf_Ptr := null;

   procedure Flush_Desktop_Alerts is
      Alert : FM.Pending_Alert;
   begin
      FM.Consume_Pending_Alert (View.Model, Alert);
      if Alert.Ready then
         CuBit.UI.App.Post_Notification
           (Title  => Alert.Title (1 .. Alert.Title_Len),
            Detail => Alert.Detail (1 .. Alert.Detail_Len),
            Level  => CuBit.Desktop_Protocol.Notify_Normal);
      end if;
   end Flush_Desktop_Alerts;

   procedure Flush_Outlets is
      Todo_Buf : String (1 .. 192);
      Todo_Len : Natural := 0;
   begin
      if Updates_Outlet /= CuBit.Streams.NO_STREAM then
         CuBit.Streams.streamPrint
           (Updates_Outlet, Feeds_CCL.Updates_Outlet_Payload (View.Model) & LF);
      end if;
      FM.Consume_Pending_Todo (View.Model, Todo_Buf, Todo_Len);
      if Todo_Len > 0 and then Todos_Outlet /= CuBit.Streams.NO_STREAM then
         CuBit.Streams.streamPrint (Todos_Outlet, Todo_Buf (1 .. Todo_Len) & LF);
      end if;
   end Flush_Outlets;

   procedure Execute_Action (Act : FV.Host_Action) is
   begin
      case Act is
         when FV.Action_None =>
            null;
         when FV.Action_State_Changed =>
            Flush_Desktop_Alerts;
            Flush_Outlets;
         when FV.Action_Export_PDF =>
            if PDF_Buf = null then
               PDF_Buf := new CuBit.Feeds.Byte_Array (1 .. 16_384);
            end if;
            declare
               Len : Natural := 0;
               OK  : Boolean := False;
            begin
               FM.Export_Newspaper_PDF (View.Model, PDF_Buf.all, Len, OK);
               if OK then
                  CuBit.UI.App.Post_Notification
                    (Title  => "Daily Brief PDF Ready",
                     Detail => "Morning Edition exported (" & Natural'Image (Len) & " B) for Documents",
                     Level  => CuBit.Desktop_Protocol.Notify_Normal);
               end if;
               Flush_Outlets;
            end;
         when FV.Action_Close =>
            null;
      end case;
   end Execute_Action;

   procedure Render (Win_Arg : in out CuBit.UI.App.Window; Damage : CuBit.UI.Rect) is
      T0     : constant Unsigned_64 := CuBit.Monotonic.Microseconds;
      C      : constant CuBit.UI.Canvas := CuBit.UI.App.Canvas (Win_Arg, Damage);
      Bounds : constant CuBit.UI.Rect := CuBit.UI.App.Full_Rect (Win_Arg);
      Colors : constant CuBit.UI.Theme := CuBit.UI.Current_Theme;
      Act    : FV.Host_Action := FV.Action_None;
   begin
      CuBit.UI.State.Begin_Frame (UI_St);
      FV.Render (View.all, C, UI_St, Controls, Bounds, Bounds, Colors, Act);
      CuBit.UI.State.Finish_Frame (UI_St);
      if Act /= FV.Action_None then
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
      Changed : Boolean := False;
      Handled : Boolean := False;
      Act     : FV.Host_Action := FV.Action_None;
   begin
      if Event.kind = CuBit.UI.Input.INPUT_CLOSE_REQUEST then
         Running := False;
         return;
      elsif Event.kind = CuBit.UI.App.INPUT_CONFIGURE then
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         return;
      elsif Event.kind = CuBit.UI.App.INPUT_KEY_DOWN then
         declare
            Ch : constant CuBit.Keys.Chord := CuBit.UI.Input.Chord_Of (Event);
         begin
            FV.Handle_Key (View.all, Ch.Pressed, Ch.Modifiers, Handled, Act);
            if Handled then
               Changed := True;
            end if;
         end;
      elsif Event.kind = CuBit.UI.App.INPUT_TEXT then
         if Event.payload0 in 32 .. 126 then
            FV.Handle_Text (View.all, Character'Val (Natural (Event.payload0)), Handled);
            if Handled then
               Changed := True;
            end if;
         end if;
      elsif Event.kind in CuBit.UI.App.INPUT_POINTER_MOVE
                        | CuBit.UI.App.INPUT_POINTER_DOWN
                        | CuBit.UI.App.INPUT_POINTER_UP
      then
         declare
            X   : constant Natural := CuBit.UI.Input.Pointer_X (Event);
            Y   : constant Natural := CuBit.UI.Input.Pointer_Y (Event);
            Hit : constant CuBit.UI.Controls.Control_ID :=
              CuBit.UI.Controls.Hit (Controls, X, Y);
            PA  : constant CuBit.UI.Controls.Pointer_Action :=
              (case Event.kind is
                  when CuBit.UI.App.INPUT_POINTER_DOWN => CuBit.UI.Controls.Pointer_Press,
                  when CuBit.UI.App.INPUT_POINTER_UP   => CuBit.UI.Controls.Pointer_Release,
                  when others                          => CuBit.UI.Controls.Pointer_Move);
         begin
            FV.Handle_Pointer
              (View.all, Controls, Hit, PA, X, Y, Handled, Act,
               Now_Ms => CuBit.Monotonic.Milliseconds);
            if Handled then
               Changed := True;
            end if;
         end;
      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_WHEEL then
         declare
            X : constant Natural := CuBit.UI.Input.Pointer_X (Event);
            Y : constant Natural := CuBit.UI.Input.Pointer_Y (Event);
            D : constant Integer := CuBit.UI.App.Pointer_Wheel_Delta (Event);
         begin
            FV.Handle_Wheel (View.all, X, Y, D, Handled);
            if Handled then
               Changed := True;
            end if;
         end;
      end if;

      if Act = FV.Action_Close then
         Running := False;
         return;
      elsif Act /= FV.Action_None then
         Execute_Action (Act);
         Changed := True;
      end if;
      if Pending_Action = FV.Action_Close then
         Pending_Action := FV.Action_None;
         Running := False;
         return;
      elsif Pending_Action /= FV.Action_None then
         declare
            P : constant FV.Host_Action := Pending_Action;
         begin
            Pending_Action := FV.Action_None;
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
      Tip_Due : constant Unsigned_64 := FV.Next_Tooltip_Deadline (View.all);
      Due     : Unsigned_64 := Tip_Due;
   begin
      if Pending_Action /= FV.Action_None then
         return 1;
      end if;
      if View.Model.Podcast_Playing then
         declare
            Pod_Due : constant Unsigned_64 :=
              (if Last_Pod_Ms = 0 then Now + 1000 else Last_Pod_Ms + 1000);
         begin
            if Due = 0 or else Pod_Due < Due then
               Due := Pod_Due;
            end if;
         end;
      end if;
      return Due;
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
      FV.Tick_Tooltip (View.all, Now, Tip_Dmg);
      if not CuBit.UI.Is_Empty (Tip_Dmg) then
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      end if;

      if Pending_Action = FV.Action_Close then
         Pending_Action := FV.Action_None;
         Running := False;
         return;
      elsif Pending_Action /= FV.Action_None then
         declare
            P : constant FV.Host_Action := Pending_Action;
         begin
            Pending_Action := FV.Action_None;
            Execute_Action (P);
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         end;
      elsif View.Model.Podcast_Playing then
         if Last_Pod_Ms = 0 or else Now >= Last_Pod_Ms + 1000 then
            Last_Pod_Ms := Now;
            FM.Skip_Podcast (View.Model, 1);
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         end if;
      else
         Last_Pod_Ms := 0;
      end if;

      if Last_Sync_Ms = 0 or else Now >= Last_Sync_Ms + 5000 then
         Last_Sync_Ms := Now;
         Sync_Weather_Banner (Sys_Chg);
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
   debugPrint ("feeds-app: starting CuBit Daily Brief & Feeds (zero-exec sandbox)" & LF);
   CuBit.Logging.Announce ("feeds-app: started", Announced, Startup.Logstore);

   FV.Initialize (View.all);
   declare
      Init_W : Boolean := False;
   begin
      Sync_Weather_Banner (Init_W);
      pragma Unreferenced (Init_W);
   end;
   Updates_Outlet := CuBit.Streams.Open_Outlet ("com.cubit-os.feeds.updates");
   Todos_Outlet   := CuBit.Streams.Open_Outlet ("com.cubit-os.notes.todos");
   Flush_Outlets;

   CuBit.UI.App.Open
     (Win, INITIAL_WIDTH, INITIAL_HEIGHT, Flags, Open_Outcome,
      Title => "CuBit Daily Brief & Feeds",
      protected_frames => True,
      minimum_width => MIN_WIDTH,
      minimum_height => MIN_HEIGHT);
   if Open_Outcome /= CuBit.UI.App.Opened then
      debugPrint ("feeds-app: failed to open window" & LF);
      CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Failure);
   end if;

   Run_UI (Win);
   CuBit.UI.App.Close (Win);
   CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Success);
end Main;
