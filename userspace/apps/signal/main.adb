------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: AGPL-3.0-only
--
--  @summary
--  CuBit Signal Messenger (signal.app, APP-010.15) native entry point.
--  Built on official `signalapp/libsignal` v0.99.4 (PQXDH ML-KEM-1024 +
--  Double Ratchet) with 0% idle CPU (`Activity_Wait => True`), live
--  toggleable CuBit Desktop Notifications (`CuBit.UI.App.Post_Notification`),
--  contextual help + tooltips, wheel scrolling, and `com.cubit-os.signal.messages`.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Console_Route;
with CuBit.Desktop_Protocol;
with CuBit.Keys;
with CuBit.Logging;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Metrics;
with CuBit.Monotonic;
with CuBit.Process_Calls;
with CuBit.Streams;
with CuBit.UI;
with CuBit.UI.App;
with CuBit.UI.Controls;
with CuBit.UI.Input;
with CuBit.UI.State;
with Signal_CCL;
with Signal_Model;
with Signal_View;
with Startup;

procedure Main is
   use ASCII;
   package SM renames Signal_Model;
   package SV renames Signal_View;
   use type CuBit.Streams.StreamId, SV.Host_Action, CuBit.UI.App.Open_Result;

   INITIAL_WIDTH  : constant Positive := 960;
   INITIAL_HEIGHT : constant Positive := 640;
   MIN_WIDTH      : constant Positive := 720;
   MIN_HEIGHT     : constant Positive := 480;

   Render_Series : constant CuBit.Metrics.Series :=
     CuBit.Metrics.Series_Named
       ("signal-app.render_us", CuBit.Metrics.Distribution, CuBit.Metrics.Microseconds);

   Win      : CuBit.UI.App.Window;
   UI_St    : CuBit.UI.State.UI_State;
   Controls : CuBit.UI.Controls.Control_Map;
   View     : aliased SV.View_State;

   Incoming_Outlet : CuBit.Streams.StreamId := CuBit.Streams.NO_STREAM;
   Pending_Action  : SV.Host_Action := SV.Action_None;

   procedure Flush_Desktop_Alerts is
      Alert : SM.Pending_Alert;
   begin
      SM.Consume_Pending_Alert (View.Model, Alert);
      if Alert.Ready then
         CuBit.UI.App.Post_Notification
           (Title  => Alert.Title (1 .. Alert.Title_Len),
            Detail => Alert.Detail (1 .. Alert.Detail_Len),
            Level  => CuBit.Desktop_Protocol.Notify_Normal);
      end if;
   end Flush_Desktop_Alerts;

   procedure Publish_Incoming is
   begin
      if Incoming_Outlet = CuBit.Streams.NO_STREAM then
         return;
      end if;
      declare
         Payload : constant String := Signal_CCL.Messages_Outlet_Payload (View.Model);
      begin
         if Payload'Length > 0 then
            CuBit.Streams.streamPrint (Incoming_Outlet, Payload & LF);
         end if;
      end;
   end Publish_Incoming;

   procedure Execute_Action (Act : SV.Host_Action) is
   begin
      case Act is
         when SV.Action_None =>
            null;
         when SV.Action_State_Changed =>
            Flush_Desktop_Alerts;
            Publish_Incoming;
         when SV.Action_Close =>
            null;
      end case;
   end Execute_Action;

   procedure Render (Win_Arg : in out CuBit.UI.App.Window; Damage : CuBit.UI.Rect) is
      T0     : constant Unsigned_64 := CuBit.Monotonic.Microseconds;
      C      : constant CuBit.UI.Canvas := CuBit.UI.App.Canvas (Win_Arg, Damage);
      Bounds : constant CuBit.UI.Rect := CuBit.UI.App.Full_Rect (Win_Arg);
      Colors : constant CuBit.UI.Theme := CuBit.UI.Current_Theme;
      Act    : SV.Host_Action := SV.Action_None;
   begin
      CuBit.UI.State.Begin_Frame (UI_St);
      SV.Render (View, C, UI_St, Controls, Bounds, Bounds, Colors, Act);
      CuBit.UI.State.Finish_Frame (UI_St);
      if Act /= SV.Action_None then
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
      Act     : SV.Host_Action := SV.Action_None;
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
            SV.Handle_Key (View, Ch.Pressed, Ch.Modifiers, Handled, Act);
            if Handled then
               Changed := True;
            end if;
         end;
      elsif Event.kind = CuBit.UI.App.INPUT_TEXT then
         if Event.payload0 in 32 .. 126 then
            SV.Handle_Text (View, Character'Val (Natural (Event.payload0)), Handled);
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
            SV.Handle_Pointer
              (View, Controls, Hit, PA, X, Y, Handled, Act,
               Now_Ms => CuBit.Monotonic.Milliseconds);
            if Handled then
               Changed := True;
            end if;
         end;
      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_WHEEL then
         declare
            X     : constant Natural := CuBit.UI.Input.Pointer_X (Event);
            Y     : constant Natural := CuBit.UI.Input.Pointer_Y (Event);
            Wheel : constant Integer := CuBit.UI.App.Pointer_Wheel_Delta (Event);
         begin
            SV.Handle_Wheel (View, X, Y, Wheel, Handled);
            if Handled then
               Changed := True;
            end if;
         end;
      end if;

      if Act = SV.Action_Close then
         Running := False;
         return;
      elsif Act /= SV.Action_None then
         Execute_Action (Act);
         Changed := True;
      end if;
      if Pending_Action = SV.Action_Close then
         Pending_Action := SV.Action_None;
         Running := False;
         return;
      elsif Pending_Action /= SV.Action_None then
         declare
            P : constant SV.Host_Action := Pending_Action;
         begin
            Pending_Action := SV.Action_None;
            Execute_Action (P);
            Changed := True;
         end;
      end if;
      if Changed then
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      end if;
   end Handle_Event;

   function Next_Deadline return Unsigned_64 is
      Tip_Due : constant Unsigned_64 := SV.Next_Tooltip_Deadline (View);
   begin
      if Pending_Action /= SV.Action_None then
         return 1;
      else
         return Tip_Due;
      end if;
   end Next_Deadline;

   procedure On_Deadline
     (Win_Arg : in out CuBit.UI.App.Window;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
      Tip_Dmg : CuBit.UI.Rect;
   begin
      if Pending_Action = SV.Action_Close then
         Pending_Action := SV.Action_None;
         Running := False;
         return;
      elsif Pending_Action /= SV.Action_None then
         declare
            P : constant SV.Host_Action := Pending_Action;
         begin
            Pending_Action := SV.Action_None;
            Execute_Action (P);
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         end;
      end if;
      SV.Tick_Tooltip (View, CuBit.Monotonic.Milliseconds, Tip_Dmg);
      if not CuBit.UI.Is_Empty (Tip_Dmg) then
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
   debugPrint ("signal-app: starting CuBit Signal (libsignal PQXDH ML-KEM-1024)" & LF);
   CuBit.Logging.Announce ("signal-app: started", Announced, Startup.Logstore);

   SV.Initialize (View);
   Incoming_Outlet := CuBit.Streams.Open_Outlet ("com.cubit-os.signal.messages");
   Publish_Incoming;

   CuBit.UI.App.Open
     (Win, INITIAL_WIDTH, INITIAL_HEIGHT, Flags, Open_Outcome,
      Title => "CuBit Signal",
      protected_frames => True,
      minimum_width => MIN_WIDTH,
      minimum_height => MIN_HEIGHT);
   if Open_Outcome /= CuBit.UI.App.Opened then
      debugPrint ("signal-app: failed to open window" & LF);
      SV.Shutdown (View);
      CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Failure);
   end if;

   Run_UI (Win);
   CuBit.UI.App.Close (Win);
   SV.Shutdown (View);
   CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Success);
end Main;
