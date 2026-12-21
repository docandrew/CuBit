------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Native Storage, Snapshots & Storehouse Manager (storage.app, APP-010.12):
--  Disk usage analyzer, System Snapshots (Diff / Try-It / GitOps export), and
--  Storehouse content-addressed package & GC manager over Activity_Wait.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Console_Route;
with CuBit.Keys;
with CuBit.Logging;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Metrics;
with CuBit.Monotonic;
with CuBit.Process_Calls;
with CuBit.Streams;
with CuBit.UI;
with CuBit.UI.App;
with CuBit.UI.Busy_Bars;
with CuBit.UI.Controls;
with CuBit.UI.Input;
with CuBit.UI.State;
with CuBit.UI.Tooltips;
with Storage_CCL;
with Storage_Model;
with Storage_View;
with Startup;

procedure Main is
   use ASCII;
   package SM renames Storage_Model;
   package SV renames Storage_View;
   package TT renames CuBit.UI.Tooltips;
   use type CuBit.Streams.StreamId, SV.Host_Action, CuBit.UI.App.Open_Result;

   INITIAL_WIDTH  : constant Positive := 960;
   INITIAL_HEIGHT : constant Positive := 640;
   MIN_WIDTH      : constant Positive := 720;
   MIN_HEIGHT     : constant Positive := 480;

   Render_Series : constant CuBit.Metrics.Series :=
     CuBit.Metrics.Series_Named
       ("storage-app.render_us", CuBit.Metrics.Distribution, CuBit.Metrics.Microseconds);

   Win      : CuBit.UI.App.Window;
   UI_St    : CuBit.UI.State.UI_State;
   Controls : CuBit.UI.Controls.Control_Map;
   View     : aliased SV.View_State;

   Usage_Outlet   : CuBit.Streams.StreamId := CuBit.Streams.NO_STREAM;
   Pending_Action : SV.Host_Action := SV.Action_None;
   Last_Try_Ms    : Unsigned_64 := 0;

   procedure Publish_Usage is
      Payload : constant String := Storage_CCL.Usage_Payload (View.Model);
   begin
      if Usage_Outlet = CuBit.Streams.NO_STREAM then
         return;
      end if;
      CuBit.Streams.streamPrint (Usage_Outlet, Payload & LF);
   end Publish_Usage;

   procedure Render (Win_Arg : in out CuBit.UI.App.Window; Damage : CuBit.UI.Rect) is
      T0     : constant Unsigned_64 := CuBit.Monotonic.Microseconds;
      C      : constant CuBit.UI.Canvas := CuBit.UI.App.Canvas (Win_Arg, Damage);
      Bounds : constant CuBit.UI.Rect := CuBit.UI.App.Full_Rect (Win_Arg);
      Colors : constant CuBit.UI.Theme := CuBit.UI.Current_Theme;
      Act    : SV.Host_Action := SV.Action_None;
   begin
      View.Now_Ms := CuBit.Monotonic.Milliseconds;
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
      Tip_Dmg : CuBit.UI.Rect;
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
            SV.Handle_Text (View, [1 => Character'Val (Natural (Event.payload0))], Handled, Act);
            if Handled then
               Changed := True;
            end if;
         end if;
      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_WHEEL then
         declare
            X : constant Natural := CuBit.UI.Input.Pointer_X (Event);
            Y : constant Natural := CuBit.UI.Input.Pointer_Y (Event);
            W : constant Integer := CuBit.UI.App.Pointer_Wheel_Delta (Event);
         begin
            SV.Handle_Wheel (View, X, Y, W, Handled);
            if Handled then
               Changed := True;
            end if;
         end;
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
            if Event.kind = CuBit.UI.App.INPUT_POINTER_DOWN then
               View.Now_Ms := CuBit.Monotonic.Milliseconds;
            end if;
            if Event.kind = CuBit.UI.App.INPUT_POINTER_MOVE and then not SV.Is_Modal_Open (View) then
               TT.Pointer_At (View.Tip, View.Tips, Controls, X, Y, CuBit.Monotonic.Milliseconds, Tip_Dmg);
               if not CuBit.UI.Is_Empty (Tip_Dmg) then
                  Changed := True;
               end if;
            end if;
            SV.Handle_Pointer (View, Controls, Hit, PA, X, Y, Handled, Act);
            if Handled
              or else (Event.kind in CuBit.UI.App.INPUT_POINTER_DOWN | CuBit.UI.App.INPUT_POINTER_UP
                       and then CuBit.UI.Is_Empty (Dirty))
            then
               Changed := True;
            end if;
         end;
      end if;

      if Act = SV.Action_Close or else Pending_Action = SV.Action_Close then
         Pending_Action := SV.Action_None;
         Running := False;
         return;
      elsif Act /= SV.Action_None or else Pending_Action /= SV.Action_None then
         Pending_Action := SV.Action_None;
         Publish_Usage;
         Changed := True;
      end if;
      if Changed then
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      end if;
   end Handle_Event;

   function Next_Deadline return Unsigned_64 is
      Now     : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Frame   : constant Unsigned_64 := Unsigned_64 (CuBit.UI.Busy_Bars.FRAME_MS);
      Tip_Due : constant Unsigned_64 := SV.Next_Tooltip_Deadline (View);
      Due     : Unsigned_64 := Tip_Due;

      procedure Min_Due (Candidate : Unsigned_64) is
      begin
         if Candidate /= 0 and then (Due = 0 or else Candidate < Due) then
            Due := Candidate;
         end if;
      end Min_Due;
   begin
      if Pending_Action /= SV.Action_None then
         return 1;
      end if;
      if View.Model.Scanning then
         Min_Due (Now + Frame);
      end if;
      if View.Model.Try_Active then
         Min_Due ((if Last_Try_Ms = 0 then Now + 1_000 else Last_Try_Ms + 1_000));
      end if;
      return Due;
   end Next_Deadline;

   procedure On_Deadline
     (Win_Arg : in out CuBit.UI.App.Window;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
      Now     : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Tip_Dmg : CuBit.UI.Rect;
   begin
      if Pending_Action = SV.Action_Close then
         Pending_Action := SV.Action_None;
         Running := False;
         return;
      elsif Pending_Action /= SV.Action_None then
         Pending_Action := SV.Action_None;
         Publish_Usage;
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      end if;
      SV.Tick_Tooltip (View, Now, Tip_Dmg);
      if not CuBit.UI.Is_Empty (Tip_Dmg) then
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      end if;
      if View.Model.Scanning then
         declare
            More : constant Boolean := SM.Step_Scan (View.Model);
         begin
            pragma Unreferenced (More);
            Publish_Usage;
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         end;
      end if;
      if View.Model.Try_Active then
         if Last_Try_Ms = 0 or else Now >= Last_Try_Ms + 1_000 then
            Last_Try_Ms := Now;
            SM.Tick_Try_It (View.Model, 1);
            Publish_Usage;
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         end if;
      else
         Last_Try_Ms := 0;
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
   debugPrint ("storage-app: starting Storage, Snapshots & Storehouse Manager" & LF);
   CuBit.Logging.Announce ("storage-app: started", Announced, Startup.Logstore);

   SV.Initialize (View);
   Usage_Outlet := CuBit.Streams.Open_Outlet ("com.cubit-os.storage.usage");
   Publish_Usage;

   CuBit.UI.App.Open
     (Win, INITIAL_WIDTH, INITIAL_HEIGHT, Flags, Open_Outcome,
      Title => "Storage, Snapshots & Storehouse",
      protected_frames => True,
      minimum_width => MIN_WIDTH,
      minimum_height => MIN_HEIGHT);
   if Open_Outcome /= CuBit.UI.App.Opened then
      debugPrint ("storage-app: failed to open window" & LF);
      CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Failure);
   end if;

   Run_UI (Win);
   CuBit.UI.App.Close (Win);
   CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Success);
end Main;
