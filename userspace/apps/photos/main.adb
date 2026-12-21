------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Native Folder Photo & Media Viewer (photos.app, APP-010.7) built on
--  userspace/lib/image (APP-010.6): Grid preview, neighbor-prefetched
--  Left/Right swiping, instant filename/EXIF/tag search, lossless rotation,
--  non-blocking Slideshow timer, PNG export, contextual help & tooltips,
--  wheel scrolling, and com.cubit-os.photos.selection.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Console_Route;
with CuBit.Image;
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
with CuBit.UI.Message_Dialogs;
with CuBit.UI.State;
with CuBit.UI.Tooltips;
with Photos_CCL;
with Photos_Model;
with Photos_View;
with Startup;

procedure Main is
   use ASCII;
   package PM  renames Photos_Model;
   package PV  renames Photos_View;
   package Img renames CuBit.Image;
   package MD  renames CuBit.UI.Message_Dialogs;
   package TT  renames CuBit.UI.Tooltips;
   use type CuBit.Streams.StreamId, PV.Host_Action, CuBit.UI.App.Open_Result, Img.Decode_Status;

   INITIAL_WIDTH  : constant Positive := 1040;
   INITIAL_HEIGHT : constant Positive := 660;
   MIN_WIDTH      : constant Positive := 720;
   MIN_HEIGHT     : constant Positive := 480;

   Render_Series : constant CuBit.Metrics.Series :=
     CuBit.Metrics.Series_Named
       ("photos-app.render_us", CuBit.Metrics.Distribution, CuBit.Metrics.Microseconds);

   Win      : CuBit.UI.App.Window;
   UI_St    : CuBit.UI.State.UI_State;
   Controls : CuBit.UI.Controls.Control_Map;
   View     : aliased PV.View_State;

   Selection_Outlet : CuBit.Streams.StreamId := CuBit.Streams.NO_STREAM;
   Pending_Action   : PV.Host_Action := PV.Action_None;
   Slide_Next_Ms    : Unsigned_64 := 0;

   type PNG_Buf_Access is access Img.Byte_Array (1 .. 2_097_152);
   PNG_Buf : PNG_Buf_Access := null;

   function Trim_Nat (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      return S (S'First + 1 .. S'Last);
   end Trim_Nat;

   procedure Publish_Selection is
      Buf : String (1 .. 512);
      Len : Natural := 0;
   begin
      if Selection_Outlet = CuBit.Streams.NO_STREAM then
         return;
      end if;
      Photos_CCL.Format_Selection_Outlet (View.Model, Buf, Len);
      if Len > 0 then
         CuBit.Streams.streamPrint (Selection_Outlet, Buf (1 .. Len) & LF);
      end if;
   end Publish_Selection;

   procedure Execute_Action (Act : PV.Host_Action) is
   begin
      case Act is
         when PV.Action_None =>
            null;
         when PV.Action_Selection_Changed | PV.Action_Set_Wallpaper =>
            Publish_Selection;
         when PV.Action_Export_PNG =>
            if PNG_Buf = null then
               PNG_Buf := new Img.Byte_Array (1 .. 2_097_152);
            end if;
            declare
               Len : Natural := 0;
               St  : Img.Decode_Status;
            begin
               PM.Export_Active_PNG (View.Model, PNG_Buf.all, Len, St);
               if St = Img.OK then
                  View.Export_Error := False;
                  PV.Set_Status
                    (View, "Exported lossless PNG (" & Trim_Nat (Len / 1024) & " KB)");
                  Publish_Selection;
               else
                  View.Export_Error := True;
                  PV.Set_Status (View, "PNG export failed");
               end if;
            end;
         when PV.Action_Close =>
            null;
      end case;
   end Execute_Action;

   procedure Render (Win_Arg : in out CuBit.UI.App.Window; Damage : CuBit.UI.Rect) is
      T0     : constant Unsigned_64 := CuBit.Monotonic.Microseconds;
      C      : constant CuBit.UI.Canvas := CuBit.UI.App.Canvas (Win_Arg, Damage);
      Bounds : constant CuBit.UI.Rect := CuBit.UI.App.Full_Rect (Win_Arg);
      Colors : constant CuBit.UI.Theme := CuBit.UI.Current_Theme;
      Act    : PV.Host_Action := PV.Action_None;
   begin
      CuBit.UI.State.Begin_Frame (UI_St);
      CuBit.UI.Controls.Clear (Controls);
      PV.Render (View, C, UI_St, Controls, Bounds, Bounds, Colors, Act);
      CuBit.UI.State.Finish_Frame (UI_St);
      if Act /= PV.Action_None then
         Pending_Action := Act;
      end if;
      if View.Model.Slideshow_On and then Slide_Next_Ms = 0 then
         Slide_Next_Ms := CuBit.Monotonic.Milliseconds + 3000;
      elsif not View.Model.Slideshow_On then
         Slide_Next_Ms := 0;
      end if;
      CuBit.Metrics.Observe (Render_Series, CuBit.Monotonic.Microseconds - T0);
   end Render;

   procedure Handle_Event
     (Win_Arg : in out CuBit.UI.App.Window;
      Event   : CuBit.UI.App.Input_Event;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
      Act     : PV.Host_Action := PV.Action_None;
      Handled : Boolean := False;
      Changed : Boolean := False;
      Tip_Dmg : CuBit.UI.Rect;
   begin
      if Event.kind = CuBit.UI.Input.INPUT_CLOSE_REQUEST then
         Running := False;
         return;
      elsif Event.kind = CuBit.UI.App.INPUT_CONFIGURE then
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         return;
      end if;

      --  Route input to open contextual help modal first
      if MD.Is_Open (View.Help_Dialog) then
         declare
            Ans : MD.Answer;
            pragma Warnings (Off, Ans);
         begin
            if Event.kind = CuBit.UI.App.INPUT_KEY_DOWN then
               MD.Handle_Key (View.Help_Dialog, CuBit.UI.Input.Chord_Of (Event), Ans);
               Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
            elsif Event.kind = CuBit.UI.App.INPUT_POINTER_DOWN then
               MD.Handle_Pointer
                 (View.Help_Dialog, CuBit.UI.Controls.Pointer_Press,
                  CuBit.UI.Input.Pointer_X (Event), CuBit.UI.Input.Pointer_Y (Event), Ans);
               Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
            elsif Event.kind = CuBit.UI.App.INPUT_POINTER_UP then
               MD.Handle_Pointer
                 (View.Help_Dialog, CuBit.UI.Controls.Pointer_Release,
                  CuBit.UI.Input.Pointer_X (Event), CuBit.UI.Input.Pointer_Y (Event), Ans);
               Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
            elsif Event.kind = CuBit.UI.App.INPUT_POINTER_MOVE then
               MD.Handle_Pointer
                 (View.Help_Dialog, CuBit.UI.Controls.Pointer_Move,
                  CuBit.UI.Input.Pointer_X (Event), CuBit.UI.Input.Pointer_Y (Event), Ans);
               Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
            end if;
         end;
         return;
      end if;

      if Event.kind = CuBit.UI.App.INPUT_KEY_DOWN then
         PV.Dismiss_Tooltip (View, Tip_Dmg);
         if not CuBit.UI.Is_Empty (Tip_Dmg) then
            Changed := True;
         end if;
         declare
            Ch : constant CuBit.Keys.Chord := CuBit.UI.Input.Chord_Of (Event);
         begin
            PV.Handle_Key (View, Ch.Pressed, Ch.Modifiers, Handled, Act);
            if Handled then
               Changed := True;
            end if;
         end;
      elsif Event.kind = CuBit.UI.App.INPUT_TEXT then
         if Event.payload0 in 32 .. 126 then
            PV.Handle_Text (View, [1 => Character'Val (Natural (Event.payload0))], Handled, Act);
            if Handled then
               Changed := True;
            end if;
         end if;
      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_WHEEL then
         PV.Dismiss_Tooltip (View, Tip_Dmg);
         PV.Handle_Wheel
           (View,
            CuBit.UI.Input.Pointer_X (Event),
            CuBit.UI.Input.Pointer_Y (Event),
            CuBit.UI.App.Pointer_Wheel_Delta (Event),
            Handled, Act);
         if Handled then
            Changed := True;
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
            if Event.kind = CuBit.UI.App.INPUT_POINTER_MOVE then
               TT.Pointer_At (View.Tip, View.Tips, Controls, X, Y, CuBit.Monotonic.Milliseconds, Tip_Dmg);
               if not CuBit.UI.Is_Empty (Tip_Dmg) then
                  Changed := True;
               end if;
            else
               PV.Dismiss_Tooltip (View, Tip_Dmg);
               if not CuBit.UI.Is_Empty (Tip_Dmg) then
                  Changed := True;
               end if;
            end if;

            PV.Handle_Pointer (View, Controls, Hit, PA, Handled, Act);
            if Handled
              or else (Event.kind in CuBit.UI.App.INPUT_POINTER_DOWN | CuBit.UI.App.INPUT_POINTER_UP
                       and then CuBit.UI.Is_Empty (Dirty))
              or else (Event.kind = CuBit.UI.App.INPUT_POINTER_MOVE and then View.Panning)
            then
               Changed := True;
            end if;
         end;
      end if;

      if Act = PV.Action_Close then
         Running := False;
         return;
      elsif Act /= PV.Action_None then
         Execute_Action (Act);
         Changed := True;
      end if;
      if Pending_Action = PV.Action_Close then
         Pending_Action := PV.Action_None;
         Running := False;
         return;
      elsif Pending_Action /= PV.Action_None then
         declare
            P : constant PV.Host_Action := Pending_Action;
         begin
            Pending_Action := PV.Action_None;
            Execute_Action (P);
            Changed := True;
         end;
      end if;
      if Changed then
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      end if;
   end Handle_Event;

   function Next_Deadline return Unsigned_64 is
      Tip_D : constant Unsigned_64 := PV.Next_Tooltip_Deadline (View);
      Due   : Unsigned_64 := 0;
   begin
      if Pending_Action /= PV.Action_None then
         return 1;
      end if;
      if View.Model.Slideshow_On and then Slide_Next_Ms /= 0 then
         Due := Slide_Next_Ms;
      end if;
      if Tip_D /= 0 and then (Due = 0 or else Tip_D < Due) then
         Due := Tip_D;
      end if;
      return Due;
   end Next_Deadline;

   procedure On_Deadline
     (Win_Arg : in out CuBit.UI.App.Window;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
      Tip_Dmg : CuBit.UI.Rect;
   begin
      if Pending_Action = PV.Action_Close then
         Pending_Action := PV.Action_None;
         Running := False;
         return;
      elsif Pending_Action /= PV.Action_None then
         declare
            P : constant PV.Host_Action := Pending_Action;
         begin
            Pending_Action := PV.Action_None;
            Execute_Action (P);
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         end;
      end if;

      PV.Tick_Tooltip (View, CuBit.Monotonic.Milliseconds, Tip_Dmg);
      if not CuBit.UI.Is_Empty (Tip_Dmg) then
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      end if;

      if View.Model.Slideshow_On and then Slide_Next_Ms /= 0
        and then CuBit.Monotonic.Milliseconds >= Slide_Next_Ms
      then
         PM.Step_Next (View.Model);
         Slide_Next_Ms := CuBit.Monotonic.Milliseconds + 3000;
         Publish_Selection;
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
   debugPrint ("photos-app: starting Photos" & LF);
   CuBit.Logging.Announce ("photos-app: started", Announced, Startup.Logstore);

   PV.Initialize (View, Seed_Demo => False);
   Selection_Outlet := CuBit.Streams.Open_Outlet ("com.cubit-os.photos.selection");
   Publish_Selection;

   CuBit.UI.App.Open
     (Win, INITIAL_WIDTH, INITIAL_HEIGHT, Flags, Open_Outcome,
      Title => "Photos",
      protected_frames => True,
      minimum_width => MIN_WIDTH,
      minimum_height => MIN_HEIGHT);
   if Open_Outcome /= CuBit.UI.App.Opened then
      debugPrint ("photos-app: failed to open window" & LF);
      CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Failure);
   end if;

   Run_UI (Win);
   CuBit.UI.App.Close (Win);
   CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Success);
end Main;
