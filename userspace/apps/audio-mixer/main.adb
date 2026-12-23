------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Native Studio Recorder & Live 48 kHz Audio Mixer (audio-mixer.app,
--  APP-010.9): live 4-channel vertical fader mixer over mixer.svc +
--  Stream<Audio48k> CCL routing, voice/audiobook recorder with High-Pass
--  80 Hz & Noise Gate DSP, Chapter Markers, -5s Retake punch-in, lossless
--  48 kHz 16-bit PCM WAV export, contextual help, tooltips, and
--  com.cubit-os.audio-mixer.levels outlet.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Audio;
with CuBit.Audio_Codecs;
with CuBit.Console_Route;
with CuBit.Handles;
with CuBit.Handles.Startup;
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
with Mixer_CCL;
with Mixer_Model;
with Mixer_View;
with Startup;

procedure Main is
   use ASCII;
   package MM renames Mixer_Model;
   package MV renames Mixer_View;
   package AC renames CuBit.Audio_Codecs;
   package H  renames CuBit.Handles;
   package MD renames CuBit.UI.Message_Dialogs;
   package TT renames CuBit.UI.Tooltips;
   use type CuBit.Streams.StreamId, MV.Host_Action, MM.Transport_State,
            CuBit.UI.App.Open_Result;

   INITIAL_WIDTH  : constant Positive := 960;
   INITIAL_HEIGHT : constant Positive := 640;
   MIN_WIDTH      : constant Positive := 720;
   MIN_HEIGHT     : constant Positive := 480;

   Render_Series : constant CuBit.Metrics.Series :=
     CuBit.Metrics.Series_Named
       ("audio-mixer-app.render_us", CuBit.Metrics.Distribution, CuBit.Metrics.Microseconds);

   Win      : CuBit.UI.App.Window;
   UI_St    : CuBit.UI.State.UI_State;
   Controls : CuBit.UI.Controls.Control_Map;
   View     : aliased MV.View_State;

   Levels_Outlet  : CuBit.Streams.StreamId := CuBit.Streams.NO_STREAM;
   In_Stream      : CuBit.Audio.StreamHandle := CuBit.Audio.NULL_STREAM;
   In_Started     : Boolean := False;
   Pending_Action : MV.Host_Action := MV.Action_None;
   Last_Tick_Ms   : Unsigned_64 := 0;

   procedure Sync_Input_Stream is
      use type CuBit.Audio.StreamHandle;
   begin
      if View.Model.State = MM.Rec_Recording then
         if In_Stream = CuBit.Audio.NULL_STREAM then
            In_Stream := CuBit.Audio.open (48000, 2, CuBit.Audio.DIRECTION_INPUT);
         end if;
         if In_Stream /= CuBit.Audio.NULL_STREAM then
            if not In_Started then
               CuBit.Audio.start (In_Stream);
               In_Started := True;
            end if;
         else
            --  Never stay falsely in Rec_Recording when capture open fails.
            View.Model.State := MM.Rec_Idle;
            MV.Set_Status (View, "Microphone unavailable");
         end if;
      else
         if In_Stream /= CuBit.Audio.NULL_STREAM then
            if In_Started then
               CuBit.Audio.stop (In_Stream);
               In_Started := False;
            end if;
            CuBit.Audio.close (In_Stream);
            In_Stream := CuBit.Audio.NULL_STREAM;
         end if;
      end if;
   end Sync_Input_Stream;

   type WAV_Buf_Access is access AC.Byte_Array (1 .. 2_097_152);
   WAV_Buf : WAV_Buf_Access := null;

   function Unwrap_Endpoint (Opt : H.Startup.Optional_Endpoint) return H.Endpoint is
     (if Opt.Present then Opt.Value else H.No_Endpoint);

   function Trim_Nat (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      return S (S'First + 1 .. S'Last);
   end Trim_Nat;

   procedure Publish_Levels is
      Buf : String (1 .. 512);
      Len : Natural := 0;
   begin
      if Levels_Outlet = CuBit.Streams.NO_STREAM then return; end if;
      Mixer_CCL.Format_Levels_Outlet (View.Model, Buf, Len);
      if Len > 0 then
         CuBit.Streams.streamPrint (Levels_Outlet, Buf (1 .. Len) & LF);
      end if;
   end Publish_Levels;

   procedure Execute_Action (Act : MV.Host_Action) is
   begin
      case Act is
         when MV.Action_None =>
            null;
         when MV.Action_Levels_Changed =>
            Publish_Levels;
         when MV.Action_Export_WAV =>
            if WAV_Buf = null then
               WAV_Buf := new AC.Byte_Array (1 .. 2_097_152);
            end if;
            declare
               Len : Natural := 0;
               OK  : Boolean := False;
            begin
               MM.Encode_WAV (View.Model, WAV_Buf.all, Len, OK);
               if OK then
                  MV.Set_Status
                    (View, "Exported lossless WAV (" & Trim_Nat (Len / 1024) & " KB)");
                  Publish_Levels;
               else
                  MV.Set_Status (View, "Export failed: no audio captured");
               end if;
            end;
         when MV.Action_Close =>
            null;
      end case;
   end Execute_Action;

   procedure Render (Win_Arg : in out CuBit.UI.App.Window; Damage : CuBit.UI.Rect) is
      T0     : constant Unsigned_64 := CuBit.Monotonic.Microseconds;
      C      : constant CuBit.UI.Canvas := CuBit.UI.App.Canvas (Win_Arg, Damage);
      Bounds : constant CuBit.UI.Rect := CuBit.UI.App.Full_Rect (Win_Arg);
      Colors : constant CuBit.UI.Theme := CuBit.UI.Current_Theme;
      Act    : MV.Host_Action := MV.Action_None;
   begin
      CuBit.UI.State.Begin_Frame (UI_St);
      CuBit.UI.Controls.Clear (Controls);
      MV.Render (View, C, UI_St, Controls, Bounds, Bounds, Colors, Act);
      CuBit.UI.State.Finish_Frame (UI_St);
      if Act /= MV.Action_None then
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
      Act     : MV.Host_Action := MV.Action_None;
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

      --  Route input to active contextual help modal first
      if MD.Is_Open (View.Help_Dialog) then
         declare
            Ans : MD.Answer;
            pragma Unreferenced (Ans);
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
         MV.Dismiss_Tooltip (View, Tip_Dmg);
         declare
            Ch : constant CuBit.Keys.Chord := CuBit.UI.Input.Chord_Of (Event);
         begin
            MV.Handle_Key (View, Ch.Pressed, Ch.Modifiers, Handled, Act);
            if Handled then Changed := True; end if;
         end;
      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_WHEEL then
         MV.Dismiss_Tooltip (View, Tip_Dmg);
         declare
            X : constant Natural := CuBit.UI.Input.Pointer_X (Event);
            Y : constant Natural := CuBit.UI.Input.Pointer_Y (Event);
            D : constant Integer := CuBit.UI.App.Pointer_Wheel_Delta (Event);
         begin
            MV.Handle_Wheel (View, X, Y, D, Handled, Act);
            if Handled then Changed := True; end if;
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
            if Event.kind = CuBit.UI.App.INPUT_POINTER_MOVE then
               TT.Pointer_At
                 (View.Tip, View.Tips, Controls, X, Y, CuBit.Monotonic.Milliseconds, Tip_Dmg);
               if not CuBit.UI.Is_Empty (Tip_Dmg) then
                  Changed := True;
               end if;
            else
               MV.Dismiss_Tooltip (View, Tip_Dmg);
            end if;
            MV.Handle_Pointer (View, Controls, Hit, PA, Handled, Act);
            if Handled
              or else (Event.kind in CuBit.UI.App.INPUT_POINTER_DOWN | CuBit.UI.App.INPUT_POINTER_UP
                       and then CuBit.UI.Is_Empty (Dirty))
            then
               Changed := True;
            end if;
         end;
      end if;

      if Act = MV.Action_Close then
         Running := False;
         return;
      elsif Act /= MV.Action_None then
         Execute_Action (Act);
         Changed := True;
      end if;
      if Pending_Action = MV.Action_Close then
         Pending_Action := MV.Action_None;
         Running := False;
         return;
      elsif Pending_Action /= MV.Action_None then
         declare
            P : constant MV.Host_Action := Pending_Action;
         begin
            Pending_Action := MV.Action_None;
            Execute_Action (P);
            Changed := True;
         end;
      end if;
      if Changed then
         Sync_Input_Stream;
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      end if;
   end Handle_Event;

   function Next_Deadline return Unsigned_64 is
      Now        : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Tip_Due    : constant Unsigned_64 := MV.Next_Tooltip_Deadline (View);
      Studio_Due : Unsigned_64 := 0;
   begin
      if Pending_Action /= MV.Action_None then
         return 1;
      end if;
      if View.Model.State in MM.Rec_Recording | MM.Rec_Playing then
         Studio_Due := (if Last_Tick_Ms = 0 then Now + 50 else Last_Tick_Ms + 50);
      end if;
      if Studio_Due = 0 then
         return Tip_Due;
      elsif Tip_Due = 0 then
         return Studio_Due;
      else
         return Unsigned_64'Min (Studio_Due, Tip_Due);
      end if;
   end Next_Deadline;

   procedure On_Deadline
     (Win_Arg : in out CuBit.UI.App.Window;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
      Now     : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      DeltaM  : Positive := 50;
      Tip_Dmg : CuBit.UI.Rect;
   begin
      MV.Tick_Tooltip (View, Now, Tip_Dmg);
      if not CuBit.UI.Is_Empty (Tip_Dmg) then
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      end if;

      if Pending_Action = MV.Action_Close then
         Pending_Action := MV.Action_None;
         Running := False;
         return;
      elsif Pending_Action /= MV.Action_None then
         declare
            P : constant MV.Host_Action := Pending_Action;
         begin
            Pending_Action := MV.Action_None;
            Execute_Action (P);
            Sync_Input_Stream;
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         end;
      end if;
      if View.Model.State in MM.Rec_Recording | MM.Rec_Playing then
         if Last_Tick_Ms /= 0 and then Now > Last_Tick_Ms then
            DeltaM := Positive (Unsigned_64'Min (200, Now - Last_Tick_Ms));
         end if;
         Last_Tick_Ms := Now;
         MM.Step_Studio (View.Model, DeltaM);
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      else
         Last_Tick_Ms := 0;
      end if;
   end On_Deadline;

   procedure On_Shutdown
     (Win_Arg : in out CuBit.UI.App.Window;
      Reason  : CuBit.UI.Input.Close_Reason)
   is
      pragma Unreferenced (Win_Arg, Reason);
   begin
      View.Model.State := MM.Rec_Idle;
      Sync_Input_Stream;
   end On_Shutdown;

   procedure Run_UI is new CuBit.UI.App.Run
     (ui            => UI_St,
      controls      => Controls,
      Render        => Render,
      Handle_Event  => Handle_Event,
      Next_Deadline => Next_Deadline,
      On_Deadline   => On_Deadline,
      Save_Recovery => On_Shutdown,
      Activity_Wait => True);

   Announced    : Boolean;
   Open_Outcome : CuBit.UI.App.Open_Result;
   Mixer_EP     : constant H.Endpoint := Unwrap_Endpoint (Startup.Mixer);
   Capture_EP   : constant H.Endpoint := Unwrap_Endpoint (Startup.Audio_Capture);
   Flags        : constant Unsigned_64 :=
     CuBit.UI.App.WINDOW_FLAG_DECORATED or
     CuBit.UI.App.WINDOW_FLAG_RESIZABLE or
     CuBit.UI.App.WINDOW_FLAG_MINIMIZABLE or
     CuBit.UI.App.WINDOW_FLAG_MAXIMIZABLE or
     CuBit.UI.App.WINDOW_FLAG_CLOSEABLE;
begin
   CuBit.Console_Route.Route_Named ("logstore");
   debugPrint ("audio-mixer-app: starting Studio Recorder & Mixer" & LF);
   CuBit.Logging.Announce ("audio-mixer-app: started", Announced, Startup.Logstore);

   MV.Initialize (View, Seed_Demo => False);
   if H.Valid (Mixer_EP) then
      CuBit.Audio.Bind (Mixer_EP);
   end if;
   if H.Valid (Capture_EP) then
      CuBit.Audio.Bind_Capture (Capture_EP);
   end if;
   Sync_Input_Stream;

   Levels_Outlet := CuBit.Streams.Open_Outlet ("com.cubit-os.audio-mixer.levels");
   Publish_Levels;

   CuBit.UI.App.Open
     (Win, INITIAL_WIDTH, INITIAL_HEIGHT, Flags, Open_Outcome,
      Title => "Studio Recorder & Mixer",
      protected_frames => True,
      minimum_width => MIN_WIDTH,
      minimum_height => MIN_HEIGHT);
   if Open_Outcome /= CuBit.UI.App.Opened then
      debugPrint ("audio-mixer-app: failed to open window" & LF);
      CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Failure);
   end if;

   Run_UI (Win);
   View.Model.State := MM.Rec_Idle;
   Sync_Input_Stream;
   CuBit.UI.App.Close (Win);
   CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Success);
end Main;
