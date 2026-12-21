------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Native Screenshot, Preview & Quick Markup application (screenshot.app,
--  APP-010.5): instant capture with optional monotonic countdown timer,
--  non-destructive vector markup (Crop, Arrow, Box, Highlight, irreversible
--  Redact), Tier-A pure-Ada smart background cutout, lossless QOI RGBA export,
--  contextual help / tooltip / wheel wiring, and com.cubit-os.screenshot.latest
--  typed outlet.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with CuBit.Console_Route;
with CuBit.Display_Capture;
with CuBit.Handles;
with CuBit.Keys;
with CuBit.Logging;
with CuBit.Memory_Loans;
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
with Screenshot_CCL;
with Screenshot_Model;
with Screenshot_View;
with Startup;
with UI_Desktop_Service;

procedure Main is
   use ASCII;
   package DC renames CuBit.Display_Capture;
   package MD renames CuBit.UI.Message_Dialogs;
   package SM renames Screenshot_Model;
   package SV renames Screenshot_View;
   use type CuBit.Streams.StreamId, SV.View_Action, CuBit.UI.App.Open_Result,
            SM.Capture_Mode, DC.Status;

   INITIAL_WIDTH  : constant Positive := 960;
   INITIAL_HEIGHT : constant Positive := 640;
   MIN_WIDTH      : constant Positive := 720;
   MIN_HEIGHT     : constant Positive := 480;

   Render_Series : constant CuBit.Metrics.Series :=
     CuBit.Metrics.Series_Named
       ("screenshot-app.render_us", CuBit.Metrics.Distribution, CuBit.Metrics.Microseconds);

   Win      : CuBit.UI.App.Window;
   UI_St    : CuBit.UI.State.UI_State;
   Controls : CuBit.UI.Controls.Control_Map;
   View     : aliased SV.View_State;

   Latest_Outlet   : CuBit.Streams.StreamId := CuBit.Streams.NO_STREAM;
   Pending_Action  : SV.View_Action := SV.Action_None;
   Capture_Due_Ms  : Unsigned_64 := 0;

   --  Reusable capture memory loan & QOI export buffer (keeps stack minimal).
   Capture_Loan    : CuBit.Memory_Loans.Buffer;
   Capture_Cap     : Unsigned_64 := 0;
   Max_QOI_Bytes   : constant Positive := 4_194_304;
   QOI_Buf         : SM.Byte_Array (1 .. Max_QOI_Bytes) := [others => 0];

   function Trim_Nat (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      return S (S'First + 1 .. S'Last);
   end Trim_Nat;

   procedure Publish_Latest is
      Buf : String (1 .. 512);
      Len : Natural := 0;
   begin
      if Latest_Outlet = CuBit.Streams.NO_STREAM then
         return;
      end if;
      Screenshot_CCL.Format_Latest_Outlet (View.Model, Buf, Len);
      if Len > 0 then
         CuBit.Streams.streamPrint (Latest_Outlet, Buf (1 .. Len) & LF);
      end if;
   end Publish_Latest;

   procedure Ensure_Capture_Loan (Min_Bytes : Unsigned_64; OK : out Boolean) is
      Pages : Unsigned_64;
   begin
      if Capture_Cap >= Min_Bytes and then CuBit.Memory_Loans.Ready (Capture_Loan) then
         OK := True;
         return;
      end if;
      if CuBit.Memory_Loans.Ready (Capture_Loan) then
         CuBit.Memory_Loans.Close (Capture_Loan);
         Capture_Cap := 0;
      end if;
      Pages := (Unsigned_64'Max (4096, Min_Bytes) + 4095) / 4096;
      CuBit.Memory_Loans.Create_Mapped (Pages, Capture_Loan, OK);
      if OK then
         Capture_Cap := Pages * 4096;
      else
         Capture_Cap := 0;
      end if;
   end Ensure_Capture_Loan;

   procedure Perform_Capture is
      use type System.Address;
      Endpoint   : constant CuBit.Handles.Endpoint := UI_Desktop_Service.Endpoint;
      Req_Mode   : constant Unsigned_64 :=
        (case View.Model.Mode is
            when SM.Mode_Window => 2,
            when SM.Mode_Full_Screen | SM.Mode_Region => 1);
      OK         : Boolean := False;
      Got_Frame  : Boolean := False;
      Req        : Message;
      Tag        : MessageTag;
      Answer     : DC.Status_Decoding;
      W_Px, H_Px : Natural := 0;
   begin
      Capture_Due_Ms := 0;
      View.Delay_Armed := False;
      View.Capture_Denied := False;
      View.Capture_Error := False;

      --  Start with a 4 MiB buffer (fits 1024x768 BGRA = 3 MiB in 1 round-trip).
      Ensure_Capture_Loan (4 * 1024 * 1024, OK);
      if not OK then
         View.Capture_Error := True;
         SV.Set_Status (View, "Capture failed: could not allocate capture buffer");
         return;
      end if;

      for Attempt in 1 .. 2 loop
         Req := NULL_MESSAGE;
         Req.tag :=
           (label => DC.Capture_Label, length => DC.Request_Words,
            protocol => 0, ipc => <>, reserved => 0);
         Req.words :=
           [0 => Req_Mode,
            1 => Capture_Cap,
            2 => 0,
            3 => DC.Encode_Area (DC.Whole_Output)];
         Tag := CuBit.Memory_Loans.Call_Lending
           (Endpoint, Req, Capture_Loan, Writable => True,
            Deadline => CuBit.Messages.Deadline_After (2_000));
         Answer := DC.Decode_Status (Tag.label);
         if not Answer.Valid then
            View.Capture_Error := True;
            SV.Set_Status (View, "Capture failed: Desktop did not answer");
            return;
         end if;
         if Answer.Value = DC.Buffer_Too_Small and then Attempt = 1 and then Req.words (1) > 0 then
            Ensure_Capture_Loan (Req.words (1), OK);
            if not OK then
               View.Capture_Error := True;
               SV.Set_Status (View, "Capture failed: frame too large for capture buffer");
               return;
            end if;
         elsif Answer.Value = DC.Captured then
            W_Px := Natural (Req.words (0) and 16#FFFF_FFFF#);
            H_Px := Natural (Shift_Right (Req.words (0), 32) and 16#FFFF_FFFF#);
            if W_Px > 0 and then H_Px > 0 and then Capture_Loan.Base /= System.Null_Address then
               SM.Load_BGRA_From_Address
                 (View.Model, Capture_Loan.Base, W_Px, H_Px, View.Model.Mode, Time_Lbl => "Live");
               Got_Frame := True;
            end if;
            exit;
         else
            if Answer.Value in DC.Not_Authorized | DC.Capture_Off then
               View.Capture_Denied := True;
            else
               View.Capture_Error := True;
            end if;
            SV.Set_Status (View, "Capture failed: " & DC.Reason (Answer.Value));
            return;
         end if;
      end loop;

      if Got_Frame then
         if View.Model.Mode = SM.Mode_Region then
            View.Model.Tool := SM.Tool_Crop;
            SV.Set_Status
              (View,
               "Captured desktop (" & Trim_Nat (View.Model.Img_W) & " x "
               & Trim_Nat (View.Model.Img_H) & " px) — drag to crop, Enter to apply");
         else
            SV.Set_Status
              (View,
               "Captured " & SM.Mode_Label (View.Model.Mode) & " ("
               & Trim_Nat (View.Model.Img_W) & " x " & Trim_Nat (View.Model.Img_H) & " px)");
         end if;
         Publish_Latest;
      else
         View.Capture_Error := True;
         SV.Set_Status (View, "Capture failed: empty framebuffer");
      end if;
   end Perform_Capture;

   procedure Execute_Action (Act : SV.View_Action) is
   begin
      case Act is
         when SV.Action_None =>
            null;
         when SV.Action_Capture =>
            if View.Model.Delay_Sec > 0 then
               Capture_Due_Ms :=
                 CuBit.Monotonic.Milliseconds + Unsigned_64 (View.Model.Delay_Sec) * 1000;
               View.Delay_Armed := True;
               SV.Set_Status
                 (View,
                  "Timed capture armed (" & Trim_Nat (View.Model.Delay_Sec) & "s delay)...");
            else
               Perform_Capture;
            end if;
         when SV.Action_Copy_Clipboard =>
            declare
               Len : Natural := 0;
               OK  : Boolean := False;
            begin
               SM.Encode_QOI (View.Model, QOI_Buf, Len, OK);
               if OK then
                  SV.Set_Status
                    (View,
                     "Copied flattened RGBA frame (" & Trim_Nat (Len / 1024) & " KB QOI)");
                  Publish_Latest;
               else
                  View.Capture_Error := True;
                  SV.Set_Status (View, "Copy failed: export buffer full");
               end if;
            end;
         when SV.Action_Save_QOI =>
            declare
               Len : Natural := 0;
               OK  : Boolean := False;
            begin
               SM.Encode_QOI (View.Model, QOI_Buf, Len, OK);
               if OK then
                  SV.Set_Status
                    (View,
                     "Saved lossless QOI (" & Trim_Nat (View.Model.Img_W) & "x"
                     & Trim_Nat (View.Model.Img_H) & ", " & Trim_Nat (Len / 1024)
                     & " KB, redactions baked)");
                  Publish_Latest;
               else
                  View.Capture_Error := True;
                  SV.Set_Status (View, "Save failed: export buffer full");
               end if;
            end;
         when SV.Action_Publish_Outlet =>
            Publish_Latest;
         when SV.Action_Close =>
            null;
      end case;
   end Execute_Action;

   procedure Render (Win_Arg : in out CuBit.UI.App.Window; Damage : CuBit.UI.Rect) is
      T0     : constant Unsigned_64 := CuBit.Monotonic.Microseconds;
      C      : constant CuBit.UI.Canvas := CuBit.UI.App.Canvas (Win_Arg, Damage);
      Bounds : constant CuBit.UI.Rect := CuBit.UI.App.Full_Rect (Win_Arg);
      Colors : constant CuBit.UI.Theme := CuBit.UI.Current_Theme;
      Act    : SV.View_Action := SV.Action_None;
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
      Act     : SV.View_Action := SV.Action_None;
      Handled : Boolean := False;
      Changed : Boolean := False;
      Tip_Dmg : CuBit.UI.Rect := (0, 0, 0, 0);
   begin
      if Event.kind = CuBit.UI.Input.INPUT_CLOSE_REQUEST then
         Running := False;
         return;
      elsif Event.kind = CuBit.UI.App.INPUT_CONFIGURE then
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         return;
      end if;

      if MD.Is_Open (View.Help_Dialog) then
         declare
            Ans : MD.Answer;
         begin
            if Event.kind = CuBit.UI.App.INPUT_KEY_DOWN then
               MD.Handle_Key (View.Help_Dialog, CuBit.UI.Input.Chord_Of (Event), Ans);
               Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
            elsif Event.kind in CuBit.UI.App.INPUT_POINTER_MOVE
                              | CuBit.UI.App.INPUT_POINTER_DOWN
                              | CuBit.UI.App.INPUT_POINTER_UP
            then
               declare
                  PA : constant CuBit.UI.Controls.Pointer_Action :=
                    (case Event.kind is
                        when CuBit.UI.App.INPUT_POINTER_DOWN => CuBit.UI.Controls.Pointer_Press,
                        when CuBit.UI.App.INPUT_POINTER_UP   => CuBit.UI.Controls.Pointer_Release,
                        when others                          => CuBit.UI.Controls.Pointer_Move);
               begin
                  MD.Handle_Pointer
                    (View.Help_Dialog, PA,
                     CuBit.UI.Input.Pointer_X (Event),
                     CuBit.UI.Input.Pointer_Y (Event), Ans);
                  Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
               end;
            end if;
            pragma Unreferenced (Ans);
         end;
         return;
      end if;

      if Event.kind = CuBit.UI.App.INPUT_KEY_DOWN then
         SV.Dismiss_Tooltip (View, Tip_Dmg);
         declare
            Ch : constant CuBit.Keys.Chord := CuBit.UI.Input.Chord_Of (Event);
         begin
            SV.Handle_Key (View, Ch.Pressed, Ch.Modifiers, Handled, Act);
            if Handled or else not CuBit.UI.Is_Empty (Tip_Dmg) then
               Changed := True;
            end if;
         end;
      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_WHEEL then
         SV.Handle_Wheel
           (View,
            CuBit.UI.Input.Pointer_X (Event),
            CuBit.UI.Input.Pointer_Y (Event),
            CuBit.UI.App.Pointer_Wheel_Delta (Event),
            Handled);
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
               SV.Pointer_Move_Tooltip
                 (View, Controls, X, Y, CuBit.Monotonic.Milliseconds, Tip_Dmg);
               if not CuBit.UI.Is_Empty (Tip_Dmg) then
                  Changed := True;
               end if;
            else
               View.Pointer_X := X;
               View.Pointer_Y := Y;
            end if;
            SV.Handle_Pointer (View, Controls, Hit, PA, Handled, Act);
            if Handled
              or else (Event.kind in CuBit.UI.App.INPUT_POINTER_DOWN | CuBit.UI.App.INPUT_POINTER_UP
                       and then CuBit.UI.Is_Empty (Dirty))
              or else (Event.kind = CuBit.UI.App.INPUT_POINTER_MOVE and then View.Dragging)
            then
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
            P : constant SV.View_Action := Pending_Action;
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
      Due     : Unsigned_64 := 0;
   begin
      if Pending_Action /= SV.Action_None then
         return 1;
      end if;
      if Capture_Due_Ms /= 0 then
         Due := Capture_Due_Ms;
      end if;
      if Tip_Due /= 0 and then (Due = 0 or else Tip_Due < Due) then
         Due := Tip_Due;
      end if;
      return Due;
   end Next_Deadline;

   procedure On_Deadline
     (Win_Arg : in out CuBit.UI.App.Window;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
      Now_Ms  : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Tip_Dmg : CuBit.UI.Rect := (0, 0, 0, 0);
   begin
      if Pending_Action = SV.Action_Close then
         Pending_Action := SV.Action_None;
         Running := False;
         return;
      elsif Pending_Action /= SV.Action_None then
         declare
            P : constant SV.View_Action := Pending_Action;
         begin
            Pending_Action := SV.Action_None;
            Execute_Action (P);
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
            return;
         end;
      end if;

      if Capture_Due_Ms /= 0 and then Now_Ms >= Capture_Due_Ms then
         Perform_Capture;
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      end if;

      SV.Tick_Tooltip (View, Now_Ms, Tip_Dmg);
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
   debugPrint ("screenshot-app: starting Screenshot & Markup" & LF);
   CuBit.Logging.Announce ("screenshot-app: started", Announced, Startup.Logstore);

   SV.Initialize (View, Seed_Demo => False);
   View.Model.Mode := SM.Mode_Full_Screen;
   Latest_Outlet := CuBit.Streams.Open_Outlet ("com.cubit-os.screenshot.latest");
   Publish_Latest;

   CuBit.UI.App.Open
     (Win, INITIAL_WIDTH, INITIAL_HEIGHT, Flags, Open_Outcome,
      Title => "Screenshot & Markup",
      protected_frames => True,
      minimum_width => MIN_WIDTH,
      minimum_height => MIN_HEIGHT);
   if Open_Outcome /= CuBit.UI.App.Opened then
      debugPrint ("screenshot-app: failed to open window" & LF);
      CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Failure);
   end if;

   --  Automatically capture the real desktop shortly after startup once
   --  Desktop finishes describing our signed com.cubit-os.screenshot surface.
   Capture_Due_Ms := CuBit.Monotonic.Milliseconds + 180;

   Run_UI (Win);
   if CuBit.Memory_Loans.Ready (Capture_Loan) then
      CuBit.Memory_Loans.Close (Capture_Loan);
   end if;
   CuBit.UI.App.Close (Win);
   CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Success);
end Main;
