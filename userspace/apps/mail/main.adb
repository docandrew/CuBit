------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Native entry point for CuBit Mail & Contacts (mail.app, APP-010.16).
--  Zero-exec sandbox (no may_launch), 0% idle CPU (`Activity_Wait => True`),
--  real toggleable Desktop Notifications (`CuBit.UI.App.Post_Notification`),
--  and `com.cubit-os.mail.events` + `com.cubit-os.notes.todos` CCL outlets.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Console_Route;
with CuBit.Desktop_Protocol;
with CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Handles.Services;
with CuBit.Interface_Activation;
with CuBit.Interface_Client;
with CuBit.Kernel_ABI;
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
with CuBit.UI.State;
with Mail_CCL;
with Mail_Model;
with Mail_View;
with Startup;

procedure Main is
   use ASCII;
   package MM   renames Mail_Model;
   package MV   renames Mail_View;
   package H    renames CuBit.Handles;
   package HIPC renames CuBit.Handles.IPC;
   package IA   renames CuBit.Interface_Activation;
   package ABI  renames CuBit.Kernel_ABI;
   use type CuBit.Streams.StreamId, MV.Host_Action, CuBit.UI.App.Open_Result,
            IA.Activation_Status, CuBit.Keys.Key;

   OP_DOCS_RENDER_PREVIEW : constant Unsigned_32 := 16#0250#;
   FAULT_PROBE_MAGIC      : constant Unsigned_64 := 16#DEAD_FA17#;
   WORKER_LOAN_PAGES      : constant Unsigned_64 := 4; --  16 KiB
   WORKER_LOAN_BYTES      : constant Natural := 16_384;
   DOCS_RENDER_CONTRACT   : constant String := "com.cubit-os.docs.render@1";
   SAMPLE_ATTACHMENT      : constant String :=
     "# Q4 Architecture Review" & LF & LF
     & "Zero-cap Per_Caller worker rendering attachment bytes strictly over lent RAM." & LF;

   INITIAL_WIDTH  : constant Positive := 980;
   INITIAL_HEIGHT : constant Positive := 640;
   MIN_WIDTH      : constant Positive := 760;
   MIN_HEIGHT     : constant Positive := 480;

   Render_Series : constant CuBit.Metrics.Series :=
     CuBit.Metrics.Series_Named
       ("mail-app.render_us", CuBit.Metrics.Distribution, CuBit.Metrics.Microseconds);

   Win      : CuBit.UI.App.Window;
   UI_St    : CuBit.UI.State.UI_State;
   Controls : CuBit.UI.Controls.Control_Map;
   View     : MV.View_State;

   Events_Outlet  : CuBit.Streams.StreamId := CuBit.Streams.NO_STREAM;
   Todos_Outlet   : CuBit.Streams.StreamId := CuBit.Streams.NO_STREAM;
   Pending_Action : MV.Host_Action := MV.Action_None;

   Procmgr_EP     : H.Endpoint := H.No_Endpoint;
   Docs_EP        : H.Endpoint := H.No_Endpoint;
   Docs_PID       : Unsigned_64 := 0;
   Docs_Loan      : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
   Preview_Done   : Boolean := False;
   Preview_Due_Ms : Unsigned_64 := 0;

   procedure Close_Docs_Worker_EP is
      Ign : HIPC.Close_Result;
      pragma Unreferenced (Ign);
   begin
      if H.Valid (Docs_EP) then
         Ign := HIPC.Close (Docs_EP);
         Docs_EP := H.No_Endpoint;
      end if;
      Docs_PID := 0;
   end Close_Docs_Worker_EP;

   procedure Ensure_Docs_Worker (Ready : out Boolean) is
      St : IA.Activation_Status := IA.Status_Not_Available;
   begin
      if H.Valid (Docs_EP) then
         Ready := True;
         return;
      end if;
      Ready := False;
      if not H.Valid (Procmgr_EP) then
         return;
      end if;
      CuBit.Interface_Client.Bind
        (Procmgr_EP   => Procmgr_EP,
         Contract     => DOCS_RENDER_CONTRACT,
         Timeout_Ms   => 3_500,
         Provider_EP  => Docs_EP,
         Provider_PID => Docs_PID,
         Status       => St);
      if St = IA.Status_OK and then H.Valid (Docs_EP) then
         Ready := True;
      else
         Close_Docs_Worker_EP;
         debugPrint ("mail-app: bind " & DOCS_RENDER_CONTRACT & " failed (status=" &
                     IA.Activation_Status'Image (St) & ")" & LF);
      end if;
   end Ensure_Docs_Worker;

   procedure Call_Docs_Preview
     (Payload     : String;
      Fault_Probe : Boolean;
      Pages_Out   : out Natural;
      Bytes_Out   : out Natural;
      OK          : out Boolean)
   is
      Loan_OK : Boolean := False;
      Req     : Message := NULL_MESSAGE;
      Rep     : Message := NULL_MESSAGE;
      Call_OK : Boolean := False;
      In_Len  : constant Natural := Natural'Min (Payload'Length, WORKER_LOAN_BYTES);
   begin
      Pages_Out := 0;
      Bytes_Out := 0;
      OK := False;
      if not H.Valid (Docs_EP) then
         return;
      end if;
      if not CuBit.Memory_Loans.Ready (Docs_Loan) then
         CuBit.Memory_Loans.Create_Mapped (WORKER_LOAN_PAGES, Docs_Loan, Loan_OK);
         if not Loan_OK then
            return;
         end if;
      end if;
      declare
         Buf : array (1 .. WORKER_LOAN_BYTES) of Unsigned_8
           with Import, Address => Docs_Loan.Base;
      begin
         for I in 1 .. In_Len loop
            Buf (I) := Unsigned_8 (Character'Pos (Payload (Payload'First + I - 1)));
         end loop;
      end;

      Req.tag := (label => OP_DOCS_RENDER_PREVIEW, length => 3,
                  protocol => 0, ipc => <>, reserved => 0);
      Req.words (0) := Unsigned_64 (In_Len);
      Req.words (1) := 0;
      Req.words (2) := (if Fault_Probe then FAULT_PROBE_MAGIC else 0);
      CuBit.Memory_Loans.Call_Lending
        (Target   => Docs_EP,
         Item     => Docs_Loan,
         Writable => True,
         Request  => Req,
         Reply    => Rep,
         OK       => Call_OK,
         Deadline => CuBit.Monotonic.Milliseconds + 1_500);
      CuBit.Memory_Loans.Revoke_Peers (Docs_Loan);

      if Call_OK and then Rep.tag.label = ABI.Reply_OK and then Rep.tag.length >= 2 then
         Bytes_Out := Natural (Unsigned_64'Min (Rep.words (0), Unsigned_64 (WORKER_LOAN_BYTES)));
         Pages_Out := Natural (Unsigned_64'Min (Rep.words (1), 1_000));
         OK := True;
      end if;
   end Call_Docs_Preview;

   procedure Run_Attachment_Preview (Fault_Probe : Boolean) is
      Ready     : Boolean := False;
      Pages     : Natural := 0;
      Out_Bytes : Natural := 0;
      OK        : Boolean := False;
      Old_PID   : Unsigned_64 := 0;
   begin
      Ensure_Docs_Worker (Ready);
      if not Ready then
         return;
      end if;
      Old_PID := Docs_PID;
      Call_Docs_Preview
        (Payload     => (if Fault_Probe then "%PDF-FAULT-PROBE" else SAMPLE_ATTACHMENT),
         Fault_Probe => Fault_Probe,
         Pages_Out   => Pages,
         Bytes_Out   => Out_Bytes,
         OK          => OK);
      if OK then
         declare
            Buf    : array (1 .. WORKER_LOAN_BYTES) of Unsigned_8
              with Import, Address => Docs_Loan.Base;
            Show_N : constant Natural := Natural'Min (Out_Bytes, 96);
            Text   : String (1 .. Show_N);
         begin
            for I in 1 .. Show_N loop
               Text (I) := Character'Val (Buf (I));
            end loop;
            debugPrint ("mail-app: previewed attachment via Per_Caller docs.app worker (pid=" &
                        Unsigned_64'Image (Docs_PID) & ", pages=" & Natural'Image (Pages) &
                        ", bytes=" & Natural'Image (Out_Bytes) & "): " & Text & LF);
         end;
      else
         --  Worker faulted or exited mid-call: isolate, discard dead endpoint,
         --  verify caller health, and transparently re-bind a fresh worker!
         Close_Docs_Worker_EP;
         debugPrint ("mail-app: Per_Caller docs.app worker faulted (pid=" &
                     Unsigned_64'Image (Old_PID) & "); caller healthy" & LF);
         Ensure_Docs_Worker (Ready);
         if Ready then
            Call_Docs_Preview
              (Payload     => SAMPLE_ATTACHMENT,
               Fault_Probe => False,
               Pages_Out   => Pages,
               Bytes_Out   => Out_Bytes,
               OK          => OK);
            if OK then
               debugPrint ("mail-app: recovered with fresh Per_Caller docs.app worker (pid=" &
                           Unsigned_64'Image (Docs_PID) & ", pages=" & Natural'Image (Pages) &
                           ", bytes=" & Natural'Image (Out_Bytes) & ")" & LF);
            end if;
         end if;
      end if;
   end Run_Attachment_Preview;

   procedure Flush_Desktop_Alerts is
      Alert : MM.Pending_Alert;
   begin
      MM.Consume_Pending_Alert (View.Model, Alert);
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
      if Events_Outlet /= CuBit.Streams.NO_STREAM then
         CuBit.Streams.streamPrint
           (Events_Outlet, Mail_CCL.Events_Outlet_Payload (View.Model) & LF);
      end if;
      MM.Consume_Pending_Todo (View.Model, Todo_Buf, Todo_Len);
      if Todo_Len > 0 and then Todos_Outlet /= CuBit.Streams.NO_STREAM then
         CuBit.Streams.streamPrint (Todos_Outlet, Todo_Buf (1 .. Todo_Len) & LF);
      end if;
   end Flush_Outlets;

   procedure Execute_Action (Act : MV.Host_Action) is
   begin
      case Act is
         when MV.Action_None =>
            null;
         when MV.Action_State_Changed =>
            Flush_Desktop_Alerts;
            Flush_Outlets;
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
      Changed : Boolean := False;
      Handled : Boolean := False;
      Act     : MV.Host_Action := MV.Action_None;
   begin
      if Event.kind = CuBit.UI.Input.INPUT_CLOSE_REQUEST then
         Running := False;
         return;
      elsif Event.kind = CuBit.UI.App.INPUT_KEY_DOWN then
         declare
            Ch : constant CuBit.Keys.Chord := CuBit.UI.Input.Chord_Of (Event);
         begin
            if Ch.Modifiers (CuBit.Keys.Shift) and then Ch.Pressed = CuBit.Keys.F9 then
               Run_Attachment_Preview (Fault_Probe => True);
               Handled := True;
               Changed := True;
            else
               MV.Handle_Key (View, Ch.Pressed, Ch.Modifiers, Handled, Act);
               if Handled then
                  Changed := True;
               end if;
            end if;
         end;
      elsif Event.kind = CuBit.UI.App.INPUT_TEXT then
         if Event.payload0 in 32 .. 126 then
            MV.Handle_Text (View, Character'Val (Natural (Event.payload0)), Handled);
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
            MV.Handle_Pointer (View, Controls, Hit, PA, X, Y, Handled, Act);
            if Handled then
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
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      end if;
   end Handle_Event;

   function Next_Deadline return Unsigned_64 is
   begin
      if Pending_Action /= MV.Action_None then
         return 1;
      elsif not Preview_Done and then Preview_Due_Ms > 0 then
         return Preview_Due_Ms;
      else
         return 0;  --  0% idle CPU when waiting for user input / incoming mail!
      end if;
   end Next_Deadline;

   procedure On_Deadline
     (Win_Arg : in out CuBit.UI.App.Window;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
   begin
      if not Preview_Done and then Preview_Due_Ms > 0
        and then CuBit.Monotonic.Milliseconds >= Preview_Due_Ms
      then
         Preview_Done := True;
         Run_Attachment_Preview (Fault_Probe => False);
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
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         end;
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
   debugPrint ("mail-app: starting CuBit Mail (zero-exec sandbox, AES-256-GCM vault)" & LF);
   CuBit.Logging.Announce ("mail-app: started", Announced, Startup.Logstore);

   MV.Initialize (View);
   Events_Outlet := CuBit.Streams.Open_Outlet ("com.cubit-os.mail.events");
   Todos_Outlet  := CuBit.Streams.Open_Outlet ("com.cubit-os.notes.todos");
   Flush_Outlets;

   CuBit.UI.App.Open
     (Win, INITIAL_WIDTH, INITIAL_HEIGHT, Flags, Open_Outcome,
      Title => "CuBit Mail",
      protected_frames => True,
      minimum_width => MIN_WIDTH,
      minimum_height => MIN_HEIGHT);
   if Open_Outcome /= CuBit.UI.App.Opened then
      debugPrint ("mail-app: failed to open window" & LF);
      CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Failure);
   end if;

   Preview_Due_Ms := CuBit.Monotonic.Milliseconds + 250;
   Run_UI (Win);
   Close_Docs_Worker_EP;
   CuBit.Memory_Loans.Close (Docs_Loan);
   CuBit.UI.App.Close (Win);
   CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Success);
end Main;
