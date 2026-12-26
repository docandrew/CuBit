------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Native Document & PDF Viewer (docs.app, APP-010.13):
--  Read-only isolated PDF 1.4-1.7, EPUB 3 (via hardened CuBit.Archive), and
--  Markdown viewer with Outline/TOC, full-text search, bookmarks, async
--  Open Document dialog (CuBit.UI.File_Browser), and com.cubit-os.docs.reading.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with CuBit.Console_Route;
with CuBit.Control_Events;
with CuBit.Document;
with CuBit.Foundation;
with CuBit.Foundation.App;
with CuBit.Foundation.Runtime;
with CuBit.Handles;
with CuBit.Handles.Memory_Objects;
with CuBit.Handles.Services;
with CuBit.Handles.Startup;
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
with CuBit.UI.Clipboard;
with CuBit.UI.Controls;
with CuBit.UI.File_Browser;
with CuBit.UI.Input;
with CuBit.UI.State;
with Docs_CCL;
with Docs_Model;
with Docs_View;
with Startup;
with UI_Desktop_Service;

procedure Main is
   use ASCII;
   package DM   renames Docs_Model;
   package DV   renames Docs_View;
   package FB   renames CuBit.UI.File_Browser;
   package H    renames CuBit.Handles;
   package MO   renames CuBit.Handles.Memory_Objects;
   package ABI  renames CuBit.Kernel_ABI;
   package RT   renames CuBit.Foundation.Runtime;
   use type CuBit.Streams.StreamId, DV.Host_Action, CuBit.UI.App.Open_Result, FB.Byte_Array_Ptr,
            CuBit.Document.Document_Ptr, CuBit.Control_Events.Event_Kind,
            CuBit.Control_Events.Control_Kind;

   OP_DOCS_RENDER_PREVIEW : constant Unsigned_32 := 16#0250#;
   FAULT_PROBE_MAGIC      : constant Unsigned_64 := 16#DEAD_FA17#;
   WORKER_LOAN_BYTES      : constant Unsigned_64 := 16_384;

   INITIAL_WIDTH  : constant Positive := 960;
   INITIAL_HEIGHT : constant Positive := 640;
   MIN_WIDTH      : constant Positive := 720;
   MIN_HEIGHT     : constant Positive := 480;

   Render_Series : constant CuBit.Metrics.Series :=
     CuBit.Metrics.Series_Named
       ("docs-app.render_us", CuBit.Metrics.Distribution, CuBit.Metrics.Microseconds);

   Win      : CuBit.UI.App.Window;
   UI_St    : CuBit.UI.State.UI_State;
   Controls : CuBit.UI.Controls.Control_Map;
   View     : aliased DV.View_State;

   Reading_Outlet : CuBit.Streams.StreamId := CuBit.Streams.NO_STREAM;
   Pending_Action : DV.Host_Action := DV.Action_None;

   function Unwrap_Endpoint (Opt : H.Startup.Optional_Endpoint) return H.Endpoint is
     (if Opt.Present then Opt.Value else H.No_Endpoint);

   procedure Publish_Reading is
      Payload : constant String := Docs_CCL.Reading_Payload (View.Model);
   begin
      if Reading_Outlet = CuBit.Streams.NO_STREAM then
         return;
      end if;
      CuBit.Streams.streamPrint (Reading_Outlet, Payload & LF);
   end Publish_Reading;

   procedure Execute_Action (Act : DV.Host_Action) is
   begin
      case Act is
         when DV.Action_None | DV.Action_Close =>
            null;
         when DV.Action_Open_File =>
            FB.Open
              (Title          => "Open Document",
               Default_Folder => "@home/Documents/",
               Kind_Label     => "Document",
               Empty_Label    => "No documents in this folder.");
         when DV.Action_Copy_Page =>
            declare
               Page_Txt : constant String := DM.Current_Page_Text (View.Model);
               Copy_Res : CuBit.UI.Clipboard.Outcome;
            begin
               if Page_Txt'Length > 0 then
                  CuBit.UI.Clipboard.Copy_Text
                    (CuBit.UI.App.Surface_ID (Win),
                     Page_Txt,
                     CuBit.UI.Clipboard.Ordinary,
                     Copy_Res);
                  DV.Set_Notice
                    (View,
                     (if Copy_Res in CuBit.UI.Clipboard.Done
                      then "Copied page text to clipboard"
                      else "Press Ctrl+C to copy page text"));
               end if;
            end;
         when DV.Action_Reading_Changed =>
            Publish_Reading;
      end case;
   end Execute_Action;

   procedure Apply_Async_Files (Dirty : in out CuBit.UI.Rect; Win_Arg : CuBit.UI.App.Window) is
      Loaded  : FB.Loaded_File;
      Got     : Boolean := False;
      Updated : Boolean := False;
   begin
      FB.Poll_Activity (Loaded, Got, Updated);
      if Got and then Loaded.Ok and then Loaded.Data /= null and then Loaded.Length > 0 then
         declare
            Data_Copy : CuBit.Document.Byte_Array (1 .. Loaded.Length);
            Ok        : Boolean := False;
            Name_S    : constant String := Loaded.Name (1 .. Loaded.Name_Len);
         begin
            for I in 1 .. Loaded.Length loop
               Data_Copy (I) := Loaded.Data.all (I);
            end loop;
            FB.Free_Bytes (Loaded.Data);
            DM.Load_Bytes (View.Model, Name_S, Data_Copy, Ok);
            if Ok then
               Publish_Reading;
            else
               DM.Set_Status (View.Model, "Could not parse document: " & Name_S);
            end if;
         end;
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      elsif Got then
         FB.Free_Bytes (Loaded.Data);
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      elsif Updated then
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      end if;
   end Apply_Async_Files;

   procedure Render (Win_Arg : in out CuBit.UI.App.Window; Damage : CuBit.UI.Rect) is
      T0     : constant Unsigned_64 := CuBit.Monotonic.Microseconds;
      C      : constant CuBit.UI.Canvas := CuBit.UI.App.Canvas (Win_Arg, Damage);
      Bounds : constant CuBit.UI.Rect := CuBit.UI.App.Full_Rect (Win_Arg);
      Colors : constant CuBit.UI.Theme := CuBit.UI.Current_Theme;
      Act    : DV.Host_Action := DV.Action_None;
   begin
      CuBit.UI.State.Begin_Frame (UI_St);
      DV.Render (View, C, UI_St, Controls, Bounds, Bounds, Colors, Act);
      if FB.Is_Open then
         CuBit.UI.Controls.Clear (Controls);
         FB.Draw (C, Colors);
      end if;
      CuBit.UI.State.Finish_Frame (UI_St);
      if Act /= DV.Action_None then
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
      Act     : DV.Host_Action := DV.Action_None;
   begin
      if Event.kind = CuBit.UI.Input.INPUT_CLOSE_REQUEST then
         Running := False;
         return;
      end if;

      if FB.Is_Open then
         FB.Handle_Input (Event, CuBit.UI.App.Width (Win_Arg), CuBit.UI.App.Height (Win_Arg), Handled);
         Apply_Async_Files (Dirty, Win_Arg);
         if Handled then
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         end if;
         return;
      end if;

      if Event.kind = CuBit.UI.App.INPUT_KEY_DOWN then
         declare
            Ch : constant CuBit.Keys.Chord := CuBit.UI.Input.Chord_Of (Event);
         begin
            DV.Handle_Key (View, Ch.Pressed, Ch.Modifiers, Handled, Act);
            if Handled then Changed := True; end if;
         end;
      elsif Event.kind = CuBit.UI.App.INPUT_TEXT then
         if Event.payload0 in 32 .. 126 then
            DV.Handle_Text (View, [1 => Character'Val (Natural (Event.payload0))], Handled, Act);
            if Handled then Changed := True; end if;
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
            DV.Handle_Pointer
              (View, Controls, Hit, PA, X, Y, Handled, Act,
               Now_Ms => CuBit.Monotonic.Milliseconds);
            if Handled then Changed := True; end if;
         end;
      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_WHEEL then
         DV.Handle_Wheel
           (View,
            CuBit.UI.Input.Pointer_X (Event),
            CuBit.UI.Input.Pointer_Y (Event),
            CuBit.UI.App.Pointer_Wheel_Delta (Event),
            Handled, Act);
         if Handled then Changed := True; end if;
      end if;

      if Act = DV.Action_Close or else Pending_Action = DV.Action_Close then
         Pending_Action := DV.Action_None;
         Running := False;
         return;
      elsif Act /= DV.Action_None then
         Execute_Action (Act);
         Changed := True;
      elsif Pending_Action /= DV.Action_None then
         declare
            P : constant DV.Host_Action := Pending_Action;
         begin
            Pending_Action := DV.Action_None;
            Execute_Action (P);
            Changed := True;
         end;
      end if;
      if Changed then
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      end if;
   end Handle_Event;

   function Next_Deadline return Unsigned_64 is
      Tip_Due : constant Unsigned_64 := DV.Next_Tooltip_Deadline (View);
   begin
      if Pending_Action /= DV.Action_None then
         return 1;
      end if;
      return Tip_Due;
   end Next_Deadline;

   procedure On_Deadline
     (Win_Arg : in out CuBit.UI.App.Window;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
      Tip_Dmg : CuBit.UI.Rect;
   begin
      if Pending_Action = DV.Action_Close then
         Pending_Action := DV.Action_None;
         Running := False;
         return;
      elsif Pending_Action /= DV.Action_None then
         declare
            P : constant DV.Host_Action := Pending_Action;
         begin
            Pending_Action := DV.Action_None;
            Execute_Action (P);
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         end;
      else
         DV.Tick_Tooltip (View, CuBit.Monotonic.Milliseconds, Tip_Dmg);
         if not CuBit.UI.Is_Empty (Tip_Dmg) then
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         end if;
      end if;
   end On_Deadline;

   procedure On_Activity
     (Win_Arg : in out CuBit.UI.App.Window;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
      pragma Unreferenced (Running);
   begin
      Apply_Async_Files (Dirty, Win_Arg);
   end On_Activity;

   procedure Run_UI is new CuBit.UI.App.Run
     (ui            => UI_St,
      controls      => Controls,
      Render        => Render,
      Handle_Event  => Handle_Event,
      Next_Deadline => Next_Deadline,
      On_Deadline   => On_Deadline,
      Activity_Wait => True,
      On_Activity   => On_Activity);

   procedure Run_Pure_Worker_Loop is
      Procmgr_EP   : H.Endpoint := H.No_Endpoint;
      Fault_Prefix : constant String := "%PDF-FAULT-PROBE";

      function Trim_Nat (N : Natural) return String is
         S : constant String := Natural'Image (N);
      begin
         return (if S'Length > 1 and then S (S'First) = ' ' then S (S'First + 1 .. S'Last) else S);
      end Trim_Nat;

      procedure Handle_Render_RPC (Sender : Process_ID; Req : Message) is
         Loan         : MO.Memory := MO.No_Memory;
         Mapped       : System.Address := System.Null_Address;
         Mapped_Bytes : Unsigned_64 := 0;
         Map_OK       : Boolean := False;
         Ans          : Message := NULL_MESSAGE;
      begin
         if Req.tag.length >= 3 and then Req.words (2) = FAULT_PROBE_MAGIC then
            RT.Drain_Carried_Handles (Sender, 2);
            debugPrint ("docs-worker: fault probe triggered; terminating worker" & LF);
            CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Failure);
         end if;

         CuBit.Memory_Loans.Map_Offered
           (Sender, WORKER_LOAN_BYTES, True, Loan, Mapped, Mapped_Bytes, Map_OK);
         if not Map_OK then
            Ans.tag := (label => ABI.Reply_Error, length => 0, protocol => 0, ipc => <>, reserved => 0);
            RT.Send_Reply (Sender, Ans);
            return;
         end if;

         declare
            In_Len  : constant Natural :=
              (if Req.tag.length >= 1
               then Natural (Unsigned_64'Min (Req.words (0), WORKER_LOAN_BYTES))
               else 0);
            Buf     : array (1 .. Natural (WORKER_LOAN_BYTES)) of Unsigned_8
              with Import, Address => Mapped;
            Doc     : CuBit.Document.Document_Ptr := null;
            Parse_OK : Boolean := False;
         begin
            if In_Len >= Fault_Prefix'Length then
               declare
                  Match : Boolean := True;
               begin
                  for I in 1 .. Fault_Prefix'Length loop
                     if Character'Val (Buf (I)) /= Fault_Prefix (I) then
                        Match := False;
                        exit;
                     end if;
                  end loop;
                  if Match then
                     CuBit.Memory_Loans.Close_Mapped (Loan);
                     RT.Drain_Carried_Handles (Sender, 2);
                     debugPrint ("docs-worker: fault probe payload triggered; terminating worker" & LF);
                     CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Failure);
                  end if;
               end;
            end if;

            if In_Len > 0 then
               declare
                  In_Data : CuBit.Document.Byte_Array (1 .. In_Len);
               begin
                  for I in 1 .. In_Len loop
                     In_Data (I) := Buf (I);
                  end loop;
                  CuBit.Document.Load_Document (In_Data, "attachment.md", Doc, Parse_OK);
               end;
            end if;

            if Parse_OK and then Doc /= null then
               declare
                  Excerpt : constant String :=
                    (if Doc.Page_Count >= 1 and then Doc.Pages (1).Elem_Count >= 1
                     then CuBit.Document.Elem_Text (Doc.Pages (1).Elems (1))
                     else "");
                  Summary : constant String :=
                    "FORMAT=" & CuBit.Document.Format_Name (Doc.Format)
                    & " | TITLE=" & CuBit.Document.Doc_Title (Doc.all)
                    & " | PAGES=" & Trim_Nat (Doc.Page_Count)
                    & " | EXCERPT=" & Excerpt;
                  Out_Len : constant Natural :=
                    Natural'Min (Summary'Length, Natural (WORKER_LOAN_BYTES));
                  Pages   : constant Natural := Doc.Page_Count;
               begin
                  for I in 1 .. Out_Len loop
                     Buf (I) := Unsigned_8 (Character'Pos (Summary (Summary'First + I - 1)));
                  end loop;
                  CuBit.Document.Free_Document (Doc);
                  CuBit.Memory_Loans.Close_Mapped (Loan);
                  Ans.tag := (label => ABI.Reply_OK, length => 2, protocol => 0, ipc => <>, reserved => 0);
                  Ans.words (0) := Unsigned_64 (Out_Len);
                  Ans.words (1) := Unsigned_64 (Pages);
                  RT.Send_Reply (Sender, Ans);
               end;
            else
               CuBit.Document.Free_Document (Doc);
               CuBit.Memory_Loans.Close_Mapped (Loan);
               Ans.tag := (label => ABI.Reply_Error, length => 0, protocol => 0, ipc => <>, reserved => 0);
               RT.Send_Reply (Sender, Ans);
            end if;
         end;
      end Handle_Render_RPC;

      procedure Worker_Init (OK : out Boolean) is
         Strip_Net : Boolean := False;
         Ready_OK  : Boolean := False;
      begin
         if Startup.Procmgr.Present then
            Procmgr_EP := CuBit.Handles.Services.Process_Manager.Handle (Startup.Procmgr.Value);
         end if;
         debugPrint ("docs-worker: starting zero-cap Per_Caller Pure_Worker (fs_present=" &
                     Boolean'Image (Startup.Filesystem.Present) &
                     ", desktop_present=" & Boolean'Image (H.Valid (UI_Desktop_Service.Endpoint)) &
                     ")" & LF);
         CuBit.Interface_Client.Notify_Ready
           (Procmgr_EP, As_GUI => False, Strip_Network => Strip_Net, OK => Ready_OK);
         debugPrint ("docs-worker: notified procmgr Ready_Headless (ok=" &
                     Boolean'Image (Ready_OK) & ")" & LF);
         OK := True;
      end Worker_Init;

      procedure Worker_On_Event
        (Item : CuBit.Control_Events.Event;
         Done : in out Boolean)
      is
      begin
         if Item.Kind = CuBit.Control_Events.Control
           and then Item.Control in CuBit.Control_Events.Stop | CuBit.Control_Events.Interrupt
         then
            Done := True;
         end if;
      end Worker_On_Event;

      procedure Worker_Step
        (Now  : CuBit.Foundation.Milliseconds;
         Done : in out Boolean)
      is
         pragma Unreferenced (Now);
         Sender   : Process_ID := No_Process;
         Req      : Message := NULL_MESSAGE;
         Received : Boolean := False;
      begin
         for I in 1 .. 8 loop
            exit when Done or else RT.Stop_Requested;
            RT.Poll_Request (Sender, Req, Received);
            exit when not Received;
            if Req.tag.label = OP_DOCS_RENDER_PREVIEW then
               Handle_Render_RPC (Sender, Req);
            else
               RT.Reply_Message (Sender, CuBit.Foundation.Operation_Label (ABI.Reply_Error));
            end if;
            RT.Drain_Carried_Handles (Sender, 2);
         end loop;
      end Worker_Step;

      procedure Worker_Quiesce is
      begin
         debugPrint ("docs-worker: exiting cleanly on Stop" & LF);
      end Worker_Quiesce;

      package Worker_App is new CuBit.Foundation.App
        (Route_Console_To_Logstore => False,
         Max_Carried_Handles       => 2,
         Deliver_Control_Events    => True,
         Init                      => Worker_Init,
         Step                      => Worker_Step,
         On_Event                  => Worker_On_Event,
         Quiesce                   => Worker_Quiesce);
   begin
      Worker_App.Run;
   end Run_Pure_Worker_Loop;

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
   if not H.Valid (UI_Desktop_Service.Endpoint) then
      Run_Pure_Worker_Loop;
      CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Success);
   end if;
   debugPrint ("docs-app: starting Document & PDF Viewer" & LF);
   CuBit.Logging.Announce ("docs-app: started", Announced, Startup.Logstore);

   DV.Initialize (View, Seed_Demo => False);
   FB.Start (Unwrap_Endpoint (Startup.Filesystem));
   Reading_Outlet := CuBit.Streams.Open_Outlet ("com.cubit-os.docs.reading");
   Publish_Reading;

   CuBit.UI.App.Open
     (Win, INITIAL_WIDTH, INITIAL_HEIGHT, Flags, Open_Outcome,
      Title => "Document & PDF Viewer",
      protected_frames => True,
      minimum_width => MIN_WIDTH,
      minimum_height => MIN_HEIGHT);
   if Open_Outcome /= CuBit.UI.App.Opened then
      debugPrint ("docs-app: failed to open window" & LF);
      FB.Stop;
      CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Failure);
   end if;

   Run_UI (Win);
   FB.Stop;
   CuBit.UI.App.Close (Win);
   CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Success);
end Main;
