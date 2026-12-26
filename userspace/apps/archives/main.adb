------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Native Hardened Archive Manager (archives.app, APP-010.8):
--  TAR, TAR.GZ, ZIP, and TAR.ZST inspection, CRC-32 verification, safe
--  SPARK-Confined extraction, async Open Archive dialog (CuBit.UI.File_Browser),
--  creation, and com.cubit-os.archives.progress outlet.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with CuBit.Archive;
with CuBit.Console_Route;
with CuBit.Control_Events;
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
with CuBit.UI.Busy_Bars;
with CuBit.UI.Controls;
with CuBit.UI.File_Browser;
with CuBit.UI.Input;
with CuBit.UI.State;
with Archives_CCL;
with Archives_Model;
with Archives_View;
with Startup;
with UI_Desktop_Service;

procedure Main is
   use ASCII;
   package AM   renames Archives_Model;
   package AV   renames Archives_View;
   package CA   renames CuBit.Archive;
   package FB   renames CuBit.UI.File_Browser;
   package H    renames CuBit.Handles;
   package MO   renames CuBit.Handles.Memory_Objects;
   package ABI  renames CuBit.Kernel_ABI;
   package RT   renames CuBit.Foundation.Runtime;
   use type CuBit.Streams.StreamId, AV.Host_Action, AM.Work_Kind,
            CuBit.UI.App.Open_Result, FB.Byte_Array_Ptr,
            CuBit.Control_Events.Event_Kind, CuBit.Control_Events.Control_Kind;

   OP_ARCHIVES_INSPECT : constant Unsigned_32 := 16#0251#;
   WORKER_LOAN_BYTES   : constant Unsigned_64 := 16_384;

   INITIAL_WIDTH  : constant Positive := 960;
   INITIAL_HEIGHT : constant Positive := 640;
   MIN_WIDTH      : constant Positive := 720;
   MIN_HEIGHT     : constant Positive := 480;

   Render_Series : constant CuBit.Metrics.Series :=
     CuBit.Metrics.Series_Named
       ("archives-app.render_us", CuBit.Metrics.Distribution, CuBit.Metrics.Microseconds);

   Win      : CuBit.UI.App.Window;
   UI_St    : CuBit.UI.State.UI_State;
   Controls : CuBit.UI.Controls.Control_Map;
   View     : aliased AV.View_State;

   Progress_Outlet : CuBit.Streams.StreamId := CuBit.Streams.NO_STREAM;
   Pending_Action  : AV.Host_Action := AV.Action_None;
   Last_Work_Ms    : Unsigned_64 := 0;

   function Unwrap_Endpoint (Opt : H.Startup.Optional_Endpoint) return H.Endpoint is
     (if Opt.Present then Opt.Value else H.No_Endpoint);

   procedure Publish_Progress is
      Payload : constant String := Archives_CCL.Progress_Payload (View.Model);
   begin
      if Progress_Outlet = CuBit.Streams.NO_STREAM then
         return;
      end if;
      CuBit.Streams.streamPrint (Progress_Outlet, Payload & LF);
   end Publish_Progress;

   procedure Execute_Action (Act : AV.Host_Action) is
      Ok : Boolean := False;
   begin
      case Act is
         when AV.Action_None | AV.Action_Close =>
            null;
         when AV.Action_Progress_Changed =>
            Publish_Progress;
         when AV.Action_Open_Cycle =>
            FB.Open
              (Title          => "Open Archive",
               Default_Folder => "@home/Downloads/",
               Kind_Label     => "Archive",
               Empty_Label    => "No archive files in this folder.");
         when AV.Action_New_Archive =>
            AM.Create_Sample_Archive (View.Model, "untitled-archive.zip", CA.Fmt_ZIP, Ok);
            if Ok then
               Publish_Progress;
            end if;
         when AV.Action_Add_File =>
            AM.Add_Text_File
              (View.Model, "cubit-release/docs/NOTES.txt",
               "Created in CuBit Archive Manager (APP-010.8)" & LF
               & "Verified with SPARK-proved Tar_Archives.Confined." & LF, Ok);
            if Ok then
               Publish_Progress;
            end if;
         when AV.Action_Extract_All =>
            AM.Start_Extract_Safe (View.Model, "@home/Downloads/extracted/");
            Publish_Progress;
         when AV.Action_Test_Integrity =>
            AM.Start_Verify (View.Model);
            Publish_Progress;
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
            Data_Copy : CA.Byte_Array (1 .. Loaded.Length);
            Ok        : Boolean := False;
            Name_S    : constant String := Loaded.Name (1 .. Loaded.Name_Len);
         begin
            for I in 1 .. Loaded.Length loop
               Data_Copy (I) := Loaded.Data.all (I);
            end loop;
            FB.Free_Bytes (Loaded.Data);
            AM.Load_Bytes (View.Model, Name_S, Data_Copy, Ok);
            if Ok then
               Publish_Progress;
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
      Act    : AV.Host_Action := AV.Action_None;
   begin
      View.Now_Ms := CuBit.Monotonic.Milliseconds;
      CuBit.UI.State.Begin_Frame (UI_St);
      AV.Render (View, C, UI_St, Controls, Bounds, Bounds, Colors, Act);
      if FB.Is_Open then
         CuBit.UI.Controls.Clear (Controls);
         FB.Draw (C, Colors);
      end if;
      CuBit.UI.State.Finish_Frame (UI_St);
      if Act /= AV.Action_None then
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
      Act     : AV.Host_Action := AV.Action_None;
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
            AV.Handle_Key (View, Ch.Pressed, Ch.Modifiers, Handled, Act);
            if Handled then
               Changed := True;
            end if;
         end;
      elsif Event.kind = CuBit.UI.App.INPUT_TEXT then
         if Event.payload0 in 32 .. 126 then
            AV.Handle_Text (View, [1 => Character'Val (Natural (Event.payload0))], Handled, Act);
            if Handled then
               Changed := True;
            end if;
         end if;
      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_WHEEL then
         declare
            X     : constant Natural := CuBit.UI.Input.Pointer_X (Event);
            Y     : constant Natural := CuBit.UI.Input.Pointer_Y (Event);
            Delta_Y : constant Integer := CuBit.UI.App.Pointer_Wheel_Delta (Event);
         begin
            AV.Handle_Wheel (View, X, Y, Delta_Y, Handled);
            if Handled then
               Changed := True;
            end if;
         end;
      elsif Event.kind in CuBit.UI.App.INPUT_POINTER_MOVE
                        | CuBit.UI.App.INPUT_POINTER_DOWN
                        | CuBit.UI.App.INPUT_POINTER_UP
      then
         declare
            X       : constant Natural := CuBit.UI.Input.Pointer_X (Event);
            Y       : constant Natural := CuBit.UI.Input.Pointer_Y (Event);
            Hit     : constant CuBit.UI.Controls.Control_ID :=
              CuBit.UI.Controls.Hit (Controls, X, Y);
            PA      : constant CuBit.UI.Controls.Pointer_Action :=
              (case Event.kind is
                  when CuBit.UI.App.INPUT_POINTER_DOWN => CuBit.UI.Controls.Pointer_Press,
                  when CuBit.UI.App.INPUT_POINTER_UP   => CuBit.UI.Controls.Pointer_Release,
                  when others                          => CuBit.UI.Controls.Pointer_Move);
            Tip_Dmg : CuBit.UI.Rect;
         begin
            if Event.kind = CuBit.UI.App.INPUT_POINTER_DOWN then
               View.Now_Ms := CuBit.Monotonic.Milliseconds;
            end if;
            if Event.kind = CuBit.UI.App.INPUT_POINTER_MOVE then
               AV.Pointer_Moved (View, Controls, X, Y, CuBit.Monotonic.Milliseconds, Tip_Dmg);
               if not CuBit.UI.Is_Empty (Tip_Dmg) then
                  Changed := True;
               end if;
            end if;
            AV.Handle_Pointer (View, Controls, Hit, PA, X, Y, Handled, Act);
            if Handled then
               Changed := True;
            end if;
         end;
      end if;

      if Act = AV.Action_Close then
         Running := False;
         return;
      elsif Act /= AV.Action_None then
         Execute_Action (Act);
         Changed := True;
      end if;
      if Pending_Action = AV.Action_Close then
         Pending_Action := AV.Action_None;
         Running := False;
         return;
      elsif Pending_Action /= AV.Action_None then
         declare
            P : constant AV.Host_Action := Pending_Action;
         begin
            Pending_Action := AV.Action_None;
            Execute_Action (P);
            Changed := True;
         end;
      end if;
      if Changed then
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      end if;
   end Handle_Event;

   function Next_Deadline return Unsigned_64 is
      Now   : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Frame : constant Unsigned_64 := Unsigned_64 (CuBit.UI.Busy_Bars.FRAME_MS);
      Tip_D : constant Unsigned_64 := AV.Next_Tooltip_Deadline (View);
      Work_D : Unsigned_64 := 0;
   begin
      if Pending_Action /= AV.Action_None then
         return 1;
      end if;
      if View.Model.Work /= AM.Work_Idle then
         Work_D := (if Last_Work_Ms = 0 then Now + Frame else Last_Work_Ms + Frame);
      end if;
      if Work_D = 0 then
         return Tip_D;
      elsif Tip_D = 0 then
         return Work_D;
      else
         return Unsigned_64'Min (Work_D, Tip_D);
      end if;
   end Next_Deadline;

   procedure On_Deadline
     (Win_Arg : in out CuBit.UI.App.Window;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
      Tip_Dmg : CuBit.UI.Rect;
   begin
      AV.Tick_Tooltip (View, CuBit.Monotonic.Milliseconds, Tip_Dmg);
      if not CuBit.UI.Is_Empty (Tip_Dmg) then
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      end if;
      if Pending_Action = AV.Action_Close then
         Pending_Action := AV.Action_None;
         Running := False;
         return;
      elsif Pending_Action /= AV.Action_None then
         declare
            P : constant AV.Host_Action := Pending_Action;
         begin
            Pending_Action := AV.Action_None;
            Execute_Action (P);
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         end;
      end if;
      if View.Model.Work /= AM.Work_Idle then
         Last_Work_Ms := CuBit.Monotonic.Milliseconds;
         declare
            More : constant Boolean := AM.Step_Work (View.Model, Chunk => 2);
         begin
            pragma Unreferenced (More);
            Publish_Progress;
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         end;
      else
         Last_Work_Ms := 0;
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
      Procmgr_EP : H.Endpoint := H.No_Endpoint;

      function Trim_Nat (N : Natural) return String is
         S : constant String := Natural'Image (N);
      begin
         return (if S'Length > 1 and then S (S'First) = ' ' then S (S'First + 1 .. S'Last) else S);
      end Trim_Nat;

      procedure Handle_Inspect_RPC (Sender : Process_ID; Req : Message) is
         Loan         : MO.Memory := MO.No_Memory;
         Mapped       : System.Address := System.Null_Address;
         Mapped_Bytes : Unsigned_64 := 0;
         Map_OK       : Boolean := False;
         Ans          : Message := NULL_MESSAGE;
      begin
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
            Policy  : constant CA.Safety_Policy := (others => <>);
            Parse_OK : Boolean := False;
         begin
            if In_Len > 0 then
               declare
                  In_Data : CA.Byte_Array (1 .. In_Len);
               begin
                  for I in 1 .. In_Len loop
                     In_Data (I) := Buf (I);
                  end loop;
                  CA.Inspect_Archive (In_Data, Policy, View.Model.Index, Parse_OK);
               end;
            end if;

            if Parse_OK then
               declare
                  First_Entry : constant String :=
                    (if View.Model.Index.Entry_Count >= 1
                     then CA.Entry_Path (View.Model.Index.Entries (1))
                     else "");
                  Summary : constant String :=
                    "FORMAT=" & CA.Format_Name (View.Model.Index.Format)
                    & " | ENTRIES=" & Trim_Nat (View.Model.Index.Entry_Count)
                    & " | BLOCKED=" & Trim_Nat (View.Model.Index.Blocked_Count)
                    & " | FIRST=" & First_Entry;
                  Out_Len : constant Natural :=
                    Natural'Min (Summary'Length, Natural (WORKER_LOAN_BYTES));
               begin
                  for I in 1 .. Out_Len loop
                     Buf (I) := Unsigned_8 (Character'Pos (Summary (Summary'First + I - 1)));
                  end loop;
                  CuBit.Memory_Loans.Close_Mapped (Loan);
                  Ans.tag := (label => ABI.Reply_OK, length => 3, protocol => 0, ipc => <>, reserved => 0);
                  Ans.words (0) := Unsigned_64 (Out_Len);
                  Ans.words (1) := Unsigned_64 (View.Model.Index.Entry_Count);
                  Ans.words (2) := Unsigned_64 (View.Model.Index.Blocked_Count);
                  RT.Send_Reply (Sender, Ans);
               end;
            else
               CuBit.Memory_Loans.Close_Mapped (Loan);
               Ans.tag := (label => ABI.Reply_Error, length => 0, protocol => 0, ipc => <>, reserved => 0);
               RT.Send_Reply (Sender, Ans);
            end if;
         end;
      end Handle_Inspect_RPC;

      procedure Worker_Init (OK : out Boolean) is
         Strip_Net : Boolean := False;
         Ready_OK  : Boolean := False;
      begin
         if Startup.Procmgr.Present then
            Procmgr_EP := CuBit.Handles.Services.Process_Manager.Handle (Startup.Procmgr.Value);
         end if;
         debugPrint ("archives-worker: starting zero-cap Per_Caller Pure_Worker (fs_present=" &
                     Boolean'Image (Startup.Filesystem.Present) &
                     ", desktop_present=" & Boolean'Image (H.Valid (UI_Desktop_Service.Endpoint)) &
                     ")" & LF);
         CuBit.Interface_Client.Notify_Ready
           (Procmgr_EP, As_GUI => False, Strip_Network => Strip_Net, OK => Ready_OK);
         debugPrint ("archives-worker: notified procmgr Ready_Headless (ok=" &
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
            if Req.tag.label = OP_ARCHIVES_INSPECT then
               Handle_Inspect_RPC (Sender, Req);
            else
               RT.Reply_Message (Sender, CuBit.Foundation.Operation_Label (ABI.Reply_Error));
            end if;
            RT.Drain_Carried_Handles (Sender, 2);
         end loop;
      end Worker_Step;

      procedure Worker_Quiesce is
      begin
         debugPrint ("archives-worker: exiting cleanly on Stop" & LF);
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
   debugPrint ("archives-app: starting Archive Manager" & LF);
   CuBit.Logging.Announce ("archives-app: started", Announced, Startup.Logstore);

   AV.Initialize (View, Seed_Demo => False);
   FB.Start (Unwrap_Endpoint (Startup.Filesystem));
   Progress_Outlet := CuBit.Streams.Open_Outlet ("com.cubit-os.archives.progress");
   Publish_Progress;

   CuBit.UI.App.Open
     (Win, INITIAL_WIDTH, INITIAL_HEIGHT, Flags, Open_Outcome,
      Title => "Archive Manager",
      protected_frames => True,
      minimum_width => MIN_WIDTH,
      minimum_height => MIN_HEIGHT);
   if Open_Outcome /= CuBit.UI.App.Opened then
      debugPrint ("archives-app: failed to open window" & LF);
      FB.Stop;
      CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Failure);
   end if;

   Run_UI (Win);
   FB.Stop;
   CuBit.UI.App.Close (Win);
   CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Success);
end Main;
