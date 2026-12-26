------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Native Notes application (notes.app, APP-010.2): calm direct-edit
--  Markdown notebook with live cross-note To-Do publishing on
--  com.cubit-os.notes.todos for Calendar and Alerts IPC.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with Civil_Time;
with CuBit.Clocks;
with CuBit.Console_Route;
with CuBit.Control_Events;
with CuBit.Foundation;
with CuBit.Foundation.App;
with CuBit.Foundation.Runtime;
with CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Handles.Services;
with CuBit.Interface_Activation;
with CuBit.Interface_Client;
with CuBit.Kernel_ABI;
with CuBit.Logging;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Metrics;
with CuBit.Models_IPC;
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
with CuBit.Zone_Storage;
with Notes_CCL;
with Notes_Model;
with Notes_View;
with Startup;
with Time_Zones;
with Time_Zone_Rules;
with UI_Desktop_Service;

procedure Main is
   use ASCII;
   package H    renames CuBit.Handles;
   package HIPC renames CuBit.Handles.IPC;
   package IA   renames CuBit.Interface_Activation;
   package ABI  renames CuBit.Kernel_ABI;
   package MO   renames CuBit.Handles.Memory_Objects;
   package RT   renames CuBit.Foundation.Runtime;
   package ZS   renames CuBit.Zone_Storage;
   package M    renames Notes_Model;
   package V    renames Notes_View;
   package TZ_Setting renames Startup.Settings.Clock_Time_Zone;
   use type CuBit.Streams.StreamId, V.Host_Action, CuBit.UI.Clipboard.Outcome,
            CuBit.Settings.Outcome, CuBit.UI.App.Open_Result,
            CuBit.UI.Input.Close_Reason, CuBit.Control_Events.Event_Kind,
            CuBit.Control_Events.Control_Kind;

   INITIAL_WIDTH  : constant Positive := 960;
   INITIAL_HEIGHT : constant Positive := 640;
   MIN_WIDTH      : constant Positive := 720;
   MIN_HEIGHT     : constant Positive := 480;

   Render_Series : constant CuBit.Metrics.Series :=
     CuBit.Metrics.Series_Named ("notes.render_us", CuBit.Metrics.Distribution, CuBit.Metrics.Microseconds);

   Win      : CuBit.UI.App.Window;
   UI_St    : CuBit.UI.State.UI_State;
   Controls : CuBit.UI.Controls.Control_Map;
   View     : aliased V.View_State;

   Todos_Outlet      : CuBit.Streams.StreamId := CuBit.Streams.NO_STREAM;
   Events_Outlet     : CuBit.Streams.StreamId := CuBit.Streams.NO_STREAM;
   Last_Todos_Rev    : Unsigned_64 := 0;
   Last_Publish_Ms   : Unsigned_64 := 0;
   Pending_Action    : V.Host_Action := V.Action_None;
   Procmgr_EP        : H.Endpoint := H.No_Endpoint;
   FS_EP             : H.Endpoint := H.No_Endpoint;
   Models_Ready      : Boolean := False;
   On_Demand_Mode    : Boolean := False;
   Promote_Pending   : Boolean := False;
   Stop_Requested    : Boolean := False;

   --  Reusable off-stack Markdown/CCL buffers (zero stack bloat).
   Outlet_Buf  : String (1 .. 4_096) := [others => ' '];
   Md_Buf      : String (1 .. 4_096) := [others => ' '];
   Storage_Buf : String (1 .. ZS.Max_File_Bytes) := [others => ' '];

   procedure Save_Notes_To_Zone is
      Pos : Natural := 0;
      OK  : Boolean := False;

      procedure Append (S : String) is
         N : constant Natural := Natural'Min (S'Length, Storage_Buf'Length - Pos);
      begin
         if N > 0 then
            Storage_Buf (Pos + 1 .. Pos + N) := S (S'First .. S'First + N - 1);
            Pos := Pos + N;
         end if;
      end Append;
   begin
      if not H.Valid (FS_EP) then
         return;
      end if;
      for I in 1 .. View.Model.Note_Total loop
         declare
            Note : M.Note_Record renames View.Model.Notes (I);
            Len  : Natural := 0;
         begin
            Append ("===NOTE|");
            Append (M.Notebook_Label (Note.Notebook));
            Append ("|");
            Append (M.Note_Title (Note));
            Append ("===" & LF);
            M.Serialize_Markdown (Note, Md_Buf, Len);
            if Len > 0 then
               Append (Md_Buf (1 .. Len));
               if Md_Buf (Len) /= LF then
                  Append ([1 => LF]);
               end if;
            end if;
         end;
      end loop;
      ZS.Ensure_Dir (FS_EP, "@home/Notes");
      ZS.Write_Text_File (FS_EP, "@home/Notes/notes.md", Storage_Buf (1 .. Pos), OK);
      if OK then
         debugPrint ("notes-app: saved" & Natural'Image (View.Model.Note_Total) &
                     " note(s) to @home/Notes/notes.md" & LF);
      end if;
   end Save_Notes_To_Zone;

   procedure Load_Notes_From_Zone (Loaded : out Boolean) is
      Len   : Natural := 0;
      OK    : Boolean := False;
      Pos   : Natural := 1;
      Count : Natural := 0;

      function Parse_NB (Label : String) return M.Notebook_Kind is
      begin
         if Label = "Work" then
            return M.NB_Work;
         elsif Label = "Ideas" then
            return M.NB_Ideas;
         elsif Label = "Vault" then
            return M.NB_Vault;
         end if;
         return M.NB_Personal;
      end Parse_NB;
   begin
      Loaded := False;
      if not H.Valid (FS_EP) then
         return;
      end if;
      ZS.Read_Text_File (FS_EP, "@home/Notes/notes.md", Storage_Buf, Len, OK);
      if not OK or else Len < 12 then
         return;
      end if;
      M.Initialize (View.Model, Seed_Examples => False);
      while Pos <= Len loop
         declare
            Line_End : Natural := Pos;
         begin
            while Line_End <= Len and then Storage_Buf (Line_End) /= LF loop
               Line_End := Line_End + 1;
            end loop;
            declare
               Hdr : constant String := Storage_Buf (Pos .. Line_End - 1);
            begin
               Pos := (if Line_End <= Len then Line_End + 1 else Len + 1);
               if Hdr'Length >= 12
                 and then Hdr (Hdr'First .. Hdr'First + 7) = "===NOTE|"
                 and then Hdr (Hdr'Last - 2 .. Hdr'Last) = "==="
               then
                  declare
                     Bar        : Natural := Hdr'First + 8;
                     NB_S       : M.Notebook_Kind := M.NB_Personal;
                     Body_Start : constant Natural := Pos;
                     Body_End   : Natural := Len;
                  begin
                     while Bar <= Hdr'Last - 3 and then Hdr (Bar) /= '|' loop
                        Bar := Bar + 1;
                     end loop;
                     if Bar <= Hdr'Last - 3 then
                        NB_S := Parse_NB (Hdr (Hdr'First + 8 .. Bar - 1));
                        declare
                           Scan : Natural := Pos;
                        begin
                           while Scan <= Len loop
                              if Scan + 7 <= Len
                                and then Storage_Buf (Scan .. Scan + 7) = "===NOTE|"
                              then
                                 Body_End := Scan - 1;
                                 exit;
                              end if;
                              while Scan <= Len and then Storage_Buf (Scan) /= LF loop
                                 Scan := Scan + 1;
                              end loop;
                              Scan := Scan + 1;
                           end loop;
                           Pos := (if Body_End < Len then Body_End + 1 else Len + 1);
                        end;
                        declare
                           Title_S : constant String := Hdr (Bar + 1 .. Hdr'Last - 3);
                           Body_S  : constant String :=
                             (if Body_End >= Body_Start then Storage_Buf (Body_Start .. Body_End)
                              else "");
                           Slot    : M.Note_Count := 0;
                        begin
                           M.Create_Note (View.Model, Title_S, NB_S, Created => Slot);
                           if Slot > 0 then
                              M.Parse_Markdown (View.Model.Notes (Slot), Body_S);
                              Count := Count + 1;
                           end if;
                        end;
                     end if;
                  end;
               end if;
            end;
         end;
      end loop;
      if Count > 0 then
         M.Mark_All_Saved (View.Model);
         M.Rebuild_Indices (View.Model);
         Loaded := True;
         debugPrint ("notes-app: loaded" & Natural'Image (Count) &
                     " note(s) from @home/Notes/notes.md" & LF);
      end if;
   end Load_Notes_From_Zone;

   procedure Publish_Todos_If_Changed (Force : Boolean := False) is
      Len    : Natural := 0;
      Now_Ms : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
   begin
      if not Force and then View.Model.Todos_Revision = Last_Todos_Rev then
         return;
      end if;
      if not Force and then Last_Publish_Ms /= 0 and then Now_Ms < Last_Publish_Ms + 400 then
         return;
      end if;
      Last_Todos_Rev := View.Model.Todos_Revision;
      Last_Publish_Ms := Now_Ms;
      Notes_CCL.Format_Todos_Outlet (View.Model, Outlet_Buf, Len);
      if Len > 0 and then Todos_Outlet /= CuBit.Streams.NO_STREAM then
         CuBit.Streams.streamPrint (Todos_Outlet, Outlet_Buf (1 .. Len) & LF);
      end if;
   end Publish_Todos_If_Changed;

   procedure Emit_Event (Kind, Detail : String) is
   begin
      if Events_Outlet = CuBit.Streams.NO_STREAM then
         return;
      end if;
      CuBit.Streams.streamPrint
        (Events_Outlet,
         "(Notes_Event kind => """ & Kind & """ detail => """ & Detail & """)" & LF);
   end Emit_Event;

   procedure Execute_Action (Act : V.Host_Action) is
   begin
      case Act is
         when V.Action_None =>
            null;
         when V.Action_Save_Notes =>
            Save_Notes_To_Zone;
            M.Mark_All_Saved (View.Model);
            Publish_Todos_If_Changed (Force => True);
            Emit_Event ("Saved", "All notes saved and To-Dos synced");
            V.Set_Notice (View, "Saved notes to @home/Notes/.");
         when V.Action_Publish_Todos =>
            Publish_Todos_If_Changed (Force => False);
         when V.Action_Copy_Note =>
            if M.Has_Selected_Note (View.Model) then
               declare
                  Len      : Natural := 0;
                  Clip_Res : CuBit.UI.Clipboard.Outcome := CuBit.UI.Clipboard.Unavailable;
               begin
                  M.Serialize_Markdown
                    (View.Model.Notes (M.Selected_Note_Slot (View.Model)), Md_Buf, Len);
                  if Len > 0 then
                     CuBit.UI.Clipboard.Copy_Text
                       (CuBit.UI.App.Surface_ID (Win), Md_Buf (1 .. Len),
                        CuBit.UI.Clipboard.Ordinary, Clip_Res);
                     V.Set_Notice
                       (View,
                        (if Clip_Res = CuBit.UI.Clipboard.Done
                         then "Copied Markdown note to clipboard."
                         else "Clipboard copy " & CuBit.UI.Clipboard.Image (Clip_Res) & "."));
                  end if;
               end;
            end if;
         when V.Action_Summarize_Note =>
            if M.Has_Selected_Note (View.Model) then
               if not Models_Ready then
                  V.Set_Notice (View, "models.svc not granted in this Trust Zone.");
               else
                  declare
                     Slot   : constant M.Note_Index := M.Selected_Note_Slot (View.Model);
                     Len    : Natural := 0;
                     Summ   : CuBit.Models_IPC.Summary_Outcome;
                     Added1 : Boolean := False;
                     Added2 : Boolean := False;
                     function Trim_N (Val : Natural) return String is
                        S : constant String := Natural'Image (Val);
                     begin
                        return (if S'Length > 0 and then S (S'First) = ' '
                                then S (S'First + 1 .. S'Last) else S);
                     end Trim_N;
                  begin
                     M.Serialize_Markdown (View.Model.Notes (Slot), Md_Buf, Len);
                     if Len = 0 then
                        V.Set_Notice (View, "Note is empty — nothing to summarize.");
                     else
                        CuBit.Models_IPC.Summarize_Text (Md_Buf (1 .. Len), Summ);
                        if Summ.Ok and then Summ.Succeeded and then Summ.Text.Len > 0 then
                           M.Append_Markdown_Line (View.Model, Slot, "## AI Summary", Added1);
                           M.Append_Markdown_Line
                             (View.Model, Slot, CuBit.Models_IPC.Img (Summ.Text), Added2);
                           pragma Unreferenced (Added1, Added2);
                           V.Sync_Block_Editor (View);
                           Save_Notes_To_Zone;
                           Emit_Event ("Summarized", "On-device note summary appended");
                           V.Set_Notice
                             (View,
                              "AI Summary added (" & Trim_N (Summ.Tokens) & " tok, "
                              & Trim_N (Summ.Elapsed_Ms) & " ms).");
                        else
                           V.Set_Notice
                             (View,
                              (if Summ.Detail.Len > 0
                               then CuBit.Models_IPC.Img (Summ.Detail)
                               else "Load a local language model in Models app to summarize."));
                        end if;
                     end if;
                  end;
               end if;
            end if;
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
      CuBit.UI.Controls.Clear (Controls);
      V.Render (View, Canvas, UI_St, Controls, Full, Full, Colors, Act);
      CuBit.UI.State.Finish_Frame (UI_St);
      if Act /= V.Action_None then
         Pending_Action := Act;
      end if;
      CuBit.Metrics.Observe (Render_Series, CuBit.Monotonic.Microseconds - Start_Us);
   end Render;

   procedure Sync_Today_From_Clock is
      Clock_EP : constant H.Endpoint :=
        (if Startup.Clock.Present then Startup.Clock.Value else H.No_Endpoint);
      Snap     : CuBit.Clocks.Snapshot;
      Ok       : Boolean := False;
      Zone     : Time_Zones.Time_Zone := Time_Zones.Zone_UTC;
      TZ_Read  : constant TZ_Setting.Reading := TZ_Setting.Read;
      Civil    : Civil_Time.Date_Time;
   begin
      if TZ_Read.Kind = CuBit.Settings.Present then
         declare
            Found : Boolean := False;
            Parsed : Time_Zones.Time_Zone := Time_Zones.Zone_UTC;
         begin
            Time_Zones.Find (CuBit.Settings.Image (TZ_Read.Item), Parsed, Found);
            if Found then
               Zone := Parsed;
            end if;
         end;
      end if;
      if H.Valid (Clock_EP) then
         CuBit.Clocks.Read (Clock_EP, Within_Ms => 150, Value => Snap, Success => Ok);
         if Ok and then Snap.UTC_Seconds > 0
           and then Integer_64 (Snap.UTC_Seconds) in Civil_Time.Timestamp
         then
            declare
               UTC     : constant Integer_64 := Integer_64 (Snap.UTC_Seconds);
               Off     : constant Integer_64 :=
                 (if Time_Zone_Rules.Supported (UTC)
                  then Integer_64 (Time_Zone_Rules.Offset (Zone, UTC))
                  else 0);
               Shifted : constant Integer_64 := UTC + Off;
               Clamped : constant Civil_Time.Timestamp :=
                 (if Shifted < Civil_Time.Timestamp'First then Civil_Time.Timestamp'First
                  elsif Shifted > Civil_Time.Timestamp'Last then Civil_Time.Timestamp'Last
                  else Shifted);
            begin
               Civil := Civil_Time.Split (Clamped);
               M.Set_Today (View.Model, Civil.Year, Civil.Month, Civil.Day);
            end;
         end if;
      end if;
   end Sync_Today_From_Clock;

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
         if CuBit.UI.Input.Close_Reason_Of (Event) = CuBit.UI.Input.System_Shutdown then
            Stop_Requested := True;
         end if;
         Running := False;
         return;
      elsif Event.kind = CuBit.UI.App.INPUT_KEY_DOWN then
         V.Handle_Key (View, CuBit.UI.Input.Chord_Of (Event), UI_St, Changed, Act);
      elsif Event.kind = CuBit.UI.App.INPUT_TEXT then
         if Event.payload0 in 32 .. 126 then
            V.Handle_Text (View, [1 => Character'Val (Natural (Event.payload0))], Changed, Act);
         end if;
      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_MOVE then
         X := CuBit.UI.Input.Pointer_X (Event);
         Y := CuBit.UI.Input.Pointer_Y (Event);
         declare
            Tip_Dmg : CuBit.UI.Rect;
         begin
            V.Handle_Pointer (View, Controls, UI_St, CuBit.UI.Controls.Pointer_Move, X, Y, Consumed, Changed, Act);
            V.Pointer_Moved (View, Controls, X, Y, CuBit.Monotonic.Milliseconds, Tip_Dmg);
            if not CuBit.UI.Is_Empty (Tip_Dmg) then
               Changed := True;
            end if;
         end;
      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_DOWN then
         X := CuBit.UI.Input.Pointer_X (Event);
         Y := CuBit.UI.Input.Pointer_Y (Event);
         V.Handle_Pointer (View, Controls, UI_St, CuBit.UI.Controls.Pointer_Press, X, Y, Consumed, Changed, Act);
      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_UP then
         X := CuBit.UI.Input.Pointer_X (Event);
         Y := CuBit.UI.Input.Pointer_Y (Event);
         V.Handle_Pointer (View, Controls, UI_St, CuBit.UI.Controls.Pointer_Release, X, Y, Consumed, Changed, Act);
      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_WHEEL then
         X := CuBit.UI.Input.Pointer_X (Event);
         Y := CuBit.UI.Input.Pointer_Y (Event);
         V.Handle_Wheel (View, X, Y, CuBit.UI.Input.Pointer_Wheel_Delta (Event), Changed);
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
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      end if;
   end Handle_Event;

   function Next_Deadline return Unsigned_64 is
      Tip_Dl : constant Unsigned_64 := V.Next_Tooltip_Deadline (View);
      Pub_Dl : constant Unsigned_64 :=
        (if Pending_Action /= V.Action_None then 1
         elsif View.Model.Todos_Revision /= Last_Todos_Rev then Last_Publish_Ms + 400
         else 0);
   begin
      if Tip_Dl = 0 then
         return Pub_Dl;
      elsif Pub_Dl = 0 then
         return Tip_Dl;
      else
         return Unsigned_64'Min (Tip_Dl, Pub_Dl);
      end if;
   end Next_Deadline;

   procedure Pump_Mailbox_RPC (In_GUI : Boolean) is
      Sender   : Process_ID := No_Process;
      Req      : Message := NULL_MESSAGE;
      Received : Boolean := False;
   begin
      for I in 1 .. 8 loop
         exit when Stop_Requested or else RT.Stop_Requested;
         RT.Poll_Request (Sender, Req, Received);
         exit when not Received;

         if Req.tag.label = ZS.OP_NOTES_GET_TODOS then
            declare
               Loan         : MO.Memory := MO.No_Memory;
               Mapped       : System.Address := System.Null_Address;
               Mapped_Bytes : Unsigned_64 := 0;
               Map_OK       : Boolean := False;
               Len          : Natural := 0;
               Ans          : Message := NULL_MESSAGE;
            begin
               CuBit.Memory_Loans.Map_Offered
                 (Sender, 4096, True, Loan, Mapped, Mapped_Bytes, Map_OK);
               if Map_OK then
                  Notes_CCL.Format_Todos_Outlet (View.Model, Outlet_Buf, Len);
                  declare
                     N   : constant Natural := Natural'Min (Len, 4096);
                     Dst : array (1 .. 4096) of Unsigned_8 with Import, Address => Mapped;
                  begin
                     for K in 1 .. N loop
                        Dst (K) := Unsigned_8 (Character'Pos (Outlet_Buf (K)));
                     end loop;
                     Ans.tag := (label => ABI.Reply_OK, length => 1,
                                 protocol => 0, ipc => <>, reserved => 0);
                     Ans.words (0) := Unsigned_64 (N);
                  end;
                  CuBit.Memory_Loans.Close_Mapped (Loan);
                  RT.Send_Reply (Sender, Ans);
               else
                  Ans.tag := (label => ABI.Reply_Error, length => 0,
                              protocol => 0, ipc => <>, reserved => 0);
                  RT.Send_Reply (Sender, Ans);
               end if;
            end;

         elsif Req.tag.label = IA.OP_ATTACH_UI then
            declare
               Offered : constant HIPC.Received_Handles := HIPC.Take_Offered (Sender, 2);
               Ans     : Message := NULL_MESSAGE;
               Ign_C   : HIPC.Close_Result;
               pragma Unreferenced (Ign_C);
            begin
               if In_GUI then
                  for K in 1 .. Offered.Count loop
                     Ign_C := HIPC.Close (HIPC.Carried_At (Offered, K));
                  end loop;
                  Ans.tag := (label => ABI.Reply_OK, length => 0,
                              protocol => 0, ipc => <>, reserved => 0);
                  RT.Send_Reply (Sender, Ans);
               elsif Offered.Count >= 1 then
                  declare
                     Acc : constant HIPC.Accepted_Endpoint :=
                       HIPC.Accept_Endpoint (HIPC.Carried_At (Offered, 1));
                  begin
                     for K in 2 .. Offered.Count loop
                        Ign_C := HIPC.Close (HIPC.Carried_At (Offered, K));
                     end loop;
                     if Acc.OK then
                        UI_Desktop_Service.Attach (Acc.Value);
                        Promote_Pending := True;
                        Ans.tag := (label => ABI.Reply_OK, length => 0,
                                    protocol => 0, ipc => <>, reserved => 0);
                        debugPrint ("notes-app: received OP_ATTACH_UI; promoting to GUI" & LF);
                     else
                        Ign_C := HIPC.Close (HIPC.Carried_At (Offered, 1));
                        Ans.tag := (label => ABI.Reply_Error, length => 0,
                                    protocol => 0, ipc => <>, reserved => 0);
                     end if;
                     RT.Send_Reply (Sender, Ans);
                  end;
               else
                  Ans.tag := (label => ABI.Reply_Error, length => 0,
                              protocol => 0, ipc => <>, reserved => 0);
                  RT.Send_Reply (Sender, Ans);
               end if;
            end;

         else
            RT.Reply_Message (Sender, CuBit.Foundation.Operation_Label (ABI.Reply_Error));
         end if;
         RT.Drain_Carried_Handles (Sender, 2);
      end loop;
   end Pump_Mailbox_RPC;

   procedure On_Deadline
     (Win_Arg : in out CuBit.UI.App.Window;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
      Tip_Dmg : CuBit.UI.Rect;
   begin
      Pump_Mailbox_RPC (In_GUI => True);
      if Stop_Requested then
         Running := False;
         return;
      end if;
      V.Tick_Tooltip (View, CuBit.Monotonic.Milliseconds, Tip_Dmg);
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
      elsif View.Model.Todos_Revision /= Last_Todos_Rev then
         Publish_Todos_If_Changed (Force => False);
      end if;
   end On_Deadline;

   procedure On_Activity_RPC
     (Win_Arg : in out CuBit.UI.App.Window;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
      pragma Unreferenced (Win_Arg, Dirty);
   begin
      Pump_Mailbox_RPC (In_GUI => True);
      if Stop_Requested then
         Running := False;
      end if;
   end On_Activity_RPC;

   procedure Run_UI is new CuBit.UI.App.Run
     (ui            => UI_St,
      controls      => Controls,
      Render        => Render,
      Handle_Event  => Handle_Event,
      Next_Deadline => Next_Deadline,
      On_Deadline   => On_Deadline,
      Activity_Wait => True,
      On_Activity   => On_Activity_RPC);

   Announced    : Boolean;
   Open_Outcome : CuBit.UI.App.Open_Result;
   Strip_Net    : Boolean := False;
   Ready_OK     : Boolean := False;
   Loaded_Disk  : Boolean := False;
   Flags        : constant Unsigned_64 :=
     CuBit.UI.App.WINDOW_FLAG_DECORATED or
     CuBit.UI.App.WINDOW_FLAG_RESIZABLE or
     CuBit.UI.App.WINDOW_FLAG_MINIMIZABLE or
     CuBit.UI.App.WINDOW_FLAG_MAXIMIZABLE or
     CuBit.UI.App.WINDOW_FLAG_CLOSEABLE;

   procedure Run_GUI_Session is
   begin
      CuBit.UI.App.Open
        (Win, INITIAL_WIDTH, INITIAL_HEIGHT, Flags, Open_Outcome,
         title            => "Notes",
         protected_frames => True,
         minimum_width    => MIN_WIDTH,
         minimum_height   => MIN_HEIGHT);
      if Open_Outcome /= CuBit.UI.App.Opened then
         debugPrint ("notes-app: failed to open window" & LF);
         return;
      end if;
      debugPrint ("notes-app: window ready" & LF);
      Run_UI (Win);
      Save_Notes_To_Zone;
      CuBit.UI.App.Close (Win);
   end Run_GUI_Session;

   procedure Headless_On_Event
     (Item : CuBit.Control_Events.Event;
      Done : in out Boolean)
   is
   begin
      if Item.Kind = CuBit.Control_Events.Control
        and then Item.Control in CuBit.Control_Events.Stop | CuBit.Control_Events.Interrupt
      then
         Stop_Requested := True;
         Done := True;
      end if;
   end Headless_On_Event;

   procedure Headless_Step
     (Now  : CuBit.Foundation.Milliseconds;
      Done : in out Boolean)
   is
      pragma Unreferenced (Now);
   begin
      Pump_Mailbox_RPC (In_GUI => False);
      if Stop_Requested or else RT.Stop_Requested or else Promote_Pending then
         Done := True;
      end if;
   end Headless_Step;

   procedure Headless_Quiesce is
   begin
      if not Promote_Pending then
         Save_Notes_To_Zone;
         debugPrint ("notes-app: exiting cleanly on Stop" & LF);
      end if;
   end Headless_Quiesce;

   package Headless_App is new CuBit.Foundation.App
     (Route_Console_To_Logstore => False,
      Max_Carried_Handles       => 2,
      Deliver_Control_Events    => True,
      Step                      => Headless_Step,
      On_Event                  => Headless_On_Event,
      Quiesce                   => Headless_Quiesce);

begin
   CuBit.Console_Route.Route_Named ("logstore");
   HIPC.Accept_Handles (2);
   if Startup.Procmgr.Present then
      Procmgr_EP := CuBit.Handles.Services.Process_Manager.Handle (Startup.Procmgr.Value);
   end if;
   if Startup.Filesystem.Present then
      FS_EP := Startup.Filesystem.Value;
   end if;
   if Startup.Models.Present then
      CuBit.Models_IPC.Initialize (Startup.Models.Value, Models_Ready);
   end if;
   On_Demand_Mode := not H.Valid (UI_Desktop_Service.Endpoint);
   debugPrint ("notes-app: starting Notes (" &
               (if On_Demand_Mode then "headless on-demand" else "GUI") & ")" & LF);
   CuBit.Logging.Announce ("notes-app: started", Announced, Startup.Logstore);

   Todos_Outlet := CuBit.Streams.Open_Outlet ("com.cubit-os.notes.todos");
   Events_Outlet := CuBit.Streams.Open_Outlet ("com.cubit-os.notes.events");

   V.Initialize (View, Seed_Examples => True);
   Sync_Today_From_Clock;
   Load_Notes_From_Zone (Loaded_Disk);
   Publish_Todos_If_Changed (Force => True);

   if On_Demand_Mode then
      CuBit.Interface_Client.Notify_Ready
        (Procmgr_EP, As_GUI => False, Strip_Network => Strip_Net, OK => Ready_OK);
      debugPrint ("notes-app: notified procmgr Ready_Headless (ok=" &
                  Boolean'Image (Ready_OK) & ")" & LF);
   else
      CuBit.Interface_Client.Notify_Ready
        (Procmgr_EP, As_GUI => True, Strip_Network => Strip_Net, OK => Ready_OK);
      Promote_Pending := True;
   end if;

   loop
      if Promote_Pending then
         Promote_Pending := False;
         Run_GUI_Session;
         UI_Desktop_Service.Detach;
         declare
            Should_Drain : Boolean := True;
            Idle_S       : Unsigned_64 := 0;
            Dem_OK       : Boolean := False;
         begin
            CuBit.Interface_Client.Notify_Demote_GUI
              (Procmgr_EP, Should_Drain, Idle_S, Dem_OK);
            debugPrint ("notes-app: demoted from GUI (drain=" &
                        Boolean'Image (Should_Drain) & ")" & LF);
            exit when not Dem_OK or else Should_Drain or else Stop_Requested or else RT.Stop_Requested;
         end;
      end if;
      Headless_App.Run;
      exit when Stop_Requested or else RT.Stop_Requested or else not Promote_Pending;
   end loop;

   CuBit.Models_IPC.Close;
   CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Success);
end Main;
