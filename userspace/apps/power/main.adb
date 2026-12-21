------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Power Manager app (power.app): interactive power topology, live CPU HWP
--  performance profile control, and instant-apply protection policies.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Clipboard_Chords;
with CuBit.Console_Route;
with CuBit.CPU_Power;
with CuBit.Handles;
with CuBit.Logging;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Monotonic;
with CuBit.Power_Sources;
with CuBit.Process_Calls;
with CuBit.Settings;
with CuBit.UI;
with CuBit.UI.App;
with CuBit.UI.Clipboard;
with CuBit.UI.Controls;
with CuBit.UI.Input;
with CuBit.UI.State;
with Power_App_Model;
with Power_App_View;
with Startup;

procedure Main is
   use ASCII;
   package PS    renames CuBit.Power_Sources;
   package CP    renames CuBit.CPU_Power;
   package Model renames Power_App_Model;
   package PV    renames Power_App_View;
   use type CP.Reply_Status, CuBit.Settings.Outcome, CuBit.Settings.Change_Outcome,
            Clipboard_Chords.Command, PV.Host_Action;

   INITIAL_WIDTH    : constant Positive := 920;
   INITIAL_HEIGHT   : constant Positive := 660;
   MIN_WIDTH        : constant Positive := 680;
   MIN_HEIGHT       : constant Positive := 540;
   POLL_INTERVAL_MS : constant Unsigned_64 := 1_000;

   Win      : CuBit.UI.App.Window;
   UI       : CuBit.UI.State.UI_State;
   Controls : CuBit.UI.Controls.Control_Map;
   View     : aliased PV.View_State;

   Next_IPC_Id           : Unsigned_64 := 1;
   Next_Poll_Ms          : Unsigned_64 := 0;
   Pending_Profile_Apply : Boolean := False;

   function Next_Request_Id return Unsigned_64 is
      Id : constant Unsigned_64 := Next_IPC_Id;
   begin
      Next_IPC_Id := (if Next_IPC_Id = Unsigned_64'Last then 1 else Next_IPC_Id + 1);
      return Id;
   end Next_Request_Id;

   function Choice_To_Profile (Choice : Natural) return CP.CPU_Profile is
     (case Choice is
        when 0      => CP.ABI.Efficiency,
        when 2      => CP.ABI.Performance,
        when others => CP.ABI.Balanced);

   function Profile_To_Choice (P : CP.CPU_Profile) return Natural is
     (case P is
        when CP.ABI.Efficiency  => 0,
        when CP.ABI.Balanced    => 1,
        when CP.ABI.Performance => 2);

   function Profile_Config_Text (P : CP.CPU_Profile) return String is
     (case P is
        when CP.ABI.Efficiency  => "efficiency",
        when CP.ABI.Balanced    => "balanced",
        when CP.ABI.Performance => "performance");

   function Parse_Profile_Choice (Text : String; Default : Natural) return Natural is
   begin
      if Text = "efficiency" or else Text = "Efficiency" or else Text = "EFFICIENCY" then
         return 0;
      elsif Text = "balanced" or else Text = "Balanced" or else Text = "BALANCED" then
         return 1;
      elsif Text = "performance" or else Text = "Performance" or else Text = "PERFORMANCE" then
         return 2;
      end if;
      return Default;
   end Parse_Profile_Choice;

   function Parse_Bool (Text : String; Default : Boolean) return Boolean is
   begin
      if Text = "true" or else Text = "True" or else Text = "1" or else Text = "yes" then
         return True;
      elsif Text = "false" or else Text = "False" or else Text = "0" or else Text = "no" then
         return False;
      end if;
      return Default;
   end Parse_Bool;

   procedure Query_Sources is
      Attempts : constant := 3;
   begin
      if not Startup.Power_Sources.Present
        or else not CuBit.Handles.Valid (Startup.Power_Sources.Value)
      then
         View.Sources_Available := False;
         View.Summary := (others => <>);
         View.Source_Count := 0;
         return;
      end if;

      for Attempt in 1 .. Attempts loop
         declare
            Msg        : Message := NULL_MESSAGE;
            Tag        : MessageTag;
            Req_Id     : constant Unsigned_64 := Next_Request_Id;
            Gen        : Unsigned_64 := 0;
            Next_Sum   : PS.Summary := (others => <>);
            Next_Srcs  : PS.Source_Array := [others => (others => <>)];
            Stale      : Boolean := False;
            Failed     : Boolean := False;
            Page_Valid : Boolean := False;
         begin
            Msg.tag := (label => PS.Summary_Label, length => PS.Summary_Request_Words,
                        protocol => 0, ipc => <>, reserved => 0);
            Msg.words (PS.Request_Word) := Req_Id;
            Msg.words (PS.Seen_Word) := 0;
            Msg.words (PS.Mode_Word) := PS.Summary_Mode'Enum_Rep (PS.Read_Now);
            Tag := capCall (Startup.Power_Sources.Value, Msg,
                            Deadline_After (PS.Answer_Budget_Milliseconds));
            if Ending_Of (Tag) /= Call_Answered
              or else Tag.label /= PS.Summary_Label
              or else Msg.words (PS.Reply_Request_Word) /= Req_Id
              or else Msg.words (PS.Generation_Word) = 0
              or else not PS.Valid_Summary (Msg.words (PS.Payload_Word), Msg.words (PS.Payload_Word + 1))
            then
               View.Sources_Available := False;
               return;
            end if;

            Gen := Msg.words (PS.Generation_Word);
            Next_Sum := PS.To_Summary (Msg.words (PS.Payload_Word), Msg.words (PS.Payload_Word + 1));

            for I in 1 .. Next_Sum.Sources loop
               for P in PS.Page loop
                  declare
                     Page_Id : constant Unsigned_64 := Next_Request_Id;
                  begin
                     Msg := NULL_MESSAGE;
                     Msg.tag := (label => PS.Source_Label, length => PS.Source_Request_Words,
                                 protocol => 0, ipc => <>, reserved => 0);
                     Msg.words (PS.Request_Word) := Page_Id;
                     Msg.words (PS.Expected_Word) := Gen;
                     Msg.words (PS.Index_Word) := Unsigned_64 (I);
                     Msg.words (PS.Page_Word) := PS.Page'Enum_Rep (P);
                     Tag := capCall (Startup.Power_Sources.Value, Msg,
                                     Deadline_After (PS.Answer_Budget_Milliseconds));
                     if Ending_Of (Tag) = Call_Answered
                       and then Msg.words (PS.Reply_Request_Word) = Page_Id
                       and then Tag.label = PS.Source_Label
                     then
                        PS.Read_Page (P, [Msg.words (PS.Payload_Word), Msg.words (PS.Payload_Word + 1)],
                                      Next_Srcs (I), Page_Valid);
                        if not Page_Valid then
                           Failed := True;
                           exit;
                        end if;
                     elsif Ending_Of (Tag) = Call_Answered
                       and then Msg.words (PS.Reply_Request_Word) = Page_Id
                       and then Tag.label = PS.Refused_Label
                       and then Msg.words (PS.Refusal_Word) = PS.Refusal'Enum_Rep (PS.Stale_Generation)
                     then
                        Stale := True;
                        exit;
                     else
                        Failed := True;
                        exit;
                     end if;
                  end;
               end loop;
               exit when Stale or else Failed;
            end loop;

            if not Stale and then not Failed then
               View.Sources_Available := True;
               View.Summary := Next_Sum;
               View.Sources := Next_Srcs;
               View.Source_Count := Next_Sum.Sources;
               return;
            end if;
            exit when Failed;
         end;
      end loop;
   end Query_Sources;

   procedure Query_CPU_Perf is
      Msg : Message := NULL_MESSAGE;
      Tag : MessageTag;
   begin
      if not Startup.Power_Profile.Present
        or else not CuBit.Handles.Valid (Startup.Power_Profile.Value)
      then
         View.Perf_Available := False;
         return;
      end if;
      Msg.tag := (label => CP.Get_Performance_Label, length => CP.Get_Request_Words,
                  protocol => 0, ipc => <>, reserved => 0);
      Tag := capCall (Startup.Power_Profile.Value, Msg,
                      Deadline_After (CP.Call_Budget_Milliseconds));
      if Ending_Of (Tag) = Call_Answered
        and then Tag.label = CP.Get_Performance_Label
        and then Tag.length = CP.Get_Reply_Words
        and then CP.ABI.Valid_Flags_Word (Msg.words (CP.ABI.Perf_Flags_Word))
      then
         View.Perf_Info := CP.ABI.Unpack_Performance
           (Msg.words (CP.ABI.Perf_Flags_Word),
            Msg.words (CP.ABI.Perf_Frequencies_Word),
            Msg.words (CP.ABI.Perf_Caps_Word),
            Msg.words (CP.ABI.Perf_Request_Word));
         View.Perf_Available := True;
      else
         View.Perf_Available := False;
      end if;
   end Query_CPU_Perf;

   procedure Notify_Power_Reload (Reloaded : out Boolean) is
      Msg : Message := NULL_MESSAGE;
      Tag : MessageTag;
      Id  : constant Unsigned_64 := Next_Request_Id;
   begin
      Reloaded := False;
      if not Startup.Power_Profile.Present
        or else not CuBit.Handles.Valid (Startup.Power_Profile.Value)
      then
         return;
      end if;
      Msg.tag := (label => CP.Reload_Policy_Label, length => CP.Reload_Request_Words,
                  protocol => 0, ipc => <>, reserved => 0);
      Msg.words (CP.Request_Word) := Id;
      Tag := capCall (Startup.Power_Profile.Value, Msg,
                      Deadline_After (CP.Call_Budget_Milliseconds));
      if Ending_Of (Tag) = Call_Answered
        and then Tag.label = CP.Reload_Policy_Label
        and then Tag.length = CP.Reload_Reply_Words
        and then Msg.words (CP.Reply_Request_Word) = Id
        and then CP.Valid_Reply_Status (Msg.words (CP.Reply_Status_Word))
        and then CP.To_Reply_Status (Msg.words (CP.Reply_Status_Word)) = CP.Applied
      then
         Reloaded := True;
      end if;
   end Notify_Power_Reload;

   procedure Apply_CPU_Profile_Now (Profile : CP.CPU_Profile) is
      Msg    : Message := NULL_MESSAGE;
      Tag    : MessageTag;
      Id     : constant Unsigned_64 := Next_Request_Id;
      W_Res  : CuBit.Settings.Change_Outcome;
      Status : CP.Reply_Status := CP.Unavailable;
      Done   : Boolean := False;
   begin
      Startup.Settings.Power_Profile.Write
        (CuBit.Settings.To_Text (Profile_Config_Text (Profile)), W_Res);

      if Startup.Power_Profile.Present
        and then CuBit.Handles.Valid (Startup.Power_Profile.Value)
      then
         Msg.tag := (label => CP.Set_Profile_Label, length => CP.Set_Request_Words,
                     protocol => 0, ipc => <>, reserved => 0);
         Msg.words (CP.Request_Word) := Id;
         Msg.words (CP.Profile_Word) := CP.ABI.Profile_Word (Profile);
         Tag := capCall (Startup.Power_Profile.Value, Msg,
                         Deadline_After (CP.Call_Budget_Milliseconds));
         if Ending_Of (Tag) = Call_Answered
           and then Tag.label = CP.Set_Profile_Label
           and then Tag.length = CP.Set_Reply_Words
           and then Msg.words (CP.Reply_Request_Word) = Id
           and then CP.Valid_Reply_Status (Msg.words (CP.Reply_Status_Word))
         then
            Status := CP.To_Reply_Status (Msg.words (CP.Reply_Status_Word));
            Done := (Status = CP.Applied);
         end if;
      end if;

      if Done and then W_Res = CuBit.Settings.Done then
         PV.Clear_Notice (View);
      elsif Done then
         PV.Set_Notice (View, "CPU profile set (config not saved)");
      elsif Status = CP.Unavailable then
         PV.Set_Notice (View, "Saved " & Model.Profile_Label (Profile) & " preference (HWP unavailable)");
      else
         PV.Set_Notice (View, "Profile update refused (" & CP.Status_Name (Status) & ")");
      end if;
   end Apply_CPU_Profile_Now;

   procedure Load_Config is
      Prof_R : constant Startup.Settings.Power_Profile.Reading :=
        Startup.Settings.Power_Profile.Read;
      En_R   : constant Startup.Settings.Power_Protection_Enabled.Reading :=
        Startup.Settings.Power_Protection_Enabled.Read;
      Low_R  : constant Startup.Settings.Power_Protection_Low_Percent.Reading :=
        Startup.Settings.Power_Protection_Low_Percent.Read;
      Auto_R : constant Startup.Settings.Power_Protection_Auto_Efficiency.Reading :=
        Startup.Settings.Power_Protection_Auto_Efficiency.Read;
      Eff_R  : constant Startup.Settings.Power_Protection_Efficiency_Percent.Reading :=
        Startup.Settings.Power_Protection_Efficiency_Percent.Read;
      Rest_R : constant Startup.Settings.Power_Protection_Restore_Percent.Reading :=
        Startup.Settings.Power_Protection_Restore_Percent.Read;
   begin
      if Prof_R.Kind = CuBit.Settings.Present then
         View.Profile_Choice := Parse_Profile_Choice (CuBit.Settings.Image (Prof_R.Item), 1);
      elsif View.Perf_Available then
         View.Profile_Choice := Profile_To_Choice (View.Perf_Info.Profile);
      else
         View.Profile_Choice := 1;
      end if;

      View.Protection_Enabled :=
        (if En_R.Kind = CuBit.Settings.Present
         then Parse_Bool (CuBit.Settings.Image (En_R.Item), False)
         else False);
      View.Low_Threshold_Choice :=
        (if Low_R.Kind = CuBit.Settings.Present
         then PV.Parse_Charge_Step (CuBit.Settings.Image (Low_R.Item), 10, PV.LOW_THRESHOLDS)
         else 10);
      View.Auto_Eff_On_Battery :=
        (if Auto_R.Kind = CuBit.Settings.Present
         then Parse_Bool (CuBit.Settings.Image (Auto_R.Item), True)
         else True);
      View.Eff_Threshold_Choice :=
        (if Eff_R.Kind = CuBit.Settings.Present
         then PV.Parse_Charge_Step (CuBit.Settings.Image (Eff_R.Item), 30, PV.EFF_THRESHOLDS)
         else 30);
      View.Restore_Threshold_Choice :=
        (if Rest_R.Kind = CuBit.Settings.Present
         then PV.Parse_Charge_Step (CuBit.Settings.Image (Rest_R.Item), 50, PV.REST_THRESHOLDS)
         else 50);
   end Load_Config;

   procedure Save_Policy_Now is
      R1, R2, R3, R4, R5, R6 : CuBit.Settings.Change_Outcome;
      Reloaded               : Boolean := False;
      Profile                : constant CP.CPU_Profile := Choice_To_Profile (View.Profile_Choice);
   begin
      Startup.Settings.Power_Profile.Write
        (CuBit.Settings.To_Text (Profile_Config_Text (Profile)), R1);
      Startup.Settings.Power_Protection_Enabled.Write
        (CuBit.Settings.To_Text (if View.Protection_Enabled then "true" else "false"), R2);
      Startup.Settings.Power_Protection_Low_Percent.Write
        (CuBit.Settings.To_Text (Model.Format_Natural (View.Low_Threshold_Choice)), R3);
      Startup.Settings.Power_Protection_Auto_Efficiency.Write
        (CuBit.Settings.To_Text (if View.Auto_Eff_On_Battery then "true" else "false"), R4);
      Startup.Settings.Power_Protection_Efficiency_Percent.Write
        (CuBit.Settings.To_Text (Model.Format_Natural (View.Eff_Threshold_Choice)), R5);
      Startup.Settings.Power_Protection_Restore_Percent.Write
        (CuBit.Settings.To_Text (Model.Format_Natural (View.Restore_Threshold_Choice)), R6);

      if R1 = CuBit.Settings.Done and then R2 = CuBit.Settings.Done
        and then R3 = CuBit.Settings.Done and then R4 = CuBit.Settings.Done
        and then R5 = CuBit.Settings.Done and then R6 = CuBit.Settings.Done
      then
         Notify_Power_Reload (Reloaded);
         if Reloaded then
            PV.Clear_Notice (View);
         else
            PV.Set_Notice (View, "Saved policy (power.svc reload unavailable)");
         end if;
      else
         PV.Set_Notice (View, "Could not save all power settings");
      end if;
   end Save_Policy_Now;

   procedure Refresh_Telemetry is
   begin
      Query_Sources;
      Query_CPU_Perf;
      PV.Rebuild_Graph (View);
   end Refresh_Telemetry;

   procedure Copy_Current_Details (Win_Arg : in out CuBit.UI.App.Window; Dirty : in out CuBit.UI.Rect) is
      Text   : constant String := PV.Details_Clipboard_Text (View);
      Result : CuBit.UI.Clipboard.Outcome;
   begin
      if Text'Length > 0 then
         CuBit.UI.Clipboard.Copy_Text
           (CuBit.UI.App.Surface_ID (Win_Arg), Text, CuBit.UI.Clipboard.Ordinary, Result);
         pragma Unreferenced (Result);
         PV.Set_Notice (View, "Copied details to clipboard");
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      end if;
   end Copy_Current_Details;

   procedure Render (Win_Arg : in out CuBit.UI.App.Window; Damage : CuBit.UI.Rect) is
      Colors : constant CuBit.UI.Theme := CuBit.UI.Current_Theme;
      Full   : constant CuBit.UI.Rect := CuBit.UI.App.Full_Rect (Win_Arg);
      C      : constant CuBit.UI.Canvas :=
        CuBit.UI.With_Repair_Clip (CuBit.UI.App.Canvas (Win_Arg), Damage);
   begin
      CuBit.UI.State.Begin_Frame (UI);
      PV.Render (View, C, UI, Controls, Full, Damage, Colors);
      CuBit.UI.State.Finish_Frame (UI);
   end Render;

   procedure Handle_Event
     (Win_Arg : in out CuBit.UI.App.Window;
      Event   : CuBit.UI.App.Input_Event;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
      X, Y       : Natural;
      Tip_Damage : CuBit.UI.Rect := (others => 0);
      Handled    : Boolean := False;
      Changed    : Boolean := False;
      Hover_Ch   : Boolean := False;
      Act        : PV.Host_Action := PV.Action_None;
   begin
      if Event.kind = CuBit.UI.Input.INPUT_CLOSE_REQUEST then
         Running := False;
         return;
      elsif Event.kind = CuBit.UI.App.INPUT_KEY_DOWN
        and then CuBit.UI.Clipboard.Command_Of (Event.payload0, Event.payload1) = Clipboard_Chords.Copy_Command
      then
         PV.Dismiss_Tooltip (View, Tip_Damage);
         Copy_Current_Details (Win_Arg, Dirty);
      elsif Event.kind = CuBit.UI.App.INPUT_KEY_DOWN then
         PV.Dismiss_Tooltip (View, Tip_Damage);
         PV.Handle_Key
           (View,
            CuBit.UI.Input.Key_Of (Event),
            CuBit.UI.Input.Modifiers_Of (Event),
            Handled, Act);
         if Act = PV.Action_Close then
            Running := False;
            return;
         elsif Act = PV.Action_Refresh then
            Refresh_Telemetry;
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         elsif Act = PV.Action_Apply_Profile then
            Apply_CPU_Profile_Now (Choice_To_Profile (View.Profile_Choice));
            Refresh_Telemetry;
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         elsif Handled then
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         end if;
      elsif Event.kind = CuBit.UI.App.INPUT_CONFIGURE then
         PV.Dismiss_Tooltip (View, Tip_Damage);
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_MOVE then
         X := Natural (Event.payload0 and 16#FFFF_FFFF#);
         Y := Natural (Shift_Right (Event.payload0, 32));
         PV.Handle_Pointer_Move
           (View, Controls, X, Y, CuBit.Monotonic.Milliseconds, Hover_Ch, Tip_Damage);
         if Hover_Ch then
            Dirty := CuBit.UI.Union_Rect (Dirty, View.Last_Topo_Bounds);
         end if;
      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_DOWN then
         PV.Dismiss_Tooltip (View, Tip_Damage);
         X := Natural (Event.payload0 and 16#FFFF_FFFF#);
         Y := Natural (Shift_Right (Event.payload0, 32));
         PV.Handle_Pointer_Down (View, X, Y, Changed);
         if Changed then
            Dirty := CuBit.UI.Union_Rect (Dirty, View.Last_Topo_Bounds);
         end if;
      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_UP then
         X := Natural (Event.payload0 and 16#FFFF_FFFF#);
         Y := Natural (Shift_Right (Event.payload0, 32));
         PV.Handle_Pointer_Up (View, Controls, X, Y, Changed, Act);
         case Act is
            when PV.Action_None => null;
            when PV.Action_Refresh =>
               Refresh_Telemetry;
            when PV.Action_Apply_Profile =>
               Pending_Profile_Apply := True;
            when PV.Action_Save_Policy =>
               Save_Policy_Now;
               Refresh_Telemetry;
            when PV.Action_Copy_Details =>
               Copy_Current_Details (Win_Arg, Dirty);
            when PV.Action_Close =>
               Running := False;
               return;
         end case;
         if Changed then
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         end if;
      end if;

      if not CuBit.UI.Is_Empty (Tip_Damage) then
         Dirty := CuBit.UI.Union_Rect (Dirty, Tip_Damage);
      end if;
   end Handle_Event;

   function Next_Deadline return Unsigned_64 is
      Tip_D : constant Unsigned_64 := PV.Next_Tooltip_Deadline (View);
      Base  : constant Unsigned_64 := (if Pending_Profile_Apply then 1 else Next_Poll_Ms);
   begin
      return (if Tip_D < Base then Tip_D else Base);
   end Next_Deadline;

   procedure On_Deadline
     (Win_Arg : in out CuBit.UI.App.Window;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
      pragma Unreferenced (Running);
      Now_Ms  : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Tip_Dmg : CuBit.UI.Rect := (others => 0);
   begin
      PV.Tick_Tooltip (View, Now_Ms, Tip_Dmg);
      if not CuBit.UI.Is_Empty (Tip_Dmg) then
         Dirty := CuBit.UI.Union_Rect (Dirty, Tip_Dmg);
      end if;
      if Pending_Profile_Apply then
         Pending_Profile_Apply := False;
         Apply_CPU_Profile_Now (Choice_To_Profile (View.Profile_Choice));
         Query_CPU_Perf;
         PV.Rebuild_Graph (View);
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      end if;
      if Now_Ms >= Next_Poll_Ms then
         Refresh_Telemetry;
         Next_Poll_Ms := Now_Ms + POLL_INTERVAL_MS;
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      end if;
   end On_Deadline;

   procedure Run_UI is new CuBit.UI.App.Run
     (ui            => UI,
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
   debugPrint ("power-app: starting power manager UI" & LF);
   CuBit.Logging.Announce ("power-app: started", Announced, Startup.Logstore);

   PV.Initialize (View);
   Refresh_Telemetry;
   Load_Config;
   Next_Poll_Ms := CuBit.Monotonic.Milliseconds + POLL_INTERVAL_MS;

   CuBit.UI.App.Open
     (Win, INITIAL_WIDTH, INITIAL_HEIGHT, Flags, Open_Outcome,
      title            => "Power",
      protected_frames => True,
      minimum_width    => MIN_WIDTH,
      minimum_height   => MIN_HEIGHT);
   if Open_Outcome not in CuBit.UI.App.Opened then
      CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Failure);
   end if;

   debugPrint ("power-app: native window ready" & LF);
   Run_UI (Win);
   CuBit.UI.App.Close (Win);
   CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Success);
end Main;
