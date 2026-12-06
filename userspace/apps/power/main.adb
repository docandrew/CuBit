------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Power Manager app (power.app): interactive power topology, live CPU HWP
--  performance profile control, and durable protection policy settings.
--
--  @description
--  Talks to headless power.svc over read-only power-sources and non-shutdown
--  power-profile IPC endpoints, persists user choices to config.svc under the
--  "power." scope, and notifies power.svc (Reload_Policy_Label) so changes
--  take effect immediately and survive reboot.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Console_Route;
with CuBit.CPU_Power;
with CuBit.Handles;
with CuBit.Keys;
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
with CuBit.UI.Power_Topology;
with CuBit.UI.State;
with CuBit.UI.Widgets;
with CuBit.UI_Metrics;
with Clipboard_Chords;
with Clipboard_Text;
with Power_App_Model;
with Startup;

procedure Main is
   use ASCII;
   package PS    renames CuBit.Power_Sources;
   package CP    renames CuBit.CPU_Power;
   package PT    renames CuBit.UI.Power_Topology;
   package Model renames Power_App_Model;
   package Keys  renames CuBit.Keys;
   use type PS.Supply, PS.Flag, PS.Freshness,
            PS.Runtime_Kind, PS.Transfer_Reason, CP.ABI.CPU_Profile, CP.Megahertz,
            CP.Reply_Status, PT.Node_Kind, CuBit.Settings.Outcome, CuBit.Settings.Change_Outcome,
            Clipboard_Chords.Command;

   INITIAL_WIDTH   : constant Positive := 920;
   INITIAL_HEIGHT  : constant Positive := 700;
   MIN_WIDTH       : constant Positive := 680;
   MIN_HEIGHT      : constant Positive := 560;
   POLL_INTERVAL_MS : constant Unsigned_64 := 1_000;

   CONTROL_REFRESH       : constant CuBit.UI.Controls.Control_ID := 1;
   CONTROL_PROF_EFF      : constant CuBit.UI.Controls.Control_ID := 2;
   CONTROL_PROF_BAL      : constant CuBit.UI.Controls.Control_ID := 3;
   CONTROL_PROF_PERF     : constant CuBit.UI.Controls.Control_ID := 4;
   CONTROL_CHK_AUTO_EFF  : constant CuBit.UI.Controls.Control_ID := 5;
   CONTROL_CHK_SHUTDOWN  : constant CuBit.UI.Controls.Control_ID := 6;
   CONTROL_THRESH_FIRST  : constant CuBit.UI.Controls.Control_ID := 10;
   CONTROL_APPLY_POLICY  : constant CuBit.UI.Controls.Control_ID := 20;
   CONTROL_REVERT_POLICY : constant CuBit.UI.Controls.Control_ID := 21;
   CONTROL_BAL_FIRST     : constant CuBit.UI.Controls.Control_ID := 30;
   CONTROL_PERF_FIRST    : constant CuBit.UI.Controls.Control_ID := 40;
   CONTROL_NODE_FIRST    : constant CuBit.UI.Controls.Control_ID := 100;

   type Natural_List is array (Positive range <>) of Natural;
   THRESHOLDS      : constant array (1 .. 5) of Positive := [5, 10, 15, 20, 25];
   BAL_THRESHOLDS  : constant Natural_List (1 .. 4) := [0, 25, 50, 75];
   PERF_THRESHOLDS : constant Natural_List (1 .. 5) := [0, 50, 80, 95, 100];

   F5_Chord : constant Keys.Chord := (Modifiers => Keys.No_Modifiers, Pressed => Keys.F5);

   Win      : CuBit.UI.App.Window;
   UI       : CuBit.UI.State.UI_State;
   Controls : CuBit.UI.Controls.Control_Map;

   --  Live telemetry state from power.svc.
   Next_IPC_Id       : Unsigned_64 := 1;
   Sources_Available : Boolean := False;
   Summary           : PS.Summary := (others => <>);
   Sources           : PS.Source_Array := [others => (others => <>)];
   Source_Count      : PS.Source_Count := 0;

   Perf_Available    : Boolean := False;
   Perf_Info         : CP.CPU_Performance_Info := (others => <>);

   Graph             : PT.Topology_Graph;
   Node_Rects        : PT.Node_Rects := [others => (x => 0, y => 0, w => 0, h => 0)];
   Selected_Node     : Natural := 1;
   Hovered_Node      : Natural := 0;
   Topology_Focused  : Boolean := True;
   Last_Topo_Bounds  : CuBit.UI.Rect := (others => 0);

   --  Persisted & editable policy state (config.svc "power.*").
   Profile_Choice            : Natural := 1; -- 0=Efficiency, 1=Balanced, 2=Performance
   Auto_Eff_On_Battery       : Boolean := True;
   Balanced_Threshold_Choice : Natural := 25;
   Perf_Threshold_Choice     : Natural := 80;
   Protection_Enabled        : Boolean := False;
   Low_Threshold_Choice      : Natural := 10;
   Policy_Dirty              : Boolean := False;

   --  Saved baseline (for Revert).
   Saved_Profile             : Natural := 1;
   Saved_Auto_Eff            : Boolean := True;
   Saved_Bal_Threshold       : Natural := 25;
   Saved_Perf_Threshold      : Natural := 80;
   Saved_Prot_Enabled        : Boolean := False;
   Saved_Low_Threshold       : Natural := 10;

   --  Status bar feedback & clipboard buffer.
   Status_Buf : String (1 .. 128) := [others => ' '];
   Status_Len : Natural := 0;

   DETAILS_TEXT_CAPACITY : constant := 2_048;
   Details_Text : Clipboard_Text.Builder (DETAILS_TEXT_CAPACITY);

   Next_Poll_Ms : Unsigned_64 := 0;

   procedure Set_Status (Text : String) is
      N : constant Natural := Natural'Min (Text'Length, Status_Buf'Length);
   begin
      Status_Len := N;
      if N > 0 then
         Status_Buf (1 .. N) := Text (Text'First .. Text'First + N - 1);
      end if;
   end Set_Status;

   function Status_Text return String is
     (Status_Buf (1 .. Status_Len));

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

   function Parse_Threshold (Text : String; Default : Natural) return Natural is
      Acc : Natural := 0;
   begin
      if Text'Length = 0 or else Text'Length > 3 then
         return Default;
      end if;
      for Ch of Text loop
         if Ch not in '0' .. '9' then
            return Default;
         end if;
         Acc := Acc * 10 + (Character'Pos (Ch) - Character'Pos ('0'));
      end loop;
      --  Snap to nearest radio step (5, 10, 15, 20, 25).
      if Acc <= 7 then
         return 5;
      elsif Acc <= 12 then
         return 10;
      elsif Acc <= 17 then
         return 15;
      elsif Acc <= 22 then
         return 20;
      else
         return 25;
      end if;
   end Parse_Threshold;

   ---------------------------------------------------------------------------
   --  IPC to power.svc (power-sources and power-profile) & config.svc
   ---------------------------------------------------------------------------
   procedure Query_Sources is
      Attempts : constant := 3;
   begin
      if not Startup.Power_Sources.Present
        or else not CuBit.Handles.Valid (Startup.Power_Sources.Value)
      then
         Sources_Available := False;
         Summary := (others => <>);
         Source_Count := 0;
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
               Sources_Available := False;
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
               Sources_Available := True;
               Summary := Next_Sum;
               Sources := Next_Srcs;
               Source_Count := Next_Sum.Sources;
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
         Perf_Available := False;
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
         Perf_Info := CP.ABI.Unpack_Performance
           (Msg.words (CP.ABI.Perf_Flags_Word),
            Msg.words (CP.ABI.Perf_Frequencies_Word),
            Msg.words (CP.ABI.Perf_Caps_Word),
            Msg.words (CP.ABI.Perf_Request_Word));
         Perf_Available := True;
      else
         Perf_Available := False;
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
      --  Persist preferred profile to config.svc first.
      Startup.Settings.Power_Profile.Write
        (CuBit.Settings.To_Text (Profile_Config_Text (Profile)), W_Res);
      Saved_Profile := Profile_To_Choice (Profile);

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
         Set_Status ("CPU profile set to " & Model.Profile_Label (Profile) & " and saved.");
      elsif Done then
         Set_Status ("CPU profile set to " & Model.Profile_Label (Profile) & " (config not saved).");
      elsif Status = CP.Unavailable then
         Set_Status ("Saved " & Model.Profile_Label (Profile) & " preference (HWP unavailable on this CPU).");
      else
         Set_Status ("Profile update refused by power.svc (" & CP.Status_Name (Status) & ").");
      end if;
   end Apply_CPU_Profile_Now;

   function Parse_Charge_Step
     (Text : String; Default : Natural; Steps : Natural_List) return Natural
   is
      Acc  : Natural := 0;
      Best : Natural := Default;
      Dist : Natural := Natural'Last;
   begin
      if Text'Length = 0 or else Text'Length > 3 then
         return Default;
      end if;
      for Ch of Text loop
         if Ch not in '0' .. '9' then
            return Default;
         end if;
         Acc := Acc * 10 + (Character'Pos (Ch) - Character'Pos ('0'));
      end loop;
      if Acc > 100 then
         return Default;
      end if;
      for S of Steps loop
         declare
            D : constant Natural := (if Acc >= S then Acc - S else S - Acc);
         begin
            if D < Dist then
               Dist := D;
               Best := S;
            end if;
         end;
      end loop;
      return Best;
   end Parse_Charge_Step;

   procedure Load_Config is
      Prof_R : constant Startup.Settings.Power_Profile.Reading :=
        Startup.Settings.Power_Profile.Read;
      En_R   : constant Startup.Settings.Power_Protection_Enabled.Reading :=
        Startup.Settings.Power_Protection_Enabled.Read;
      Low_R  : constant Startup.Settings.Power_Protection_Low_Percent.Reading :=
        Startup.Settings.Power_Protection_Low_Percent.Read;
      Auto_R : constant Startup.Settings.Power_Protection_Auto_Efficiency.Reading :=
        Startup.Settings.Power_Protection_Auto_Efficiency.Read;
      Bal_R  : constant Startup.Settings.Power_Protection_Balanced_Percent.Reading :=
        Startup.Settings.Power_Protection_Balanced_Percent.Read;
      Perf_R : constant Startup.Settings.Power_Protection_Performance_Percent.Reading :=
        Startup.Settings.Power_Protection_Performance_Percent.Read;
   begin
      if Prof_R.Kind = CuBit.Settings.Present then
         Saved_Profile := Parse_Profile_Choice (CuBit.Settings.Image (Prof_R.Item), 1);
      elsif Perf_Available then
         Saved_Profile := Profile_To_Choice (Perf_Info.Profile);
      else
         Saved_Profile := 1;
      end if;

      Saved_Prot_Enabled :=
        (if En_R.Kind = CuBit.Settings.Present
         then Parse_Bool (CuBit.Settings.Image (En_R.Item), False)
         else False);
      Saved_Low_Threshold :=
        (if Low_R.Kind = CuBit.Settings.Present
         then Parse_Threshold (CuBit.Settings.Image (Low_R.Item), 10)
         else 10);
      Saved_Auto_Eff :=
        (if Auto_R.Kind = CuBit.Settings.Present
         then Parse_Bool (CuBit.Settings.Image (Auto_R.Item), True)
         else True);
      Saved_Bal_Threshold :=
        (if Bal_R.Kind = CuBit.Settings.Present
         then Parse_Charge_Step (CuBit.Settings.Image (Bal_R.Item), 25, BAL_THRESHOLDS)
         else 25);
      Saved_Perf_Threshold :=
        (if Perf_R.Kind = CuBit.Settings.Present
         then Parse_Charge_Step (CuBit.Settings.Image (Perf_R.Item), 80, PERF_THRESHOLDS)
         else 80);

      Profile_Choice            := Saved_Profile;
      Protection_Enabled        := Saved_Prot_Enabled;
      Low_Threshold_Choice      := Saved_Low_Threshold;
      Auto_Eff_On_Battery       := Saved_Auto_Eff;
      Balanced_Threshold_Choice := Saved_Bal_Threshold;
      Perf_Threshold_Choice     := Saved_Perf_Threshold;
      Policy_Dirty              := False;
   end Load_Config;

   procedure Save_Policy is
      R1, R2, R3, R4, R5, R6 : CuBit.Settings.Change_Outcome;
      Reloaded               : Boolean := False;
      Profile                : constant CP.CPU_Profile := Choice_To_Profile (Profile_Choice);
   begin
      Startup.Settings.Power_Profile.Write
        (CuBit.Settings.To_Text (Profile_Config_Text (Profile)), R1);
      Startup.Settings.Power_Protection_Enabled.Write
        (CuBit.Settings.To_Text (if Protection_Enabled then "true" else "false"), R2);
      Startup.Settings.Power_Protection_Low_Percent.Write
        (CuBit.Settings.To_Text (Model.Format_Natural (Low_Threshold_Choice)), R3);
      Startup.Settings.Power_Protection_Auto_Efficiency.Write
        (CuBit.Settings.To_Text (if Auto_Eff_On_Battery then "true" else "false"), R4);
      Startup.Settings.Power_Protection_Balanced_Percent.Write
        (CuBit.Settings.To_Text (Model.Format_Natural (Balanced_Threshold_Choice)), R5);
      Startup.Settings.Power_Protection_Performance_Percent.Write
        (CuBit.Settings.To_Text (Model.Format_Natural (Perf_Threshold_Choice)), R6);

      if R1 = CuBit.Settings.Done and then R2 = CuBit.Settings.Done
        and then R3 = CuBit.Settings.Done and then R4 = CuBit.Settings.Done
        and then R5 = CuBit.Settings.Done and then R6 = CuBit.Settings.Done
      then
         Saved_Profile        := Profile_Choice;
         Saved_Prot_Enabled   := Protection_Enabled;
         Saved_Low_Threshold  := Low_Threshold_Choice;
         Saved_Auto_Eff       := Auto_Eff_On_Battery;
         Saved_Bal_Threshold  := Balanced_Threshold_Choice;
         Saved_Perf_Threshold := Perf_Threshold_Choice;
         Policy_Dirty         := False;

         Notify_Power_Reload (Reloaded);
         if Reloaded then
            Set_Status ("Policy saved to config.svc and reloaded by power.svc.");
         else
            Set_Status ("Policy saved to config.svc (power.svc reload unavailable).");
         end if;
      else
         Set_Status ("Could not write all power settings to config.svc.");
      end if;
   end Save_Policy;

   procedure Refresh_Telemetry is
   begin
      Query_Sources;
      Query_CPU_Perf;
      Model.Build_Graph (Summary, Sources, Source_Count, Perf_Info, Perf_Available, Graph);
      if Graph.Node_Total = 0 then
         Selected_Node := 0;
      elsif Selected_Node = 0 or else Selected_Node > Graph.Node_Total then
         Selected_Node := Graph.Node_Total; -- Default to Host or last valid node
      end if;
   end Refresh_Telemetry;

   ---------------------------------------------------------------------------
   --  Rendering
   ---------------------------------------------------------------------------
   procedure Draw_Details_Pane
     (C      : CuBit.UI.Canvas;
      Bounds : CuBit.UI.Rect;
      Colors : CuBit.UI.Theme)
   is
      Content : CuBit.UI.Rect;
      Row_H   : constant Natural := CuBit.UI_Metrics.Compact_Row_Height;
      Y       : Natural;

      procedure Row (Key, Value : String; Muted : Boolean := False) is
      begin
         Clipboard_Text.Append (Details_Text, Key & ": " & Value & LF);
         if Y + Row_H <= Content.y + Content.h then
            CuBit.UI.Widgets.Key_Value
              (C, (x => Content.x, y => Y, w => Content.w, h => Row_H),
               Colors, Key, Value, mutedValue => Muted);
            Y := Y + Row_H + 2;
         end if;
      end Row;
   begin
      Clipboard_Text.Clear (Details_Text);
      CuBit.UI.Widgets.Group_Box (C, Bounds, Colors, "Selected Node Details", Content, 10);
      Y := Content.y;

      if Selected_Node = 0 or else Selected_Node > Graph.Node_Total then
         Row ("Selection", "None", Muted => True);
         return;
      end if;

      declare
         Node : constant PT.Topology_Node := Graph.Nodes (Selected_Node);
      begin
         if Node.Kind = PT.Host or else Node.Source_Index = 0
           or else Node.Source_Index > Source_Count
         then
            Row ("Node", "This Machine");
            Row ("Power supply", Model.Supply_Name (Summary.Runs_On));
            Row ("Reported sources", Model.Format_Natural (Natural (Source_Count)));
            if Perf_Available then
               Row ("Active profile", Model.Profile_Label (Perf_Info.Profile));
               Row ("Effective speed",
                    (if Perf_Info.Effective_MHz > 0
                     then Model.Format_Natural (Natural (Perf_Info.Effective_MHz)) & " MHz"
                     else "--"));
               if Perf_Info.Min_MHz > 0 and then Perf_Info.Max_MHz > 0 then
                  Row ("Frequency range",
                       Model.Format_Natural (Natural (Perf_Info.Min_MHz)) & " - " &
                       Model.Format_Natural (Natural (Perf_Info.Max_MHz)) & " MHz (base " &
                       Model.Format_Natural (Natural (Perf_Info.Base_MHz)) & ")");
               end if;
               Row ("Intel HWP",
                    (if Perf_Info.HWP_Active then "Active"
                     elsif Perf_Info.HWP_Supported then "Supported (inactive)"
                     else "Unavailable"),
                    Muted => not Perf_Info.HWP_Active);
               Row ("Turbo boost",
                    (if not Perf_Info.Turbo_Supported then "Not supported"
                     elsif Perf_Info.Turbo_Enabled then "Enabled"
                     else "Disabled"));
               Row ("Online CPUs", Model.Format_Natural (Natural (Perf_Info.Online_CPUs)));
            else
               Row ("CPU telemetry", "Unavailable", Muted => True);
            end if;
            Row ("Charge step-up",
                 (if Saved_Auto_Eff
                  then "Bal >= " & Model.Format_Natural (Saved_Bal_Threshold) &
                       "%, Perf >= " & Model.Format_Natural (Saved_Perf_Threshold) & "%"
                  else "Disabled (manual)"));
            Row ("Low-power guard",
                 (if Saved_Prot_Enabled
                  then "Enabled (shutdown at " & Model.Format_Natural (Saved_Low_Threshold) & "%)"
                  else "Disabled"));
         else
            declare
               S : constant PS.Source := Sources (Node.Source_Index);
            begin
               Row ("Name", PS.Image (S.Name));
               Row ("Kind", Model.Source_Kind_Name (S.Kind));
               Row ("State", Model.Source_State_Name (S.State));
               if S.Charge.Known then
                  Row ("Charge", Model.Format_Percent (S.Charge));
               end if;
               if S.Left.Kind /= PS.Unknown then
                  Row ("Time remaining", Model.Format_Runtime (S.Left));
               end if;
               if S.Rate.Known then
                  Row ("Power rate", Model.Format_Watts (S.Rate));
               end if;
               if S.Voltage.Known then
                  Row ("Voltage", Model.Format_Volts (S.Voltage));
               end if;
               if S.Energy_Now.Known or else S.Energy_Full.Known then
                  Row ("Energy",
                       Model.Format_Watt_Hours (S.Energy_Now) & " / " &
                       Model.Format_Watt_Hours (S.Energy_Full));
               end if;
               if S.Energy_Full.Known and then S.Energy_Design.Known then
                  Row ("Battery health", Model.Format_Health (S.Energy_Full, S.Energy_Design));
               end if;
               if S.Load.Known then
                  Row ("Output load", Model.Format_Percent (S.Load));
               end if;
               if S.Input_Voltage.Known or else S.Output_Voltage.Known then
                  Row ("Line voltage",
                       Model.Format_Volts (S.Input_Voltage) & " -> " &
                       Model.Format_Volts (S.Output_Voltage));
               end if;
               if S.Transfer /= PS.Unknown then
                  Row ("Last transfer", Model.Transfer_Name (S.Transfer));
               end if;
               Row ("Conditions", Model.Format_Conditions (S.Condition));
               Row ("Freshness", Model.Freshness_Name (S.Fresh),
                    Muted => S.Fresh /= PS.Fresh);
            end;
         end if;
      end;
   end Draw_Details_Pane;

   procedure Render (Win_Arg : in out CuBit.UI.App.Window; Damage : CuBit.UI.Rect) is
      Colors : constant CuBit.UI.Theme := CuBit.UI.Current_Theme;
      Full   : constant CuBit.UI.Rect := CuBit.UI.App.Full_Rect (Win_Arg);
      C      : constant CuBit.UI.Canvas :=
        CuBit.UI.With_Repair_Clip (CuBit.UI.App.Canvas (Win_Arg), Damage);

      Pad        : constant Natural := CuBit.UI_Metrics.Space_M;
      Toolbar_H  : constant Natural := 40;
      Status_H   : constant Natural := CuBit.UI_Metrics.Compact_Row_Height;
      Prof_Box_H : constant Natural := 74;
      Prot_Box_H : constant Natural := 188;
      Row_H      : constant Natural := CuBit.UI_Metrics.Control_Height;

      Toolbar_R  : constant CuBit.UI.Rect := (x => 0, y => 0, w => Full.w, h => Toolbar_H);
      Status_R   : constant CuBit.UI.Rect :=
        (x => 0,
         y => (if Full.h > Status_H then Full.h - Status_H else 0),
         w => Full.w,
         h => Status_H);

      Body_Y     : constant Natural := Toolbar_H + Pad;
      Body_H     : constant Natural :=
        (if Full.h > Toolbar_H + Status_H + 2 * Pad
         then Full.h - Toolbar_H - Status_H - 2 * Pad
         else 0);
      Body_W     : constant Natural := (if Full.w > 2 * Pad then Full.w - 2 * Pad else 0);

      Prof_Box_R : constant CuBit.UI.Rect := (x => Pad, y => Body_Y, w => Body_W, h => Prof_Box_H);
      Prot_Box_Y : constant Natural :=
        (if Body_Y + Body_H > Prot_Box_H then Body_Y + Body_H - Prot_Box_H else Body_Y + Prof_Box_H + Pad);
      Prot_Box_R : constant CuBit.UI.Rect := (x => Pad, y => Prot_Box_Y, w => Body_W, h => Prot_Box_H);

      Mid_Y      : constant Natural := Prof_Box_R.y + Prof_Box_R.h + Pad;
      Mid_H      : constant Natural :=
        (if Prot_Box_R.y > Mid_Y + Pad then Prot_Box_R.y - Mid_Y - Pad else 120);
      Topo_W     : constant Natural := (Body_W * 58) / 100;
      Detail_X   : constant Natural := Pad + Topo_W + Pad;
      Detail_W   : constant Natural :=
        (if Body_W > Topo_W + Pad then Body_W - Topo_W - Pad else 0);

      Topo_Box_R   : constant CuBit.UI.Rect := (x => Pad, y => Mid_Y, w => Topo_W, h => Mid_H);
      Detail_Box_R : constant CuBit.UI.Rect := (x => Detail_X, y => Mid_Y, w => Detail_W, h => Mid_H);

      Res        : CuBit.UI.Widget_Result;
      Prof_In    : CuBit.UI.Rect;
      Topo_In    : CuBit.UI.Rect;
      Prot_In    : CuBit.UI.Rect;
      Prev_Prof  : constant Natural := Profile_Choice;
      Prev_Auto  : constant Boolean := Auto_Eff_On_Battery;
      Prev_Bal   : constant Natural := Balanced_Threshold_Choice;
      Prev_Perf  : constant Natural := Perf_Threshold_Choice;
      Prev_Prot  : constant Boolean := Protection_Enabled;
      Prev_Low   : constant Natural := Low_Threshold_Choice;
   begin
      CuBit.UI.Controls.Clear (Controls);
      CuBit.UI.Fill_Rect (C, Full, Colors.face);

      --  1. Top Toolbar: Supply badge, CPU summary, Refresh button.
      CuBit.UI.Widgets.Toolbar (C, Toolbar_R, Colors);
      declare
         Badge_Style : constant CuBit.UI.Widgets.Badge_Style :=
           (if Summary.Low = PS.Set then CuBit.UI.Widgets.Badge_Danger
            elsif Summary.Runs_On = PS.Mains then CuBit.UI.Widgets.Badge_Good
            else CuBit.UI.Widgets.Badge_Neutral);
         Badge_Label : constant String :=
           (if Summary.Low = PS.Set then "Low Battery"
            elsif Summary.Runs_On = PS.Battery then "On Battery"
            elsif Summary.Runs_On = PS.Mains then "Plugged In"
            elsif not Sources_Available then "Sources Unavailable"
            else "AC Power");
         Badge_W : constant Natural := Natural'Max (96, CuBit.UI.UI_Text_Width (Badge_Label) + 18);
         Ref_W   : constant Natural := CuBit.UI.Widgets.Button_Width ("Refresh", F5_Chord);
         Ref_X   : constant Natural := (if Full.w > Ref_W + Pad then Full.w - Ref_W - Pad else Pad);
         Banner_X : constant Natural := Pad + Badge_W + 12;
         Banner_W : constant Natural := (if Ref_X > Banner_X + 12 then Ref_X - Banner_X - 12 else 0);
      begin
         CuBit.UI.Widgets.Badge
           (C, (x => Pad, y => 8, w => Badge_W, h => 24), Colors, Badge_Label, Badge_Style);
         if Banner_W > 0 then
            CuBit.UI.Widgets.Label
              (C, (x => Banner_X, y => 8, w => Banner_W, h => 24),
               Colors, Model.Format_CPU_Banner (Perf_Info, Perf_Available));
         end if;
         CuBit.UI.Widgets.Button
           (C, UI, Controls, CONTROL_REFRESH,
            (x => Ref_X, y => 6, w => Ref_W, h => Row_H),
            Toolbar_R, Colors, "Refresh", Res,
            retainedInput => True, hint => F5_Chord);
      end;

      --  2. CPU Performance Profile Group_Box.
      CuBit.UI.Widgets.Group_Box (C, Prof_Box_R, Colors, "CPU Performance Profile", Prof_In, 10);
      declare
         Radio_W : constant Natural := 124;
         RX      : Natural := Prof_In.x;
         RY      : constant Natural := Prof_In.y + 4;
         Info_X  : constant Natural := Prof_In.x + 3 * (Radio_W + 8) + 8;
         Info_W  : constant Natural :=
           (if Prof_In.x + Prof_In.w > Info_X then Prof_In.x + Prof_In.w - Info_X else 0);
      begin
         CuBit.UI.Widgets.Radio_Button
           (C, UI, Controls, CONTROL_PROF_EFF,
            (x => RX, y => RY, w => Radio_W, h => 24),
            Prof_Box_R, Colors, "Efficiency", 0, Profile_Choice, Res);
         RX := RX + Radio_W + 8;
         CuBit.UI.Widgets.Radio_Button
           (C, UI, Controls, CONTROL_PROF_BAL,
            (x => RX, y => RY, w => Radio_W, h => 24),
            Prof_Box_R, Colors, "Balanced", 1, Profile_Choice, Res);
         RX := RX + Radio_W + 8;
         CuBit.UI.Widgets.Radio_Button
           (C, UI, Controls, CONTROL_PROF_PERF,
            (x => RX, y => RY, w => Radio_W, h => 24),
            Prof_Box_R, Colors, "Performance", 2, Profile_Choice, Res);

         if Info_W > 0 then
            declare
               Hint_Text : constant String :=
                 (if not Perf_Available then "power-profile endpoint unavailable"
                  elsif Perf_Info.HWP_Active then "Intel HWP active · applies immediately and persists"
                  else "HWP not supported on this CPU · preference still saved");
            begin
               CuBit.UI.Widgets.Label
                 (C, (x => Info_X, y => RY, w => Info_W, h => 24),
                  Colors, Hint_Text, muted => True);
            end;
         end if;
      end;

      if Profile_Choice /= Prev_Prof then
         Apply_CPU_Profile_Now (Choice_To_Profile (Profile_Choice));
         Query_CPU_Perf;
         Model.Build_Graph (Summary, Sources, Source_Count, Perf_Info, Perf_Available, Graph);
      end if;

      --  3. Power Topology Graph + Selected Node Details.
      CuBit.UI.Widgets.Group_Box (C, Topo_Box_R, Colors, "Power Topology", Topo_In, 10);
      Last_Topo_Bounds := Topo_In;
      PT.Draw
        (C, Topo_In, Colors, Graph,
         Selected => Selected_Node,
         Hovered  => Hovered_Node,
         Focused  => Topology_Focused,
         Rects    => Node_Rects);
      PT.Register_Controls (Controls, CONTROL_NODE_FIRST, Topo_In, Graph, Node_Rects);

      Draw_Details_Pane (C, Detail_Box_R, Colors);

      --  4. Automatic Profiles & Protection Policy Panel.
      CuBit.UI.Widgets.Group_Box
        (C, Prot_Box_R, Colors, "Automatic Profiles & Protection", Prot_In, 10);
      declare
         Chk_Size : constant Natural := 18;
         Y1       : constant Natural := Prot_In.y + 2;
         Y2       : constant Natural := Y1 + 26;
         Y3       : constant Natural := Y2 + 26;
         Y4       : constant Natural := Y3 + 30;
         Y5       : constant Natural := Y4 + 26;
         Label_X  : constant Natural := Prot_In.x + Chk_Size + 8;
         Label_W  : constant Natural := (if Prot_In.w > Chk_Size + 12 then Prot_In.w - Chk_Size - 12 else 120);
         Apply_W  : constant Natural := CuBit.UI.Widgets.Button_Width ("Apply Policy*");
         Rev_W    : constant Natural := CuBit.UI.Widgets.Button_Width ("Revert");
         Btn_Y    : constant Natural := Prot_In.y + (if Prot_In.h > Row_H + 2 then Prot_In.h - Row_H else 0);
         Apply_X  : constant Natural :=
           (if Prot_In.x + Prot_In.w > Apply_W then Prot_In.x + Prot_In.w - Apply_W else Prot_In.x);
         Rev_X    : constant Natural := (if Apply_X > Rev_W + 8 then Apply_X - Rev_W - 8 else Prot_In.x);
      begin
         CuBit.UI.Widgets.Checkbox
           (C, UI, Controls, CONTROL_CHK_AUTO_EFF,
            (x => Prot_In.x, y => Y1, w => Chk_Size, h => Chk_Size),
            Prot_Box_R, Colors, Auto_Eff_On_Battery, Res);
         CuBit.UI.Widgets.Label
           (C, (x => Label_X, y => Y1, w => Label_W, h => Chk_Size),
            Colors, "Drop CPU to Efficiency on battery and step back up while charging");

         CuBit.UI.Widgets.Label
           (C, (x => Label_X, y => Y2, w => 168, h => 22),
            Colors, "Step up to Balanced at:", muted => not Auto_Eff_On_Battery);
         declare
            TX : Natural := Label_X + 172;
         begin
            for I in BAL_THRESHOLDS'Range loop
               CuBit.UI.Widgets.Radio_Button
                 (C, UI, Controls,
                  CONTROL_BAL_FIRST + CuBit.UI.Controls.Control_ID (I - 1),
                  (x => TX, y => Y2, w => 58, h => 22),
                  Prot_Box_R, Colors,
                  Model.Format_Natural (BAL_THRESHOLDS (I)) & "%",
                  BAL_THRESHOLDS (I), Balanced_Threshold_Choice, Res);
               TX := TX + 62;
            end loop;
         end;

         CuBit.UI.Widgets.Label
           (C, (x => Label_X, y => Y3, w => 168, h => 22),
            Colors, "Step up to Performance at:", muted => not Auto_Eff_On_Battery);
         declare
            TX : Natural := Label_X + 172;
         begin
            for I in PERF_THRESHOLDS'Range loop
               CuBit.UI.Widgets.Radio_Button
                 (C, UI, Controls,
                  CONTROL_PERF_FIRST + CuBit.UI.Controls.Control_ID (I - 1),
                  (x => TX, y => Y3, w => 64, h => 22),
                  Prot_Box_R, Colors,
                  Model.Format_Natural (PERF_THRESHOLDS (I)) & "%",
                  PERF_THRESHOLDS (I), Perf_Threshold_Choice, Res);
               TX := TX + 66;
            end loop;
         end;

         CuBit.UI.Widgets.Checkbox
           (C, UI, Controls, CONTROL_CHK_SHUTDOWN,
            (x => Prot_In.x, y => Y4, w => Chk_Size, h => Chk_Size),
            Prot_Box_R, Colors, Protection_Enabled, Res);
         CuBit.UI.Widgets.Label
           (C, (x => Label_X, y => Y4, w => Label_W, h => Chk_Size),
            Colors, "Gracefully shut down when battery / UPS drops to critical threshold");

         CuBit.UI.Widgets.Label
           (C, (x => Label_X, y => Y5, w => 122, h => 22),
            Colors, "Critical threshold:", muted => not Protection_Enabled);

         declare
            TX : Natural := Label_X + 126;
         begin
            for I in THRESHOLDS'Range loop
               CuBit.UI.Widgets.Radio_Button
                 (C, UI, Controls,
                  CONTROL_THRESH_FIRST + CuBit.UI.Controls.Control_ID (I - 1),
                  (x => TX, y => Y5, w => 52, h => 22),
                  Prot_Box_R, Colors,
                  Model.Format_Natural (THRESHOLDS (I)) & "%",
                  THRESHOLDS (I), Low_Threshold_Choice, Res);
               TX := TX + 54;
            end loop;
         end;

         CuBit.UI.Widgets.Button
           (C, UI, Controls, CONTROL_REVERT_POLICY,
            (x => Rev_X, y => Btn_Y, w => Rev_W, h => Row_H),
            Prot_Box_R, Colors, "Revert", Res, retainedInput => True);
         CuBit.UI.Widgets.Button
           (C, UI, Controls, CONTROL_APPLY_POLICY,
            (x => Apply_X, y => Btn_Y, w => Apply_W, h => Row_H),
            Prot_Box_R, Colors,
            (if Policy_Dirty then "Apply Policy*" else "Apply Policy"),
            Res, retainedInput => True);
      end;

      --  Keep Performance threshold >= Balanced threshold when either moves.
      if Balanced_Threshold_Choice /= Prev_Bal
        and then Balanced_Threshold_Choice > Perf_Threshold_Choice
      then
         for S of PERF_THRESHOLDS loop
            if S >= Balanced_Threshold_Choice then
               Perf_Threshold_Choice := S;
               exit;
            end if;
         end loop;
      elsif Perf_Threshold_Choice /= Prev_Perf
        and then Perf_Threshold_Choice < Balanced_Threshold_Choice
      then
         for I in reverse BAL_THRESHOLDS'Range loop
            if BAL_THRESHOLDS (I) <= Perf_Threshold_Choice then
               Balanced_Threshold_Choice := BAL_THRESHOLDS (I);
               exit;
            end if;
         end loop;
      end if;

      if Auto_Eff_On_Battery /= Prev_Auto
        or else Balanced_Threshold_Choice /= Prev_Bal
        or else Perf_Threshold_Choice /= Prev_Perf
        or else Protection_Enabled /= Prev_Prot
        or else Low_Threshold_Choice /= Prev_Low
      then
         Policy_Dirty := True;
         Set_Status ("Unsaved policy changes — click Apply Policy to save.");
      end if;

      --  5. Status Bar.
      CuBit.UI.Draw_Status_Parts
        (C, Status_R, Colors,
         left  => Status_Text,
         right => "Arrows: select node" & CuBit.UI.PART_SEPARATOR &
                  "1-3: profile" & CuBit.UI.PART_SEPARATOR &
                  "F5: refresh" & CuBit.UI.PART_SEPARATOR &
                  "Esc: close");

      CuBit.UI.State.Finish_Frame (UI);
   end Render;

   ---------------------------------------------------------------------------
   --  Event Handling & Periodic Live Refresh
   ---------------------------------------------------------------------------
   procedure Handle_Event
     (Win_Arg : in out CuBit.UI.App.Window;
      Event   : CuBit.UI.App.Input_Event;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
      X, Y : Natural;
      Hit  : CuBit.UI.Controls.Control_ID;
   begin
      if Event.kind = CuBit.UI.App.INPUT_KEY_DOWN
        and then CuBit.UI.Clipboard.Command_Of (Event.payload0, Event.payload1) = Clipboard_Chords.Copy_Command
      then
         declare
            Result : CuBit.UI.Clipboard.Outcome;
         begin
            if Details_Text.Length > 0 then
               CuBit.UI.Clipboard.Copy_Text
                 (CuBit.UI.App.Surface_ID (Win_Arg),
                  Clipboard_Text.Image (Details_Text),
                  CuBit.UI.Clipboard.Ordinary, Result);
               Set_Status ("Copied selected node details to clipboard.");
               Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
            end if;
         end;

      elsif Event.kind = CuBit.UI.App.INPUT_KEY_DOWN then
         declare
            Pressed : constant Keys.Key := CuBit.UI.Input.Key_Of (Event);
         begin
            case Pressed is
               when Keys.Escape =>
                  Running := False;
               when Keys.F5 =>
                  Refresh_Telemetry;
                  Set_Status ("Telemetry refreshed.");
                  Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
               when Keys.Digit_1 =>
                  Profile_Choice := 0;
                  Apply_CPU_Profile_Now (CP.ABI.Efficiency);
                  Refresh_Telemetry;
                  Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
               when Keys.Digit_2 =>
                  Profile_Choice := 1;
                  Apply_CPU_Profile_Now (CP.ABI.Balanced);
                  Refresh_Telemetry;
                  Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
               when Keys.Digit_3 =>
                  Profile_Choice := 2;
                  Apply_CPU_Profile_Now (CP.ABI.Performance);
                  Refresh_Telemetry;
                  Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
               when Keys.Left =>
                  Topology_Focused := True;
                  Selected_Node := PT.Next_Node (Graph, Node_Rects, Selected_Node, CuBit.UI.Arrow_Left);
                  Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
               when Keys.Right =>
                  Topology_Focused := True;
                  Selected_Node := PT.Next_Node (Graph, Node_Rects, Selected_Node, CuBit.UI.Arrow_Right);
                  Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
               when Keys.Up =>
                  Topology_Focused := True;
                  Selected_Node := PT.Next_Node (Graph, Node_Rects, Selected_Node, CuBit.UI.Arrow_Up);
                  Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
               when Keys.Down =>
                  Topology_Focused := True;
                  Selected_Node := PT.Next_Node (Graph, Node_Rects, Selected_Node, CuBit.UI.Arrow_Down);
                  Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
               when Keys.Enter =>
                  if Policy_Dirty then
                     Save_Policy;
                     Refresh_Telemetry;
                     Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
                  end if;
               when others =>
                  null;
            end case;
         end;

      elsif Event.kind = CuBit.UI.App.INPUT_CONFIGURE then
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);

      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_MOVE then
         X := Natural (Event.payload0 and 16#FFFF_FFFF#);
         Y := Natural (Shift_Right (Event.payload0, 32));
         declare
            New_Hover : constant Natural := PT.Hit_Node (Graph, Node_Rects, X, Y);
         begin
            if New_Hover /= Hovered_Node then
               Hovered_Node := New_Hover;
               Dirty := CuBit.UI.Union_Rect (Dirty, Last_Topo_Bounds);
            end if;
         end;

      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_DOWN then
         X := Natural (Event.payload0 and 16#FFFF_FFFF#);
         Y := Natural (Shift_Right (Event.payload0, 32));
         declare
            In_Topo : constant Boolean := CuBit.UI.Point_In_Rect (X, Y, Last_Topo_Bounds);
         begin
            if In_Topo /= Topology_Focused then
               Topology_Focused := In_Topo;
               Dirty := CuBit.UI.Union_Rect (Dirty, Last_Topo_Bounds);
            end if;
         end;

      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_UP then
         X := Natural (Event.payload0 and 16#FFFF_FFFF#);
         Y := Natural (Shift_Right (Event.payload0, 32));
         Hit := CuBit.UI.Controls.Hit (Controls, X, Y);
         if Hit = CONTROL_REFRESH and then CuBit.UI.Controls.Take_Activated (Controls, Hit) then
            Refresh_Telemetry;
            Set_Status ("Telemetry refreshed.");
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         elsif Hit = CONTROL_APPLY_POLICY and then CuBit.UI.Controls.Take_Activated (Controls, Hit) then
            Save_Policy;
            Refresh_Telemetry;
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         elsif Hit = CONTROL_REVERT_POLICY and then CuBit.UI.Controls.Take_Activated (Controls, Hit) then
            Load_Config;
            Set_Status ("Reverted policy to saved config.svc values.");
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         elsif Hit >= CONTROL_NODE_FIRST
           and then Hit < CONTROL_NODE_FIRST + CuBit.UI.Controls.Control_ID (PT.Maximum_Nodes)
           and then CuBit.UI.Controls.Take_Activated (Controls, Hit)
         then
            declare
               Idx : constant Natural := Natural (Hit - CONTROL_NODE_FIRST) + 1;
            begin
               if Idx <= Graph.Node_Total then
                  Selected_Node := Idx;
                  Topology_Focused := True;
                  Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
               end if;
            end;
         end if;
      end if;
   end Handle_Event;

   function Next_Deadline return Unsigned_64 is
     (Next_Poll_Ms);

   procedure On_Deadline
     (Win_Arg : in out CuBit.UI.App.Window;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
      pragma Unreferenced (Running);
      Now_Ms : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
   begin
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

   Refresh_Telemetry;
   Load_Config;
   Set_Status ("Live telemetry · updates every 1 s");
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
