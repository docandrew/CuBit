------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  power.svc, the power manager (PWR-003 slice 1, docs/power-states.md).
--
--  @description
--  It takes shutdown requests from its requesters (CuBit.Power_Requests:
--  Desktop's and the console's badges) and power-button presses from
--  acpi.svc (CuBit.Power_Event_Exchange: a watch it submits and acpi.svc
--  answers at the next press; acpi.svc reports, power.svc decides by its
--  typed Button_Policy). An accepted stop, for Power_Off with acpi.svc's
--  power endpoint (ACPI 6.6, 16.1.7):
--    1. procmgr stops the apps (CuBit.System_Stops.Stop_Apps_Operation);
--    2. acpi.svc prepares to sleep (Prepare_To_Sleep S5: \_TTS, \_PTS)
--       while every service and driver AML may use still runs;
--    3. procmgr stops the rest, keeping acpi.svc and what it depends on
--       (Stop_Operation; filesystem commit, drivers);
--    4. acpi.svc enters S5 (Enter_Sleep_State); on success the machine is
--       off.
--  For Halt, or without acpi.svc's endpoint, steps 2 and 4 are left out;
--  if 4 fails, power.svc halts: everything else is stopped and the storage
--  committed, and it says so. procmgr's stops are submitted
--  asynchronously: power.svc keeps answering (Busy) while they run. Calls go down only (procmgr,
--  acpi.svc); nothing calls power.svc but its requesters and its observers.
--
--  It is also the power-source aggregator (PWR-004, Power_Source_Service):
--  it watches acpi.svc's AC adapter and batteries through acpi.svc's
--  observer endpoint, reads them when they change, and serves them, read
--  only, as CuBit.Power_Sources
--  records to the holders of its "power-sources" badge (Desktop's Battery
--  item, the console's power.sources).
--  Every limit is a typed startup parameter or a named constant.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Barriers;
with CuBit.Foundation;
with CuBit.Foundation.Authority_Policy;
with CuBit.Foundation.Contracts.Power;
with CuBit.Foundation.Runtime;
with CuBit.Foundation.Service;
with CuBit.Log;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Handles;
with CuBit.Handles.Notifications;
with CuBit.Handles.Power;
with CuBit.Handles.Startup;
with CuBit.Handles.Services;
with CuBit.CPU_Power;
with CuBit.Power_Requests;
with CuBit.Power_Sources;
with CuBit.Power_Event_Exchange;
with CuBit.Settings;
with CuBit.System_Stops;
with Power_Decisions;
with Power_Protection_Policy;
with Power_Source_Service;
with Power_Workers;
with Parameters;
with Startup;
with CuBit.Monotonic;

procedure Main is
   package F   renames CuBit.Foundation;
   package FAP renames CuBit.Foundation.Authority_Policy;
   package FCP renames CuBit.Foundation.Contracts.Power;
   package RT  renames CuBit.Foundation.Runtime;
   package PR  renames CuBit.Power_Requests;
   package PS  renames CuBit.Power_Sources;
   package CP  renames CuBit.CPU_Power;
   package PE  renames CuBit.Power_Event_Exchange;
   package STP renames CuBit.System_Stops;
   package PD  renames Power_Decisions;
   package PPP renames Power_Protection_Policy;
   use type PD.Phase, PD.Button_Policy, PR.Answer, PR.Action, PR.Requester,
            CP.Reply_Status, CP.ABI.CPU_Power_Status, CP.ABI.CPU_Profile,
            PS.Generation, PS.Supply, CuBit.Settings.Outcome;

   P : constant Parameters.Power_Parameters_Value := Parameters.Value;

   Policy : constant PD.Button_Policy :=
     (case P.button is
        when Parameters.Power_Off => PD.Power_Off,
        when Parameters.Halt      => PD.Halt,
        when Parameters.Ignore    => PD.Ignore);

   --  Request ids are per kind, from 1.
   Stop_Apps_Id  : constant Unsigned_64 := 1;
   Stop_Id       : constant Unsigned_64 := 2;
   Prepare_Id    : constant Unsigned_64 := 1;
   Enter_Id      : constant Unsigned_64 := 1;

   Process_Manager : constant CuBit.Handles.Endpoint :=
     CuBit.Handles.Services.Process_Manager.Handle (Startup.Process_Manager);
   Firmware : constant CuBit.Handles.Startup.Optional_Endpoint := Startup.Acpi;

   Main_Waker : CuBit.Handles.Notifications.Waker := CuBit.Handles.Notifications.No_Waker;

   State : PD.Phase := PD.Idle;
   Current_Stage : PR.Stop_Stage := PR.Stage_Idle;
   Stop_Started_Ms : Unsigned_64 := 0;
   Registered : Boolean := False;
   Asked : PR.Action := PR.Power_Off;
   Preferred_Profile      : CP.CPU_Profile := CP.ABI.Balanced;
   Applied_Profile        : CP.CPU_Profile := CP.ABI.Balanced;
   Protection             : PPP.Protection_Policy := (others => <>);
   Last_Source_Gen        : PS.Generation := PS.No_Generation;
   Manual_Override_Active : Boolean := False;
   Manual_Override_Supply : PS.Supply := PS.Unknown;

   function Image (Value : Unsigned_64) return String is
      Text : constant String := Unsigned_64'Image (Value);
   begin
      return Text (Text'First + 1 .. Text'Last);
   end Image;

   procedure Halt (Why : String) is
   begin
      State := PD.Halted;
      Current_Stage := PR.Stage_Halted;
      CuBit.Log.Warning ("power: halted (" & Why & "): every program is stopped and the storage is " &
                         "committed; it is safe to switch the machine off");
   end Halt;

   procedure Watch is
      Started : Boolean;
   begin
      if not Firmware.Present then
         return;
      end if;
      Power_Workers.Start_Button_Watch (Started);
      if not Started then
         CuBit.Log.Warning ("power: the power-button watcher thread could not be started");
      end if;
   end Watch;

   --  Ask procmgr for one stop step on a background thread so power.svc keeps
   --  answering (Busy) while it runs.
   function Submit_Stop (Label : Unsigned_32; Id : Unsigned_64; Apps : Boolean) return Boolean is
      Request : Message := NULL_MESSAGE;
      Started : Boolean;
   begin
      Request.tag := (label => Label, length => STP.Stop_Request_Words,
                      protocol => 0, ipc => <>, reserved => 0);
      Request.words (STP.Request_Word) := Id;
      Request.words (STP.Final_Word) := STP.Final_Step'Enum_Rep
        (if Asked in PR.Halt | PR.Restart then STP.Halt else STP.Power_Off);
      Request.words (STP.Grace_Word) := STP.Grace_Word_Of
        (STP.Grace_Ms (P.undeclared_grace_ms), STP.Grace_Ms (P.storage_deadline_ms));
      Request.words (STP.Driver_Word) := Unsigned_64 (P.driver_grace_ms);
      Power_Workers.Start_Stop (Request, Apps, Started);
      return Started;
   end Submit_Stop;

   procedure Begin_Stop (Action : PR.Action; By : PR.Requester) is
   begin
      Asked := Action;
      State := PD.Stopping;
      Current_Stage := PR.Stage_Stopping_Apps;
      Stop_Started_Ms := CuBit.Monotonic.Milliseconds;
      --  Stop background USB UPS polling before procmgr/devmgr tear down xhci.drv.
      Power_Source_Service.Stop;
      CuBit.Log.Info ("power: " & PR.Name (Action) & " requested by " & PR.Name (By) &
                      "; asking procmgr to stop the system (undeclared grace" &
                      Unsigned_64'Image (Unsigned_64 (P.undeclared_grace_ms)) & " ms, storage" &
                      Unsigned_64'Image (Unsigned_64 (P.storage_deadline_ms)) & " ms, drivers" &
                      Unsigned_64'Image (Unsigned_64 (P.driver_grace_ms)) & " ms)");
      --  The apps first: acpi.svc prepares to sleep before any service or
      --  driver its AML may use is stopped.
      if not Submit_Stop (STP.Stop_Apps_Operation, Stop_Apps_Id, Apps => True) then
         --  Nothing was stopped: power.svc cannot do the stop itself.
         State := PD.Idle;
         Current_Stage := PR.Stage_Idle;
         Stop_Started_Ms := 0;
         CuBit.Log.Error ("power: the stop could not be submitted to procmgr; nothing was stopped");
      end if;
   end Begin_Stop;

   --  After the apps stopped: \_TTS / \_PTS while ACPI's providers run
   --  (bounded; a failure is logged and the stop goes on, as Linux does).
   procedure Prepare is
      Request : Message := NULL_MESSAGE;
      Tag     : MessageTag;
   begin
      if not PD.Needs_Firmware (Asked, Firmware.Present) then
         return;
      end if;
      Current_Stage := PR.Stage_Preparing_Firmware;
      CuBit.Log.Info ("power: asking acpi.svc to prepare to sleep (S5)");
      Request.tag := (label => PE.Prepare_To_Sleep, length => PE.Sleep_Request_Words,
                      protocol => 0, ipc => <>, reserved => 0);
      Request.words (PE.Request_Word) := Prepare_Id;
      Request.words (PE.State_Word) := PE.Sleep_State'Enum_Rep (PE.S5);
      Request.words (PE.Confirm_Word) := PE.Sleep_Confirmation;
      Tag := capCall (Firmware.Value, Request, Deadline_After (PE.Prepare_Budget_Milliseconds));
      if Ending_Of (Tag) = Call_Answered and then Tag.label = PE.Prepare_To_Sleep
        and then PE.Valid_Prepare_Status (Request.words (PE.Prepare_Status_Word))
      then
         CuBit.Log.Info ("power: prepare to sleep " &
                         PE.Name (PE.Prepare_Status'Enum_Val (Request.words (PE.Prepare_Status_Word))) &
                         " (detail " & Image (Request.words (PE.Detail_Word)) & ", SLP_TYPa " &
                         Image (PE.Type_A_Of (Request.words (PE.Sleep_Types_Word))) & ", SLP_TYPb " &
                         Image (PE.Type_B_Of (Request.words (PE.Sleep_Types_Word))) & ")");
      else
         CuBit.Log.Warning ("power: acpi.svc did not answer Prepare_To_Sleep (" &
                            (case Ending_Of (Tag) is
                               when Call_Answered => "label " & Image (Unsigned_64 (Tag.label)),
                               when Call_Ended => "ended",
                               when Call_Timed_Out => "timed out",
                               when Call_Revoked => "revoked",
                               when Call_Not_Delivered => "not delivered") & "); stopping anyway");
      end if;
   end Prepare;

   --  After procmgr's stop: platform reset (Restart), acpi.svc S5 (Power_Off),
   --  or power.svc halts.
   procedure Final_Step is
      Request : Message := NULL_MESSAGE;
      Tag     : MessageTag;
   begin
      if Asked = PR.Restart then
         State := PD.Final;
         Current_Stage := PR.Stage_Final_Power;
         CuBit.Log.Info ("power: requesting platform reset via Platform_Power (FADT reset register)");
         CuBit.Log.Flush;
         declare
            Res : constant CuBit.Handles.Power.Outcome :=
              CuBit.Handles.Power.Enter_State (Startup.Power, CuBit.Handles.Power.ABI.Reset);
         begin
            if Res.Answered then
               Halt ("platform reset refused: " & CuBit.Handles.Power.ABI.Refusal'Image (Res.Why));
            else
               Halt ("platform reset failed: Platform_Power handle unavailable");
            end if;
         end;
         return;
      end if;
      if not PD.Needs_Firmware (Asked, Firmware.Present) then
         Halt (if Asked = PR.Halt then "halt was asked for" else "no acpi-power endpoint");
         return;
      end if;
      State := PD.Final;
      Current_Stage := PR.Stage_Final_Power;
      CuBit.Log.Info ("power: asking acpi.svc to enter S5");
      --  Routed lines reach serial through logstore (ABI-002): hand them
      --  over before the machine goes off (the kernel drains only its own
      --  console before S5, LOG-009).
      CuBit.Log.Flush;
      Request.tag := (label => PE.Enter_Sleep_State, length => PE.Sleep_Request_Words,
                      protocol => 0, ipc => <>, reserved => 0);
      Request.words (PE.Request_Word) := Enter_Id;
      Request.words (PE.State_Word) := PE.Sleep_State'Enum_Rep (PE.S5);
      Request.words (PE.Confirm_Word) := PE.Sleep_Confirmation;
      Tag := capCall (Firmware.Value, Request, Deadline_After (PE.Enter_Budget_Milliseconds));
      --  Reaching here means the machine did not go off.
      if Ending_Of (Tag) = Call_Answered and then Tag.label = PE.Enter_Sleep_State
        and then PE.Valid_Enter_Status (Request.words (PE.Enter_Status_Word))
      then
         Halt ("acpi.svc could not enter S5: " &
               PE.Name (PE.Enter_Status'Enum_Val (Request.words (PE.Enter_Status_Word))) &
               " detail " & Image (Request.words (PE.Detail_Word)));
      else
         Halt ("acpi.svc did not answer Enter_Sleep_State (" &
               (case Ending_Of (Tag) is
                  when Call_Answered => "label " & Image (Unsigned_64 (Tag.label)),
                  when Call_Ended => "ended",
                  when Call_Timed_Out => "timed out",
                  when Call_Revoked => "revoked",
                  when Call_Not_Delivered => "not delivered") & ")");
      end if;
   end Final_Step;

   procedure Handle_Button_Events is
      package PW renames Power_Workers;
   begin
      if PW.Button_Failed_Flag then
         CuBit.Barriers.Read_Barrier;
         declare
            Failed_Label : constant Unsigned_64 := PW.Button_Failed_Label;
            Failed_Code  : constant Unsigned_64 := PW.Button_Failed_Code;
         begin
            CuBit.Barriers.Full_Barrier;
            PW.Button_Failed_Flag := False;
            CuBit.Log.Warning ("power: acpi.svc did not take the power-button watch (label " &
                               Image (Failed_Label) & ", status " &
                               Image (Failed_Code) & "); the button is not watched");
         end;
      end if;
      if PW.Button_Retry_Flag then
         CuBit.Barriers.Read_Barrier;
         declare
            Retry_Count : constant Unsigned_64 := PW.Button_Retry_Count;
         begin
            CuBit.Barriers.Full_Barrier;
            PW.Button_Retry_Flag := False;
            CuBit.Log.Warning ("power: acpi.svc could not keep the power-button watch (WATCH_UNAVAILABLE," &
                               Unsigned_64'Image (Retry_Count) & " in a row); watching again in" &
                               Unsigned_64'Image (PE.Watch_Retry_Milliseconds) & " ms");
         end;
      end if;
      if PW.Button_Status_Flag then
         CuBit.Barriers.Read_Barrier;
         declare
            Status_Val : constant PE.Watch_Status := PW.Button_Status_Value;
         begin
            CuBit.Barriers.Full_Barrier;
            PW.Button_Status_Flag := False;
            CuBit.Log.Info ("power: button watch " & PE.Name (Status_Val));
         end;
      end if;
      if PW.Button_Pressed_Flag then
         CuBit.Barriers.Read_Barrier;
         declare
            Event_Source : constant Unsigned_64 := PW.Button_Event_Source;
            Event_Count  : constant Unsigned_64 := PW.Button_Event_Count;
         begin
            CuBit.Barriers.Full_Barrier;
            PW.Button_Pressed_Flag := False;
            CuBit.Log.Info
              ("power: power button pressed (" &
               (if PE.Valid_Source (Event_Source)
                then PE.Name (PE.To_Source (Event_Source)) else "UNKNOWN") &
               ", count " & Image (Event_Count) & ")");
            if PD.Press_Starts (State, Policy) then
               Begin_Stop (PD.Press_Action (Policy), PR.Power_Button);
            elsif Policy = PD.Ignore then
               CuBit.Log.Info ("power: the button policy is Ignore");
            end if;
         end;
      end if;
   end Handle_Button_Events;

   procedure Handle_Stop_Result is
      package PW renames Power_Workers;
      Ready  : Boolean;
      Apps   : Boolean;
      OK     : Boolean;
      M      : Message;
      Ending : Unsigned_64;
      Label  : Unsigned_32;
   begin
      PW.Take_Stop_Result (Ready, Apps, OK, M, Ending);
      if not Ready then
         return;
      end if;
      Label := (if Apps then STP.Stop_Apps_Operation else STP.Stop_Operation);
      if OK and then M.tag.label = Label
        and then M.words (STP.Result_Word) = STP.Stop_Result'Enum_Rep (STP.Stopped)
        and then Apps
      then
         CuBit.Log.Info ("power: procmgr stopped the apps");
         Prepare;
         Current_Stage := PR.Stage_Stopping_Services;
         if not Submit_Stop (STP.Stop_Operation, Stop_Id, Apps => False) then
            Halt ("the rest of the stop could not be submitted to procmgr");
         end if;
      elsif OK and then M.tag.label = Label
        and then M.words (STP.Result_Word) = STP.Stop_Result'Enum_Rep (STP.Stopped)
      then
         CuBit.Log.Info
           ("power: procmgr stopped the system:" &
            Natural'Image (STP.Field_Of (M.words (STP.Processes_Word), 0)) & " clean," &
            Natural'Image (STP.Field_Of (M.words (STP.Processes_Word), 1)) & " failing," &
            Natural'Image (STP.Field_Of (M.words (STP.Processes_Word), 2)) & " forced," &
            Natural'Image (STP.Field_Of (M.words (STP.Processes_Word), 3)) & " not ended");
         Final_Step;
      elsif OK and then M.tag.label = Label and then Apps
        and then M.words (STP.Result_Word) in STP.Stop_Result'Enum_Rep (STP.Not_Approved)
                                            .. STP.Stop_Result'Enum_Rep (STP.Unanswerable)
      then
         --  Refused at once: nothing was stopped.
         State := PD.Idle;
         Current_Stage := PR.Stage_Idle;
         Stop_Started_Ms := 0;
         CuBit.Log.Error ("power: procmgr refused the stop: " &
                          STP.Name (STP.Stop_Result'Enum_Val (M.words (STP.Result_Word))) &
                          "; nothing was stopped");
      else
         --  Ended unanswered: procmgr may have stopped some of the system.
         --  Never power off on an unknown stop.
         Halt ("procmgr did not report the stop (result " & Image (M.words (STP.Result_Word)) &
               ", status " & Image (Ending) & ")");
      end if;
   end Handle_Stop_Result;

   procedure Apply_CPU_Profile_Quiet (Profile : CP.CPU_Profile; Reason : String) is
      Outcome : constant CuBit.Handles.Power.Profile_Outcome :=
        CuBit.Handles.Power.Set_CPU_Profile (Startup.Power, Profile);
   begin
      if Outcome.Answered and then Outcome.Status = CP.ABI.Applied then
         Applied_Profile := Profile;
         CuBit.Log.Info ("power: CPU profile -> " & CP.ABI.Profile_Name (Profile) & " (" & Reason & ")");
      end if;
   end Apply_CPU_Profile_Quiet;

   procedure Load_Persisted_Policy (Apply_Now : Boolean) is
      Prof_Read : constant Startup.Settings.Power_Profile.Reading :=
        Startup.Settings.Power_Profile.Read;
      En_Read   : constant Startup.Settings.Power_Protection_Enabled.Reading :=
        Startup.Settings.Power_Protection_Enabled.Read;
      Low_Read  : constant Startup.Settings.Power_Protection_Low_Percent.Reading :=
        Startup.Settings.Power_Protection_Low_Percent.Read;
      Auto_Read : constant Startup.Settings.Power_Protection_Auto_Efficiency.Reading :=
        Startup.Settings.Power_Protection_Auto_Efficiency.Read;
      Eff_Read  : constant Startup.Settings.Power_Protection_Efficiency_Percent.Reading :=
        Startup.Settings.Power_Protection_Efficiency_Percent.Read;
      Rest_Read : constant Startup.Settings.Power_Protection_Restore_Percent.Reading :=
        Startup.Settings.Power_Protection_Restore_Percent.Read;
   begin
      if Prof_Read.Kind = CuBit.Settings.Present then
         Preferred_Profile := PPP.Parse_Profile (CuBit.Settings.Image (Prof_Read.Item), CP.ABI.Balanced);
      else
         Preferred_Profile := CP.ABI.Balanced;
      end if;
      Protection :=
        (Enabled =>
           (if En_Read.Kind = CuBit.Settings.Present
            then PPP.Parse_Boolean (CuBit.Settings.Image (En_Read.Item), False)
            else False),
         Low_Percent =>
           (if Low_Read.Kind = CuBit.Settings.Present
            then PPP.Parse_Threshold (CuBit.Settings.Image (Low_Read.Item), PPP.Default_Low_Percent)
            else PPP.Default_Low_Percent),
         Auto_Efficiency_On_Battery =>
           (if Auto_Read.Kind = CuBit.Settings.Present
            then PPP.Parse_Boolean (CuBit.Settings.Image (Auto_Read.Item), True)
            else True),
         Efficiency_Percent =>
           (if Eff_Read.Kind = CuBit.Settings.Present
            then PPP.Parse_Charge_Percent
                   (CuBit.Settings.Image (Eff_Read.Item), PPP.Default_Efficiency_Percent)
            else PPP.Default_Efficiency_Percent),
         Restore_Percent =>
           (if Rest_Read.Kind = CuBit.Settings.Present
            then PPP.Parse_Charge_Percent
                   (CuBit.Settings.Image (Rest_Read.Item), PPP.Default_Restore_Percent)
            else PPP.Default_Restore_Percent));
      CuBit.Log.Info
        ("power: policy loaded preferred=" & CP.ABI.Profile_Name (Preferred_Profile) &
         " auto-eff=" & (if Protection.Auto_Efficiency_On_Battery
                         then "on (eff<=" & Image (Unsigned_64 (Protection.Efficiency_Percent)) &
                              "% restore>=" & Image (Unsigned_64 (Protection.Restore_Percent)) & "%)"
                         else "off") &
         " low-shutdown=" & (if Protection.Enabled then "on (" &
           Image (Unsigned_64 (Protection.Low_Percent)) & "%)" else "off"));
      if Apply_Now and then Power_Source_Service.Current_Generation = PS.No_Generation then
         Apply_CPU_Profile_Quiet (Preferred_Profile, "config");
      end if;
   end Load_Persisted_Policy;

   procedure Evaluate_Protection is
      Gen     : constant PS.Generation := Power_Source_Service.Current_Generation;
      Summary : constant PS.Summary := Power_Source_Service.Current_Summary;
      Verdict : PPP.Policy_Verdict;
   begin
      if Gen = Last_Source_Gen then
         return;
      end if;
      Last_Source_Gen := Gen;
      --  A manual CPU profile override sticks while on the same power supply
      --  (e.g., user explicitly picked Performance on battery), and clears
      --  automatically when plugging in or unplugging.
      if Manual_Override_Active and then Summary.Runs_On /= Manual_Override_Supply then
         Manual_Override_Active := False;
      end if;
      Verdict := PPP.Evaluate (Protection, Preferred_Profile, Summary);
      if not Manual_Override_Active and then Verdict.Desired_Profile /= Applied_Profile then
         Apply_CPU_Profile_Quiet
           (Verdict.Desired_Profile,
            (case Verdict.Reason is
               when PPP.Low_Battery_Efficiency => "low battery threshold",
               when PPP.Charging_To_Restore    => "charging to restore threshold",
               when PPP.Preferred              => "preferred profile restored"));
      end if;
      if Verdict.Trigger_Shutdown and then State = PD.Idle and then Registered then
         CuBit.Log.Warning ("power: battery critical; starting graceful power-off");
         Begin_Stop (PR.Power_Off, PR.Power_Button);
      end if;
   end Evaluate_Protection;

   procedure Serve_CPU_Power (From : Process_ID; Request : Message) is
      Answer      : Message := NULL_MESSAGE;
      Can_Control : constant Boolean :=
        FCP.Badge_Matches_Level (Request.authorityTag, F.Auth_Client);
   begin
      if Request.tag.label = CP.Set_Profile_Label then
         declare
            Status  : CP.Reply_Status := CP.Malformed;
            Profile : CP.CPU_Profile;
            Outcome : CuBit.Handles.Power.Profile_Outcome;
         begin
            Answer.tag := (label => CP.Set_Profile_Label, length => CP.Set_Reply_Words,
                           protocol => 0, ipc => <>, reserved => 0);
            Answer.words (CP.Reply_Request_Word) := Request.words (CP.Request_Word);
            if not Can_Control then
               Status := CP.Not_Approved;
            elsif Request.tag.length /= CP.Set_Request_Words
              or else Request.words (CP.Request_Word) = 0
              or else not CP.ABI.Is_Profile_Word (Request.words (CP.Profile_Word))
            then
               Status := CP.Malformed;
            else
               Profile := CP.ABI.To_Profile (Request.words (CP.Profile_Word));
               Outcome := CuBit.Handles.Power.Set_CPU_Profile (Startup.Power, Profile);
               if Outcome.Answered then
                  Status := CP.From_Kernel_Status (Outcome.Status);
                  if Status = CP.Applied then
                     Preferred_Profile      := Profile;
                     Applied_Profile        := Profile;
                     Manual_Override_Active := True;
                     Manual_Override_Supply := Power_Source_Service.Current_Summary.Runs_On;
                  end if;
                  CuBit.Log.Info ("power: CPU profile " & CP.ABI.Profile_Name (Profile) &
                                  " -> " & CP.Status_Name (Status));
               else
                  Status := CP.Unavailable;
                  CuBit.Log.Warning ("power: kernel did not answer Set_CPU_Profile");
               end if;
            end if;
            Answer.words (CP.Reply_Status_Word) := CP.Encode_Reply_Status (Status);
            RT.Send_Reply (From, Answer);
         end;
      elsif Request.tag.label = CP.Reload_Policy_Label then
         declare
            Status : CP.Reply_Status := CP.Applied;
         begin
            Answer.tag := (label => CP.Reload_Policy_Label, length => CP.Reload_Reply_Words,
                           protocol => 0, ipc => <>, reserved => 0);
            Answer.words (CP.Reply_Request_Word) := Request.words (CP.Request_Word);
            if not Can_Control then
               Status := CP.Not_Approved;
            elsif Request.tag.length /= CP.Reload_Request_Words
              or else Request.words (CP.Request_Word) = 0
            then
               Status := CP.Malformed;
            else
               Load_Persisted_Policy (Apply_Now => True);
               Manual_Override_Active := False;
               Last_Source_Gen := PS.No_Generation;
               Evaluate_Protection;
            end if;
            Answer.words (CP.Reply_Status_Word) := CP.Encode_Reply_Status (Status);
            RT.Send_Reply (From, Answer);
         end;
      elsif Request.tag.label = CP.Get_Performance_Label then
         declare
            Outcome : constant CuBit.Handles.Power.Performance_Outcome :=
              CuBit.Handles.Power.Get_CPU_Performance (Startup.Power);
            Info    : CP.CPU_Performance_Info;
         begin
            Answer.tag := (label => CP.Get_Performance_Label, length => CP.Get_Reply_Words,
                           protocol => 0, ipc => <>, reserved => 0);
            if Outcome.Answered then
               Info := Outcome.Info;
            end if;
            Answer.words (CP.ABI.Perf_Flags_Word)       := CP.ABI.Pack_Flags (Info);
            Answer.words (CP.ABI.Perf_Frequencies_Word) := CP.ABI.Pack_Frequencies (Info);
            Answer.words (CP.ABI.Perf_Caps_Word)        := CP.ABI.Pack_Capabilities (Info.Capabilities);
            Answer.words (CP.ABI.Perf_Request_Word)     := CP.ABI.Pack_Request (Info.Request, Info.Online_CPUs);
            RT.Send_Reply (From, Answer);
         end;
      end if;
   end Serve_CPU_Power;

   procedure Serve (From : Process_ID; Request : Message) is
      Answer  : Message := NULL_MESSAGE;
      Who     : constant PR.Requester := PR.Requester_Of (Request.authorityTag);
      Verdict : PR.Answer;
   begin
      if Request.tag.label = PR.Status_Label then
         declare
            Now_Ms  : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
            Elapsed : constant Unsigned_64 :=
              (if Stop_Started_Ms = 0 or else Now_Ms < Stop_Started_Ms then 0
               else Now_Ms - Stop_Started_Ms);
         begin
            Answer.tag := (label => PR.Status_Label, length => PR.Status_Reply_Words,
                           protocol => 0, ipc => <>, reserved => 0);
            Answer.words (PR.Status_Stage_Word)   := PR.Stop_Stage'Enum_Rep (Current_Stage);
            Answer.words (PR.Status_Action_Word)  := PR.Action'Enum_Rep (Asked);
            Answer.words (PR.Status_Elapsed_Word) := Elapsed;
            RT.Send_Reply (From, Answer);
         end;
         return;
      end if;
      Answer.tag := (label => Request.tag.label, length => PR.Reply_Words, protocol => 0, ipc => <>, reserved => 0);
      Answer.words (PR.Reply_Request_Word) := Request.words (PR.Request_Word);
      if Request.tag.label /= PR.Request_Label then
         Verdict := PR.Malformed;
      else
         Verdict := PD.Answer_For
           (State, Who, Registered, Unsigned_64 (Request.tag.length),
            Request.words (PR.Request_Word), Request.words (PR.Action_Word));
      end if;
      Answer.words (PR.Answer_Word) := PR.Answer'Enum_Rep (Verdict);
      RT.Send_Reply (From, Answer);
      if Verdict = PR.Accepted then
         Begin_Stop (PR.To_Action (Request.words (PR.Action_Word)), Who);
      else
         CuBit.Log.Warning ("power: request from " & PR.Name (Who) & " " & PR.Name (Verdict));
      end if;
   end Serve;

   procedure Init_Power (OK : out Boolean) is
      Waker_Outcome : CuBit.Handles.Notifications.ABI.Outcome;
      pragma Unreferenced (Waker_Outcome);
   begin
      Waker_Outcome := CuBit.Handles.Notifications.Mint_Thread_Waker
        (CuBit.Handles.Notifications.Self_Root_Badge, Grant => False, Result => Main_Waker);
      Power_Workers.Configure
        (Process_Manager,
         (if Firmware.Present then Firmware.Value else CuBit.Handles.No_Endpoint),
         Main_Waker);
      CuBit.Log.Info ("power: starting (button " &
                      (case Policy is when PD.Power_Off => "POWER_OFF", when PD.Halt => "HALT",
                                      when PD.Ignore => "IGNORE") &
                      (if Firmware.Present then ", acpi.svc power endpoint present"
                       else ", no acpi.svc power endpoint: a stop ends halted") & ")");
      OK := True;
   end Init_Power;

   procedure On_Power_Registered is
   begin
      Registered := True;
      Watch;
      --  Load persisted CPU profile and protection policy from config.svc.
      Load_Persisted_Policy (Apply_Now => True);
      --  The sources: acpi.svc's power-source watch and USB HID UPS watcher,
      --  started now (or when procmgr introduces acpi.svc); read when they answer.
      Power_Source_Service.Start (Startup.Acpi_Observer, Startup.Devmgr, Unsigned_64 (P.reading_age_ms));
      CuBit.Log.Info ("power: ready");
   end On_Power_Registered;

   procedure Tick_Power
     (Now  : F.Milliseconds;
      Done : in out Boolean)
   is
      pragma Unreferenced (Done);
   begin
      if State = PD.Idle then
         Power_Source_Service.Advance (Unsigned_64 (Now));
         Evaluate_Protection;
      end if;
      Handle_Button_Events;
      Handle_Stop_Result;
   end Tick_Power;

   procedure Before_Sleep_Power
     (Skip_Sleep  : out Boolean;
      From        : out Process_ID;
      Request     : out Message;
      Got_Request : out Boolean;
      Done        : in out Boolean)
   is
      pragma Unreferenced (Done);
   begin
      From        := No_Process;
      Request     := NULL_MESSAGE;
      Got_Request := False;
      Skip_Sleep  := Power_Workers.Has_Pending_Events;
   end Before_Sleep_Power;

   procedure Handle_Power_Request
     (From    : Process_ID;
      Request : Message;
      Done    : in out Boolean)
   is
      pragma Unreferenced (Done);
   begin
      if Power_Source_Service.Handles (Request.tag.label) then
         Power_Source_Service.Serve (From, Request);
         if State = PD.Idle then
            Evaluate_Protection;
         end if;
      elsif Request.tag.label in CP.Set_Profile_Label | CP.Get_Performance_Label | CP.Reload_Policy_Label then
         Serve_CPU_Power (From, Request);
      else
         Serve (From, Request);
      end if;
   end Handle_Power_Request;

   function Next_Power_Deadline (Now : F.Milliseconds) return F.Milliseconds is
      Now_Ms : constant Unsigned_64 := Unsigned_64 (Now);
      Due    : Unsigned_64 := Power_Source_Service.Next_Due;
   begin
      if State = PD.Stopping then
         declare
            Stop_Poll : constant Unsigned_64 :=
              (if Now_Ms > Unsigned_64'Last - 100 then Unsigned_64'Last else Now_Ms + 100);
         begin
            if Due = 0 or else Stop_Poll < Due then
               Due := Stop_Poll;
            end if;
         end;
      end if;
      if Due = 0 then
         return RT.Wait_Forever_Ms;
      end if;
      return F.Milliseconds (Unsigned_64'Min (Due, Unsigned_64 (RT.Wait_Forever_Ms)));
   end Next_Power_Deadline;

   procedure Quiesce_Power is
   begin
      Power_Source_Service.Stop;
      if RT.Stop_Requested then
         CuBit.Log.Info ("power: stop requested; exiting cleanly");
      end if;
   end Quiesce_Power;

   package Power_Service is new CuBit.Foundation.Service
     (Service_Role            => FAP.Provider_Power,
      Max_Carried_Handles     => 4,
      Enable_Main_Wake        => True,
      Use_Before_Request_Tick => True,
      Init                    => Init_Power,
      On_Registered           => On_Power_Registered,
      Handle_Request          => Handle_Power_Request,
      Tick                    => Tick_Power,
      Next_Deadline           => Next_Power_Deadline,
      Before_Sleep            => Before_Sleep_Power,
      Quiesce                 => Quiesce_Power);
begin
   Power_Service.Run (Startup.Registration);
end Main;
