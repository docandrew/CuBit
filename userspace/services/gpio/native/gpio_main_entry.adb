pragma Ada_2022;
with CuBit.Driver_Readiness;
with CuBit.Foundation.Runtime;
with CuBit.Handles.IPC;
with CuBit.Handles.Lines;
with CuBit.Process_IDs;
with GPIO_Community_Park;
with GPIO_Controller_Resources;
with GPIO_IRQ_Sweep;
with GPIO_IRQ_Turn;
with GPIO_Loop_Time;
with GPIO_Mapping_Policy;
with GPIO_Native_Clock;
with GPIO_Native_Communities;
with GPIO_Native_Driver;
with GPIO_Native_Launch;
with GPIO_Native_Log;
with GPIO_Native_Policy;
with GPIO_Native_Pump;
with GPIO_Native_Resources;
with GPIO_Pad_Diagnostics;
with GPIO_Startup_Readiness;
with Intel_ADLN_GPIO;
with Intel_GPIO_IRQ;
with Interrupt_Line_ABI;
with Launch_Configuration;
with Startup;

package body GPIO_Main_Entry is
   package M renames CuBit.Messages;
   package PID renames CuBit.Process_IDs;
   package I renames Intel_GPIO_IRQ;
   package G renames Intel_ADLN_GPIO;
   package Time renames GPIO_Loop_Time;
   package Resources renames GPIO_Native_Resources;
   package Mapping renames GPIO_Mapping_Policy;
   package RT renames CuBit.Foundation.Runtime;
   package LA renames Interrupt_Line_ABI;
   package Readiness renames GPIO_Startup_Readiness;

   Raw : constant GPIO_Native_Policy.Settings := GPIO_Native_Policy.Value;

   use type Interfaces.Unsigned_64, M.MessageTag;
   use type I.Tick, Resources.Outcome, Mapping.Address;
   use type GPIO_Native_Communities.Resource_Count;
   use type CuBit.Foundation.Milliseconds;

   package Parking is new GPIO_Community_Park
     (GPIO_Native_Communities.Ready, GPIO_Native_Communities.Admit_Pin,
      GPIO_Native_Clock.Read, GPIO_Native_Communities.Read, GPIO_Native_Communities.Write);
   Parking_State : Parking.State;
   use type Parking.Phase;

   function Startup_Parked return Boolean is
     (Parking.Observe (Parking_State).At_Phase = Parking.Ready);

   package Driver is new GPIO_Native_Driver
     (GPIO_Controller_Resources.Pin_Limit (Raw.capacity), I.Limit (Raw.operation_budget),
      Startup.Ready, Startup_Parked);

   package Log is new GPIO_Native_Log (Startup.Logstore);

   package Native is new GPIO_Native_Pump
     (Driver, Positive (Raw.work.events), Positive (Raw.work.requests), Positive (Raw.work.steps),
      I.Tick (Raw.timing.admission), I.Tick (Raw.timing.cleanup));

   use type Driver.Admin.Phase;
   State : Driver.Admin.State;
   use type Driver.Registry.Channel_ID;
   Frame : Native.Pump.Turn_Report;

   Resource_Report : Resources.Report;
   Launch_Report   : GPIO_Native_Launch.Report;
   use type GPIO_Native_Launch.Outcome;

   --  Dedicated process-local MMIO arena, separate from the image/heap convention.
   --  Kernel Map rejects existing mappings; each attempted span stays reserved
   --  locally even on failure. No physical address is selected here.
   Register_VA_First : constant Mapping.Address := 16#6000_0000_0000#;
   Resource_Count    : constant Mapping.Address :=
     Mapping.Address (G.Memory_Resource_Ordinal'Last) + 1;
   Register_VA_Bytes : constant Mapping.Address :=
     Resource_Count * Mapping.Maximum_Map_Pages * Mapping.Page_Bytes;
   Register_VA_Limit : constant Mapping.Address := Register_VA_First + Register_VA_Bytes;

   Readiness_State : Readiness.State;
   use type Readiness.Choice, CuBit.Handles.ABI.Kind;

   Stop_Latched, IRQ_Failure_Noted, Probe_Succeeded : Boolean := False;
   Hold_Resources : Boolean := False;
   Parent_Present : Boolean := False;
   Parent_Vector  : LA.Line_Vector := LA.First_Vector;

   package Sweep is new GPIO_IRQ_Sweep
     (Driver.Registry, Native.Hold_Requests, Native.Requests_Held);
   Sweep_State : Sweep.State;
   use type Sweep.Phase;

   procedure IRQ_Clock (Sample : out Interfaces.Unsigned_64; Available : out Boolean) is
      Value : I.Tick;
   begin
      GPIO_Native_Clock.Read (Value, Available);
      Sample := Interfaces.Unsigned_64 (Value);
   end IRQ_Clock;

   procedure IRQ_Start (Deadline : Interfaces.Unsigned_64; Started : out Boolean) is
   begin
      Sweep.Start (Sweep_State, I.Tick (Deadline), Started);
   end IRQ_Start;

   procedure IRQ_Advance is
   begin
      Native.Step_Turn (State, Frame);
      Sweep.Advance (Sweep_State);
   end IRQ_Advance;

   procedure IRQ_Inspect (Clear, Uncertain : out Boolean) is
   begin
      Clear     := Sweep.Current (Sweep_State) = Sweep.Source_Clear;
      Uncertain := Sweep.Current (Sweep_State) = Sweep.Uncertain;
   end IRQ_Inspect;

   procedure IRQ_ACK (Acknowledged : out Boolean) is
   begin
      Acknowledged := False;
      if Parent_Present and then Parent_Authority.Present then
         Acknowledged :=
           CuBit.Handles.Lines.Acknowledge (Parent_Authority.Value, Parent_Vector).Accepted;
      end if;
      Sweep.Finish (Sweep_State, Acknowledged);
   end IRQ_ACK;

   package IRQ is new GPIO_IRQ_Turn
     (IRQ_Clock, IRQ_Start, IRQ_Advance, IRQ_Inspect, IRQ_ACK,
      Time.Duration (Raw.timing.sweep), Time.Duration (Raw.timing.progress));
   IRQ_State : IRQ.State;
   use type IRQ.Phase;

   Caps : constant Resources.Authorities :=
     [Startup.Community0, Startup.Community1, Startup.Community4, Startup.Community5];

   package Pad_Diagnostics is new GPIO_Pad_Diagnostics (GPIO_Native_Communities.Read);
   Diagnostic_Plan      : G.Plan_Result;
   Diagnostic_Armed, Diagnostic_Wait_Done : Boolean := False;
   Diagnostic_Due, Diagnostic_Until : I.Tick := 0;
   use type G.Outcome, G.Plan_Result, Driver.Controller.Pin_ID, Driver.Controller.Engine.Phase;

   procedure Snapshot_Pad (Stage : String) is
      C      : constant Driver.Controller.Summary := Driver.Controller.Observe;
      Values : Pad_Diagnostics.Snapshot;
   begin
      if Diagnostic_Plan.Status /= G.Ready or else C.Active /= Driver.Controller.No_Pin or else
         C.Faulted or else Stop_Latched or else Hold_Resources
      then
         return;
      end if;
      Pad_Diagnostics.Capture (Diagnostic_Plan, True, Values);
      --  Copy all four reads before any logger IPC. These are observations,
      --  never ownership/configuration acceptance and never W1C/enable writes.
      Log.Pad_Detail
        ("pad-snapshot stage=" & Stage & " pad=" & Diagnostic_Plan.Selected.Pad'Image &
         " pin=209 resource=" & Diagnostic_Plan.Selected.Resource'Image &
         Log.Hex ("bit-mask", Interfaces.Unsigned_64 (Diagnostic_Plan.Selected.Interrupt_Mask)));
      for K in Pad_Diagnostics.Register_Kind loop
         Log.Pad_Detail
           ("pad-snapshot " & K'Image &
            " attempted=" & Values (K).Attempted'Image &
            " status=" & Values (K).Status'Image &
            Log.Hex ("raw", Interfaces.Unsigned_64 (Values (K).Value)));
      end loop;
   end Snapshot_Pad;

   procedure Observe_Diagnostic_Arm is
      C         : constant Driver.Controller.Summary := Driver.Controller.Observe;
      Sample    : I.Tick;
      Available : Boolean;
   begin
      if Diagnostic_Plan.Status /= G.Ready or else Diagnostic_Wait_Done or else
         C.Faulted or else Stop_Latched or else Hold_Resources
      then
         return;
      end if;
      if not Diagnostic_Armed and then C.Active = Driver.Controller.No_Pin then
         for Pin in Driver.Controller.Pin_ID range 1 .. Driver.Controller.Pin_ID (C.Registered) loop
            declare
               P : constant Driver.Controller.Pin_Observation := Driver.Controller.Observe_Pin (Pin);
            begin
               if P.Present and then P.Plan = Diagnostic_Plan and then
                  P.Report.At_Phase in Driver.Controller.Engine.Listening
                                    | Driver.Controller.Engine.Event_Ready
               then
                  Diagnostic_Armed := True;
                  Snapshot_Pad ("first-arm");
                  GPIO_Native_Clock.Read (Sample, Available);
                  if Available and then Sample < Time.Finite_Time'Last then
                     --  GPIO native ticks and ABI wait deadlines are milliseconds.
                     Diagnostic_Due   := Time.After (Sample, 250);
                     Diagnostic_Until := Time.After (Sample, 1_000);
                  else
                     Diagnostic_Wait_Done := True;
                  end if;
                  exit;
               end if;
            end;
         end loop;
      elsif Diagnostic_Armed then
         GPIO_Native_Clock.Read (Sample, Available);
         if not Available or else Sample >= Diagnostic_Until then
            Diagnostic_Wait_Done := True;
         elsif Sample >= Diagnostic_Due and then C.Active = Driver.Controller.No_Pin then
            Diagnostic_Wait_Done := True;
            Snapshot_Pad ("first-arm+250ms");
         end if;
      end if;
   end Observe_Diagnostic_Arm;

   procedure Report_Runtime_Fault is
      --  Copy every observation before logging or stop handling. None of these
      --  accessors samples a clock, touches MMIO, retries an operation or drops
      --  retained authority. A pin ID is an internal slot, never client authority.
      C     : constant Driver.Controller.Summary := Driver.Controller.Observe;
      R     : constant Driver.Registry.Summary := Driver.Registry.Observe;
      A     : constant Driver.Admin.Report := Driver.Admin.Observe (State);
      Q     : constant IRQ.Report := IRQ.Observe (IRQ_State);
      Clock : constant GPIO_Native_Clock.Outcome := GPIO_Native_Clock.Last_Outcome;
      Pin   : constant Driver.Controller.Pin_ID :=
        (if C.Last_Fault /= Driver.Controller.No_Pin then C.Last_Fault
         elsif A.Binding_ID /= Driver.Registry.No_Channel then Driver.Controller.Pin_ID (A.Binding_ID)
         else C.Active);
      P     : constant Driver.Controller.Pin_Observation := Driver.Controller.Observe_Pin (Pin);
   begin
      Log.Runtime_Detail
        ("controller fault=" & C.Faulted'Image & " active=" & C.Active'Image &
         " last-fault=" & C.Last_Fault'Image & " clock=" & Clock'Image);
      Log.Runtime_Detail
        ("registry registered=" & R.Registered'Image & " bound=" & R.Bound'Image &
         " unresolved=" & R.Unresolved'Image & " layout=" & R.Layout_Changed'Image);
      Log.Runtime_Detail
        ("admin phase=" & A.At_Phase'Image & " status=" & A.Last_Status'Image &
         " binding=" & A.Binding_ID'Image & " receipt=" & A.Receipt_Owned'Image &
         " reply=" & A.Reply_Owned'Image);
      Log.Runtime_Detail
        ("loop irq=" & Q.At_Phase'Image & " reason=" & Q.Reason'Image);
      if P.Present then
         Log.Runtime_Detail
           ("pin slot=" & Pin'Image & " pad=" & P.Plan.Selected.Pad'Image &
            " resource=" & P.Plan.Selected.Resource'Image &
            " phase=" & P.Report.At_Phase'Image &
            " failed-at=" & P.Report.Failed_At'Image & " reason=" & P.Report.Reason'Image);
         Log.Runtime_Detail
           ("access attempted=" & P.Report.Access_Attempted'Image &
            " write=" & P.Report.Was_Write'Image &
            " read-id=" & P.Report.Last_Read'Image &
            " write-id=" & P.Report.Last_Write'Image &
            " status=" & P.Report.Last_Status'Image);
         Log.Runtime_Detail
           ("effects possible=" & P.Report.Effects_Possible'Image &
            " may-be-enabled=" & P.Report.Pin_May_Be_Enabled'Image &
            Log.Hex ("last-value", Interfaces.Unsigned_64 (P.Report.Last_Value)));
      else
         Log.Runtime_Detail ("pin slot=" & Pin'Image & " observation=absent");
      end if;
   end Report_Runtime_Fault;

   procedure Request_Stop is
      Sample    : I.Tick;
      Available : Boolean;
      Limit     : I.Tick := 0;
   begin
      if Stop_Latched then
         return;
      end if;
      Stop_Latched := True;
      GPIO_Native_Clock.Read (Sample, Available);
      if Available then
         Limit := Time.After (Sample, I.Tick (Raw.timing.cleanup));
      end if;
      Driver.Registry.Request_Stop (Limit);
      Driver.Admin.Request_Stop (State);
   end Request_Stop;

   procedure Report_Once (Ready : Boolean; Acknowledged : out Boolean) is
      Message          : M.Message := M.NULL_MESSAGE;
      Reply            : M.MessageTag;
      Sample           : I.Tick;
      Available, Queued : Boolean;
      Selected         : Readiness.Choice;
   begin
      Acknowledged := False;
      if Readiness.Attempted (Readiness_State) then
         return;
      end if;
      GPIO_Native_Clock.Read (Sample, Available);
      Readiness.Decide
        (Readiness_State,
         (Community_Parked     => Startup_Parked,
          Registry_Operational => Driver.Registry.Observe.Operational,
          Role_Registered      => Ready,
          Admission_Clean      =>
            Driver.Admin.Quiescent (State) and then not Driver.Admin.Observe (State).Stopping,
          Not_Stopping         =>
            not Driver.Registry.Observe.Stopping and then not Stop_Latched,
          Clock_Available      => Available),
         Selected);
      if Selected = Readiness.No_Report then
         return;
      end if;
      if not Available then
         Message.tag.label := CuBit.Driver_Readiness.Not_Present_Label;
         Queued := CuBit.Handles.IPC."="
           (CuBit.Handles.IPC.Send_One_Way (Startup.Ready, Message, Timeout => 20),
            CuBit.Handles.IPC.Taken);
         Log.Stage
           (Log.Readiness, False,
            (if Queued then "decline-queued-no-clock" else "decline-refused-no-clock"));
         return;
      end if;
      Message.tag.label :=
        (if Selected = Readiness.Report_Ready then CuBit.Driver_Readiness.Ready_Label
         else CuBit.Driver_Readiness.Not_Present_Label);
      Reply := M.capSend
        (Startup.Ready, Message,
         Interfaces.Unsigned_64 (Time.After (Sample, I.Tick (Raw.timing.readiness))));
      Acknowledged := Selected = Readiness.Report_Ready and then Reply = M.NULL_TAG;
      Log.Stage
        (Log.Readiness, Acknowledged,
         (if Reply = M.NULL_TAG then
            (if Selected = Readiness.Report_Ready then "acknowledged-parent-irq" else "declined")
          else "report-refused"));
   end Report_Once;

   procedure Configure_Parent (Ready : out Boolean) is
      Configured : Boolean;
      Reason     : String (1 .. 32) := [others => ' '];
      Last       : Natural := 0;
      procedure Why (Text : String) is
      begin
         Reason (1 .. Text'Length) := Text;
         Last := Text'Length;
      end Why;
   begin
      Ready := True;
      if not Launch_Configuration.Valid_Parent_Line (Launch_Report.Parent) then
         Ready := False;
         Why ("invalid-description");
      elsif not Launch_Report.Parent.Present then
         if Parent_Authority.Present then
            Ready := False;
            Why ("unexpected-authority");
         else
            Ready := False;
            Why ("parent-line-required");
         end if;
      elsif not Parent_Authority.Present then
         Ready := False;
         Why ("missing-authority");
      else
         declare
            D : constant CuBit.Handles.IPC.Description :=
              CuBit.Handles.IPC.Describe (Parent_Authority.Value);
         begin
            if D.Current and then D.Kind = CuBit.Handles.ABI.Interrupt and then D.Held.Read and then
               D.Object = Interfaces.Unsigned_64 (Launch_Report.Parent.Vector) and then
               D.Parameter = 1
            then
               Parent_Vector  := LA.Line_Vector (Launch_Report.Parent.Vector);
               Parent_Present := True;
               Why ("validated");
            else
               Ready := False;
               Why ("authority-mismatch");
            end if;
         end;
      end if;
      Native.Configure_Parent (Parent_Present, Configured);
      if not Configured then
         Ready := False;
         Why ("configuration-repeated");
      end if;
      if Parent_Present and then Configured then
         --  Release any parent delivery that preceded registration. Startup
         --  parking and the sealed registry establish the initial quiet source;
         --  CuBit.Foundation.Driver opens the IRQ receiver right after probe.
         IRQ.Note (IRQ_State, True);
         for N in 1 .. Positive (Raw.work.steps) loop
            IRQ.Turn (IRQ_State);
            exit when IRQ.Observe (IRQ_State).At_Phase in IRQ.Idle | IRQ.Faulted;
         end loop;
         Ready := IRQ.Observe (IRQ_State).At_Phase = IRQ.Idle;
         if not Ready then
            Why ("initial-ack-unconfirmed");
         end if;
      end if;
      Log.Parent_Line
        (Parent_Present and then Ready, Natural (Launch_Report.Parent.Vector), Reason (1 .. Last));
   end Configure_Parent;

   procedure Startup_Queues is
      Evt       : CuBit.Control_Events.Event;
      Caller    : M.Process_ID;
      Request   : M.Message;
      Found     : Boolean;
      Ignored_D : Boolean := False;
   begin
      for N in 1 .. Positive (Raw.work.events) loop
         RT.Next_Control_Event (Evt, Found);
         exit when not Found;
         On_Event (Evt, Ignored_D);
      end loop;
      for N in 1 .. Positive (Raw.work.requests) loop
         RT.Poll_Request (Caller, Request, Found);
         exit when not Found;
         Handle_Request (Caller, Request, Ignored_D);
         RT.Drain_Carried_Handles (Caller, 4);
      end loop;
      if Driver.Registry.Observe.Stopping
        or else Driver.Admin.Observe (State).At_Phase = Driver.Admin.Quarantined
        or else RT.Stop_Requested
      then
         Parking.Request_Stop (Parking_State);
      end if;
   end Startup_Queues;

   procedure Probe_And_Init
     (Present   : out Boolean;
      IRQ       : out CuBit.Handles.Interrupt;
      IRQ_Count : out Positive)
   is
      Now, Startup_Deadline : I.Tick;
      Clock_OK, Accepted, Resources_OK : Boolean;
      Urgency_OK : Boolean := False;
   begin
      Present   := False;
      IRQ       := CuBit.Handles.No_Interrupt;
      IRQ_Count := 1;

      declare
         Launcher : constant CuBit.Handles.IPC.Description :=
           CuBit.Handles.IPC.Describe (Startup.Ready);
      begin
         if not Launcher.Current or else Launcher.Kind /= CuBit.Handles.ABI.Endpoint or else
            not Launcher.Held.Read or else
            not PID.Is_Process (PID.From_Word (Launcher.Object))
         then
            Log.Stage (Log.Identify, False, "launcher-lifetime-refused");
            return;
         end if;
      end;

      GPIO_Native_Launch.Validate (Caps, Launch_Report);
      if Launch_Report.Status /= GPIO_Native_Launch.Validated then
         Log.Stage
           (Log.Identify, False, "launch-" & Launch_Report.Status'Image,
            " resource=" & Launch_Report.At_Resource'Image);
         return;
      end if;

      if Startup.Urgency.Present then
         RT.Reserve_Realtime
           (Period_Us => 4_000,
            Budget_Us => 250,
            Authority => Startup.Urgency.Value,
            OK        => Urgency_OK);
      end if;
      Log.Stage
        (Log.Identify, True, G.Target_HID,
         " mode=irq-or-polled urgency=" & (if Urgency_OK then "realtime" else "none"));

      GPIO_Native_Clock.Read (Now, Clock_OK);
      if not Clock_OK then
         Log.Stage (Log.Resources, False, "clock-unavailable");
         return;
      end if;

      Startup_Deadline := Time.After (Now, I.Tick (Raw.timing.startup));
      Resources.Setup
        (Caps, Register_VA_First, Register_VA_Limit, Mapping.Address (Raw.pages_per_resource),
         Startup_Deadline, Resource_Report);
      Resources_OK :=
        Resource_Report.Ready_Count =
          GPIO_Native_Communities.Resource_Count (Integer (G.Memory_Resource_Ordinal'Last) + 1)
        and then not Resource_Report.Repeated;
      for Ordinal in G.Memory_Resource_Ordinal loop
         Log.Community (Ordinal, Resource_Report.Resources (Ordinal));
         if CuBit.Handles.Valid (Caps (Ordinal))
           and then Resource_Report.Resources (Ordinal).Status /= Resources.Ready
         then
            Resources_OK := False;
         end if;
      end loop;
      Log.Stage
        (Log.Resources, Resources_OK,
         (if Resources_OK then "mapped-and-probed" else "mapping-or-probe-refused"));
      if not Resources_OK then
         return;
      end if;

      Log.Stage (Log.Geometry, True, "frozen-profile", " gpio-addressable=251 nomap-untouched=6");
      Parking.Start (Parking_State, Startup_Deadline, Parking.Work_Limit (Raw.startup_budget), Accepted);
      if not Accepted then
         Log.Stage (Log.Pin_Setup, False, "parking-not-started");
         Hold_Resources := True;
         return;
      end if;

      loop
         if Startup_Parked then
            declare
               Admission : GPIO_Native_Communities.T.Pin_Admission;
            begin
               --  CuBit's ACPI GPIO pin209 maps to physical pad136 in this
               --  supported controller profile; admission uses the frozen map.
               GPIO_Native_Communities.Admit_Pin (209, Admission, Diagnostic_Plan);
               Snapshot_Pad ("parked");
            end;
         end if;
         Startup_Queues;
         for N in 1 .. Positive (Raw.work.steps) loop
            Parking.Step (Parking_State);
            exit when Parking.Observe (Parking_State).At_Phase in
              Parking.Ready | Parking.Failed | Parking.Cancelled;
         end loop;
         exit when Parking.Observe (Parking_State).At_Phase in
           Parking.Ready | Parking.Failed | Parking.Cancelled;
         RT.Sleep_Fallback (CuBit.Foundation.Milliseconds (Raw.timing.progress));
         if RT.Stop_Requested then
            Parking.Request_Stop (Parking_State);
         end if;
      end loop;

      declare
         Result : constant Parking.Report := Parking.Observe (Parking_State);
      begin
         Log.Stage
           (Log.Pin_Setup, Result.At_Phase = Parking.Ready, Parking.Failure'Image (Result.Reason),
            Log.Hex ("pin", Interfaces.Unsigned_64 (Result.Last_Pin)) &
            Log.Hex ("val", Interfaces.Unsigned_64 (Result.Last_Value)) &
            " at=" & Parking.Phase'Image (Result.Last_Access_Phase));
         Log.Stage
           (Log.Parked, Result.At_Phase = Parking.Ready,
            (if Result.At_Phase = Parking.Ready then "host-owned-only" else "partial-retained"),
            Log.Hex ("visited", Interfaces.Unsigned_64 (Result.Visited)) &
            Log.Hex ("parked", Interfaces.Unsigned_64 (Result.Parked)) &
            Log.Hex ("firmware", Interfaces.Unsigned_64 (Result.Firmware_Owned)) &
            Log.Hex ("absent", Interfaces.Unsigned_64 (Result.Unmapped)) &
            " nomap-untouched=6");
      end;

      if Startup_Parked then
         declare
            Admission : GPIO_Native_Communities.T.Pin_Admission;
         begin
            GPIO_Native_Communities.Admit_Pin (209, Admission, Diagnostic_Plan);
            Snapshot_Pad ("parked");
         end;
      end if;
      Startup_Queues;

      if not Startup_Parked or else Driver.Registry.Observe.Stopping or else
         Driver.Admin.Observe (State).At_Phase = Driver.Admin.Quarantined or else
         RT.Stop_Requested
      then
         Hold_Resources := True;
         return;
      end if;

      Driver.Registry.Seal (Accepted);
      if not Accepted then
         Log.Stage (Log.Registration, False, "geometry-seal-refused");
         Hold_Resources := True;
         return;
      end if;

      Configure_Parent (Accepted);
      if not Accepted then
         Hold_Resources := True;
         return;
      end if;

      if Parent_Present and then Parent_Authority.Present then
         IRQ       := Parent_Authority.Value;
         IRQ_Count := 1;
      end if;
      Probe_Succeeded := True;
      Present         := True;
   end Probe_And_Init;

   procedure Send_Readiness (Ready : Boolean) is
      Acknowledged : Boolean := False;
   begin
      if Probe_Succeeded then
         Log.Stage
           (Log.Registration, Ready,
            (if Ready then "primary" else "role-refused"));
      end if;
      Report_Once (Ready, Acknowledged);
      Log.Summary;
      if Ready and then not Acknowledged then
         Request_Stop;
      end if;
   end Send_Readiness;

   procedure On_IRQ
     (Bits : Interfaces.Unsigned_64;
      Done : in out Boolean)
   is
      pragma Unreferenced (Bits, Done);
      Noted  : Boolean := False;
      Notice : Boolean := False;
   begin
      Native.Note_Parent_IRQ (Noted);
      Native.Take_Parent_Notice (Notice);
      IRQ.Note (IRQ_State, Notice);
      if IRQ.Observe (IRQ_State).Needs_Progress then
         IRQ.Turn (IRQ_State);
      end if;
      Native.Take_Parent_Notice (Notice);
      IRQ.Note (IRQ_State, Notice);
   end On_IRQ;

   function Can_Poll_Request return Boolean is
     (not Hold_Resources and then not Native.Requests_Held and then not Stop_Latched);

   procedure Handle_Request
     (From    : CuBit.Messages.Process_ID;
      Request : CuBit.Messages.Message;
      Done    : in out Boolean)
   is
      pragma Unreferenced (Done);
   begin
      Native.Handle_Request (State, From, Request);
   end Handle_Request;

   procedure On_Event
     (Item : CuBit.Control_Events.Event;
      Done : in out Boolean)
   is
      use type CuBit.Control_Events.Event_Kind;
      use type CuBit.Control_Events.Control_Kind;
   begin
      Native.Count_Event;
      case Item.Kind is
         when CuBit.Control_Events.Grant_Revoked
            | CuBit.Control_Events.Grant_Returned =>
            Log.Disable ("grant-lifetime-event");
         when CuBit.Control_Events.Control =>
            if Item.Control = CuBit.Control_Events.Stop then
               Request_Stop;
               Done := True;
            else
               Native.Count_Ignored_Event;
            end if;
         when CuBit.Control_Events.Not_Ours =>
            Native.Count_Ignored_Event;
      end case;
   end On_Event;

   procedure Tick
     (Now      : CuBit.Foundation.Milliseconds;
      Did_Work : out Boolean;
      Done     : in out Boolean)
   is
      Clock_Now : I.Tick;
      Clock_OK  : Boolean;
   begin
      Did_Work := False;
      for N in 1 .. Positive (Raw.work.steps) loop
         declare
            Notice : Boolean;
         begin
            Native.Take_Parent_Notice (Notice);
            IRQ.Note (IRQ_State, Notice);
            if IRQ.Observe (IRQ_State).Needs_Progress then
               IRQ.Turn (IRQ_State);
            else
               Native.Step_Turn (State, Frame);
            end if;
            Native.Take_Parent_Notice (Notice);
            IRQ.Note (IRQ_State, Notice);
         end;
         exit when not IRQ.Observe (IRQ_State).Needs_Progress and then not Driver.Needs_Step (State);
      end loop;

      if IRQ.Observe (IRQ_State).At_Phase = IRQ.Faulted or else
         Driver.Controller.Observe.Faulted or else
         Driver.Registry.Observe.Layout_Changed or else
         Driver.Registry.Observe.Unresolved /= 0 or else
         Driver.Admin.Observe (State).At_Phase = Driver.Admin.Quarantined
      then
         if not IRQ_Failure_Noted then
            IRQ_Failure_Noted := True;
            Report_Runtime_Fault;
            Log.Stage
              (Log.Readiness, False, "runtime-supervision-required",
               " irq=" & IRQ.Observe (IRQ_State).Reason'Image);
         end if;
         Hold_Resources := True;
         Request_Stop;
      end if;

      if Driver.Registry.Observe.Stopping then
         Request_Stop;
      end if;

      Observe_Diagnostic_Arm;

      if Driver.Registry.Terminal and then Driver.Registry.Quiescent and then
         Driver.Admin.Quiescent (State) and then
         not IRQ.Observe (IRQ_State).Parent_Held and then
         not Native.Requests_Held and then not Hold_Resources
      then
         Done := True;
         return;
      end if;

      if Hold_Resources then
         if Now = RT.Wait_Forever_Ms then
            RT.Sleep_Fallback (CuBit.Foundation.Milliseconds (Raw.timing.progress));
         end if;
      elsif IRQ.Observe (IRQ_State).Needs_Progress or else Driver.Needs_Step (State) or else
            Native.Requests_Held
      then
         GPIO_Native_Clock.Read (Clock_Now, Clock_OK);
         if not Clock_OK or else Clock_Now >= Time.Finite_Time'Last then
            Hold_Resources := True;
            Request_Stop;
         end if;
      end if;
   end Tick;

   function Next_Deadline
     (Now : CuBit.Foundation.Milliseconds) return CuBit.Foundation.Milliseconds
   is
   begin
      if Hold_Resources or else IRQ.Observe (IRQ_State).Needs_Progress or else
         Driver.Needs_Step (State) or else Native.Requests_Held
      then
         if Now >= CuBit.Foundation.Milliseconds (Time.Finite_Time'Last) then
            return CuBit.Foundation.Milliseconds (Time.Finite_Time'Last);
         end if;
         return CuBit.Foundation.Milliseconds
           (Time.After (I.Tick (Now), I.Tick (Raw.timing.progress)));
      elsif Diagnostic_Armed and then not Diagnostic_Wait_Done then
         --  One bounded diagnostic wake, not an interrupt/polling fallback.
         return CuBit.Foundation.Milliseconds (Time.Finite_Time (Diagnostic_Due));
      else
         return RT.Wait_Forever_Ms;
      end if;
   end Next_Deadline;

   procedure Quiesce is
   begin
      Request_Stop;
      for N in 1 .. Positive (Raw.work.steps) * 16 loop
         exit when Driver.Registry.Terminal
           and then Driver.Registry.Quiescent
           and then Driver.Admin.Quiescent (State)
           and then not IRQ.Observe (IRQ_State).Parent_Held
           and then not Native.Requests_Held;
         declare
            Notice : Boolean;
         begin
            Native.Take_Parent_Notice (Notice);
            IRQ.Note (IRQ_State, Notice);
            if IRQ.Observe (IRQ_State).Needs_Progress then
               IRQ.Turn (IRQ_State);
            else
               Native.Step_Turn (State, Frame);
            end if;
            Native.Take_Parent_Notice (Notice);
            IRQ.Note (IRQ_State, Notice);
         end;
      end loop;
      Log.Summary;
      if Stop_Latched then
         Log.Disable ("stop");
      end if;
   end Quiesce;
end GPIO_Main_Entry;
