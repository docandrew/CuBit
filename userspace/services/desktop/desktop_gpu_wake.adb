with Desktop_GPU_Wake_Hook;
with Desktop_Logs;
package body Desktop_GPU_Wake is
   package Hook renames Desktop_GPU_Wake_Hook;
   use Interfaces;

   Armed : Boolean := False;
   Waitboost_On : Boolean := True;
   Policy_Pending : Boolean := False;
   --  Without GPU work of Desktop's own (CPU composition), the policy is
   --  offered at most once a Report_Period_Ms until the driver takes it.
   Policy_Retry_Ms : Unsigned_64 := 0;
   Look_Again_Budget : constant := 8;
   Looked_Again : Natural range 0 .. Look_Again_Budget := 0;
   Disabled : Boolean := False;

   --  Evidence for the current report period.
   Report_Period_Ms : constant := 1_000;
   Report_Text_Bytes : constant := 512;
   type Counts is record
      Armed, Woken, Idle, Timer, Timer_Sleeps, Event_Sleeps, Event_Capped : Unsigned_64 := 0;
      Hints_Sent, Hints_Coalesced : Unsigned_64 := 0;
      Event_Sleep_Max_Ms, Timer_Sleep_Max_Ms : Unsigned_64 := 0;
   end record;
   Period : Counts;
   Period_Start_Ms : Unsigned_64 := 0;

   function Image (V : Unsigned_64) return String is
      Text : constant String := Unsigned_64'Image (V);
   begin
      return Text (Text'First + 1 .. Text'Last);
   end Image;

   procedure Report (Now_Ms : Unsigned_64) is
      Mesa : String (1 .. Report_Text_Bytes);
      Last : Natural;
   begin
      if Period_Start_Ms = 0 or else Now_Ms < Period_Start_Ms then
         Period_Start_Ms := Now_Ms;
         return;
      end if;
      if Disabled or else Now_Ms - Period_Start_Ms < Report_Period_Ms then
         return;
      end if;
      Hook.Blocking_Report (Mesa, Last);
      declare
         Jobs : String (1 .. 2 * Report_Text_Bytes);
         Jobs_Last : Natural;
      begin
         Hook.Job_Report (Jobs, Jobs_Last);
         if Jobs_Last >= Jobs'First then
            Desktop_Logs.Write ("desktop: gpu jobs " & Jobs (Jobs'First .. Jobs_Last) & ASCII.LF);
         end if;
      end;
      if Period /= (others => <>) or else Last >= Mesa'First then
         Desktop_Logs.Write
           ("desktop: gpu waits armed=" & Image (Period.Armed) & " woken=" & Image (Period.Woken) &
            " idle=" & Image (Period.Idle) & " timer=" & Image (Period.Timer) &
            " event_sleeps=" & Image (Period.Event_Sleeps) &
            " event_max_ms=" & Image (Period.Event_Sleep_Max_Ms) &
            " event_capped=" & Image (Period.Event_Capped) &
            " timer_sleeps=" & Image (Period.Timer_Sleeps) &
            " timer_max_ms=" & Image (Period.Timer_Sleep_Max_Ms) &
            " boost_hints=" & Image (Period.Hints_Sent) & "/" & Image (Period.Hints_Coalesced) &
            " mesa-blocking: " & (if Last >= Mesa'First then Mesa (Mesa'First .. Last) else "none") &
            ASCII.LF);
      end if;
      Period := (others => <>);
      Period_Start_Ms := Now_Ms;
   end Report;

   procedure Prepare_Wait
     (Rendering : Boolean; Sequence : in out Unsigned_64; Now_Ms : Unsigned_64; Mode : out Wait_Mode)
   is
      pragma Unreferenced (Sequence);
   begin
      Report (Now_Ms);
      Mode := Timer;
      if Disabled then
         return;
      end if;
      --  The policy goes out once the GPU queue is open: at the next rendering
      --  wait, or (no GPU work of our own) at most once a second.
      if Policy_Pending and then (Rendering or else Now_Ms >= Policy_Retry_Ms) then
         if Hook.Boost_Policy (Waitboost_On) then
            Policy_Pending := False;
            Desktop_Logs.Write ("desktop: gpu waitboost " & (if Waitboost_On then "on" else "off") &
                                " sent to the driver" & ASCII.LF);
         elsif Now_Ms <= Unsigned_64'Last - Report_Period_Ms then
            Policy_Retry_Ms := Now_Ms + Report_Period_Ms;
         else
            Policy_Retry_Ms := Unsigned_64'Last;
         end if;
      end if;
      if not Rendering then
         Looked_Again := 0;
         return;
      end if;
      if Armed then
         if Hook.Collect then
            Armed := False;
            Period.Woken := Period.Woken + 1;
         else
            Mode := Event;
            return;
         end if;
      end if;
      case Hook.Arm is
         when Hook.Armed =>
            Armed := True;
            Period.Armed := Period.Armed + 1;
            Looked_Again := 0;
            Mode := Event;
         when Hook.Idle =>
            Period.Idle := Period.Idle + 1;
            --  Synchronous Vulkan queues finish inline, so Upload -> Render ->
            --  Readback -> Present span several consecutive Idle ticks; allow a
            --  bounded burst without sleeping 1 ms between stages.
            if Looked_Again < Look_Again_Budget then
               Mode := Look_Again;
               Looked_Again := Looked_Again + 1;
            else
               Mode := Timer;
               Looked_Again := 0;
            end if;
         when Hook.Unavailable =>
            Period.Timer := Period.Timer + 1;
            Looked_Again := 0;
      end case;
   end Prepare_Wait;

   procedure Woke (Mode : Wait_Mode; Slept_At_Ms, Now_Ms : Unsigned_64) is
      Slept : constant Unsigned_64 := (if Now_Ms >= Slept_At_Ms then Now_Ms - Slept_At_Ms else 0);
   begin
      if Armed and then Hook.Collect then
         Armed := False;
         Period.Woken := Period.Woken + 1;
      end if;
      case Mode is
         when Event =>
            Period.Event_Sleeps := Period.Event_Sleeps + 1;
            Period.Event_Sleep_Max_Ms := Unsigned_64'Max (Period.Event_Sleep_Max_Ms, Slept);
            if Slept >= Event_Fallback_Ms and then Armed then
               Period.Event_Capped := Period.Event_Capped + 1;
            end if;
         when Timer =>
            Period.Timer_Sleeps := Period.Timer_Sleeps + 1;
            Period.Timer_Sleep_Max_Ms := Unsigned_64'Max (Period.Timer_Sleep_Max_Ms, Slept);
         when Look_Again => null;
      end case;
      Report (Now_Ms);
   end Woke;

   procedure Set_Waitboost (On : Boolean) is
   begin
      Waitboost_On := On;
      Policy_Pending := True;
   end Set_Waitboost;

   procedure Input_Hint is
   begin
      if Disabled or else not Waitboost_On then return; end if;
      if Hook.Boost_Hint then
         Period.Hints_Sent := Period.Hints_Sent + 1;
      else
         Period.Hints_Coalesced := Period.Hints_Coalesced + 1;
      end if;
   end Input_Hint;

   procedure Disable is
   begin
      Disabled := True;
      Policy_Pending := False;
   end Disable;
end Desktop_GPU_Wake;
