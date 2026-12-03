-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- One Embedded Controller transaction (ACPI 6.5, 12.3: read, write or query
-- through the EC's status/command and data ports), a register access a
-- Step, never waiting: Wake_At says when the next step may go.
--
-- @description
-- ACPI_EC_Transactions (the old service's, deleted with it) made an object:
-- an Engine per EC interface, whose invariant (Coherent) is its type's, so
-- callers owe it nothing. The protocol and its proof are that unit's.
-------------------------------------------------------------------------------
pragma Ada_2022;
with ACPI_EC_Types;
--  This API conveys no hardware authority. One Engine per EC interface;
--  serialize the calls on one Engine.
--  Owned must mean exclusive dedicated ownership or an actually held Global Lock.
--  Callbacks are bounded, non-reentrant and truthful about unknown I/O outcomes.
--  Clock returns a fresh monotonic microsecond sample, never a cached pre-I/O time.
generic
   with procedure Read
     (Register : ACPI_EC_Types.Read_Register;
      Value : out ACPI_EC_Types.Byte;
      Result : out ACPI_EC_Types.Access_Result);
   with procedure Write
     (Register : ACPI_EC_Types.Write_Register;
      Value : ACPI_EC_Types.Byte;
      Result : out ACPI_EC_Types.Access_Result);
   with procedure Clock
     (Now : out ACPI_EC_Types.Microseconds; Available : out Boolean);
   with function Owned return Boolean;
package ACPI_EC_Engine with SPARK_Mode is
   use ACPI_EC_Types;
   pragma Unevaluated_Use_Of_Old (Allow);
   type State_View is record
      Status : Outcome;
      Kind : Operation;
      Cell : Cell_Offset;
      Input, Output : Byte;
      Effects, Recovery, Stopping, Has_Time, Stamp_Pending : Boolean;
      Deadline, Last_Time, Wake : Microseconds;
      Initial_Budget, Remaining, Accesses : Work_Budget;
   end record with Ghost;
   --  One EC interface's transaction engine: an object, so that what it
   --  keeps true (Coherent) is its type's invariant, which every operation
   --  keeps, and no caller has to state.
   type Engine is private;
   function State_Of (E : Engine) return State_View with Ghost;
   function Coherent (E : Engine) return Boolean with Ghost;
   function Start_Transition
     (Before, After : State_View; Kind : Operation; Cell : Cell_Offset;
      Value : Byte; Deadline : Microseconds; Budget : Work_Budget;
      Accepted : Boolean) return Boolean with Ghost, Global => null;
   function Step_Transition (Before, After : State_View) return Boolean
     with Ghost, Global => null;
   function Stop_Transition (Before, After : State_View) return Boolean
     with Ghost, Global => null;
   function Acknowledge_Transition
     (Before, After : State_View; Accepted : Boolean) return Boolean
     with Ghost, Global => null;
   --  One transaction at a time per engine.
   procedure Start
     (E : in out Engine; Kind : Operation; Cell : Cell_Offset; Value : Byte;
      Deadline : Microseconds; Budget : Work_Budget; Accepted : out Boolean)
     with Post => Start_Transition (State_Of (E)'Old, State_Of (E), Kind, Cell, Value, Deadline, Budget, Accepted);
   procedure Step (E : in out Engine) with Post => Step_Transition (State_Of (E)'Old, State_Of (E));
   --  Before command submission, stop terminates without I/O; afterwards it
   --  drains the exchange within its original deadline and budget.
   procedure Request_Stop (E : in out Engine) with Post => Stop_Transition (State_Of (E)'Old, State_Of (E));
   function Status (E : Engine) return Outcome;
   function Result_Byte (E : Engine) return Byte;
   function Effects_Possible (E : Engine) return Boolean;
   function Needs_Recovery (E : Engine) return Boolean;
   function Stop_Requested (E : Engine) return Boolean;
   function Wake_At (E : Engine) return Microseconds;
   function Diagnostics (E : Engine) return Transaction_Observation;
   --  Faulted/uncertain interfaces cannot be reset by acknowledging a result.
   procedure Acknowledge (E : in out Engine; Accepted : out Boolean)
     with Post => Acknowledge_Transition (State_Of (E)'Old, State_Of (E), Accepted);
private
   subtype Phase is Engine_Phase;
   type Engine is record
      Current, After_Write : Phase := Dormant;
      State : Outcome := Idle;
      Action : Operation := Read_Cell;
      Address : Cell_Offset := 0;
      Input, Output, Staged_Output : Byte := 0;
      Limit, Previous, Earliest : Microseconds := 0;
      Remaining : Work_Budget := 0;
      Have_Time, Touched, Recovery, Stopping : Boolean := False;
      Next_Input, Diagnostic_Phase : Phase := Dormant;
      Diagnostic_Began, Diagnostic_Sample : Microseconds := 0;
      Diagnostic_Has_Began, Diagnostic_Sample_Available : Boolean := False;
      Status_Attempted, Status_Known : Boolean := False;
      Diagnostic_Status : Byte := 0;
      Diagnostic_Status_Result : Access_Result := Refused;
      Given_Budget, Accesses : Work_Budget := 0;   --  what the proof counts
   end record
     with Type_Invariant => Holds (Engine);
   --  Coherent and State_Of, for the package's own use: these are not
   --  boundary functions, so calling them on an engine mid-change does not
   --  check its invariant.
   function Holds (E : Engine) return Boolean with Ghost;
   function View (E : Engine) return State_View with Ghost;
   function State_Of (E : Engine) return State_View is (View (E));
   function Coherent (E : Engine) return Boolean is (Holds (E));
   function View (E : Engine) return State_View is
     ((Status => E.State, Kind => E.Action, Cell => E.Address, Input => E.Input,
       Output => E.Output, Effects => E.Touched, Recovery => E.Recovery,
       Stopping => E.Stopping, Has_Time => E.Have_Time,
       Stamp_Pending => E.Current = Stamp_Write, Deadline => E.Limit,
       Last_Time => E.Previous, Wake => E.Earliest, Initial_Budget => E.Given_Budget,
       Remaining => E.Remaining, Accesses => E.Accesses));
   function Holds (E : Engine) return Boolean is
     ((E.State = Running) = (E.Current /= Dormant)
      and then (if E.State = Idle then not E.Recovery)
      and then (if E.State /= Succeeded then E.Output = 0)
      and then (if E.State = Succeeded then E.Touched and not E.Recovery
                and E.Have_Time and E.Previous < E.Limit)
      and then (if E.State = No_Event then not E.Touched and not E.Recovery)
      and then (if E.State = Running and E.Touched then not E.Recovery)
      and then (if E.Current in Initial_Status | Send_Command then not E.Touched)
      and then (if E.Current = Send_Command then not E.Recovery)
      and then E.Remaining <= E.Given_Budget
      and then E.Accesses <= E.Given_Budget - E.Remaining
      and then (if E.Current not in Dormant | Initial_Status | Send_Command then E.Touched)
      and then (if E.Current = Stamp_Write then E.After_Write in Wait_Input | Wait_Output)
      and then (if E.Current = Wait_Input or (E.Current = Stamp_Write and E.After_Write = Wait_Input) then E.Next_Input in Send_Address | Send_Value | Confirm_Idle)
      and then (if (E.Current = Wait_Input or (E.Current = Stamp_Write and E.After_Write = Wait_Input))
        and E.Next_Input = Send_Address then E.Action /= Query_Event)
      and then (if (E.Current = Wait_Input or (E.Current = Stamp_Write and E.After_Write = Wait_Input))
        and E.Next_Input = Send_Value then E.Action = Write_Cell)
      and then (if E.Current in Send_Address then E.Action /= Query_Event)
      and then (if E.Current = Send_Value then E.Action = Write_Cell)
      and then (if E.Current in Wait_Output | Read_Output
        or (E.Current = Stamp_Write and E.After_Write = Wait_Output) then E.Action /= Write_Cell));
   function Start_Transition
     (Before, After : State_View; Kind : Operation; Cell : Cell_Offset;
      Value : Byte; Deadline : Microseconds; Budget : Work_Budget;
      Accepted : Boolean) return Boolean is
     (Accepted = (Before.Status = Idle and not Before.Recovery)
      and then (if Accepted then After =
        (Status => Running, Kind => Kind, Cell => Cell, Input => Value,
         Output => 0, Effects => False, Recovery => Before.Recovery,
         Stopping => False, Has_Time => False, Stamp_Pending => False, Deadline => Deadline,
         Last_Time => Before.Last_Time, Wake => 0, Initial_Budget => Budget,
         Remaining => Budget, Accesses => 0)
       else After = Before));
   function Step_Transition (Before, After : State_View) return Boolean is
     (After.Kind = Before.Kind and then After.Cell = Before.Cell
      and then After.Input = Before.Input and then After.Deadline = Before.Deadline
      and then After.Initial_Budget = Before.Initial_Budget
      and then After.Stopping = Before.Stopping
      and then After.Remaining <= Before.Remaining
      and then After.Accesses >= Before.Accesses
      and then (if Before.Effects then After.Effects)
      and then (if Before.Status = Running and After.Status = Running then
        Before.Remaining > 0 and After.Remaining = Before.Remaining - 1)
      and then Natural (After.Accesses) <= Natural (Before.Accesses) + 1
      and then (if After.Accesses > Before.Accesses then
        After.Has_Time and then After.Last_Time >= Before.Wake
        and then After.Last_Time < Before.Deadline)
      and then (if Before.Stamp_Pending then After.Accesses = Before.Accesses)
      and then (if Before.Stamp_Pending and After.Status = Running then
        After.Has_Time and then After.Last_Time < Microseconds'Last
        and then After.Wake = After.Last_Time + Input_Assertion_Delay
        and then not After.Stamp_Pending)
      and then (if After.Stamp_Pending and not Before.Stamp_Pending then
        Natural (After.Accesses) = Natural (Before.Accesses) + 1)
      and then (if Before.Has_Time then After.Has_Time and then After.Last_Time >= Before.Last_Time)
      and then (if Before.Status /= Running then After = Before));
   function Stop_Transition (Before, After : State_View) return Boolean is
     (After = (Before with delta Stopping =>
       (if Before.Status = Running then True else Before.Stopping)));
   function Acknowledge_Transition
     (Before, After : State_View; Accepted : Boolean) return Boolean is
     (Accepted = (Before.Status not in Running | Idle and not Before.Recovery)
      and then (if Accepted then After = (Before with delta Status => Idle, Output => 0)
                else After = Before));
end ACPI_EC_Engine;
