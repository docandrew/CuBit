pragma Ada_2022;
package body ACPI_EC_Engine with SPARK_Mode is
   pragma Unevaluated_Use_Of_Old (Allow);
   function Diagnostics (E : Engine) return Transaction_Observation is
     ((Stage=>E.Current,Last_Active=>E.Diagnostic_Phase,Status=>E.State,Kind=>E.Action,
       Cell=>E.Address,Command=>(case E.Action is when Read_Cell=>Read_Command,
         when Write_Cell=>Write_Command,when Query_Event=>Query_Command),
       Deadline=>E.Limit,Last_Time=>E.Previous,Last_Sample=>E.Diagnostic_Sample,
       Began=>E.Diagnostic_Began,Wake=>E.Earliest,Remaining=>E.Remaining,
       Has_Time=>E.Have_Time,Sample_Available=>E.Diagnostic_Sample_Available,
       Has_Began=>E.Diagnostic_Has_Began,Status_Attempted=>E.Status_Attempted,
       Status_Known=>E.Status_Known,Last_Status=>E.Diagnostic_Status,
       Status_Result=>E.Diagnostic_Status_Result,Effects_Possible=>E.Touched,
       Recovery=>E.Recovery,Stopping=>E.Stopping));
   procedure Fail (E : in out Engine; Reason : Outcome; Force_Recovery : Boolean := False) with
     Pre => E.State = Running and then E.Output = 0
       and then E.Remaining <= E.Given_Budget
       and then E.Accesses <= E.Given_Budget - E.Remaining
       and then Reason not in Idle | Running | Succeeded | No_Event,
     Post => Holds (E) and then View (E) =
       (View (E)'Old with delta Status => Reason,
        Recovery => View (E)'Old.Recovery or View (E)'Old.Effects or Force_Recovery,
        Stamp_Pending => False)
   is
   begin
      E.State := Reason;
      E.Recovery := E.Recovery or E.Touched or Force_Recovery;
      E.Current := Dormant;
   end Fail;

   procedure Start
     (E : in out Engine; Kind : Operation; Cell : Cell_Offset; Value : Byte;
      Deadline : Microseconds; Budget : Work_Budget; Accepted : out Boolean)
   is
   begin
      Accepted := E.State = Idle and not E.Recovery;
      if not Accepted then
         return;
      end if;
      E.Action := Kind;
      E.Address := Cell;
      E.Input := Value;
      E.Output := 0;
      E.Staged_Output := 0;
      E.Limit := Deadline;
      E.Remaining := Budget;
      E.Given_Budget := Budget;
      E.Accesses := 0;
      E.Have_Time := False;
      E.Touched := False;
      E.Stopping := False;
      E.Earliest := 0;
      E.State := Running;
      E.Current := Initial_Status;
      E.Diagnostic_Phase := Initial_Status;
      E.Diagnostic_Began := 0; E.Diagnostic_Sample := 0;
      E.Diagnostic_Has_Began := False; E.Diagnostic_Sample_Available := False;
      E.Status_Attempted := False; E.Status_Known := False;
      E.Diagnostic_Status := 0; E.Diagnostic_Status_Result := Refused;
   end Start;

   procedure Step (E : in out Engine) is
      Now : Microseconds;
      Available : Boolean;
      Value : Byte;
      Result : Access_Result;
      Register : Write_Register;
      Written : Byte;
      Following : Phase;
      Has_Ownership : Boolean;
   begin
      if E.State /= Running then
         return;
      end if;
      E.Diagnostic_Phase := E.Current;
      Clock (Now, Available);
      E.Diagnostic_Sample_Available := Available;
      if Available then
         E.Diagnostic_Sample := Now;
         if not E.Diagnostic_Has_Began then
            E.Diagnostic_Began := Now; E.Diagnostic_Has_Began := True;
         end if;
      end if;
      if not Available then
         Fail (E, Clock_Unavailable);
         return;
      elsif E.Have_Time and then Now < E.Previous then
         Fail (E, Clock_Reversed);
         return;
      end if;
      E.Have_Time := True;
      E.Previous := Now;
      if Now >= E.Limit then
         Fail (E, Deadline_Reached);
         return;
      elsif E.Remaining = 0 then
         Fail (E, Budget_Exhausted);
         return;
      end if;
      E.Remaining := E.Remaining - 1;
      Has_Ownership := Owned;
      if not Has_Ownership then
         Fail (E, Ownership_Lost);
         return;
      elsif E.Stopping and not E.Touched then
         E.State := Stopped;
         E.Current := Dormant;
         return;
      end if;
      if E.Current = Stamp_Write then
         --  This sample is obtained on a later invocation, after Write returned.
         if Now > Microseconds'Last - Input_Assertion_Delay then
            Fail (E, Deadline_Reached);
         else
            E.Earliest := Now + Input_Assertion_Delay;
            E.Current := E.After_Write;
         end if;
         return;
      elsif Now < E.Earliest then
         return;
      end if;
      case E.Current is
         when Initial_Status | Wait_Input | Wait_Output | Confirm_Idle =>
            E.Accesses := E.Accesses + 1;
            Read (Status_Register, Value, Result);
            E.Status_Attempted := True; E.Diagnostic_Status_Result := Result;
            if Result = Completed then E.Diagnostic_Status := Value; E.Status_Known := True; end if;
            if Result /= Completed then
               --  Unknown status access also invalidates interface ownership.
               Fail (E, (if Result = Refused then Access_Refused else Access_Unknown),
                     Force_Recovery => Result = Indeterminate);
               return;
            end if;
            if (Value and Burst_Mode) /= 0 then
               Fail (E, Burst_Active, Force_Recovery => True);
               return;
            end if;
            if E.Current = Initial_Status then
               if (Value and Output_Full) /= 0 then
                  Fail (E, Unexpected_Output, Force_Recovery => True);
               elsif (Value and Input_Full) /= 0 then
                  --  An inherited in-flight exchange is not established idle.
                  E.Recovery := True;
               else
                  E.Recovery := False;
                  if E.Action = Query_Event and (Value and Event_Pending) = 0 then
                     E.State := No_Event;
                     E.Current := Dormant;
                  else
                     E.Current := Send_Command;
                  end if;
               end if;
            elsif E.Current = Wait_Input then
               if (Value and Output_Full) /= 0 then
                  Fail (E, Unexpected_Output);
               elsif (Value and Input_Full) = 0 then
                  E.Current := E.Next_Input;
               end if;
            elsif E.Current = Wait_Output then
               if (Value and Output_Full) /= 0
                 and (Value and Input_Full) = 0
               then
                  E.Current := Read_Output;
               end if;
            elsif (Value and Output_Full) /= 0 then
               Fail (E, Unexpected_Output);
            elsif (Value and Input_Full) = 0 then
               E.Current := Complete_Exchange;
            end if;
         when Send_Command | Send_Address | Send_Value =>
            Register := Data_Register;
            Following := Wait_Input;
            if E.Current = Send_Command then
               Register := Command_Register;
               case E.Action is
                  when Read_Cell => Written := Read_Command;
                  when Write_Cell => Written := Write_Command;
                  when Query_Event => Written := Query_Command;
               end case;
               if E.Action = Query_Event then
                  Following := Wait_Output;
               else
                  E.Next_Input := Send_Address;
               end if;
            elsif E.Current = Send_Address then
               Written := Byte (E.Address);
               if E.Action = Read_Cell then
                  Following := Wait_Output;
               else
                  E.Next_Input := Send_Value;
               end if;
            else
               Written := E.Input;
               E.Next_Input := Confirm_Idle;
            end if;
            E.Accesses := E.Accesses + 1;
            Write (Register, Written, Result);
            if Result = Completed then
               E.Touched := True;
               E.After_Write := Following;
               E.Current := Stamp_Write;
            else
               if Result = Indeterminate then
                  E.Touched := True;
               end if;
               Fail (E, (if Result = Refused then Access_Refused else Access_Unknown));
            end if;
         when Read_Output =>
            E.Accesses := E.Accesses + 1;
            Read (Data_Register, Value, Result);
            if Result = Completed then
               E.Staged_Output := Value;
               E.Current := Confirm_Idle;
            else
               Fail (E, (if Result = Refused then Access_Refused else Access_Unknown));
            end if;
         when Complete_Exchange =>
            E.Output := E.Staged_Output;
            E.State := Succeeded;
            E.Current := Dormant;
         when Dormant | Stamp_Write => null;
      end case;
   end Step;

   procedure Request_Stop (E : in out Engine) is
   begin
      if E.State = Running then
         E.Stopping := True;
      end if;
   end Request_Stop;
   function Status (E : Engine) return Outcome is (E.State);
   function Result_Byte (E : Engine) return Byte is (E.Output);
   function Effects_Possible (E : Engine) return Boolean is (E.Touched);
   function Needs_Recovery (E : Engine) return Boolean is (E.Recovery);
   function Stop_Requested (E : Engine) return Boolean is (E.Stopping);
   function Wake_At (E : Engine) return Microseconds is (E.Earliest);
   procedure Acknowledge (E : in out Engine; Accepted : out Boolean) is
   begin
      Accepted := E.State /= Running and E.State /= Idle and not E.Recovery;
      if Accepted then
         E.State := Idle;
         E.Output := 0;
      end if;
   end Acknowledge;
end ACPI_EC_Engine;
