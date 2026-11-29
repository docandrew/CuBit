-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Hosted ASLTS runner: loads one compiled ASLTS payload into the ACPI service
-- core, runs its module-level code and MN00, then reports every per-test
-- status record ASLTS stored in RP0P. Records are printed even when MN00
-- fails part-way, so each ASLTS test is scored the same way acpiexec's
-- Debug output scores it.
--
-- Output lines:
--   ASLTS_RECORD <record text>   one per RP0P status record, in order
--   ASLTS_RESULT <json>          exactly one, the payload outcome
-------------------------------------------------------------------------------
pragma Ada_2022;

with Ada.Command_Line;
with Ada.Exceptions;
with Ada.Real_Time;
with Ada.Streams.Stream_IO;
with Ada.Strings.Fixed;
with Ada.Text_IO;

with ACPI_Service_Core;
with AML_Decode;
with AML_Delays;
with AML_Events;
with AML_Execute;
with AML_Profile_Events;
with Firmware_Tables;

procedure ASLTS_Corpus_Runner is

    package Streams renames Ada.Streams.Stream_IO;

    use type Streams.Count;
    use type Ada.Streams.Stream_Element_Offset;
    use type Ada.Real_Time.Time;
    use type Ada.Real_Time.Time_Span;
    use type AML_Decode.Integer_Value;
    use type AML_Execute.Execution_Status;

    --  The window in which Timer, Sleep and Wait are honoured; past it they
    --  report unavailable rather than stall the harness.
    Host_Window_Seconds : constant := 60;

    --  Opcode budget for module-level code and for MN00.
    Fuel : constant Natural := 5_000_000;

    Minimum_Table_Bytes : constant := 36;
    Maximum_Table_Bytes : constant := 16 * 1024 * 1024;

    --  RP0P holds ETR0 (1200) records; anything larger is not ASLTS.
    Record_Count_Limit  : constant := 65_536;
    Record_Length_Limit : constant := 4_096;

    Started : constant Ada.Real_Time.Time := Ada.Real_Time.Clock;

    Last_Event  : AML_Profile_Events.Event;
    Event_Count : Natural := 0;

    procedure Profile (Item : AML_Profile_Events.Event) is
    begin
        if Item.Kind in AML_Profile_Events.Statement_Visit | AML_Profile_Events.Operand_Visit then
            Last_Event := Item;

            if Event_Count < Natural'Last then
                Event_Count := Event_Count + 1;
            end if;
        end if;
    end Profile;

    function Window_End return Ada.Real_Time.Time is
        (Started + Ada.Real_Time.Seconds (Host_Window_Seconds));

    procedure Clock (Value : out AML_Decode.Integer_Value; Available : out Boolean) is
        Elapsed : constant Ada.Real_Time.Time_Span := Ada.Real_Time.Clock - Started;
    begin
        Available := Elapsed >= Ada.Real_Time.Time_Span_Zero
          and then Elapsed < Ada.Real_Time.Seconds (Host_Window_Seconds);

        if Available then
            Value := AML_Decode.Integer_Value (Elapsed / Ada.Real_Time.Microseconds (1));
        else
            Value := 0;
        end if;
    end Clock;

    procedure Delay_AML (Item : AML_Delays.Request; Result : out AML_Delays.Outcome) is
        Now  : constant Ada.Real_Time.Time := Ada.Real_Time.Clock;
        Span : constant Ada.Real_Time.Time_Span :=
            (case Item.Kind is
                when AML_Delays.Sleep_Delay => Ada.Real_Time.Milliseconds (Integer (Item.Milliseconds)),
                when AML_Delays.Stall_Delay => Ada.Real_Time.Microseconds (Integer (Item.Microseconds)));
    begin
        Result := AML_Delays.Failed;

        if Now + Span >= Window_End then
            return;
        end if;

        delay until Now + Span;
        Result := AML_Delays.Completed;
    end Delay_AML;

    procedure Wait_Event (Milliseconds : AML_Events.Timeout; Outcome : out AML_Events.Timeout_Outcome) is
        Until_Time : constant Ada.Real_Time.Time :=
            Ada.Real_Time.Clock + Ada.Real_Time.Milliseconds (Integer (Milliseconds));
    begin
        Outcome := AML_Events.Unavailable;

        if Until_Time >= Window_End then
            return;
        end if;

        delay until Until_Time;
        Outcome := AML_Events.Elapsed;
    end Wait_Event;

    function Read_Input return Firmware_Tables.Bytes is
        File : Streams.File_Type;
    begin
        if Ada.Command_Line.Argument_Count /= 1 then
            raise Program_Error with "one AML table argument required";
        end if;

        Streams.Open (File, Streams.In_File, Ada.Command_Line.Argument (1));

        declare
            Size : constant Streams.Count := Streams.Size (File);
        begin
            if Size < Minimum_Table_Bytes or else Size > Maximum_Table_Bytes then
                raise Program_Error with "table size outside harness bound";
            end if;

            declare
                Raw  : Ada.Streams.Stream_Element_Array (1 .. Ada.Streams.Stream_Element_Offset (Size));
                Last : Ada.Streams.Stream_Element_Offset;
                Data : Firmware_Tables.Bytes (1 .. Natural (Size));
            begin
                Streams.Read (File, Raw, Last);
                Streams.Close (File);

                if Last /= Raw'Last then
                    raise Program_Error with "short input";
                end if;

                for I in Data'Range loop
                    Data (I) := Firmware_Tables.Byte (Raw (Ada.Streams.Stream_Element_Offset (I)));
                end loop;

                return Data;
            end;
        end;
    end Read_Input;

    Table : constant Firmware_Tables.Bytes := Read_Input;

    --  Storage follows the payload's size, under named hosted ceilings.
    Nodes    : constant Positive := Positive'Min (1_000_000, Table'Length + 512);
    Objects  : constant Positive := Positive'Min (262_144, Table'Length * 4 + 8_192);
    Bytes    : constant Positive := Positive'Min (64 * 1024 * 1024, Table'Length * 32 + 65_536);
    Elements : constant Positive := Positive'Min (4 * 1024 * 1024, Table'Length * 8 + 8_192);

    Method_Pool_Bytes    : constant Positive := Table'Length + 65_536;
    Retained_Result_Slots : constant := 64;
    Block_Slots           : constant := 256;

    package C is new ACPI_Service_Core
        (Perform_Delay             => Delay_AML,
         Read_Microseconds         => Clock,
         Namespace_Node_Capacity   => Nodes,
         Aggregate_Method_Capacity => Method_Pool_Bytes,
         Retained_Result_Capacity  => Retained_Result_Slots,
         Wait_Event_Timeout        => Wait_Event,
         Block_Capacity            => Block_Slots,
         Profile_Enabled           => True,
         Observe_Profile           => Profile);

    package V renames C.Values;
    package N renames C.Namespace;

    use type C.Stage_Status;
    use type C.Freeze_Status;
    use type V.Access_Status;
    use type V.Module_Outcome;
    use type V.Value_Handle;
    use type V.Value_Kind;

    type Service_Access is access C.State;

    Owner : constant Service_Access := new C.State
        (1, Table'Length, Table'Length, 1,
         Value_Object_Capacity  => Objects,
         Value_Byte_Capacity    => Bytes,
         Value_Element_Capacity => Elements);

    type Record_Counts is record
        Total   : Natural := 0;
        Passed  : Natural := 0;
        Failed  : Natural := 0;
        Skipped : Natural := 0;
        Blocked : Natural := 0;
        Other   : Natural := 0;
    end record;

    Counts        : Record_Counts;
    Records_Read  : Boolean := False;
    Access_Result : V.Access_Status;
    Finalized     : Boolean := False;

    function Escape (Text : String) return String is
        Copy : String := Text;
    begin
        for I in Copy'Range loop
            if Copy (I) = '"' or else Copy (I) = '\' or else Character'Pos (Copy (I)) < 32 then
                Copy (I) := ' ';
            end if;
        end loop;

        return Copy;
    end Escape;

    function Image (Value : Natural) return String is
        (Ada.Strings.Fixed.Trim (Value'Image, Ada.Strings.Left));

    function Image (Value : Boolean) return String is
        (if Value then "true" else "false");

    procedure Emit
        (Status    : String;
         Phase     : String;
         Reason    : String;
         Execution : AML_Execute.Execution_Status := AML_Execute.No_Return;
         Errors    : AML_Decode.Integer_Value := 0;
         MN00      : AML_Decode.Integer_Value := 0)
    is
        M : constant C.Metrics := C.Observe (Owner.all);
    begin
        Finalized := True;
        Ada.Text_IO.Put_Line
            ("ASLTS_RESULT {""status"":""" & Status & """,""phase"":""" & Phase &
             """,""reason"":""" & Escape (Reason) &
             """,""execution"":""" & Ada.Strings.Fixed.Trim (Execution'Image, Ada.Strings.Left) &
             """,""errs"":" & Ada.Strings.Fixed.Trim (Errors'Image, Ada.Strings.Left) &
             ",""mn00"":" & Ada.Strings.Fixed.Trim (MN00'Image, Ada.Strings.Left) &
             ",""records_read"":" & Image (Records_Read) &
             ",""records"":" & Image (Counts.Total) &
             ",""passed"":" & Image (Counts.Passed) &
             ",""failed"":" & Image (Counts.Failed) &
             ",""skipped"":" & Image (Counts.Skipped) &
             ",""blocked"":" & Image (Counts.Blocked) &
             ",""other"":" & Image (Counts.Other) &
             ",""last_opcode"":" & Image (Natural (Last_Event.Opcode)) &
             ",""last_extension"":" & Image (Natural (Last_Event.Extension)) &
             ",""has_extension"":" & Image (Last_Event.Has_Extension) &
             ",""last_position"":" & Image (Natural (Last_Event.Position)) &
             ",""visits"":" & Image (Event_Count) &
             ",""value_objects"":" & Image (M.Value_Objects) &
             ",""value_bytes"":" & Image (M.Value_Bytes) &
             ",""package_elements"":" & Image (M.Package_Elements) & "}");
    end Emit;

    function Refusal_Status (Status : AML_Execute.Execution_Status) return String is
        (if Status = AML_Execute.Budget_Exceeded then "TIMEOUT" else "UNSUPPORTED");

    function Find (Name : String) return N.Node_ID is
        Found : N.Node_ID;
    begin
        C.Find_Child (Owner.all, N.Root, Name, Found, Access_Result);
        return Found;
    end Find;

    procedure Integer_Observation
        (Name  : String;
         Value : out AML_Decode.Integer_Value;
         Known : out Boolean)
    is
        Node : constant N.Node_ID := Find (Name);
        Item : V.Result;
    begin
        Value := 0;
        Known := False;

        if Access_Result /= V.Available or else Node = N.Root then
            return;
        end if;

        C.Observe_Named_Value (Owner.all, Node, Item, Access_Result);
        Known := Access_Result = V.Available and then Item.Status = AML_Execute.Returned;

        if Known then
            Value := Item.Number;
        end if;
    end Integer_Observation;

    --  Classifies one ASLTS status line (":STST:collection:case:method:STATUS:...").
    procedure Count_Record (Text : String) is
        function Has (Marker : String) return Boolean is
            (Ada.Strings.Fixed.Index (Text, Marker) > 0);
    begin
        Counts.Total := Counts.Total + 1;

        if Has (":PASS:") then
            Counts.Passed := Counts.Passed + 1;
        elsif Has (":FAIL:") then
            Counts.Failed := Counts.Failed + 1;
        elsif Has (":SKIPPED:") then
            Counts.Skipped := Counts.Skipped + 1;
        elsif Has (":BLOCKED:") then
            Counts.Blocked := Counts.Blocked + 1;
        else
            Counts.Other := Counts.Other + 1;
        end if;
    end Count_Record;

    --  Prints and counts the first RMRC entries of RP0P. Safe to call after a
    --  failed MN00: ASLTS stores each record when its root method completes.
    procedure Read_Records is
        Item        : V.Result;
        Parent      : V.Value_Handle := V.No_Value;
        Child       : V.Value_Handle := V.No_Value;
        Description : V.Value_Description;
        Released    : V.Access_Status;
        Stored      : AML_Decode.Integer_Value;
        Known       : Boolean;
        Node        : N.Node_ID;

        procedure Drop (Handle : in out V.Value_Handle) is
        begin
            if Handle /= V.No_Value then
                C.Release_Result (Owner.all, Handle, Released);
                Handle := V.No_Value;
            end if;
        end Drop;

    begin
        Integer_Observation ("RMRC", Stored, Known);

        if not Known or else Stored > Record_Count_Limit then
            return;
        end if;

        Node := Find ("RP0P");

        if Access_Result /= V.Available or else Node = N.Root then
            return;
        end if;

        C.Observe_Named_Value (Owner.all, Node, Item, Access_Result);

        if Access_Result /= V.Available or else Item.Status /= AML_Execute.Object_Returned then
            return;
        end if;

        Parent := Item.Handle;
        C.Describe_Result (Owner.all, Parent, Description, Access_Result);

        if Access_Result /= V.Available
          or else Description.Kind /= V.Package_Description
          or else Description.Length < Natural (Stored)
        then
            Drop (Parent);
            return;
        end if;

        for Index in 0 .. Natural (Stored) - 1 loop
            C.Read_Result_Element (Owner.all, Parent, Index, Child, Access_Result);

            if Access_Result /= V.Available then
                exit;
            end if;

            C.Describe_Result (Owner.all, Child, Description, Access_Result);

            if Access_Result = V.Available
              and then Description.Kind = V.String_Description
              and then Description.Length in 1 .. Record_Length_Limit
            then
                declare
                    Data   : AML_Decode.Bytes (1 .. Description.Length);
                    Copied : Natural;
                    Text   : String (Data'Range);
                begin
                    C.Read_Result_Bytes (Owner.all, Child, 0, Data, Copied, Access_Result);

                    if Access_Result = V.Available and then Copied = Data'Length then
                        for I in Data'Range loop
                            Text (I) := Character'Val (Data (I));
                        end loop;

                        Ada.Text_IO.Put_Line ("ASLTS_RECORD " & Escape (Text));
                        Count_Record (Text);
                    end if;
                end;
            end if;

            Drop (Child);
        end loop;

        Drop (Parent);
        Records_Read := True;

    exception
        when others =>
            Drop (Child);
            Drop (Parent);
            raise;
    end Read_Records;

    Stage      : C.Stage_Status;
    Frozen     : C.Freeze_Status;
    Execution  : C.Execution_Report;
    Members    : N.Initialization_Report;
    Node       : N.Node_ID;
    Result     : AML_Execute.Execution_Result;
    Errors     : AML_Decode.Integer_Value := 0;
    Known      : Boolean;
    Zero_Args  : constant AML_Execute.Arguments := [others => 0];

begin
    C.Stage_Table (Owner.all, 1, C.DSDT, Table, Stage);

    if Stage /= C.Staged then
        Emit ("UNSUPPORTED", "load", "stage " & Stage'Image);
        return;
    end if;

    C.Freeze_Catalog (Owner.all, Frozen);

    if Frozen /= C.Catalog_Frozen_OK then
        Emit ("BLOCKED", "load", "harness freeze " & Frozen'Image);
        return;
    end if;

    C.Execute_Frozen (Owner.all, Fuel, Execution, Access_Result);

    if Access_Result /= V.Available or else Execution.Modules.Outcome /= V.Modules_Completed then
        Emit (Refusal_Status (Execution.Modules.Failure), "module",
              "typed refusal; opcode is the last passive visit, not proof of cause",
              Execution.Modules.Failure);
        return;
    end if;

    C.Initialize_Members (Owner.all, Members, Access_Result);

    if Access_Result /= V.Available then
        Emit ("UNSUPPORTED", "members", "member initialization " & Access_Result'Image);
        return;
    end if;

    Node := Find ("MN00");

    if Access_Result /= V.Available or else Node = N.Root then
        Emit ("BLOCKED", "entry", "payload has no MN00 entry");
        return;
    end if;

    C.Invoke_Scalar (Owner.all, Node, Zero_Args, 0, Fuel, Result);

    --  Records stored before a failure still count, as they do in acpiexec.
    Read_Records;
    Integer_Observation ("ERRS", Errors, Known);

    if Result.Status /= AML_Execute.Returned then
        Emit (Refusal_Status (Result.Status), "MN00",
              "typed refusal; opcode is the last passive visit, not proof of cause",
              Result.Status, Errors);
    elsif not Known then
        Emit ("BLOCKED", "report", "payload has no ERRS", Result.Status);
    elsif Errors /= 0 or else Result.Value /= 0 or else Counts.Failed /= 0 then
        Emit ("FAIL", "report", "assertion errors or nonzero MN00", Result.Status, Errors, Result.Value);
    elsif not Records_Read or else Counts.Total = 0 then
        Emit ("BLOCKED", "report", "no status records", Result.Status, Errors, Result.Value);
    else
        Emit ("PASS", "report", "MN00 and ERRS zero; no FAIL record", Result.Status, Errors, Result.Value);
    end if;

exception
    when E : others =>
        if not Finalized then
            Ada.Text_IO.Put_Line
                ("ASLTS_RESULT {""status"":""BLOCKED"",""phase"":""harness"",""reason"":""harness exception " &
                 Escape (Ada.Exceptions.Exception_Name (E) & " " & Ada.Exceptions.Exception_Message (E)) & """}");
        end if;
end ASLTS_Corpus_Runner;
