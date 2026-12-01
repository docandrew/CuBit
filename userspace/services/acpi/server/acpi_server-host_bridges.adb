-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- acpi.svc's host-bridge windows (see the spec).
-------------------------------------------------------------------------------
pragma Ada_2022;

with AML.Exceptions;
with ACPI_Resource_Data;
with ACPI_Host_Bridge_Projection;
with ACPI_Host_Bridge_Resources;
with CuBit.Host_Bridge_Windows;
with ACPI_Server.Walks;

package body ACPI_Server.Host_Bridges
    with SPARK_Mode,
         Refined_State => (Bridge_State => (Roots, Total, Step, Device_Cursor, Waiting))
is

    use type AML.Value_Kind;
    use type Executions.Slot_Index;
    use type AML.Exceptions.Exception_Kind;

    package H renames ACPI_Host_Bridge_Resources;
    package Pr renames ACPI_Host_Bridge_Projection;
    package M renames CuBit.Host_Bridge_Windows;

    use type H.Collection_Status;
    use type Pr.Outcome;
    use type ACPI_Resource_Data.Item_Count;

    Seg_Name : constant AML.Name_Segment := Segment_Of ("_SEG");
    Bbn_Name : constant AML.Name_Segment := Segment_Of ("_BBN");
    Crs_Name : constant AML.Name_Segment := Segment_Of ("_CRS");

    First_Sequence : constant := 1;

    type Row_List    is array (1 .. Max_Rows) of W.Row;
    type Source_List is array (1 .. Max_Source) of Firmware_Tables.Byte;

    type Root is record
        Node   : Core.Node_Index := Core.No_Node;
        Info   : S.Header;
        Rows   : Row_List := [others => W.Empty_Row];
        Used   : Row_Count := 0;
        Source : Source_List := [others => 0];
        Length : Source_Length := 0;
    end record;

    type Root_List is array (Root_Index) of Root;

    Roots : Root_List := [others => (others => <>)];
    Total : Root_Count := 0;

    type Step_Kind is (Idle, Find, Read_Segment, Read_Bus, Read_Resources, Done);

    Step          : Step_Kind := Idle;
    Device_Cursor : Natural := 0;
    Waiting       : Executions.Slot_Index := Executions.No_Slot;

    function Count return Root_Count is (Total)
        with Refined_Global => (Input => Total);

    function Header (Index : Root_Index) return S.Header is (Roots (Index).Info)
        with Refined_Global => (Input => Roots, Proof_In => Total);

    function Rows_Of (Index : Root_Index) return Row_Count is (Roots (Index).Used)
        with Refined_Global => (Input => Roots, Proof_In => Total);

    function Row (Index : Root_Index; Number : Positive) return W.Row is (Roots (Index).Rows (Number))
        with Refined_Global => (Input => Roots, Proof_In => Total);

    function Source_Of (Index : Root_Index) return Source_Length is (Roots (Index).Length)
        with Refined_Global => (Input => Roots, Proof_In => Total);

    function Source_Byte (Index : Root_Index; Offset : Positive) return Firmware_Tables.Byte is
        (Roots (Index).Source (Offset))
        with Refined_Global => (Input => Roots, Proof_In => Total);

    function Node_Of (Index : Root_Index) return Core.Node_Index is (Roots (Index).Node)
        with Refined_Global => (Input => Roots, Proof_In => Total);

    procedure Start
        with Refined_Global => (In_Out => (Roots, Total, Step, Device_Cursor), Input => Waiting)
    is
    begin
        if Waiting /= Executions.No_Slot then
            return;   --  a pass is under way: it finishes first
        end if;

        Roots := [others => (others => <>)];
        Total := 0;
        Device_Cursor := 0;
        Step := Find;
    end Start;

    --  The current root's coordinate from _SEG or _BBN (absent: 0, as
    --  ACPI 6.5 says; a failed or non-Integer answer: not present).
    procedure Take_Coordinate (Item : Core.Value; Outcome : Executions.Status; Into : out S.Coordinate)
        with Global => null
    is
    begin
        Into := (if Outcome = AML.Exceptions.Ok and then Item.Kind = AML.Integer_Kind
                 then (Present => True, Value => Item.Number) else (Present => False, Value => 0));
    end Take_Coordinate;

    procedure Fail (R : in out Root; Reason : M.Failure_Reason)
        with Global => null
    is
    begin
        R.Info.State := M.Failed;
        R.Info.Reason := Reason;
        R.Rows := [others => W.Empty_Row];
        R.Used := 0;
    end Fail;

    --  The current root's _CRS: copied, decoded, projected.
    procedure Take_Resources (R : in out Root; Item : Core.Value; Outcome : Executions.Status)
        with Global => (Input => Executions.Data),
             Pre    => Machine.Data_Valid (Executions.Data)
    is
        Items  : H.Descriptor_List (1 .. Max_Rows);
        Report : H.Collection_Report;
        Result : Pr.Outcome;
        Length : Natural;
    begin
        if Outcome /= AML.Exceptions.Ok then
            Fail (R, M.Evaluation_Failed);
            return;
        elsif Item.Kind /= AML.Buffer_Kind or else not Machine.Is_Bytes (Item) then
            Fail (R, M.Wrong_Result_Type);
            return;
        end if;

        Length := Machine.Byte_Length (Executions.Data, Item);

        if Length > Max_Source then
            Fail (R, M.Capacity);
            return;
        end if;

        R.Length := Length;

        for I in 1 .. Length loop
            R.Source (I) := Firmware_Tables.Byte (Machine.Byte_Of (Executions.Data, Item, I - 1));
        end loop;

        H.Collect (Firmware_Tables.Bytes (R.Source (1 .. Length)), Items, Report);
        R.Info.Required_Descriptors := W.Word (Report.Required);

        case Report.Status is
            when H.Complete =>
                null;
            when H.Unsupported_Descriptor =>
                Fail (R, M.Unknown_Descriptor);
                return;
            when H.Insufficient_Capacity =>
                Fail (R, M.Capacity);
                return;
            when H.Invalid_Template | H.Invalid_Descriptor =>
                Fail (R, M.Malformed_Resource);
                return;
        end case;

        if Report.Count > ACPI_Resource_Data.Item_Count (Max_Rows) then
            Fail (R, M.Capacity);
            return;
        end if;

        declare
            Used : constant Row_Count := Row_Count (Report.Count);
            Data : W.Rows (1 .. Used);
        begin
            Pr.Project (Items, Report.Count, ACPI_Resource_Data.Byte_Count (Length), Data, Result);

            if Result /= Pr.Complete then
                Fail (R, (if Result = Pr.Insufficient_Capacity then M.Capacity else M.Malformed_Resource));
                return;
            end if;

            for I in Data'Range loop
                R.Rows (I) := Data (I);
            end loop;

            R.Used := Used;
            R.Info.State := M.Complete;
            R.Info.Reason := M.No_Failure;
        end;
    end Take_Resources;

    procedure Submit (Node : Core.Node_Index)
        with Global => (In_Out => Executions.Execution_State, Output => Waiting, Proof_In => Executions.Data),
             Pre    => Executions.Consistent,
             Post   => Executions.Consistent
    is
    begin
        Executions.Submit
            ((Kind => Executions.Setup_Work, Does => Executions.Evaluate_Node, Node => Node,
              Args => [others => Core.Uninitialized_Value], Count => 0, Table => Core.No_Object),
             Waiting);
    end Submit;

    procedure Advance (Finished : out Boolean)
        with Refined_Global => (In_Out => (Executions.Execution_State, Executions.Data, Roots, Total, Step,
                                           Device_Cursor, Waiting),
                                Input  => Devices.Device_State)
    is
        Item    : Core.Value;
        Outcome : Executions.Status;
        Node    : Core.Node_Index;
        Method  : AML.Name_Segment;
        Turns   : constant := Devices.Max_Devices + 4 * Max_Roots + 4;
    begin
        if Waiting /= Executions.No_Slot then
            if not Executions.Ended (Waiting) then
                Finished := False;
                return;
            end if;

            Executions.Take (Waiting, Item, Outcome);
            Waiting := Executions.No_Slot;

            if Total in Root_Index then
                case Step is
                    when Read_Segment =>
                        Take_Coordinate (Item, Outcome, Roots (Total).Info.Segment);
                        Step := Read_Bus;
                    when Read_Bus =>
                        Take_Coordinate (Item, Outcome, Roots (Total).Info.Base_Bus);
                        Step := Read_Resources;
                    when Read_Resources =>
                        Take_Resources (Roots (Total), Item, Outcome);
                        Step := Find;
                    when Idle | Find | Done =>
                        null;
                end case;
            end if;

            pragma Warnings
                (GNATprove, Off, "* is set by * but not used after the call",
                 Reason => "Release clears what it lets go");
            Executions.Release (Item);
            pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
        end if;

        for Turn in 1 .. Turns loop
            pragma Loop_Invariant (Executions.Consistent and then Waiting = Executions.No_Slot);

            case Step is
                when Idle | Done =>
                    exit;

                when Find =>
                    --  The next root bridge in the device table.
                    if Device_Cursor >= Devices.Count or else Total = Max_Roots then
                        Step := Done;
                    else
                        Device_Cursor := Device_Cursor + 1;

                        declare
                            Item_Of : constant Devices.Device := Devices.Get (Device_Cursor);
                        begin
                            if (Devices.Has (Item_Of, "PNP0A03") or else Devices.Has (Item_Of, "PNP0A08"))
                              and then Walks.Live (Item_Of.Node)
                            then
                                Total := Total + 1;
                                Roots (Total) :=
                                    (Node   => Item_Of.Node,
                                     Info   => (State    => M.Failed,
                                                Root_ID  => W.Word (Total),
                                                Sequence => First_Sequence,
                                                Segment  => (Present => True, Value => 0),
                                                Base_Bus => (Present => True, Value => 0),
                                                Required_Descriptors => 0,
                                                Reason   => M.Missing_Resources),
                                     others => <>);
                                Step := Read_Segment;
                            end if;
                        end;
                    end if;

                when Read_Segment | Read_Bus | Read_Resources =>
                    Method := (case Step is
                                   when Read_Segment => Seg_Name,
                                   when Read_Bus     => Bbn_Name,
                                   when others       => Crs_Name);
                    Node := (if Total in Root_Index then Walks.Child (Roots (Total).Node, Method) else Core.No_Node);

                    if Walks.Live (Node) then
                        Submit (Node);
                        Finished := False;
                        return;   --  started, or no room now: again next turn (the step stays)
                    end if;

                    --  Absent: _SEG and _BBN keep 0 (ACPI's default); no _CRS
                    --  leaves the root Failed, Missing_Resources.
                    Step := (case Step is
                                 when Read_Segment => Read_Bus,
                                 when Read_Bus     => Read_Resources,
                                 when others       => Find);
            end case;
        end loop;

        Finished := Step = Done;
    end Advance;

end ACPI_Server.Host_Bridges;
