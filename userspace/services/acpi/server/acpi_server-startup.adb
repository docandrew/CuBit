-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- acpi.svc's startup walk (see the spec for the order and rules).
-------------------------------------------------------------------------------
pragma Ada_2022;

with AML.Exceptions;

package body ACPI_Server.Startup
    with SPARK_Mode,
         Refined_State => (Startup_State => (Tables, Table_Count, Next_Table, Now, Cursor, Cursor_Generation,
                                             Device_Step, Waiting, Waiting_For, Sta_Known, Sta_Flags, Has_Ini))
is

    use type AML.Value_Kind;
    use type AML.Name_Segment;
    use type AML.Exceptions.Exception_Kind;
    use type Executions.Slot_Index;
    use type Core.Node_Generation;

    package Names renames Machine.Names;

    ---------------------------------------------------------------------------
    --  Names and values the walk looks for.
    ---------------------------------------------------------------------------

    function Segment (Name : String) return AML.Name_Segment is
        (AML.Name_Segment (Character'Pos (Name (Name'First)))
         + AML.Name_Segment (Character'Pos (Name (Name'First + 1))) * 2 ** 8
         + AML.Name_Segment (Character'Pos (Name (Name'First + 2))) * 2 ** 16
         + AML.Name_Segment (Character'Pos (Name (Name'First + 3))) * 2 ** 24)
        with Pre => Name'Length = 4;

    Ini_Name : constant AML.Name_Segment := Segment ("_INI");
    Sta_Name : constant AML.Name_Segment := Segment ("_STA");
    Reg_Name : constant AML.Name_Segment := Segment ("_REG");
    Bus_Name : constant AML.Name_Segment := Segment ("_SB_");

    --  _STA's bits (ACPI 6.5, 6.3.7).
    Present_Bit     : constant AML.Word := 16#01#;
    Functioning_Bit : constant AML.Word := 16#08#;

    --  _STA absent: present, enabled, shown, functioning (ACPICA's
    --  ACPI_UINT32_MAX, whose low bits say as much).
    Default_Status : constant AML.Word := 16#0F#;

    --  _REG's arguments (ACPI 6.5, 6.5.4): the space, and connect.
    PCI_Config_Space : constant AML.Word := 2;
    Connect          : constant AML.Word := 1;

    ---------------------------------------------------------------------------
    --  The state.
    ---------------------------------------------------------------------------

    subtype Table_Count_Type is Natural range 0 .. Max_Tables;
    subtype Table_Number is Positive range 1 .. Max_Tables;

    type Table_List is array (Table_Number) of Core.Object_Index;

    Tables      : Table_List := [others => Core.No_Object];
    Table_Count : Table_Count_Type := 0;
    Next_Table  : Positive range 1 .. Max_Tables + 1 := 1;

    type Phase is (Loading, Marking, Root_Init, Bus_Init, Regions, Devices, Walked);

    Now : Phase := Loading;

    --  The walk's place (Regions, Devices) and its generation then: a node
    --  removed meanwhile (an _INI unloaded its table) ends the walk.
    Cursor            : Core.Node_Index := Core.No_Node;
    Cursor_Generation : Core.Node_Generation := 0;

    --  At the cursor's device: to look at; its _STA running; its _INI running.
    type Step_Kind is (Visit, Awaiting_Status, Awaiting_Init);

    Device_Step : Step_Kind := Visit;

    --  The execution the walk waits for, and what it runs.
    type Purpose is (Nothing, Table_Load, Init, Region_Connect, Status_Read);

    Waiting     : Executions.Slot_Index := Executions.No_Slot;
    Waiting_For : Purpose := Nothing;

    --  The last _STA's outcome (Sta_Known False: it failed).
    Sta_Known : Boolean := False;
    Sta_Flags : AML.Word := 0;

    --  Whether an _INI lies in a node's subtree.
    type Node_Flags is array (Core.Node_Id) of Boolean;

    Has_Ini : Node_Flags := [others => False];

    ---------------------------------------------------------------------------
    --  The namespace, read.
    ---------------------------------------------------------------------------

    function Live (Node : Core.Node_Index) return Boolean is
        (Node /= Core.No_Node and then Names.Is_Live (Executions.Data.Space, Node))
        with Global => (Input => Executions.Data);

    function Is_Device (Node : Core.Node_Id) return Boolean is
        (Machine.Kind_Of (Executions.Data, Node) in AML.Device_Kind | AML.Processor_Kind | AML.Thermal_Zone_Kind)
        with Global => (Input => Executions.Data);

    function Child (Node : Core.Node_Id; Name : AML.Name_Segment) return Core.Node_Index is
        (Names.Child (Executions.Data.Space, Node, Name))
        with Global => (Input => Executions.Data);

    --  The node after Node depth first: its first child (when Descend),
    --  else the next sibling of it or of its nearest ancestor that has one;
    --  No_Node at the end.
    function Following (Node : Core.Node_Id; Descend : Boolean) return Core.Node_Index
        with Global => (Input => Executions.Data)
    is
        At_Node : Core.Node_Index := Node;
    begin
        if Descend and then Names.First_Child (Executions.Data.Space, Node) /= Core.No_Node then
            return Names.First_Child (Executions.Data.Space, Node);
        end if;

        for Climb in Core.Node_Id loop
            pragma Unreferenced (Climb);
            exit when At_Node = Core.No_Node or else At_Node = Names.Root;

            if Names.Next_Sibling (Executions.Data.Space, At_Node) /= Core.No_Node then
                return Names.Next_Sibling (Executions.Data.Space, At_Node);
            end if;

            At_Node := Names.Parent_Of (Executions.Data.Space, At_Node);
        end loop;

        return Core.No_Node;
    end Following;

    procedure Move_To (Node : Core.Node_Index)
        with Global => (Input => Executions.Data, Output => (Cursor, Cursor_Generation))
    is
    begin
        Cursor := Node;
        Cursor_Generation := (if Node = Core.No_Node then 0 else Names.Generation_Of (Executions.Data.Space, Node));
    end Move_To;

    --  Whether the cursor still names the node it was put on.
    function Cursor_Holds return Boolean is
        (Live (Cursor) and then Names.Generation_Of (Executions.Data.Space, Cursor) = Cursor_Generation)
        with Global => (Input => (Executions.Data, Cursor, Cursor_Generation));

    --  Marks every node with an _INI in its subtree: each _INI under a
    --  device marks its ancestors (ACPICA's AcpiNsFindIniMethods).
    procedure Mark_Subtrees
        with Global => (Input => Executions.Data, In_Out => Has_Ini)
    is
        Node : Core.Node_Index := Names.Root;
        Up   : Core.Node_Index;
    begin
        for Visit in Core.Node_Id loop
            pragma Unreferenced (Visit);
            exit when Node = Core.No_Node;

            if Live (Node) and then Names.Name_Of (Executions.Data.Space, Node) = Ini_Name then
                Up := Names.Parent_Of (Executions.Data.Space, Node);

                if Up /= Core.No_Node and then Is_Device (Up) then
                    for Climb in Core.Node_Id loop
                        pragma Unreferenced (Climb);
                        exit when Up = Core.No_Node or else Has_Ini (Up);
                        Has_Ini (Up) := True;
                        Up := Names.Parent_Of (Executions.Data.Space, Up);
                    end loop;
                end if;
            end if;

            Node := Following (Node, Descend => True);
        end loop;
    end Mark_Subtrees;

    ---------------------------------------------------------------------------
    --  Starting executions.
    ---------------------------------------------------------------------------

    --  Starts Node's evaluation (Started False: no execution is free now).
    procedure Start
        (Node    : Core.Node_Id;
         Args    : Machine.Arg_Values;
         Count   : Machine.Arg_Count;
         For_It  : Purpose;
         Started : out Boolean)
        with Global => (In_Out => (Executions.Execution_State, Waiting, Waiting_For), Proof_In => Executions.Data),
             Pre    => Executions.Consistent,
             Post   => Executions.Consistent
    is
        Taken : Executions.Slot_Index;
    begin
        Executions.Submit
            ((Kind => Executions.Setup_Work, Does => Executions.Evaluate_Node, Node => Node, Args => Args,
              Count => Count, Table => Core.No_Object),
             Taken);
        Started := Taken /= Executions.No_Slot;

        if Started then
            Waiting := Taken;
            Waiting_For := For_It;
        end if;
    end Start;

    No_Args : constant Machine.Arg_Values := [others => Core.Uninitialized_Value];

    ---------------------------------------------------------------------------
    --  The phases.
    ---------------------------------------------------------------------------

    --  Each table's module-level code, in order.
    procedure Load_Next (Started : out Boolean)
        with Global => (In_Out   => (Executions.Execution_State, Waiting, Waiting_For, Next_Table, Now),
                        Input    => (Tables, Table_Count),
                        Proof_In => Executions.Data),
             Pre    => Executions.Consistent,
             Post   => Executions.Consistent
    is
        Taken : Executions.Slot_Index;
    begin
        Started := False;

        if Next_Table > Table_Count then
            Now := Marking;
            return;
        end if;

        Executions.Submit
            ((Kind => Executions.Setup_Work, Does => Executions.Load_Code, Node => Core.No_Node, Args => No_Args,
              Count => 0, Table => Tables (Next_Table)),
             Taken);

        if Taken /= Executions.No_Slot then
            Waiting := Taken;
            Waiting_For := Table_Load;
            Next_Table := Next_Table + 1;
            Started := True;
        end if;
    end Load_Next;

    --  \_INI, then \_SB._INI.
    procedure Run_Init (Scope : Core.Node_Index; Next : Phase; Started : out Boolean)
        with Global => (In_Out => (Executions.Execution_State, Waiting, Waiting_For, Now), Input => Executions.Data),
             Pre    => Executions.Consistent,
             Post   => Executions.Consistent
    is
        Method : constant Core.Node_Index := (if Live (Scope) then Child (Scope, Ini_Name) else Core.No_Node);
    begin
        Started := False;

        if Live (Method) then
            Start (Method, No_Args, 0, Init, Started);

            if not Started then
                return;   --  no execution free: the same step next time
            end if;
        end if;

        Now := Next;
    end Run_Init;

    --  The next PCI_Config region whose scope has a _REG, from the cursor:
    --  its _REG (PCI_Config, connect).
    procedure Connect_Next (Started : out Boolean)
        with Global => (In_Out => (Executions.Execution_State, Waiting, Waiting_For, Now, Cursor,
                                   Cursor_Generation, Device_Step, ACPI_Server_Platform.Hardware),
                        Input  => Executions.Data),
             Pre    => Executions.Consistent,
             Post   => Executions.Consistent
    is
        Scope : Core.Node_Index;
        Reg   : Core.Node_Index;
    begin
        Started := False;

        for Look in Core.Node_Id loop
            pragma Unreferenced (Look);
            pragma Loop_Invariant (Executions.Consistent);

            if Cursor = Core.No_Node or else not Cursor_Holds then
                if Cursor /= Core.No_Node then
                    ACPI_Server_Platform.Log ("ACPI: a region the _REG walk stood on was removed; the walk goes on");
                end if;

                --  The devices next, from the root.
                Move_To (Names.Root);
                Device_Step := Visit;
                Now := Devices;
                return;
            end if;

            if Machine.Region_Space_Of (Executions.Data, Cursor) = PCI_Config_Space then
                Scope := Names.Parent_Of (Executions.Data.Space, Cursor);
                Reg := (if Live (Scope) then Child (Scope, Reg_Name) else Core.No_Node);

                if Live (Reg) then
                    Start
                        (Reg,
                         [0 => Core.Integer_Value (PCI_Config_Space), 1 => Core.Integer_Value (Connect),
                          others => Core.Uninitialized_Value],
                         2, Region_Connect, Started);

                    if not Started then
                        return;
                    end if;

                    Move_To (Following (Cursor, Descend => True));
                    return;
                end if;
            end if;

            Move_To (Following (Cursor, Descend => True));
        end loop;
    end Connect_Next;

    --  The device walk, from the cursor: the next device's _STA, then its
    --  _INI, as ACPICA's AcpiNsInitOneDevice.
    procedure Device_Next (Started : out Boolean)
        with Global => (In_Out => (Executions.Execution_State, Waiting, Waiting_For, Now, Cursor,
                                   Cursor_Generation, Device_Step, Sta_Known, Sta_Flags,
                                   ACPI_Server_Platform.Hardware),
                        Input  => (Has_Ini, Executions.Data)),
             Pre    => Executions.Consistent,
             Post   => Executions.Consistent
    is
        Method : Core.Node_Index;
    begin
        Started := False;

        for Look in Core.Node_Id loop
            pragma Unreferenced (Look);
            pragma Loop_Invariant (Executions.Consistent);

            if Cursor = Core.No_Node then
                Now := Walked;
                return;
            elsif not Cursor_Holds then
                ACPI_Server_Platform.Log ("ACPI: a device the startup walk stood on was removed; the walk stops");
                Now := Walked;
                return;
            end if;

            case Device_Step is
                when Visit =>
                    if not Is_Device (Cursor) then
                        Move_To (Following (Cursor, Descend => True));
                    elsif not Has_Ini (Cursor) then
                        Move_To (Following (Cursor, Descend => False));
                    else
                        Method := Child (Cursor, Sta_Name);

                        if Live (Method) then
                            Start (Method, No_Args, 0, Status_Read, Started);

                            if Started then
                                Device_Step := Awaiting_Status;
                            end if;

                            return;
                        end if;

                        Sta_Known := True;
                        Sta_Flags := Default_Status;
                        Device_Step := Awaiting_Status;
                    end if;

                when Awaiting_Status =>
                    if not Sta_Known then
                        --  _STA failed: the children are walked, no _INI.
                        Device_Step := Visit;
                        Move_To (Following (Cursor, Descend => True));
                    elsif (Sta_Flags and Present_Bit) = 0 then
                        Device_Step := Visit;
                        Move_To (Following (Cursor, Descend => (Sta_Flags and Functioning_Bit) /= 0));
                    elsif Names.Name_Of (Executions.Data.Space, Cursor) = Bus_Name
                      and then Names.Parent_Of (Executions.Data.Space, Cursor) = Names.Root
                    then
                        --  \_SB's own _INI ran before the walk.
                        Device_Step := Visit;
                        Move_To (Following (Cursor, Descend => True));
                    else
                        Method := Child (Cursor, Ini_Name);

                        if Live (Method) then
                            Start (Method, No_Args, 0, Init, Started);

                            if Started then
                                Device_Step := Awaiting_Init;
                            end if;

                            return;
                        end if;

                        Device_Step := Visit;
                        Move_To (Following (Cursor, Descend => True));
                    end if;

                when Awaiting_Init =>
                    Device_Step := Visit;
                    Move_To (Following (Cursor, Descend => True));
            end case;
        end loop;
    end Device_Next;

    --  What the execution the walk waited for left.
    procedure Collect (Result : Core.Value; Outcome : Executions.Status)
        with Global => (Input => Waiting_For, Output => (Sta_Known, Sta_Flags),
                        In_Out => ACPI_Server_Platform.Hardware)
    is
    begin
        Sta_Known := Outcome = AML.Exceptions.Ok and then Result.Kind = AML.Integer_Kind;
        Sta_Flags := (if Sta_Known then Result.Number else 0);

        if Outcome /= AML.Exceptions.Ok then
            case Waiting_For is
                when Table_Load =>
                    ACPI_Server_Platform.Log ("ACPI: a table's load failed: " & AML.Exceptions.Name (Outcome));
                when Init =>
                    ACPI_Server_Platform.Log ("ACPI: an _INI failed: " & AML.Exceptions.Name (Outcome));
                when Region_Connect =>
                    ACPI_Server_Platform.Log ("ACPI: a _REG failed: " & AML.Exceptions.Name (Outcome));
                when Status_Read | Nothing =>
                    null;
            end case;
        end if;
    end Collect;

    ---------------------------------------------------------------------------

    procedure Add_Table (Handle : Core.Object_Index; Accepted : out Boolean)
        with Refined_Global => (In_Out => (Tables, Table_Count))
    is
    begin
        Accepted := Table_Count < Max_Tables;

        if Accepted then
            Table_Count := Table_Count + 1;
            Tables (Table_Count) := Handle;
        end if;
    end Add_Table;

    --  Phase changes in one Advance, at most: Loading, Marking, Root_Init,
    --  Bus_Init, Regions, Devices, Walked.
    Most_Phases : constant := 7;

    procedure Advance (Finished : out Boolean) is
        Result  : Core.Value;
        Outcome : Executions.Status;
        Started : Boolean := False;
    begin
        if Waiting /= Executions.No_Slot then
            if not Executions.Ended (Waiting) then
                Finished := False;
                return;
            end if;

            Executions.Take (Waiting, Result, Outcome);
            Collect (Result, Outcome);
            pragma Warnings
                (GNATprove, Off, "* is set by * but not used after the call",
                 Reason => "Release clears what it lets go");
            Executions.Release (Result);
            pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
            Waiting := Executions.No_Slot;
            Waiting_For := Nothing;
        end if;

        for Turn in 1 .. Most_Phases loop
            pragma Unreferenced (Turn);
            pragma Loop_Invariant (Executions.Consistent);

            case Now is
                when Loading =>
                    Load_Next (Started);
                when Marking =>
                    Mark_Subtrees;
                    Now := Root_Init;
                when Root_Init =>
                    Run_Init (Names.Root, Bus_Init, Started);
                when Bus_Init =>
                    Run_Init (Child (Names.Root, Bus_Name), Regions, Started);

                    if Now = Regions then
                        Move_To (Names.Root);
                    end if;
                when Regions =>
                    Connect_Next (Started);
                when Devices =>
                    Device_Next (Started);
                when Walked =>
                    null;
            end case;

            exit when Started or else Now = Walked;
        end loop;

        Finished := Now = Walked;
    end Advance;

    function Done return Boolean is (Now = Walked)
        with Refined_Global => (Input => Now);

end ACPI_Server.Startup;
