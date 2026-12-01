-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- acpi.svc's PCI routes (see the spec for the rules, ACPICA's).
-------------------------------------------------------------------------------
pragma Ada_2022;

with AML.Exceptions;

package body ACPI_Server.Routes
    with SPARK_Mode,
         Refined_State => (Route_State => (Now, Region, Region_Generation, Probe, Root_Bridge, Segment, Bus_Raw,
                                           Device_Raw, Func_Raw, Bus_Number, Is_Bridge, Path, Path_Count, Path_At,
                                           Asked, Waiting, Waiting_For, Last_Matches, Last_Ok, Last_Number))
is

    use type AML.Value_Kind;
    use type AML.Byte;
    use type AML.Exceptions.Exception_Kind;
    use type Executions.Slot_Index;

    package Names renames Machine.Names;
    package Platform renames ACPI_Server_Platform;

    Hid_Name : constant AML.Name_Segment := Segment_Of ("_HID");
    Cid_Name : constant AML.Name_Segment := Segment_Of ("_CID");
    Adr_Name : constant AML.Name_Segment := Segment_Of ("_ADR");
    Seg_Name : constant AML.Name_Segment := Segment_Of ("_SEG");
    Bbn_Name : constant AML.Name_Segment := Segment_Of ("_BBN");

    --  PCI and PCI Express root bridges (ACPICA's PCI_ROOT_HID_STRING and
    --  PCI_EXPRESS_ROOT_HID_STRING), as text and as EISA IDs: PNP0A03 and
    --  PNP0A08 compressed (ACPI 6.5, 19.3.4: "PNP" in 15 bits, then the hex
    --  digits, little-endian; PNP0A08 is 16#080AD041#, as the q35 DSDT's
    --  _HID evaluates).
    PCI_Root_Text     : constant String := "PNP0A03";
    PCI_Root_Eisa     : constant AML.Word := 16#030A_D041#;
    Express_Root_Text : constant String := "PNP0A08";
    Express_Root_Eisa : constant AML.Word := 16#080A_D041#;

    --  A PCI configuration header (PCI Local Bus 3.0, 6.1).
    Header_Type_Offset    : constant := 16#0E#;
    Header_Type_Mask      : constant AML.Byte := 16#7F#;
    PCI_Bridge_Header     : constant AML.Byte := 16#01#;
    CardBus_Bridge_Header : constant AML.Byte := 16#02#;
    Primary_Bus_Offset    : constant := 16#18#;
    Secondary_Bus_Offset  : constant := 16#19#;

    Word_Half : constant := 2 ** 16;   --  an _ADR: device in the high half of its low 32 bits, function the low

    subtype Half is Natural range 0 .. Word_Half - 1;

    ---------------------------------------------------------------------------
    --  The state.
    ---------------------------------------------------------------------------

    --  Each Ask_ stage starts an evaluation (or skips it); its Got_ stage
    --  takes what came back.
    type Stage is
        (Idle, Ask_Hid, Got_Hid, Ask_Cid, Got_Cid, Ask_Device_Adr, Got_Device_Adr, Ask_Seg, Got_Seg, Ask_Bbn,
         Got_Bbn, Begin_Path, Ask_Path, Got_Path);

    Now : Stage := Idle;

    Region            : Core.Node_Index := Core.No_Node;
    Region_Generation : AML.Word := 0;

    Probe       : Core.Node_Index := Core.No_Node;   --  the ancestor being asked whether it is the root bridge
    Root_Bridge : Core.Node_Index := Core.No_Node;

    Segment    : AML.Word := 0;
    Bus_Raw    : Half := 0;
    Device_Raw : Half := 0;
    Func_Raw   : Half := 0;
    Bus_Number : Half := 0;   --  the bus a bridge above leads to
    Is_Bridge  : Boolean := True;

    subtype Path_Count_Type is Natural range 0 .. Max_Path;
    subtype Path_Index is Positive range 1 .. Max_Path;

    --  From the region's scope up to below the root bridge: walked from
    --  Path_Count down to 1, top down.
    type Path_List is array (Path_Index) of Core.Node_Index;

    Path       : Path_List := [others => Core.No_Node];
    Path_Count : Path_Count_Type := 0;
    Path_At    : Path_Count_Type := 0;
    Asked      : Path_Index := Path_Index'First;   --  the path node whose _ADR is being evaluated

    type Purpose is (Nothing, Id, Number);

    Waiting     : Executions.Slot_Index := Executions.No_Slot;
    Waiting_For : Purpose := Nothing;

    --  What the last evaluation gave: a root bridge's ID (Hid, Cid), or an
    --  integer (Number).
    Last_Matches : Boolean := False;
    Last_Ok      : Boolean := False;
    Last_Number  : AML.Word := 0;

    ---------------------------------------------------------------------------

    function Live (Node : Core.Node_Index) return Boolean is
        (Node /= Core.No_Node and then Names.Is_Live (Executions.Data.Space, Node))
        with Global => (Input => Executions.Data);

    function Child (Node : Core.Node_Index; Name : AML.Name_Segment) return Core.Node_Index is
        (if Live (Node) then Names.Child (Executions.Data.Space, Node, Name) else Core.No_Node)
        with Global => (Input => Executions.Data);

    function Parent (Node : Core.Node_Index) return Core.Node_Index is
        (if Live (Node) then Names.Parent_Of (Executions.Data.Space, Node) else Core.No_Node)
        with Global => (Input => Executions.Data);

    function Region_Holds return Boolean is
        (Live (Region) and then AML.Word (Names.Generation_Of (Executions.Data.Space, Region)) = Region_Generation)
        with Global => (Input => (Executions.Data, Region, Region_Generation));

    --  Evaluates Node (Started False: no execution is free now).
    procedure Start (Node : Core.Node_Id; For_It : Purpose; Started : out Boolean)
        with Global => (In_Out => (Executions.Execution_State, Waiting, Waiting_For), Proof_In => Executions.Data),
             Pre    => Executions.Consistent,
             Post   => Executions.Consistent
    is
        Taken : Executions.Slot_Index;
    begin
        Executions.Submit
            ((Kind => Executions.Event_Work, Does => Executions.Evaluate_Node, Node => Node,
              Args => [others => Core.Uninitialized_Value], Count => 0, Table => Core.No_Object),
             Taken);
        Started := Taken /= Executions.No_Slot;

        if Started then
            Waiting := Taken;
            Waiting_For := For_It;
        end if;
    end Start;

    --  Ends the route: given (Set_Route) or refused.
    procedure Finish (Give : Boolean)
        with Global => (In_Out => Platform.Hardware, Output => Now,
                        Input  => (Region, Region_Generation, Segment, Bus_Raw, Device_Raw, Func_Raw))
    is
    begin
        if Give
          and then Bus_Raw <= Platform.Max_Bus and then Device_Raw <= Platform.Max_Device
          and then Func_Raw <= Platform.Max_Function
        then
            Platform.Set_Route
                (Region, Region_Generation,
                 (Segment => Segment, Bus => Bus_Raw, Device => Device_Raw, Func => Func_Raw));
        else
            Platform.Refuse_Route (Region, Region_Generation);
        end if;

        Now := Idle;
    end Finish;

    --  A bridge's configuration byte, on the route found so far.
    procedure Read_Byte (Offset : Natural; Datum : out AML.Byte; Done : out Boolean)
        with Global => (In_Out => Platform.Hardware, Input => (Segment, Bus_Raw, Device_Raw, Func_Raw))
    is
    begin
        Datum := 0;
        Done := False;

        if Bus_Raw <= Platform.Max_Bus and then Device_Raw <= Platform.Max_Device
          and then Func_Raw <= Platform.Max_Function
        then
            Platform.Read_Config_Byte
                ((Segment => Segment, Bus => Bus_Raw, Device => Device_Raw, Func => Func_Raw), Offset, Datum, Done);
        end if;
    end Read_Byte;

    --  One node of the path, its _ADR known (AcpiHwGetPciDeviceInfo): the
    --  function, on the bus a bridge above leads to; and, a bridge itself,
    --  the buses it joins. Read False: a configuration byte could not be read.
    procedure Take_Address (Adr : AML.Word; Read : out Boolean)
        with Global => (In_Out => (Platform.Hardware, Bus_Raw, Bus_Number, Is_Bridge),
                        Output => (Device_Raw, Func_Raw),
                        Input  => Segment)
    is
        Header    : AML.Byte;
        Primary   : AML.Byte;
        Secondary : AML.Byte;
    begin
        Device_Raw := Half ((Adr / Word_Half) mod Word_Half);
        Func_Raw := Half (Adr mod Word_Half);

        if Is_Bridge then
            Bus_Raw := Bus_Number;
        end if;

        Is_Bridge := False;
        Read_Byte (Header_Type_Offset, Header, Read);

        if not Read or else (Header and Header_Type_Mask) not in PCI_Bridge_Header | CardBus_Bridge_Header then
            return;
        end if;

        Read_Byte (Primary_Bus_Offset, Primary, Read);

        if not Read then
            return;
        end if;

        Is_Bridge := True;
        Bus_Raw := Half (Primary);
        Read_Byte (Secondary_Bus_Offset, Secondary, Read);
        Bus_Number := Half (Secondary);
    end Take_Address;

    --  What the evaluation the route waited for gave.
    procedure Collect (Result : Core.Value; Outcome : Executions.Status)
        with Global => (Input => (Waiting_For, Executions.Data), Output => (Last_Matches, Last_Ok, Last_Number)),
             Pre    => Machine.Data_Valid (Executions.Data)
    is
        Ok : constant Boolean := Outcome = AML.Exceptions.Ok;
    begin
        Last_Matches :=
            Ok and then Waiting_For = Id
            and then (Machine.Has_Id (Executions.Data, Result, PCI_Root_Eisa, PCI_Root_Text)
                      or else Machine.Has_Id (Executions.Data, Result, Express_Root_Eisa, Express_Root_Text));
        Last_Ok := Ok and then (if Waiting_For = Number then Result.Kind = AML.Integer_Kind);
        Last_Number := (if Last_Ok and then Result.Kind = AML.Integer_Kind then Result.Number else 0);
    end Collect;

    --  The path from the region's scope up to below the root bridge (Built
    --  False: longer than Max_Path, or broken).
    procedure Build_Path (Built : out Boolean)
        with Global => (Input => (Executions.Data, Region, Root_Bridge), Output => (Path, Path_Count, Path_At))
    is
        Node : Core.Node_Index := Parent (Region);
    begin
        Path := [others => Core.No_Node];
        Path_Count := 0;
        Path_At := 0;
        Built := False;

        for Step in 0 .. Max_Path loop
            pragma Unreferenced (Step);

            if Node = Root_Bridge then
                Path_At := Path_Count;
                Built := True;
                return;
            elsif not Live (Node) or else Path_Count = Max_Path then
                return;
            end if;

            Path_Count := Path_Count + 1;
            Path (Path_Count) := Node;
            Node := Parent (Node);
        end loop;
    end Build_Path;

    --  The region's nearest Device (ACPICA's PciDeviceNode).
    function Region_Device return Core.Node_Index
        with Global => (Input => (Executions.Data, Region))
    is
        Node : Core.Node_Index := Parent (Region);
    begin
        for Step in Core.Node_Id loop
            pragma Unreferenced (Step);
            exit when not Live (Node);

            if Machine.Kind_Of (Executions.Data, Node) = AML.Device_Kind then
                return Node;
            end if;

            Node := Parent (Node);
        end loop;

        return Core.No_Node;
    end Region_Device;

    --  Evaluates the child Name of Node if it has one (Started), going to
    --  Got if it started, to Skip_To if there is none to evaluate (Blocked:
    --  there is one, but no execution is free now).
    procedure Ask
        (Node    : Core.Node_Index;
         Name    : AML.Name_Segment;
         For_It  : Purpose;
         Got     : Stage;
         Skip_To : Stage;
         Started : out Boolean;
         Blocked : out Boolean)
        with Global => (In_Out => (Executions.Execution_State, Waiting, Waiting_For, Now),
                        Input  => Executions.Data),
             Pre    => Executions.Consistent,
             Post   => Executions.Consistent
    is
        Item : constant Core.Node_Index := Child (Node, Name);
    begin
        Started := False;
        Blocked := False;

        if Item /= Core.No_Node and then Live (Item) then
            Start (Item, For_It, Started);
            Blocked := not Started;

            if Started then
                Now := Got;
            end if;
        else
            Now := Skip_To;
        end if;
    end Ask;

    --  Climbs to the next ancestor to ask whether it is the root bridge.
    procedure Climb
        with Global => (In_Out => Probe, Output => Now, Input => Executions.Data)
    is
    begin
        Probe := Parent (Probe);
        Now := Ask_Hid;
    end Climb;

    --  One move of the route's setup (Started: an evaluation began; Quiet:
    --  nothing to do now: no route is wanted, or no execution is free).
    procedure Step_Once (Started : out Boolean; Quiet : out Boolean)
        with Global => (In_Out => (Executions.Execution_State, Waiting, Waiting_For, Platform.Hardware, Now, Region,
                                   Region_Generation, Probe, Root_Bridge, Segment, Bus_Raw, Device_Raw, Func_Raw,
                                   Bus_Number, Is_Bridge, Path, Path_Count, Path_At, Asked),
                        Input  => (Executions.Data, Last_Matches, Last_Ok, Last_Number)),
             Pre    => Executions.Consistent,
             Post   => Executions.Consistent
    is
        Wanted        : Boolean;
        Done          : Boolean;
        Wanted_Region : Natural;
    begin
        Started := False;
        Quiet := False;

        if Now /= Idle and then not Region_Holds then
            Platform.Refuse_Route (Region, Region_Generation);   --  the region went meanwhile
            Now := Idle;
            return;
        end if;

        case Now is
            when Idle =>
                Platform.Wanted_Route (Wanted_Region, Region_Generation, Wanted);
                Region := (if Wanted_Region <= Core.Node_Index'Last then Wanted_Region else Core.No_Node);

                if not Wanted then
                    Quiet := True;
                elsif not Region_Holds then
                    Platform.Refuse_Route (Wanted_Region, Region_Generation);   --  no such region (now)
                else
                    Probe := Parent (Region);
                    Root_Bridge := Core.No_Node;
                    Segment := 0;
                    Bus_Raw := 0;
                    Device_Raw := 0;
                    Func_Raw := 0;
                    Now := Ask_Hid;
                end if;

            --  The root bridge: the nearest ancestor whose _HID, or one of
            --  whose _CIDs when its _HID does not match, is a PCI root's.
            when Ask_Hid =>
                if not Live (Probe) or else Probe = Names.Root then
                    Root_Bridge := Names.Root;
                    Now := Ask_Device_Adr;
                elsif Live (Child (Probe, Hid_Name)) then
                    Ask (Probe, Hid_Name, Id, Got_Hid, Ask_Hid, Started, Quiet);
                else
                    Climb;   --  no _HID: not a root bridge
                end if;

            when Got_Hid =>
                if Last_Matches then
                    Root_Bridge := Probe;
                    Now := Ask_Device_Adr;
                elsif Last_Ok then
                    Now := Ask_Cid;
                else
                    Climb;   --  _HID failed: not a root bridge
                end if;

            when Ask_Cid =>
                if Live (Child (Probe, Cid_Name)) then
                    Ask (Probe, Cid_Name, Id, Got_Cid, Ask_Cid, Started, Quiet);
                else
                    Climb;
                end if;

            when Got_Cid =>
                if Last_Matches then
                    Root_Bridge := Probe;
                    Now := Ask_Device_Adr;
                else
                    Climb;
                end if;

            --  Device and function from the region's nearest Device.
            when Ask_Device_Adr =>
                if Region_Device = Core.No_Node then
                    Finish (Give => False);   --  ACPICA: AE_AML_OPERAND_TYPE
                else
                    Ask (Region_Device, Adr_Name, Number, Got_Device_Adr, Ask_Seg, Started, Quiet);
                end if;

            when Got_Device_Adr =>
                if Last_Ok then
                    Device_Raw := Half ((Last_Number / Word_Half) mod Word_Half);
                    Func_Raw := Half (Last_Number mod Word_Half);
                end if;

                Now := Ask_Seg;

            --  Segment and bus from the root bridge.
            when Ask_Seg =>
                Ask (Root_Bridge, Seg_Name, Number, Got_Seg, Ask_Bbn, Started, Quiet);

            when Got_Seg =>
                if Last_Ok then
                    Segment := Last_Number mod Word_Half;
                end if;

                Now := Ask_Bbn;

            when Ask_Bbn =>
                Ask (Root_Bridge, Bbn_Name, Number, Got_Bbn, Begin_Path, Started, Quiet);

            when Got_Bbn =>
                if Last_Ok then
                    Bus_Raw := Half (Last_Number mod Word_Half);
                end if;

                Now := Begin_Path;

            --  Down through any bridges between (AcpiHwDerivePciId).
            when Begin_Path =>
                Build_Path (Done);

                if Done then
                    Bus_Number := Bus_Raw;
                    Is_Bridge := True;
                    Now := Ask_Path;
                else
                    Finish (Give => False);
                end if;

            when Ask_Path =>
                if Path_At = 0 then
                    Finish (Give => True);
                elsif Path (Path_At) = Core.No_Node
                  or else Machine.Kind_Of (Executions.Data, Path (Path_At)) /= AML.Device_Kind
                then
                    Path_At := Path_At - 1;   --  only Devices are functions
                else
                    Asked := Path_At;
                    Ask (Path (Path_At), Adr_Name, Number, Got_Path, Ask_Path, Started, Quiet);

                    if Now = Ask_Path and then not Quiet then
                        Path_At := Path_At - 1;   --  no _ADR: passed over
                    end if;
                end if;

            when Got_Path =>
                if Last_Ok then
                    Take_Address (Last_Number, Done);

                    if not Done then
                        Finish (Give => False);
                        return;
                    end if;
                end if;

                Path_At := Asked - 1;
                Now := Ask_Path;
        end case;
    end Step_Once;

    --  Moves in one Advance, at most: a route's setup takes some per
    --  ancestor and per path node, each bounded.
    Most_Moves : constant := 4 * Max_Path + 64;

    procedure Advance
        with Refined_Global => (In_Out => (Executions.Execution_State, Executions.Data, Platform.Hardware, Now,
                                           Region, Region_Generation, Probe, Root_Bridge, Segment, Bus_Raw,
                                           Device_Raw, Func_Raw, Bus_Number, Is_Bridge, Path, Path_Count, Path_At,
                                           Asked, Waiting, Waiting_For, Last_Matches, Last_Ok, Last_Number))
    is
        Result  : Core.Value;
        Outcome : Executions.Status;
        Started : Boolean;
        Quiet   : Boolean;
    begin
        if Waiting /= Executions.No_Slot then
            if not Executions.Ended (Waiting) then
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

        for Move in 1 .. Most_Moves loop
            pragma Unreferenced (Move);
            pragma Loop_Invariant (Executions.Consistent);
            Step_Once (Started, Quiet);
            exit when Started or else Quiet;
        end loop;
    end Advance;

end ACPI_Server.Routes;
