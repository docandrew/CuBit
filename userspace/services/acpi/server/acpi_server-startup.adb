-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- acpi.svc's startup walk (see the spec for the order and rules).
-------------------------------------------------------------------------------
pragma Ada_2022;

with AML.Exceptions;
with ACPI_Server.Walks;

package body ACPI_Server.Startup
    with SPARK_Mode,
         Refined_State => (Startup_State => (Tables, Table_Count, Next_Table, Now, Cursor, Cursor_Generation,
                                             Device_Step, Waiting, Waiting_For, Sta_Known, Sta_Flags, Has_Ini,
                                             EC_Device, EC_Id_Asked, EC_Id_Match, EC_Ports_Set,
                                             EC_Crs_Asked, EC_Glk_Asked, EC_Glk_Set))
is

    use type AML.Value_Kind;
    use type AML.Exceptions.Exception_Kind;
    use type Executions.Slot_Index;
    use type Core.Node_Generation;

    package Names renames Machine.Names;

    ---------------------------------------------------------------------------
    --  Names and values the walk looks for.
    ---------------------------------------------------------------------------

    Ini_Name : constant AML.Name_Segment := Segment_Of ("_INI");
    Sta_Name : constant AML.Name_Segment := Segment_Of ("_STA");
    Reg_Name : constant AML.Name_Segment := Segment_Of ("_REG");
    Bus_Name : constant AML.Name_Segment := Segment_Of ("_SB_");
    Hid_Name : constant AML.Name_Segment := Segment_Of ("_HID");
    Crs_Name : constant AML.Name_Segment := Segment_Of ("_CRS");
    Glk_Name : constant AML.Name_Segment := Segment_Of ("_GLK");

    --  The Embedded Controller's ID (ACPI 6.5, 12.11): PNP0C09, as text and
    --  as an EISA ID ("PNP" in 15 bits, then the hex digits, little-endian).
    EC_Text : constant String := "PNP0C09";
    EC_Eisa : constant AML.Word := 16#090C_D041#;

    --  _REG's space for the EC (ACPI 6.5, 5.5.2.4).
    EC_Space : constant AML.Word := 3;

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

    type Phase is (Loading, GPIO, Marking, Root_Init, Bus_Init, Regions, Devices, EC_Find, EC_Resources, EC_Lock,
                   EC_Regions, EC_Orphan, CMOS_Start, CMOS_Regions, Walked);

    Now : Phase := Loading;

    --  The walk's place (Regions, Devices) and its generation then: a node
    --  removed meanwhile (an _INI unloaded its table) ends the walk.
    Cursor            : Core.Node_Index := Core.No_Node;
    Cursor_Generation : Core.Node_Generation := 0;

    --  At the cursor's device: to look at; its _STA running; its _INI running.
    type Step_Kind is (Visit, Awaiting_Status, Awaiting_Init);

    Device_Step : Step_Kind := Visit;

    --  The execution the walk waits for, and what it runs.
    type Purpose is (Nothing, Table_Load, Init, Region_Connect, Status_Read, EC_Id, EC_Ports, EC_Glk);

    Waiting     : Executions.Slot_Index := Executions.No_Slot;
    Waiting_For : Purpose := Nothing;

    --  The last _STA's outcome (Sta_Known False: it failed).
    Sta_Known : Boolean := False;
    Sta_Flags : AML.Word := 0;

    --  Whether an _INI lies in a node's subtree.
    type Node_Flags is array (Core.Node_Id) of Boolean;

    Has_Ini : Node_Flags := [others => False];

    --  The Embedded Controller: its device, whether a method _HID's answer
    --  is in (and what it said), its ports as its _CRS gives them.
    EC_Device    : Core.Node_Index := Core.No_Node;
    EC_Id_Asked  : Boolean := False;
    EC_Id_Match  : Boolean := False;
    EC_Ports_Set : Boolean := False;
    EC_Crs_Asked : Boolean := False;

    --  The EC's _GLK: asked, and nonzero (its transactions hold \_GL).
    EC_Glk_Asked : Boolean := False;
    EC_Glk_Set   : Boolean := False;

    function Live (Node : Core.Node_Index) return Boolean renames Walks.Live;
    function Is_Device (Node : Core.Node_Index) return Boolean renames Walks.Is_Device;
    function Child (Node : Core.Node_Index; Name : AML.Name_Segment) return Core.Node_Index renames Walks.Child;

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

            Node := Walks.Following (Node, Descend => True);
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

    --  _REG's arguments: Space, connect.
    function Connect_Args (Space : AML.Word) return Machine.Arg_Values is
        ([0 => Core.Integer_Value (Space), 1 => Core.Integer_Value (Connect), others => Core.Uninitialized_Value]);

    ---------------------------------------------------------------------------
    --  The phases.
    ---------------------------------------------------------------------------

    --  Each table's module-level code, in order.
    procedure Load_Next (Started : out Boolean)
        with Global => (In_Out   => (Executions.Execution_State, Waiting, Waiting_For, Next_Table, Now,
                                     Executions.Data),
                        Input    => (Tables, Table_Count)),
             Pre    => Executions.Consistent,
             Post   => Executions.Consistent
    is
        Taken : Executions.Slot_Index;
    begin
        Started := False;

        if Next_Table > Table_Count then
            Executions.Set_Initialized;
            Now := GPIO;   --  the GPIO controller admitted (or not) before any _INI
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
                    Start (Reg, Connect_Args (PCI_Config_Space), 2, Region_Connect, Started);

                    if not Started then
                        return;
                    end if;

                    Move_To (Walks.Following (Cursor, Descend => True));
                    return;
                end if;
            end if;

            Move_To (Walks.Following (Cursor, Descend => True));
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
                Move_To (Names.Root);
                Now := EC_Find;
                return;
            elsif not Cursor_Holds then
                ACPI_Server_Platform.Log ("ACPI: a device the startup walk stood on was removed; the walk stops");
                Move_To (Names.Root);
                Now := EC_Find;
                return;
            end if;

            case Device_Step is
                when Visit =>
                    if not Is_Device (Cursor) then
                        Move_To (Walks.Following (Cursor, Descend => True));
                    elsif not Has_Ini (Cursor) then
                        Move_To (Walks.Following (Cursor, Descend => False));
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
                        Move_To (Walks.Following (Cursor, Descend => True));
                    elsif (Sta_Flags and Present_Bit) = 0 then
                        Device_Step := Visit;
                        Move_To (Walks.Following (Cursor, Descend => (Sta_Flags and Functioning_Bit) /= 0));
                    elsif Names.Name_Of (Executions.Data.Space, Cursor) = Bus_Name
                      and then Names.Parent_Of (Executions.Data.Space, Cursor) = Names.Root
                    then
                        --  \_SB's own _INI ran before the walk.
                        Device_Step := Visit;
                        Move_To (Walks.Following (Cursor, Descend => True));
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
                        Move_To (Walks.Following (Cursor, Descend => True));
                    end if;

                when Awaiting_Init =>
                    Device_Step := Visit;
                    Move_To (Walks.Following (Cursor, Descend => True));
            end case;
        end loop;
    end Device_Next;

    ---------------------------------------------------------------------------
    --  The Embedded Controller, after the device walk (as Linux probes the
    --  DSDT's EC): its device, its ports, then _REG (EmbeddedControl,
    --  connect) for the EC regions below it and, with none directly in its
    --  scope, its own _REG (ACPICA's AcpiEvExecuteRegMethods and
    --  AcpiEvExecuteOrphanRegMethod, run when an EC handler is installed at
    --  the EC device).
    ---------------------------------------------------------------------------

    --  The first Device whose _HID is PNP0C09 (none: no EC; the walk ends).
    procedure EC_Find_Next (Started : out Boolean)
        with Global => (In_Out => (Executions.Execution_State, Waiting, Waiting_For, Now, Cursor, Cursor_Generation,
                                   EC_Device, EC_Id_Asked),
                        Input  => (Executions.Data, EC_Id_Match)),
             Pre    => Executions.Consistent,
             Post   => Executions.Consistent
    is
        Hid : Core.Node_Index;
    begin
        Started := False;

        for Look in Core.Node_Id loop
            pragma Unreferenced (Look);
            pragma Loop_Invariant (Executions.Consistent);

            if Cursor = Core.No_Node or else not Cursor_Holds then
                Now := CMOS_Start;   --  no EC
                return;
            end if;

            if EC_Id_Asked then
                EC_Id_Asked := False;

                if EC_Id_Match then
                    EC_Device := Cursor;
                    Now := EC_Resources;
                    return;
                end if;
            elsif Machine.Kind_Of (Executions.Data, Cursor) = AML.Device_Kind then
                Hid := Child (Cursor, Hid_Name);

                if Live (Hid) and then Machine.Kind_Of (Executions.Data, Hid) = AML.Method_Kind then
                    Start (Hid, No_Args, 0, EC_Id, Started);
                    return;   --  its answer comes back through Collect
                elsif Live (Hid)
                  and then Machine.Has_Id (Executions.Data, Names.Value_Of (Executions.Data.Space, Hid), EC_Eisa,
                                           EC_Text)
                then
                    EC_Device := Cursor;
                    Now := EC_Resources;
                    return;
                end if;
            end if;

            Move_To (Walks.Following (Cursor, Descend => True));
        end loop;
    end EC_Find_Next;

    --  The EC's ports from its _CRS (unless the ECDT gave them).
    procedure EC_Resources_Next (Started : out Boolean)
        with Global => (In_Out => (Executions.Execution_State, Waiting, Waiting_For, Now, EC_Crs_Asked,
                                   ACPI_Server_Platform.Hardware),
                        Input  => (Executions.Data, EC_Device, EC_Ports_Set)),
             Pre    => Executions.Consistent,
             Post   => Executions.Consistent
    is
        Crs : constant Core.Node_Index := Child (EC_Device, Crs_Name);
    begin
        Started := False;

        if EC_Ports_Set then
            Now := EC_Lock;
        elsif EC_Crs_Asked or else not Live (Crs) then
            ACPI_Server_Platform.Log ("ACPI: the EC's _CRS names no data and command ports; no EC");
            Now := CMOS_Start;
        else
            Start (Crs, No_Args, 0, EC_Ports, Started);
            EC_Crs_Asked := Started;
        end if;
    end EC_Resources_Next;

    --  The EC's _GLK (ACPI 6.5, 6.5.9), before any EC region connects: a
    --  nonzero one makes every EC transaction hold the Global Lock, AML's
    --  (the machine's locked space) and the service's queries alike, as
    --  Linux's EC driver (ec_parse_device, acpi_ec_transaction).
    procedure EC_Lock_Next (Started : out Boolean)
        with Global => (In_Out => (Executions.Execution_State, Executions.Data, Waiting, Waiting_For, Now, Cursor,
                                   Cursor_Generation, EC_Glk_Asked, ACPI_Server_Platform.Hardware),
                        Input  => (EC_Device, EC_Glk_Set)),
             Pre    => Executions.Consistent,
             Post   => Executions.Consistent
    is
        Glk : constant Core.Node_Index := Child (EC_Device, Glk_Name);
    begin
        Started := False;

        if EC_Glk_Asked or else not Live (Glk) then
            if EC_Glk_Set then
                Executions.Set_Locked_Space (EC_Space);
                ACPI_Server_Platform.Set_EC_Lock;
                ACPI_Server_Platform.Log ("ACPI: the EC's _GLK asks for the Global Lock");
            end if;

            Move_To (EC_Device);
            Now := EC_Regions;
        else
            Start (Glk, No_Args, 0, EC_Glk, Started);
            EC_Glk_Asked := Started;
        end if;
    end EC_Lock_Next;

    --  The next EC region below the EC device: its _REG.
    procedure EC_Regions_Next (Started : out Boolean)
        with Global => (In_Out => (Executions.Execution_State, Waiting, Waiting_For, Now, Cursor, Cursor_Generation),
                        Input  => (Executions.Data, EC_Device)),
             Pre    => Executions.Consistent,
             Post   => Executions.Consistent
    is
        Reg : Core.Node_Index;
    begin
        Started := False;

        for Look in Core.Node_Id loop
            pragma Unreferenced (Look);
            pragma Loop_Invariant (Executions.Consistent);

            if Cursor = Core.No_Node or else not Cursor_Holds then
                Now := EC_Orphan;
                return;
            end if;

            if Machine.Region_Space_Of (Executions.Data, Cursor) = EC_Space then
                Reg := Child (Names.Parent_Of (Executions.Data.Space, Cursor), Reg_Name);

                if Live (Reg) then
                    Start (Reg, Connect_Args (EC_Space), 2, Region_Connect, Started);

                    if not Started then
                        return;
                    end if;

                    Move_To (Walks.Following (Cursor, Descend => True, Within => EC_Device));
                    return;
                end if;
            end if;

            Move_To (Walks.Following (Cursor, Descend => True, Within => EC_Device));
        end loop;
    end EC_Regions_Next;

    --  The EC device's own _REG, if no EC region is directly in its scope.
    procedure EC_Orphan_Next (Started : out Boolean)
        with Global => (In_Out => (Executions.Execution_State, Waiting, Waiting_For, Now),
                        Input  => (Executions.Data, EC_Device)),
             Pre    => Executions.Consistent,
             Post   => Executions.Consistent
    is
        Reg  : constant Core.Node_Index := Child (EC_Device, Reg_Name);
        Kid  : Core.Node_Index := (if Live (EC_Device) then Names.First_Child (Executions.Data.Space, EC_Device)
                                   else Core.No_Node);
    begin
        Started := False;

        for Look in Core.Node_Id loop
            pragma Unreferenced (Look);
            exit when Kid = Core.No_Node;

            if Machine.Region_Space_Of (Executions.Data, Kid) = EC_Space then
                Now := CMOS_Start;   --  its _REG ran for that region
                return;
            end if;

            Kid := Names.Next_Sibling (Executions.Data.Space, Kid);
        end loop;

        if Live (Reg) then
            Start (Reg, Connect_Args (EC_Space), 2, Region_Connect, Started);

            if not Started then
                return;
            end if;
        end if;

        Now := CMOS_Start;
    end EC_Orphan_Next;

    --  The RTC devices' _HIDs (ACPI 6.5, 9.15): PNP0B00, PNP0B01, PNP0B02.
    RTC_Count : constant := 3;

    type RTC_Ids is array (1 .. RTC_Count) of AML.Word;

    RTC_Eisa : constant RTC_Ids := [16#000B_D041#, 16#010B_D041#, 16#020B_D041#];

    subtype RTC_Text is String (1 .. 7);

    type RTC_Texts is array (1 .. RTC_Count) of RTC_Text;

    RTC_Name : constant RTC_Texts := ["PNP0B00", "PNP0B01", "PNP0B02"];

    CMOS_Space : constant AML.Word := 5;

    --  Whether Node lies in an RTC device's scope: a device above it whose
    --  _HID is data naming one (Linux's acpi_cmos_rtc installs its CMOS
    --  handler on such a device).
    function Under_RTC (Node : Core.Node_Id) return Boolean
        with Global => (Input => Executions.Data),
             Pre    => Machine.Data_Valid (Executions.Data)
    is
        Up  : Core.Node_Index := Names.Parent_Of (Executions.Data.Space, Node);
        Hid : Core.Node_Index;
    begin
        for Step in Core.Node_Id loop
            pragma Unreferenced (Step);
            exit when Up = Core.No_Node;

            if Is_Device (Up) then
                Hid := Child (Up, Hid_Name);

                if Live (Hid) then
                    declare
                        Item : constant Core.Value := Names.Value_Of (Executions.Data.Space, Hid);
                    begin
                        if Item.Kind /= AML.Method_Kind
                          and then (for some I in RTC_Eisa'Range =>
                                        Machine.Has_Id (Executions.Data, Item, RTC_Eisa (I), RTC_Name (I)))
                        then
                            return True;
                        end if;
                    end;
                end if;
            end if;

            Up := Names.Parent_Of (Executions.Data.Space, Up);
        end loop;

        return False;
    end Under_RTC;

    --  The next CMOS region in an RTC device's scope: its _REG (SystemCMOS,
    --  connect), when the CMOS is served.
    procedure CMOS_Regions_Next (Started : out Boolean)
        with Global => (In_Out => (Executions.Execution_State, Waiting, Waiting_For, Now, Cursor, Cursor_Generation),
                        Input  => (Executions.Data, ACPI_Server_Platform.Hardware)),
             Pre    => Executions.Consistent,
             Post   => Executions.Consistent
    is
        Reg : Core.Node_Index;
    begin
        Started := False;

        if not ACPI_Server_Platform.Has_Handler (AML.Byte (CMOS_Space)) then
            Now := Walked;
            return;
        end if;

        for Look in Core.Node_Id loop
            pragma Unreferenced (Look);
            pragma Loop_Invariant (Executions.Consistent);

            if Cursor = Core.No_Node or else not Cursor_Holds then
                Now := Walked;
                return;
            end if;

            if Machine.Region_Space_Of (Executions.Data, Cursor) = CMOS_Space and then Under_RTC (Cursor) then
                Reg := Child (Names.Parent_Of (Executions.Data.Space, Cursor), Reg_Name);

                if Live (Reg) then
                    Start (Reg, Connect_Args (CMOS_Space), 2, Region_Connect, Started);

                    if not Started then
                        return;
                    end if;

                    Move_To (Walks.Following (Cursor, Descend => True));
                    return;
                end if;
            end if;

            Move_To (Walks.Following (Cursor, Descend => True));
        end loop;
    end CMOS_Regions_Next;

    --  The EC's data and command ports: its _CRS's first two I/O
    --  descriptors, IO or Fixed IO, in that order (ACPI 6.5, 12.11; small
    --  and large resource descriptors, 6.4.2 and 6.4.3).
    procedure Read_EC_Ports
        (Item         : Core.Value;
         Data_Port    : out AML.Word;
         Command_Port : out AML.Word;
         Found        : out Boolean)
        with Global => (Input => Executions.Data),
             Pre    => Machine.Data_Valid (Executions.Data)
    is
        Large_Bit       : constant := 16#80#;
        Large_Header    : constant := 3;
        Small_Size_Mask : constant := 16#07#;
        Small_Type_Unit : constant := 8;
        IO_Type         : constant := 16#08#;
        IO_Size         : constant := 8;
        Fixed_IO_Type   : constant := 16#09#;
        Fixed_IO_Size   : constant := 4;
        End_Type        : constant := 16#0F#;
        Fixed_IO_Mask   : constant AML.Word := 16#3FF#;   --  a Fixed IO base is 10 bits
        Byte_Range      : constant := 256;

        Length  : constant Natural := Machine.Byte_Length (Executions.Data, Item);
        At_Byte : Natural := 0;
        Seen    : Natural range 0 .. 1 := 0;   --  I/O descriptors before this one
        Tag     : Natural;
        Size    : Natural;
        Base    : AML.Word;
        Is_IO   : Boolean;

        function At_Offset (Offset : Natural) return Natural is
            (Natural (Machine.Byte_Of (Executions.Data, Item, Offset)))
            with Pre => Machine.Is_Bytes (Item) and then Offset < Machine.Byte_Length (Executions.Data, Item);
    begin
        Data_Port := 0;
        Command_Port := 0;
        Found := False;

        if Item.Kind /= AML.Buffer_Kind or else not Machine.Is_Bytes (Item) then
            return;
        end if;

        for Step in 1 .. Length loop
            pragma Unreferenced (Step);
            pragma Loop_Invariant (At_Byte < Length + 1);
            exit when At_Byte >= Length;

            Tag := At_Offset (At_Byte);
            Is_IO := False;
            Base := 0;

            if Tag >= Large_Bit then
                exit when Length - At_Byte < Large_Header;
                Size := Large_Header + At_Offset (At_Byte + 1) + Byte_Range * At_Offset (At_Byte + 2);
            else
                Size := 1 + Tag mod (Small_Size_Mask + 1);
                exit when Tag / Small_Type_Unit = End_Type or else Size > Length - At_Byte;

                if Tag / Small_Type_Unit = IO_Type and then Size = IO_Size then
                    Base := AML.Word (At_Offset (At_Byte + 2) + Byte_Range * At_Offset (At_Byte + 3));
                    Is_IO := True;
                elsif Tag / Small_Type_Unit = Fixed_IO_Type and then Size = Fixed_IO_Size then
                    Base := AML.Word (At_Offset (At_Byte + 1) + Byte_Range * At_Offset (At_Byte + 2)) and Fixed_IO_Mask;
                    Is_IO := True;
                end if;
            end if;

            if Is_IO then
                if Seen = 0 then
                    Data_Port := Base;
                    Seen := 1;
                else
                    Command_Port := Base;
                    Found := True;
                    return;
                end if;
            end if;

            exit when Size > Length - At_Byte;
            At_Byte := At_Byte + Size;
        end loop;
    end Read_EC_Ports;

    --  What the execution the walk waited for left.
    procedure Collect (Result : Core.Value; Outcome : Executions.Status)
        with Global => (Input  => (Waiting_For, Executions.Data),
                        Output => (Sta_Known, Sta_Flags),
                        In_Out => (ACPI_Server_Platform.Hardware, EC_Id_Asked, EC_Id_Match, EC_Ports_Set,
                                   EC_Glk_Set)),
             Pre    => Machine.Data_Valid (Executions.Data)
    is
        Data_Port    : AML.Word;
        Command_Port : AML.Word;
        Found        : Boolean;
    begin
        Sta_Known := Outcome = AML.Exceptions.Ok and then Result.Kind = AML.Integer_Kind;
        Sta_Flags := (if Sta_Known then Result.Number else 0);

        if Waiting_For = EC_Id then
            EC_Id_Asked := True;
            EC_Id_Match :=
                Outcome = AML.Exceptions.Ok and then Machine.Has_Id (Executions.Data, Result, EC_Eisa, EC_Text);
        elsif Waiting_For = EC_Glk then
            EC_Glk_Set :=
                Outcome = AML.Exceptions.Ok and then Result.Kind = AML.Integer_Kind and then Result.Number /= 0;
        elsif Waiting_For = EC_Ports and then Outcome = AML.Exceptions.Ok then
            Read_EC_Ports (Result, Data_Port, Command_Port, Found);

            if Found then
                ACPI_Server_Platform.Set_EC (Data_Port, Command_Port);
                EC_Ports_Set := True;
            end if;
        end if;

        if Outcome /= AML.Exceptions.Ok then
            case Waiting_For is
                when Table_Load =>
                    ACPI_Server_Platform.Log ("ACPI: a table's load failed: " & AML.Exceptions.Name (Outcome));
                when Init =>
                    ACPI_Server_Platform.Log ("ACPI: an _INI failed: " & AML.Exceptions.Name (Outcome));
                when Region_Connect =>
                    ACPI_Server_Platform.Log ("ACPI: a _REG failed: " & AML.Exceptions.Name (Outcome));
                when EC_Id =>
                    null;   --  a _HID that cannot be evaluated names no EC
                when EC_Ports =>
                    ACPI_Server_Platform.Log ("ACPI: the EC's _CRS failed: " & AML.Exceptions.Name (Outcome));
                when EC_Glk =>
                    ACPI_Server_Platform.Log ("ACPI: the EC's _GLK failed: " & AML.Exceptions.Name (Outcome));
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

    --  Phase changes in one Advance, at most: one per phase.
    Most_Phases : constant := Phase'Pos (Phase'Last) + 1;

    procedure Advance (Finished : out Boolean) is
        Result   : Core.Value;
        Outcome  : Executions.Status;
        Started  : Boolean := False;
        Done_Now : Boolean;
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
                when GPIO =>
                    GPIO_Admission.Advance (Done_Now);

                    if Done_Now then
                        Now := Marking;
                    else
                        exit;   --  waits for the observation, or devmgr's answer
                    end if;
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
                when EC_Find =>
                    EC_Find_Next (Started);
                when EC_Resources =>
                    EC_Resources_Next (Started);
                when EC_Lock =>
                    EC_Lock_Next (Started);
                when EC_Regions =>
                    EC_Regions_Next (Started);
                when EC_Orphan =>
                    EC_Orphan_Next (Started);
                when CMOS_Start =>
                    Move_To (Names.Root);
                    Now := CMOS_Regions;
                when CMOS_Regions =>
                    CMOS_Regions_Next (Started);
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
