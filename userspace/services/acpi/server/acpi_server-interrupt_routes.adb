-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- acpi.svc's PCI interrupt routing (see the spec).
-------------------------------------------------------------------------------
pragma Ada_2022;

with AML.Exceptions;
with Firmware_Tables;
with ACPI_Resource_Data;
with ACPI_Resource_Data.Basic_Descriptors;
with ACPI_Resource_Data.Extended_Interrupts;
with ACPI_Server.Walks;

package body ACPI_Server.Interrupt_Routes
    with SPARK_Mode,
         Refined_State => (Route_State => (Routes, Total, Lost, Step, Device_Cursor, Link_Cursor, Waiting))
is

    use type AML.Value_Kind;
    use type Executions.Slot_Index;
    use type AML.Exceptions.Exception_Kind;

    package BD renames ACPI_Resource_Data.Basic_Descriptors;
    package EI renames ACPI_Resource_Data.Extended_Interrupts;

    use type BD.Decode_Status;
    use type BD.Resource_Kind;
    use type BD.IRQ_Mask;
    use type EI.Decode_Status;
    use type EI.Interrupt_Mode;
    use type EI.Interrupt_Polarity;
    use type BD.Interrupt_Mode;
    use type BD.Interrupt_Polarity;
    use type Firmware_Tables.Byte;
    use type ACPI_Resource_Data.Byte_Offset;
    use type ACPI_Resource_Data.Frame_Status;
    use type Core.Node_Generation;

    Pic_Name : constant AML.Name_Segment := Segment_Of ("_PIC");
    Prt_Name : constant AML.Name_Segment := Segment_Of ("_PRT");
    Crs_Name : constant AML.Name_Segment := Segment_Of ("_CRS");

    --  _PIC's argument for the APIC model (ACPI 6.5, 5.8.1).
    APIC_Model : constant AML.Word := 1;

    --  A _PRT row: Address, Pin, Source, Source Index (ACPI 6.5, 6.2.13).
    Row_Elements   : constant := 4;
    Device_Shift   : constant := 16#1_0000#;   --  the Address's high word is the device
    Device_Mask    : constant AML.Word := 16#FFFF#;
    Extended_Tag   : constant Firmware_Tables.Byte := 16#89#;

    --  The most bytes of a link's _CRS looked at (its first descriptor is
    --  all that is used).
    Most_Resource_Bytes : constant := 256;

    type Route_List is array (Route_Index) of Route;

    Routes : Route_List := [others => (others => <>)];
    Total  : Route_Count := 0;
    Lost   : Natural := 0;

    type Step_Kind is (Idle, Read_Pic, Read_Tables, Read_Links, Done);

    Step          : Step_Kind := Idle;
    Device_Cursor : Natural := 0;   --  the device table entry whose _PRT is read next (0: first)
    Link_Cursor   : Route_Count := 0;
    Waiting       : Executions.Slot_Index := Executions.No_Slot;

    function Count return Route_Count is (Total)
        with Refined_Global => (Input => Total);

    function Get (Index : Route_Index) return Route is (Routes (Index))
        with Refined_Global => (Input => Routes, Proof_In => Total);

    function Dropped return Natural is (Lost)
        with Refined_Global => (Input => Lost);

    procedure Start
        with Refined_Global => (In_Out => (Routes, Total, Lost, Step, Device_Cursor, Link_Cursor),
                                Input  => Waiting)
    is
    begin
        if Waiting /= Executions.No_Slot then
            return;   --  a pass is under way: it finishes first
        end if;

        Routes := [others => (others => <>)];
        Total := 0;
        Lost := 0;
        Step := Read_Pic;
        Device_Cursor := 0;
        Link_Cursor := 0;
    end Start;

    ---------------------------------------------------------------------------
    --  A _PRT's rows.
    ---------------------------------------------------------------------------

    function Element (Item : Core.Value; Index : Natural) return Core.Value is
        (if Item.Kind = AML.Package_Kind and then Item.Object /= Core.No_Object
           and then Index < Machine.Pool.Element_Count (Executions.Data.Objects, Item.Object)
         then Machine.Pool.Element_At (Executions.Data.Objects, Item.Object, Index)
         else Core.Uninitialized_Value)
        with Global => (Input => Executions.Data),
             Pre    => Machine.Data_Valid (Executions.Data);

    function Elements (Item : Core.Value) return Natural is
        (if Item.Kind = AML.Package_Kind and then Item.Object /= Core.No_Object
         then Machine.Pool.Element_Count (Executions.Data.Objects, Item.Object) else 0)
        with Global => (Input => Executions.Data),
             Pre    => Machine.Data_Valid (Executions.Data);

    --  The live node a package element names (a reference), else No_Node.
    function Named_Node (Item : Core.Value) return Core.Node_Index is
        (if Item.Kind = AML.Reference_Kind and then Walks.Live (Item.Node)
           and then Machine.Names.Generation_Of (Executions.Data.Space, Item.Node) = Item.Generation
         then Item.Node else Core.No_Node)
        with Global => (Input => Executions.Data),
             Pre    => Machine.Data_Valid (Executions.Data);

    --  Adds the rows of Bridge's _PRT (Table).
    procedure Take_Table (Bridge : Core.Node_Index; Table : Core.Value)
        with Global => (Input => Executions.Data, In_Out => (Routes, Total, Lost)),
             Pre    => Machine.Data_Valid (Executions.Data)
    is
        Row     : Core.Value;
        Address : Core.Value;
        Pin     : Core.Value;
        Source  : Core.Value;
        Index   : Core.Value;
        Link    : Core.Node_Index;
    begin
        for I in 0 .. Natural'Min (Elements (Table), Max_Routes) - 1 loop
            Row := Element (Table, I);
            Address := Element (Row, 0);
            Pin := Element (Row, 1);
            Source := Element (Row, 2);
            Index := Element (Row, 3);
            Link := Named_Node (Source);

            if Elements (Row) = Row_Elements
              and then Address.Kind = AML.Integer_Kind and then (Address.Number and Device_Mask) = Device_Mask
              and then Address.Number / Device_Shift <= Device_Number'Last
              and then Pin.Kind = AML.Integer_Kind and then Pin.Number <= Pin_Number'Last
              and then Index.Kind = AML.Integer_Kind
              and then ((Source.Kind = AML.Integer_Kind and then Source.Number = 0) or else Link /= Core.No_Node)
            then
                if Total = Max_Routes then
                    if Lost < Natural'Last then
                        Lost := Lost + 1;
                    end if;
                else
                    Total := Total + 1;
                    Routes (Total) :=
                        (Bridge     => Bridge,
                         Device     => Address.Number / Device_Shift,
                         Pin        => Pin.Number,
                         Link       => Link,
                         Index      => Index.Number,
                         Resolved   => Link = Core.No_Node,   --  source 0: the index is the GSI
                         GSI        => (if Link = Core.No_Node then Index.Number else 0),
                         Edge       => False,                 --  a GSI without a link: level, active low
                         Active_Low => Link = Core.No_Node,   --  (ACPI 6.5, 6.2.13: as PCI INTx)
                         Shared     => Link = Core.No_Node);
                end if;
            end if;
        end loop;
    end Take_Table;

    ---------------------------------------------------------------------------
    --  A link's _CRS.
    ---------------------------------------------------------------------------

    --  The interrupt of a link's Index'th resource descriptor (ACPI 6.5,
    --  6.2.13: a row's source index selects the descriptor in the link's
    --  _CRS; its first interrupt is the one). Found False: no such
    --  descriptor, or one that is not an interrupt the decoders accept.
    procedure Decode_Link
        (Data       : Firmware_Tables.Bytes;
         Index      : AML.Word;
         GSI        : out AML.Word;
         Edge       : out Boolean;
         Active_Low : out Boolean;
         Shared     : out Boolean;
         Found      : out Boolean)
        with Global => null,
             Pre    => Data'First = 1
    is
        Offset : ACPI_Resource_Data.Byte_Offset := 0;
        Frame  : ACPI_Resource_Data.Frame;
    begin
        GSI := 0;
        Edge := False;
        Active_Low := False;
        Shared := False;
        Found := False;

        --  Past Index descriptors (each framed: its length is its own).
        for Skipped in 1 .. Index loop
            exit when Skipped > Most_Resource_Bytes;
            Frame := ACPI_Resource_Data.Read_Frame (Data, Offset);

            if Frame.Status /= ACPI_Resource_Data.Decoded then
                return;
            end if;

            Offset := Frame.Next_Offset;
        end loop;

        if Index > Most_Resource_Bytes or else Offset >= ACPI_Resource_Data.Byte_Count (Data'Length) then
            return;
        elsif Data (Data'First + Natural (Offset)) = Extended_Tag then
            declare
                Result : constant EI.Decode_Result := EI.Decode (Data, Offset);
            begin
                if Result.Status = EI.Decoded then
                    GSI := AML.Word (Result.Interrupts (EI.Interrupt_Count'First));
                    Edge := Result.Mode = EI.Edge_Triggered;
                    Active_Low := Result.Polarity = EI.Active_Low;
                    Shared := Result.Shared;
                    Found := True;
                end if;
            end;
        else
            declare
                Result : constant BD.Decode_Result := BD.Decode (Data, Offset);
            begin
                if Result.Status = BD.Decoded and then Result.Value.Kind = BD.IRQ_Resource then
                    --  The lowest IRQ the mask sets (bit n: IRQ n).
                    for Line in 0 .. 15 loop
                        if (Result.Value.IRQ.Mask and BD.IRQ_Mask (2 ** Line)) /= 0 then
                            GSI := AML.Word (Line);
                            Edge := Result.Value.IRQ.Mode = BD.Edge_Triggered;
                            Active_Low := Result.Value.IRQ.Polarity = BD.Active_Low;
                            Shared := Result.Value.IRQ.Shared;
                            Found := True;
                            exit;
                        end if;
                    end loop;
                end if;
            end;
        end if;
    end Decode_Link;

    --  Resolves every route through Link from its _CRS's answer (Item).
    procedure Take_Link (Link : Core.Node_Index; Item : Core.Value; Outcome : Executions.Status)
        with Global => (Input => Executions.Data, In_Out => Routes),
             Pre    => Machine.Data_Valid (Executions.Data)
    is
        Length : Natural;
    begin
        if Outcome /= AML.Exceptions.Ok or else not Machine.Is_Bytes (Item) then
            return;
        end if;

        Length := Natural'Min (Machine.Byte_Length (Executions.Data, Item), Most_Resource_Bytes);

        declare
            Data : Firmware_Tables.Bytes (1 .. Most_Resource_Bytes) := [others => 0];
        begin
            for I in 1 .. Length loop
                Data (I) := Firmware_Tables.Byte (Machine.Byte_Of (Executions.Data, Item, I - 1));
            end loop;

            for R of Routes loop
                if R.Link = Link and then Link /= Core.No_Node and then not R.Resolved then
                    Decode_Link (Data (1 .. Length), R.Index, R.GSI, R.Edge, R.Active_Low, R.Shared, R.Resolved);
                end if;
            end loop;
        end;
    end Take_Link;

    ---------------------------------------------------------------------------

    procedure Submit (Node : Core.Node_Index; Args : Machine.Arg_Values; Count : Machine.Arg_Count)
        with Global => (In_Out => Executions.Execution_State, Output => Waiting, Proof_In => Executions.Data),
             Pre    => Executions.Consistent,
             Post   => Executions.Consistent
    is
        Taken : Executions.Slot_Index;
    begin
        Executions.Submit
            ((Kind => Executions.Setup_Work, Does => Executions.Evaluate_Node, Node => Node, Args => Args,
              Count => Count, Table => Core.No_Object),
             Taken);
        Waiting := Taken;
    end Submit;

    No_Args : constant Machine.Arg_Values := [others => Core.Uninitialized_Value];

    procedure Advance (Finished : out Boolean)
        with Refined_Global => (In_Out => (Executions.Execution_State, Executions.Data, Routes, Total, Lost, Step,
                                           Device_Cursor, Link_Cursor, Waiting),
                                Input  => Devices.Device_State)
    is
        Item    : Core.Value;
        Outcome : Executions.Status;
        Node    : Core.Node_Index;
        Turns   : constant := Devices.Max_Devices + Max_Routes + 2;
    begin
        Finished := Step = Done;

        if Waiting /= Executions.No_Slot then
            if not Executions.Ended (Waiting) then
                return;
            end if;

            Executions.Take (Waiting, Item, Outcome);
            Waiting := Executions.No_Slot;

            case Step is
                when Read_Tables =>
                    if Outcome = AML.Exceptions.Ok and then Device_Cursor in 1 .. Devices.Count then
                        Take_Table (Devices.Get (Device_Cursor).Node, Item);
                    end if;
                when Read_Links =>
                    if Link_Cursor in 1 .. Total then
                        Take_Link (Routes (Link_Cursor).Link, Item, Outcome);
                    end if;
                when Idle | Read_Pic | Done =>
                    null;
            end case;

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

                when Read_Pic =>
                    Step := Read_Tables;
                    Node := Walks.Child (Walks.Names.Root, Pic_Name);

                    if Walks.Live (Node) then
                        Submit (Node, [0 => Core.Integer_Value (APIC_Model), others => Core.Uninitialized_Value], 1);

                        if Waiting /= Executions.No_Slot then
                            return;
                        end if;
                    end if;

                when Read_Tables =>
                    if Device_Cursor >= Devices.Count then
                        Step := Read_Links;
                    else
                        Device_Cursor := Device_Cursor + 1;
                        Node := Devices.Get (Device_Cursor).Node;
                        Node := (if Walks.Live (Node) then Walks.Child (Node, Prt_Name) else Core.No_Node);

                        if Walks.Live (Node) then
                            Submit (Node, No_Args, 0);

                            if Waiting /= Executions.No_Slot then
                                return;
                            end if;

                            Device_Cursor := Device_Cursor - 1;   --  no room now: again next turn
                            return;
                        end if;
                    end if;

                when Read_Links =>
                    if Link_Cursor >= Total then
                        Step := Done;
                    else
                        Link_Cursor := Link_Cursor + 1;
                        Node := Routes (Link_Cursor).Link;

                        --  A link not read yet (an earlier row through it
                        --  resolved this one already, or found nothing).
                        if not Routes (Link_Cursor).Resolved and then Walks.Live (Node)
                          and then (for all J in 1 .. Link_Cursor - 1 => Routes (J).Link /= Node)
                        then
                            Node := Walks.Child (Node, Crs_Name);

                            if Walks.Live (Node) then
                                Submit (Node, No_Args, 0);

                                if Waiting /= Executions.No_Slot then
                                    return;
                                end if;

                                Link_Cursor := Link_Cursor - 1;
                                return;
                            end if;
                        end if;
                    end if;
            end case;
        end loop;

        Finished := Step = Done;
    end Advance;

end ACPI_Server.Interrupt_Routes;
