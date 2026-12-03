-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- acpi.svc's device table (see the spec).
-------------------------------------------------------------------------------
pragma Ada_2022;

with AML.Exceptions;
with ACPI_Server.Walks;

package body ACPI_Server.Devices
    with SPARK_Mode,
         Refined_State => (Device_State => (Table, Total, Overflow, Now, Step, Asked, Cursor, Cursor_Generation,
                                            Waiting))
is

    use type AML.Value_Kind;
    use type AML.Byte;
    use type AML.Exceptions.Exception_Kind;
    use type Executions.Slot_Index;

    package Names renames Walks.Names;

    ---------------------------------------------------------------------------
    --  The state.
    ---------------------------------------------------------------------------

    type Device_Table is array (Device_Index) of Device;

    Table    : Device_Table := [others => (others => <>)];
    Total    : Device_Count := 0;
    Overflow : Boolean := False;

    type Phase is (Idle, Walking, Done);

    Now : Phase := Idle;

    --  At the cursor: find the next device, or ask one of its objects.
    type Object_Step is (Find, Hid, Cid, Uid, Adr, Sta);

    subtype Asked_Step is Object_Step range Hid .. Sta;

    Step  : Object_Step := Find;
    Asked : Asked_Step := Hid;   --  whose method's execution the build waits for

    Cursor            : Core.Node_Index := Core.No_Node;
    Cursor_Generation : AML.Word := 0;

    Waiting : Executions.Slot_Index := Executions.No_Slot;

    function Name_Of (Item : Asked_Step) return AML.Name_Segment is
        (case Item is
             when Hid => Segment_Of ("_HID"),
             when Cid => Segment_Of ("_CID"),
             when Uid => Segment_Of ("_UID"),
             when Adr => Segment_Of ("_ADR"),
             when Sta => Segment_Of ("_STA"));

    --  _STA absent: present, enabled, shown, functioning (ACPI 6.5, 6.3.7).
    Default_Status : constant AML.Word := 16#0F#;

    ---------------------------------------------------------------------------
    --  IDs as text (ACPICA's AcpiExEisaIdToString, AcpiExIntegerToString).
    ---------------------------------------------------------------------------

    Hex_Digits : constant String := "0123456789ABCDEF";

    procedure Append (Item : in out Id_Text; C : Character) is
    begin
        if Item.Length < Max_Id then
            Item.Length := Item.Length + 1;
            Item.Text (Item.Length) := C;
        else
            Item.Cut := True;
        end if;
    end Append;

    --  An EISA ID (ACPI 6.5, 19.3.4): three letters in 15 bits, then four
    --  hex digits, stored little-endian.
    function Eisa_Text (Number : AML.Word) return Id_Text is
        Byte_Mask   : constant AML.Word := 16#FF#;
        Letter_Mask : constant AML.Word := 16#1F#;
        Nibble_Mask : constant AML.Word := 16#0F#;
        Letter_Base : constant := Character'Pos ('@');
        Swapped     : constant AML.Word :=
            (Number and Byte_Mask) * 2 ** 24 + (Number / 2 ** 8 and Byte_Mask) * 2 ** 16
            + (Number / 2 ** 16 and Byte_Mask) * 2 ** 8 + (Number / 2 ** 24 and Byte_Mask);
        Result      : Id_Text := No_Id;
    begin
        Append (Result, Character'Val (Letter_Base + Natural (Swapped / 2 ** 26 and Letter_Mask)));
        Append (Result, Character'Val (Letter_Base + Natural (Swapped / 2 ** 21 and Letter_Mask)));
        Append (Result, Character'Val (Letter_Base + Natural (Swapped / 2 ** 16 and Letter_Mask)));
        Append (Result, Hex_Digits (1 + Natural (Swapped / 2 ** 12 and Nibble_Mask)));
        Append (Result, Hex_Digits (1 + Natural (Swapped / 2 ** 8 and Nibble_Mask)));
        Append (Result, Hex_Digits (1 + Natural (Swapped / 2 ** 4 and Nibble_Mask)));
        Append (Result, Hex_Digits (1 + Natural (Swapped and Nibble_Mask)));
        return Result;
    end Eisa_Text;

    function Decimal_Text (Number : AML.Word) return Id_Text is
        Most_Digits : constant := 20;   --  2 ** 64 - 1 has 20
        Digits_Of   : String (1 .. Most_Digits) := [others => '0'];
        Used        : Natural range 1 .. Most_Digits;   --  digits, least significant first
        Rest        : AML.Word := Number;
        Result      : Id_Text := No_Id;
    begin
        Used := Most_Digits;

        for I in 1 .. Most_Digits loop
            Digits_Of (I) := Hex_Digits (1 + Natural (Rest mod 10));
            Rest := Rest / 10;

            if Rest = 0 then
                Used := I;
                exit;
            end if;
        end loop;

        for I in reverse 1 .. Used loop
            Append (Result, Digits_Of (I));
        end loop;

        return Result;
    end Decimal_Text;

    --  A String's text (up to its NUL).
    function String_Text (Item : Core.Value) return Id_Text
        with Global => (Input => Executions.Data),
             Pre    => Machine.Data_Valid (Executions.Data)
    is
        Result : Id_Text := No_Id;
        B      : AML.Byte;
    begin
        if Machine.Is_Bytes (Item) then
            for I in 0 .. Machine.Byte_Length (Executions.Data, Item) - 1 loop
                B := Machine.Byte_Of (Executions.Data, Item, I);
                exit when B = 0;
                Append (Result, Character'Val (Natural (B)));
            end loop;
        end if;

        return Result;
    end String_Text;

    --  An ID value: an integer (an EISA ID, or for _UID a number) or a
    --  string; Found False for any other.
    procedure Id_Of (Item : Core.Value; Numeric_Decimal : Boolean; Id : out Id_Text; Found : out Boolean)
        with Global => (Input => Executions.Data),
             Pre    => Machine.Data_Valid (Executions.Data)
    is
    begin
        Found := True;

        case Item.Kind is
            when AML.Integer_Kind =>
                Id := (if Numeric_Decimal then Decimal_Text (Item.Number) else Eisa_Text (Item.Number));
            when AML.String_Kind =>
                Id := String_Text (Item);
            when others =>
                Id := No_Id;
                Found := False;
        end case;
    end Id_Of;

    ---------------------------------------------------------------------------
    --  The build.
    ---------------------------------------------------------------------------

    --  What one of the device's objects gave (Ok False: it failed).
    procedure Take (Item : Core.Value; What : Asked_Step; Ok : Boolean)
        with Global => (Input => (Executions.Data, Total), In_Out => Table),
             Pre    => Machine.Data_Valid (Executions.Data) and then Total > 0
    is
        Id    : Id_Text;
        Found : Boolean;
        Cids  : Cid_List := [others => No_Id];
        Count : Cid_Count := 0;
    begin
        case What is
            when Hid | Uid =>
                if Ok then
                    Id_Of (Item, What = Uid, Id, Found);

                    if Found then
                        if What = Hid then
                            Table (Total).Hid := Id;
                        else
                            Table (Total).Uid := Id;
                        end if;
                    end if;
                end if;

            when Cid =>
                if Ok and then Item.Kind = AML.Package_Kind and then Item.Object /= Core.No_Object then
                    for I in 0 .. Machine.Pool.Element_Count (Executions.Data.Objects, Item.Object) - 1 loop
                        exit when Count = Max_Cids;
                        Id_Of (Machine.Pool.Element_At (Executions.Data.Objects, Item.Object, I), False, Id, Found);

                        if Found then
                            Count := Count + 1;
                            Cids (Count) := Id;
                        end if;
                    end loop;
                elsif Ok then
                    Id_Of (Item, False, Id, Found);

                    if Found then
                        Count := 1;
                        Cids (1) := Id;
                    end if;
                end if;

                Table (Total).Cids := Cids;
                Table (Total).Cid_Total := Count;

            when Adr =>
                Table (Total).Has_Adr := Ok and then Item.Kind = AML.Integer_Kind;
                Table (Total).Adr := (if Table (Total).Has_Adr then Item.Number else 0);

            when Sta =>
                Table (Total).Status := (if Ok and then Item.Kind = AML.Integer_Kind then Item.Number else 0);
        end case;
    end Take;

    procedure Move_To (Node : Core.Node_Index)
        with Global => (Input => Executions.Data, Output => (Cursor, Cursor_Generation))
    is
    begin
        Cursor := Node;
        Cursor_Generation :=
            (if Walks.Live (Node) then AML.Word (Names.Generation_Of (Executions.Data.Space, Node)) else 0);
    end Move_To;

    function Cursor_Holds return Boolean is
        (Walks.Live (Cursor)
         and then AML.Word (Names.Generation_Of (Executions.Data.Space, Cursor)) = Cursor_Generation)
        with Global => (Input => (Executions.Data, Cursor, Cursor_Generation));

    function After (Item : Asked_Step) return Object_Step is
        (if Item = Asked_Step'Last then Find else Object_Step'Succ (Item));

    --  One move of the build (Started: an execution began; Quiet: none can
    --  begin now, or the build is done).
    procedure Step_Once (Started : out Boolean; Quiet : out Boolean)
        with Global => (In_Out => (Executions.Execution_State, Table, Total, Overflow, Now, Step, Asked, Cursor,
                                   Cursor_Generation, Waiting, ACPI_Server_Platform.Hardware),
                        Input  => Executions.Data),
             Pre    => Executions.Consistent,
             Post   => Executions.Consistent
    is
        Item  : Core.Node_Index;
        Taken : Executions.Slot_Index;
    begin
        Started := False;
        Quiet := False;

        if Cursor = Core.No_Node then
            Now := Done;
            Quiet := True;
            return;
        elsif not Cursor_Holds then
            ACPI_Server_Platform.Log ("ACPI: a node the device table's build stood on was removed; it stops there");
            Now := Done;
            Quiet := True;
            return;
        end if;

        if Step = Find then
            if Walks.Is_Device (Cursor) then
                if Total < Max_Devices then
                    Total := Total + 1;
                    Table (Total) :=
                        (Node => Cursor, Generation => Cursor_Generation,
                         Kind => Machine.Kind_Of (Executions.Data, Cursor), Status => Default_Status, others => <>);
                    Step := Hid;
                    return;
                end if;

                Overflow := True;
            end if;

            Move_To (Walks.Following (Cursor, Descend => True));
            return;
        end if;

        Item := Walks.Child (Cursor, Name_Of (Step));

        if not Walks.Live (Item) then
            null;   --  absent: the defaults stand
        elsif Machine.Kind_Of (Executions.Data, Item) = AML.Method_Kind then
            Executions.Submit
                ((Kind => Executions.Setup_Work, Does => Executions.Evaluate_Node, Node => Item,
                  Args => [others => Core.Uninitialized_Value], Count => 0, Table => Core.No_Object),
                 Taken);

            if Taken = Executions.No_Slot then
                Quiet := True;   --  no execution free: this step again next time
            else
                Waiting := Taken;
                Asked := Step;
                Started := True;
            end if;

            return;
        elsif Total > 0 then
            Take (Names.Value_Of (Executions.Data.Space, Item), Step, Ok => True);
        end if;

        Step := After (Step);

        if Step = Find then
            Move_To (Walks.Following (Cursor, Descend => True));
        end if;
    end Step_Once;

    ---------------------------------------------------------------------------

    procedure Rebuild
        with Refined_Global => (In_Out => (Total, Overflow, Step, Cursor, Cursor_Generation, Now),
                                Input  => Waiting)
    is
    begin
        if Waiting = Executions.No_Slot then
            Total := 0;
            Overflow := False;
            Step := Find;
            Cursor := Names.Root;
            Cursor_Generation := 0;
            Now := Walking;
        end if;
    end Rebuild;

    --  Moves in one Advance, at most: the build's moves are each bounded;
    --  this caps a turn's share of a large namespace.
    Most_Moves : constant := 4_096;

    procedure Advance (Finished : out Boolean) is
        Result  : Core.Value;
        Outcome : Executions.Status;
        Started : Boolean;
        Quiet   : Boolean;
    begin
        if Now = Walking and then Waiting /= Executions.No_Slot then
            if not Executions.Ended (Waiting) then
                Finished := False;
                return;
            end if;

            Executions.Take (Waiting, Result, Outcome);

            if Total > 0 then
                Take (Result, Asked, Ok => Outcome = AML.Exceptions.Ok);
            end if;

            pragma Warnings
                (GNATprove, Off, "* is set by * but not used after the call",
                 Reason => "Release clears what it lets go");
            Executions.Release (Result);
            pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
            Waiting := Executions.No_Slot;
            Step := After (Asked);

            if Step = Find and then Cursor /= Core.No_Node then
                Move_To (Walks.Following (Cursor, Descend => True));
            end if;
        end if;

        if Now = Walking and then Cursor = Names.Root and then Cursor_Generation = 0 then
            Move_To (Names.Root);
        end if;

        for Move in 1 .. Most_Moves loop
            pragma Unreferenced (Move);
            pragma Loop_Invariant (Executions.Consistent);
            exit when Now /= Walking;
            Step_Once (Started, Quiet);
            exit when Started or else Quiet;
        end loop;

        Finished := Now = Done;
    end Advance;

    function Built return Boolean is (Now = Done)
        with Refined_Global => (Input => Now);

    function Count return Device_Count is (Total)
        with Refined_Global => (Input => Total);

    function Get (Index : Device_Index) return Device is (Table (Index))
        with Refined_Global => (Input => Table, Proof_In => Total);

    function Overflowed return Boolean is (Overflow)
        with Refined_Global => (Input => Overflow);

end ACPI_Server.Devices;
