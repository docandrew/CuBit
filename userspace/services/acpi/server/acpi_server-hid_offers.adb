-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- acpi.svc's HID-over-I2C offers (see the spec).
-------------------------------------------------------------------------------
pragma Ada_2022;

with AML.Exceptions;
with Firmware_Tables;
with GPIO_Bootstrap_Payload;
with ACPI_Resource_Data;
with ACPI_Resource_Data.Serial_Connections;
with ACPI_Resource_Data.GPIO_Connections;
with ACPI_Server.Walks;

package body ACPI_Server.HID_Offers
    with SPARK_Mode,
         Refined_State => (Offer_State => (Kept, Total, Step, Cursor, Waiting, Building, Candidate, Crs, Crs_Length,
                                           Serial, Gpio, Gpio_At, Uuid_Arg, Empty_Arg, Epoch_Of))
is

    use type AML.Value_Kind;
    use type Executions.Slot_Index;
    use type AML.Exceptions.Exception_Kind;
    use type Firmware_Tables.Byte;
    use type ACPI_Resource_Data.Byte_Offset;
    use type ACPI_Resource_Data.Frame_Status;

    package SC renames ACPI_Resource_Data.Serial_Connections;
    package GC renames ACPI_Resource_Data.GPIO_Connections;
    package GP renames GPIO_Bootstrap_Payload;

    use type SC.Decode_Status;
    use type SC.Bus_Kind;
    use type GC.Decode_Status;
    use type GC.Connection_Kind;
    use type GP.UID_Kind;
    use type SC.Address_Mode;
    use type SC.Resource_Role;
    use type SC.Initiator;
    use type GC.Interrupt_Mode;
    use type GC.Resource_Role;

    Crs_Name : constant AML.Name_Segment := Segment_Of ("_CRS");
    Dsm_Name : constant AML.Name_Segment := Segment_Of ("_DSM");

    --  The HID-over-I2C _DSM (Microsoft, "HID over I2C protocol", 3.3): its
    --  UUID as the Buffer ToUUID makes, its revision, the function that
    --  answers the HID descriptor register.
    HID_DSM_UUID : constant Machine.Text.Byte_String (1 .. 16) :=
        [16#F7#, 16#F6#, 16#DF#, 16#3C#, 16#67#, 16#42#, 16#55#, 16#45#,
         16#AD#, 16#05#, 16#B3#, 16#0A#, 16#3D#, 16#89#, 16#38#, 16#DE#];
    DSM_Revision          : constant := 1;
    DSM_Descriptor_Function : constant := 1;
    DSM_Arguments         : constant := 4;

    Serial_Tag : constant Firmware_Tables.Byte := 16#8E#;   --  ACPI 6.5, 6.4.3.8.2
    GPIO_Tag   : constant Firmware_Tables.Byte := 16#8C#;   --  ACPI 6.5, 6.4.3.8.1

    Present_And_Enabled : constant AML.Word := 2#0011#;   --  _STA bits 0 and 1

    Max_Crs        : constant := 1_024;
    Bits_Per_Byte  : constant := 8;
    Byte_Range     : constant := 256;
    Half_Last      : constant := 16#FFFF#;
    Root_Char      : constant Character := '\';
    Parent_Char    : constant Character := '^';
    Separator      : constant Character := '.';
    Pad_Char       : constant Character := '_';
    Max_Source_Segments : constant := HP.Max_Path_Segments;

    type Crs_Bytes is array (1 .. Max_Crs) of Firmware_Tables.Byte;
    type Offer_List is array (Offer_Index) of HP.Request;

    type Step_Kind is (Idle, Find, Read_Crs, Read_Dsm, Done);

    Kept       : Offer_List := [others => (others => <>)];
    Total      : Offer_Count := 0;
    Step       : Step_Kind := Idle;
    Cursor     : Natural := 0;
    Waiting    : Executions.Slot_Index := Executions.No_Slot;
    Building   : HP.Request;
    Candidate  : Core.Node_Index := Core.No_Node;
    Crs        : Crs_Bytes := [others => 0];
    Crs_Length : Natural range 0 .. Max_Crs := 0;
    Serial     : SC.Decode_Result := (Status => SC.Unsupported_Descriptor);
    Gpio       : GC.Decode_Result := (Status => GC.Unsupported_Descriptor);
    Gpio_At    : ACPI_Resource_Data.Byte_Offset := 0;
    Uuid_Arg   : Core.Value := Core.Uninitialized_Value;
    Empty_Arg  : Core.Value := Core.Uninitialized_Value;
    Epoch_Of   : Interfaces.Unsigned_64 := 0;

    function Count return Offer_Count is (Total)
        with Refined_Global => (Input => Total);

    function Offer (Index : Offer_Index) return HP.Request is (Kept (Index))
        with Refined_Global => (Input => Kept, Proof_In => Total);

    procedure Start (Epoch : Interfaces.Unsigned_64)
        with Refined_Global => (In_Out => (Kept, Total, Step, Cursor, Epoch_Of), Input => Waiting)
    is
    begin
        if Waiting /= Executions.No_Slot then
            return;   --  a pass is under way: it finishes first
        end if;

        Kept := [others => (others => <>)];
        Total := 0;
        Cursor := 0;
        Epoch_Of := Epoch;
        Step := Find;
    end Start;

    function Segment_Text (Name : AML.Name_Segment) return HP.Name_Segment is
        ([for I in 1 .. 4 => Character'Val (Natural (AML.Shift_Right (Name, Bits_Per_Byte * (I - 1)) mod Byte_Range))])
        with Global => null;

    --  Node's name segments from the root (Found False: deeper than a path
    --  holds, or not under the root).
    procedure Path_Of (Node : Core.Node_Index; Path : out HP.Canonical_Path; Found : out Boolean)
        with Global => (Input => Executions.Data)
    is
        Reverse_Path : HP.Name_Path := [others => [others => HP.NUL]];
        Depth        : HP.Path_Count := 0;
        At_Node      : Core.Node_Index := Node;
    begin
        Path := (others => <>);
        Found := False;

        for Up in 1 .. HP.Max_Path_Segments + 1 loop
            exit when not Walks.Live (At_Node) or else At_Node = Walks.Names.Root;

            if Depth = HP.Max_Path_Segments then
                return;
            end if;

            Depth := Depth + 1;
            Reverse_Path (Depth) := Segment_Text (Machine.Names.Name_Of (Executions.Data.Space, At_Node));
            At_Node := Walks.Parent (At_Node);
        end loop;

        if Depth = 0 or else At_Node /= Walks.Names.Root then
            return;
        end if;

        Path.Count := Depth;

        for I in 1 .. Depth loop
            Path.Names (I) := Reverse_Path (Depth + 1 - I);
        end loop;

        Found := True;
    end Path_Of;

    function Char_At (Offset : Natural) return Character is
        (if Offset in 1 .. Crs_Length then Character'Val (Crs (Offset)) else HP.NUL)
        with Global => (Input => (Crs, Crs_Length));

    --  The node a resource source names (ACPI 6.5, 5.3: an absolute path, a
    --  path with parent prefixes, or relative to Scope; a single segment
    --  is searched for in Scope and then each enclosing scope). The source
    --  is Length bytes of Crs from offset First (its terminating NUL too).
    function Resolve (Scope : Core.Node_Index; First, Length : Natural) return Core.Node_Index
        with Global => (Input => (Crs, Crs_Length, Executions.Data))
    is
        Fits     : constant Boolean := First < Max_Crs and then Length in 1 .. Max_Crs - First;
        Last     : constant Natural := (if Fits then First + Length else 0);
        At_Char  : Natural := (if Fits then First + 1 else 1);
        Base     : Core.Node_Index := Scope;
        Searched : Boolean := True;   --  a lone relative segment searches upwards
        Segments : array (1 .. Max_Source_Segments) of AML.Name_Segment := [others => 0];
        Used     : Natural range 0 .. Max_Source_Segments := 0;
        Text     : String (1 .. 4);
        Found    : Core.Node_Index;
    begin
        if not Fits then
            return Core.No_Node;
        end if;

        if Char_At (At_Char) = Root_Char then
            Base := Walks.Names.Root;
            Searched := False;
            At_Char := At_Char + 1;
        else
            for Up in 1 .. Max_Source_Segments loop
                exit when At_Char > Last or else Char_At (At_Char) /= Parent_Char;
                Base := Walks.Parent (Base);
                Searched := False;
                At_Char := At_Char + 1;
            end loop;
        end if;

        for Segment in 1 .. Max_Source_Segments loop
            exit when At_Char > Last or else Char_At (At_Char) = HP.NUL;
            Text := [others => Pad_Char];

            for I in 1 .. 4 loop
                exit when At_Char > Last or else Char_At (At_Char) in HP.NUL | Separator;
                Text (I) := Char_At (At_Char);
                At_Char := At_Char + 1;
            end loop;

            if At_Char <= Last and then Char_At (At_Char) not in HP.NUL | Separator then
                return Core.No_Node;   --  a segment longer than four characters
            end if;

            Used := Segment;
            Segments (Segment) := Segment_Of (Text);

            if At_Char <= Last and then Char_At (At_Char) = Separator then
                At_Char := At_Char + 1;
            end if;
        end loop;

        if Used = 0 or else not Walks.Live (Base) then
            return Core.No_Node;
        end if;

        if Used = 1 and then Searched then
            for Up in 1 .. Max_Source_Segments + 1 loop
                Found := Walks.Child (Base, Segments (1));

                if Walks.Live (Found) then
                    return Found;
                end if;

                exit when Base = Walks.Names.Root;
                Base := Walks.Parent (Base);
            end loop;

            return Core.No_Node;
        end if;

        Found := Base;

        for I in 1 .. Used loop
            Found := Walks.Child (Found, Segments (I));
        end loop;

        return Found;
    end Resolve;

    --  Length bytes of Crs from offset First, as an owned span.
    procedure Span_Of (First, Length : Natural; Span : out HP.Owned_Span; Fits : out Boolean)
        with Global => (Input => (Crs, Crs_Length))
    is
    begin
        Span := (others => <>);
        Fits := Length <= HP.Max_Span_Bytes and then First <= Crs_Length and then Length <= Crs_Length - First;

        if not Fits then
            return;
        end if;

        Span.Length := Length;

        for I in 1 .. Length loop
            Span.Data (I) := HP.Byte (Crs (First + I));
        end loop;
    end Span_Of;

    procedure Note (Text : String)
        with Global => (In_Out => ACPI_Server_Platform.Hardware)
    is
    begin
        ACPI_Server_Platform.Log (Text);
    end Note;

    --  The candidate's _CRS: exactly one I2C serial bus connection and one
    --  GPIO interrupt connection (Found).
    procedure Take_Crs (Item : Core.Value; Outcome : Executions.Status; Found : out Boolean)
        with Global => (Input  => Executions.Data,
                        In_Out => (Crs, Serial, Gpio, Gpio_At),
                        Output => Crs_Length),
             Pre    => Machine.Data_Valid (Executions.Data)
    is
        subtype Tally is Natural range 0 .. 2;   --  2: more than one

        Serials : Tally := 0;
        Gpios   : Tally := 0;

        --  Each descriptor of Data, counting the two connections.
        procedure Scan (Data : Firmware_Tables.Bytes)
            with Global => (In_Out => (Serial, Gpio, Gpio_At, Serials, Gpios)),
                 Pre    => Data'First = 1 and then Data'Length <= Max_Crs
        is
            Frame  : ACPI_Resource_Data.Frame;
            Offset : ACPI_Resource_Data.Byte_Offset := 0;
        begin
            for Descriptor in 1 .. Max_Crs loop
                exit when Offset >= ACPI_Resource_Data.Byte_Count (Data'Length);
                Frame := ACPI_Resource_Data.Read_Frame (Data, Offset);
                exit when Frame.Status /= ACPI_Resource_Data.Decoded;

                if Data (1 + Natural (Offset)) = Serial_Tag then
                    declare
                        Result : constant SC.Decode_Result := SC.Decode (Data, Offset);
                    begin
                        if Result.Status = SC.Decoded and then Result.Information.Kind = SC.I2C_Bus then
                            Serials := (if Serials = Tally'Last then Tally'Last else Serials + 1);
                            Serial := Result;
                        end if;
                    end;
                elsif Data (1 + Natural (Offset)) = GPIO_Tag then
                    declare
                        Result : constant GC.Decode_Result := GC.Decode (Data, Offset);
                    begin
                        if Result.Status = GC.Decoded and then Result.Information.Kind = GC.Interrupt_Connection then
                            Gpios := (if Gpios = Tally'Last then Tally'Last else Gpios + 1);
                            Gpio := Result;
                            Gpio_At := Offset;
                        end if;
                    end;
                end if;

                Offset := Frame.Next_Offset;
            end loop;
        end Scan;
    begin
        Found := False;
        Crs_Length := 0;

        if Outcome /= AML.Exceptions.Ok or else not Machine.Is_Bytes (Item)
          or else Machine.Byte_Length (Executions.Data, Item) > Max_Crs
        then
            return;
        end if;

        Crs_Length := Machine.Byte_Length (Executions.Data, Item);

        for I in 1 .. Crs_Length loop
            Crs (I) := Firmware_Tables.Byte (Machine.Byte_Of (Executions.Data, Item, I - 1));
        end loop;

        Scan (Firmware_Tables.Bytes (Crs (1 .. Crs_Length)));
        Found := Serials = 1 and then Gpios = 1;
    end Take_Crs;

    --  The I2C controller's PCI place: its _ADR (device table), and the
    --  _SEG and _BBN of the root bridge it sits directly under.
    procedure Place (Controller : Core.Node_Index; PCI : out HP.PCI_Observation)
        with Global => (Input => (Executions.Data, Devices.Device_State, Host_Bridges.Bridge_State))
    is
        Bridge : constant Core.Node_Index := Walks.Parent (Controller);
        Header : Host_Bridges.S.Header;
    begin
        PCI := (others => <>);

        for I in 1 .. Devices.Count loop
            declare
                Item : constant Devices.Device := Devices.Get (I);
            begin
                if Item.Node = Controller and then Item.Has_Adr
                  and then Item.Adr / HP.PCI_ADR_Function_Base <= HP.PCI_Device_Last
                  and then Item.Adr mod HP.PCI_ADR_Function_Base <= HP.PCI_Function_Last
                then
                    PCI.Has_ADR := True;
                    PCI.ADR := Item.Adr;
                end if;
            end;
        end loop;

        for I in 1 .. Host_Bridges.Count loop
            if Host_Bridges.Node_Of (I) = Bridge and then Bridge /= Core.No_Node then
                Header := Host_Bridges.Header (I);

                if Header.Segment.Present and then Header.Segment.Value <= HP.PCI_Segment_Last then
                    PCI.Has_SEG := True;
                    PCI.SEG := Header.Segment.Value;
                end if;

                if Header.Base_Bus.Present and then Header.Base_Bus.Value <= HP.PCI_Bus_Last then
                    PCI.Has_BBN := True;
                    PCI.BBN := Header.Base_Bus.Value;
                end if;
            end if;
        end loop;
    end Place;

    --  Everything but the descriptor register, from the candidate's _CRS
    --  (Take_Crs found the two connections).
    procedure Describe (Good : out Boolean)
        with Global => (Input  => (Executions.Data, Devices.Device_State, Host_Bridges.Bridge_State,
                                   GPIO_Admission.Admission_State, Candidate, Crs, Crs_Length, Serial, Gpio,
                                   Gpio_At, Epoch_Of),
                        Output => Building),
             Pre    => Machine.Data_Valid (Executions.Data)
    is
        Controller  : Core.Node_Index;
        Gpio_Node   : Core.Node_Index;
        Found       : Boolean;
        Fits        : Boolean;
        Table       : Core.Object_Index;
        Identity    : GP.Request;
    begin
        Good := False;
        Building := (others => <>);

        if not Walks.Live (Candidate) then
            return;
        end if;

        if Serial.Status /= SC.Decoded or else Serial.Information.Kind /= SC.I2C_Bus
          or else Gpio.Status /= GC.Decoded or else Gpio.Information.Kind /= GC.Interrupt_Connection
        then
            return;
        end if;

        Building.Epoch := Epoch_Of;
        Building.Maximum_Hz := HP.Small_Word (Serial.Information.Connection_Speed);
        Building.Address := HP.Half (Serial.Information.Address);
        Building.Addressing := (if Serial.Information.Addressing = SC.Ten_Bit then HP.Ten_Bit else HP.Seven_Bit);
        Building.I2C_Revision := HP.Byte (Serial.Revision);
        Building.I2C_Type_Revision := HP.Byte (Serial.Type_Revision);
        Building.I2C_Source_Index := HP.Byte (Serial.Source_Index);
        Building.I2C_Specific_Flags := Serial.Specific_Flags;
        Building.I2C_Role := (if Serial.Role = SC.Consumes_Resource then HP.Consumer else HP.Producer);
        Building.Initiated_By :=
            (if Serial.Initiated_By = SC.Controller_Initiated then HP.Controller_Initiated else HP.Device_Initiated);
        Building.I2C_Shared := Serial.Shared;

        Building.IRQ_Trigger := (if Gpio.Information.Mode = GC.Edge_Triggered then HP.Edge else HP.Level);
        Building.IRQ_Polarity := (case Gpio.Information.Polarity is
                                      when GC.Active_High => HP.Active_High,
                                      when GC.Active_Low  => HP.Active_Low,
                                      when GC.Active_Both => HP.Active_Both);
        Building.IRQ_Shared := Gpio.Shared;
        Building.Wake_Capable := Gpio.Information.Wake_Capable;
        Building.GPIO_Role := (if Gpio.Role = GC.Consumes_Resource then HP.Consumer else HP.Producer);
        Building.Pin_Configuration := HP.Byte (Gpio.Configuration);
        Building.Drive := HP.Half (Gpio.Drive_Strength);
        Building.Debounce := HP.Half (Gpio.Debounce_Timeout);

        declare
            Pin : constant GC.Pin_Result :=
                GC.Read_Pin (Firmware_Tables.Bytes (Crs (1 .. Crs_Length)), Gpio_At, 1);
        begin
            if not Pin.Available then
                return;
            end if;

            Building.Pin := HP.Half (Pin.Value);
        end;

        --  The spans' bytes (source names with their NUL; vendor data).
        Span_Of (Natural (Serial.Source.First), Natural (Serial.Source.Length), Building.I2C_Source, Fits);
        if not Fits then
            return;
        end if;
        Span_Of (Natural (Serial.Vendor.First), Natural (Serial.Vendor.Length), Building.I2C_Vendor, Fits);
        if not Fits then
            return;
        end if;
        Span_Of (Natural (Gpio.Source.First), Natural (Gpio.Source.Length), Building.GPIO_Source, Fits);
        if not Fits then
            return;
        end if;
        Span_Of (Natural (Gpio.Vendor.First), Natural (Gpio.Vendor.Length), Building.GPIO_Vendor, Fits);
        if not Fits then
            return;
        end if;

        --  The device, its I2C controller, its GPIO controller.
        Path_Of (Candidate, Building.Device_Path, Found);
        if not Found then
            return;
        end if;

        Controller := Resolve (Candidate, Natural (Serial.Source.First), Natural (Serial.Source.Length));
        Path_Of (Controller, Building.I2C_Path, Found);
        if not Found then
            return;
        end if;

        Place (Controller, Building.PCI);

        Gpio_Node := Resolve (Candidate, Natural (Gpio.Source.First), Natural (Gpio.Source.Length));

        if not GPIO_Admission.Described or else Gpio_Node /= GPIO_Admission.Controller_Node
          or else Gpio_Node = Core.No_Node
        then
            return;   --  not the controller devmgr was told of
        end if;

        Identity := GPIO_Admission.Described_Request;
        Building.GPIO_HID := Identity.HID;
        Building.GPIO_UID_Kind := (case Identity.UID_Type is
                                       when GP.No_UID      => HP.No_UID,
                                       when GP.Integer_UID => HP.Integer_UID,
                                       when GP.String_UID  => HP.String_UID);
        Building.GPIO_UID := (if Identity.UID_Type = GP.No_UID then 0 else Identity.UID);
        Building.GPIO_Path.Count := Identity.Segments;

        for I in 1 .. Identity.Segments loop
            Building.GPIO_Path.Names (I) := Identity.Path (I);
        end loop;

        --  The table that declared the device.
        Table := Machine.Defining_Table (Executions.Data, Candidate);

        if Table = Core.No_Object then
            return;
        end if;

        Building.Table := [for I in 1 .. 4 => Character'Val
                              (Natural (Interfaces.Shift_Right (Machine.Table_Signature (Executions.Data, Table),
                                                                Bits_Per_Byte * (I - 1)) mod Byte_Range))];
        Building.Table_ID := [for I in 1 .. 8 => Character'Val
                                 (Natural (Machine.Table_Header_Byte (Executions.Data, Table, 16 + I - 1)))];
        Good := True;
    end Describe;

    procedure Submit (Node : Core.Node_Index; Args : Machine.Arg_Values; Count : Machine.Arg_Count)
        with Global => (In_Out => Executions.Execution_State, Output => Waiting, Proof_In => Executions.Data),
             Pre    => Executions.Consistent,
             Post   => Executions.Consistent
    is
    begin
        Executions.Submit
            ((Kind => Executions.Setup_Work, Does => Executions.Evaluate_Node, Node => Node,
              Args => Args, Count => Count, Table => Core.No_Object),
             Waiting);
    end Submit;

    procedure Drop_Args
        with Global => (Proof_In => Executions.Execution_State,
                        In_Out   => (Executions.Data, Uuid_Arg, Empty_Arg)),
             Pre    => Executions.Consistent,
             Post   => Executions.Consistent
    is
    begin
        pragma Warnings
            (GNATprove, Off, "* is set by * but not used after the call",
             Reason => "Release clears what it lets go");
        Executions.Release (Uuid_Arg);
        Executions.Release (Empty_Arg);
        pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
    end Drop_Args;

    procedure Advance (Finished : out Boolean)
        with Refined_Global => (In_Out => (Executions.Execution_State, Executions.Data,
                                           ACPI_Server_Platform.Hardware, Kept, Total, Step, Cursor, Waiting,
                                           Building, Candidate, Crs, Crs_Length, Serial, Gpio, Gpio_At,
                                           Uuid_Arg, Empty_Arg),
                                Input  => (Devices.Device_State, Host_Bridges.Bridge_State,
                                           GPIO_Admission.Admission_State, Epoch_Of))
    is
        Item    : Core.Value;
        Outcome : Executions.Status;
        Node    : Core.Node_Index;
        Good    : Boolean;
        Made    : Executions.Status;
        Turns   : constant := Devices.Max_Devices + 2 * Max_Offers + 4;
    begin
        if Waiting /= Executions.No_Slot then
            if not Executions.Ended (Waiting) then
                Finished := False;
                return;
            end if;

            Executions.Take (Waiting, Item, Outcome);
            Waiting := Executions.No_Slot;

            case Step is
                when Read_Crs =>
                    Take_Crs (Item, Outcome, Good);

                    if Good then
                        Describe (Good);
                    end if;

                    if Good then
                        Step := Read_Dsm;
                    else
                        Note ("ACPI: a HID-over-I2C device's resources are not one I2C connection, one GPIO "
                              & "interrupt and controllers devmgr knows; not offered");
                        Step := Find;
                    end if;
                when Read_Dsm =>
                    Drop_Args;

                    if Outcome = AML.Exceptions.Ok and then Item.Kind = AML.Integer_Kind
                      and then Item.Number <= Half_Last
                    then
                        Building.Descriptor_Register := HP.Half (Item.Number);
                        Building.Observation_Sequence := Interfaces.Unsigned_64 (Total + 1);

                        if HP.Valid (Building) and then Total < Max_Offers then
                            Total := Total + 1;
                            Kept (Total) := Building;
                        else
                            Note ("ACPI: a HID-over-I2C device's offer would not be valid; not offered");
                        end if;
                    else
                        Note ("ACPI: a HID-over-I2C device's _DSM gave no descriptor register; not offered");
                    end if;

                    Step := Find;
                when Idle | Find | Done =>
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

                when Find =>
                    if Cursor >= Devices.Count or else Total = Max_Offers then
                        Step := Done;
                    else
                        Cursor := Cursor + 1;

                        declare
                            Item_Of : constant Devices.Device := Devices.Get (Cursor);
                        begin
                            if (Devices.Has (Item_Of, "PNP0C50") or else Devices.Has (Item_Of, "ACPI0C50"))
                              and then (Item_Of.Status and Present_And_Enabled) = Present_And_Enabled
                              and then Walks.Live (Item_Of.Node)
                            then
                                Candidate := Item_Of.Node;
                                Step := Read_Crs;
                            end if;
                        end;
                    end if;

                when Read_Crs =>
                    Node := Walks.Child (Candidate, Crs_Name);

                    if Walks.Live (Node) then
                        Submit (Node, [others => Core.Uninitialized_Value], 0);
                        Finished := False;
                        return;   --  started, or no room now: again next turn
                    end if;

                    Note ("ACPI: a HID-over-I2C device has no _CRS; not offered");
                    Step := Find;

                when Read_Dsm =>
                    Node := Walks.Child (Candidate, Dsm_Name);

                    if not Walks.Live (Node) then
                        Note ("ACPI: a HID-over-I2C device has no _DSM; not offered");
                        Step := Find;
                    else
                        if Uuid_Arg.Kind /= AML.Buffer_Kind then
                            --  None held: both are made together and dropped together.
                            Executions.Make_Buffer (HID_DSM_UUID, Uuid_Arg, Made);

                            if Made = AML.Exceptions.Ok then
                                Executions.Make_Empty_Package (Empty_Arg, Made);
                            end if;

                            if Made /= AML.Exceptions.Ok then
                                Drop_Args;
                                Finished := False;
                                return;   --  the pool is full now: again next turn
                            end if;
                        end if;

                        Submit (Node,
                                [0 => Uuid_Arg,
                                 1 => Core.Integer_Value (DSM_Revision),
                                 2 => Core.Integer_Value (DSM_Descriptor_Function),
                                 3 => Empty_Arg,
                                 others => Core.Uninitialized_Value],
                                DSM_Arguments);
                        Finished := False;
                        return;
                    end if;
            end case;
        end loop;

        Finished := Step = Done;
    end Advance;

end ACPI_Server.HID_Offers;
