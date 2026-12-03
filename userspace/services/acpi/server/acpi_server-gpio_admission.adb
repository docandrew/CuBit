-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- acpi.svc's GPIO bootstrap admission (see the spec).
-------------------------------------------------------------------------------
pragma Ada_2022;

with AML.Exceptions;
with Firmware_Tables;
with ACPI_Resource_Data;
with ACPI_Resource_Data.Basic_Descriptors;
with ACPI_Resource_Data.Extended_Interrupts;
with ACPI_Server.Walks;

package body ACPI_Server.GPIO_Admission
    with SPARK_Mode,
         Refined_State => (Admission_State => (Step, Cursor, Controller, Matched, Waiting, Built, Epoch_Of, Sent))
is

    use type AML.Value_Kind;
    use type Executions.Slot_Index;
    use type AML.Exceptions.Exception_Kind;
    use type Firmware_Tables.Byte;
    use type ACPI_Resource_Data.Byte_Offset;
    use type ACPI_Resource_Data.Frame_Status;

    package BD renames ACPI_Resource_Data.Basic_Descriptors;
    package EI renames ACPI_Resource_Data.Extended_Interrupts;

    use type BD.Decode_Status;
    use type BD.Resource_Kind;
    use type EI.Decode_Status;
    use type EI.Resource_Role;
    use type EI.Interrupt_Mode;
    use type EI.Interrupt_Polarity;

    Hid_Name : constant AML.Name_Segment := Segment_Of ("_HID");
    Uid_Name : constant AML.Name_Segment := Segment_Of ("_UID");
    Sta_Name : constant AML.Name_Segment := Segment_Of ("_STA");
    Crs_Name : constant AML.Name_Segment := Segment_Of ("_CRS");

    subtype Controller_Id is P.HID_Text;

    Ids : constant array (1 .. 2) of Controller_Id := ["INTC1057", "INTC1055"];

    Extended_Tag     : constant Firmware_Tables.Byte := 16#89#;
    Most_Resource    : constant := 1_024;
    OEM_Table_Offset : constant := 16;   --  the table header's OEM table ID (ACPI 6.5, 5.2.6)
    Bits_Per_Byte    : constant := 8;
    Byte_Range       : constant := 256;

    type Step_Kind is (Idle, Find, Read_Hid, Read_Uid, Read_Sta, Read_Crs, Wait, Done);

    Step       : Step_Kind := Idle;
    Cursor     : Core.Node_Index := Core.No_Node;
    Controller : Core.Node_Index := Core.No_Node;
    Matched    : Natural range 0 .. 2 := 0;
    Waiting    : Executions.Slot_Index := Executions.No_Slot;
    Built      : P.Request;
    Epoch_Of   : Interfaces.Unsigned_64 := 0;
    Sent       : Boolean := False;

    procedure Start (Epoch : Interfaces.Unsigned_64)
        with Refined_Global => (Output => (Step, Cursor, Controller, Matched, Built, Epoch_Of, Sent), Input => Waiting)
    is
    begin
        Sent := False;
        Step := (if Waiting = Executions.No_Slot then Find else Idle);
        Cursor := Walks.Names.Root;
        Controller := Core.No_Node;
        Matched := 0;
        Built := (others => <>);
        Epoch_Of := Epoch;
    end Start;

    function Ready return Boolean is (Step = Wait)
        with Refined_Global => (Input => Step);

    function Described return Boolean is (Sent)
        with Refined_Global => (Input => Sent);

    function Described_Request return P.Request is (Built)
        with Refined_Global => (Input => Built, Proof_In => Sent);

    function Controller_Node return Core.Node_Index is (Controller)
        with Refined_Global => (Input => Controller);

    function Request return P.Request is (Built)
        with Refined_Global => (Input => Built, Proof_In => Step);

    procedure Release
        with Refined_Global => (In_Out => Step)
    is
    begin
        if Step = Wait then
            Step := Done;
        end if;
    end Release;

    --  Which of the IDs a _HID value is (0: none).
    function Id_Of (Item : Core.Value) return Natural is
        (if Item.Kind /= AML.String_Kind then 0
         elsif Machine.Has_Id (Executions.Data, Item, 0, Ids (1)) then 1
         elsif Machine.Has_Id (Executions.Data, Item, 0, Ids (2)) then 2
         else 0)
        with Global => (Input => Executions.Data),
             Pre    => Machine.Data_Valid (Executions.Data);

    function Segment_Text (Name : AML.Name_Segment) return P.Name_Segment is
        ([for I in 1 .. 4 => Character'Val (Natural (AML.Shift_Right (Name, Bits_Per_Byte * (I - 1)) mod Byte_Range))])
        with Global => null;

    --  The controller's path, its table and its identity into Built.
    procedure Describe (Found : out Boolean)
        with Global => (Input => (Executions.Data, Controller, Matched, Epoch_Of), In_Out => Built),
             Pre    => Machine.Data_Valid (Executions.Data)
    is
        Reverse_Path : P.Name_Path := [others => [others => P.NUL]];
        Count        : Natural := 0;
        Node         : Core.Node_Index := Controller;
        Table        : Core.Object_Index;
    begin
        Found := False;

        if Matched = 0 or else not Walks.Live (Controller) then
            return;
        end if;

        for Up in 1 .. P.Max_Path_Segments + 1 loop
            exit when Node = Core.No_Node or else Node = Walks.Names.Root;

            if Count = P.Max_Path_Segments then
                return;   --  deeper than the payload holds
            end if;

            Count := Count + 1;
            Reverse_Path (Count) := Segment_Text (Machine.Names.Name_Of (Executions.Data.Space, Node));
            Node := Machine.Names.Parent_Of (Executions.Data.Space, Node);
        end loop;

        if Count = 0 or else Node /= Walks.Names.Root then
            return;
        end if;

        Built.Segments := Count;

        for I in 1 .. Count loop
            Built.Path (I) := Reverse_Path (Count + 1 - I);
        end loop;

        Built.HID := Ids (Matched);
        Built.Epoch := Epoch_Of;
        Built.Observed := P.Before_GPIO_Consumer_Initialization;
        Built.Initializer_Invocations := 0;
        Built.Initializer_Ordered_Digest := P.Empty_Initializer_Digest;

        Table := Machine.Defining_Table (Executions.Data, Controller);

        if Table = Core.No_Object then
            return;
        end if;

        Built.Table := [for I in 1 .. 4 => Character'Val
                            (Natural (Interfaces.Shift_Right (Machine.Table_Signature (Executions.Data, Table),
                                                       Bits_Per_Byte * (I - 1)) mod Byte_Range))];
        Built.Table_ID := [for I in 1 .. P.Table_ID_Bytes => Character'Val
                               (Natural (Machine.Table_Header_Byte (Executions.Data, Table,
                                                                    OEM_Table_Offset + I - 1)))];
        Found := True;
    end Describe;

    --  _UID: an Integer, or a String of at most eight characters.
    procedure Take_Uid (Item : Core.Value; Outcome : Executions.Status; Taken : out Boolean)
        with Global => (Input => Executions.Data, In_Out => Built),
             Pre    => Machine.Data_Valid (Executions.Data)
    is
        Length : Natural;
    begin
        Taken := True;

        if Outcome /= AML.Exceptions.Ok then
            Taken := False;
        elsif Item.Kind = AML.Integer_Kind then
            Built.UID_Type := P.Integer_UID;
            Built.UID := Item.Number;
        elsif Item.Kind = AML.String_Kind and then Machine.Is_Bytes (Item) then
            Length := Machine.Byte_Length (Executions.Data, Item);

            if Length > P.UID_Bytes then
                Taken := False;
                return;
            end if;

            Built.UID_Type := P.String_UID;
            Built.UID := 0;

            for I in 1 .. Length loop
                Built.UID := Built.UID or Interfaces.Shift_Left
                    (Interfaces.Unsigned_64 (Machine.Byte_Of (Executions.Data, Item, I - 1)), Bits_Per_Byte * (I - 1));
            end loop;
        else
            Taken := False;
        end if;
    end Take_Uid;

    --  _CRS: its 32-bit fixed memory ranges and first Extended Interrupt.
    procedure Take_Crs (Item : Core.Value; Outcome : Executions.Status)
        with Global => (Input => Executions.Data, In_Out => Built),
             Pre    => Machine.Data_Valid (Executions.Data)
    is
        Length : Natural;
        Data   : Firmware_Tables.Bytes (1 .. Most_Resource) := [others => 0];
        Offset : ACPI_Resource_Data.Byte_Offset := 0;
        Frame  : ACPI_Resource_Data.Frame;
    begin
        Built.Spans := 0;
        Built.Items := [others => (others => <>)];

        if Outcome /= AML.Exceptions.Ok or else not Machine.Is_Bytes (Item) then
            return;
        end if;

        Length := Natural'Min (Machine.Byte_Length (Executions.Data, Item), Most_Resource);

        for I in 1 .. Length loop
            Data (I) := Firmware_Tables.Byte (Machine.Byte_Of (Executions.Data, Item, I - 1));
        end loop;

        for Descriptor in 1 .. Most_Resource loop
            exit when Offset >= ACPI_Resource_Data.Byte_Count (Length);
            Frame := ACPI_Resource_Data.Read_Frame (Data (1 .. Length), Offset);
            exit when Frame.Status /= ACPI_Resource_Data.Decoded;

            if Data (1 + Natural (Offset)) = Extended_Tag then
                declare
                    Result : constant EI.Decode_Result := EI.Decode (Data (1 .. Length), Offset);
                begin
                    if Result.Status = EI.Decoded and then not Built.IRQ.Present
                      and then Result.Role = EI.Consumer and then not Result.Source.Present
                    then
                        Built.IRQ :=
                            (Present  => True,
                             Mode     => (if Result.Mode = EI.Edge_Triggered then P.Edge else P.Level),
                             Level_Of => (if Result.Polarity = EI.Active_Low then P.Active_Low else P.Active_High),
                             Share    => (if Result.Shared then P.Shared else P.Exclusive),
                             Wakes    => (if Result.Wake_Capable then P.Wake_Capable else P.Not_Wake_Capable),
                             GSI      => Interfaces.Unsigned_32 (Result.Interrupts (EI.Interrupt_Count'First)));
                    end if;
                end;
            else
                declare
                    Result : constant BD.Decode_Result := BD.Decode (Data (1 .. Length), Offset);
                begin
                    if Result.Status = BD.Decoded and then Result.Value.Kind = BD.Fixed_Memory_32_Resource
                      and then Built.Spans < P.Max_Spans
                    then
                        Built.Spans := Built.Spans + 1;
                        Built.Items (Built.Spans) :=
                            (Base     => Interfaces.Unsigned_64 (Result.Value.Memory.Base),
                             Length   => Interfaces.Unsigned_64 (Result.Value.Memory.Length),
                             From     => P.Memory32_Fixed,
                             Writable => Result.Value.Memory.Declared_Writeable);
                    end if;
                end;
            end if;

            Offset := Frame.Next_Offset;
        end loop;
    end Take_Crs;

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
        with Refined_Global => (In_Out => (Executions.Execution_State, Executions.Data, ACPI_Server_Platform.Hardware,
                                           Step, Cursor, Controller, Matched, Waiting, Built, Sent),
                                Input  => Epoch_Of)
    is
        Item    : Core.Value;
        Outcome : Executions.Status;
        Node    : Core.Node_Index;
        Good    : Boolean;
    begin
        Finished := Step in Idle | Done;

        if Waiting /= Executions.No_Slot then
            if not Executions.Ended (Waiting) then
                return;
            end if;

            Executions.Take (Waiting, Item, Outcome);
            Waiting := Executions.No_Slot;

            case Step is
                when Read_Hid =>
                    Matched := (if Outcome = AML.Exceptions.Ok then Id_Of (Item) else 0);

                    if Matched /= 0 and then Cursor /= Core.No_Node then
                        Controller := Machine.Names.Parent_Of (Executions.Data.Space, Cursor);
                        Step := Read_Uid;
                    else
                        Step := Find;
                    end if;
                when Read_Uid =>
                    Take_Uid (Item, Outcome, Good);
                    Step := (if Good then Read_Sta else Done);

                    if not Good then
                        ACPI_Server_Platform.Log ("ACPI: the GPIO controller's _UID is not one to send; not admitted");
                    end if;
                when Read_Sta =>
                    if Outcome = AML.Exceptions.Ok and then Item.Kind = AML.Integer_Kind then
                        Built.STA_From := P.Evaluated_STA;
                        Built.STA := Interfaces.Unsigned_32 (Item.Number mod 2 ** 32);
                    else
                        Built.STA_From := P.Default_STA;
                        Built.STA := P.Default_STA_Value;
                    end if;

                    Step := Read_Crs;
                when Read_Crs =>
                    Take_Crs (Item, Outcome);
                    Describe (Good);

                    if Good and then P.Valid (Built) then
                        Step := Wait;
                        Sent := True;
                    else
                        ACPI_Server_Platform.Log ("ACPI: the GPIO controller's description is not one to send; "
                                                  & "not admitted");
                        Step := Done;
                    end if;
                when Idle | Find | Wait | Done =>
                    null;
            end case;

            pragma Warnings
                (GNATprove, Off, "* is set by * but not used after the call",
                 Reason => "Release clears what it lets go");
            Executions.Release (Item);
            pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
        end if;

        for Turn in 1 .. Nodes + 4 loop
            pragma Loop_Invariant (Executions.Consistent and then Waiting = Executions.No_Slot);

            case Step is
                when Idle | Wait | Done =>
                    exit;

                when Find =>
                    --  The next device with a _HID: data is matched now, a
                    --  method's answer when it ends.
                    Cursor := (if Walks.Live (Cursor) then Walks.Following (Cursor, Descend => True)
                               else Core.No_Node);

                    if Cursor = Core.No_Node then
                        Step := Done;   --  no controller
                    elsif Walks.Is_Device (Cursor) then
                        Node := Walks.Child (Cursor, Hid_Name);

                        if Walks.Live (Node) then
                            declare
                                Held : constant Core.Value := Machine.Names.Value_Of (Executions.Data.Space, Node);
                            begin
                                if Held.Kind = AML.Method_Kind then
                                    Step := Read_Hid;
                                    Submit (Node);
                                    Cursor := Node;   --  its parent is the device
                                    Finished := False;
                                    return;
                                elsif Id_Of (Held) /= 0 then
                                    Matched := Id_Of (Held);
                                    Controller := Cursor;
                                    Step := Read_Uid;
                                end if;
                            end;
                        end if;
                    end if;

                when Read_Hid =>
                    --  No room for the evaluation last turn: again.
                    Submit (Cursor);
                    Finished := False;
                    return;

                when Read_Uid | Read_Sta | Read_Crs =>
                    Node := Walks.Child (Controller, (case Step is
                                                          when Read_Uid => Uid_Name,
                                                          when Read_Sta => Sta_Name,
                                                          when others   => Crs_Name));

                    if Walks.Live (Node) then
                        Submit (Node);
                        Finished := False;
                        return;
                    end if;

                    --  Absent: no _UID (No_UID), no _STA (0Fh), no _CRS (no span:
                    --  not sent).
                    case Step is
                        when Read_Uid =>
                            Step := Read_Sta;
                        when Read_Sta =>
                            Built.STA_From := P.Default_STA;
                            Built.STA := P.Default_STA_Value;
                            Step := Read_Crs;
                        when others =>
                            ACPI_Server_Platform.Log ("ACPI: the GPIO controller has no _CRS; not admitted");
                            Step := Done;
                    end case;
            end case;
        end loop;

        Finished := Step in Idle | Done;   --  Idle: never started, nothing to admit
    end Advance;

end ACPI_Server.GPIO_Admission;
