-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- acpi.svc's sleep entry (see the spec).
-------------------------------------------------------------------------------
pragma Ada_2022;

with AML.Exceptions;
with ACPI_Server.Walks;

package body ACPI_Server.Sleep
    with SPARK_Mode,
         Refined_State => (Sleep_State => (Target, Step, Waiting, Type_A, Type_B, Prepared))
is

    use type AML.Value_Kind;
    use type AML.Exceptions.Exception_Kind;
    use type Executions.Slot_Index;

    package Platform renames ACPI_Server_Platform;

    --  PM1 control (ACPI 6.5, 4.8.3.2.1): SLP_TYP in bits 10-12, SLP_EN bit 13.
    Type_Shift : constant := 2 ** 10;
    Type_Mask  : constant AML.Word := 16#1C00#;
    Enable_Bit : constant AML.Word := 16#2000#;
    Type_Bits  : constant AML.Word := 16#07#;
    Byte_Range : constant := 256;

    type Prepare_Step is (Idle, Ask_Types, Ask_Tts, Ask_Pts, Done, Unsupported);

    Target   : Sleep_Number := 0;
    Step     : Prepare_Step := Idle;
    Waiting  : Executions.Slot_Index := Executions.No_Slot;
    Type_A   : AML.Word := 0;
    Type_B   : AML.Word := 0;
    Prepared : Boolean := False;

    function Name_Of (Item : Prepare_Step; State : Sleep_Number) return AML.Name_Segment is
        (case Item is
             when Ask_Tts => Segment_Of ("_TTS"),
             when Ask_Pts => Segment_Of ("_PTS"),
             when others  => Segment_Of ("_S" & Character'Val (Character'Pos ('0') + State) & "_"));

    procedure Begin_Prepare (State : Sleep_Number)
        with Refined_Global => (Output => (Target, Step, Prepared), Input => Waiting)
    is
    begin
        Target := State;
        Step := (if Waiting = Executions.No_Slot then Ask_Types else Idle);
        Prepared := False;
    end Begin_Prepare;

    --  The sleep types from the \_Sn package (Found False: not a package
    --  with an integer first).
    procedure Read_Types (Item : Core.Value; Found : out Boolean)
        with Global => (Input => Executions.Data, In_Out => (Type_A, Type_B)),
             Pre    => Machine.Data_Valid (Executions.Data)
    is
        First  : Core.Value;
        Second : Core.Value;
        Count  : Natural;
    begin
        Found := False;

        if Item.Kind /= AML.Package_Kind or else Item.Object = Core.No_Object then
            return;
        end if;

        Count := Machine.Pool.Element_Count (Executions.Data.Objects, Item.Object);

        if Count = 0 then
            return;
        end if;

        First := Machine.Pool.Element_At (Executions.Data.Objects, Item.Object, 0);

        if First.Kind /= AML.Integer_Kind then
            return;
        end if;

        Type_A := First.Number and Type_Bits;
        Type_B := First.Number / Byte_Range and Type_Bits;   --  one element: both in it

        if Count >= 2 then
            Second := Machine.Pool.Element_At (Executions.Data.Objects, Item.Object, 1);

            if Second.Kind = AML.Integer_Kind then
                Type_B := Second.Number and Type_Bits;
            end if;
        end if;

        Found := True;
    end Read_Types;

    procedure Advance (Result : out Preparation)
        with Refined_Global => (In_Out => (Executions.Execution_State, Executions.Data, Platform.Hardware, Step,
                                           Waiting, Type_A, Type_B, Prepared),
                                Input  => Target)
    is
        Item    : Core.Value;
        Outcome : Executions.Status;
        Found   : Boolean;
        Node    : Core.Node_Index;
        Taken   : Executions.Slot_Index;
    begin
        if Waiting /= Executions.No_Slot then
            if not Executions.Ended (Waiting) then
                Result := Preparing;
                return;
            end if;

            Executions.Take (Waiting, Item, Outcome);
            Waiting := Executions.No_Slot;

            case Step is
                when Ask_Types =>
                    Read_Types (Item, Found);
                    Step := (if Outcome = AML.Exceptions.Ok and then Found then Ask_Tts else Unsupported);
                when Ask_Tts =>
                    Step := Ask_Pts;
                when Ask_Pts =>
                    if Outcome /= AML.Exceptions.Ok then
                        Platform.Log ("ACPI: _PTS failed: " & AML.Exceptions.Name (Outcome));
                    end if;

                    Step := Done;
                when others =>
                    null;
            end case;

            pragma Warnings
                (GNATprove, Off, "* is set by * but not used after the call",
                 Reason => "Release clears what it lets go");
            Executions.Release (Item);
            pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
        end if;

        --  The next method; one that is absent is passed over (\_Sn is not:
        --  without it the state is not supported).
        for Turn in 1 .. 3 loop
            pragma Loop_Invariant (Executions.Consistent and then Waiting = Executions.No_Slot);
            exit when Step not in Ask_Types | Ask_Tts | Ask_Pts;

            Node := Walks.Child (Walks.Names.Root, Name_Of (Step, Target));

            if Walks.Live (Node) then
                Executions.Submit
                    ((Kind => Executions.Event_Work, Does => Executions.Evaluate_Node, Node => Node,
                      Args => (if Step = Ask_Types then [others => Core.Uninitialized_Value]
                               else [0 => Core.Integer_Value (AML.Word (Target)), others => Core.Uninitialized_Value]),
                      Count => (if Step = Ask_Types then 0 else 1), Table => Core.No_Object),
                     Taken);
                Waiting := Taken;
                exit;
            elsif Step = Ask_Types then
                Step := Unsupported;
            else
                Step := (if Step = Ask_Tts then Ask_Pts else Done);
            end if;
        end loop;

        Prepared := Step = Done;
        Result := (case Step is
                       when Done        => Ready,
                       when Unsupported => Not_Supported,
                       when others      => Preparing);
    end Advance;

    --  Writes PM1 control (a and b) with the sleep types, Enable_Too adding
    --  SLP_EN (Done False: PM1a could not be written).
    procedure Write_Control (Enable_Too : Boolean; Done : out Boolean)
        with Global => (In_Out => Platform.Hardware, Input => (Type_A, Type_B))
    is
        Control : AML.Word;
        Read    : Boolean;
        B_Done  : Boolean;
    begin
        Platform.Read_Event_Word (Platform.PM1A_Control, 0, Control, Read);
        Control := (if Read then Control else 0) and not (Type_Mask or Enable_Bit);
        Platform.Write_Event_Word
            (Platform.PM1A_Control, 0, Control or Type_A * Type_Shift or (if Enable_Too then Enable_Bit else 0), Done);

        if Platform.Length_Of (Platform.PM1B_Control) > 0 then
            Platform.Read_Event_Word (Platform.PM1B_Control, 0, Control, Read);
            Control := (if Read then Control else 0) and not (Type_Mask or Enable_Bit);
            pragma Warnings
                (GNATprove, Off, "* is set by * but not used after the call",
                 Reason => "PM1a's write is the one that must happen");
            Platform.Write_Event_Word
                (Platform.PM1B_Control, 0, Control or Type_B * Type_Shift or (if Enable_Too then Enable_Bit else 0),
                 B_Done);
            pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
        end if;
    end Write_Control;

    procedure Enter (Entered : out Boolean)
        with Refined_Global => (In_Out => (Events.Event_State, Platform.Hardware, Prepared),
                                Input  => (Type_A, Type_B))
    is
    begin
        Entered := False;

        if not Prepared then
            return;
        end if;

        Prepared := False;
        Events.Arm_For_Sleep;
        Write_Control (Enable_Too => False, Done => Entered);

        if Entered then
            Write_Control (Enable_Too => True, Done => Entered);
        end if;
    end Enter;

end ACPI_Server.Sleep;
