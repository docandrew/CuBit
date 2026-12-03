-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- acpi.svc's power sources (see the spec).
-------------------------------------------------------------------------------
pragma Ada_2022;

with Interfaces;
with AML.Exceptions;
with ACPI_Battery_Information;
with ACPI_Battery_Legacy_Information;
with ACPI_Battery_Status;
with ACPI_Observation_Values;
with ACPI_Server.Walks;

package body ACPI_Server.Power_Sources
    with SPARK_Mode,
         Refined_State => (Source_State => (Lid_Node, AC_Node, Battery_Nodes, Battery_Total, Wanted, Step, Current,
                                            Waiting, Work_Power, Work_Batteries, Published_Power,
                                            Published_Batteries, Published_AC_Path, Published_Battery_Paths,
                                            Published))
is

    use type AML.Value_Kind;
    use type Executions.Slot_Index;
    use type AML.Exceptions.Exception_Kind;
    use type Interfaces.Unsigned_8;

    package B renames ACPI_Cached_Battery_Values;
    package P renames ACPI_Cached_Power_Values;
    package O renames ACPI_Observation_Values;
    package Bix is new ACPI_Battery_Information;
    package Bif is new ACPI_Battery_Legacy_Information;

    use type Bix.Outcome;
    use type Bif.Outcome;
    use type ACPI_Battery_Status.Outcome;
    use type P.Generation;

    --  The methods read (ACPI 6.5, 9.4.1 _LID; 10.3.1 _PSR; 10.2.2 _BIF,
    --  _BIX, _BST; 6.3.7 _STA).
    Lid_Name : constant AML.Name_Segment := Segment_Of ("_LID");
    Psr_Name : constant AML.Name_Segment := Segment_Of ("_PSR");
    Sta_Name : constant AML.Name_Segment := Segment_Of ("_STA");
    Bix_Name : constant AML.Name_Segment := Segment_Of ("_BIX");
    Bif_Name : constant AML.Name_Segment := Segment_Of ("_BIF");
    Bst_Name : constant AML.Name_Segment := Segment_Of ("_BST");

    --  _STA bit 4: a battery is present (ACPI 6.5, 6.3.7).
    Battery_Present : constant AML.Word := 16#10#;

    --  AML's Timer counts 100 ns; the views count microseconds.
    Ticks_Per_Microsecond : constant := 10;

    ---------------------------------------------------------------------------
    --  The state.
    ---------------------------------------------------------------------------

    type Node_List is array (B.Slot) of Core.Node_Index;

    Lid_Node      : Core.Node_Index := Core.No_Node;
    AC_Node       : Core.Node_Index := Core.No_Node;
    Battery_Nodes : Node_List := [others => Core.No_Node];
    Battery_Total : B.Battery_Count := 0;

    --  A pass: wanted, its step, the battery it is at, the execution it
    --  waits for; what it has read so far; what the last pass published.
    type Step_Kind is (Idle, Read_Lid, Read_AC, Read_Presence, Read_Extended, Read_Legacy, Read_Status, Publish);

    Wanted  : Boolean := False;
    Step    : Step_Kind := Idle;
    Current : B.Slot := B.Slot'First;
    Waiting : Executions.Slot_Index := Executions.No_Slot;

    Work_Power          : P.Snapshot;
    Work_Batteries      : B.View;
    type Path_List is array (B.Slot) of ACPI_Source_Paths.Path;

    Published_Power         : P.Snapshot;
    Published_Batteries     : B.View;
    Published_AC_Path       : ACPI_Source_Paths.Path := ACPI_Source_Paths.Empty;
    Published_Battery_Paths : Path_List := [others => ACPI_Source_Paths.Empty];
    Published               : P.Generation := 0;

    --  Canonical namespace path for Node ("\_SB_.PCI0.BAT0"), or Unknown/Too_Long.
    function Canonical_Path (Start : Core.Node_Index) return ACPI_Source_Paths.Path
        with Global => (Input => Executions.Data),
             Pre    => Machine.Data_Valid (Executions.Data)
    is
        Bits_Per_Byte : constant := 8;
        Byte_Range    : constant := 256;
        subtype Seg_Index is Positive range 1 .. ACPI_Source_Paths.Maximum_Segments;
        type Seg_Text is new String (1 .. 4);
        type Seg_Array is array (Seg_Index) of Seg_Text;
        Reverse_Path : Seg_Array := [others => "____"];
        Count        : Natural := 0;
        Node         : Core.Node_Index := Start;
        Result       : ACPI_Source_Paths.Path := ACPI_Source_Paths.Empty;
        Pos          : Natural;

        function Name_Text (Name : AML.Name_Segment) return Seg_Text is
            ([for I in 1 .. 4 =>
                  Character'Val (Natural (AML.Shift_Right (Name, Bits_Per_Byte * (I - 1)) mod Byte_Range))]);
    begin
        if Start = Core.No_Node or else not Walks.Live (Start) then
            return Result;
        end if;

        for Up in 1 .. ACPI_Source_Paths.Maximum_Segments + 1 loop
            pragma Loop_Invariant (Count <= ACPI_Source_Paths.Maximum_Segments);
            exit when Node = Core.No_Node or else Node = Walks.Names.Root or else not Walks.Live (Node);

            if Count = ACPI_Source_Paths.Maximum_Segments then
                return (State => ACPI_Source_Paths.Too_Long, Length => 0, Text => [others => ' ']);
            end if;

            Count := Count + 1;
            Reverse_Path (Count) := Name_Text (Machine.Names.Name_Of (Executions.Data.Space, Node));
            Node := Machine.Names.Parent_Of (Executions.Data.Space, Node);
        end loop;

        if Count = 0 or else Node /= Walks.Names.Root then
            return Result;
        end if;

        Pos := 1;
        Result.Text (Pos) := '\';

        for I in 1 .. Count loop
            pragma Loop_Invariant (Pos = (if I = 1 then 1 else 5 * (I - 1)));
            pragma Loop_Invariant (Count <= ACPI_Source_Paths.Maximum_Segments);

            if I > 1 then
                Pos := Pos + 1;
                Result.Text (Pos) := '.';
            end if;

            declare
                Seg : constant Seg_Text := Reverse_Path (Count + 1 - I);
            begin
                for C in 1 .. 4 loop
                    Result.Text (Pos + C) := Seg (C);
                end loop;
            end;

            Pos := Pos + 4;
        end loop;

        Result.State := ACPI_Source_Paths.Known;
        Result.Length := Pos;
        return Result;
    end Canonical_Path;

    ---------------------------------------------------------------------------
    --  Values out of a method's result.
    ---------------------------------------------------------------------------

    --  The Index'th element of a Package (Found False: no Integer there).
    procedure Integer_At (Item : Core.Value; Index : Natural; Number : out AML.Word; Found : out Boolean)
        with Global => (Input => Executions.Data),
             Pre    => Machine.Data_Valid (Executions.Data)
    is
        Element : Core.Value;
    begin
        Number := 0;
        Found := False;

        if Item.Kind /= AML.Package_Kind or else Item.Object = Core.No_Object
          or else Index >= Machine.Pool.Element_Count (Executions.Data.Objects, Item.Object)
        then
            return;
        end if;

        Element := Machine.Pool.Element_At (Executions.Data.Objects, Item.Object, Index);

        if Element.Kind = AML.Integer_Kind then
            Number := Element.Number;
            Found := True;
        end if;
    end Integer_At;

    --  The number of elements of a Package (0 for anything else).
    function Element_Total (Item : Core.Value) return Natural is
        (if Item.Kind = AML.Package_Kind and then Item.Object /= Core.No_Object
         then Machine.Pool.Element_Count (Executions.Data.Objects, Item.Object) else 0)
        with Global => (Input => Executions.Data),
             Pre    => Machine.Data_Valid (Executions.Data);

    --  The decoders' text budget (both instances keep the default).
    Text_Capacity : constant := Bix.Text_Capacity;
    pragma Compile_Time_Error (Bif.Text_Capacity /= Text_Capacity, "the two text budgets differ");

    subtype Text_Length is Natural range 0 .. Text_Capacity;

    type Raw_Text is array (1 .. Text_Capacity) of Interfaces.Unsigned_8;

    --  A String or Buffer element's bytes, up to its NUL (Fits False: none
    --  there, or longer than the budget).
    procedure Text_At (Item : Core.Value; Index : Natural; Data : out Raw_Text; Length : out Text_Length;
                       Fits : out Boolean)
        with Global => (Input => Executions.Data),
             Pre    => Machine.Data_Valid (Executions.Data)
    is
        Element : Core.Value;
    begin
        Data := [others => 0];
        Length := 0;
        Fits := False;

        if Index >= Element_Total (Item) then
            return;
        end if;

        Element := Machine.Pool.Element_At (Executions.Data.Objects, Item.Object, Index);

        if not Machine.Is_Bytes (Element) or else Machine.Byte_Length (Executions.Data, Element) > Text_Capacity then
            return;
        end if;

        Length := Machine.Byte_Length (Executions.Data, Element);

        for I in 1 .. Length loop
            Data (I) := Interfaces.Unsigned_8 (Machine.Byte_Of (Executions.Data, Element, I - 1));
        end loop;

        --  A String ends at its NUL (the AML string's terminator is not text).
        for I in 1 .. Length loop
            if Data (I) = 0 then
                Length := I - 1;
                exit;
            end if;
        end loop;

        Fits := True;
    end Text_At;

    ---------------------------------------------------------------------------
    --  Each method's answer into the working views.
    ---------------------------------------------------------------------------

    function Now return P.Sample_Time is
        ((Known => True, Value => P.Microseconds (ACPI_Server_Platform.Read_Timer / Ticks_Per_Microsecond)))
        with Global => (Input => ACPI_Server_Platform.Hardware);

    procedure Take_Lid (Item : Core.Value; Outcome : Executions.Status)
        with Global => (In_Out => Work_Power)
    is
    begin
        if Outcome = AML.Exceptions.Ok and then Item.Kind = AML.Integer_Kind then
            Work_Power.Lid.Status := P.Available;
            Work_Power.Lid.Value :=
                (State => (if Item.Number = 0 then O.Closed else O.Open), Raw => Item.Number);
        else
            Work_Power.Lid.Status := P.Failure;
            Work_Power.Lid.Value := O.Empty_Lid_Sample;
        end if;
    end Take_Lid;

    procedure Take_AC (Item : Core.Value; Outcome : Executions.Status)
        with Global => (In_Out => Work_Power)
    is
    begin
        if Outcome = AML.Exceptions.Ok and then Item.Kind = AML.Integer_Kind then
            Work_Power.Source.Status := P.Available;
            Work_Power.Source.Value :=
                (State => (case Item.Number is
                               when 0      => O.Offline,
                               when 1      => O.Online,
                               when others => O.Unknown),
                 Raw   => Item.Number);
        else
            Work_Power.Source.Status := P.Failure;
            Work_Power.Source.Value := O.Empty_Power_Source_Sample;
        end if;
    end Take_AC;

    procedure Fail (Reason : B.Acquisition_Reason)
        with Global => (In_Out => Work_Batteries, Input => Current)
    is
    begin
        Work_Batteries.Items (Current) := (Status => B.Acquisition_Failed, Reason => Reason, Value => B.Empty_Sample);
    end Fail;

    --  _STA: present (or no _STA, Outcome Ok with nothing) goes on.
    procedure Take_Presence (Item : Core.Value; Outcome : Executions.Status; Present : out Boolean)
        with Global => (In_Out => Work_Batteries, Input => Current)
    is
    begin
        Present := False;

        if Outcome /= AML.Exceptions.Ok or else Item.Kind /= AML.Integer_Kind then
            Fail (B.Presence_Failed);
        elsif (Item.Number and Battery_Present) = 0 then
            Work_Batteries.Items (Current) :=
                (Status => B.Known_Absent, Reason => B.Absent, Value => B.Empty_Sample);
        else
            Present := True;
        end if;
    end Take_Presence;

    function Unit_Of (Item : Bix.Unit_Kind) return B.Unit_Kind is
        (case Item is
             when Bix.Unspecified_Unit   => B.Unspecified_Unit,
             when Bix.Energy_And_Power   => B.Energy_And_Power,
             when Bix.Charge_And_Current => B.Charge_And_Current);

    function Unit_Of (Item : Bif.Unit_Kind) return B.Unit_Kind is
        (case Item is
             when Bif.Unspecified_Unit   => B.Unspecified_Unit,
             when Bif.Energy_And_Power   => B.Energy_And_Power,
             when Bif.Charge_And_Current => B.Charge_And_Current);

    --  _BIX (ACPI 6.5, 10.2.2.2): 16 numbers (revision first), 4 texts, and
    --  from revision 1 a swapping capability.
    procedure Take_Extended (Item : Core.Value; Outcome : Executions.Status; Taken : out Boolean)
        with Global => (Input => (Executions.Data, Current), In_Out => Work_Batteries),
             Pre    => Machine.Data_Valid (Executions.Data)
    is
        Numbers : Bix.Raw_Numbers;
        Texts   : Bix.Texts := Bix.Empty_Texts;
        Total   : constant Natural := Element_Total (Item);
        Found   : Boolean := True;
        One     : Boolean;
        Swap    : AML.Word := 0;
        Raw     : Raw_Text;
        Length  : Text_Length;
        Result  : Bix.Decode_Result;
        First_Text : constant := 16;
    begin
        Taken := False;

        if Outcome /= AML.Exceptions.Ok or else Total not in Bix.Revision_Zero_Elements | Bix.Revision_One_Elements
        then
            return;
        end if;

        for F in Bix.Numeric_Field loop
            Integer_At (Item, Bix.Field'Pos (F) - Bix.Field'Pos (Bix.Numeric_Field'First), Numbers (F), One);
            Found := Found and then One;
        end loop;

        for F in Bix.Text_Field loop
            Text_At (Item, First_Text + Bix.Field'Pos (F) - Bix.Field'Pos (Bix.Text_Field'First), Raw, Length, One);
            Found := Found and then One;
            Texts (F).Length := Length;

            for I in 1 .. Length loop
                Texts (F).Data (I) := Raw (I);
            end loop;
        end loop;

        if Total = Bix.Revision_One_Elements then
            Integer_At (Item, Bix.Revision_One_Elements - 1, Swap, One);
            Found := Found and then One;
        end if;

        if not Found then
            return;
        end if;

        Result := Bix.Decode (Numbers, Texts, Has_Swap => Total = Bix.Revision_One_Elements, Swap => Swap);

        if Result.Status = Bix.Decoded then
            Work_Batteries.Items (Current).Value.Source := B.Extended_Reported;
            Work_Batteries.Items (Current).Value.Units := Unit_Of (Result.Value.Units);
            Work_Batteries.Items (Current).Value.Design_Capacity :=
                (Result.Value.Design.Known, Result.Value.Design.Value);
            Work_Batteries.Items (Current).Value.Last_Full_Capacity :=
                (Result.Value.Last_Full.Known, Result.Value.Last_Full.Value);
            Work_Batteries.Items (Current).Value.Design_Voltage :=
                (Result.Value.Voltage.Known, Result.Value.Voltage.Value);
            Taken := True;
        end if;
    end Take_Extended;

    --  _BIF (ACPI 6.5, 10.2.2.1): 9 numbers, 4 texts.
    procedure Take_Legacy (Item : Core.Value; Outcome : Executions.Status; Taken : out Boolean)
        with Global => (Input => (Executions.Data, Current), In_Out => Work_Batteries),
             Pre    => Machine.Data_Valid (Executions.Data)
    is
        Numbers : Bif.Raw_Numbers;
        Texts   : Bif.Texts := Bif.Empty_Texts;
        Found   : Boolean := True;
        One     : Boolean;
        Raw     : Raw_Text;
        Length  : Text_Length;
        Result  : Bif.Decode_Result;
        First_Text : constant := 9;
    begin
        Taken := False;

        if Outcome /= AML.Exceptions.Ok or else Element_Total (Item) /= Bif.Expected_Elements then
            return;
        end if;

        for F in Bif.Numeric_Field loop
            Integer_At (Item, Bif.Field'Pos (F) - Bif.Field'Pos (Bif.Numeric_Field'First), Numbers (F), One);
            Found := Found and then One;
        end loop;

        for F in Bif.Text_Field loop
            Text_At (Item, First_Text + Bif.Field'Pos (F) - Bif.Field'Pos (Bif.Text_Field'First), Raw, Length, One);
            Found := Found and then One;
            Texts (F).Length := Length;

            for I in 1 .. Length loop
                Texts (F).Data (I) := Raw (I);
            end loop;
        end loop;

        if not Found then
            return;
        end if;

        Result := Bif.Decode (Numbers, Texts);

        if Result.Status = Bif.Decoded then
            Work_Batteries.Items (Current).Value.Source := B.Legacy_Reported;
            Work_Batteries.Items (Current).Value.Units := Unit_Of (Result.Value.Units);
            Work_Batteries.Items (Current).Value.Design_Capacity :=
                (Result.Value.Design.Known, Result.Value.Design.Value);
            Work_Batteries.Items (Current).Value.Last_Full_Capacity :=
                (Result.Value.Last_Full.Known, Result.Value.Last_Full.Value);
            Work_Batteries.Items (Current).Value.Design_Voltage :=
                (Result.Value.Voltage.Known, Result.Value.Voltage.Value);
            Taken := True;
        end if;
    end Take_Legacy;

    --  _BST (ACPI 6.5, 10.2.2.11): state, rate, remaining capacity, voltage.
    procedure Take_Status (Item : Core.Value; Outcome : Executions.Status)
        with Global => (Input => (Executions.Data, Current), In_Out => Work_Batteries),
             Pre    => Machine.Data_Valid (Executions.Data)
    is
        Raw    : ACPI_Battery_Status.Raw_Package (1 .. ACPI_Battery_Status.Expected_Elements);
        Found  : Boolean := True;
        One    : Boolean;
        Result : ACPI_Battery_Status.Decode_Result;
    begin
        if Outcome /= AML.Exceptions.Ok or else Element_Total (Item) /= ACPI_Battery_Status.Expected_Elements then
            Fail (B.Status_Failed);
            return;
        end if;

        for I in Raw'Range loop
            Integer_At (Item, I - 1, Raw (I), One);
            Found := Found and then One;
        end loop;

        if Found then
            Result := ACPI_Battery_Status.Decode (Raw);
        end if;

        if not Found or else Result.Status /= ACPI_Battery_Status.Decoded then
            Fail (B.Status_Failed);
            return;
        end if;

        Work_Batteries.Items (Current).Value.Dynamic := Result.Value;
        Work_Batteries.Items (Current).Status := B.Sampled;
        Work_Batteries.Items (Current).Reason := B.No_Failure;
    end Take_Status;

    ---------------------------------------------------------------------------

    procedure Discover
        with Refined_Global => (Output => (Lid_Node, AC_Node, Battery_Nodes, Battery_Total, Wanted),
                                Input  => Devices.Device_State)
    is
        Item : Devices.Device;
    begin
        Lid_Node := Core.No_Node;
        AC_Node := Core.No_Node;
        Battery_Nodes := [others => Core.No_Node];
        Battery_Total := 0;

        for I in 1 .. Devices.Count loop
            pragma Loop_Invariant (Battery_Total <= B.Maximum_Batteries);
            Item := Devices.Get (I);

            if Devices.Has (Item, "PNP0C0D") and then Lid_Node = Core.No_Node then
                Lid_Node := Item.Node;
            elsif Devices.Has (Item, "ACPI0003") and then AC_Node = Core.No_Node then
                AC_Node := Item.Node;
            elsif Devices.Has (Item, "PNP0C0A") and then Battery_Total < B.Maximum_Batteries then
                Battery_Total := Battery_Total + 1;
                Battery_Nodes (Battery_Total) := Item.Node;
            end if;
        end loop;

        Wanted := True;
    end Discover;

    procedure Want_Pass
        with Refined_Global => (Output => Wanted)
    is
    begin
        Wanted := True;
    end Want_Pass;

    function Is_Source (Node : Core.Node_Index) return Boolean is
        (Node /= Core.No_Node
         and then (Node = Lid_Node or else Node = AC_Node
                   or else (for some I in 1 .. Battery_Total => Battery_Nodes (I) = Node)))
        with Refined_Global => (Input => (Lid_Node, AC_Node, Battery_Nodes, Battery_Total));

    function Busy return Boolean is
        (Wanted or else Step /= Idle)
        with Refined_Global => (Input => (Wanted, Step));

    function Power return ACPI_Cached_Power_Values.Snapshot is (Published_Power)
        with Refined_Global => (Input => Published_Power);

    function Batteries return ACPI_Cached_Battery_Values.View is (Published_Batteries)
        with Refined_Global => (Input => Published_Batteries);

    function Generation return ACPI_Cached_Power_Values.Generation is (Published)
        with Refined_Global => (Input => Published);

    function AC_Path return ACPI_Source_Paths.Path is (Published_AC_Path)
        with Refined_Global => (Input => Published_AC_Path);

    function Battery_Path (Index : ACPI_Cached_Battery_Values.Slot) return ACPI_Source_Paths.Path is
        (Published_Battery_Paths (Index))
        with Refined_Global => (Input => Published_Battery_Paths);

    --  The node whose method the step reads, and the method.
    procedure Target_Of (Node : out Core.Node_Index; Method : out AML.Name_Segment)
        with Global => (Input => (Step, Current, Lid_Node, AC_Node, Battery_Nodes))
    is
    begin
        Node := Core.No_Node;
        Method := Sta_Name;

        case Step is
            when Read_Lid =>
                Node := Lid_Node;
                Method := Lid_Name;
            when Read_AC =>
                Node := AC_Node;
                Method := Psr_Name;
            when Read_Presence | Read_Extended | Read_Legacy | Read_Status =>
                Node := Battery_Nodes (Current);
                Method := (case Step is
                               when Read_Presence => Sta_Name,
                               when Read_Extended => Bix_Name,
                               when Read_Legacy   => Bif_Name,
                               when others        => Bst_Name);
            when Idle | Publish =>
                null;
        end case;
    end Target_Of;

    --  The step after a battery's reads, or after a source with none.
    procedure Next_Battery
        with Global => (In_Out => (Step, Current), Input => Battery_Total)
    is
    begin
        if Step = Read_AC or else Step = Read_Lid then
            if Battery_Total = 0 then
                Step := Publish;
            else
                Current := B.Slot'First;
                Step := Read_Presence;
            end if;
        elsif Current < Battery_Total then
            Current := Current + 1;
            Step := Read_Presence;
        else
            Step := Publish;
        end if;
    end Next_Battery;

    --  What one ended read means, and the step after it.
    procedure Take (Item : Core.Value; Outcome : Executions.Status)
        with Global => (Input  => (Executions.Data, Battery_Total),
                        In_Out => (Step, Current, Work_Power, Work_Batteries)),
             Pre    => Machine.Data_Valid (Executions.Data)
    is
        Good : Boolean;
    begin
        case Step is
            when Read_Lid =>
                Take_Lid (Item, Outcome);
                Step := Read_AC;
            when Read_AC =>
                Take_AC (Item, Outcome);
                Next_Battery;
            when Read_Presence =>
                Take_Presence (Item, Outcome, Good);

                if Good then
                    Step := Read_Extended;
                else
                    Next_Battery;
                end if;
            when Read_Extended =>
                Take_Extended (Item, Outcome, Good);
                Step := (if Good then Read_Status else Read_Legacy);
            when Read_Legacy =>
                Take_Legacy (Item, Outcome, Good);

                if Good then
                    Step := Read_Status;
                else
                    Fail (B.Information_Failed);
                    Next_Battery;
                end if;
            when Read_Status =>
                Take_Status (Item, Outcome);
                Next_Battery;
            when Idle | Publish =>
                null;
        end case;
    end Take;

    --  A step whose method is absent: as ACPICA without it (no _STA:
    --  present; no _BIX: _BIF; no _BIF: information failed; no _LID, _PSR
    --  or _BST: that read failed).
    procedure Skip
        with Global => (Input  => Battery_Total,
                        In_Out => (Step, Current, Work_Power, Work_Batteries))
    is
    begin
        case Step is
            when Read_Lid =>
                Work_Power.Lid.Status := P.Failure;
                Step := Read_AC;
            when Read_AC =>
                Work_Power.Source.Status := P.Failure;
                Next_Battery;
            when Read_Presence =>
                Step := Read_Extended;
            when Read_Extended =>
                Step := Read_Legacy;
            when Read_Legacy =>
                Fail (B.Information_Failed);
                Next_Battery;
            when Read_Status =>
                Fail (B.Status_Failed);
                Next_Battery;
            when Idle | Publish =>
                null;
        end case;
    end Skip;

    procedure Advance
        with Refined_Global => (In_Out => (Executions.Execution_State, Executions.Data,
                                           Wanted, Step, Current, Waiting, Work_Power, Work_Batteries,
                                           Published_Power, Published_Batteries, Published_AC_Path,
                                           Published_Battery_Paths, Published),
                                Input  => (Lid_Node, AC_Node, Battery_Nodes, Battery_Total,
                                           ACPI_Server_Platform.Hardware))
    is
        Item    : Core.Value;
        Outcome : Executions.Status;
        Node    : Core.Node_Index;
        Method  : AML.Name_Segment;
        Target  : Core.Node_Index;
        Taken   : Executions.Slot_Index;
        Steps   : constant := 4 * B.Maximum_Batteries + 4;
    begin
        if Waiting /= Executions.No_Slot then
            if not Executions.Ended (Waiting) then
                return;
            end if;

            Executions.Take (Waiting, Item, Outcome);
            Waiting := Executions.No_Slot;
            Take (Item, Outcome);
            pragma Warnings
                (GNATprove, Off, "* is set by * but not used after the call",
                 Reason => "Release clears what it lets go");
            Executions.Release (Item);
            pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
        end if;

        if Step = Idle then
            if not Wanted then
                return;
            end if;

            Wanted := False;
            Work_Power := (Lid    => (Status => P.Missing, others => <>),
                           Source => (Status => P.Missing, others => <>));
            Work_Batteries := (Status => P.Available, Count => Battery_Total, others => <>);
            Step := Read_Lid;
        end if;

        for Turn in 1 .. Steps loop
            pragma Loop_Invariant (Executions.Consistent and then Waiting = Executions.No_Slot);
            exit when Step in Idle | Publish;

            Target_Of (Node, Method);

            if (Step = Read_Lid and then Lid_Node = Core.No_Node)
              or else (Step = Read_AC and then AC_Node = Core.No_Node)
            then
                --  No such device: Missing, as set at the pass's start.
                if Step = Read_Lid then
                    Step := Read_AC;
                else
                    Next_Battery;
                end if;
            else
                Target := (if Walks.Live (Node) then Walks.Child (Node, Method) else Core.No_Node);

                if Walks.Live (Target) then
                    Executions.Submit
                        ((Kind => Executions.Event_Work, Does => Executions.Evaluate_Node, Node => Target,
                          Args => [others => Core.Uninitialized_Value], Count => 0, Table => Core.No_Object),
                         Taken);

                    if Taken /= Executions.No_Slot then
                        Waiting := Taken;
                    end if;

                    return;   --  started, or no room now: again next turn
                end if;

                Skip;
            end if;
        end loop;

        if Step = Publish then
            if Published < P.Generation'Last then
                Published := Published + 1;
            end if;

            Work_Power.Lid.Revision := Published;
            Work_Power.Lid.Time := Now;
            Work_Power.Source.Revision := Published;
            Work_Power.Source.Time := Now;
            Work_Batteries.Revision := Published;
            Work_Batteries.Time := Now;
            Published_Power := Work_Power;
            Published_Batteries := Work_Batteries;
            Published_AC_Path := Canonical_Path (AC_Node);
            Published_Battery_Paths := [others => ACPI_Source_Paths.Empty];

            for S in 1 .. Battery_Total loop
                Published_Battery_Paths (S) := Canonical_Path (Battery_Nodes (S));
            end loop;

            Step := Idle;
        end if;
    end Advance;

end ACPI_Server.Power_Sources;
