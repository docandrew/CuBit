-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Hosted runner for the AML core: loads one AML table, runs its
-- module-level code and MN00, and reports in the ASLTS corpus runner's
-- format, so tests/acpi-aslts-corpus and tests/aml-bench can drive it.
--
-- The core is instantiated here at run time, with capacities computed from
-- the table's size, as a service does.
--
-- Output lines:
--   ASLTS_RECORD <record text>   one per RP0P status record, in order
--   ASLTS_RESULT <json>          exactly one, the payload outcome
-------------------------------------------------------------------------------
pragma Ada_2022;

with Ada.Command_Line;
with Ada.Exceptions;
with Ada.Real_Time;
with Ada.Streams.Stream_IO;
with Ada.Strings.Fixed;
with Ada.Text_IO;

with AML;
with AML.Core;
with AML.Core.Machine;

procedure Run_AML is

    package Streams renames Ada.Streams.Stream_IO;

    use type Streams.Count;
    use type Ada.Streams.Stream_Element_Offset;
    use type Ada.Real_Time.Time;
    use type AML.Word;

    Minimum_Table_Bytes : constant := 36;
    Maximum_Table_Bytes : constant := 64 * 1024 * 1024;

    --  Opcode budget for module-level code and for MN00 (ASLTS's biggest
    --  collections run hundreds of millions of steps).
    Fuel : constant Natural := 2_000_000_000;

    Record_Length_Limit : constant := 4_096;

    Started : constant Ada.Real_Time.Time := Ada.Real_Time.Clock;

    --  100 ns ticks since the runner started.
    Ticks_Per_Second : constant := 10_000_000;

    function Clock return AML.Word is
        (AML.Word (Long_Long_Integer (Ada.Real_Time.To_Duration (Ada.Real_Time.Clock - Started) * Ticks_Per_Second)));

    function Image (Value : Natural) return String is
        (Ada.Strings.Fixed.Trim (Value'Image, Ada.Strings.Left));

    function Escape (Text : String) return String is
        Copy : String := Text;
    begin
        for I in Copy'Range loop
            if Copy (I) = '"' or else Copy (I) = '\' or else Character'Pos (Copy (I)) < 32 then
                Copy (I) := ' ';
            end if;
        end loop;

        return Copy;
    end Escape;

    procedure Emit (Status, Phase, Reason : String; Records, Passed, Failed, Skipped : Natural := 0) is
    begin
        Ada.Text_IO.Put_Line
            ("ASLTS_RESULT {""status"":""" & Status & """,""phase"":""" & Phase &
             """,""reason"":""" & Escape (Reason) & """,""records"":" & Image (Records) &
             ",""passed"":" & Image (Passed) & ",""failed"":" & Image (Failed) &
             ",""skipped"":" & Image (Skipped) & "}");
    end Emit;

    File : Streams.File_Type;

begin
    if Ada.Command_Line.Argument_Count /= 1 then
        Emit ("BLOCKED", "harness", "one AML table argument required");
        return;
    end if;

    Streams.Open (File, Streams.In_File, Ada.Command_Line.Argument (1));

    declare
        Size : constant Streams.Count := Streams.Size (File);
    begin
        if Size < Minimum_Table_Bytes or else Size > Maximum_Table_Bytes then
            Emit ("BLOCKED", "harness", "table size outside harness bound");
            return;
        end if;

        declare
            Length : constant Positive := Positive (Size);

            package Core is new AML.Core
                (Object_Count     => Positive'Min (AML.Object_Capacity'Last, Length * 4 + 65_536),
                 Node_Count       => Positive'Min (AML.Node_Capacity'Last, Length + 4_096),
                 Byte_Granules    => Positive'Min (AML.Granule_Capacity'Last, Length * 2 + 4_096),
                 Element_Granules => Positive'Min (AML.Granule_Capacity'Last, Length / 2 + 4_096),
                 Code_Bytes       => Length);

            package Machines is new Core.Machine
                (Pending_Depth => 4_096,
                 Block_Depth   => 4_096,
                 Call_Depth    => 256,
                 Read_Timer    => Clock);

            use type Machines.Status;
            use type AML.Value_Kind;

            type Machine_Access is access Machines.Machine;

            M      : constant Machine_Access := new Machines.Machine;
            Table  : Machines.Text.Byte_String (1 .. Length);
            Raw    : Ada.Streams.Stream_Element_Array (1 .. Ada.Streams.Stream_Element_Offset (Length));
            Last   : Ada.Streams.Stream_Element_Offset;
            Status : Machines.Status;
            Item   : Core.Value;
            Node   : Core.Node_Index;
            None   : constant Machines.Arg_Values := [others => Core.Uninitialized_Value];

            Records, Passed, Failed, Skipped : Natural := 0;

            function Status_Name (Item : Machines.Status) return String is
                (if Item = Machines.Fuel_Exhausted then "TIMEOUT" else "UNSUPPORTED");

            --  An integer-valued name, or 0 if absent.
            function Integer_Of (Name : String) return AML.Word is
                Found  : constant Core.Node_Index := Machines.Find (M.all, Name);
                Held   : Core.Value;
                Result : Machines.Status;
                Number : AML.Word := 0;
            begin
                if Found = Core.No_Node then
                    return 0;
                end if;

                Machines.Evaluate (M.all, Found, None, 0, Fuel, Held, Result);

                if Result = Machines.Ok and then Held.Kind = AML.Integer_Kind then
                    Number := Held.Number;
                end if;

                Machines.Release (M.all, Held);
                return Number;
            end Integer_Of;

            procedure Read_Records is
                Stored  : constant AML.Word := Integer_Of ("RMRC");
                Found   : constant Core.Node_Index := Machines.Find (M.all, "RP0P");
                Package_Value : Core.Value;
                Result  : Machines.Status;
                Element : Core.Value;
                Length  : Natural;
            begin
                if Found = Core.No_Node then
                    return;
                end if;

                Machines.Evaluate (M.all, Found, None, 0, Fuel, Package_Value, Result);

                if Result /= Machines.Ok or else Package_Value.Kind /= AML.Package_Kind then
                    Machines.Release (M.all, Package_Value);
                    return;
                end if;

                for I in 0 .. Natural (AML.Word'Min (Stored, 65_536)) - 1 loop
                    exit when I >= Machines.Pool.Element_Count (M.Objects, Package_Value.Object);
                    Element := Machines.Pool.Element_At (M.Objects, Package_Value.Object, I);

                    if Element.Kind = AML.String_Kind and then Element.Object /= Core.No_Object then
                        Length := Natural'Min (Machines.Pool.Byte_Length (M.Objects, Element.Object),
                                               Record_Length_Limit);

                        declare
                            Text : String (1 .. Length);
                        begin
                            for J in 0 .. Length - 1 loop
                                Text (J + 1) := Character'Val
                                    (Machines.Pool.Byte_At
                                        (M.Objects.Bytes.Data, M.Objects.Records (Element.Object).Bytes, J));
                            end loop;

                            Ada.Text_IO.Put_Line ("ASLTS_RECORD " & Escape (Text));
                            Records := Records + 1;

                            if Ada.Strings.Fixed.Index (Text, ":PASS:") > 0 then
                                Passed := Passed + 1;
                            elsif Ada.Strings.Fixed.Index (Text, ":FAIL:") > 0 then
                                Failed := Failed + 1;
                            elsif Ada.Strings.Fixed.Index (Text, ":SKIPPED:") > 0 then
                                Skipped := Skipped + 1;
                            end if;
                        end;
                    end if;
                end loop;

                Machines.Release (M.all, Package_Value);
            end Read_Records;

        begin
            Streams.Read (File, Raw, Last);
            Streams.Close (File);

            for I in Table'Range loop
                Table (I) := AML.Byte (Raw (Ada.Streams.Stream_Element_Offset (I)));
            end loop;

            Machines.Initialize (M.all);
            Machines.Load_Table (M.all, Table, Fuel, Status);

            if Status /= Machines.Ok then
                Emit (Status_Name (Status), "module", Machines.Status'Image (Status));
                return;
            end if;

            Node := Machines.Find (M.all, "MN00");

            if Node = Core.No_Node then
                Emit ("BLOCKED", "entry", "payload has no MN00 entry");
                return;
            end if;

            Machines.Evaluate (M.all, Node, None, 0, Fuel, Item, Status);
            Read_Records;

            declare
                Errors : constant AML.Word := Integer_Of ("ERRS");
            begin
                if Status /= Machines.Ok then
                    Emit (Status_Name (Status), "MN00", Machines.Status'Image (Status), Records, Passed, Failed,
                          Skipped);
                elsif Errors /= 0 or else Failed /= 0
                  or else (Item.Kind = AML.Integer_Kind and then Item.Number /= 0)
                then
                    Emit ("FAIL", "report", "assertion errors or nonzero MN00", Records, Passed, Failed, Skipped);
                elsif Records = 0 then
                    Emit ("BLOCKED", "report", "no status records");
                else
                    Emit ("PASS", "report", "MN00 and ERRS zero; no FAIL record", Records, Passed, Failed, Skipped);
                end if;
            end;

            Machines.Release (M.all, Item);
        end;
    end;

exception
    when E : others =>
        Ada.Text_IO.Put_Line
            ("ASLTS_RESULT {""status"":""BLOCKED"",""phase"":""harness"",""reason"":""harness exception " &
             Escape (Ada.Exceptions.Exception_Name (E) & " " & Ada.Exceptions.Exception_Message (E)) & """}");
end Run_AML;
