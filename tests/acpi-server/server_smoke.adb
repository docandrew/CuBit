-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Smoke test of acpi.svc's service core, hosted: loads a DSDT through the
-- executions (Add_Table, then a Load_Code request run by Step), then
-- evaluates a few objects by path, each a Client_Work request, and prints
-- what came back. Usage: server_smoke DSDT.aml PATH...
-------------------------------------------------------------------------------
pragma Ada_2022;

with Ada.Command_Line;
with Ada.Streams.Stream_IO;
with Ada.Text_IO;
with AML;
with AML.Exceptions;
with ACPI_Server;
with ACPI_Server.Executions;

procedure Server_Smoke is

    package Streams renames Ada.Streams.Stream_IO;
    package X renames ACPI_Server.Executions;
    package Core renames ACPI_Server.Core;
    package Machine renames ACPI_Server.Machine;

    use type AML.Exceptions.Exception_Kind;
    use type AML.Execution_Index;
    use type AML.Name_Segment;

    Fuel : constant := 100_000;

    Byte_Range : constant := 256;   --  one name character's worth of a segment

    --  Runs Item to its end and gives its result.
    procedure Run (Item : X.Request; Result : out Core.Value; Outcome : out X.Status) is
        Taken : X.Slot_Index;
        Ran   : Boolean;
    begin
        Result := Core.Uninitialized_Value;
        X.Submit (Item, Taken);

        if Taken = X.No_Slot then
            Outcome := AML.Exceptions.No_Memory;
            return;
        end if;

        while not X.Ended (X.Slot (Taken)) loop
            X.Step (Fuel, Ran);

            if not Ran then
                delay 0.001;
            end if;
        end loop;

        X.Take (X.Slot (Taken), Result, Outcome);
    end Run;

    --  A path such as \_SB.PCI0._HID as name segments.
    function Segments (Path : String) return Machine.Segment_List is
        Count : constant Natural := (Path'Length - 1 + 1) / 5;
        List  : Machine.Segment_List (1 .. Count);
        At_Char : Positive := Path'First + 1;
    begin
        for I in List'Range loop
            List (I) := 0;

            for J in reverse 0 .. 3 loop
                List (I) := List (I) * Byte_Range + AML.Name_Segment (Character'Pos (Path (At_Char + J)));
            end loop;

            At_Char := At_Char + 5;
        end loop;

        return List;
    end Segments;

    File   : Streams.File_Type;
    Status : X.Status;
    Handle : Core.Object_Index;
    Result : Core.Value;
begin
    Streams.Open (File, Streams.In_File, Ada.Command_Line.Argument (1));

    declare
        Length : constant Natural := Natural (Streams.Size (File));
        Raw    : Ada.Streams.Stream_Element_Array (1 .. Ada.Streams.Stream_Element_Offset (Length));
        Table  : Machine.Text.Byte_String (1 .. Length);
        Last   : Ada.Streams.Stream_Element_Offset;
    begin
        Streams.Read (File, Raw, Last);
        Streams.Close (File);

        for I in Table'Range loop
            Table (I) := AML.Byte (Raw (Ada.Streams.Stream_Element_Offset (I)));
        end loop;

        X.Initialize (Status);
        X.Add_Table (Table, Handle, Status);
        Ada.Text_IO.Put_Line ("installed: " & AML.Exceptions.Name (Status));
    end;

    Run ((Kind => X.Setup_Work, Does => X.Load_Code, Table => Handle, others => <>), Result, Status);
    Ada.Text_IO.Put_Line ("loaded: " & AML.Exceptions.Name (Status));
    X.Release (Result);

    for I in 2 .. Ada.Command_Line.Argument_Count loop
        declare
            Path : constant String := Ada.Command_Line.Argument (I);
            Node : constant Core.Node_Index := Machine.Find (X.Data, Segments (Path));
        begin
            Run ((Kind => X.Client_Work, Does => X.Evaluate_Node, Node => Node, others => <>), Result, Status);
            Ada.Text_IO.Put_Line
                (Path & ": " & AML.Exceptions.Name (Status) & " " & AML.Value_Kind'Image (Result.Kind)
                 & " 0x" & AML.Word'Image (Result.Number));
            X.Release (Result);
        end;
    end loop;
end Server_Smoke;
