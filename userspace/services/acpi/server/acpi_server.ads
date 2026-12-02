-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- acpi.svc's one AML machine: its capacities (fixed per build), the core
-- and machine instances over ACPI_Server_Platform, and the machine's data,
-- which every execution shares (ACPI_Server.Executions).
-------------------------------------------------------------------------------
pragma Ada_2022;

with AML.Core;
with AML.Core.Machine;
with ACPI_Server_Platform;

package ACPI_Server with SPARK_Mode is

    use type AML.Name_Segment;

    ---------------------------------------------------------------------------
    --  Capacities, sized for the largest firmware seen (a laptop's DSDT and
    --  SSDTs: some 500 KB of AML, about 20 000 names) with room to spare.
    ---------------------------------------------------------------------------

    Objects          : constant := 131_072;
    Nodes            : constant := 65_536;
    Byte_Granules    : constant := 262_144;   --  4 MiB of String and Buffer bytes
    Element_Granules : constant := 65_536;    --  1 M package elements
    Code_Bytes       : constant := 4_194_304; --  loaded tables' AML

    Pending_Depth : constant := 1_024;   --  operators in flight, per execution
    Block_Depth   : constant := 512;     --  open blocks, per execution
    Call_Depth    : constant := 64;      --  nested calls, per execution
    Notice_Depth  : constant := 256;     --  Notify requests not yet taken

    --  Executions at once: the startup walk, clients' evaluations, GPE
    --  handlers, EC queries, Notify handlers and PCI route setup.
    Max_Executions : constant := 16;

    package Core is new AML.Core
        (Object_Count     => Objects,
         Node_Count       => Nodes,
         Byte_Granules    => Byte_Granules,
         Element_Granules => Element_Granules,
         Code_Bytes       => Code_Bytes);

    package Machine is new Core.Machine
        (Pending_Depth => Pending_Depth,
         Block_Depth   => Block_Depth,
         Call_Depth    => Call_Depth,
         Notice_Depth  => Notice_Depth,
         Executions    => Max_Executions,
         Read_Timer    => ACPI_Server_Platform.Read_Timer,
         Read_Region   => ACPI_Server_Platform.Read_Region,
         Write_Region  => ACPI_Server_Platform.Write_Region,
         Global_Lock   => ACPI_Server_Platform.Global_Lock,
         Has_Handler   => ACPI_Server_Platform.Has_Handler,
         Debug_Output  => ACPI_Server_Platform.Debug_Output,
         Report_Fatal       => ACPI_Server_Platform.Report_Fatal,
         Supports_Interface => ACPI_Server_Platform.Supports_Interface);

    --  A name segment from its four characters ("_INI"), as the namespace
    --  holds it (the first character in the low byte).
    function Segment_Of (Name : String) return AML.Name_Segment is
        (AML.Name_Segment (Character'Pos (Name (Name'First)))
         or AML.Shift_Left (AML.Name_Segment (Character'Pos (Name (Name'First + 1))), 8)
         or AML.Shift_Left (AML.Name_Segment (Character'Pos (Name (Name'First + 2))), 16)
         or AML.Shift_Left (AML.Name_Segment (Character'Pos (Name (Name'First + 3))), 24))
        with Pre => Name'Length = 4;

end ACPI_Server;
