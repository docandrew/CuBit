-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- The hosted platform for acpi.svc's tests: a monotonic clock, operation
-- regions as sparse memory per space (as acpiexec simulates them), a FACS
-- lock that is always free, and Debug and Fatal printed. Every space is
-- ready at once.
-------------------------------------------------------------------------------
pragma Ada_2022;

with Ada.Containers.Hashed_Maps;
with Ada.Real_Time;
with Ada.Text_IO;

package body ACPI_Server_Platform with SPARK_Mode => Off is

    use type AML.Word;
    use type AML.Byte;
    use type Ada.Real_Time.Time;

    --  Hosted test scaffolding, not part of the service: the native body
    --  is SPARK.

    Started : constant Ada.Real_Time.Time := Ada.Real_Time.Clock;

    Ticks_Per_Second : constant := 10_000_000;

    type Cell is record
        Space   : AML.Byte;
        Address : AML.Word;
    end record;

    function Hash (Item : Cell) return Ada.Containers.Hash_Type is
        (Ada.Containers.Hash_Type'Mod (Item.Address * 16#9E37_79B9# + AML.Word (Item.Space)));

    package Memories is new Ada.Containers.Hashed_Maps
        (Key_Type => Cell, Element_Type => AML.Byte, Hash => Hash, Equivalent_Keys => "=");

    Memory : Memories.Map;

    function Read_Timer return AML.Word is
        (AML.Word (Long_Long_Integer (Ada.Real_Time.To_Duration (Ada.Real_Time.Clock - Started) * Ticks_Per_Second)));

    procedure Read_Region
        (Region  : Natural;
         Space   : AML.Byte;
         Address : AML.Word;
         Width   : ACPI_FADT.Transactions.Access_Width;
         Datum   : out AML.Word;
         Outcome : out AML.Region_Outcome)
    is
        pragma Unreferenced (Region);
        Found : Memories.Cursor;
    begin
        Datum := 0;

        for I in reverse 0 .. ACPI_FADT.Transactions.Octets (Width) - 1 loop
            Found := Memory.Find ((Space, Address + AML.Word (I)));
            Datum := Datum * 256 + (if Memories.Has_Element (Found) then AML.Word (Memories.Element (Found)) else 0);
        end loop;

        Outcome := AML.Done;
    end Read_Region;

    procedure Write_Region
        (Region  : Natural;
         Space   : AML.Byte;
         Address : AML.Word;
         Width   : ACPI_FADT.Transactions.Access_Width;
         Datum   : AML.Word;
         Outcome : out AML.Region_Outcome)
    is
        pragma Unreferenced (Region);
        Rest : AML.Word := Datum;
    begin
        for I in 0 .. ACPI_FADT.Transactions.Octets (Width) - 1 loop
            Memory.Include ((Space, Address + AML.Word (I)), AML.Byte (Rest mod 256));
            Rest := Rest / 256;
        end loop;

        Outcome := AML.Done;
    end Write_Region;

    procedure Global_Lock (Take : Boolean; Outcome : out AML.Region_Outcome) is
        pragma Unreferenced (Take);
    begin
        Outcome := AML.Done;
    end Global_Lock;

    function Ready (Space : AML.Byte) return Boolean is
        pragma Unreferenced (Space);
    begin
        return True;
    end Ready;

    procedure Debug_Output (Text : String) is
    begin
        Ada.Text_IO.Put_Line ("ACPI Debug: " & Text);
    end Debug_Output;

    procedure Report_Fatal (Kind : AML.Byte; Code : AML.Word; Argument : AML.Word) is
    begin
        Ada.Text_IO.Put_Line ("ACPI Fatal:" & Kind'Image & Code'Image & Argument'Image);
    end Report_Fatal;

end ACPI_Server_Platform;
