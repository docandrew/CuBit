-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Root of the AML core: index subtypes and the compile-time ceilings every
-- capacity is checked against. A service chooses its actual capacities at
-- start-up, within these ceilings; nothing here allocates.
-------------------------------------------------------------------------------
pragma Ada_2022;

with Interfaces;

package AML with SPARK_Mode, Pure is

    subtype Byte is Interfaces.Unsigned_8;
    subtype Word is Interfaces.Unsigned_64;

    --  AML integers are 64 bits; DefinitionBlock revision 1 tables use 32.
    type Integer_Width is (Bits_32, Bits_64);

    ---------------------------------------------------------------------------
    --  Ceilings. Real capacities are discriminants no larger than these.
    ---------------------------------------------------------------------------

    Max_Nodes         : constant := 2 ** 20;
    Max_Objects       : constant := 2 ** 20;
    Max_Heap_Bytes    : constant := 2 ** 26;
    Max_Heap_Elements : constant := 2 ** 22;
    Max_Tables        : constant := 256;

    --  Index 0 is "none" for every pool, so a zeroed record is empty.
    subtype Node_Count   is Natural range 0 .. Max_Nodes;
    subtype Node_Index   is Node_Count;
    subtype Object_Count is Natural range 0 .. Max_Objects;
    subtype Object_Index is Object_Count;
    subtype Table_Count  is Natural range 0 .. Max_Tables;
    subtype Table_Index  is Table_Count;

    No_Node   : constant Node_Index   := 0;
    No_Object : constant Object_Index := 0;
    No_Table  : constant Table_Index  := 0;

    --  Byte and element storage offsets; 0 is "no storage".
    subtype Byte_Count    is Natural range 0 .. Max_Heap_Bytes;
    subtype Element_Count is Natural range 0 .. Max_Heap_Elements;

    --  A four-character AML name segment packed little-endian, as it appears
    --  in the table, so comparing and hashing names is one word operation.
    type Name_Segment is new Interfaces.Unsigned_32;

    Root_Segment : constant Name_Segment := 16#5F5F_5F5C#;  -- "\___"

end AML;
