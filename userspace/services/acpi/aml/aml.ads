-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Root of the AML interpreter: the types that do not depend on how large an
-- interpreter instance is. Capacities are chosen at run time, when a
-- service instantiates AML.Core; the ranges here only keep size arithmetic
-- from overflowing and are far beyond any real firmware.
-------------------------------------------------------------------------------
pragma Ada_2022;

with Interfaces;

package AML with SPARK_Mode, Pure is

    subtype Byte is Interfaces.Unsigned_8;
    subtype Word is Interfaces.Unsigned_64;

    --  AML integers are 64 bits; DefinitionBlock revision 1 tables use 32.
    type Integer_Width is (Bits_32, Bits_64);

    --  A four-character AML name segment packed little-endian, as it appears
    --  in the table, so comparing and hashing names is one word operation.
    type Name_Segment is new Interfaces.Unsigned_32;

    Root_Segment : constant Name_Segment := 16#5F5F_5F5C#;  -- "\___"

    --  Ordered as ACPI ObjectType numbers them (0 .. 16), then the kinds
    --  ObjectType never reports directly.
    type Value_Kind is
        (Uninitialized,
         Integer_Kind,
         String_Kind,
         Buffer_Kind,
         Package_Kind,
         Field_Unit_Kind,
         Device_Kind,
         Event_Kind,
         Method_Kind,
         Mutex_Kind,
         Region_Kind,
         Power_Resource_Kind,
         Processor_Kind,
         Thermal_Zone_Kind,
         Buffer_Field_Kind,
         Table_Handle_Kind,
         Debug_Kind,
         Reference_Kind,   --  RefOf, Index, CondRefOf results
         Scope_Kind,       --  the root and Scope-only nodes
         Alias_Kind,       --  Alias: Node is the target

         --  Operand-only kinds: what a Target or SuperName operand names.
         --  They exist only while an operator is being evaluated.
         Local_Slot,       --  Number = Local number
         Arg_Slot,         --  Number = Arg number
         Name_Target,      --  Node
         No_Target,        --  NullName: discard
         Path_Literal);    --  an unresolved NameString; Number = its position

    subtype Object_Type_Kind is Value_Kind range Uninitialized .. Debug_Kind;

    --  Kinds whose payload is a pool object.
    subtype Pooled_Kind is Value_Kind range String_Kind .. Reference_Kind
        with Static_Predicate => Pooled_Kind not in Device_Kind | Thermal_Zone_Kind | Debug_Kind;

    subtype Target_Kind is Value_Kind range Local_Slot .. No_Target;

    --  The kinds AML calls "data": what Store and arithmetic operate on.
    subtype Data_Kind is Value_Kind range Integer_Kind .. Package_Kind;

    --  The number ACPI's ObjectType operator returns for a kind.
    function Object_Type_Code (Kind : Object_Type_Kind) return Word is
        (Word (Object_Type_Kind'Pos (Kind)));

    ---------------------------------------------------------------------------
    --  Capacity ranges for AML.Core's formals.
    ---------------------------------------------------------------------------

    Granule : constant := 16;   --  items per arena granule

    subtype Object_Capacity  is Positive range 1 .. 2 ** 24;
    subtype Node_Capacity    is Positive range 1 .. 2 ** 24;
    subtype Granule_Capacity is Positive range 1 .. 2 ** 26;   --  * Granule fits Positive
    subtype Code_Capacity    is Positive range 1 .. 2 ** 30;   --  loaded AML table bytes

    --  Executions under way at once over one machine's data (a client's
    --  evaluation, a GPE handler, an EC query): each has its own id, which
    --  is what owns a Mutex or a Serialized method's lock.
    Max_Executions : constant := 255;

    type Execution_Index is range 0 .. Max_Executions;
    subtype Execution_Id is Execution_Index range 1 .. Max_Executions;

    No_Execution : constant Execution_Index := 0;

    --  What a region provider did with one datum: Done; Refused (it cannot,
    --  ever: the access fails); or Busy (not now: nothing was done, and the
    --  provider tells the service when the space is ready, e.g. an EC in the
    --  middle of a transaction, or the FACS Global Lock held by firmware).
    type Region_Outcome is (Done, Refused, Busy);

end AML;
