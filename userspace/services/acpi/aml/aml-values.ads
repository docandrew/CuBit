-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- The AML operand. Integers are carried inline; Strings, Buffers, Packages,
-- References and named-object payloads are reference-counted pool objects
-- (AML.Objects) and the Value holds their index. Named objects that have no
-- payload (Device, Scope) carry only their namespace node.
-------------------------------------------------------------------------------
pragma Ada_2022;

package AML.Values with SPARK_Mode, Pure is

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
         Alias_Kind);      --  Alias: Node is the target

    subtype Object_Type_Kind is Value_Kind range Uninitialized .. Debug_Kind;

    --  Kinds whose payload is a pool object.
    subtype Pooled_Kind is Value_Kind range String_Kind .. Reference_Kind
        with Static_Predicate => Pooled_Kind not in Device_Kind | Thermal_Zone_Kind | Debug_Kind;

    --  The kinds AML calls "data": what Store and arithmetic operate on.
    subtype Data_Kind is Value_Kind range Integer_Kind .. Package_Kind;

    type Value is record
        Kind   : Value_Kind   := Uninitialized;
        Number : Word         := 0;
        Object : Object_Index := No_Object;
        Node   : Node_Index   := No_Node;
    end record;

    Uninitialized_Value : constant Value := (others => <>);
    Debug_Value         : constant Value := (Kind => Debug_Kind, others => <>);

    function Integer_Value (Number : Word) return Value is
        (Kind => Integer_Kind, Number => Number, others => <>);

    function Is_Pooled (Item : Value) return Boolean is
        (Item.Kind in Pooled_Kind and then Item.Object /= No_Object);

    --  The number ACPI's ObjectType operator returns for a kind.
    function Object_Type_Code (Kind : Object_Type_Kind) return Word is
        (Word (Object_Type_Kind'Pos (Kind)));

end AML.Values;
