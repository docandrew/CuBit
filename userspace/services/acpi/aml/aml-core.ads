-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- One AML interpreter instance, sized by its formals. A service
-- instantiates AML.Core once (and each child once), typically inside its
-- start-up procedure with capacities computed from its tables or its
-- manifest. Every index subtype below is ranged to its pool, so indexing
-- by one needs no precondition and no run-time check.
--
-- This unit holds the operand type, Value. Integers are inline; Strings,
-- Buffers, Packages, References and named-object payloads are
-- reference-counted pool objects (AML.Core.Objects) and the Value holds
-- their index. Named objects with no payload (Device, Scope) carry only
-- their namespace node.
-------------------------------------------------------------------------------
pragma Ada_2022;

generic
    Object_Count     : Object_Capacity;
    Node_Count       : Node_Capacity;
    Byte_Granules    : Granule_Capacity;   --  String/Buffer bytes, in granules
    Element_Granules : Granule_Capacity;   --  Package elements, in granules
package AML.Core with SPARK_Mode is

    --  Index 0 is "none" for every pool, so a default record is empty.
    subtype Object_Index is Natural range 0 .. Object_Count;
    subtype Object_Id    is Object_Index range 1 .. Object_Count;
    subtype Node_Index   is Natural range 0 .. Node_Count;
    subtype Node_Id      is Node_Index range 1 .. Node_Count;

    No_Object : constant Object_Index := 0;
    No_Node   : constant Node_Index   := 0;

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

end AML.Core;
