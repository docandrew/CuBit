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
    Code_Bytes       : Code_Capacity;      --  bytes of loaded AML tables
package AML.Core with SPARK_Mode is

    use type Interfaces.Unsigned_64;

    --  Index 0 is "none" for every pool, so a default record is empty.
    subtype Object_Index is Natural range 0 .. Object_Count;
    subtype Object_Id    is Object_Index range 1 .. Object_Count;
    subtype Node_Index   is Natural range 0 .. Node_Count;
    subtype Node_Id      is Node_Index range 1 .. Node_Count;

    No_Object : constant Object_Index := 0;
    No_Node   : constant Node_Index   := 0;

    --  Arena sizes, in granules of Granule items.
    Byte_Slots    : constant Positive := Byte_Granules;
    Element_Slots : constant Positive := Element_Granules;

    --  Positions in the code arena, where loaded tables' AML lives,
    --  immutable once loaded. Code_Index 0 is "before the first byte".
    subtype Code_Index    is Natural range 0 .. Code_Bytes;
    subtype Code_Position is Code_Index range 1 .. Code_Bytes;

    --  A run of code bytes: a method body, a package's contents, a whole
    --  table. Empty when Last = First - 1, which may sit just past the end
    --  of the arena. It can never extend past the arena, so reading any
    --  position from First to Last is in range.
    subtype Code_Cursor is Natural range 1 .. Code_Bytes + 1;

    type Code_Span is record
        First : Code_Cursor := 1;
        Last  : Code_Index  := 0;
    end record
        with Dynamic_Predicate => Code_Span.Last >= Code_Span.First - 1;

    Empty_Span : constant Code_Span := (First => 1, Last => 0);

    --  From_Constant: an Integer that Zero, One, Ones or Revision made in
    --  the AML (ACPICA's AOPOBJ_AML_CONSTANT): a store to it does nothing.
    --  How many times a namespace slot has been given back: a value that
    --  names a node carries its generation, so once the node is removed
    --  (its method returned, its table unloaded) the value names nothing,
    --  never the node that reuses the slot. A slot at the last generation
    --  is retired, not reused.
    type Node_Generation is range 0 .. 2 ** 32 - 1;

    type Value is record
        Kind          : Value_Kind   := Uninitialized;
        From_Constant : Boolean      := False;
        Generation    : Node_Generation := 0;   --  of Node, when it names one
        Number        : Word         := 0;
        Object        : Object_Index := No_Object;
        Node          : Node_Index   := No_Node;
    end record;

    Uninitialized_Value : constant Value := (others => <>);
    Debug_Value         : constant Value := (Kind => Debug_Kind, others => <>);

    --  What a failed operator leaves whatever waited for it when \_ERR lets
    --  execution go on (hosted tests only): using it is AE_AML_NO_RETURN_VALUE,
    --  as ACPICA reports a missing operand.
    Missing_Marker : constant Word := 16#4D49_5353#;   --  "MISS"
    Missing_Value  : constant Value := (Kind => Uninitialized, Number => Missing_Marker, others => <>);

    function Is_Missing (Item : Value) return Boolean is
        (Item.Kind = Uninitialized and then Item.Number = Missing_Marker);

    --  An operand whose own reading failed (an uninitialized Local, say) and
    --  was handled: the operator that waited for it does not run, and is not
    --  reported again, as ACPICA fails the operator once while resolving its
    --  operands (hosted \_ERR routing only).
    Failed_Marker : constant Word := 16#4641_494C#;   --  "FAIL"
    Failed_Value  : constant Value := (Kind => Uninitialized, Number => Failed_Marker, others => <>);

    function Is_Failed (Item : Value) return Boolean is
        (Item.Kind = Uninitialized and then Item.Number = Failed_Marker);

    --  A reference to a named object, without an object of its own, comes
    --  in two kinds, as ACPICA's do: a name a Package's initializer kept
    --  (ACPI_REFCLASS_NAME), which reads as the object it names when the
    --  element is fetched, and one RefOf made (ACPI_REFCLASS_REFOF), marked
    --  in Number, which stays a reference.
    Ref_Of_Marker : constant Word := 1;

    function Is_Kept_Name (Item : Value) return Boolean is
        (Item.Kind = Reference_Kind and then Item.Object = No_Object and then Item.Node /= No_Node
         and then Item.Number /= Ref_Of_Marker);

    function Integer_Value (Number : Word) return Value is
        (Kind => Integer_Kind, Number => Number, others => <>);

    function Is_Pooled (Item : Value) return Boolean is
        (Item.Kind in Pooled_Kind and then Item.Object /= No_Object);

end AML.Core;
