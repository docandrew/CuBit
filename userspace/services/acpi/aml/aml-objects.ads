-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- The object pool: reference-counted records for every Value kind that has
-- a payload (String, Buffer, Package, Reference, and the named-object
-- kinds), plus the arenas that hold String/Buffer bytes and Package
-- elements.
--
-- Ownership: every place that holds a Value (an operand slot, a Local or
-- Arg, a Package element, a namespace node) owns one reference to its
-- object. Copying a Value into a second place takes Retain; dropping it
-- takes Release. When the count reaches zero the object and its payload are
-- freed, and the references its payload held are dropped in turn. Freeing
-- walks a chain threaded through the dead objects, so a deep Package graph
-- is freed without recursion or extra storage.
--
-- Every accessor checks that its object is live and its index in range,
-- and reports failure rather than trusting the caller; a stale index can
-- never reach out of bounds.
-------------------------------------------------------------------------------
pragma Ada_2022;

with AML.Heap;
with AML.Values;

package AML.Objects with SPARK_Mode is

    use AML.Values;

    --  Saturates: an object whose count reaches the top is never freed.
    type Ref_Count is range 0 .. 2 ** 31 - 1;

    --  What a Reference object refers to.
    type Reference_Class is
        (Named_Reference,     --  RefOf (Name): Node
         Element_Reference,   --  Index (Package, I): Target = package, A = I
         Byte_Reference,      --  Index (Buffer or String, I): Target, A = I
         Value_Reference);    --  RefOf (Local/Arg): Target holds a copied Value

    --  Kind-specific fields. Their meaning per kind is documented at each
    --  constructor in the units that create those kinds.
    type Object_Record is record
        Kind      : Value_Kind     := Uninitialized;
        Refs      : Ref_Count      := 0;
        Payload   : AML.Heap.Block := AML.Heap.No_Block;
        Length    : Natural        := 0;
        A, B, C   : Word           := 0;
        N1, N2    : Node_Index     := No_Node;
        Target    : Object_Index   := No_Object;
        Class     : Reference_Class := Named_Reference;
        Held      : Value          := Uninitialized_Value;
        Next_Free : Object_Index   := No_Object;
    end record;

    type Object_Array is array (Positive range <>) of Object_Record;

    type Pool
        (Object_Capacity  : Object_Count;
         Byte_Capacity    : Byte_Count;
         Element_Capacity : Element_Count)
    is record
        Objects   : Object_Array (1 .. Object_Capacity);
        Top       : Object_Count := 0;
        Free_Head : Object_Index := No_Object;
        Live      : Object_Count := 0;
        Bytes     : AML.Heap.Byte_Store (Byte_Capacity);
        Elements  : AML.Heap.Element_Store (Element_Capacity);
    end record;

    function Valid (P : Pool) return Boolean is
        (P.Top <= P.Object_Capacity
         and then P.Free_Head <= P.Top
         and then AML.Heap.Valid (P.Bytes)
         and then AML.Heap.Valid (P.Elements));

    function Is_Live (P : Pool; Object : Object_Index) return Boolean is
        (Object in 1 .. P.Top and then P.Objects (Object).Refs > 0)
        with Pre => Valid (P);

    function Kind_Of (P : Pool; Object : Object_Index) return Value_Kind is
        (if Is_Live (P, Object) then P.Objects (Object).Kind else Uninitialized)
        with Pre => Valid (P);

    function Length_Of (P : Pool; Object : Object_Index) return Natural is
        (if Is_Live (P, Object) then P.Objects (Object).Length else 0)
        with Pre => Valid (P);

    ---------------------------------------------------------------------------
    --  Construction. Each returns a live object with one reference, owned by
    --  the caller, or Done = False and No_Object when capacity is exhausted.
    ---------------------------------------------------------------------------

    --  A payload-free object of Kind; the caller fills kind-specific fields.
    procedure Create (P : in out Pool; Kind : Value_Kind; Object : out Object_Index; Done : out Boolean)
        with Pre  => Valid (P),
             Post => Valid (P) and then (if Done then Is_Live (P, Object) else Object = No_Object);

    --  String of Length characters (contents undefined until written).
    procedure Create_String (P : in out Pool; Length : Natural; Object : out Object_Index; Done : out Boolean)
        with Pre  => Valid (P),
             Post => Valid (P) and then (if Done then Is_Live (P, Object) else Object = No_Object);

    --  Buffer of Length bytes, all zero.
    procedure Create_Buffer (P : in out Pool; Length : Natural; Object : out Object_Index; Done : out Boolean)
        with Pre  => Valid (P),
             Post => Valid (P) and then (if Done then Is_Live (P, Object) else Object = No_Object);

    --  Package of Count elements, all Uninitialized.
    procedure Create_Package (P : in out Pool; Count : Natural; Object : out Object_Index; Done : out Boolean)
        with Pre  => Valid (P),
             Post => Valid (P) and then (if Done then Is_Live (P, Object) else Object = No_Object);

    ---------------------------------------------------------------------------
    --  Ownership
    ---------------------------------------------------------------------------

    --  Adds a reference for a second holder of Item. No effect on values
    --  that carry no pool object.
    procedure Retain (P : in out Pool; Item : Value)
        with Pre => Valid (P), Post => Valid (P);

    --  Drops the holder's reference; frees the object (and drops what its
    --  payload holds) when it was the last one. Item becomes Uninitialized.
    procedure Release (P : in out Pool; Item : in out Value)
        with Pre => Valid (P), Post => Valid (P) and then Item = Uninitialized_Value;

    ---------------------------------------------------------------------------
    --  String and Buffer bytes. Offsets are zero-based, as in AML.
    ---------------------------------------------------------------------------

    function Byte_At (P : Pool; Object : Object_Index; Offset : Natural) return Byte
        with Pre => Valid (P);
    --  Returns 0 for a dead object or an offset past the end.

    procedure Set_Byte (P : in out Pool; Object : Object_Index; Offset : Natural; Item : Byte)
        with Pre => Valid (P), Post => Valid (P);
    --  Ignored for a dead object or an offset past the end.

    --  Copies Count bytes; Done is False (and nothing changes) unless both
    --  ranges lie within their live objects.
    procedure Copy_Bytes
        (P           : in out Pool;
         Source      : Object_Index;
         From        : Natural;
         Destination : Object_Index;
         To          : Natural;
         Count       : Natural;
         Done        : out Boolean)
        with Pre => Valid (P), Post => Valid (P);

    --  Shortens a String or Buffer in place (its block keeps its size).
    procedure Truncate (P : in out Pool; Object : Object_Index; Length : Natural)
        with Pre => Valid (P), Post => Valid (P);

    ---------------------------------------------------------------------------
    --  Package elements. Indexes are zero-based, as in AML.
    ---------------------------------------------------------------------------

    --  The element itself, without taking a reference.
    function Element_At (P : Pool; Package_Object : Object_Index; Index : Natural) return Value
        with Pre => Valid (P);

    --  Stores Item as element Index, taking over the caller's reference and
    --  releasing the element it replaces. If the package or index is bad,
    --  Item is released instead and Done is False. Item is cleared either way.
    procedure Put_Element
        (P              : in out Pool;
         Package_Object : Object_Index;
         Index          : Natural;
         Item           : in out Value;
         Done           : out Boolean)
        with Pre => Valid (P), Post => Valid (P) and then Item = Uninitialized_Value;

end AML.Objects;
