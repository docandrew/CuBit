-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- The object pool: reference-counted records for every Value kind that has
-- a payload (String, Buffer, Package, Reference, and the named-object
-- kinds), with the arenas that hold String/Buffer bytes and Package
-- elements.
--
-- Ownership: every place that holds a Value (an operand slot, a Local or
-- Arg, a Package element, a namespace node) owns one reference to its
-- object. Copying a Value into a second place takes Retain; dropping it
-- takes Release. When the count reaches zero the object and its payload are
-- freed, and the references its payload held are dropped in turn. Freeing
-- walks a chain threaded through the dead records, so a deep Package graph
-- is freed without recursion or extra storage.
--
-- Safety is by type. Object indexes are ranged to the pool. A payload is a
-- block and a length whose predicate keeps the length within the block,
-- and blocks cannot extend past their arena. So any offset below a
-- payload's length is in range. The one relation the pool keeps (Valid) is
-- that payload blocks lie below each arena's Top, which is what Release
-- needs to hand a block back.
--
-- Not proved: that each count equals its number of holders. Dropping a
-- reference therefore keeps one guard against a count that is already 0.
-------------------------------------------------------------------------------
pragma Ada_2022;

with AML.Core.Heap;

generic
package AML.Core.Objects with SPARK_Mode is

    --  The pool's own arenas.
    package Heap is new AML.Core.Heap;

    --  Saturates: hostile AML can make any number of references, and an
    --  object whose count reaches the top is simply never freed.
    type Ref_Count is range 0 .. 2 ** 31 - 1;

    --  What a Reference object refers to.
    type Reference_Class is
        (Named_Reference,     --  RefOf (Name): N1
         Element_Reference,   --  Index (Package, I): Target = package, A = I
         Byte_Reference,      --  Index (Buffer or String, I): Target, A = I
         Slot_Reference);     --  RefOf (Local/Arg): A = the slot, B = its frame, C = its call's tag

    type Byte_Payload is record
        Block  : Heap.Byte_Block := Heap.No_Byte_Block;
        Length : Natural := 0;
    end record
        with Dynamic_Predicate =>
            (if Byte_Payload.Block.Slot = 0 then Byte_Payload.Length = 0
             else Byte_Payload.Length in 1 .. Heap.Class_Size (Byte_Payload.Block.Class));

    type Element_Payload is record
        Block  : Heap.Element_Block := Heap.No_Element_Block;
        Length : Natural := 0;
    end record
        with Dynamic_Predicate =>
            (if Element_Payload.Block.Slot = 0 then Element_Payload.Length = 0
             else Element_Payload.Length in 1 .. Heap.Class_Size (Element_Payload.Block.Class));

    --  Kind-specific fields; their meaning per kind is documented where
    --  each kind is constructed.
    type Object_Record is record
        Kind     : Value_Kind      := Uninitialized;
        Bytes    : Byte_Payload;
        Elements : Element_Payload;
        A, B, C  : Word            := 0;
        N1, N2   : Node_Index      := No_Node;
        G1, G2   : Node_Generation := 0;                    --  N1's and N2's generations
        Target   : Object_Index    := No_Object;
        Class    : Reference_Class := Named_Reference;
        Held     : Value           := Uninitialized_Value;
        Code     : Code_Span;                               --  a Method's body
        Owner    : Execution_Index := No_Execution;         --  a held lock's execution
    end record;

    type Object_Array is array (Object_Id) of Object_Record;
    type Count_Array  is array (Object_Id) of Ref_Count;
    type Link_Array   is array (Object_Id) of Object_Index;

    type Pool is record
        Records   : Object_Array;
        Refs      : Count_Array  := [others => 0];
        Links     : Link_Array   := [others => No_Object];   --  free and dying chains
        Top       : Object_Index := No_Object;
        Free_Head : Object_Index := No_Object;
        Bytes     : Heap.Byte_Store;
        Elements  : Heap.Element_Store;
    end record;

    function Valid (P : Pool) return Boolean is
        (Heap.Valid (P.Bytes)
         and then Heap.Valid (P.Elements)
         and then (for all I in Object_Id =>
                       P.Records (I).Bytes.Block.Slot <= P.Bytes.Top
                       and then P.Records (I).Elements.Block.Slot <= P.Elements.Top));

    function Kind_Of (P : Pool; Object : Object_Id) return Value_Kind is
        (P.Records (Object).Kind);

    --  Bytes in a String or Buffer; 0 for every other kind.
    function Byte_Length (P : Pool; Object : Object_Id) return Natural is
        (P.Records (Object).Bytes.Length);

    --  Elements in a Package; 0 for every other kind.
    function Element_Count (P : Pool; Object : Object_Id) return Natural is
        (P.Records (Object).Elements.Length);

    ---------------------------------------------------------------------------
    --  Construction. Each returns an object with one reference, owned by the
    --  caller, or Done = False and No_Object when capacity is exhausted.
    ---------------------------------------------------------------------------

    procedure Create (P : in out Pool; Kind : Value_Kind; Object : out Object_Index; Done : out Boolean)
        with Pre  => Valid (P),
             Post => Valid (P) and then (if Done then Object /= No_Object else Object = No_Object);

    --  String of Length characters, contents undefined until written.
    procedure Create_String (P : in out Pool; Length : Natural; Object : out Object_Index; Done : out Boolean)
        with Pre  => Valid (P),
             Post => Valid (P)
                     and then (if Done then Object /= No_Object and then Byte_Length (P, Object) = Length
                               else Object = No_Object);

    --  Buffer of Length zero bytes.
    procedure Create_Buffer (P : in out Pool; Length : Natural; Object : out Object_Index; Done : out Boolean)
        with Pre  => Valid (P),
             Post => Valid (P)
                     and then (if Done then Object /= No_Object and then Byte_Length (P, Object) = Length
                               else Object = No_Object);

    --  Package of Count Uninitialized elements.
    procedure Create_Package (P : in out Pool; Count : Natural; Object : out Object_Index; Done : out Boolean)
        with Pre  => Valid (P),
             Post => Valid (P)
                     and then (if Done then Object /= No_Object and then Element_Count (P, Object) = Count
                               else Object = No_Object);

    ---------------------------------------------------------------------------
    --  Ownership
    ---------------------------------------------------------------------------

    --  Adds a reference for a second holder of Item. Takes only the counts,
    --  so a caller keeps every other fact about its pool.
    procedure Retain (Refs : in out Count_Array; Item : Value);

    --  What a non-payload object says about itself, beyond its kind; each
    --  kind's use of the fields is documented where the kind is created.
    type Description is record
        A, B, C : Word            := 0;
        N1, N2  : Node_Index      := No_Node;
        G1, G2  : Node_Generation := 0;
        Target  : Object_Index    := No_Object;
        Class   : Reference_Class := Named_Reference;
        Held    : Value           := Uninitialized_Value;
        Code    : Code_Span       := Empty_Span;
    end record;

    --  Fills in a fresh object's description in one update, so a caller
    --  keeps the pool's invariant without reasoning field by field.
    procedure Describe (P : in out Pool; Object : Object_Id; Facts : Description)
        with Pre => Valid (P), Post => Valid (P);

    --  An Event's count of signals not yet waited for (its B).
    function Signals (P : Pool; Object : Object_Id) return Word is
        (P.Records (Object).B);

    procedure Set_Signals (P : in out Pool; Object : Object_Id; Count : Word)
        with Pre => Valid (P), Post => Valid (P);

    --  A lock: a Mutex, or a Serialized method's own. Depth counts its
    --  acquisitions by the evaluation holding it (0: free), Origin is the
    --  sync level to restore when it is let go, and Next links the
    --  evaluation's held Mutexes, newest first (its B, C and Target).
    function Lock_Depth (P : Pool; Object : Object_Id) return Word is
        (P.Records (Object).B);

    function Lock_Origin (P : Pool; Object : Object_Id) return Word is
        (P.Records (Object).C);

    function Lock_Next (P : Pool; Object : Object_Id) return Object_Index is
        (P.Records (Object).Target);

    --  At Depth 0 the lock is free and owned by no execution.
    procedure Set_Lock (P : in out Pool; Object : Object_Id; Depth, Origin : Word; Next : Object_Index)
        with Pre => Valid (P), Post => Valid (P);

    --  The execution holding a lock (No_Execution: free).
    function Lock_Owner (P : Pool; Object : Object_Id) return Execution_Index is
        (P.Records (Object).Owner);

    procedure Set_Owner (P : in out Pool; Object : Object_Id; Owner : Execution_Index)
        with Pre => Valid (P), Post => Valid (P);

    --  A table's record, once loaded: the node it was loaded under (its
    --  N1) and the newest node its code created, heading the chain an
    --  Unload removes (its N2).
    procedure Set_Loaded (P : in out Pool; Object : Object_Id; Under, Owned : Node_Index)
        with Pre => Valid (P), Post => Valid (P);

    --  Drops the holder's reference, freeing the object (and dropping what
    --  its payload held) if it was the last. Item becomes Uninitialized, so
    --  a holder cannot give the same reference up twice.
    procedure Release (P : in out Pool; Item : in out Value)
        with Pre  => Valid (P),
             Post => Valid (P) and then Item = Uninitialized_Value;

    ---------------------------------------------------------------------------
    --  String and Buffer bytes. Offsets are zero-based, as in AML; the
    --  caller has checked them against the length the AML operation names.
    --  These take only the byte array and the payload they touch, so they
    --  can change nothing else.
    ---------------------------------------------------------------------------

    function Byte_At (Data : Heap.Byte_Arena; Payload : Byte_Payload; Offset : Natural) return Byte
        with Pre => Offset < Payload.Length;

    procedure Set_Byte (Data : in out Heap.Byte_Arena; Payload : Byte_Payload; Offset : Natural; Item : Byte)
        with Pre => Offset < Payload.Length;

    --  Copies Count bytes between (or within) Strings and Buffers.
    procedure Copy_Bytes
        (Data        : in out Heap.Byte_Arena;
         Source      : Byte_Payload;
         From        : Natural;
         Destination : Byte_Payload;
         To          : Natural;
         Count       : Natural)
        with Pre => From <= Source.Length and then Count <= Source.Length - From
                    and then To <= Destination.Length and then Count <= Destination.Length - To;

    ---------------------------------------------------------------------------
    --  Package elements. Indexes are zero-based, as in AML.
    ---------------------------------------------------------------------------

    --  The element itself, without taking a reference.
    function Element_At (P : Pool; Package_Object : Object_Id; Index : Natural) return Value
        with Pre => Index < Element_Count (P, Package_Object);

    --  Stores Item as element Index, taking over the caller's reference and
    --  releasing the element it replaces.
    procedure Put_Element (P : in out Pool; Package_Object : Object_Id; Index : Natural; Item : in out Value)
        with Pre  => Valid (P) and then Index < Element_Count (P, Package_Object),
             Post => Valid (P) and then Item = Uninitialized_Value;

end AML.Core.Objects;
