-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Payload storage for pool objects: a byte arena for String and Buffer
-- contents and a Value arena for Package elements.
--
-- Each arena is carved into 16-item granules. A block is a power-of-two
-- run of granules, carved once from a bump pointer (Top) and recycled
-- through one free list per size class.
--
-- Safety is by type: a Byte_Block or Element_Block cannot name a run that
-- extends past its arena, so any offset below its class size is in range.
-- The arena's own bookkeeping keeps one internal relation (Valid): each
-- carved block's class is fixed when it is carved, and every free list
-- links only carved blocks of its own class. Release takes a block's class
-- from that map, so a caller cannot mislabel one. The only fact a caller
-- needs is the one Allocate returns: the block lies below Top, which never
-- falls.
-------------------------------------------------------------------------------
pragma Ada_2022;

generic
package AML.Core.Heap with SPARK_Mode is

    Class_Count : constant := 27;

    subtype Size_Class is Natural range 0 .. Class_Count - 1;

    --  2 ** Class granules per block, written out so each is a known
    --  constant to the prover.
    Class_Granules : constant array (Size_Class) of Positive :=
        [1, 2, 4, 8, 16, 32, 64, 128, 256, 512, 1_024, 2_048, 4_096, 8_192, 16_384, 32_768, 65_536,
         131_072, 262_144, 524_288, 1_048_576, 2_097_152, 4_194_304, 8_388_608, 16_777_216, 33_554_432,
         67_108_864];

    function Class_Size (Class : Size_Class) return Positive is
        (Class_Granules (Class) * Granule);

    Largest_Block : constant := 67_108_864 * Granule;

    --  The smallest class whose blocks hold Length items.
    function Class_For (Length : Positive) return Size_Class
        with Pre  => Length <= Largest_Block,
             Post => Class_Size (Class_For'Result) >= Length;

    type Slot_Classes is array (Positive range <>) of Size_Class;
    type Class_Heads  is array (Size_Class) of Natural;

    ---------------------------------------------------------------------------
    --  Byte arena
    ---------------------------------------------------------------------------

    Byte_Slots    : constant Positive := Byte_Granules;
    Byte_Capacity : constant Positive := Byte_Slots * Granule;

    subtype Byte_Slot     is Natural range 0 .. Byte_Slots;
    subtype Byte_Position is Positive range 1 .. Byte_Capacity;

    --  Slot = 0 is no storage. Otherwise the whole run fits the arena.
    type Byte_Block is record
        Slot  : Byte_Slot  := 0;
        Class : Size_Class := 0;
    end record
        with Dynamic_Predicate =>
            Byte_Block.Slot = 0 or else Class_Granules (Byte_Block.Class) <= Byte_Slots - Byte_Block.Slot + 1;

    No_Byte_Block : constant Byte_Block := (others => <>);

    function First_Byte (Item : Byte_Block) return Byte_Position is
        ((Item.Slot - 1) * Granule + 1)
        with Pre => Item.Slot /= 0;

    type Byte_Array  is array (Byte_Position range <>) of Byte;
    subtype Byte_Arena is Byte_Array (Byte_Position);
    type Byte_Links  is array (Positive range <>) of Byte_Slot;

    type Byte_Store is record
        Data    : Byte_Arena := [others => 0];
        Top     : Byte_Slot := 0;
        Classes : Slot_Classes (1 .. Byte_Slots) := [others => 0];
        Links   : Byte_Links (1 .. Byte_Slots) := [others => 0];
        Free    : Class_Heads := [others => 0];
    end record;

    function Valid (Store : Byte_Store) return Boolean is
        ((for all K in 1 .. Store.Top => Class_Granules (Store.Classes (K)) <= Store.Top - K + 1)
         and then (for all K in Store.Top + 1 .. Byte_Slots => Store.Classes (K) = 0)
         and then (for all C in Size_Class =>
                       Store.Free (C) = 0
                       or else (Store.Free (C) <= Store.Top and then Store.Classes (Store.Free (C)) = C))
         and then (for all K in 1 .. Byte_Slots =>
                       Store.Links (K) = 0
                       or else (Store.Links (K) <= Store.Top
                                and then Store.Classes (Store.Links (K)) = Store.Classes (K))));

    procedure Allocate (Store : in out Byte_Store; Length : Natural; Item : out Byte_Block; Done : out Boolean)
        with Pre  => Valid (Store),
             Post => Valid (Store)
                     and then Store.Top >= Store.Top'Old
                     and then (if Done and then Length > 0
                               then Item.Slot in 1 .. Store.Top and then Class_Size (Item.Class) >= Length
                               else Item = No_Byte_Block);

    procedure Release (Store : in out Byte_Store; Slot : Byte_Slot)
        with Pre  => Valid (Store) and then Slot in 1 .. Store.Top,
             Post => Valid (Store) and then Store.Top = Store.Top'Old;

    ---------------------------------------------------------------------------
    --  Element arena
    ---------------------------------------------------------------------------

    Element_Slots    : constant Positive := Element_Granules;
    Element_Capacity : constant Positive := Element_Slots * Granule;

    subtype Element_Slot     is Natural range 0 .. Element_Slots;
    subtype Element_Position is Positive range 1 .. Element_Capacity;

    type Element_Block is record
        Slot  : Element_Slot := 0;
        Class : Size_Class   := 0;
    end record
        with Dynamic_Predicate =>
            Element_Block.Slot = 0
            or else Class_Granules (Element_Block.Class) <= Element_Slots - Element_Block.Slot + 1;

    No_Element_Block : constant Element_Block := (others => <>);

    function First_Element (Item : Element_Block) return Element_Position is
        ((Item.Slot - 1) * Granule + 1)
        with Pre => Item.Slot /= 0;

    type Value_Array   is array (Element_Position range <>) of Value;
    subtype Value_Arena is Value_Array (Element_Position);
    type Element_Links is array (Positive range <>) of Element_Slot;

    type Element_Store is record
        Data    : Value_Arena := [others => Uninitialized_Value];
        Top     : Element_Slot := 0;
        Classes : Slot_Classes (1 .. Element_Slots) := [others => 0];
        Links   : Element_Links (1 .. Element_Slots) := [others => 0];
        Free    : Class_Heads := [others => 0];
    end record;

    function Valid (Store : Element_Store) return Boolean is
        ((for all K in 1 .. Store.Top => Class_Granules (Store.Classes (K)) <= Store.Top - K + 1)
         and then (for all K in Store.Top + 1 .. Element_Slots => Store.Classes (K) = 0)
         and then (for all C in Size_Class =>
                       Store.Free (C) = 0
                       or else (Store.Free (C) <= Store.Top and then Store.Classes (Store.Free (C)) = C))
         and then (for all K in 1 .. Element_Slots =>
                       Store.Links (K) = 0
                       or else (Store.Links (K) <= Store.Top
                                and then Store.Classes (Store.Links (K)) = Store.Classes (K))));

    --  The first Length elements of the new block are Uninitialized.
    procedure Allocate (Store : in out Element_Store; Length : Natural; Item : out Element_Block; Done : out Boolean)
        with Pre  => Valid (Store),
             Post => Valid (Store)
                     and then Store.Top >= Store.Top'Old
                     and then (if Done and then Length > 0
                               then Item.Slot in 1 .. Store.Top and then Class_Size (Item.Class) >= Length
                               else Item = No_Element_Block);

    procedure Release (Store : in out Element_Store; Slot : Element_Slot)
        with Pre  => Valid (Store) and then Slot in 1 .. Store.Top,
             Post => Valid (Store) and then Store.Top = Store.Top'Old;

end AML.Core.Heap;
