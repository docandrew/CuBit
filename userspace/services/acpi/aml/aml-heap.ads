-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Payload storage for pool objects: a byte arena for String and Buffer
-- contents and a Value arena for Package elements. Each arena hands out
-- power-of-two blocks from a bump pointer and recycles released blocks
-- through one free list per size class, so allocation and release cost a
-- few word operations regardless of how much is live.
--
-- A released block's free-list link is kept in the block itself. Links are
-- validated when they are followed, so a corrupted link can only shorten a
-- free list, never produce an out-of-range block.
-------------------------------------------------------------------------------
pragma Ada_2022;

with AML.Values;

package AML.Heap with SPARK_Mode is

    Minimum_Block : constant := 16;
    Class_Count   : constant := 23;   --  16 B .. 64 MiB

    subtype Size_Class is Natural range 0 .. Class_Count - 1;

    --  Minimum_Block * 2 ** Class, written out so every size is a known
    --  constant to the prover.
    Class_Sizes : constant array (Size_Class) of Positive :=
        [16, 32, 64, 128, 256, 512, 1_024, 2_048, 4_096, 8_192, 16_384, 32_768, 65_536, 131_072, 262_144,
         524_288, 1_048_576, 2_097_152, 4_194_304, 8_388_608, 16_777_216, 33_554_432, 67_108_864];

    function Class_Size (Class : Size_Class) return Positive is
        (Class_Sizes (Class));

    Largest_Block : constant := 67_108_864;

    --  The smallest class whose blocks hold Length items.
    function Class_For (Length : Positive) return Size_Class
        with Pre  => Length <= Largest_Block,
             Post => Class_Size (Class_For'Result) >= Length
                     and then (Class_For'Result = 0 or else Class_Size (Class_For'Result - 1) < Length);

    --  A block: Start = 0 means no storage (zero-length payloads).
    type Block is record
        Start : Natural    := 0;
        Class : Size_Class := 0;
    end record;

    No_Block : constant Block := (others => <>);

    type Class_Heads is array (Size_Class) of Natural;

    ---------------------------------------------------------------------------
    --  Byte arena
    ---------------------------------------------------------------------------

    type Byte_Array is array (Positive range <>) of Byte;

    type Byte_Store (Capacity : Byte_Count) is record
        Data : Byte_Array (1 .. Capacity) := [others => 0];
        Top  : Byte_Count  := 0;
        Free : Class_Heads := [others => 0];
        Used : Byte_Count  := 0;
    end record;

    function Valid (Store : Byte_Store) return Boolean is
        (Store.Top <= Store.Capacity
         and then Store.Used <= Store.Top
         and then (for all C in Size_Class =>
                       Store.Free (C) = 0
                       or else (Store.Free (C) >= 1
                                and then Store.Free (C) <= Store.Top
                                and then Class_Size (C) <= Store.Top - Store.Free (C) + 1)));

    --  True if Item is a block of this store: in range, aligned to its class.
    function Holds (Store : Byte_Store; Item : Block) return Boolean is
        (Item.Start >= 1
         and then Item.Start <= Store.Top
         and then Class_Size (Item.Class) <= Store.Top - Item.Start + 1)
        with Pre => Valid (Store);

    procedure Allocate (Store : in out Byte_Store; Length : Natural; Item : out Block; Done : out Boolean)
        with Pre  => Valid (Store),
             Post => Valid (Store)
                     and then (if Done and then Length > 0 then Holds (Store, Item)
                                 and then Class_Size (Item.Class) >= Length)
                     and then (if Done and then Length = 0 then Item = No_Block)
                     and then (if not Done then Item = No_Block);

    --  Returns a block to its class's free list. Blocks the store does not
    --  hold (including No_Block) are ignored.
    procedure Release (Store : in out Byte_Store; Item : Block)
        with Pre  => Valid (Store),
             Post => Valid (Store);

    ---------------------------------------------------------------------------
    --  Element arena
    ---------------------------------------------------------------------------

    type Value_Array is array (Positive range <>) of AML.Values.Value;

    type Element_Store (Capacity : Element_Count) is record
        Data : Value_Array (1 .. Capacity) := [others => AML.Values.Uninitialized_Value];
        Top  : Element_Count := 0;
        Free : Class_Heads   := [others => 0];
        Used : Element_Count := 0;
    end record;

    function Valid (Store : Element_Store) return Boolean is
        (Store.Top <= Store.Capacity
         and then Store.Used <= Store.Top
         and then (for all C in Size_Class =>
                       Store.Free (C) = 0
                       or else (Store.Free (C) >= 1
                                and then Store.Free (C) <= Store.Top
                                and then Class_Size (C) <= Store.Top - Store.Free (C) + 1)));

    function Holds (Store : Element_Store; Item : Block) return Boolean is
        (Item.Start >= 1
         and then Item.Start <= Store.Top
         and then Class_Size (Item.Class) <= Store.Top - Item.Start + 1)
        with Pre => Valid (Store);

    --  New elements are Uninitialized.
    procedure Allocate (Store : in out Element_Store; Length : Natural; Item : out Block; Done : out Boolean)
        with Pre  => Valid (Store),
             Post => Valid (Store)
                     and then (if Done and then Length > 0 then Holds (Store, Item)
                                 and then Class_Size (Item.Class) >= Length)
                     and then (if Done and then Length = 0 then Item = No_Block)
                     and then (if not Done then Item = No_Block);

    procedure Release (Store : in out Element_Store; Item : Block)
        with Pre  => Valid (Store),
             Post => Valid (Store);

end AML.Heap;
