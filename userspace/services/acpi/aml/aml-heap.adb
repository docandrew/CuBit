-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Size-class arenas for pool object payloads.
-------------------------------------------------------------------------------
pragma Ada_2022;

with Interfaces;

package body AML.Heap with SPARK_Mode is

    use type Interfaces.Unsigned_64;

    Link_Bytes : constant := 4;

    function Class_For (Length : Positive) return Size_Class is
    begin
        for C in Size_Class range 0 .. Size_Class'Last - 1 loop
            pragma Loop_Invariant (C = 0 or else Class_Size (C - 1) < Length);

            if Class_Size (C) >= Length then
                return C;
            end if;
        end loop;

        --  Every smaller class is too small; the largest holds any Length.
        return Size_Class'Last;
    end Class_For;

    --  A free-list link is acceptable if it names no block, or a block of
    --  this class that lies within the handed-out region.
    function Acceptable_Link (Link : Natural; Class : Size_Class; Top : Natural) return Boolean is
        (Link = 0 or else (Link >= 1 and then Link <= Top and then Class_Size (Class) <= Top - Link + 1));

    ---------------------------------------------------------------------------
    --  Byte arena
    ---------------------------------------------------------------------------

    function Read_Link (Store : Byte_Store; Start : Positive) return Natural
        with Pre => Start <= Store.Capacity and then Link_Bytes <= Store.Capacity - Start + 1
    is
        Raw : Interfaces.Unsigned_64 := 0;
    begin
        for I in reverse 0 .. Link_Bytes - 1 loop
            pragma Loop_Invariant (Raw < 2 ** (8 * (Link_Bytes - 1 - I)));
            Raw := Raw * 256 + Interfaces.Unsigned_64 (Store.Data (Start + I));
        end loop;

        if Raw > Interfaces.Unsigned_64 (Store.Top) then
            return 0;
        end if;

        return Natural (Raw);
    end Read_Link;

    procedure Write_Link (Store : in out Byte_Store; Start : Positive; Link : Natural)
        with Pre  => Start <= Store.Capacity
                     and then Link_Bytes <= Store.Capacity - Start + 1
                     and then Link <= Max_Heap_Bytes,
             Post => Store.Top = Store.Top'Old
                     and then Store.Free = Store.Free'Old
                     and then Store.Used = Store.Used'Old
    is
        Rest : Natural := Link;
    begin
        for I in 0 .. Link_Bytes - 1 loop
            Store.Data (Start + I) := Byte (Rest mod 256);
            Rest := Rest / 256;
        end loop;
    end Write_Link;

    procedure Allocate (Store : in out Byte_Store; Length : Natural; Item : out Block; Done : out Boolean) is
        Class : Size_Class;
        Size  : Positive;
        Head  : Natural;
        Next  : Natural;
    begin
        Item := No_Block;
        Done := False;

        if Length = 0 then
            Done := True;
            return;
        end if;

        if Length > Largest_Block then
            return;
        end if;

        Class := Class_For (Length);
        Size := Class_Size (Class);
        Head := Store.Free (Class);

        if Head /= 0 then
            Next := Read_Link (Store, Head);

            if not Acceptable_Link (Next, Class, Store.Top) then
                Next := 0;
            end if;

            Store.Free (Class) := Next;
            Item := (Start => Head, Class => Class);
        elsif Size <= Store.Capacity - Store.Top then
            Item := (Start => Store.Top + 1, Class => Class);
            Store.Top := Store.Top + Size;
        else
            return;
        end if;

        Store.Used := Natural'Min (Store.Top, Store.Used + Natural'Min (Size, Store.Top));
        Done := True;
    end Allocate;

    procedure Release (Store : in out Byte_Store; Item : Block) is
        Size : Positive;
    begin
        if not Holds (Store, Item) then
            return;
        end if;

        Size := Class_Size (Item.Class);
        Write_Link (Store, Item.Start, Store.Free (Item.Class));
        Store.Free (Item.Class) := Item.Start;
        Store.Used := (if Store.Used >= Size then Store.Used - Size else 0);
    end Release;

    ---------------------------------------------------------------------------
    --  Element arena
    ---------------------------------------------------------------------------

    procedure Allocate (Store : in out Element_Store; Length : Natural; Item : out Block; Done : out Boolean) is
        Class : Size_Class;
        Size  : Positive;
        Head  : Natural;
        Next  : Natural;
        Link  : Interfaces.Unsigned_64;
    begin
        Item := No_Block;
        Done := False;

        if Length = 0 then
            Done := True;
            return;
        end if;

        if Length > Largest_Block then
            return;
        end if;

        Class := Class_For (Length);
        Size := Class_Size (Class);
        Head := Store.Free (Class);

        if Head /= 0 then
            Link := Store.Data (Head).Number;
            Next := (if Link <= Interfaces.Unsigned_64 (Store.Top) then Natural (Link) else 0);

            if not Acceptable_Link (Next, Class, Store.Top) then
                Next := 0;
            end if;

            Store.Free (Class) := Next;
            Item := (Start => Head, Class => Class);
        elsif Size <= Store.Capacity - Store.Top then
            Item := (Start => Store.Top + 1, Class => Class);
            Store.Top := Store.Top + Size;
        else
            return;
        end if;

        for I in Item.Start .. Item.Start + (Length - 1) loop
            pragma Loop_Invariant (Valid (Store) and then Holds (Store, Item));
            Store.Data (I) := AML.Values.Uninitialized_Value;
        end loop;

        Store.Used := Natural'Min (Store.Top, Store.Used + Natural'Min (Size, Store.Top));
        Done := True;
    end Allocate;

    procedure Release (Store : in out Element_Store; Item : Block) is
        Size : Positive;
    begin
        if not Holds (Store, Item) then
            return;
        end if;

        Size := Class_Size (Item.Class);
        Store.Data (Item.Start) :=
            (Kind => AML.Values.Uninitialized, Number => Interfaces.Unsigned_64 (Store.Free (Item.Class)), others => <>);
        Store.Free (Item.Class) := Item.Start;
        Store.Used := (if Store.Used >= Size then Store.Used - Size else 0);
    end Release;

end AML.Heap;
