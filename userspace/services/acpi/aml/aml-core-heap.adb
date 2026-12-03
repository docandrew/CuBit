-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Size-class arenas for pool object payloads.
-------------------------------------------------------------------------------
pragma Ada_2022;

package body AML.Core.Heap with SPARK_Mode is

    function Class_For (Length : Positive) return Size_Class is
    begin
        for C in Size_Class loop
            if Class_Size (C) >= Length then
                return C;
            end if;
        end loop;

        --  Length <= Largest_Block, the size of the last class.
        return Size_Class'Last;
    end Class_For;

    ---------------------------------------------------------------------------
    --  Byte arena
    ---------------------------------------------------------------------------

    procedure Allocate (Store : in out Byte_Store; Length : Natural; Item : out Byte_Block; Done : out Boolean) is
        Class : Size_Class;
        Head  : Byte_Slot;
        Slot  : Byte_Slot;
    begin
        Item := No_Byte_Block;
        Done := False;

        if Length = 0 then
            Done := True;
            return;
        end if;

        if Length > Largest_Block then
            return;
        end if;

        Class := Class_For (Length);
        Head := Store.Free (Class);

        if Head /= 0 then
            Store.Free (Class) := Store.Links (Head);
            Item := (Slot => Head, Class => Class);
            Done := True;
        elsif Class_Granules (Class) <= Byte_Slots - Store.Top then
            --  Carve at Top. Granules past Top have class 0 and no link, so
            --  giving this one its class disturbs no list.
            Slot := Store.Top + 1;
            Store.Classes (Slot) := Class;
            Store.Links (Slot) := 0;
            Store.Top := Store.Top + Class_Granules (Class);
            Item := (Slot => Slot, Class => Class);
            Done := True;
        end if;
    end Allocate;

    procedure Release (Store : in out Byte_Store; Slot : Byte_Slot) is
        Class : constant Size_Class := Store.Classes (Slot);
    begin
        Store.Links (Slot) := Store.Free (Class);
        Store.Free (Class) := Slot;
    end Release;

    ---------------------------------------------------------------------------
    --  Element arena
    ---------------------------------------------------------------------------

    procedure Allocate (Store : in out Element_Store; Length : Natural; Item : out Element_Block; Done : out Boolean)
    is
        Class : Size_Class;
        Head  : Element_Slot;
        Slot  : Element_Slot;
        First : Element_Position;
    begin
        Item := No_Element_Block;
        Done := False;

        if Length = 0 then
            Done := True;
            return;
        end if;

        if Length > Largest_Block then
            return;
        end if;

        Class := Class_For (Length);
        Head := Store.Free (Class);

        if Head /= 0 then
            Store.Free (Class) := Store.Links (Head);
            Item := (Slot => Head, Class => Class);
        elsif Class_Granules (Class) <= Element_Slots - Store.Top then
            Slot := Store.Top + 1;
            Store.Classes (Slot) := Class;
            Store.Links (Slot) := 0;
            Store.Top := Store.Top + Class_Granules (Class);
            Item := (Slot => Slot, Class => Class);
        else
            return;
        end if;

        First := First_Element (Item);
        Store.Data (First .. First + (Length - 1)) := [others => Uninitialized_Value];
        Done := True;
    end Allocate;

    procedure Release (Store : in out Element_Store; Slot : Element_Slot) is
        Class : constant Size_Class := Store.Classes (Slot);
    begin
        Store.Links (Slot) := Store.Free (Class);
        Store.Free (Class) := Slot;
    end Release;

end AML.Core.Heap;
