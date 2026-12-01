-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Reference-counted object pool.
-------------------------------------------------------------------------------
pragma Ada_2022;

package body AML.Core.Objects with SPARK_Mode is

    ---------------------------------------------------------------------------
    --  Records
    ---------------------------------------------------------------------------

    --  A fresh record of Kind with one reference, from the free list or
    --  from Top.
    procedure Take_Record (P : in out Pool; Kind : Value_Kind; Object : out Object_Index; Done : out Boolean)
        with Pre  => Valid (P),
             Post => Valid (P)
                     and then P.Bytes.Top = P.Bytes.Top'Old
                     and then P.Elements.Top = P.Elements.Top'Old
                     and then (if Done then Object /= No_Object
                                   and then P.Records (Object).Bytes.Length = 0
                                   and then P.Records (Object).Elements.Length = 0
                               else Object = No_Object)
    is
    begin
        Object := No_Object;
        Done := False;

        if P.Free_Head /= No_Object then
            Object := P.Free_Head;
            P.Free_Head := P.Links (Object);
        elsif P.Top < Object_Index'Last then
            P.Top := P.Top + 1;
            Object := P.Top;
        else
            return;
        end if;

        P.Records (Object) := (Kind => Kind, others => <>);
        P.Refs (Object) := 1;
        P.Links (Object) := No_Object;
        Done := True;
    end Take_Record;

    --  Clears a record and puts it on the free list.
    procedure Return_Record (P : in out Pool; Object : Object_Id)
        with Pre  => Valid (P),
             Post => Valid (P)
                     and then P.Bytes.Top = P.Bytes.Top'Old
                     and then P.Elements.Top = P.Elements.Top'Old
    is
    begin
        P.Records (Object) := (others => <>);
        P.Refs (Object) := 0;
        P.Links (Object) := P.Free_Head;
        P.Free_Head := Object;
    end Return_Record;

    procedure Create (P : in out Pool; Kind : Value_Kind; Object : out Object_Index; Done : out Boolean) is
    begin
        Take_Record (P, Kind, Object, Done);
    end Create;

    procedure Create_Bytes
        (P      : in out Pool;
         Kind   : Value_Kind;
         Length : Natural;
         Zero   : Boolean;
         Object : out Object_Index;
         Done   : out Boolean)
        with Pre  => Valid (P),
             Post => Valid (P)
                     and then (if Done then Object /= No_Object and then Byte_Length (P, Object) = Length
                               else Object = No_Object)
    is
        Block : Heap.Byte_Block;
        First : Heap.Byte_Position;
    begin
        Take_Record (P, Kind, Object, Done);

        if not Done then
            return;
        end if;

        Heap.Allocate (P.Bytes, Length, Block, Done);

        if not Done then
            Return_Record (P, Object);
            Object := No_Object;
            return;
        end if;

        if Length = 0 then
            return;
        end if;

        P.Records (Object).Bytes := (Block => Block, Length => Length);

        if Zero then
            First := Heap.First_Byte (Block);
            P.Bytes.Data (First .. First + (Length - 1)) := [others => 0];
        end if;
    end Create_Bytes;

    procedure Create_String (P : in out Pool; Length : Natural; Object : out Object_Index; Done : out Boolean) is
    begin
        Create_Bytes (P, String_Kind, Length, False, Object, Done);
    end Create_String;

    procedure Create_Buffer (P : in out Pool; Length : Natural; Object : out Object_Index; Done : out Boolean) is
    begin
        Create_Bytes (P, Buffer_Kind, Length, True, Object, Done);
    end Create_Buffer;

    procedure Create_Package (P : in out Pool; Count : Natural; Object : out Object_Index; Done : out Boolean) is
        Block : Heap.Element_Block;
    begin
        Take_Record (P, Package_Kind, Object, Done);

        if not Done then
            return;
        end if;

        Heap.Allocate (P.Elements, Count, Block, Done);

        if not Done then
            Return_Record (P, Object);
            Object := No_Object;
            return;
        end if;

        if Count > 0 then
            P.Records (Object).Elements := (Block => Block, Length => Count);
        end if;
    end Create_Package;

    ---------------------------------------------------------------------------
    --  Ownership
    ---------------------------------------------------------------------------

    procedure Describe (P : in out Pool; Object : Object_Id; Facts : Description) is
    begin
        P.Records (Object) :=
            (P.Records (Object) with delta
                A      => Facts.A,
                B      => Facts.B,
                C      => Facts.C,
                N1     => Facts.N1,
                N2     => Facts.N2,
                G1     => Facts.G1,
                G2     => Facts.G2,
                Target => Facts.Target,
                Class  => Facts.Class,
                Held   => Facts.Held,
                Code   => Facts.Code);
    end Describe;

    procedure Set_Signals (P : in out Pool; Object : Object_Id; Count : Word) is
    begin
        P.Records (Object).B := Count;
    end Set_Signals;

    procedure Set_Lock (P : in out Pool; Object : Object_Id; Depth, Origin : Word; Next : Object_Index) is
    begin
        P.Records (Object).B := Depth;
        P.Records (Object).C := Origin;
        P.Records (Object).Target := Next;

        if Depth = 0 then
            P.Records (Object).Owner := No_Execution;
        end if;
    end Set_Lock;

    procedure Set_Owner (P : in out Pool; Object : Object_Id; Owner : Execution_Index) is
    begin
        P.Records (Object).Owner := Owner;
    end Set_Owner;

    procedure Set_Loaded (P : in out Pool; Object : Object_Id; Under, Owned : Node_Index) is
    begin
        P.Records (Object).N1 := Under;
        P.Records (Object).N2 := Owned;
    end Set_Loaded;

    procedure Retain (Refs : in out Count_Array; Item : Value) is
    begin
        if Is_Pooled (Item) and then Refs (Item.Object) < Ref_Count'Last then
            Refs (Item.Object) := Refs (Item.Object) + 1;
        end if;
    end Retain;

    --  Drops one reference; a record whose count reaches zero joins Dying.
    --  Touches only the counts and chain links.
    procedure Decrement
        (Refs   : in out Count_Array;
         Links  : in out Link_Array;
         Object : Object_Index;
         Dying  : in out Object_Index)
    is
    begin
        --  Refs = 0 here would mean a count that undercounts its holders;
        --  that is the one property this unit does not prove (see spec).
        if Object = No_Object or else Refs (Object) = 0 or else Refs (Object) = Ref_Count'Last then
            return;
        end if;

        Refs (Object) := Refs (Object) - 1;

        if Refs (Object) = 0 then
            Links (Object) := Dying;
            Dying := Object;
        end if;
    end Decrement;

    --  Frees every record on the Dying chain, dropping what each one held.
    procedure Reclaim (P : in out Pool; First : Object_Index)
        with Pre  => Valid (P),
             Post => Valid (P)
    is
        Dying  : Object_Index := First;
        Object : Object_Id;
        Dead   : Object_Record;
        Start  : Heap.Element_Position;
    begin
        while Dying /= No_Object loop
            pragma Loop_Invariant (Valid (P));

            Object := Dying;
            Dead := P.Records (Object);
            Dying := P.Links (Object);

            if Dead.Elements.Length > 0 then
                Start := Heap.First_Element (Dead.Elements.Block);

                for I in Start .. Start + (Dead.Elements.Length - 1) loop
                    Decrement (P.Refs, P.Links, P.Elements.Data (I).Object, Dying);
                end loop;

                Heap.Release (P.Elements, Dead.Elements.Block.Slot);
            end if;

            if Dead.Bytes.Length > 0 then
                Heap.Release (P.Bytes, Dead.Bytes.Block.Slot);
            end if;

            --  Whatever kind-specific holds the record had.
            Decrement (P.Refs, P.Links, Dead.Target, Dying);
            Decrement (P.Refs, P.Links, Dead.Held.Object, Dying);

            Return_Record (P, Object);
        end loop;
    end Reclaim;

    procedure Drop (P : in out Pool; Item : Value)
        with Pre  => Valid (P),
             Post => Valid (P)
    is
        Dying : Object_Index := No_Object;
    begin
        if Is_Pooled (Item) then
            Decrement (P.Refs, P.Links, Item.Object, Dying);
            Reclaim (P, Dying);
        end if;
    end Drop;

    procedure Release (P : in out Pool; Item : in out Value) is
    begin
        Drop (P, Item);
        Item := Uninitialized_Value;
    end Release;

    ---------------------------------------------------------------------------
    --  Bytes
    ---------------------------------------------------------------------------

    function Byte_At (Data : Heap.Byte_Arena; Payload : Byte_Payload; Offset : Natural) return Byte is
        (Data (Heap.First_Byte (Payload.Block) + Offset));

    procedure Set_Byte (Data : in out Heap.Byte_Arena; Payload : Byte_Payload; Offset : Natural; Item : Byte) is
    begin
        Data (Heap.First_Byte (Payload.Block) + Offset) := Item;
    end Set_Byte;

    procedure Copy_Bytes
        (Data        : in out Heap.Byte_Arena;
         Source      : Byte_Payload;
         From        : Natural;
         Destination : Byte_Payload;
         To          : Natural;
         Count       : Natural)
    is
        Source_Start      : Heap.Byte_Position;
        Destination_Start : Heap.Byte_Position;
    begin
        if Count = 0 then
            return;
        end if;

        Source_Start := Heap.First_Byte (Source.Block) + From;
        Destination_Start := Heap.First_Byte (Destination.Block) + To;

        --  Slice assignment has memmove semantics, so overlap is safe.
        Data (Destination_Start .. Destination_Start + (Count - 1)) :=
            Data (Source_Start .. Source_Start + (Count - 1));
    end Copy_Bytes;

    ---------------------------------------------------------------------------
    --  Elements
    ---------------------------------------------------------------------------

    function Element_At (P : Pool; Package_Object : Object_Id; Index : Natural) return Value is
        (P.Elements.Data (Heap.First_Element (P.Records (Package_Object).Elements.Block) + Index));

    procedure Put_Element (P : in out Pool; Package_Object : Object_Id; Index : Natural; Item : in out Value) is
        Slot : constant Heap.Element_Position :=
            Heap.First_Element (P.Records (Package_Object).Elements.Block) + Index;
        Old  : constant Value := P.Elements.Data (Slot);
    begin
        P.Elements.Data (Slot) := Item;
        Item := Uninitialized_Value;
        Drop (P, Old);
    end Put_Element;

end AML.Core.Objects;
