-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Reference-counted object pool.
-------------------------------------------------------------------------------
pragma Ada_2022;

package body AML.Objects with SPARK_Mode is

    use type AML.Heap.Block;

    ---------------------------------------------------------------------------
    --  Records
    ---------------------------------------------------------------------------

    procedure Take_Record (P : in out Pool; Kind : Value_Kind; Object : out Object_Index; Done : out Boolean)
        with Pre  => Valid (P),
             Post => Valid (P) and then (if Done then Is_Live (P, Object) else Object = No_Object)
    is
        Next : Object_Index;
    begin
        Object := No_Object;
        Done := False;

        if P.Free_Head /= No_Object and then P.Objects (P.Free_Head).Refs = 0 then
            Object := P.Free_Head;
            Next := P.Objects (Object).Next_Free;
            P.Free_Head := (if Next <= P.Top then Next else No_Object);
        elsif P.Top < P.Object_Capacity then
            P.Top := P.Top + 1;
            Object := P.Top;
        else
            --  A corrupted head is abandoned rather than followed.
            P.Free_Head := No_Object;
            return;
        end if;

        P.Objects (Object) := (Kind => Kind, Refs => 1, others => <>);
        P.Live := Object_Count'Min (P.Object_Capacity, P.Live + 1);
        Done := True;
    end Take_Record;

    --  Returns a dead record to the free list.
    procedure Return_Record (P : in out Pool; Object : Object_Index)
        with Pre  => Valid (P) and then Object in 1 .. P.Top,
             Post => Valid (P) and then P.Top = P.Top'Old
    is
    begin
        P.Objects (Object) := (Next_Free => P.Free_Head, others => <>);
        P.Free_Head := Object;
        P.Live := (if P.Live > 0 then P.Live - 1 else 0);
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
             Post => Valid (P) and then (if Done then Is_Live (P, Object) else Object = No_Object)
    is
        Item : AML.Heap.Block;
    begin
        Take_Record (P, Kind, Object, Done);

        if not Done then
            return;
        end if;

        AML.Heap.Allocate (P.Bytes, Length, Item, Done);

        if not Done then
            Return_Record (P, Object);
            Object := No_Object;
            return;
        end if;

        P.Objects (Object).Payload := Item;
        P.Objects (Object).Length := Length;

        if Zero and then Length > 0 then
            for I in Item.Start .. Item.Start + (Length - 1) loop
                pragma Loop_Invariant (Valid (P) and then Is_Live (P, Object));
                pragma Loop_Invariant (AML.Heap.Holds (P.Bytes, Item));
                P.Bytes.Data (I) := 0;
            end loop;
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
        Item : AML.Heap.Block;
    begin
        Take_Record (P, Package_Kind, Object, Done);

        if not Done then
            return;
        end if;

        AML.Heap.Allocate (P.Elements, Count, Item, Done);

        if not Done then
            Return_Record (P, Object);
            Object := No_Object;
            return;
        end if;

        P.Objects (Object).Payload := Item;
        P.Objects (Object).Length := Count;
    end Create_Package;

    ---------------------------------------------------------------------------
    --  Payload bounds
    ---------------------------------------------------------------------------

    --  True if Offset addresses a byte of a live String or Buffer.
    function Byte_In_Range (P : Pool; Object : Object_Index; Offset : Natural) return Boolean is
        (Is_Live (P, Object)
         and then P.Objects (Object).Kind in String_Kind | Buffer_Kind
         and then Offset < P.Objects (Object).Length
         and then Offset < AML.Heap.Class_Size (P.Objects (Object).Payload.Class)
         and then AML.Heap.Holds (P.Bytes, P.Objects (Object).Payload))
        with Pre => Valid (P);

    --  True if Count bytes from Offset lie within a live String or Buffer.
    function Bytes_In_Range (P : Pool; Object : Object_Index; Offset, Count : Natural) return Boolean is
        (Is_Live (P, Object)
         and then P.Objects (Object).Kind in String_Kind | Buffer_Kind
         and then Offset <= P.Objects (Object).Length
         and then Count <= P.Objects (Object).Length - Offset
         and then P.Objects (Object).Length <= AML.Heap.Class_Size (P.Objects (Object).Payload.Class)
         and then (P.Objects (Object).Length = 0 or else AML.Heap.Holds (P.Bytes, P.Objects (Object).Payload)))
        with Pre => Valid (P);

    function Element_In_Range (P : Pool; Object : Object_Index; Index : Natural) return Boolean is
        (Is_Live (P, Object)
         and then P.Objects (Object).Kind = Package_Kind
         and then Index < P.Objects (Object).Length
         and then Index < AML.Heap.Class_Size (P.Objects (Object).Payload.Class)
         and then AML.Heap.Holds (P.Elements, P.Objects (Object).Payload))
        with Pre => Valid (P);

    ---------------------------------------------------------------------------
    --  Ownership
    ---------------------------------------------------------------------------

    procedure Retain (P : in out Pool; Item : Value) is
    begin
        if Is_Pooled (Item) and then Is_Live (P, Item.Object) and then P.Objects (Item.Object).Refs < Ref_Count'Last
        then
            P.Objects (Item.Object).Refs := P.Objects (Item.Object).Refs + 1;
        end if;
    end Retain;

    --  Drops one reference; a record whose count reaches zero joins Dying.
    procedure Decrement (P : in out Pool; Object : Object_Index; Dying : in out Object_Index)
        with Pre  => Valid (P) and then Dying <= P.Top,
             Post => Valid (P) and then Dying <= P.Top and then P.Top = P.Top'Old and then P.Bytes.Top = P.Bytes.Top'Old and then P.Elements.Top = P.Elements.Top'Old
    is
    begin
        if not Is_Live (P, Object) or else P.Objects (Object).Refs = Ref_Count'Last then
            return;
        end if;

        P.Objects (Object).Refs := P.Objects (Object).Refs - 1;

        if P.Objects (Object).Refs = 0 then
            P.Objects (Object).Next_Free := Dying;
            Dying := Object;
        end if;
    end Decrement;

    procedure Decrement_Value (P : in out Pool; Item : Value; Dying : in out Object_Index)
        with Pre  => Valid (P) and then Dying <= P.Top,
             Post => Valid (P) and then Dying <= P.Top and then P.Top = P.Top'Old and then P.Bytes.Top = P.Bytes.Top'Old and then P.Elements.Top = P.Elements.Top'Old
    is
    begin
        if Is_Pooled (Item) then
            Decrement (P, Item.Object, Dying);
        end if;
    end Decrement_Value;

    --  Frees every record on the Dying chain, dropping what each one held.
    procedure Reclaim (P : in out Pool; First : Object_Index)
        with Pre  => Valid (P) and then First <= P.Top,
             Post => Valid (P)
    is
        Dying  : Object_Index := First;
        Object : Object_Index;
        Dead   : Object_Record;
        Item   : Value;
    begin
        while Dying /= No_Object loop
            pragma Loop_Invariant (Valid (P) and then Dying <= P.Top);

            Object := Dying;
            Dead := P.Objects (Object);
            Dying := (if Dead.Next_Free <= P.Top then Dead.Next_Free else No_Object);

            pragma Assert (Object in 1 .. P.Top);

            case Dead.Kind is
                when Package_Kind =>
                    if Dead.Length > 0
                      and then Dead.Length <= AML.Heap.Class_Size (Dead.Payload.Class)
                      and then AML.Heap.Holds (P.Elements, Dead.Payload)
                    then
                        for I in Dead.Payload.Start .. Dead.Payload.Start + (Dead.Length - 1) loop
                            pragma Loop_Invariant (Valid (P) and then Dying <= P.Top and then Object in 1 .. P.Top);
                            pragma Loop_Invariant (AML.Heap.Holds (P.Elements, Dead.Payload));
                            Item := P.Elements.Data (I);
                            Decrement_Value (P, Item, Dying);
                        end loop;
                    end if;

                    AML.Heap.Release (P.Elements, Dead.Payload);

                when String_Kind | Buffer_Kind =>
                    AML.Heap.Release (P.Bytes, Dead.Payload);

                when others =>
                    null;
            end case;

            --  Whatever kind-specific holds the record had.
            Decrement (P, Dead.Target, Dying);
            Decrement_Value (P, Dead.Held, Dying);

            Return_Record (P, Object);
        end loop;
    end Reclaim;

    procedure Drop (P : in out Pool; Item : Value)
        with Pre => Valid (P), Post => Valid (P)
    is
        Dying : Object_Index := No_Object;
    begin
        if Is_Pooled (Item) then
            Decrement (P, Item.Object, Dying);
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

    function Byte_At (P : Pool; Object : Object_Index; Offset : Natural) return Byte is
    begin
        if not Byte_In_Range (P, Object, Offset) then
            return 0;
        end if;

        return P.Bytes.Data (P.Objects (Object).Payload.Start + Offset);
    end Byte_At;

    procedure Set_Byte (P : in out Pool; Object : Object_Index; Offset : Natural; Item : Byte) is
    begin
        if Byte_In_Range (P, Object, Offset) then
            P.Bytes.Data (P.Objects (Object).Payload.Start + Offset) := Item;
        end if;
    end Set_Byte;

    procedure Copy_Bytes
        (P           : in out Pool;
         Source      : Object_Index;
         From        : Natural;
         Destination : Object_Index;
         To          : Natural;
         Count       : Natural;
         Done        : out Boolean)
    is
        Source_Start      : Positive;
        Destination_Start : Positive;
    begin
        Done := False;

        if not Bytes_In_Range (P, Source, From, Count) or else not Bytes_In_Range (P, Destination, To, Count) then
            return;
        end if;

        Done := True;

        if Count = 0 then
            return;
        end if;

        Source_Start := P.Objects (Source).Payload.Start + From;
        Destination_Start := P.Objects (Destination).Payload.Start + To;

        --  Slice assignment has memmove semantics, so overlap is safe.
        P.Bytes.Data (Destination_Start .. Destination_Start + (Count - 1)) :=
            P.Bytes.Data (Source_Start .. Source_Start + (Count - 1));
    end Copy_Bytes;

    procedure Truncate (P : in out Pool; Object : Object_Index; Length : Natural) is
    begin
        if Is_Live (P, Object)
          and then P.Objects (Object).Kind in String_Kind | Buffer_Kind
          and then Length < P.Objects (Object).Length
        then
            P.Objects (Object).Length := Length;
        end if;
    end Truncate;

    ---------------------------------------------------------------------------
    --  Elements
    ---------------------------------------------------------------------------

    function Element_At (P : Pool; Package_Object : Object_Index; Index : Natural) return Value is
    begin
        if not Element_In_Range (P, Package_Object, Index) then
            return Uninitialized_Value;
        end if;

        return P.Elements.Data (P.Objects (Package_Object).Payload.Start + Index);
    end Element_At;

    procedure Put_Element
        (P              : in out Pool;
         Package_Object : Object_Index;
         Index          : Natural;
         Item           : in out Value;
         Done           : out Boolean)
    is
        Slot : Positive;
        Old  : Value;
    begin
        if not Element_In_Range (P, Package_Object, Index) then
            Release (P, Item);
            Done := False;
            return;
        end if;

        Slot := P.Objects (Package_Object).Payload.Start + Index;
        Old := P.Elements.Data (Slot);
        P.Elements.Data (Slot) := Item;
        Item := Uninitialized_Value;
        Drop (P, Old);
        Done := True;
    end Put_Element;

end AML.Objects;
