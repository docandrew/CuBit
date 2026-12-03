-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Reading a FieldList (ACPI 6.5, 20.2.5.2): the named fields of a Field,
-- IndexField or BankField, each declared as a field unit at the running
-- bit offset, with reserved gaps and access-type changes along the way.
-------------------------------------------------------------------------------
pragma Ada_2022;

separate (AML.Core.Machine)
procedure Declare_Field_List
    (D        : in out Data_State;
     Slots    : in out Frame_Slots;
     Ctx      : Context;
     Position : in out Code_Cursor;
     Fault    : in out Opcode;
     Form     : Field_Form;
     First    : Node_Index;
     Second   : Node_Index;
     Bank     : Word;
     Flags    : Word;
     Extent   : Code_Span;
     Result   : in out Status)
is
    Reserved_Field : constant Byte := 16#00#;
    Access_Field   : constant Byte := 16#01#;
    Connect_Field  : constant Byte := 16#02#;
    Extended_Field : constant Byte := 16#03#;

    Access_Type_Mask : constant Word := 16#0F#;

    --  The bit offset the next field starts at.
    Bit     : Word := 0;
    Current : Word := Flags;

    --  Reads a field length at Position and advances past it.
    procedure Read_Length (Bits : out Text.Field_Bits) is
        Next   : Text.Cursor;
        Status : Text.Read_Status;
    begin
        Text.Read_Field_Bits (D.Code.Data, Position, Ctx.Span, Bits, Next, Status);

        if Status /= Text.Read then
            Result := AML_Bad_Opcode;
            Bits := 0;
        else
            Position := Next;
        end if;
    end Read_Length;

    --  Declares one named field unit of Bits bits at Bit.
    procedure Declare_Unit (Path : Text.Name_Path; Bits : Text.Field_Bits)
        with Pre => Data_Valid (D), Post => Data_Valid (D)
    is
        Site : Declaration_Site;
        Object : Object_Index;
        Done   : Boolean;
        Item   : Value;
    begin
        Pool.Create (D.Objects, Field_Unit_Kind, Object, Done);

        if not Done then
            Result := No_Memory;
            return;
        end if;

        Pool.Describe
            (D.Objects, Object,
             (A    => Bit,
              B    => Word (Bits),
              C    => Packed_Flags (Current, Form),
              N1   => First,
              N2   => Second,
              G1   => (if First = No_Node then 0 else Names.Generation_Of (D.Space, First)),
              G2   => (if Second = No_Node then 0 else Names.Generation_Of (D.Space, Second)),
              Held => Integer_Value (Bank),
              others => <>));
        Item := (Kind => Field_Unit_Kind, Object => Object, others => <>);
        Locate (D, Ctx, Path, Site);
        pragma Warnings
            (GNATprove, Off, "* is set by * but not used after the call",
             Reason => "clear-on-give-up: a cleared reference cannot be released twice");
        Declare_At (D, Slots, Site, Item, Result);
        pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
    end Declare_Unit;

    --  An AccessField or ExtendedAccessField: the access type for the
    --  fields after it.
    --  Skips one byte the field list carries but this interpreter does not
    --  use.
    procedure Skip_Byte is
    begin
        if not Text.In_Span (Position, Ctx.Span) or else Position = Code_Cursor'Last then
            Result := AML_Bad_Opcode;
        else
            Position := Position + 1;
        end if;
    end Skip_Byte;

    --  The access type and access attribute of an AccessField, or the first
    --  two bytes of an ExtendedAccessField (whose access length follows).
    --  The attribute and length matter only to serial-bus fields
    --  (Connection), which are not supported.
    procedure Change_Access is
        Access_Type : Word;
    begin
        Read_Data (D.Code.Data, Ctx.Span, Position, 1, Access_Type, Result);
        Skip_Byte;

        Current := (Current and not Access_Type_Mask) or (Access_Type and Access_Type_Mask);
    end Change_Access;

    Lead : Byte;
    Path : Text.Name_Path;
    Bits : Text.Field_Bits := 0;
begin
    if Form /= Index_Field and then First = No_Node then
        Result := Not_Found;
        return;
    end if;

    for Step in 1 .. Code_Bytes loop
        pragma Loop_Invariant (Data_Valid (D));
        exit when Result /= Ok or else Position > Extent.Last or else not Text.In_Span (Position, Ctx.Span);

        Lead := D.Code.Data (Position);

        if Lead = Reserved_Field then
            Position := Position + 1;
            Read_Length (Bits);
            Bit := Bit + Word (Bits);
        elsif Lead = Access_Field then
            Position := Position + 1;
            Change_Access;
        elsif Lead = Extended_Field then
            Position := Position + 1;
            Change_Access;
            Skip_Byte;
        elsif Lead = Connect_Field then
            Result := Not_Implemented;
            Fault := Field_Op;
        else
            Read_Name (D.Code.Data, Ctx.Span, Position, Path, Result);

            if Result = Ok then
                Read_Length (Bits);
            end if;

            if Result = Ok then
                Declare_Unit (Path, Bits);
                Bit := Bit + Word (Bits);
            end if;
        end if;
    end loop;

    if Result = Ok then
        Position := Code_Cursor'Min (Code_Cursor'Last, Extent.Last + 1);
    end if;
end Declare_Field_List;
