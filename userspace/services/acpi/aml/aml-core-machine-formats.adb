-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- String formatting: ToHexString, ToDecimalString, ToString, Mid, and the
-- implicit Buffer-to-String conversion, byte for byte as ACPICA produces
-- them (exconvrt.c, AcpiExConvertToString).
-------------------------------------------------------------------------------
pragma Ada_2022;

separate (AML.Core.Machine)
package body Formats is
    --  A holder that gives a value up has its copy cleared (an in out
    --  parameter, Post Uninitialized) so it can never give the same
    --  reference up twice. The cleared copy often dies right there; that is
    --  the point, not an oversight, so only this flow message is silenced.
    pragma Warnings
        (GNATprove, Off, "* is set by * but not used after the call",
         Reason => "clear-on-give-up ownership: a cleared reference cannot be released twice");


    Hex_Prefix_Length : constant := 2;   --  "0x"
    Byte_Hex_Digits   : constant := 2;
    Hex_Byte_Width    : constant := Hex_Prefix_Length + Byte_Hex_Digits;
    Max_Decimal       : constant := 20;  --  digits in 2 ** 64 - 1
    Comma             : constant Byte := Character'Pos (',');

    function Hex_Digit_Of (Nibble : Word) return Byte is
        (if Nibble < 10 then Character'Pos ('0') + Byte (Nibble) else Character'Pos ('A') + Byte (Nibble - 10))
        with Pre => Nibble < 16;

    --  Number of hex digits Number needs, at least one.
    function Hex_Digits (Number : Word) return Positive is
        Count : Positive := 1;
        Rest  : Word := Interfaces.Shift_Right (Number, 4);
    begin
        for Step in 1 .. 15 loop
            exit when Rest = 0;
            Count := Count + 1;
            Rest := Interfaces.Shift_Right (Rest, 4);
        end loop;

        return Count;
    end Hex_Digits;

    --  Number of decimal digits Number needs, at least one.
    function Decimal_Digits (Number : Word) return Positive is
        Count : Positive := 1;
        Rest  : Word := Number / 10;
    begin
        for Step in 1 .. Max_Decimal - 1 loop
            exit when Rest = 0;
            Count := Count + 1;
            Rest := Rest / 10;
        end loop;

        return Count;
    end Decimal_Digits;

    --  Writes Number in decimal at Offset of Item, Count digits wide.
    procedure Put_Decimal (D : in out Data_State; Item : Value; Offset : Natural; Number : Word; Count : Positive)
        with Pre => Is_Bytes (Item) and then Count <= Max_Decimal
    is
        Rest : Word := Number;
    begin
        for I in reverse 0 .. Count - 1 loop
            exit when Offset > Natural'Last - I or else Offset + I >= Byte_Length (D, Item);
            Pool.Set_Byte
                (D.Objects.Bytes.Data, Payload (D, Item), Offset + I, Character'Pos ('0') + Byte (Rest mod 10));
            Rest := Rest / 10;
        end loop;
    end Put_Decimal;

    --  Writes "0xHH" for Datum at Offset of Item.
    procedure Put_Hex_Byte (D : in out Data_State; Item : Value; Offset : Natural; Datum : Byte)
        with Pre => Is_Bytes (Item)
    is
    begin
        if Offset > Natural'Last - Hex_Byte_Width or else Offset + Hex_Byte_Width > Byte_Length (D, Item) then
            return;
        end if;

        Pool.Set_Byte (D.Objects.Bytes.Data, Payload (D, Item), Offset, Character'Pos ('0'));
        Pool.Set_Byte (D.Objects.Bytes.Data, Payload (D, Item), Offset + 1, Character'Pos ('x'));
        Pool.Set_Byte (D.Objects.Bytes.Data, Payload (D, Item), Offset + 2, Hex_Digit_Of (Word (Datum / 16)));
        Pool.Set_Byte (D.Objects.Bytes.Data, Payload (D, Item), Offset + 3, Hex_Digit_Of (Word (Datum mod 16)));
    end Put_Hex_Byte;

    procedure Hex_Integer (D : in out Data_State; Number : Word; Item : out Value; Result : in out Status) is
        Count : constant Positive := Hex_Digits (Number);
    begin
        New_Bytes (D, String_Kind, Hex_Prefix_Length + Count, Item, Result);

        if Result /= Ok or else not Is_Bytes (Item) or else Byte_Length (D, Item) /= Hex_Prefix_Length + Count then
            return;
        end if;

        Pool.Set_Byte (D.Objects.Bytes.Data, Payload (D, Item), 0, Character'Pos ('0'));
        Pool.Set_Byte (D.Objects.Bytes.Data, Payload (D, Item), 1, Character'Pos ('x'));

        for I in 0 .. Count - 1 loop
            pragma Loop_Invariant (Data_Valid (D) and then Is_Bytes (Item)
                                   and then Byte_Length (D, Item) = Hex_Prefix_Length + Count);
            Pool.Set_Byte
                (D.Objects.Bytes.Data, Payload (D, Item), Hex_Prefix_Length + I,
                 Hex_Digit_Of (Interfaces.Shift_Right (Number, 4 * (Count - 1 - I)) and 16#F#));
        end loop;
    end Hex_Integer;

    procedure Decimal_Integer (D : in out Data_State; Number : Word; Item : out Value; Result : in out Status) is
        Count : constant Positive := Decimal_Digits (Number);
    begin
        New_Bytes (D, String_Kind, Count, Item, Result);

        if Result = Ok and then Is_Bytes (Item) then
            Put_Decimal (D, Item, 0, Number, Count);
        end if;
    end Decimal_Integer;

    procedure Hex_Buffer
        (D         : in out Data_State;
         Source    : Value;
         Separator : Byte;
         Item      : out Value;
         Result    : in out Status)
    is
        Count  : constant Natural := Byte_Length (D, Source);
        Stride : constant := Hex_Byte_Width + 1;
    begin
        Item := Uninitialized_Value;

        if Count > (Natural'Last - Stride) / Stride then
            Result := No_Memory;
            return;
        end if;

        --  Each byte is "0xHH" and a separator, but no separator after the
        --  last.
        New_Bytes (D, String_Kind, (if Count = 0 then 0 else Count * Stride - 1), Item, Result);

        if Result /= Ok or else not Is_Bytes (Item) then
            return;
        end if;

        for I in 0 .. Count - 1 loop
            pragma Loop_Invariant (Data_Valid (D) and then Is_Bytes (Item) and then Is_Bytes (Source));
            exit when I >= Byte_Length (D, Source);
            Put_Hex_Byte (D, Item, I * Stride, Byte_Of (D, Source, I));

            if I < Count - 1 and then I * Stride + Hex_Byte_Width < Byte_Length (D, Item) then
                Pool.Set_Byte (D.Objects.Bytes.Data, Payload (D, Item), I * Stride + Hex_Byte_Width, Separator);
            end if;
        end loop;
    end Hex_Buffer;

    procedure Decimal_Buffer (D : in out Data_State; Source : Value; Item : out Value; Result : in out Status) is
        Count    : constant Natural := Byte_Length (D, Source);
        Length   : Natural := 0;
        Position : Natural := 0;
        Wide     : Positive;
    begin

        --  Each byte takes its digits and a comma, but no comma after the last.
        for I in 0 .. Count - 1 loop
            exit when I >= Byte_Length (D, Source) or else Length > Natural'Last - (Max_Decimal + 1);
            Length := Length + Decimal_Digits (Word (Byte_Of (D, Source, I))) + 1;
        end loop;

        New_Bytes (D, String_Kind, (if Length = 0 then 0 else Length - 1), Item, Result);

        if Result /= Ok or else not Is_Bytes (Item) then
            return;
        end if;

        for I in 0 .. Count - 1 loop
            pragma Loop_Invariant (Data_Valid (D) and then Is_Bytes (Item) and then Is_Bytes (Source));
            exit when I >= Byte_Length (D, Source) or else Position >= Byte_Length (D, Item);
            Wide := Decimal_Digits (Word (Byte_Of (D, Source, I)));
            Put_Decimal (D, Item, Position, Word (Byte_Of (D, Source, I)), Wide);
            exit when Position > Natural'Last - Wide - 1;
            Position := Position + Wide;

            if Position < Byte_Length (D, Item) then
                Pool.Set_Byte (D.Objects.Bytes.Data, Payload (D, Item), Position, Comma);
            end if;

            Position := Position + 1;
        end loop;
    end Decimal_Buffer;

    procedure Buffer_Text
        (D      : in out Data_State;
         Source : Value;
         Limit  : Word;
         Item   : out Value;
         Result : in out Status)
    is
        From   : constant Pool.Byte_Payload := Payload (D, Source);
        Length : Natural := 0;
    begin

        for I in 0 .. Byte_Length (D, Source) - 1 loop
            exit when I >= Byte_Length (D, Source) or else Word (I) >= Limit or else Byte_Of (D, Source, I) = 0;
            Length := I + 1;
        end loop;

        New_Bytes (D, String_Kind, Length, Item, Result);

        if Result = Ok and then Is_Bytes (Item) and then Byte_Length (D, Item) = Length
          and then Length <= From.Length
        then
            Pool.Copy_Bytes (D.Objects.Bytes.Data, From, 0, Payload (D, Item), 0, Length);
        end if;
    end Buffer_Text;

    procedure Middle
        (D      : in out Data_State;
         Source : Value;
         Index  : Word;
         Length : Word;
         Item   : out Value;
         Result : in out Status)
    is
        From  : constant Pool.Byte_Payload := Payload (D, Source);
        Total : constant Natural := From.Length;
        First : constant Natural := (if Index >= Word (Total) then Total else Natural (Index));
        Count : constant Natural := (if Length >= Word (Total - First) then Total - First else Natural (Length));
    begin
        New_Bytes (D, Source.Kind, Count, Item, Result);

        if Result = Ok and then Is_Bytes (Item) and then Byte_Length (D, Item) = Count then
            Pool.Copy_Bytes (D.Objects.Bytes.Data, From, First, Payload (D, Item), 0, Count);
        end if;
    end Middle;

end Formats;
