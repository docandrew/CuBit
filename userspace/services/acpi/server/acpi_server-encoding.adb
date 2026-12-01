-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- acpi.svc's value encoding (see the spec).
-------------------------------------------------------------------------------
pragma Ada_2022;

with ACPI_Server.Walks;

package body ACPI_Server.Encoding
    with SPARK_Mode
is

    use type AML.Value_Kind;

    Byte_Range : constant := 256;

    procedure Encode
        (Item   : Core.Value;
         Into   : in out Byte_Array;
         Used   : out Encoded_Length;
         Fits   : out Boolean;
         Needed : out Encoded_Length)
    is
        At_Byte : Natural := 0;   --  the next byte to write
        Total   : Encoded_Length := 0;   --  bytes the whole encoding takes (saturating)

        procedure Put (B : AML.Byte)
            with Global => (In_Out => (Into, At_Byte, Total)),
                 Pre    => Into'First = 0 and then Into'Length <= Max_Encoded and then At_Byte <= Into'Length,
                 Post   => At_Byte <= Into'Length
        is
        begin
            if At_Byte < Into'Length then
                Into (Into'First + At_Byte) := B;
                At_Byte := At_Byte + 1;
            end if;

            if Total < Max_Encoded then
                Total := Total + 1;
            end if;
        end Put;

        procedure Put_Number (Number : AML.Word; Bytes : Positive)
            with Global => (In_Out => (Into, At_Byte, Total)),
                 Pre    => Bytes <= 8 and then Into'First = 0 and then Into'Length <= Max_Encoded
                           and then At_Byte <= Into'Length,
                 Post   => At_Byte <= Into'Length
        is
            Rest : AML.Word := Number;
        begin
            for I in 1 .. Bytes loop
                pragma Loop_Invariant (At_Byte <= Into'Length);
                Put (AML.Byte (Rest mod Byte_Range));
                Rest := Rest / Byte_Range;
            end loop;
        end Put_Number;

        procedure Put_Value (Value : Core.Value; Depth : Natural)
            with Global             => (Input => Executions.Data, In_Out => (Into, At_Byte, Total)),
                 Pre                => Machine.Data_Valid (Executions.Data) and then Depth <= Max_Depth
                                       and then Into'First = 0 and then Into'Length <= Max_Encoded
                                       and then At_Byte <= Into'Length,
                 Post               => At_Byte <= Into'Length,
                 Subprogram_Variant => (Increases => Depth)
        is
            Length : Natural;
        begin
            case Value.Kind is
                when AML.Integer_Kind =>
                    Put (Integer_Tag);
                    Put_Number (Value.Number, 8);

                when AML.String_Kind | AML.Buffer_Kind =>
                    Length := Machine.Byte_Length (Executions.Data, Value);
                    Put (if Value.Kind = AML.String_Kind then String_Tag else Buffer_Tag);
                    Put_Number (AML.Word (Length), 4);

                    for I in 0 .. Length - 1 loop
                        pragma Loop_Invariant (At_Byte <= Into'Length);
                        Put (Machine.Byte_Of (Executions.Data, Value, I));
                    end loop;

                when AML.Package_Kind =>
                    if Depth = Max_Depth or else Value.Object = Core.No_Object then
                        Put (None_Tag);
                    else
                        Length := Machine.Pool.Element_Count (Executions.Data.Objects, Value.Object);
                        Put (Package_Tag);
                        Put_Number (AML.Word (Length), 4);

                        for I in 0 .. Length - 1 loop
                            pragma Loop_Invariant (At_Byte <= Into'Length);
                            Put_Value (Machine.Pool.Element_At (Executions.Data.Objects, Value.Object, I), Depth + 1);
                        end loop;
                    end if;

                when AML.Reference_Kind =>
                    Put (Reference_Tag);
                    Put_Number (AML.Word (Value.Node), 4);
                    Put_Number
                        ((if Walks.Live (Value.Node)
                          then AML.Word (Machine.Names.Generation_Of (Executions.Data.Space, Value.Node)) else 0),
                         4);

                when others =>
                    Put (None_Tag);
            end case;
        end Put_Value;
    begin
        Put_Value (Item, 0);
        Fits := Total <= Into'Length and then Total < Max_Encoded;
        Used := (if Fits then At_Byte else 0);
        Needed := Total;
    end Encode;

end ACPI_Server.Encoding;
