-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- How acpi.svc hands an AML value to a client: a self-describing byte
-- encoding written into the memory the client lent with its call.
--
-- @description
-- Each value is a tag byte, then (little-endian):
--   Integer_Tag   : 8 bytes, the value
--   String_Tag    : 4-byte length, the characters (no NUL)
--   Buffer_Tag    : 4-byte length, the bytes (a _CRS is a Buffer: clients
--                   decode it with the resource-data units)
--   Package_Tag   : 4-byte count, then each element encoded in turn
--   Reference_Tag : 4-byte node, 4-byte generation (a device or object the
--                   client may name in a later call)
--   None_Tag      : nothing (an uninitialized element, or a kind with no
--                   encoding: a Mutex, an Event, a Method object, ...)
-- Packages nest at most Max_Depth deep; a deeper one is written as
-- None_Tag. A value that does not fit is not written at all (Fits False,
-- Needed says how much it takes, so the client can lend more and ask
-- again).
-------------------------------------------------------------------------------
pragma Ada_2022;

with ACPI_Server.Executions;

package ACPI_Server.Encoding
    with SPARK_Mode
is

    None_Tag      : constant AML.Byte := 0;
    Integer_Tag   : constant AML.Byte := 1;
    String_Tag    : constant AML.Byte := 2;
    Buffer_Tag    : constant AML.Byte := 3;
    Package_Tag   : constant AML.Byte := 4;
    Reference_Tag : constant AML.Byte := 5;

    Max_Depth : constant := 8;

    --  The most one encoding may take (a lent memory object is at most this).
    Max_Encoded : constant := 2 ** 24;

    subtype Encoded_Length is Natural range 0 .. Max_Encoded;

    type Byte_Array is array (Natural range <>) of AML.Byte;

    --  Writes Item into Into (from its first byte): Used bytes. Fits False:
    --  it does not fit, nothing usable is in Into, and Needed is what it
    --  takes (Max_Encoded if more than that).
    procedure Encode
        (Item   : Core.Value;
         Into   : in out Byte_Array;
         Used   : out Encoded_Length;
         Fits   : out Boolean;
         Needed : out Encoded_Length)
        with Global => (Input => Executions.Data),
             Pre    => Machine.Data_Valid (Executions.Data) and then Into'First = 0
                       and then Into'Length <= Max_Encoded,
             Post   => Used <= Into'Length;

end ACPI_Server.Encoding;
