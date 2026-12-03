-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- acpi.svc's direct memory access, native: a volatile read or write of 1,
-- 2, 4 or 8 bytes at a virtual address the service mapped (a granted
-- firmware memory window), and the FACS lock's atomic compare-exchange.
--
-- @description
-- The service's one direct hardware access: everything above it is SPARK
-- and proved; this leaf is assumed to do exactly one access of the width
-- asked at the address given (the caller checked the address lies in a
-- mapping it made). Its body is outside SPARK (volatile overlays at a
-- computed address, the processor's lock cmpxchg).
-------------------------------------------------------------------------------
pragma Ada_2022;

with Interfaces;

package ACPI_Server_Memory
    with SPARK_Mode,
         Abstract_State => (Memory with External),   --  the mapped firmware memory
         Initializes    => Memory
is

    subtype Octets is Positive range 1 .. 8;

    procedure Read (Virtual : Interfaces.Unsigned_64; Size : Octets; Datum : out Interfaces.Unsigned_64)
        with Global => (In_Out => Memory),
             Pre    => Size in 1 | 2 | 4 | 8;

    procedure Write (Virtual : Interfaces.Unsigned_64; Size : Octets; Datum : Interfaces.Unsigned_64)
        with Global => (In_Out => Memory),
             Pre    => Size in 1 | 2 | 4 | 8;

    --  One locked compare-exchange of the 32-bit word at Virtual: Seen is
    --  what it held; it is Replacement now when Seen = Expected.
    procedure Exchange_32
        (Virtual     : Interfaces.Unsigned_64;
         Expected    : Interfaces.Unsigned_32;
         Replacement : Interfaces.Unsigned_32;
         Seen        : out Interfaces.Unsigned_32)
        with Global => (In_Out => Memory);

end ACPI_Server_Memory;
