-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- acpi.svc's direct memory access (see the spec): volatile overlays at the
-- address, and GCC's __sync_val_compare_and_swap (lock cmpxchg).
-------------------------------------------------------------------------------
pragma Ada_2022;

with System.Storage_Elements;

package body ACPI_Server_Memory
    with SPARK_Mode => Off   --  direct hardware access: overlays at computed addresses
is

    use Interfaces;

    function To_Address (Virtual : Unsigned_64) return System.Address is
        (System.Storage_Elements.To_Address (System.Storage_Elements.Integer_Address (Virtual)));

    procedure Read (Virtual : Unsigned_64; Size : Octets; Datum : out Unsigned_64) is
    begin
        case Size is
            when 1 =>
                declare
                    --  SEC-025: device firmware-declared register or memory mapped for this access; one access, the width AML names.
                    Cell : Unsigned_8 with Import, Volatile, Address => To_Address (Virtual);
                begin
                    Datum := Unsigned_64 (Cell);
                end;
            when 2 =>
                declare
                    --  SEC-025: device firmware-declared register or memory mapped for this access; one access, the width AML names.
                    Cell : Unsigned_16 with Import, Volatile, Address => To_Address (Virtual);
                begin
                    Datum := Unsigned_64 (Cell);
                end;
            when 4 =>
                declare
                    --  SEC-025: device firmware-declared register or memory mapped for this access; one access, the width AML names.
                    Cell : Unsigned_32 with Import, Volatile, Address => To_Address (Virtual);
                begin
                    Datum := Unsigned_64 (Cell);
                end;
            when others =>
                declare
                    --  SEC-025: device firmware-declared register or memory mapped for this access; one access, the width AML names.
                    Cell : Unsigned_64 with Import, Volatile, Address => To_Address (Virtual);
                begin
                    Datum := Cell;
                end;
        end case;
    end Read;

    procedure Write (Virtual : Unsigned_64; Size : Octets; Datum : Unsigned_64) is
    begin
        case Size is
            when 1 =>
                declare
                    --  SEC-025: device firmware-declared register or memory mapped for this access; one access, the width AML names.
                    Cell : Unsigned_8 with Import, Volatile, Address => To_Address (Virtual);
                begin
                    Cell := Unsigned_8 (Datum and 16#FF#);
                end;
            when 2 =>
                declare
                    --  SEC-025: device firmware-declared register or memory mapped for this access; one access, the width AML names.
                    Cell : Unsigned_16 with Import, Volatile, Address => To_Address (Virtual);
                begin
                    Cell := Unsigned_16 (Datum and 16#FFFF#);
                end;
            when 4 =>
                declare
                    --  SEC-025: device firmware-declared register or memory mapped for this access; one access, the width AML names.
                    Cell : Unsigned_32 with Import, Volatile, Address => To_Address (Virtual);
                begin
                    Cell := Unsigned_32 (Datum and 16#FFFF_FFFF#);
                end;
            when others =>
                declare
                    --  SEC-025: device firmware-declared register or memory mapped for this access; one access, the width AML names.
                    Cell : Unsigned_64 with Import, Volatile, Address => To_Address (Virtual);
                begin
                    Cell := Datum;
                end;
        end case;
    end Write;

    function Sync_CAS_32 (Target : System.Address; Expected, Replacement : Unsigned_32) return Unsigned_32
        with Import, Convention => Intrinsic, External_Name => "__sync_val_compare_and_swap_4";

    procedure Exchange_32
        (Virtual     : Unsigned_64;
         Expected    : Unsigned_32;
         Replacement : Unsigned_32;
         Seen        : out Unsigned_32)
    is
    begin
        Seen := Sync_CAS_32 (To_Address (Virtual), Expected, Replacement);
    end Exchange_32;

end ACPI_Server_Memory;
