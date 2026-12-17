------------------------------------------------------------------------------
--  CuBitOS — AArch64 PL011 UART0 Console Driver
--
--  Maps QEMU virt PL011 UART0 at LINEAR_BASE + 0x0900_0000.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package PL011 with SPARK_Mode => Off is

   UART0_Base : constant Unsigned_64 := 16#FFFF_8000_0900_0000#;

   procedure Put (Ch : Character);
   procedure Put (S : String);
   procedure Put_Line (S : String);
   procedure Put_Hex64 (V : Unsigned_64);
   procedure Put_U64 (V : Unsigned_64);

end PL011;
