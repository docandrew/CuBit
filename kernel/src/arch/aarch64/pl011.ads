------------------------------------------------------------------------------
--  CuBitOS — AArch64 PL011 / SBSA UART Console Driver
--
--  Runtime-configured MMIO base (LINEAR_BASE + Phys_Base), discovered from
--  ACPI SPCR (e.g. 0x0900_0000 on QEMU virt, 0x10_7D00_1000 on Raspberry Pi 5).
--  Safe no-op when unconfigured/disabled so platforms where 0x0900_0000 is
--  DRAM are never corrupted.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package PL011 with SPARK_Mode => Off is

   QEMU_Virt_UART_Phys : constant Unsigned_64 := 16#0900_0000#;

   procedure Configure (Phys_Base : Unsigned_64);
   procedure Disable;
   function Phys_Base return Unsigned_64;
   function Virt_Base return Unsigned_64;
   function Is_Enabled return Boolean;

   procedure Put (Ch : Character);
   procedure Put (S : String);
   procedure Put_Line (S : String);
   procedure Put_Hex64 (V : Unsigned_64);
   procedure Put_U64 (V : Unsigned_64);

end PL011;
