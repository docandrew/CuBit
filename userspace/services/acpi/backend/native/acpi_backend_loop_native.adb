pragma Ada_2022;
with CuBit.Messages;
with Interfaces;
package body ACPI_Backend_Loop_Native is
   use type Interfaces.Unsigned_64;
   procedure Poll_Completion (Found : out Boolean) is
   begin Found := False; end Poll_Completion;
end ACPI_Backend_Loop_Native;
