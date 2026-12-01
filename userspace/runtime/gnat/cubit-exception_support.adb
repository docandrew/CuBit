------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package body CuBit.Exception_Support is

   Character_Modulus : constant := 256;

   procedure Console_Put (Text : System.Address; Length : Unsigned_64)
   with Import, Convention => C, External_Name => "cubit_console_put";

   procedure Put_Char_Stderr (C : Interfaces.C.int) is
      Item : aliased constant Character :=
        Character'Val (Natural (C) mod Character_Modulus);
   begin
      Console_Put (Item'Address, 1);
   end Put_Char_Stderr;

   function Executable_Load_Address return System.Address is (System.Null_Address);

end CuBit.Exception_Support;
