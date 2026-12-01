------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with CuBit.Kernel_ABI;
with CuBit.Kernel_Calls;

package body CuBit.Program_Endings.Last_Chance is

   procedure Console_Put (Text : System.Address; Length : Unsigned_64)
   with Import, Convention => C, External_Name => "cubit_console_put";

   type Flag is mod 2 ** 32 with Atomic, Size => 32;
   Entered : aliased Flag := 0;

   function Exchange (Item : not null access Flag; Value : Flag) return Flag;
   function Exchange (Item : not null access Flag; Value : Flag) return Flag is
      function Atomic_Exchange (Ptr : System.Address; Val : Flag; Model : Integer) return Flag
      with Import, Convention => Intrinsic, External_Name => "__atomic_exchange_4";
      Sequentially_Consistent : constant := 5;
   begin
      return Atomic_Exchange (Item.all'Address, Value, Sequentially_Consistent);
   end Exchange;

   function First_Entry return Boolean is
     (Exchange (Entered'Access, 1) = 0);

   procedure Write_Console (Text : String) is
   begin
      if Text'Length > 0 then
         Console_Put (Text'Address, Unsigned_64 (Text'Length));
      end if;
   end Write_Console;

   procedure Stop is
      Ignore : Unsigned_64;
   begin
      loop
         Ignore := CuBit.Kernel_Calls.Call (CuBit.Kernel_ABI.Exit_Process, Unhandled_Exception_Status);
      end loop;
   end Stop;

end CuBit.Program_Endings.Last_Chance;
