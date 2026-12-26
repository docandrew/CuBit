with Interfaces; use Interfaces;
with System;
with CuBit.Messages;
package CuBit.Memory_Grants is
   MAXIMUM_GLOBAL_SLOT : constant Unsigned_64 := 16#FFFF_FFFF#;
   MAXIMUM_GENERATION  : constant Unsigned_64 := 16#FFFF_FFFF#;
   subtype Global_Grant_Slot is Unsigned_64;
   subtype Grant_Generation  is Unsigned_64;
   type Grant_Reference is record
      slot       : Global_Grant_Slot := 0;
      generation : Grant_Generation  := 0;
   end record;
   type Required_Access is (Read_Access, Write_Access);
   procedure Acquire
     (reference : Grant_Reference; expectedOwner : CuBit.Messages.Process_ID;
      byteOffset, byteLength : Unsigned_64; requiredAccess : Required_Access;
      mappedAddress : out System.Address; success : out Boolean);
   procedure Return_Acquisition (reference : Grant_Reference; success : out Boolean);
   Buffer : String (1 .. 4096) := [others => '?'];
   Allow_Read, Allow_Write, Allow_Return : Boolean := True;
   Acquires, Returns, Active : Natural := 0;
end CuBit.Memory_Grants;
