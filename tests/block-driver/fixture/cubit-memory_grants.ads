--  Test fixture: grants 1 .. Grants (generation 7) owned by process 42,
--  each mapping its own Grant_Bytes buffer. Several may be held at once.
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

   Grants : constant := 8;
   Grant_Bytes : constant := 4096;
   subtype Grant_Index is Positive range 1 .. Grants;
   type Grant_Buffer is array (1 .. Grant_Bytes) of Unsigned_8;
   Buffers : array (Grant_Index) of Grant_Buffer := [others => [others => 16#3F#]];
   Held : array (Grant_Index) of Boolean := [others => False];
   Allow_Read, Allow_Write, Allow_Return : Boolean := True;
   Acquires, Returns : Natural := 0;
   function Active return Natural is (Acquires - Returns);
end CuBit.Memory_Grants;
