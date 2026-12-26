--  Test fixture: distinct saved replies and ring instrumentation.
with Interfaces;
package CuBit.Handles.Block_Fixture is
   function Reply_Of (Word : Interfaces.Unsigned_64) return Reply;
   function Word_Of (Item : Reply) return Interfaces.Unsigned_64;

   Max_Fixture_Rings : constant := 8;
   subtype Ring_Slot_Id is Positive range 1 .. Max_Fixture_Rings;

   Ring_In_Use      : array (Ring_Slot_Id) of Boolean := [others => False];
   Ring_Peer_Alive  : array (Ring_Slot_Id) of Boolean := [others => True];
   Ring_Wakes       : array (Ring_Slot_Id) of Natural := [others => 0];
   Ring_Closes      : array (Ring_Slot_Id) of Natural := [others => 0];
   Total_Ring_Wakes  : Natural := 0;
   Total_Ring_Closes : Natural := 0;
   Refuse_Ring_Accept : Boolean := False;
   Refuse_Ring_Reply  : Boolean := False;
end CuBit.Handles.Block_Fixture;
