pragma Ada_2022;
with Interfaces; use Interfaces;
with System.Storage_Elements; use System.Storage_Elements;

package Ring_Fixture is
   Ring_Page_Bytes  : constant := 4096;
   Ring_Region_Pages : constant := 3;

   Client_Region : aliased Storage_Array (1 .. Ring_Region_Pages * Ring_Page_Bytes) :=
     [others => 0] with Alignment => Ring_Page_Bytes;
   Server_Region : aliased Storage_Array (1 .. Ring_Region_Pages * Ring_Page_Bytes) :=
     [others => 0] with Alignment => Ring_Page_Bytes;

   Accept_Count     : Natural := 0;
   Reply_Count      : Natural := 0;
   Close_Count      : Natural := 0;
   Wake_Count       : Natural := 0;
   Wait_Count       : Natural := 0;
   Last_Arena_Bytes : Unsigned_64 := 0;
   Peer_Alive       : Boolean := True;

   type Idle_Hook is access procedure;
   On_Idle : Idle_Hook := null;

   procedure Reset;
end Ring_Fixture;
