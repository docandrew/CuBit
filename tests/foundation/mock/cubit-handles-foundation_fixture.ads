pragma Ada_2022;

package CuBit.Handles.Foundation_Fixture is
   function Mock_Endpoint (Token : Unsigned_64 := 16#0000_0001_0000_0001#) return Endpoint;
   function Mock_Interrupt (Token : Unsigned_64 := 16#0000_0001_0000_0002#) return Interrupt;
   function Mock_Reply (Token : Unsigned_64 := 16#0000_0001_0000_0003#) return Reply;
   function Mock_Scheduling (Token : Unsigned_64 := 16#0000_0001_0000_0004#) return Scheduling;
end CuBit.Handles.Foundation_Fixture;
