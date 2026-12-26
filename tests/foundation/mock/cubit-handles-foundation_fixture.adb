pragma Ada_2022;

package body CuBit.Handles.Foundation_Fixture is
   function Mock_Endpoint (Token : Unsigned_64 := 16#0000_0001_0000_0001#) return Endpoint is
   begin
      return (Word => Token);
   end Mock_Endpoint;

   function Mock_Interrupt (Token : Unsigned_64 := 16#0000_0001_0000_0002#) return Interrupt is
   begin
      return (Word => Token);
   end Mock_Interrupt;

   function Mock_Reply (Token : Unsigned_64 := 16#0000_0001_0000_0003#) return Reply is
   begin
      return (Word => Token);
   end Mock_Reply;

   function Mock_Scheduling (Token : Unsigned_64 := 16#0000_0001_0000_0004#) return Scheduling is
   begin
      return (Word => Token);
   end Mock_Scheduling;
end CuBit.Handles.Foundation_Fixture;
