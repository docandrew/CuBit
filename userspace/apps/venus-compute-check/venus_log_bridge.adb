pragma Ada_2022;
with CuBit.Messages;

package body Venus_Log_Bridge is
   procedure Venus_Log (Msg : System.Address; Len : Interfaces.C.int) is
      use type System.Address;
      use type Interfaces.C.int;
   begin
      if Msg /= System.Null_Address and then Len > 0 and then Len <= 512 then
         declare
            Text : String (1 .. Natural (Len)) with Import, Address => Msg;
         begin
            CuBit.Messages.debugPrint (Text);
         end;
      end if;
   end Venus_Log;
end Venus_Log_Bridge;
