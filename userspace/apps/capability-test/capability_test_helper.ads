pragma Ada_2022;
with CuBit.Handles;
with CuBit.Messages;

package Capability_Test_Helper is
   function Start_Send
     (Target : CuBit.Handles.Endpoint;
      Msg    : CuBit.Messages.Message) return Boolean;

   function Finish_Send return Boolean;
end Capability_Test_Helper;
