pragma Ada_2022;
with System;
with Interfaces.C;

package Venus_Log_Bridge is
   procedure Venus_Log (Msg : System.Address; Len : Interfaces.C.int)
   with Export, Convention => C, External_Name => "venus_log";
end Venus_Log_Bridge;
