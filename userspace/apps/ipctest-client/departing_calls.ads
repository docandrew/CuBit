------------------------------------------------------------------------------
--  ipctest-departing's calls in flight at its death (IPC-013 H1, review
--  MC-2): Callers threads each in a CALL_WITH_HANDLES the server holds
--  unanswered (OP_HANDLES_HOLD_CALL), started before the process exits.
------------------------------------------------------------------------------
with CuBit.Handles;

package Departing_Calls is
   Callers : constant := 4;
   --  Start them; True once every one is entering its call.
   function Start (Server : CuBit.Handles.Endpoint) return Boolean;
   --  Start one background thread holding an unanswered OP_HOLD_REPLY call.
   function Start_Hold (Server : CuBit.Handles.Endpoint) return Boolean;
end Departing_Calls;
