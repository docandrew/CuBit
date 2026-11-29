------------------------------------------------------------------------------
--  endpoint-churn's closing threads (library level, so the thread entry
--  points need no trampolines; no secondary stack).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Handles;

package Endpoint_Churn_Support is

   type Count is mod 2 ** 64 with Atomic;

   --  The process's own handle, set before any thread starts.
   Self : CuBit.Handles.Process;

   --  Closes made by every closing thread, and creates refused.
   Closes  : Count := 0;
   Refused : Count := 0;

   --  A closing thread: creates an endpoint and closes its receive right,
   --  again and again, until its process ends.
   procedure Churn (Argument : Unsigned_64) with Convention => C;

   --  Start one closing thread (its own stack); False if it did not start.
   function Start_Churner return Boolean;

end Endpoint_Churn_Support;
