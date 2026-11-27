------------------------------------------------------------------------------
--  CuBit headless IPC regression: handles in messages (IPC-013 H1)
--
--  Against ipctest-server's OP_HANDLES_* operations: a copy without Grant is
--  refused; one refused entry refuses the whole message; a move leaves this
--  process (its old handle is Stale) and arrives usable; a take refused for
--  capacity leaves the handles in flight; a reply moves them back only to a
--  call that takes them; a call that ends without a take, however it ends,
--  leaves them here under the same words. Review H1C1: a taken call
--  answered with label 0 is still answered and taken (MC-3); a refused
--  take (MC-4); a handle bound to the server is not moved (HC-2); a reply
--  to an asynchronous request whose thread ended is refused before
--  anything moves, while a sibling watches for the handle (HC-1).
--  Start_Death_Call and Finish_Death_Call bracket the server's death: a
--  call holding a moved handle ends with it, and the handle is back.
------------------------------------------------------------------------------
with CuBit.Handles;

package Handle_Transfer_Tests is
   procedure Run (Server : CuBit.Handles.Endpoint; OK : in out Boolean);
   procedure Start_Death_Call (Server : CuBit.Handles.Endpoint; OK : in out Boolean);
   procedure Finish_Death_Call (OK : in out Boolean);
end Handle_Transfer_Tests;
