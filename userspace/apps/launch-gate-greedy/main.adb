--  launch-gate (CAP-012): requires clock control. It runs only if a launch
--  gave it control the user session's envelope withholds.
with CuBit.Console_Route;
with CuBit.Messages; use CuBit.Messages;
with Startup;

procedure Main is
begin
   CuBit.Console_Route.Route_To (Startup.Logstore);
   debugPrint ("launch-gate-greedy: started with clock control FAIL" & ASCII.LF);
end Main;
