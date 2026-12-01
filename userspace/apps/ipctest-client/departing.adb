--  Native caller-death fixture. Both requests use the same FIFO async lane:
--  receipt of the second completion establishes that the first reply is saved.
--  Review MC-2: it also ends with threads still in calls that carry handle
--  lists (the server holds them unanswered); the kernel must give back
--  every page those calls held, or it says "account still charged".
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Console_Route;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Handles;
with CuBit.Handles.Startup;
with CuBit.Process_Calls;
with CuBit.Waits;
with Departing_Calls;

procedure Departing is
   --  The departing fixture's manifest is the client's: its ipc-test entry.
   Service : constant CuBit.Handles.Endpoint := CuBit.Handles.Startup.Endpoint_Named ("ipc-test");
   Ready : constant Unsigned_32 := 16#090C#;
   Msg : Message := NULL_MESSAGE;
   Tag : MessageTag;
   Ignore_Sleep : Unsigned_64;
begin
   CuBit.Console_Route.Route_Named ("logstore");
   if not Departing_Calls.Start (Service) then
      debugPrint ("TEST: FAIL async-ipc departing calls" & ASCII.LF);
      return;
   end if;
   debugPrint ("ipctest-departing:" & Departing_Calls.Callers'Image &
               " calls with handle lists in flight" & ASCII.LF);
   if not Departing_Calls.Start_Hold (Service) then
      debugPrint ("TEST: FAIL async-ipc departing hold submit" & ASCII.LF);
      return;
   end if;
   for Attempt in 1 .. 100 loop
      Msg := NULL_MESSAGE;
      Msg.tag := (label => Ready, length => 0, protocol => 0, ipc => <>, reserved => 0);
      Tag := capCall (Service, Msg, Deadline_After (5_000));
      exit when Tag.label = 16#F000#;
      Ignore_Sleep := CuBit.Waits.Sleep_For (10);
   end loop;
   if Tag.label /= 16#F000# then
      debugPrint ("TEST: FAIL async-ipc departing barrier" & ASCII.LF);
      return;
   end if;
   debugPrint ("ipctest-departing: exiting with saved reply" & ASCII.LF);
   CuBit.Process_Calls.Exit_Process;
end Departing;
