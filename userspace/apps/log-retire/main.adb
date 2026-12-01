with CuBit.Console_Route;
with Interfaces; use Interfaces;
with System;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Channel_Protocol;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Process_Calls;
with Startup;

--  Fault-injection fixture only; never included in normal startup profiles.
--  Uses the test endpoint role, not the production logstore role. Deliberately
--  exits holding a publisher's CAP_MEMORY channel region mapped, its open unanswered.
procedure Main is
   package CP renames CuBit.Channel_Protocol;
   package HIPC renames CuBit.Handles.IPC;
   package MO renames CuBit.Handles.Memory_Objects;
   use type MO.ABI.Outcome;
   From : Process_ID;
   Request : Message;
   Mem : MO.Memory := MO.No_Memory;
   Address : System.Address;
   Ignore : Unsigned_64;
begin
   CuBit.Console_Route.Route_Named ("logstore");
   HIPC.Accept_Handles (4);
   Ignore := registerDriver (DRIVER_IPCTEST, Startup.Registration);
   if Ignore = Unsigned_64'Last then
      debugPrint ("TEST: FAIL log-retire registration" & ASCII.LF);
      return;
   end if;
   receive (From, Request);
   if Request.tag.label /= CP.OP_OPEN_PRODUCING or else Request.tag.length /= CP.Open_Words
     or else not HIPC.Offers (Request)
   then
      debugPrint ("TEST: FAIL log-retire request" & ASCII.LF);
      return;
   end if;
   declare
      Rec : constant HIPC.Received_Handles := HIPC.Take_Offered (From, 2);
   begin
      for K in 1 .. Rec.Count loop
         declare
            AM : constant HIPC.Accepted_Memory := HIPC.Accept_Memory (HIPC.Carried_At (Rec, K));
         begin
            if AM.OK then
               Mem := AM.Value;
               exit;
            end if;
         end;
      end loop;
   end;
   if not MO.Valid (Mem) or else MO.Map (Mem, Writable => False, Address => Address) /= MO.ABI.Done then
      debugPrint ("TEST: FAIL log-retire acquire" & ASCII.LF);
      return;
   end if;
   debugPrint ("TEST: log collector exiting with acquired grant" & ASCII.LF);
   CuBit.Process_Calls.Exit_Process;
end Main;
