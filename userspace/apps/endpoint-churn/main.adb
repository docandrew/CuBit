------------------------------------------------------------------------------
--  endpoint-churn (IPC revision 2, S2b slice 2; headless --test wait).
--
--  1. Created endpoints, one at a time, Cycles times: every create succeeds,
--     so each close gave the charge back (the per-process quota is 15) and
--     the id with it (the release and the refund are one hold of the
--     endpoint's lock: an id kept without its charge is not possible).
--  2. The process ends while it holds receive rights and while its threads
--     create and close endpoints: its main thread stores to address 0. The
--     fault stops every thread wherever it is, inside a close too, as
--     killProcess does, and teardown ends what they held or were ending.
--     The harness checks the fault record and that no TEARDOWN-CHARGE-LEAK
--     line appears (a charge left over is an endpoint nobody can end).
------------------------------------------------------------------------------
pragma Ada_2022;
with System;
with Interfaces; use Interfaces;
with CuBit.Console_Route;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Handles.Endpoint_Objects;
with CuBit.Waits;
with Endpoint_Churn_Support; use Endpoint_Churn_Support;

procedure Main is
   package EP renames CuBit.Handles.Endpoint_Objects;
   use type EP.ABI.Outcome;

   --  More creates than the id space holds (Endpoint_ABI.Max_Endpoint_Id),
   --  so a leaked id would show as a refused create.
   Cycles : constant := 5_000;
   --  Rights held at the end, closing threads, plus 1 own endpoint from SPAWN:
   --  together the per-process quota (16).
   Churners : constant := 3;
   Held_At_End : constant := EP.ABI.Per_Process_Endpoints - 1 - Churners;
   --  How long the closing threads run before the process ends.
   Churn_Ms : constant := 200;

   procedure Check (Condition : Boolean; Name : String) is
   begin
      debugPrint ("endpoint-churn: " & Name & (if Condition then " PASS" else " FAIL") & ASCII.LF);
   end Check;

   Right : EP.Receive_Right;
   Made : Natural := 0;
   Held : array (1 .. Held_At_End) of EP.Receive_Right := [others => EP.No_Receive_Right];
   All_Held : Boolean := True;
   All_Started : Boolean := True;
begin
   CuBit.Console_Route.Route_Named ("logstore");
   Self := EP.Own_Process;
   for K in 1 .. Cycles loop
      exit when EP.Create (Self, Right) /= EP.ABI.Ok or else not EP.Close (Right);
      Made := Made + 1;
   end loop;
   Check (Made = Cycles, "every close gives its charge and id back");

   for K in Held'Range loop
      All_Held := All_Held and then EP.Create (Self, Held (K)) = EP.ABI.Ok;
   end loop;
   for K in 1 .. Churners loop
      All_Started := All_Started and then Start_Churner;
   end loop;
   Check (All_Held and then All_Started, "holding receive rights, its threads create and close");
   CuBit.Waits.Sleep_For (Churn_Ms);
   Check (Closes > 0, "its threads closed endpoints");
   debugPrint ("endpoint-churn: ending while its threads close" & ASCII.LF);
   declare
      Nowhere : Unsigned_64 with Import, Volatile, Address => System'To_Address (0);
   begin
      Nowhere := 1;
   end;
   debugPrint ("endpoint-churn: still running after the store FAIL" & ASCII.LF);
end Main;
