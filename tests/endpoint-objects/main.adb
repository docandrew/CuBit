------------------------------------------------------------------------------
--  Hosted tests of Endpoint_Objects (IPC revision 2, S2b; PLAN-V2 12.6):
--  a new life starts above the slot's earlier ones and its capabilities
--  are Ended, never Revoked; Revoke stales every send capability minted
--  before and never the receive right; the end stops every generation;
--  Releasable needs the end and an empty endpoint.
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Text_IO; use Ada.Text_IO;
with Interfaces; use Interfaces;
with Endpoint_Objects; use Endpoint_Objects;

procedure Main is
   Failures : Natural := 0;
   procedure Check_That (OK : Boolean; What : String) is
   begin
      if not OK then
         Failures := Failures + 1;
         Put_Line ("FAIL: " & What);
      end if;
   end Check_That;

   --  The slot's first life: the ledger gave generation 4, so Life 5.
   First_Life : constant Generation := 5;
   E : Endpoint;
   Sent_Before : Generation;
begin
   Create (E, First_Life);
   Check_That (Valid (E) and then Check (E, First_Life) = Authorised,
               "a new endpoint's first send capability is authorised");
   Check_That (Check_Receive (E, First_Life) = Authorised, "its receive right works");
   Check_That (Check (E, No_Generation) = Ended_Endpoint,
               "generation 0 is never authorised (S2's do-not-check)");
   Sent_Before := Stamp (E);

   --  Revoke: New_Gen = the ledger's next, Gen + 1.
   Revoke (E, E.Gen + 1);
   Check_That (Check (E, Sent_Before) = Revoked, "a send capability minted before is Revoked");
   Check_That (Check (E, Stamp (E)) = Authorised, "one minted after works");
   Check_That (Check_Receive (E, First_Life) = Authorised,
               "the receive right is untouched by Revoke");
   Check_That (not May_Meet (E, Sent_Before), "a caller queued before is never met");
   Revoke (E, E.Gen + 1);
   Check_That (Check (E, Sent_Before) = Revoked and then Check (E, Sent_Before + 1) = Revoked,
               "two Revokes: both older generations Revoked");

   --  The end: nothing is authorised, of any generation.
   Check_That (not Releasable (E, Empty => True), "a live endpoint is never released");
   End_Endpoint (E);
   Check_That (Check (E, E.Gen) = Ended_Endpoint and then Check_Receive (E, First_Life) = Ended_Endpoint,
               "after the end, nothing is authorised");
   Check_That (not Releasable (E, Empty => False), "an ended endpoint with waiters is kept");
   Check_That (Releasable (E, Empty => True), "ended and empty: released");

   --  The slot's next life starts above everything the last one had (the
   --  release advanced the ledger past its last Gen).
   declare
      Old_Gen : constant Generation := E.Gen;
      Next : Endpoint;
   begin
      Create (Next, Old_Gen + 2);
      Check_That (Check (Next, Old_Gen) = Ended_Endpoint
                  and then Check (Next, Sent_Before) = Ended_Endpoint,
                  "an earlier life's send capability is Ended, never Revoked");
      Check_That (Check_Receive (Next, First_Life) = Ended_Endpoint,
                  "an earlier life's receive right is Ended");
      Check_That (Check (Next, Old_Gen + 2) = Authorised, "the new life works");
   end;

   if Failures = 0 then
      Put_Line ("endpoint-objects: PASS");
   else
      Put_Line ("endpoint-objects: FAIL" & Failures'Image);
   end if;
end Main;
