------------------------------------------------------------------------------
--  Hosted tests of Endpoint_Objects (IPC revision 2, S2b): Revoke stales
--  every other capability and re-stamps the revoker's; a stale revoker is
--  refused; closing the receive right ends the endpoint for every
--  generation; the generation limit stops Revoke, not use.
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
   E : Endpoint;
   R : Revoke_Result;
   G : Generation;
begin
   Check_That (Check (E, 0) = Authorised, "a fresh capability works");
   declare
      Q : Endpoint;
      Admitted : Boolean;
      Grant : Generation;
   begin
      --  A caller queued, and a registry grant stamped, before a Revoke:
      --  neither is met or authorised afterwards (stored authority).
      Grant := Stamp (Q);
      Join (Q, 0, Admitted);
      Check_That (Admitted and then Q.Waiters = 1, "a current caller queues");
      Revoke (Q, 0, R, G);
      Check_That (not May_Meet (Q, 0), "a caller queued before Revoke is never met");
      Check_That (Check (Q, Grant) = Revoked, "a grant stamped before Revoke is refused");
      Join (Q, 0, Admitted);
      Check_That (not Admitted and then Q.Waiters = 1, "a stale caller cannot queue");
      Join (Q, G, Admitted);
      Check_That (Admitted and then May_Meet (Q, G), "a re-stamped caller queues and is met");
      Close_Receive (Q);
      Check_That (not Releasable (Q), "not releasable while callers wait");
      Leave (Q);
      Leave (Q);
      Check_That (Releasable (Q), "releasable once ended and drained");
   end;
   Revoke (E, 0, R, G);
   Check_That (R = Done and then G = 1, "Revoke re-stamps the revoker");
   Check_That (Check (E, 0) = Revoked, "the old capability is stale");
   Check_That (Check (E, G) = Authorised, "the re-stamped one works");
   Revoke (E, 0, R, G);
   Check_That (R = Stale and then E.Gen = 1, "a stale capability cannot revoke");
   E.Gen := Generation_Limit;
   Revoke (E, Generation_Limit, R, G);
   Check_That (R = Limit_Reached and then Check (E, Generation_Limit) = Authorised,
               "at the limit Revoke is refused and use goes on");
   Close_Receive (E);
   Check_That (Check (E, Generation_Limit) = Ended_Endpoint and then Check (E, 0) = Ended_Endpoint,
               "an ended endpoint authorises nothing");
   Revoke (E, Generation_Limit, R, G);
   Check_That (R = Is_Ended, "an ended endpoint cannot be revoked");
   if Failures = 0 then
      Put_Line ("endpoint-objects: PASS");
   else
      Put_Line ("endpoint-objects: FAIL" & Failures'Image);
   end if;
end Main;
