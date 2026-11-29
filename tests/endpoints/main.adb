------------------------------------------------------------------------------
--  Hosted tests of Endpoints (IPC revision 2, S2 and S2b): per-process round
--  robin, FIFO within a process, cancel from anywhere, drain after Close;
--  list slots shared across endpoints; the counters; Revoke's stale part,
--  its walk, and Take's refusal of a stale head.
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Text_IO; use Ada.Text_IO;
with Endpoint_Lists; use Endpoint_Lists;
with Endpoints; use Endpoints;
with Interfaces; use Interfaces;

procedure Main is
   Failures : Natural := 0;

   --  The kernel's locks, for the race below: one per endpoint, and the
   --  process's list-slot lock (a leaf inside either).
   protected type Lock is
      entry Seize;
      procedure Release;
   private
      Held : Boolean := False;
   end Lock;
   protected body Lock is
      entry Seize when not Held is
      begin
         Held := True;
      end Seize;
      procedure Release is
      begin
         Held := False;
      end Release;
   end Lock;

   procedure Check (OK : Boolean; What : String) is
   begin
      if not OK then
         Failures := Failures + 1;
         Put_Line ("FAIL: " & What);
      end if;
   end Check;

   procedure Expect (E : Endpoint; Want : Waiter; What : String) is
      Got : Waiter;
   begin
      Check (not Is_Empty (E), What & " (empty)");
      if not Is_Empty (E) then
         Take (E, Got);
         Check (Got = Want, What & ": got" & Got'Image & " want" & Want'Image);
      end if;
   end Expect;

   procedure Wait (E : Endpoint; P : Process; T : Waiter) is
      Joined : Boolean;
   begin
      Endpoints.Wait (E, P, T, Joined);
      Check (Joined, "joined");
   end Wait;

   E1 : constant Endpoint := 5;
   E2 : constant Endpoint := 6;
   --  A created endpoint: its id is above every PID.
   E3 : constant Endpoint := 4000;
   First_Life : constant Generation := 7;
   Got : Thread_Ref;
begin
   Reopen (E1, 1);
   Reopen (E2, 1);

   --  A 4-thread process (P=10: threads 1..4) and two 1-thread ones
   --  (P=11: thread 20; P=12: thread 30), arriving in that order.
   for T in Waiter range 1 .. 4 loop
      Wait (E1, 10, T);
   end loop;
   Wait (E1, 11, 20);
   Wait (E1, 12, 30);
   --  A waiter at another endpoint is never served here.
   Wait (E2, 10, 50);
   --  Round robin by process, FIFO within one.
   Expect (E1, 1, "first turn, process 10");
   Expect (E1, 20, "process 11's turn");
   Expect (E1, 30, "process 12's turn");
   Expect (E1, 2, "process 10 again");
   Wait (E1, 11, 21);
   Expect (E1, 3, "process 10 (it went back after 12)");
   Expect (E1, 21, "process 11 came back at the tail");
   Expect (E1, 4, "process 10's last");
   Check (Is_Empty (E1), "E1 empty");
   Check (not Is_Empty (E2), "E2 kept its waiter");

   --  Cancel: a representative with followers keeps its process's turn.
   Wait (E1, 10, 1);
   Wait (E1, 10, 2);
   Wait (E1, 11, 20);
   Cancel (E1, 1);
   Expect (E1, 2, "process 10 kept its turn after its representative left");
   Expect (E1, 20, "then process 11");
   --  Cancel a follower, and a lone waiter.
   Wait (E1, 10, 1);
   Wait (E1, 10, 2);
   Wait (E1, 10, 3);
   Cancel (E1, 2);
   Wait (E1, 12, 30);
   Cancel (E1, 30);
   Expect (E1, 1, "follower cancel kept order");
   Expect (E1, 3, "follower cancel kept order (2)");
   Check (Is_Empty (E1), "E1 empty after cancels");

   --  The big-small case: 64 threads of one process against one thread of
   --  another; the small process is served every second call.
   for T in Waiter range 100 .. 163 loop
      Wait (E1, 20, T);
   end loop;
   Wait (E1, 21, 200);
   Expect (E1, 100, "big's first");
   Expect (E1, 200, "small served second, not 65th");
   for T in Waiter range 101 .. 163 loop
      Expect (E1, T, "big's rest in order");
   end loop;
   Check (Is_Empty (E1), "big-small drained");

   --  Rotate (S2 review 5): the process whose turn it was goes to the
   --  back with its waiter still waiting; the others come forward.
   Wait (E1, 10, 1);
   Wait (E1, 11, 20);
   Wait (E1, 12, 30);
   Rotate (E1);
   Check (Next_Process (E1) = 11, "after Rotate the next process is served");
   Rotate (E1);
   Expect (E1, 30, "two Rotates: the third process");
   Expect (E1, 1, "the rotated process kept its waiter");
   Expect (E1, 20, "and the second is last");
   Check (Is_Empty (E1), "rotate drained");

   --  Close and drain.
   Wait (E2, 11, 51);
   Close (E2);
   Check (Ended (E2), "closed");
   Expect (E2, 50, "drain 1");
   Expect (E2, 51, "drain 2");
   Check (Is_Empty (E2), "drained");
   Reopen (E2, 1);
   Check (not Ended (E2), "reopened");

   --  One process waits at two endpoints at once: two list slots, and the
   --  counters count each.
   Reopen (E3, First_Life);
   Wait (E1, 30, 300);
   Wait (E3, 30, 301);
   Wait (E3, 30, 302);
   Wait (E3, 31, 310);
   Check (Callers (E3) = 3 and then Ring_Processes (E3) = 2, "E3's counters");
   Check (Callers (E1) = 1 and then Ring_Processes (E1) = 1, "E1's counters");
   Check (Endpoint_Of (301) = Endpoint_Or_None (E3) and then Endpoint_Of (300) = Endpoint_Or_None (E1),
          "each thread's endpoint");
   Check (Slot_At (E1, 30) /= Slot_At (E3, 30), "two list slots");
   Expect (E1, 300, "E1 alone");
   Check (Slot_At (E1, 30) = No_Slot, "a list slot is freed by its last waiter");

   --  Revoke: every waiting caller is stale; nothing moves; a walk wakes
   --  the stale ones from the stale part's tail, and the take refuses a
   --  stale head.
   Revoke (E3, First_Life + 1);
   Check (First_Live (E3) = None and then not Stale_Part_Empty (E3), "all stale after Revoke");
   Check (Next_Waiter (E3) = 301, "Revoke keeps the order");
   Wait (E3, 32, 320);
   Check (First_Live (E3) = 320, "a caller after Revoke starts the live part");
   Walk_Visit (E3, Got);
   Check (Got = 310, "the walk wakes the stale part's tail first");
   Check (Callers (E3) = 3 and then Ring_Processes (E3) = 2, "E3's counters after the walk");
   Refuse_Stale (E3, Got);
   Check (Got = 301, "a stale head is refused");
   Check (Next_Waiter (E3) = 302, "its successor keeps its place");
   Walk_Visit (E3, Got);
   Check (Got = 302, "the walk wakes the last stale caller");
   Check (Stale_Part_Empty (E3), "the stale part is empty");
   Expect (E3, 320, "the fresh caller is met");
   Check (Is_Empty (E3) and then Callers (E3) = 0 and then Ring_Processes (E3) = 0, "E3 drained");

   --  A fresh process in the stale part joins the live part when visited.
   Wait (E3, 40, 400);
   Revoke (E3, First_Life + 2);
   Wait (E3, 40, 401);
   Wait (E3, 41, 410);
   Walk_Visit (E3, Got);
   Check (Got = 400, "process 40's stale representative");
   Walk_Visit (E3, Got);
   Check (Got = None and then First_Live (E3) = 401, "its fresh successor joins the live part");
   Check (Stale_Part_Empty (E3), "nothing stale is left");
   Expect (E3, 401, "process 40 first, in its place");
   Expect (E3, 410, "then 41");

   --  A free at one endpoint against a claim at another by the same
   --  process (slice 2 review): two tasks of process 60, each joining and
   --  leaving its own endpoint, each Wait and Cancel inside its endpoint's
   --  lock and the process's list-slot lock. Every join must find the
   --  caller at its endpoint, heading its own queue.
   declare
      Rounds : constant := 20_000;
      Slot_Lock : Lock;
      E_Locks : array (1 .. 2) of Lock;
      Points : constant array (1 .. 2) of Endpoint := [E1, E2];
      Callers_Of : constant array (1 .. 2) of Waiter := [600, 601];
      Lost : array (1 .. 2) of Natural := [0, 0] with Volatile;
      task type Churn (K : Positive);
      task body Churn is
         Joined : Boolean;
      begin
         for R in 1 .. Rounds loop
            E_Locks (K).Seize;
            Slot_Lock.Seize;
            Endpoints.Wait (Points (K), 60, Callers_Of (K), Joined);
            Slot_Lock.Release;
            if not Joined or else not Waits_At (Callers_Of (K), Points (K))
              or else Head (Owner (Queue, Callers_Of (K))) /= Callers_Of (K)
            then
               Lost (K) := Lost (K) + 1;
            end if;
            Slot_Lock.Seize;
            Cancel (Points (K), Callers_Of (K));
            Slot_Lock.Release;
            E_Locks (K).Release;
         end loop;
      end Churn;
   begin
      declare
         A : Churn (1);
         B : Churn (2);
      begin
         null;
      end;
      Check (Lost = [0, 0], "a list slot freed at one endpoint and claimed at another stays consistent");
      Check (Is_Empty (E1) and then Is_Empty (E2), "the race leaves both endpoints empty");
   end;

   if Failures = 0 then
      Put_Line ("endpoints: all tests passed");
   else
      Put_Line ("endpoints:" & Failures'Image & " failures");
   end if;
end Main;
