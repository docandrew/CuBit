------------------------------------------------------------------------------
--  Hosted tests of Endpoints (IPC revision 2, S2): per-process round robin,
--  FIFO within a process, cancel from anywhere, and drain after Close.
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Text_IO; use Ada.Text_IO;
with Endpoint_Lists; use Endpoint_Lists;
with Endpoints; use Endpoints;

procedure Main is
   Failures : Natural := 0;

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

   E1 : constant Endpoint := 5;
   E2 : constant Endpoint := 6;
begin
   Reopen (E1);
   Reopen (E2);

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
   Cancel (E1, 10, 1);
   Expect (E1, 2, "process 10 kept its turn after its representative left");
   Expect (E1, 20, "then process 11");
   --  Cancel a follower, and a lone waiter.
   Wait (E1, 10, 1);
   Wait (E1, 10, 2);
   Wait (E1, 10, 3);
   Cancel (E1, 10, 2);
   Wait (E1, 12, 30);
   Cancel (E1, 12, 30);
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
   Reopen (E2);
   Check (not Ended (E2), "reopened");

   if Failures = 0 then
      Put_Line ("endpoints: all tests passed");
   else
      Put_Line ("endpoints:" & Failures'Image & " failures");
   end if;
end Main;
