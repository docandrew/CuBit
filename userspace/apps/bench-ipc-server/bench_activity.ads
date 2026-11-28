------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  bench-ipc-server's activity waiter (tests/ipc-fairness activity-first,
--  IPC revision 2, S2 review 6): a second thread that waits for activity
--  at the server's own mailbox, so that it queues there ahead of the
--  thread that receives.
--
--  @description
--  An activity waiter takes nothing itself. A submit must wake the
--  receiving thread too, not only the waiter. Library-level, so the entry
--  point needs no trampoline; the thread does not print.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces;

package Bench_Activity is

   --  Start the waiter thread; False if the kernel refused it.
   function Start return Boolean;

   --  undelivered-call (S2 review): a thread that frees the owned region
   --  [Base, Base + Bytes) After_Ms from now, while the main thread is
   --  blocked receiving into it. False if the kernel refused the thread.
   function Start_Release (Base, Bytes, After_Ms : Interfaces.Unsigned_64) return Boolean;

end Bench_Activity;
