------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Thread and futex regression checks (docs/threads.md), meant for several
--  CPUs so that threads of this process really run at once.
--
--  THREAD_CREATE, THREAD_EXIT (with the exit word cleared and futex-woken,
--  which is how threads are joined), FUTEX_WAIT and FUTEX_WAKE. Checks a
--  futex mutex under contention, join, per-thread FS base, wait timeouts and
--  value mismatch, bad arguments, the per-process thread quota, reuse of
--  exited threads, and finally exits with threads still blocked and running
--  so the kernel must stop and reap them with the process.
--
--  Thread bodies avoid the secondary stack and printing: only the main
--  thread prints.
------------------------------------------------------------------------------
with CuBit.Atomics;
with CuBit.Console_Route;
with CuBit.Deadlines;
with CuBit.Deadlines.Clock;
with CuBit.Futex_Locks;
with CuBit.Threads;
with Capability_ABI;
with CuBit.Waits;
with Interfaces; use Interfaces;
with System; use System;
with System.Storage_Elements; use System.Storage_Elements;
with CuBit.Messages; use CuBit.Messages;
with Futex_Check_Support; use Futex_Check_Support;
with Wake_Latency; use type Wake_Latency.Word;

procedure Main is
   use ASCII;

   Failures : Natural := 0;

   procedure Check (Condition : Boolean; Name : String) is
   begin
      if Condition then
         debugPrint ("futex-check: " & Name & " PASS" & LF);
      else
         Failures := Failures + 1;
         debugPrint ("futex-check: " & Name & " FAIL" & LF);
      end if;
   end Check;

   Stacks : array (1 .. 130) of Unsigned_64 := (others => 0);
   Result : Unsigned_64;
   Start  : Unsigned_64;
   Created : Natural;
   --  The last-slot probe: 126 parked threads and the main thread leave one
   --  slot of the 128; Stacks (128) is free (test 3 parks on 1 .. 127 and
   --  is refused at 128; 129 and 130 are the spinners').
   Quota_Probe_Parked : constant := 126;
   Quota_Probe_Rounds : constant := 200;
   Quota_Probe_Stack  : constant := 128;
   Probe_Refusals : Natural;
begin
   --  ABI-002: debug text into its logstore ring, never the kernel console.
   CuBit.Console_Route.Route_Named ("logstore");
   debugPrint ("futex-check: starting" & LF);

   for I in Stacks'Range loop
      Stacks (I) := New_Stack;
   end loop;
   Check ((for all S of Stacks => S /= 0), "thread stacks allocated");

   --  Wake latency (IPC revision 2 baseline; from wake-model's IPC-012
   --  gate, userspace/lib/wake-latency): from a FUTEX_WAKE of a word to its
   --  waiting thread running, Wake_Latency.Rounds times. Reported, not
   --  gated: the gate stays with the step that changes futexes (S1).
   declare
      Sum   : Wake_Latency.Summary;
      Stack : constant Unsigned_64 := New_Stack;

      function Image (V : Unsigned_64) return String is
         S : constant String := Unsigned_64'Image (V);
      begin
         return S (S'First + 1 .. S'Last);
      end Image;
   begin
      Wake_Latency.Waiter_Wait := Wake_Latency.Futex_Wait'Access;
      Result := Spawn (Wake_Latency.Waiter'Access, Stack, 0, 0, null);
      Check (Stack /= 0 and then Result /= CREATE_FAILED, "wake-latency waiter started");
      if Stack /= 0 and then Result /= CREATE_FAILED then
         while Wake_Latency.Ready = 0 loop
            Ignore := CuBit.Waits.Futex_Wait
              (Wake_Latency.Ready'Address, 0, CuBit.Waits.Forever_Ms);
         end loop;
         Wake_Latency.Drive;
         Sum := Wake_Latency.Summarise;
         debugPrint ("futex-check: wake latency (Futex form): p50 " & Image (Sum.P50_Us) &
                     " us, p99 " & Image (Sum.P99_Us) & " us, max " & Image (Sum.Max_Us) &
                     " us over" & Natural'Image (Wake_Latency.Rounds) & " wakes" & LF);
      end if;
   end;

   --  Futex argument and value checks.
   Check (Futex_Wait (Mutex'Access, 5) = FUTEX_RETRY,
          "wait on a changed value returns at once");
   Check (CuBit.Waits.Futex_Wait
            (To_Address (Integer_Address (Addr (Mutex'Access) + 1)), 0, CuBit.Waits.Forever_Ms)
            = FUTEX_FAULT,
          "unaligned futex word refused");
   Check (CuBit.Waits.Futex_Wait
            (To_Address (16#FFFF_8000_0000_0000#), 0, CuBit.Waits.Forever_Ms) = FUTEX_FAULT,
          "kernel-half futex word refused");
   Check (CuBit.Waits.Futex_Wait
            (To_Address (16#0000_7000_0000_0000#), 0, CuBit.Waits.Forever_Ms) = FUTEX_FAULT,
          "unmapped futex word refused");
   Check (Futex_Wake (Mutex'Access, 1) = 0, "wake with no waiters wakes none");
   --  The retired forms (IPC revision 2, S1, E0, E9) are refused, not served:
   --  FUTEX_WAKE (93) on private (0) or shared (1) space, and retired WAIT (149).
   declare
      Retired_Futex_Wake     : constant := 93;
      Retired_Wait           : constant := 149;
      Retired_Private_Space  : constant := 0;
      Retired_Shared_Space   : constant := 1;
      Retired_Futex_Word_Bit : constant := 2 ** 3;
   begin
      Check (syscall (Retired_Futex_Wake, Addr (Mutex'Access), 1, Retired_Private_Space)
               = Unsigned_64'Last,
             "FUTEX_WAKE of a private word refused");
      Check (syscall (Retired_Futex_Wake, 1, 1, Retired_Shared_Space)
               = Unsigned_64'Last,
             "FUTEX_WAKE of a shared word refused");
      Check (syscall (Retired_Wait, Retired_Futex_Word_Bit, Unsigned_64 (CuBit.Waits.Now_Ms),
                      Addr (Mutex'Access), 0) = Capability_ABI.No_Such_Call,
             "WAIT's retired futex form refused");
   end;
   Start := Now_Ms;
   Result := Futex_Wait (Mutex'Access, 0, Now_Ms + 30);
   Check (Result = FUTEX_TIMED_OUT and then Now_Ms - Start >= 30,
          "wait times out at its deadline");
   Check (Futex_Wait (Mutex'Access, 0, 0) = FUTEX_TIMED_OUT,
          "wait with a passed deadline times out at once");
   Check (syscall (SYSCALL_THREAD_CREATE, 0, Stacks (1), 0, 0, 0) = CREATE_FAILED,
          "thread with null entry refused");
   Check (syscall (SYSCALL_THREAD_CREATE,
                   Unsigned_64 (To_Integer (Quick'Address)),
                   16#FFFF_8000_0000_0000#, 0, 0, 0) = CREATE_FAILED,
          "thread with kernel-half stack refused");

   --  A sleeper is woken by another thread's store and wake.
   Exit_Words (1) := 1;
   Result := Spawn (Waker'Access, Stacks (1), 20, 0, Exit_Words (1)'Access);
   Check (Result /= CREATE_FAILED, "thread created");
   Result := Futex_Wait (Flag'Access, 0);
   Check (Result = FUTEX_WOKEN and then Flag = 1, "wait woken by another thread");
   Join (Exit_Words (1)'Access);
   Check (Exit_Words (1) = 0, "join through the exit word");

   --  Test 1.
   for I in 1 .. Workers loop
      Exit_Words (I) := 1;
      Result := Spawn (Worker'Access, Stacks (I), Unsigned_64 (I),
                       FS_Pattern + Unsigned_64 (I) * 16#1000#,
                       Exit_Words (I)'Access);
      if Result = CREATE_FAILED then
         Failures := Failures + 1;
         debugPrint ("futex-check: worker create FAIL" & LF);
      end if;
   end loop;
   for I in 1 .. Workers loop
      Join (Exit_Words (I)'Access);
   end loop;
   Check (Counter = Workers * Iterations, "mutex counter exact under contention");
   Check (Overlaps = 0, "mutual exclusion held");
   Check (FS_Wrong = 0, "each thread keeps its own fs base");
   Check (Mutex = 0, "mutex released");

   --  Test 2: create and exit far more threads than the quota, in waves,
   --  so exited threads are reaped and their IDs and stacks reused.
   Short_Lived := 0;
   for Wave in 1 .. 40 loop
      for I in 1 .. 8 loop
         Exit_Words (I) := 1;
         Result := Spawn (Quick'Access, Stacks (I), 1, 0, Exit_Words (I)'Access);
         if Result = CREATE_FAILED then
            Exit_Words (I) := 0;
            Failures := Failures + 1;
         end if;
      end loop;
      for I in 1 .. 8 loop
         Join (Exit_Words (I)'Access);
      end loop;
   end loop;
   Check (Short_Lived = 320, "320 short-lived threads ran and were joined");

   --  Test 2b: CuBit.Atomics, CuBit.Futex_Locks (Try_Lock, Timed_Lock,
   --  Condvar, Bounded_Queue) across CuBit.Threads.Start_Managed workers.
   declare
      package FL renames CuBit.Futex_Locks;
      package DL renames CuBit.Deadlines;
      package DC renames CuBit.Deadlines.Clock;

      package U64_Queues is new FL.Bounded_Queue
        (Element => Unsigned_64, Capacity => 4);

      A32        : aliased Unsigned_32 := 10;
      A64        : aliased Unsigned_64 := 100;
      Exp32      : Unsigned_32;
      Exp64      : Unsigned_64;
      M          : FL.Mutex;
      CV         : FL.Condvar;
      Q          : U64_Queues.Queue;
      Acq        : Boolean;
      Wok        : Boolean;
      Ready_Flag : aliased Unsigned_32 := 0;
      Go_Flag    : aliased Unsigned_32 := 0;
      Wake_Count : aliased Unsigned_32 := 0;
      Prod_Sum   : aliased Unsigned_64 := 0;
      Cons_Sum   : aliased Unsigned_64 := 0;

      procedure Timed_Lock_Helper (Arg : Unsigned_64) is
         pragma Unreferenced (Arg);
      begin
         Ignore := CuBit.Waits.Sleep_For (15);
         FL.Unlock (M);
      end Timed_Lock_Helper;

      procedure Signal_Worker (Arg : Unsigned_64) is
         pragma Unreferenced (Arg);
      begin
         Ignore := CuBit.Waits.Sleep_For (10);
         FL.Lock (M);
         CuBit.Atomics.Store_32 (Ready_Flag'Address, 1, CuBit.Atomics.Release);
         FL.Signal (CV);
         FL.Unlock (M);
      end Signal_Worker;

      procedure Broadcast_Worker (Arg : Unsigned_64) is
         pragma Unreferenced (Arg);
         Ignore_Fetch : Unsigned_32;
         pragma Unreferenced (Ignore_Fetch);
      begin
         FL.Lock (M);
         while CuBit.Atomics.Load_32 (Go_Flag'Address, CuBit.Atomics.Acquire) = 0 loop
            FL.Wait (CV, M);
         end loop;
         Ignore_Fetch := CuBit.Atomics.Fetch_Add_32
           (Wake_Count'Address, 1, CuBit.Atomics.Acq_Rel);
         FL.Unlock (M);
      end Broadcast_Worker;

      procedure Producer_Worker (Arg : Unsigned_64) is
         Base   : constant Unsigned_64 := Arg * 1_000;
         Local  : Unsigned_64 := 0;
         Ignore_Add : Unsigned_64;
         pragma Unreferenced (Ignore_Add);
      begin
         for I in Unsigned_64 range 1 .. 150 loop
            U64_Queues.Push (Q, Base + I);
            Local := Local + Base + I;
         end loop;
         Ignore_Add := CuBit.Atomics.Fetch_Add_64
           (Prod_Sum'Address, Local, CuBit.Atomics.Acq_Rel);
      end Producer_Worker;

      procedure Consumer_Worker (Arg : Unsigned_64) is
         pragma Unreferenced (Arg);
         Item       : Unsigned_64;
         Local      : Unsigned_64 := 0;
         Ignore_Add : Unsigned_64;
         pragma Unreferenced (Ignore_Add);
      begin
         for I in 1 .. 150 loop
            U64_Queues.Pop (Q, Item);
            Local := Local + Item;
         end loop;
         Ignore_Add := CuBit.Atomics.Fetch_Add_64
           (Cons_Sum'Address, Local, CuBit.Atomics.Acq_Rel);
      end Consumer_Worker;

      H1, H2, H3, H4 : CuBit.Threads.Thread_Handle := CuBit.Threads.No_Thread;
      S1, S2, S3, S4 : Boolean := False;
      Exited         : Boolean := False;
      Pop_Val        : Unsigned_64 := 0;
      Pushed, Popped : Boolean;
      Seq_OK         : Boolean;
   begin
      --  Atomics 32-bit and 64-bit
      CuBit.Atomics.Store_32 (A32'Address, 20, CuBit.Atomics.Release);
      Exp32 := 15;
      Check (CuBit.Atomics.Load_32 (A32'Address, CuBit.Atomics.Acquire) = 20
             and then not CuBit.Atomics.Compare_Exchange_32 (A32'Address, Exp32, 30)
             and then Exp32 = 20
             and then CuBit.Atomics.Compare_Exchange_32 (A32'Address, Exp32, 30)
             and then CuBit.Atomics.Fetch_Add_32 (A32'Address, 5) = 30
             and then CuBit.Atomics.Exchange_32 (A32'Address, 40) = 35
             and then CuBit.Atomics.Load_32 (A32'Address) = 40,
             "CuBit.Atomics 32-bit ops");

      CuBit.Atomics.Store_64 (A64'Address, 200, CuBit.Atomics.Release);
      Exp64 := 150;
      Check (CuBit.Atomics.Load_64 (A64'Address, CuBit.Atomics.Acquire) = 200
             and then not CuBit.Atomics.Compare_Exchange_64 (A64'Address, Exp64, 300)
             and then Exp64 = 200
             and then CuBit.Atomics.Compare_Exchange_64 (A64'Address, Exp64, 300)
             and then CuBit.Atomics.Fetch_Add_64 (A64'Address, 50) = 300
             and then CuBit.Atomics.Exchange_64 (A64'Address, 400) = 350
             and then CuBit.Atomics.Load_64 (A64'Address) = 400,
             "CuBit.Atomics 64-bit ops");
      CuBit.Atomics.Fence (CuBit.Atomics.Seq_Cst);

      --  Try_Lock and Timed_Lock
      FL.Try_Lock (M, Acq);
      Check (Acq, "Mutex.Try_Lock acquires unlocked mutex");
      FL.Try_Lock (M, Acq);
      Check (not Acq, "Mutex.Try_Lock fails on locked mutex");
      FL.Timed_Lock (M, DC.After (15), Acq);
      Check (not Acq, "Mutex.Timed_Lock times out while held");

      CuBit.Threads.Start_Managed (Timed_Lock_Helper'Unrestricted_Access, 0, H1, S1);
      Check (S1, "Timed_Lock helper thread started");
      if S1 then
         FL.Timed_Lock (M, DC.After (2_000), Acq);
         Check (Acq, "Mutex.Timed_Lock acquires once holder unlocks");
         if Acq then
            FL.Unlock (M);
         end if;
         CuBit.Threads.Join (H1, DL.Forever, Exited);
         Check (Exited, "Timed_Lock helper joined");
      else
         FL.Unlock (M);
      end if;

      --  Condvar Timed_Wait timeout must always re-acquire M
      FL.Lock (M);
      FL.Timed_Wait (CV, M, DC.After (15), Wok);
      FL.Try_Lock (M, Acq);
      Check (not Wok and then not Acq, "Condvar.Timed_Wait times out holding mutex");
      FL.Unlock (M);

      --  Condvar Signal wakeup
      CuBit.Atomics.Store_32 (Ready_Flag'Address, 0, CuBit.Atomics.Release);
      CuBit.Threads.Start_Managed (Signal_Worker'Unrestricted_Access, 0, H1, S1);
      Check (S1, "Condvar Signal worker started");
      if S1 then
         FL.Lock (M);
         while CuBit.Atomics.Load_32 (Ready_Flag'Address, CuBit.Atomics.Acquire) = 0 loop
            FL.Timed_Wait (CV, M, DC.After (2_000), Wok);
            exit when not Wok;
         end loop;
         FL.Unlock (M);
         CuBit.Threads.Join (H1, DL.Forever, Exited);
         Check (Exited and then CuBit.Atomics.Load_32 (Ready_Flag'Address) = 1,
                "Condvar.Signal wakes waiter");
      end if;

      --  Condvar Broadcast wakeup
      CuBit.Atomics.Store_32 (Go_Flag'Address, 0, CuBit.Atomics.Release);
      CuBit.Atomics.Store_32 (Wake_Count'Address, 0, CuBit.Atomics.Release);
      CuBit.Threads.Start_Managed (Broadcast_Worker'Unrestricted_Access, 0, H1, S1);
      CuBit.Threads.Start_Managed (Broadcast_Worker'Unrestricted_Access, 0, H2, S2);
      CuBit.Threads.Start_Managed (Broadcast_Worker'Unrestricted_Access, 0, H3, S3);
      CuBit.Threads.Start_Managed (Broadcast_Worker'Unrestricted_Access, 0, H4, S4);
      if S1 and S2 and S3 and S4 then
         Ignore := CuBit.Waits.Sleep_For (10);
         FL.Lock (M);
         CuBit.Atomics.Store_32 (Go_Flag'Address, 1, CuBit.Atomics.Release);
         FL.Broadcast (CV);
         FL.Unlock (M);
         CuBit.Threads.Join (H1, DL.Forever, Exited);
         CuBit.Threads.Join (H2, DL.Forever, Exited);
         CuBit.Threads.Join (H3, DL.Forever, Exited);
         CuBit.Threads.Join (H4, DL.Forever, Exited);
         Check (CuBit.Atomics.Load_32 (Wake_Count'Address) = 4,
                "Condvar.Broadcast wakes all waiters");
      else
         Check (False, "Condvar.Broadcast workers started");
      end if;

      --  Bounded_Queue single-thread semantics
      Seq_OK := True;
      for I in Unsigned_64 range 1 .. 4 loop
         U64_Queues.Try_Push (Q, I, Pushed);
         Seq_OK := Seq_OK and Pushed;
      end loop;
      U64_Queues.Try_Push (Q, 5, Pushed);
      Seq_OK := Seq_OK and (not Pushed) and U64_Queues.Is_Full (Q)
                and (U64_Queues.Count (Q) = 4);
      U64_Queues.Timed_Push (Q, 5, DC.After (10), Pushed);
      Seq_OK := Seq_OK and (not Pushed);
      for I in Unsigned_64 range 1 .. 4 loop
         U64_Queues.Try_Pop (Q, Pop_Val, Popped);
         Seq_OK := Seq_OK and Popped and (Pop_Val = I);
      end loop;
      U64_Queues.Try_Pop (Q, Pop_Val, Popped);
      Seq_OK := Seq_OK and (not Popped) and (U64_Queues.Count (Q) = 0);
      U64_Queues.Timed_Pop (Q, Pop_Val, DC.After (10), Popped);
      Seq_OK := Seq_OK and (not Popped);
      Check (Seq_OK, "Bounded_Queue Try/Timed/Count/Is_Full semantics");

      --  Bounded_Queue multi-producer multi-consumer stress
      CuBit.Threads.Start_Managed (Producer_Worker'Unrestricted_Access, 1, H1, S1);
      CuBit.Threads.Start_Managed (Producer_Worker'Unrestricted_Access, 2, H2, S2);
      CuBit.Threads.Start_Managed (Consumer_Worker'Unrestricted_Access, 1, H3, S3);
      CuBit.Threads.Start_Managed (Consumer_Worker'Unrestricted_Access, 2, H4, S4);
      if S1 and S2 and S3 and S4 then
         CuBit.Threads.Join (H1, DL.Forever, Exited);
         CuBit.Threads.Join (H2, DL.Forever, Exited);
         CuBit.Threads.Join (H3, DL.Forever, Exited);
         CuBit.Threads.Join (H4, DL.Forever, Exited);
         Check (CuBit.Atomics.Load_64 (Prod_Sum'Address) =
                  CuBit.Atomics.Load_64 (Cons_Sum'Address)
                and then CuBit.Atomics.Load_64 (Prod_Sum'Address) > 0
                and then U64_Queues.Count (Q) = 0,
                "Bounded_Queue MPMC exact transfer");
      else
         Check (False, "Bounded_Queue MPMC workers started");
      end if;
   end;

   --  Test 3: the quota. Park threads until creation fails, but first, one
   --  slot short of it, check that a joined thread's slot is free at once:
   --  its exit word is cleared before the reaper has freed it, and a
   --  process must not see THREAD_CREATE refused for a thread it joined.
   Created := 0;
   Gate := 0;
   Parked := 0;
   for I in 1 .. Quota_Probe_Parked loop
      Result := Spawn (Sleeper'Access, Stacks (I), 0, 0, null);
      exit when Result = CREATE_FAILED;
      Created := Created + 1;
   end loop;
   Probe_Refusals := 0;
   for Round in 1 .. Quota_Probe_Rounds loop
      Exit_Words (1) := 1;
      Result := Spawn (Quick'Access, Stacks (Quota_Probe_Stack), 1, 0, Exit_Words (1)'Access);
      if Result = CREATE_FAILED then
         Exit_Words (1) := 0;
         Probe_Refusals := Probe_Refusals + 1;
      end if;
      Join (Exit_Words (1)'Access);
   end loop;
   debugPrint ("futex-check: last-slot creations refused after a join:" &
               Probe_Refusals'Image & LF);
   Check (Created = Quota_Probe_Parked and then Probe_Refusals = 0,
          "a joined thread's quota slot is free at once");
   for I in Quota_Probe_Parked + 1 .. Stacks'Last loop
      Result := Spawn (Sleeper'Access, Stacks (I), 0, 0, null);
      exit when Result = CREATE_FAILED;
      Created := Created + 1;
   end loop;
   debugPrint ("futex-check: parked threads created before refusal:" &
               Created'Image & LF);
   Check (Created = 127, "thread quota is 128 including the main thread");
   Start := Now_Ms;
   while Natural (Parked) < Created and then Now_Ms - Start < 5_000 loop
      Ignore := CuBit.Waits.Sleep_For (1);
   end loop;
   Check (Natural (Parked) = Created, "every parked thread ran");

   --  Release half of them (the wake count is honoured), then let the rest
   --  stay blocked across the process exit.
   Gate := 1;
   Result := Futex_Wake (Gate'Access, 60);
   Check (Result <= 60, "wake count bounds the waiters woken");

   --  Woken threads exit and are reaped, returning quota: two more threads
   --  can then start. They spin on other CPUs while the rest stay blocked.
   for S in 129 .. 130 loop
      Start := Now_Ms;
      loop
         Result := Spawn (Spinner'Access, Stacks (S), 0, 0, null);
         exit when Result /= CREATE_FAILED or else Now_Ms - Start > 5_000;
         Ignore := CuBit.Waits.Sleep_For (5);
      end loop;
      Check (Result /= CREATE_FAILED, "exited threads reaped and quota returned");
   end loop;

   if Failures = 0 then
      debugPrint ("TEST: PASS futex" & LF);
   else
      debugPrint ("TEST: FAIL futex" & LF);
   end if;
   --  The process ends with threads blocked and running.
   debugPrint ("futex-check: exiting with live threads" & LF);
   Ignore := syscall (SYSCALL_EXIT);
end Main;
