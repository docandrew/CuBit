-------------------------------------------------------------------------------
--  CuBit models.svc — Native Multicore CuBit.Threads Parallel Worker Pool
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
-------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Atomics;
with CuBit.Barriers;
with CuBit.Deadlines;
with CuBit.Futex_Locks;
with CuBit.System_Facts;
with CuBit.Threads;

package body Cubit_MatVec_Pool is

   type Pad_15 is array (1 .. 15) of Unsigned_32;
   type Cache_Line_Atomic is record
      Val : aliased Unsigned_32 := 0;
      Pad : Pad_15              := [others => 0];
   end record with Alignment => 64;

   N_Threads   : Positive := 1;
   Initialized : Boolean  := False;
   In_Burst    : aliased Unsigned_32 := 0;
   Sleeping    : aliased Unsigned_32 := 0;
   Use_Generic : Boolean  := False;
   Cur_Job     : TC.Parallel_Job;
   Cur_Ctx     : System.Address := System.Null_Address;
   Cur_Fn      : I2.Worker_Slice_Proc := null;
   Epoch_CL    : Cache_Line_Atomic;
   Done        : array (1 .. Max_Threads - 1) of Cache_Line_Atomic;
   Wake_Event  : CuBit.Futex_Locks.Event;

   --  During an active generation burst, spin with Pause long enough to bridge
   --  RMSNorm / RoPE / residual steps (~1-2 ms) without dropping into futex
   --  sleep, avoiding ~120 kernel wake syscalls per generated token.
   Burst_Spin_Iters : constant := 250_000;

   procedure Worker_Main (Arg : Unsigned_64) is
      Id         : constant Positive := Positive (Arg);
      Last_Epoch : Unsigned_32 := 0;
      Cur_Epoch  : Unsigned_32;
      Seen_Wake  : Unsigned_32;
      Ignore_W   : Boolean;
      Ignore_Add : Unsigned_32;
      pragma Unreferenced (Ignore_W, Ignore_Add);
   begin
      loop
         --  Fast path: Acquire-load epoch with Pause during active burst.
         Cur_Epoch := CuBit.Atomics.Load_Acquire_32 (Epoch_CL.Val'Address);
         if Cur_Epoch = Last_Epoch
           and then CuBit.Atomics.Load_32 (In_Burst'Address, CuBit.Atomics.Relaxed) /= 0
         then
            for Spin in 1 .. Burst_Spin_Iters loop
               CuBit.Barriers.Pause;
               Cur_Epoch := CuBit.Atomics.Load_Acquire_32 (Epoch_CL.Val'Address);
               exit when Cur_Epoch /= Last_Epoch
                 or else CuBit.Atomics.Load_32 (In_Burst'Address, CuBit.Atomics.Relaxed) = 0;
            end loop;
         end if;

         --  Idle path: announce sleeping, re-check epoch, park at 0% CPU.
         while Cur_Epoch = Last_Epoch loop
            Seen_Wake := CuBit.Futex_Locks.Current (Wake_Event);
            Ignore_Add := CuBit.Atomics.Fetch_Add_32 (Sleeping'Address, 1, CuBit.Atomics.Seq_Cst);
            Cur_Epoch := CuBit.Atomics.Load_Acquire_32 (Epoch_CL.Val'Address);
            if Cur_Epoch /= Last_Epoch then
               Ignore_Add := CuBit.Atomics.Fetch_Add_32
                 (Sleeping'Address, Unsigned_32'Last, CuBit.Atomics.Seq_Cst);
               exit;
            end if;
            Ignore_W := CuBit.Futex_Locks.Wait
              (Wake_Event, Seen_Wake, CuBit.Deadlines.Forever);
            Ignore_Add := CuBit.Atomics.Fetch_Add_32
              (Sleeping'Address, Unsigned_32'Last, CuBit.Atomics.Seq_Cst);
            Cur_Epoch := CuBit.Atomics.Load_Acquire_32 (Epoch_CL.Val'Address);
         end loop;

         if Use_Generic then
            Cur_Fn (Cur_Ctx, Id, N_Threads);
         else
            TC.Execute_Job_Slice (Cur_Job, Id, N_Threads);
         end if;

         Last_Epoch := Cur_Epoch;
         CuBit.Atomics.Store_Release_32 (Done (Id).Val'Address, Cur_Epoch);
      end loop;
   end Worker_Main;

   procedure Init (Total_Threads : Natural := 0) is
      Desired : Positive;
      Target  : Positive;
      Started : Boolean;
      Count   : Positive := 1;
   begin
      if Initialized then
         return;
      end if;
      Initialized := True;

      if Total_Threads > 0 then
         Desired := Total_Threads;
      else
         declare
            CPUs : constant Unsigned_64 := CuBit.System_Facts.Processor_Count;
         begin
            if CPUs >= 1 and then CPUs <= Unsigned_64 (Max_Threads) then
               Desired := Positive (CPUs);
            elsif CPUs > Unsigned_64 (Max_Threads) then
               Desired := Max_Threads;
            else
               Desired := 4;
            end if;
         end;
      end if;

      Target := Positive'Min (Desired, Max_Threads);
      for W in 1 .. Target - 1 loop
         CuBit.Threads.Start (Worker_Main'Access, Unsigned_64 (W), Started);
         if Started then
            Count := Count + 1;
         else
            exit;
         end if;
      end loop;
      N_Threads := Count;
   end Init;

   function Thread_Count return Positive is (N_Threads);

   procedure Begin_Burst is
   begin
      CuBit.Atomics.Store_32 (In_Burst'Address, 1, CuBit.Atomics.Release);
   end Begin_Burst;

   procedure End_Burst is
   begin
      CuBit.Atomics.Store_32 (In_Burst'Address, 0, CuBit.Atomics.Release);
   end End_Burst;

   procedure Dispatch (Job : TC.Parallel_Job) is
   begin
      if N_Threads = 1 then
         TC.Execute_Job_Slice (Job, 0, 1);
         return;
      end if;

      declare
         Next_Ep : constant Unsigned_32 :=
           CuBit.Atomics.Load_32 (Epoch_CL.Val'Address, CuBit.Atomics.Relaxed) + 1;
      begin
         Use_Generic := False;
         Cur_Job     := Job;
         --  Release-publish Cur_Job & Next_Ep, then wake futex ONLY if any
         --  worker actually parked (zero syscalls during active bursts!).
         CuBit.Atomics.Store_Release_32 (Epoch_CL.Val'Address, Next_Ep);
         CuBit.Atomics.Fence (CuBit.Atomics.Seq_Cst);
         if CuBit.Atomics.Load_32 (Sleeping'Address, CuBit.Atomics.Acquire) /= 0 then
            CuBit.Futex_Locks.Signal (Wake_Event);
         end if;

         TC.Execute_Job_Slice (Job, 0, N_Threads);

         for W in 1 .. N_Threads - 1 loop
            while CuBit.Atomics.Load_Acquire_32 (Done (W).Val'Address) /= Next_Ep loop
               CuBit.Barriers.Pause;
            end loop;
         end loop;
      end;
   end Dispatch;

   procedure Run_Parallel
     (Ctx : System.Address;
      Fn  : I2.Worker_Slice_Proc)
   is
   begin
      if N_Threads = 1 then
         Fn (Ctx, 0, 1);
         return;
      end if;

      declare
         Next_Ep : constant Unsigned_32 :=
           CuBit.Atomics.Load_32 (Epoch_CL.Val'Address, CuBit.Atomics.Relaxed) + 1;
      begin
         Use_Generic := True;
         Cur_Ctx     := Ctx;
         Cur_Fn      := Fn;
         CuBit.Atomics.Store_Release_32 (Epoch_CL.Val'Address, Next_Ep);
         CuBit.Atomics.Fence (CuBit.Atomics.Seq_Cst);
         if CuBit.Atomics.Load_32 (Sleeping'Address, CuBit.Atomics.Acquire) /= 0 then
            CuBit.Futex_Locks.Signal (Wake_Event);
         end if;

         Fn (Ctx, 0, N_Threads);

         for W in 1 .. N_Threads - 1 loop
            while CuBit.Atomics.Load_Acquire_32 (Done (W).Val'Address) /= Next_Ep loop
               CuBit.Barriers.Pause;
            end loop;
         end loop;
      end;
   end Run_Parallel;

end Cubit_MatVec_Pool;
