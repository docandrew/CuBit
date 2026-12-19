------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Kernel thread regression checks (docs/threads.md). Run as two instances
--  on one CPU so that every context switch hands the CPU to the other.
--
--  Per-thread CPU state: each instance writes its own FS base (thread-local
--  storage) and GS base with WRFSBASE/WRGSBASE, then forces hundreds of
--  context switches. Its FS base must survive every switch unchanged, and
--  its user GS base must read as zero afterwards (user GS is unsupported and
--  cleared on dispatch), so neither can carry the other instance's value.
--  The FS base is this thread's thread pointer (its secondary stack is
--  found through it, CuBit.Thread_Areas): it is restored before anything
--  uses that again.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Atomics;
with CuBit.Console_Route;
with CuBit.Deadlines;
with CuBit.Deadlines.Clock;
with CuBit.Process_Calls;
with CuBit.Threads;
with CuBit.Waits;
with Interfaces; use Interfaces;
with System.Machine_Code; use System.Machine_Code;
with CuBit.Messages; use CuBit.Messages;

procedure Main is
   use ASCII;

   Rounds : constant := 400;

   Failures : Natural := 0;
   Ignore : Unsigned_64;

   function Read_FS return Unsigned_64 is
      Value : Unsigned_64;
   begin
      Asm ("rdfsbase %0", Outputs => Unsigned_64'Asm_Output ("=r", Value),
           Volatile => True);
      return Value;
   end Read_FS;

   function Read_GS return Unsigned_64 is
      Value : Unsigned_64;
   begin
      Asm ("rdgsbase %0", Outputs => Unsigned_64'Asm_Output ("=r", Value),
           Volatile => True);
      return Value;
   end Read_GS;

   procedure Write_FS (Value : Unsigned_64) is
   begin
      Asm ("wrfsbase %0", Inputs => Unsigned_64'Asm_Input ("r", Value),
           Volatile => True);
   end Write_FS;

   procedure Write_GS (Value : Unsigned_64) is
   begin
      Asm ("wrgsbase %0", Inputs => Unsigned_64'Asm_Input ("r", Value),
           Volatile => True);
   end Write_GS;

   procedure Check (Condition : Boolean; Name : String) is
   begin
      if Condition then
         debugPrint ("thread-check: " & Name & " PASS" & LF);
      else
         Failures := Failures + 1;
         debugPrint ("thread-check: " & Name & " FAIL" & LF);
      end if;
   end Check;

   PID : constant Unsigned_64 := Own_Process_Word;
   --  Canonical, distinct per instance; FS is never dereferenced while it
   --  holds this value (nothing in the loop uses the secondary stack).
   Thread_Pointer : constant Unsigned_64 := Read_FS;
   FS_Value : constant Unsigned_64 := 16#0000_5A5A_0000_0000# + PID * 16#1000#;
   GS_Value : constant Unsigned_64 := 16#0000_3C3C_0000_0000# + PID * 16#1000#;
   FS_Kept, GS_Cleared : Boolean := True;
begin
   --  ABI-002: debug text into its logstore ring, never the kernel console.
   CuBit.Console_Route.Route_Named ("logstore");
   debugPrint ("thread-check: starting" & LF);

   Write_FS (FS_Value);
   for Round in 1 .. Rounds loop
      Write_GS (GS_Value);
      --  Sleeping blocks this process; the other instance runs meanwhile.
      Ignore := CuBit.Waits.Sleep_For (1);
      if Read_FS /= FS_Value then
         FS_Kept := False;
      end if;
      if Read_GS /= 0 then
         GS_Cleared := False;
      end if;
   end loop;
   Write_FS (Thread_Pointer);
   Check (FS_Kept, "fs base survives context switches");
   Check (GS_Cleared, "user gs base cleared across context switches");

   --  CuBit.Threads (Start_Managed, Join, Detach, >16 threads, exception
   --  isolation) and System.Tasking.Protected_Objects checks.
   declare
      package DL renames CuBit.Deadlines;
      package DC renames CuBit.Deadlines.Clock;

      Batch_Size : constant := 24;
      Slow_Done  : aliased Unsigned_32 := 0;
      Batch_Sum  : aliased Unsigned_32 := 0;
      Detach_Sum : aliased Unsigned_32 := 0;
      After_Ex   : aliased Unsigned_32 := 0;

      procedure Slow_Worker (Arg : Unsigned_64) is
         pragma Unreferenced (Arg);
      begin
         Ignore := CuBit.Waits.Sleep_For (40);
         CuBit.Atomics.Store_32 (Slow_Done'Address, 1, CuBit.Atomics.Release);
      end Slow_Worker;

      procedure Count_Worker (Arg : Unsigned_64) is
         pragma Unreferenced (Arg);
         Old : Unsigned_32;
         pragma Unreferenced (Old);
      begin
         Old := CuBit.Atomics.Fetch_Add_32
           (Batch_Sum'Address, 1, CuBit.Atomics.Acq_Rel);
      end Count_Worker;

      procedure Detach_Worker (Arg : Unsigned_64) is
         pragma Unreferenced (Arg);
         Old : Unsigned_32;
         pragma Unreferenced (Old);
      begin
         Old := CuBit.Atomics.Fetch_Add_32
           (Detach_Sum'Address, 1, CuBit.Atomics.Acq_Rel);
      end Detach_Worker;

      procedure Fault_Worker (Arg : Unsigned_64) is
      begin
         if Arg = 1 then
            raise Program_Error with "intentional isolated worker exception";
         end if;
         CuBit.Atomics.Store_32 (After_Ex'Address, 1, CuBit.Atomics.Release);
      end Fault_Worker;

      use type CuBit.Threads.Thread_Handle;
      H_Slow        : CuBit.Threads.Thread_Handle := CuBit.Threads.No_Thread;
      Handles       : array (1 .. Batch_Size) of CuBit.Threads.Thread_Handle :=
        [others => CuBit.Threads.No_Thread];
      Started       : Boolean;
      Exited        : Boolean;
      All_Started   : Boolean;
      All_Joined    : Boolean;
      Wait_Start    : Unsigned_64;
   begin
      --  Timed Join + Forever Join
      CuBit.Threads.Start_Managed
        (Slow_Worker'Unrestricted_Access, 0, H_Slow, Started);
      Check (Started, "Start_Managed slow worker started");
      if Started then
         CuBit.Threads.Join (H_Slow, DC.After (5), Exited);
         Check (not Exited and then H_Slow /= CuBit.Threads.No_Thread,
                "timed Join expires while thread runs");
         CuBit.Threads.Join (H_Slow, DL.Forever, Exited);
         Check (Exited
                and then H_Slow = CuBit.Threads.No_Thread
                and then CuBit.Atomics.Load_32
                           (Slow_Done'Address, CuBit.Atomics.Acquire) = 1,
                "forever Join completes and clears handle");
      end if;

      --  Concurrent Start_Managed > 16 threads (verifies raised Maximum_Threads)
      All_Started := True;
      for I in Handles'Range loop
         CuBit.Threads.Start_Managed
           (Count_Worker'Unrestricted_Access, Unsigned_64 (I), Handles (I), Started);
         All_Started := All_Started and Started;
      end loop;
      All_Joined := True;
      for I in Handles'Range loop
         if Handles (I) /= CuBit.Threads.No_Thread then
            CuBit.Threads.Join (Handles (I), DL.Forever, Exited);
            All_Joined := All_Joined and Exited;
         end if;
      end loop;
      Check (All_Started and then All_Joined
             and then CuBit.Atomics.Load_32
                        (Batch_Sum'Address, CuBit.Atomics.Acquire) = Batch_Size,
             "24 concurrent Start_Managed threads ran and joined");

      --  Detach + lazy reclamation across two waves of 24 threads
      All_Started := True;
      for I in Handles'Range loop
         CuBit.Threads.Start_Managed
           (Detach_Worker'Unrestricted_Access, Unsigned_64 (I), Handles (I), Started);
         All_Started := All_Started and Started;
         if Started then
            CuBit.Threads.Detach (Handles (I));
         end if;
      end loop;
      Wait_Start := 0;
      while CuBit.Atomics.Load_32 (Detach_Sum'Address, CuBit.Atomics.Acquire) < Batch_Size
        and then Wait_Start < 2_000
      loop
         Ignore := CuBit.Waits.Sleep_For (1);
         Wait_Start := Wait_Start + 1;
      end loop;
      --  Second wave reuses lazily reclaimed detached slots (allow exiting
      --  Wave-1 threads a brief window to finish Exit_Thread and clear Exit_Words).
      for I in Handles'Range loop
         Started := False;
         for Attempt in 1 .. 500 loop
            CuBit.Threads.Start_Managed
              (Detach_Worker'Unrestricted_Access, Unsigned_64 (I), Handles (I), Started);
            exit when Started;
            Ignore := CuBit.Waits.Sleep_For (1);
         end loop;
         All_Started := All_Started and Started;
      end loop;
      All_Joined := True;
      for I in Handles'Range loop
         if Handles (I) /= CuBit.Threads.No_Thread then
            CuBit.Threads.Join (Handles (I), DL.Forever, Exited);
            All_Joined := All_Joined and Exited;
         end if;
      end loop;
      Check (All_Started and then All_Joined
             and then CuBit.Atomics.Load_32
                        (Detach_Sum'Address, CuBit.Atomics.Acquire) = 2 * Batch_Size,
             "Detached thread slots lazily reclaimed across waves");

      --  Worker exception isolation (Isolate_Exceptions => True)
      CuBit.Threads.Start_Managed
        (Fault_Worker'Unrestricted_Access, 1, H_Slow, Started,
         Isolate_Exceptions => True);
      Check (Started, "isolated exception worker started");
      if Started then
         CuBit.Threads.Join (H_Slow, DL.Forever, Exited);
         Check (Exited
                and then CuBit.Atomics.Load_32
                           (After_Ex'Address, CuBit.Atomics.Acquire) = 0,
                "isolated worker exception exits only worker thread");
      end if;

      --  Protected object multi-thread contention + RM 9.5.1 nested lock
      declare
         protected Protected_Counter is
            procedure Increment;
            procedure Trigger_Nested;
            function Value return Natural;
         private
            Count : Natural := 0;
         end Protected_Counter;

         procedure External_Increment is
         begin
            Protected_Counter.Increment;
         end External_Increment;

         protected body Protected_Counter is
            procedure Increment is
            begin
               Count := Count + 1;
            end Increment;

            procedure Trigger_Nested is
            begin
               External_Increment;
            end Trigger_Nested;

            function Value return Natural is (Count);
         end Protected_Counter;

         procedure PO_Worker (Arg : Interfaces.Unsigned_64) is
            pragma Unreferenced (Arg);
         begin
            for I in 1 .. 500 loop
               Protected_Counter.Increment;
            end loop;
         end PO_Worker;

         PO_Handles    : array (1 .. 4) of CuBit.Threads.Thread_Handle :=
           [others => CuBit.Threads.No_Thread];
         Nested_Caught : Boolean := False;
      begin
         All_Started := True;
         for I in PO_Handles'Range loop
            CuBit.Threads.Start_Managed
              (PO_Worker'Unrestricted_Access, Interfaces.Unsigned_64 (I),
               PO_Handles (I), Started);
            All_Started := All_Started and Started;
         end loop;
         All_Joined := True;
         for I in PO_Handles'Range loop
            if PO_Handles (I) /= CuBit.Threads.No_Thread then
               CuBit.Threads.Join (PO_Handles (I), DL.Forever, Exited);
               All_Joined := All_Joined and Exited;
            end if;
         end loop;
         Check (All_Started and then All_Joined
                and then Protected_Counter.Value = 2_000,
                "protected object serializes concurrent threads");

         begin
            Protected_Counter.Trigger_Nested;
         exception
            when Program_Error =>
               Nested_Caught := True;
         end;
         Check (Nested_Caught,
                "protected object preserves RM 9.5.1 nested Program_Error");
      end;
   end;

   if Failures = 0 then
      debugPrint ("TEST: PASS thread-cpu-state" & LF);
   else
      debugPrint ("TEST: FAIL thread-cpu-state" & LF);
   end if;
   CuBit.Process_Calls.Exit_Process;
end Main;
