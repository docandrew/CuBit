-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- Live hot-swap syscall-entry barrier and Interrupt_Windows drain.
-------------------------------------------------------------------------------
pragma Ada_2022;
with System.Machine_Code;
with System.Storage_Elements; use System.Storage_Elements;
with Time;
with x86;

package body Hotswap_Quiesce with SPARK_Mode => Off is
   use type Process.ThreadID;
   use type Process.ProcessState;
   use type Process.ProcessMode;

   Barrier_Flag : Boolean := False with Atomic;
   Commit_TID   : Process.ThreadID := Process.NO_THREAD with Atomic;

   type Thread_Flags is array (Process.ThreadID) of Boolean with Atomic_Components;
   In_Syscall : Thread_Flags := [others => False];

   function Barrier_Active return Boolean is (Barrier_Flag);

   procedure Enter_Syscall (Caller : Process.ThreadID) is
   begin
      In_Syscall (Caller) := True;
   end Enter_Syscall;

   procedure Leave_Syscall (Caller : Process.ThreadID) is
   begin
      In_Syscall (Caller) := False;
   end Leave_Syscall;

   function Rewind_If_Barred
     (Caller      : Process.ThreadID;
      Syscall_Num : Unsigned_64) return Boolean
   is
   begin
      if not Barrier_Flag or else Caller = Commit_TID then
         return False;
      end if;

      -- Rewind user RIP by 2 bytes (size of x86-64 SYSCALL opcode 0F 05) so
      -- whether this thread resumes in Kernel B via interruptReturn or returns
      -- to user mode after a Layer-1 abort-back in Kernel A, it cleanly
      -- re-executes SYSCALL with its original RAX and argument registers.
      Process.threadtab (Caller).kernelStack.interruptFrame.rip :=
        Process.threadtab (Caller).kernelStack.interruptFrame.rip - 2;
      Process.threadtab (Caller).kernelStack.interruptFrame.rax := Syscall_Num;

      -- Yield with In_Syscall (Caller) = False so Caller stays READY with
      -- clean Ring-3 restart state while Commit_TID drains and cuts over.
      Process.yield;
      return True;
   end Rewind_If_Barred;

   function Any_Other_Active_Syscall (Commit_Caller : Process.ThreadID) return Boolean is
      High : constant Process.ThreadID :=
        Process.ThreadID (Process.Thread_Table.High_Water);
   begin
      for T in Process.ThreadID range 1 .. High loop
         if T /= Commit_Caller
           and then Process.Thread_Table.Present (Natural (T))
         then
            declare
               Thr : Process.Thread_Table.Element_Ref renames Process.threadtab (T);
            begin
               if Thr.state = Process.MEETING then
                  return True;
               elsif Thr.mode = Process.USER
                 and then In_Syscall (T)
                 and then Thr.state in Process.READY | Process.RUNNING
               then
                  return True;
               elsif Thr.mode = Process.KERNEL
                 and then not Thr.idle
                 and then Thr.state in Process.READY | Process.RUNNING
               then
                  return True;
               end if;
            end;
         end if;
      end loop;
      return False;
   end Any_Other_Active_Syscall;

   procedure Begin_Quiesce
     (Commit_Caller : Process.ThreadID;
      Timeout_Ms    : Unsigned_64 := 50;
      Drained       : out Boolean)
   is
      Deadline_TSC : constant Unsigned_64 :=
        x86.rdtsc + Timeout_Ms * Unsigned_64 (Time.tscPerDuration) * 1000;
   begin
      Drained := False;
      Commit_TID := Commit_Caller;
      Barrier_Flag := True;

      while Any_Other_Active_Syscall (Commit_Caller) loop
         if x86.rdtsc >= Deadline_TSC then
            Barrier_Flag := False;
            Commit_TID := Process.NO_THREAD;
            return;
         end if;
         -- Yield CPU so any thread preempted in Interrupt_Windows.Open can
         -- finish its syscall and return to Ring 3 (or hit the barrier).
         Process.yield;
         System.Machine_Code.Asm ("pause", Volatile => True);
      end loop;

      Drained := True;
   end Begin_Quiesce;

   procedure End_Quiesce is
   begin
      Barrier_Flag := False;
      Commit_TID := Process.NO_THREAD;
   end End_Quiesce;

end Hotswap_Quiesce;
