-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Live hot-swap syscall-entry barrier and Interrupt_Windows drain
-- (docs/hot-swap-kernel.md §3.3).
--
-- @description
-- Before capturing live kernel state for cutover, all user threads must either
-- be preempted in Ring 3 (full user register file in interruptFrame) or parked
-- at one of the 7 stackless blocking continuation points (READY/SUSPENDED/
-- SENDING/WAITINGFORREPLY/RECEIVING/FUTEXWAITING/SLEEPING). No thread other
-- than the hot-swap commit caller may hold arbitrary Ring-0 stack frames from
-- an Interrupt_Windows preemption or an active non-blocking syscall.
--
-- Hot-path cost: one atomic load of Barrier_Active and two non-contended
-- per-thread stores (In_Syscall (caller) := True / False).
-------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Process;

package Hotswap_Quiesce with SPARK_Mode => Off is

   -- Fast-path check at syscallHandler entry (IF = 0, no locks held).
   function Barrier_Active return Boolean with Inline;

   -- Called at syscallHandler entry when Barrier_Active is True.
   -- If Caller is NOT the active hot-swap commit thread, rewinds Caller's
   -- saved user RIP by 2 bytes (back onto the 0F 05 SYSCALL opcode) and yields
   -- so Caller sits READY with zero Ring-0 syscall state, returning True.
   -- If Caller IS the commit thread (or barrier dropped), returns False.
   function Rewind_If_Barred
     (Caller      : Process.ThreadID;
      Syscall_Num : Unsigned_64) return Boolean;

   -- Per-thread non-blocking syscall tracking (only Caller writes its slot).
   procedure Enter_Syscall (Caller : Process.ThreadID) with Inline;
   procedure Leave_Syscall (Caller : Process.ThreadID) with Inline;

   -- Raise the syscall-entry barrier and drain all other threads that are
   -- READY or RUNNING with In_Syscall = True (e.g., preempted inside
   -- Interrupt_Windows.Open or completing a non-blocking syscall).
   -- Returns Drained = True when every other thread is either in Ring 3
   -- (READY with In_Syscall = False) or parked in a blocking wait state.
   -- On timeout, lowers the barrier and returns Drained = False.
   procedure Begin_Quiesce
     (Commit_Caller : Process.ThreadID;
      Timeout_Ms    : Unsigned_64 := 50;
      Drained       : out Boolean);

   -- Lower the syscall-entry barrier (used on Layer-1 abort-back or error).
   procedure End_Quiesce;

   -- Re-check after all APs are parked that no other thread is in-syscall,
   -- mid-MEETING, or a runnable non-idle kernel thread (e.g. Reaper).
   function Any_Other_Active_Syscall (Commit_Caller : Process.ThreadID) return Boolean;

end Hotswap_Quiesce;
