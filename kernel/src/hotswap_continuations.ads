-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Stackless thread continuation stubs for live kernel hot-swap resume
-- (docs/hot-swap-kernel.md §3.4).
--
-- @description
-- Every quiesced user thread in Kernel A has its complete Ring-3 register file
-- (including original syscall arguments in rdi/rsi/rdx/r10/r8/r9/r12) at the
-- top of its kernel stack (thr.kernelStack.interruptFrame). On hot-swap
-- rehydration in Kernel B, each live user thread's SavedState context is wired
-- to one of these 6 continuation stubs (or Process.start for unstarted
-- SUSPENDED threads), with thr.kernelStack.returnAddress = interruptReturn.
--
-- When Kernel B's scheduler dispatches the thread, asm_switch_to returns into
-- the stub with Process.lock held and IF=0. The stub completes any post-wait
-- cleanup, stores the syscall return value into interruptFrame, and returns
-- directly into interruptReturn (IRETQ to Ring 3).
-------------------------------------------------------------------------------
pragma Ada_2022;
with System;
with Process;

package Hotswap_Continuations with SPARK_Mode => Off is

   -- Wire Thr.kernelStack.context, returnAddress, and Thr.context for live
   -- resumption in Kernel B based on Thr.state / Thr.waitActivityOnly.
   procedure Wire_User_Thread (Thr : in out Process.Thread);

   -- Entry points wired into SavedState.rip (called via asm_switch_to ret).
   procedure Resume_Ready;
   procedure Resume_Sleep;
   procedure Resume_Wait_One;
   procedure Resume_Wait_Activity;
   procedure Resume_Receive;
   procedure Resume_Call;

   -- Interrupt return symbol from interrupt_handlers.asm
   type Asm_Symbol is null record;
   Interrupt_Return_Sym : Asm_Symbol
     with Import, Convention => C, External_Name => "interruptReturn";

   function Interrupt_Return_Address return System.Address is
     (Interrupt_Return_Sym'Address);

end Hotswap_Continuations;
