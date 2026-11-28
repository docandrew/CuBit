------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  bench-ipc-server's activity waiter (S2 review 6).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System.Storage_Elements; use System.Storage_Elements;
with CuBit.Messages;
with CuBit.Process_Calls;
with CuBit.Waits;
with Thread_ABI;

package body Bench_Activity is

   Stack_Size : constant := 16 * 1024;
   --  After each wake: let the receiving thread take the work, then queue
   --  again (behind it, from now on).
   Pause_Ms : constant := 5;

   procedure Waiter (Argument : Unsigned_64) with Convention => C;

   procedure Waiter (Argument : Unsigned_64) is
      pragma Unreferenced (Argument);
      use type CuBit.Messages.Activity_Result;
   begin
      loop
         if CuBit.Messages.Wait_For_Activity_Until (Unsigned_64'Last) /=
              CuBit.Messages.Deadline_Reached
         then
            CuBit.Waits.Sleep_For (Pause_Ms);
         end if;
      end loop;
   end Waiter;

   function Start return Boolean is
      Base : constant Unsigned_64 := CuBit.Process_Calls.Grow_Heap (Stack_Size);
      Stack : Unsigned_64;
   begin
      if Base = Unsigned_64'Last or else Base = 0 then
         return False;
      end if;
      --  SysV: RSP + 8 is 16-byte aligned at a function's entry.
      Stack := ((Base + Stack_Size) and not 15) - 8;
      return CuBit.Process_Calls.Create_Thread
        (Unsigned_64 (To_Integer (Waiter'Address)), Stack, 0, 0, 0) /= Thread_ABI.Refused;
   end Start;

end Bench_Activity;
