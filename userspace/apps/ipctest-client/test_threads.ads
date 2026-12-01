------------------------------------------------------------------------------
--  CuBit headless IPC regression: threads for the handle-transfer races
--  (IPC-013 H1, reviews HC-1, MC-2, MC-4). A thread runs Code on its own
--  stack and thread area; Join waits until it has ended.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package Test_Threads is
   type Entry_Point is access procedure (Argument : Unsigned_64)
     with Convention => C;

   type Exit_Word is mod 2 ** 32 with Atomic, Size => 32;

   --  A thread's stack, reserved once and reused by each thread started on
   --  it (after the previous one was joined).
   type Stack is record
      Base : Unsigned_64 := 0;
   end record;
   function New_Stack return Stack;

   --  Start Code (Argument) on Item; Done is set nonzero here and cleared
   --  by the kernel when the thread ends. False: refused.
   function Start
     (Code : Entry_Point; Argument : Unsigned_64; Item : Stack;
      Done : not null access Exit_Word) return Boolean;

   procedure Join (Done : not null access Exit_Word);

   --  End the calling thread (giving back its thread area).
   procedure Finish with No_Return;
end Test_Threads;
