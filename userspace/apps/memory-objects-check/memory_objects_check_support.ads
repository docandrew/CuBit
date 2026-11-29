------------------------------------------------------------------------------
--  The exiter thread of memory-objects-check (library level, so the thread
--  entry point needs no trampoline; it uses no secondary stack).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package Memory_Objects_Check_Support is

   type Flag is new Boolean with Atomic;

   type Entry_Point is access procedure (Argument : Unsigned_64) with Convention => C;

   --  A thread running Code (Argument) on a fresh stack.
   function Spawn (Code : Entry_Point; Argument : Unsigned_64) return Boolean;

   function Now_Us return Unsigned_64;

   --  Set by the main thread just before its long Close.
   Closing : Flag := False;

   --  The exiter: once Closing is set, it waits Argument microseconds (the
   --  main thread is inside the Close by then) and ends the process, every
   --  thread of it, while the Close frees the frames.
   procedure Exit_Mid_Close (Argument : Unsigned_64) with Convention => C;

end Memory_Objects_Check_Support;
