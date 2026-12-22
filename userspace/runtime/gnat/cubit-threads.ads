------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Lightweight Ada helper for spawning threads within the current process.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Deadlines;

package CuBit.Threads is

   type Entry_Procedure is access procedure (Argument : Unsigned_64);

   type Thread_Handle is private;
   No_Thread : constant Thread_Handle;

   --  UI-066.6: Strongly typed worker stack reservation size (includes one
   --  uncommitted bottom guard page). Default is 512 KiB so background IPC
   --  and decoding work never hits a hidden 128 KiB stack cliff.
   type Stack_Size_Bytes is new Unsigned_64 range 64 * 1024 .. 8 * 1024 * 1024;
   Default_Stack_Bytes : constant Stack_Size_Bytes := 512 * 1024;

   --  Spawn a detached thread that runs Entry_Point (Argument) on its own
   --  stack and thread area, then exits cleanly when Entry_Point returns.
   procedure Start
     (Entry_Point : not null Entry_Procedure;
      Argument    : Unsigned_64 := 0;
      Started     : out Boolean;
      Stack_Size  : Stack_Size_Bytes := Default_Stack_Bytes);

   --  Spawn a joinable thread returning Handle. When Isolate_Exceptions is
   --  True, an unhandled Ada exception in Entry_Point is logged and exits
   --  only the worker thread instead of terminating the process.
   procedure Start_Managed
     (Entry_Point        : not null Entry_Procedure;
      Argument           : Unsigned_64 := 0;
      Handle             : out Thread_Handle;
      Started            : out Boolean;
      Isolate_Exceptions : Boolean := True;
      Stack_Size         : Stack_Size_Bytes := Default_Stack_Bytes);

   --  Wait until Handle's thread exits or Deadline expires. When Exited is
   --  True, the slot is reclaimed and Handle is cleared to No_Thread.
   procedure Join
     (Handle   : in out Thread_Handle;
      Deadline : CuBit.Deadlines.Deadline := CuBit.Deadlines.Forever;
      Exited   : out Boolean);

   --  Release ownership of Handle without waiting; the slot is reclaimed
   --  lazily once the thread exits. Handle is cleared to No_Thread.
   procedure Detach (Handle : in out Thread_Handle);

private
   type Thread_Handle is record
      Slot       : Natural := 0;
      Generation : Unsigned_64 := 0;
   end record;

   No_Thread : constant Thread_Handle := (Slot => 0, Generation => 0);
end CuBit.Threads;
