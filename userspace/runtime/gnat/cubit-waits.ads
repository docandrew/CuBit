------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  WAIT_ONE (Notification_ABI): timers, private futexes, and endpoint activity
--  waits built on the single wait primitive.
--
--  @description
--  Deadlines are explicit: an absolute monotonic millisecond (CuBit.Deadlines,
--  CuBit.Messages.Deadline_After), Now (look once) or Forever, spelled out.
------------------------------------------------------------------------------
pragma Ada_2022;
with System;
with System.Storage_Elements;
with Interfaces; use Interfaces;
with Notification_ABI;

package CuBit.Waits is

   package NA renames Notification_ABI;

   Now             : constant Unsigned_64 := NA.Now;
   Forever         : constant Unsigned_64 := NA.Forever;
   Wake_Refused    : constant Unsigned_64 := Unsigned_64'Last;
   Futex_Woken     : constant Unsigned_64 := NA.Woken;
   Futex_Retry     : constant Unsigned_64 := NA.Retry;
   Futex_Timed_Out : constant Unsigned_64 := NA.Timed_Out;
   Futex_Fault     : constant Unsigned_64 := Unsigned_64'Last;

   --  Wait for endpoint activity (request, notice, or bound notification)
   --  until absolute monotonic millisecond Deadline (Now = look once,
   --  Forever = no timeout). When Notice_Address /= 0, copies any pending
   --  kernel notice there. Returns Notification_ABI.Activity_*.
   function Wait_Activity
     (Deadline : Unsigned_64; Notice_Address : Unsigned_64 := 0) return Unsigned_64
   with Inline;

   --  Sleep until the absolute monotonic microsecond Instant (the clock of
   --  CuBit.Monotonic.Microseconds). A time already passed returns at once.
   procedure Sleep_Until (Instant : Unsigned_64);

   --  Sleep for Milliseconds from now (0: return at once). The function form
   --  returns 0, for call sites that keep the old system call's result word.
   procedure Sleep_For (Milliseconds : Unsigned_64);
   function Sleep_For (Milliseconds : Unsigned_64) return Unsigned_64;

   --  Sleep while the 32-bit word at Word holds Expected, until a
   --  Futex_Wake on it or the deadline. Returns Futex_*.
   function Futex_Wait (Word : System.Address; Expected, Deadline : Unsigned_64)
     return Unsigned_64;

   --  A private futex word of this process. Where: its address (the futex
   --  pause watches it); Null_Address: no pause.
   type Futex_Name is record
      Word   : Unsigned_64 := 0;
      Where  : System.Address := System.Null_Address;
   end record;

   function Private_Word (Where : System.Address) return Futex_Name is
     ((Word => Unsigned_64 (System.Storage_Elements.To_Integer (Where)),
       Where => Where));

   --  Sleep while Name holds Expected, until a wake or the deadline. Returns
   --  Futex_*. With a known mapping and the kernel's pause
   --  published (CuBit.System_Facts.User_Wait_Cycles, IPC-010), it first
   --  waits up to Pause_Cycles in user mode on the word (UMONITOR, UMWAIT):
   --  a change in that time returns Futex_Retry with no system call.
   function Futex_Wait (Name : Futex_Name; Expected, Deadline : Unsigned_64)
     return Unsigned_64;

   --  Wake up to Count waiters of Name, oldest first: how many were woken,
   --  or Wake_Refused on a malformed word.
   function Futex_Wake (Name : Futex_Name; Count : Unsigned_64) return Unsigned_64;

   --  The futex pause's length, under the kernel's limit.
   Pause_Cycles : constant Unsigned_64 := 4_000;

end CuBit.Waits;
