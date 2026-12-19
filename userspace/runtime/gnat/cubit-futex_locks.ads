------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Thread coordination inside one process (docs/threads.md): a futex mutex
--  (with Try_Lock and Timed_Lock), an event word, a mutex-paired condition
--  variable (Condvar), and a generic bounded thread-safe queue.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with CuBit.Deadlines;

package CuBit.Futex_Locks with Preelaborate is

   type Word is mod 2 ** 32 with Atomic, Size => 32;

   --  0 unlocked, 1 locked, 2 locked with waiters (the protocol Rust's std
   --  uses). Lock never spins in user space beyond one compare-and-swap.
   type Mutex is limited record
      State : aliased Word := 0;
   end record;

   procedure Lock (M : in out Mutex);
   procedure Try_Lock (M : in out Mutex; Acquired : out Boolean);
   procedure Timed_Lock
     (M        : in out Mutex;
      Deadline : CuBit.Deadlines.Deadline;
      Acquired : out Boolean);
   procedure Unlock (M : in out Mutex);

   --  Address-based mutex primitives for runtime units (e.g. s-taprob) whose
   --  spec must stay dependency-free. Where must point to an aligned 32-bit
   --  zero-initialized word.
   procedure Lock_Word (Where : System.Address);
   procedure Unlock_Word (Where : System.Address);

   --  An event: Current samples it; Wait sleeps while it still equals Seen
   --  (False: the deadline passed); Signal moves it and wakes every waiter.
   type Event is limited record
      Generation : aliased Word := 0;
   end record;

   function Current (E : Event) return Unsigned_32;
   function Wait (E : in out Event; Seen : Unsigned_32; Deadline : CuBit.Deadlines.Deadline)
     return Boolean;
   procedure Signal (E : in out Event);

   --  Mutex-paired condition variable using a monotonic modular sequence word.
   --  Wait and Timed_Wait always re-acquire M before returning.
   type Condvar is limited record
      Seq : aliased Word := 0;
   end record;

   procedure Wait (C : in out Condvar; M : in out Mutex);
   procedure Timed_Wait
     (C        : in out Condvar;
      M        : in out Mutex;
      Deadline : CuBit.Deadlines.Deadline;
      Woken    : out Boolean);
   procedure Signal (C : in out Condvar);
   procedure Broadcast (C : in out Condvar);

   --  Zero-allocation fixed-capacity thread-safe FIFO queue backed by Mutex
   --  and two Condvars (Not_Empty, Not_Full).
   generic
      type Element is private;
      Capacity : Positive;
   package Bounded_Queue is
      type Queue is limited private;

      procedure Try_Push
        (Q      : in out Queue;
         Item   : Element;
         Pushed : out Boolean);

      procedure Push
        (Q    : in out Queue;
         Item : Element);

      procedure Timed_Push
        (Q        : in out Queue;
         Item     : Element;
         Deadline : CuBit.Deadlines.Deadline;
         Pushed   : out Boolean);

      procedure Try_Pop
        (Q      : in out Queue;
         Item   : out Element;
         Popped : out Boolean);

      procedure Pop
        (Q    : in out Queue;
         Item : out Element);

      procedure Timed_Pop
        (Q        : in out Queue;
         Item     : out Element;
         Deadline : CuBit.Deadlines.Deadline;
         Popped   : out Boolean);

      function Count (Q : in out Queue) return Natural;
      function Is_Full (Q : in out Queue) return Boolean;

   private
      type Element_Array is array (Natural range 0 .. Capacity - 1) of Element;
      type Queue is limited record
         Guard     : Mutex;
         Not_Empty : Condvar;
         Not_Full  : Condvar;
         Items     : Element_Array;
         Head      : Natural := 0;
         Tail      : Natural := 0;
         Length    : Natural := 0;
      end record;
   end Bounded_Queue;

end CuBit.Futex_Locks;
