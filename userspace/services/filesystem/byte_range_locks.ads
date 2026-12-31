------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  POSIX cross-process advisory byte-range locks (FS-036, fcntl F_GETLK /
--  F_SETLK / F_SETLKW): which processes hold shared or exclusive locks on
--  byte ranges [Start, Stop) of an open file, which requests wait, and
--  conflict resolution / coalescing.
--
--  @description
--  Unlike flock(2) (File_Locks), POSIX record locks belong to a process
--  (Owner_ID) rather than a file handle:
--  - A process's own locks never conflict with each other; setting a lock
--    on [Start, Stop) trims/splits/replaces any overlapping ranges of the
--    same (Owner, Object) and coalesces adjacent ranges of the same mode.
--  - Two locks of distinct owners on the same Object conflict iff their
--    half-open ranges [Start, Stop) overlap and at least one is Exclusive.
--  - Closing any file descriptor of Object by Owner releases every byte-range
--    lock held by (Owner, Object) (POSIX fcntl close semantics), and process
--    exit releases every lock held by Owner.
--
--  Proved (tests/filesystem-locks, level 2): no run-time errors, and
--  Consistent is preserved by every operation: active ranges are nonempty
--  (Start < Stop), same-owner ranges on a file never overlap, and distinct
--  owners overlap only when both hold Shared.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

generic
   Lock_Capacity : Positive;
   Wait_Capacity : Positive;
package Byte_Range_Locks with SPARK_Mode, Pure is
   pragma Assertion_Policy (Pre => Ignore, Post => Ignore, Ghost => Ignore,
                            Loop_Invariant => Ignore, Assert => Ignore);

   subtype Lock_Slot is Natural range 0 .. Lock_Capacity - 1;
   subtype Wait_Slot is Natural range 0 .. Wait_Capacity - 1;
   subtype Wait_Count is Natural range 0 .. Wait_Capacity;

   type Owner_ID is new Unsigned_64;
   No_Owner : constant Owner_ID := 0;

   type Object_Key is new Unsigned_64;

   --  Half-open range [Start, Stop); Infinity represents POSIX l_len = 0 (to EOF).
   type Byte_Offset is new Unsigned_64;
   Infinity : constant Byte_Offset := Byte_Offset'Last;

   type Mode is (Unlocked, Shared, Exclusive);
   subtype Lock_Mode is Mode range Shared .. Exclusive;

   subtype Deadline is Unsigned_64;
   No_Deadline : constant Deadline := Deadline'Last;

   type Arrival is new Unsigned_64;

   type Lock_Entry is record
      Active : Boolean     := False;
      Owner  : Owner_ID    := No_Owner;
      Object : Object_Key  := 0;
      Start  : Byte_Offset := 0;
      Stop   : Byte_Offset := 0;
      Held   : Lock_Mode   := Shared;
   end record;
   type Lock_Array is array (Lock_Slot) of Lock_Entry;

   type Wait_Entry is record
      Waiting  : Boolean     := False;
      Owner    : Owner_ID    := No_Owner;
      Object   : Object_Key  := 0;
      Start    : Byte_Offset := 0;
      Stop     : Byte_Offset := 0;
      Wanted   : Lock_Mode   := Shared;
      Order    : Arrival     := 0;
      Until_At : Deadline    := No_Deadline;
   end record;
   type Wait_Array is array (Wait_Slot) of Wait_Entry;

   type Table is record
      Locks         : Lock_Array;
      Waiters       : Wait_Array;
      Next_Order    : Arrival    := 1;
      Waiting_Count : Wait_Count := 0;
   end record;

   function Overlaps (A_Start, A_Stop, B_Start, B_Stop : Byte_Offset) return Boolean is
     (A_Start < B_Stop and then B_Start < A_Stop);

   function Valid_Lock (E : Lock_Entry) return Boolean is
     (not E.Active or else (E.Owner /= No_Owner and then E.Start < E.Stop));

   function Valid_Wait (W : Wait_Entry) return Boolean is
     (not W.Waiting or else (W.Owner /= No_Owner and then W.Start < W.Stop));

   --  Invariant: every active lock is nonempty with a valid owner; same-owner
   --  locks on one file never overlap; distinct owners overlap only when both
   --  hold Shared.
   function Consistent (T : Table) return Boolean is
     ((for all I in Lock_Slot => Valid_Lock (T.Locks (I)))
      and then (for all W in Wait_Slot => Valid_Wait (T.Waiters (W)))
      and then
      (for all A in Lock_Slot =>
         (for all B in Lock_Slot =>
            (if A /= B and then T.Locks (A).Active and then T.Locks (B).Active
                and then T.Locks (A).Object = T.Locks (B).Object
                and then Overlaps (T.Locks (A).Start, T.Locks (A).Stop,
                                   T.Locks (B).Start, T.Locks (B).Stop)
             then T.Locks (A).Owner /= T.Locks (B).Owner
                  and then T.Locks (A).Held = Shared
                  and then T.Locks (B).Held = Shared))));

   --  Whether every OTHER owner's active locks on Object allow (Owner, Wanted)
   --  on [Start, Stop).
   function Compatible
     (T      : Table;
      Owner  : Owner_ID;
      Object : Object_Key;
      Start  : Byte_Offset;
      Stop   : Byte_Offset;
      Wanted : Lock_Mode) return Boolean is
     (for all I in Lock_Slot =>
        (if T.Locks (I).Active
            and then T.Locks (I).Object = Object
            and then T.Locks (I).Owner /= Owner
            and then Overlaps (T.Locks (I).Start, T.Locks (I).Stop, Start, Stop)
         then Wanted = Shared and then T.Locks (I).Held = Shared));

   type Outcome is (Granted, Busy, Queued, No_Space);

   --  F_GETLK: find any conflicting lock of another owner on [Start, Stop).
   procedure Query
     (T        : Table;
      Owner    : Owner_ID;
      Object   : Object_Key;
      Start    : Byte_Offset;
      Stop     : Byte_Offset;
      Wanted   : Lock_Mode;
      Conflict : out Boolean;
      Blocker  : out Lock_Entry)
   with Pre  => Consistent (T) and then Owner /= No_Owner and then Start < Stop,
        Post => (if Conflict then
                   Blocker.Active
                   and then Blocker.Object = Object
                   and then Blocker.Owner /= Owner
                   and then Overlaps (Blocker.Start, Blocker.Stop, Start, Stop)
                   and then (Wanted = Exclusive or else Blocker.Held = Exclusive)
                 else Compatible (T, Owner, Object, Start, Stop, Wanted));

   --  F_SETLK / F_SETLKW: apply Unlocked, Shared, or Exclusive on [Start, Stop).
   --  Changed is True when the lock table was modified (caller should Settle_One).
   procedure Set_Lock
     (T        : in out Table;
      Owner    : Owner_ID;
      Object   : Object_Key;
      Start    : Byte_Offset;
      Stop     : Byte_Offset;
      Wanted   : Mode;
      Wait     : Boolean;
      Until_At : Deadline;
      Result   : out Outcome;
      Queued_At : out Wait_Slot;
      Changed  : out Boolean)
   with Pre  => Consistent (T) and then Owner /= No_Owner and then Start < Stop,
        Post => Consistent (T)
                and then (if Result = Queued then Wait and then T.Waiters (Queued_At).Waiting);

   --  POSIX close rule: release all locks held by Owner on Object.
   procedure Release_Object
     (T        : in out Table;
      Owner    : Owner_ID;
      Object   : Object_Key;
      Released : out Boolean)
   with Pre  => Consistent (T),
        Post => Consistent (T)
                and then (for all I in Lock_Slot =>
                            not (T.Locks (I).Active
                                 and then T.Locks (I).Owner = Owner
                                 and then T.Locks (I).Object = Object));

   --  Process exit: release all locks held by Owner across all files.
   procedure Release_Owner
     (T        : in out Table;
      Owner    : Owner_ID;
      Released : out Boolean)
   with Pre  => Consistent (T),
        Post => Consistent (T)
                and then (for all I in Lock_Slot =>
                            not (T.Locks (I).Active and then T.Locks (I).Owner = Owner));

   --  Grant the oldest compatible waiter on Object (or fail it No_Space if
   --  the lock table is full). Call repeatedly until not Found after any
   --  unlock or release.
   procedure Settle_One
     (T         : in out Table;
      Object    : Object_Key;
      Slot      : out Wait_Slot;
      Result    : out Outcome;
      Found     : out Boolean)
   with Pre  => Consistent (T),
        Post => Consistent (T)
                and then (if Found then
                            not T.Waiters (Slot).Waiting
                            and then T'Old.Waiters (Slot).Waiting
                            and then Result in Granted | No_Space);

   procedure Cancel_Wait
     (T           : in out Table;
      Slot        : Wait_Slot;
      Was_Waiting : out Boolean)
   with Pre  => Consistent (T),
        Post => Consistent (T)
                and then not T.Waiters (Slot).Waiting
                and then Was_Waiting = T'Old.Waiters (Slot).Waiting;

   procedure Expire
     (T       : in out Table;
      Now     : Deadline;
      Expired : out Wait_Slot;
      Found   : out Boolean)
   with Pre  => Consistent (T),
        Post => Consistent (T)
                and then (if Found then
                            not T.Waiters (Expired).Waiting
                            and then T'Old.Waiters (Expired).Waiting);

   function Earliest_Deadline (T : Table) return Deadline;

end Byte_Range_Locks;
