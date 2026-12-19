------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;
with Notification_ABI;
with System.Storage_Elements;
with CuBit.Atomics;
with CuBit.Kernel_ABI;
with CuBit.Kernel_Calls;

package body CuBit.Futex_Locks is

   package KA renames CuBit.Kernel_ABI;
   package KC renames CuBit.Kernel_Calls;
   package NA renames Notification_ABI;

   Unlocked  : constant Unsigned_32 := 0;
   Locked    : constant Unsigned_32 := 1;
   Contended : constant Unsigned_32 := 2;
   Wake_All  : constant Unsigned_64 := Unsigned_64'Last;
   Wake_One  : constant Unsigned_64 := 1;

   function Address_Word (Where : System.Address) return Unsigned_64 is
     (Unsigned_64 (System.Storage_Elements.To_Integer (Where)));
   procedure Futex_Wait
     (Where : System.Address; Expected : Unsigned_32; Deadline : Unsigned_64; Timed_Out : out Boolean);
   --  The process's private futex table (IPC revision 2, Notification_ABI):
   --  Deadline is a kernel millisecond word, the call takes microseconds.
   procedure Futex_Wait
     (Where : System.Address; Expected : Unsigned_32; Deadline : Unsigned_64; Timed_Out : out Boolean) is
      Us : constant Unsigned_64 :=
        (if Deadline = CuBit.Deadlines.Forever_Word then NA.Forever
         elsif Deadline > (NA.Forever - 1) / 1_000 then NA.Forever
         else Deadline * 1_000);
   begin
      Timed_Out := KC.Call (KA.Wait_One, NA.Private_Word, Address_Word (Where),
                            Unsigned_64 (Expected), Us)
                   = NA.Timed_Out;
   end Futex_Wait;

   procedure Futex_Wake (Where : System.Address; Count : Unsigned_64);
   procedure Futex_Wake (Where : System.Address; Count : Unsigned_64) is
      Ignore : constant Unsigned_64 :=
        KC.Call (KA.Wake, NA.Private_Word, Address_Word (Where), Count);
      pragma Unreferenced (Ignore);
   begin
      null;
   end Futex_Wake;

   procedure Try_Lock (M : in out Mutex; Acquired : out Boolean) is
      Expected : Unsigned_32 := Unlocked;
   begin
      Acquired := CuBit.Atomics.Compare_Exchange_32
        (Where         => M.State'Address,
         Expected      => Expected,
         Desired       => Locked,
         Success_Order => CuBit.Atomics.Acquire,
         Failure_Order => CuBit.Atomics.Relaxed);
   end Try_Lock;

   procedure Lock_Word (Where : System.Address) is
      C      : Unsigned_32 := Unlocked;
      Ignore : Boolean;
   begin
      if CuBit.Atomics.Compare_Exchange_32
           (Where, C, Locked,
            CuBit.Atomics.Acquire, CuBit.Atomics.Relaxed)
      then
         return;
      end if;
      if C /= Contended then
         C := CuBit.Atomics.Exchange_32 (Where, Contended, CuBit.Atomics.Acquire);
      end if;
      while C /= Unlocked loop
         Futex_Wait (Where, Contended, CuBit.Deadlines.Forever_Word, Ignore);
         C := CuBit.Atomics.Exchange_32 (Where, Contended, CuBit.Atomics.Acquire);
      end loop;
   end Lock_Word;

   procedure Unlock_Word (Where : System.Address) is
   begin
      if CuBit.Atomics.Exchange_32 (Where, Unlocked, CuBit.Atomics.Release) = Contended then
         Futex_Wake (Where, Wake_One);
      end if;
   end Unlock_Word;

   procedure Lock (M : in out Mutex) is
   begin
      Lock_Word (M.State'Address);
   end Lock;

   procedure Timed_Lock
     (M        : in out Mutex;
      Deadline : CuBit.Deadlines.Deadline;
      Acquired : out Boolean)
   is
      C         : Unsigned_32 := Unlocked;
      Timed_Out : Boolean;
      D_Word    : constant Unsigned_64 := CuBit.Deadlines.Kernel_Word (Deadline);
   begin
      if CuBit.Atomics.Compare_Exchange_32
           (M.State'Address, C, Locked,
            CuBit.Atomics.Acquire, CuBit.Atomics.Relaxed)
      then
         Acquired := True;
         return;
      end if;
      if C /= Contended then
         C := CuBit.Atomics.Exchange_32 (M.State'Address, Contended, CuBit.Atomics.Acquire);
      end if;
      while C /= Unlocked loop
         Futex_Wait (M.State'Address, Contended, D_Word, Timed_Out);
         if Timed_Out then
            Try_Lock (M, Acquired);
            return;
         end if;
         C := CuBit.Atomics.Exchange_32 (M.State'Address, Contended, CuBit.Atomics.Acquire);
      end loop;
      Acquired := True;
   end Timed_Lock;

   procedure Unlock (M : in out Mutex) is
   begin
      Unlock_Word (M.State'Address);
   end Unlock;

   function Current (E : Event) return Unsigned_32 is
     (CuBit.Atomics.Load_32 (E.Generation'Address, CuBit.Atomics.Acquire));

   function Wait (E : in out Event; Seen : Unsigned_32; Deadline : CuBit.Deadlines.Deadline)
     return Boolean
   is
      Timed_Out : Boolean;
   begin
      if CuBit.Atomics.Load_32 (E.Generation'Address, CuBit.Atomics.Acquire) /= Seen then
         return True;
      end if;
      Futex_Wait (E.Generation'Address, Seen, CuBit.Deadlines.Kernel_Word (Deadline), Timed_Out);
      return not Timed_Out
        or else CuBit.Atomics.Load_32 (E.Generation'Address, CuBit.Atomics.Acquire) /= Seen;
   end Wait;

   procedure Signal (E : in out Event) is
      Ignore : constant Unsigned_32 :=
        CuBit.Atomics.Fetch_Add_32 (E.Generation'Address, 1, CuBit.Atomics.Seq_Cst);
      pragma Unreferenced (Ignore);
   begin
      Futex_Wake (E.Generation'Address, Wake_All);
   end Signal;

   procedure Wait (C : in out Condvar; M : in out Mutex) is
      Seen   : constant Unsigned_32 :=
        CuBit.Atomics.Load_32 (C.Seq'Address, CuBit.Atomics.Acquire);
      Ignore : Boolean;
   begin
      Unlock (M);
      Futex_Wait (C.Seq'Address, Seen, CuBit.Deadlines.Forever_Word, Ignore);
      Lock (M);
   end Wait;

   procedure Timed_Wait
     (C        : in out Condvar;
      M        : in out Mutex;
      Deadline : CuBit.Deadlines.Deadline;
      Woken    : out Boolean)
   is
      Seen      : constant Unsigned_32 :=
        CuBit.Atomics.Load_32 (C.Seq'Address, CuBit.Atomics.Acquire);
      Timed_Out : Boolean;
   begin
      Unlock (M);
      Futex_Wait (C.Seq'Address, Seen, CuBit.Deadlines.Kernel_Word (Deadline), Timed_Out);
      Lock (M);
      Woken := not Timed_Out;
   end Timed_Wait;

   procedure Signal (C : in out Condvar) is
      Ignore : constant Unsigned_32 :=
        CuBit.Atomics.Fetch_Add_32 (C.Seq'Address, 1, CuBit.Atomics.Seq_Cst);
      pragma Unreferenced (Ignore);
   begin
      Futex_Wake (C.Seq'Address, Wake_One);
   end Signal;

   procedure Broadcast (C : in out Condvar) is
      Ignore : constant Unsigned_32 :=
        CuBit.Atomics.Fetch_Add_32 (C.Seq'Address, 1, CuBit.Atomics.Seq_Cst);
      pragma Unreferenced (Ignore);
   begin
      Futex_Wake (C.Seq'Address, Wake_All);
   end Broadcast;

   package body Bounded_Queue is

      procedure Try_Push
        (Q      : in out Queue;
         Item   : Element;
         Pushed : out Boolean) is
      begin
         Lock (Q.Guard);
         if Q.Length = Capacity then
            Unlock (Q.Guard);
            Pushed := False;
            return;
         end if;
         Q.Items (Q.Tail) := Item;
         Q.Tail := (Q.Tail + 1) mod Capacity;
         Q.Length := Q.Length + 1;
         Signal (Q.Not_Empty);
         Unlock (Q.Guard);
         Pushed := True;
      end Try_Push;

      procedure Push
        (Q    : in out Queue;
         Item : Element) is
      begin
         Lock (Q.Guard);
         while Q.Length = Capacity loop
            Wait (Q.Not_Full, Q.Guard);
         end loop;
         Q.Items (Q.Tail) := Item;
         Q.Tail := (Q.Tail + 1) mod Capacity;
         Q.Length := Q.Length + 1;
         Signal (Q.Not_Empty);
         Unlock (Q.Guard);
      end Push;

      procedure Timed_Push
        (Q        : in out Queue;
         Item     : Element;
         Deadline : CuBit.Deadlines.Deadline;
         Pushed   : out Boolean)
      is
         Woken : Boolean;
      begin
         Lock (Q.Guard);
         while Q.Length = Capacity loop
            Timed_Wait (Q.Not_Full, Q.Guard, Deadline, Woken);
            if not Woken and then Q.Length = Capacity then
               Unlock (Q.Guard);
               Pushed := False;
               return;
            end if;
         end loop;
         Q.Items (Q.Tail) := Item;
         Q.Tail := (Q.Tail + 1) mod Capacity;
         Q.Length := Q.Length + 1;
         Signal (Q.Not_Empty);
         Unlock (Q.Guard);
         Pushed := True;
      end Timed_Push;

      procedure Try_Pop
        (Q      : in out Queue;
         Item   : out Element;
         Popped : out Boolean) is
      begin
         Lock (Q.Guard);
         if Q.Length = 0 then
            Unlock (Q.Guard);
            Popped := False;
            return;
         end if;
         Item := Q.Items (Q.Head);
         Q.Head := (Q.Head + 1) mod Capacity;
         Q.Length := Q.Length - 1;
         Signal (Q.Not_Full);
         Unlock (Q.Guard);
         Popped := True;
      end Try_Pop;

      procedure Pop
        (Q    : in out Queue;
         Item : out Element) is
      begin
         Lock (Q.Guard);
         while Q.Length = 0 loop
            Wait (Q.Not_Empty, Q.Guard);
         end loop;
         Item := Q.Items (Q.Head);
         Q.Head := (Q.Head + 1) mod Capacity;
         Q.Length := Q.Length - 1;
         Signal (Q.Not_Full);
         Unlock (Q.Guard);
      end Pop;

      procedure Timed_Pop
        (Q        : in out Queue;
         Item     : out Element;
         Deadline : CuBit.Deadlines.Deadline;
         Popped   : out Boolean)
      is
         Woken : Boolean;
      begin
         Lock (Q.Guard);
         while Q.Length = 0 loop
            Timed_Wait (Q.Not_Empty, Q.Guard, Deadline, Woken);
            if not Woken and then Q.Length = 0 then
               Unlock (Q.Guard);
               Popped := False;
               return;
            end if;
         end loop;
         Item := Q.Items (Q.Head);
         Q.Head := (Q.Head + 1) mod Capacity;
         Q.Length := Q.Length - 1;
         Signal (Q.Not_Full);
         Unlock (Q.Guard);
         Popped := True;
      end Timed_Pop;

      function Count (Q : in out Queue) return Natural is
         Result : Natural;
      begin
         Lock (Q.Guard);
         Result := Q.Length;
         Unlock (Q.Guard);
         return Result;
      end Count;

      function Is_Full (Q : in out Queue) return Boolean is
         Result : Boolean;
      begin
         Lock (Q.Guard);
         Result := Q.Length = Capacity;
         Unlock (Q.Guard);
         return Result;
      end Is_Full;

   end Bounded_Queue;

end CuBit.Futex_Locks;
