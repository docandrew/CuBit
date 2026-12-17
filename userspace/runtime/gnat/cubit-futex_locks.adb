------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;
with Notification_ABI;
with System;
with System.Storage_Elements;
with CuBit.Kernel_ABI;
with CuBit.Kernel_Calls;

package body CuBit.Futex_Locks is

   package KA renames CuBit.Kernel_ABI;
   package KC renames CuBit.Kernel_Calls;
   package NA renames Notification_ABI;

   Unlocked : constant Unsigned_32 := 0;
   Locked   : constant Unsigned_32 := 1;
   Contended : constant Unsigned_32 := 2;
   Wake_All : constant Unsigned_64 := Unsigned_64'Last;
   Wake_One : constant Unsigned_64 := 1;

   SEQ_CST : constant := 5;

   function Atomic_CAS_4
     (Ptr : System.Address; Expected, Desired : Unsigned_32) return Unsigned_32
   with Import, Convention => Intrinsic,
        External_Name => "__sync_val_compare_and_swap_4";

   function Atomic_Exchange_4
     (Ptr : System.Address; Value : Unsigned_32; Model : Integer) return Unsigned_32
   with Import, Convention => Intrinsic,
        External_Name => "__atomic_exchange_4";

   function Atomic_Fetch_Add_4
     (Ptr : System.Address; Value : Unsigned_32; Model : Integer) return Unsigned_32
   with Import, Convention => Intrinsic,
        External_Name => "__atomic_fetch_add_4";

   --  The word's own address (a Word parameter would be a copy).
   function Address_Word (Where : System.Address) return Unsigned_64 is
     (Unsigned_64 (System.Storage_Elements.To_Integer (Where)));

   --  Access parameters: a Word passed by value would be a copy, and the
   --  atomic operation would act on the copy.
   function CAS (W : access Word; Expected, Desired : Unsigned_32) return Unsigned_32;
   function CAS (W : access Word; Expected, Desired : Unsigned_32) return Unsigned_32 is
     (Atomic_CAS_4 (W.all'Address, Expected, Desired));

   function Exchange (W : access Word; Value : Unsigned_32) return Unsigned_32;
   function Exchange (W : access Word; Value : Unsigned_32) return Unsigned_32 is
     (Atomic_Exchange_4 (W.all'Address, Value, SEQ_CST));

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
   begin
      null;
   end Futex_Wake;

   procedure Lock (M : in out Mutex) is
      C : Unsigned_32 := CAS (M.State'Access, Unlocked, Locked);
      Ignore : Boolean;
   begin
      if C = Unlocked then
         return;
      end if;
      if C /= Contended then
         C := Exchange (M.State'Access, Contended);
      end if;
      while C /= Unlocked loop
         Futex_Wait (M.State'Address, Contended, CuBit.Deadlines.Forever_Word, Ignore);
         C := Exchange (M.State'Access, Contended);
      end loop;
   end Lock;

   procedure Unlock (M : in out Mutex) is
   begin
      if Exchange (M.State'Access, Unlocked) = Contended then
         Futex_Wake (M.State'Address, Wake_One);
      end if;
   end Unlock;

   function Current (E : Event) return Unsigned_32 is (Unsigned_32 (E.Generation));

   function Wait (E : in out Event; Seen : Unsigned_32; Deadline : CuBit.Deadlines.Deadline)
     return Boolean
   is
      Timed_Out : Boolean;
   begin
      if Unsigned_32 (E.Generation) /= Seen then
         return True;
      end if;
      Futex_Wait (E.Generation'Address, Seen, CuBit.Deadlines.Kernel_Word (Deadline), Timed_Out);
      return not Timed_Out or else Unsigned_32 (E.Generation) /= Seen;
   end Wait;

   procedure Signal (E : in out Event) is
      Ignore : constant Unsigned_32 :=
        Atomic_Fetch_Add_4 (E.Generation'Address, 1, SEQ_CST);
   begin
      Futex_Wake (E.Generation'Address, Wake_All);
   end Signal;

end CuBit.Futex_Locks;
