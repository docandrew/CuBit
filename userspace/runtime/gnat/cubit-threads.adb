------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Lightweight Ada helper for spawning threads within the current process.
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Exceptions;
with System.Storage_Elements; use System.Storage_Elements;
with Thread_ABI;
with CuBit.Atomics;
with CuBit.Futex_Locks;
with CuBit.Kernel_ABI;
with CuBit.Kernel_Calls;
with CuBit.Messages;
with CuBit.Owned_Reservations;
with CuBit.System_Facts;
with CuBit.Thread_Areas;
with CuBit.Waits;

package body CuBit.Threads is
   package ABI renames CuBit.Kernel_ABI;

   Maximum_Threads      : constant := 32;
   Stack_Alignment      : constant := 16;
   Return_Address_Bytes : constant := 8;

   type Slot_State is (Free, Running_Detached, Running_Joinable);

   type Slot_Record is record
      State       : Slot_State := Free;
      Generation  : Unsigned_64 := 0;
      Target      : Entry_Procedure := null;
      Arg         : Unsigned_64 := 0;
      Stack       : Unsigned_64 := 0;
      Stack_Bytes : Unsigned_64 := 0;
      Isolate     : Boolean := False;
   end record;

   Slot_Lock          : CuBit.Futex_Locks.Mutex;
   Exception_Log_Lock : CuBit.Futex_Locks.Mutex;
   Slots              : array (1 .. Maximum_Threads) of Slot_Record;
   --  0 = free (or exited); 1 = active. Kernel clears to 0 and wakes on exit.
   Exit_Words         : array (1 .. Maximum_Threads) of aliased Unsigned_32 := [others => 0];

   procedure Report_Isolated_Exception (E : Ada.Exceptions.Exception_Occurrence);
   procedure Report_Isolated_Exception (E : Ada.Exceptions.Exception_Occurrence) is
   begin
      CuBit.Futex_Locks.Lock (Exception_Log_Lock);
      begin
         declare
            Info : constant String := Ada.Exceptions.Exception_Information (E);
            Msg  : constant String := "worker thread exception: " & Info;
         begin
            CuBit.Messages.debugPrint (Msg & ASCII.LF);
         end;
      exception
         when others =>
            begin
               CuBit.Messages.debugPrint ("worker thread exception" & ASCII.LF);
            exception
               when others =>
                  null;
            end;
      end;
      CuBit.Futex_Locks.Unlock (Exception_Log_Lock);
   end Report_Isolated_Exception;

   procedure Trampoline
     (Slot_Index  : Unsigned_64;
      Thread_Slot : CuBit.System_Facts.SP.Thread_Slot)
   with Convention => C, No_Return;

   procedure Trampoline
     (Slot_Index  : Unsigned_64;
      Thread_Slot : CuBit.System_Facts.SP.Thread_Slot)
   is
      Target  : Entry_Procedure := null;
      Arg     : Unsigned_64 := 0;
      Isolate : Boolean := False;
   begin
      CuBit.System_Facts.Enter_Thread (Thread_Slot);
      if Slot_Index in 1 .. Maximum_Threads then
         Target  := Slots (Positive (Slot_Index)).Target;
         Arg     := Slots (Positive (Slot_Index)).Arg;
         Isolate := Slots (Positive (Slot_Index)).Isolate;
         if Target /= null then
            if Isolate then
               begin
                  Target (Arg);
               exception
                  when E : others =>
                     Report_Isolated_Exception (E);
               end;
            else
               Target (Arg);
            end if;
         end if;
      end if;
      CuBit.Thread_Areas.Exit_Thread;
   end Trampoline;

   procedure Start_Internal
     (Entry_Point        : not null Entry_Procedure;
      Argument           : Unsigned_64;
      Joinable           : Boolean;
      Isolate_Exceptions : Boolean;
      Stack_Size         : Stack_Size_Bytes;
      Handle             : out Thread_Handle;
      Started            : out Boolean);

   procedure Start_Internal
     (Entry_Point        : not null Entry_Procedure;
      Argument           : Unsigned_64;
      Joinable           : Boolean;
      Isolate_Exceptions : Boolean;
      Stack_Size         : Stack_Size_Bytes;
      Handle             : out Thread_Handle;
      Started            : out Boolean)
   is
      Index      : Natural := 0;
      Stack      : Unsigned_64;
      Need_Bytes : constant Unsigned_64 :=
        CuBit.Owned_Reservations.Page_Round (Unsigned_64 (Stack_Size));
      Area       : Unsigned_64;
      Created    : Unsigned_64;
      Ignore     : Boolean;
      pragma Unreferenced (Ignore);
   begin
      Handle  := No_Thread;
      Started := False;

      CuBit.Futex_Locks.Lock (Slot_Lock);

      --  Lazily reclaim exited detached slots and pick the first free slot.
      for I in Slots'Range loop
         if Slots (I).State = Running_Detached
           and then CuBit.Atomics.Load_32 (Exit_Words (I)'Address, CuBit.Atomics.Acquire) = 0
         then
            Slots (I).State  := Free;
            Slots (I).Target := null;
            Slots (I).Arg    := 0;
         end if;
         if Index = 0 and then Slots (I).State = Free then
            Index := I;
         end if;
      end loop;

      if Index = 0 then
         CuBit.Futex_Locks.Unlock (Slot_Lock);
         return;
      end if;

      if Slots (Index).Stack /= 0 and then Slots (Index).Stack_Bytes >= Need_Bytes then
         Stack := Slots (Index).Stack;
      else
         if Slots (Index).Stack /= 0 then
            Ignore := CuBit.Owned_Reservations.Release
              (Slots (Index).Stack, Slots (Index).Stack_Bytes);
            Slots (Index).Stack := 0;
            Slots (Index).Stack_Bytes := 0;
         end if;
         Stack := CuBit.Owned_Reservations.Reserve (Need_Bytes);
         if Stack = 0 then
            CuBit.Futex_Locks.Unlock (Slot_Lock);
            return;
         end if;
         --  Leave the lowest page uncommitted as a hard stack guard page.
         if not CuBit.Owned_Reservations.Change
           (Stack + ABI.Page_Bytes, Need_Bytes - ABI.Page_Bytes,
            CuBit.Owned_Reservations.Commit)
         then
            Ignore := CuBit.Owned_Reservations.Release (Stack, Need_Bytes);
            CuBit.Futex_Locks.Unlock (Slot_Lock);
            return;
         end if;
         Slots (Index).Stack := Stack;
         Slots (Index).Stack_Bytes := Need_Bytes;
      end if;

      Area := CuBit.Thread_Areas.Create;
      if Area = CuBit.Thread_Areas.No_Area then
         CuBit.Futex_Locks.Unlock (Slot_Lock);
         return;
      end if;

      Slots (Index).Generation := Slots (Index).Generation + 1;
      Slots (Index).Target     := Entry_Point;
      Slots (Index).Arg        := Argument;
      Slots (Index).Isolate    := Isolate_Exceptions;
      Slots (Index).State      := (if Joinable then Running_Joinable else Running_Detached);
      CuBit.Atomics.Store_32 (Exit_Words (Index)'Address, 1, CuBit.Atomics.Release);

      Created := CuBit.Kernel_Calls.Call
        (ABI.Thread_Create,
         Unsigned_64 (To_Integer (Trampoline'Address)),
         ((Stack + Slots (Index).Stack_Bytes) and not (Stack_Alignment - 1)) - Return_Address_Bytes,
         Unsigned_64 (Index),
         Area,
         Unsigned_64 (To_Integer (Exit_Words (Index)'Address)));

      if Created = Thread_ABI.Refused or else not Thread_ABI.Is_Created (Created) then
         CuBit.Atomics.Store_32 (Exit_Words (Index)'Address, 0, CuBit.Atomics.Release);
         Slots (Index).State  := Free;
         Slots (Index).Target := null;
         Slots (Index).Arg    := 0;
         CuBit.Thread_Areas.Discard (Area);
         CuBit.Futex_Locks.Unlock (Slot_Lock);
         return;
      end if;

      if Joinable then
         Handle := (Slot => Index, Generation => Slots (Index).Generation);
      end if;
      CuBit.Futex_Locks.Unlock (Slot_Lock);
      Started := True;
   end Start_Internal;

   procedure Start
     (Entry_Point : not null Entry_Procedure;
      Argument    : Unsigned_64 := 0;
      Started     : out Boolean;
      Stack_Size  : Stack_Size_Bytes := Default_Stack_Bytes)
   is
      Unused : Thread_Handle;
   begin
      Start_Internal
        (Entry_Point        => Entry_Point,
         Argument           => Argument,
         Joinable           => False,
         Isolate_Exceptions => False,
         Stack_Size         => Stack_Size,
         Handle             => Unused,
         Started            => Started);
   end Start;

   procedure Start_Managed
     (Entry_Point        : not null Entry_Procedure;
      Argument           : Unsigned_64 := 0;
      Handle             : out Thread_Handle;
      Started            : out Boolean;
      Isolate_Exceptions : Boolean := True;
      Stack_Size         : Stack_Size_Bytes := Default_Stack_Bytes) is
   begin
      Start_Internal
        (Entry_Point        => Entry_Point,
         Argument           => Argument,
         Joinable           => True,
         Isolate_Exceptions => Isolate_Exceptions,
         Stack_Size         => Stack_Size,
         Handle             => Handle,
         Started            => Started);
   end Start_Managed;

   procedure Join
     (Handle   : in out Thread_Handle;
      Deadline : CuBit.Deadlines.Deadline := CuBit.Deadlines.Forever;
      Exited   : out Boolean)
   is
      Slot_Idx : Natural;
      Gen      : Unsigned_64;
      D_Word   : constant Unsigned_64 := CuBit.Deadlines.Kernel_Word (Deadline);
      Seen     : Unsigned_32;
      Wait_Res : Unsigned_64;
   begin
      Exited := False;
      CuBit.Futex_Locks.Lock (Slot_Lock);
      if Handle.Slot not in Slots'Range
        or else Slots (Handle.Slot).Generation /= Handle.Generation
        or else Slots (Handle.Slot).State /= Running_Joinable
      then
         Handle := No_Thread;
         CuBit.Futex_Locks.Unlock (Slot_Lock);
         return;
      end if;
      Slot_Idx := Handle.Slot;
      Gen      := Handle.Generation;
      CuBit.Futex_Locks.Unlock (Slot_Lock);

      loop
         Seen := CuBit.Atomics.Load_32 (Exit_Words (Slot_Idx)'Address, CuBit.Atomics.Acquire);
         exit when Seen = 0;
         Wait_Res := CuBit.Waits.Futex_Wait
           (Exit_Words (Slot_Idx)'Address, Unsigned_64 (Seen),
            CuBit.Waits.Milliseconds (D_Word));
         if Wait_Res = CuBit.Waits.Futex_Timed_Out or else Wait_Res = CuBit.Waits.Futex_Fault then
            Seen := CuBit.Atomics.Load_32 (Exit_Words (Slot_Idx)'Address, CuBit.Atomics.Acquire);
            exit when Seen = 0;
            return;
         end if;
      end loop;

      CuBit.Futex_Locks.Lock (Slot_Lock);
      if Slots (Slot_Idx).Generation = Gen
        and then Slots (Slot_Idx).State = Running_Joinable
      then
         Slots (Slot_Idx).State  := Free;
         Slots (Slot_Idx).Target := null;
         Slots (Slot_Idx).Arg    := 0;
         Exited := True;
      end if;
      Handle := No_Thread;
      CuBit.Futex_Locks.Unlock (Slot_Lock);
   end Join;

   procedure Detach (Handle : in out Thread_Handle) is
   begin
      CuBit.Futex_Locks.Lock (Slot_Lock);
      if Handle.Slot in Slots'Range
        and then Slots (Handle.Slot).Generation = Handle.Generation
        and then Slots (Handle.Slot).State = Running_Joinable
      then
         if CuBit.Atomics.Load_32 (Exit_Words (Handle.Slot)'Address, CuBit.Atomics.Acquire) = 0 then
            Slots (Handle.Slot).State  := Free;
            Slots (Handle.Slot).Target := null;
            Slots (Handle.Slot).Arg    := 0;
         else
            Slots (Handle.Slot).State := Running_Detached;
         end if;
      end if;
      Handle := No_Thread;
      CuBit.Futex_Locks.Unlock (Slot_Lock);
   end Detach;

end CuBit.Threads;
