------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Lightweight Ada helper for spawning threads within the current process.
------------------------------------------------------------------------------
pragma Ada_2022;
with System.Storage_Elements; use System.Storage_Elements;
with Thread_ABI;
with CuBit.Kernel_ABI;
with CuBit.Kernel_Calls;
with CuBit.Owned_Reservations;
with CuBit.Thread_Areas;
with CuBit.System_Facts;

package body CuBit.Threads is
   package ABI renames CuBit.Kernel_ABI;

   Maximum_Threads : constant := 16;
   Stack_Bytes : constant := 128 * 1024;
   Stack_Alignment : constant := 16;
   Return_Address_Bytes : constant := 8;

   type Word is mod 2 ** 32 with Atomic, Size => 32;

   type Slot_Record is record
      Target : Entry_Procedure := null;
      Arg    : Unsigned_64 := 0;
      Stack  : Unsigned_64 := 0;
   end record;

   Slots : array (1 .. Maximum_Threads) of Slot_Record;
   --  0 = free (or exited and reusable); 1 = active. Kernel clears to 0 on exit.
   Exit_Words : array (1 .. Maximum_Threads) of aliased Word := [others => 0];

   procedure Trampoline
     (Slot_Index  : Unsigned_64;
      Thread_Slot : CuBit.System_Facts.SP.Thread_Slot)
   with Convention => C, No_Return;

   procedure Trampoline
     (Slot_Index  : Unsigned_64;
      Thread_Slot : CuBit.System_Facts.SP.Thread_Slot)
   is
   begin
      CuBit.System_Facts.Enter_Thread (Thread_Slot);
      if Slot_Index in 1 .. Maximum_Threads then
         declare
            Target : constant Entry_Procedure := Slots (Positive (Slot_Index)).Target;
            Arg    : constant Unsigned_64 := Slots (Positive (Slot_Index)).Arg;
         begin
            if Target /= null then
               Target (Arg);
            end if;
         end;
      end if;
      CuBit.Thread_Areas.Exit_Thread;
   end Trampoline;

   procedure Start
     (Entry_Point : not null Entry_Procedure;
      Argument    : Unsigned_64 := 0;
      Started     : out Boolean)
   is
      Index   : Natural := 0;
      Stack   : Unsigned_64;
      Area    : Unsigned_64;
      Created : Unsigned_64;
      Ignore  : Boolean;
   begin
      Started := False;
      for I in Slots'Range loop
         if Exit_Words (I) = 0 then
            Index := I;
            exit;
         end if;
      end loop;
      if Index = 0 then
         return;
      end if;

      if Slots (Index).Stack /= 0 then
         Stack := Slots (Index).Stack;
      else
         Stack := CuBit.Owned_Reservations.Reserve (Stack_Bytes);
         if Stack = 0 then
            return;
         end if;
         if not CuBit.Owned_Reservations.Change
           (Stack + ABI.Page_Bytes, Stack_Bytes - ABI.Page_Bytes,
            CuBit.Owned_Reservations.Commit)
         then
            Ignore := CuBit.Owned_Reservations.Release (Stack, Stack_Bytes);
            return;
         end if;
         Slots (Index).Stack := Stack;
      end if;

      Area := CuBit.Thread_Areas.Create;
      if Area = CuBit.Thread_Areas.No_Area then
         return;
      end if;

      Slots (Index).Target := Entry_Point;
      Slots (Index).Arg := Argument;
      Exit_Words (Index) := 1;
      Created := CuBit.Kernel_Calls.Call
        (ABI.Thread_Create,
         Unsigned_64 (To_Integer (Trampoline'Address)),
         ((Stack + Stack_Bytes) and not (Stack_Alignment - 1)) - Return_Address_Bytes,
         Unsigned_64 (Index),
         Area,
         Unsigned_64 (To_Integer (Exit_Words (Index)'Address)));
      if Created = Thread_ABI.Refused or else not Thread_ABI.Is_Created (Created) then
         Exit_Words (Index) := 0;
         CuBit.Thread_Areas.Discard (Area);
         return;
      end if;
      Started := True;
   end Start;

end CuBit.Threads;
