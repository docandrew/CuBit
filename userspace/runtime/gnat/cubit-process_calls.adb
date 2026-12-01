------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Kernel_Calls;
with CuBit.Owned_Reservations;

package body CuBit.Process_Calls is

   package ABI renames CuBit.Kernel_ABI;

   Hook_Proc : Exit_Hook := null;
   Exiting   : Boolean := False with Atomic;

   procedure Register_Exit_Hook (Hook : Exit_Hook) is
   begin
      Hook_Proc := Hook;
   end Register_Exit_Hook;

   procedure Exit_Process (Code : Exit_Code := Success) is
      Ignore : Unsigned_64;
      H      : constant Exit_Hook := Hook_Proc;
   begin
      if not Exiting then
         Exiting := True;
         if H /= null then
            H.all;
         end if;
      end if;
      --  The kernel never returns from it.
      loop
         Ignore := CuBit.Kernel_Calls.Call (ABI.Exit_Process, Code);
      end loop;
   end Exit_Process;

   procedure Yield is
      Ignore : Unsigned_64;
   begin
      Ignore := CuBit.Kernel_Calls.Call (ABI.Yield);
   end Yield;

   function Grow_Heap (Bytes : Unsigned_64) return Unsigned_64 is
      Base : constant Unsigned_64 := CuBit.Owned_Reservations.Allocate (Bytes);
   begin
      return (if Base = 0 then Heap_Refused else Base);
   end Grow_Heap;

   function Create_Thread
     (Start, Stack, Argument, Thread_Pointer, Exit_Word : Unsigned_64)
     return Unsigned_64
   is (CuBit.Kernel_Calls.Call
         (ABI.Thread_Create, Start, Stack, Argument, Thread_Pointer, Exit_Word));

   procedure Exit_Thread is
      Ignore : Unsigned_64;
   begin
      loop
         Ignore := CuBit.Kernel_Calls.Call (ABI.Thread_Exit);
      end loop;
   end Exit_Thread;

end CuBit.Process_Calls;
