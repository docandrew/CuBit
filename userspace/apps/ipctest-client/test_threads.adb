pragma Ada_2022;
with System.Storage_Elements; use System.Storage_Elements;
with CuBit.Kernel_ABI;
with CuBit.Process_Calls;
with Thread_ABI;
with CuBit.Owned_Reservations;
with CuBit.Thread_Areas;
with CuBit.Waits;

package body Test_Threads is
   package ABI renames CuBit.Kernel_ABI;

   Stack_Bytes : constant := 64 * 1024;
   --  A SysV function expects RSP + 8 to be 16-byte aligned at entry.
   Stack_Alignment      : constant := 16;
   Return_Address_Bytes : constant := 8;
   Running : constant Exit_Word := 1;
   Ended   : constant Exit_Word := 0;

   function New_Stack return Stack is
      Base : constant Unsigned_64 := CuBit.Owned_Reservations.Reserve (Stack_Bytes);
   begin
      --  A guard page at the bottom is never committed.
      if Base = 0
        or else not CuBit.Owned_Reservations.Change
                      (Base + ABI.Page_Bytes, Stack_Bytes - ABI.Page_Bytes,
                       CuBit.Owned_Reservations.Commit)
      then
         return (Base => 0);
      end if;
      return (Base => Base);
   end New_Stack;

   function Start
     (Code : Entry_Point; Argument : Unsigned_64; Item : Stack;
      Done : not null access Exit_Word) return Boolean
   is
      Area : Unsigned_64;
   begin
      if Item.Base = 0 then
         return False;
      end if;
      Area := CuBit.Thread_Areas.Create;
      if Area = CuBit.Thread_Areas.No_Area then
         return False;
      end if;
      Done.all := Running;
      if CuBit.Process_Calls.Create_Thread
           (Unsigned_64 (To_Integer (Code.all'Address)),
            ((Item.Base + Stack_Bytes) and not (Stack_Alignment - 1)) - Return_Address_Bytes,
            Argument, Area, Unsigned_64 (To_Integer (Done.all'Address))) = Thread_ABI.Refused
      then
         Done.all := Ended;
         CuBit.Thread_Areas.Discard (Area);
         return False;
      end if;
      return True;
   end Start;

   procedure Join (Done : not null access Exit_Word) is
      Value  : Exit_Word;
      Ignore : Unsigned_64;
   begin
      loop
         Value := Done.all;
         exit when Value = Ended;
         Ignore := CuBit.Waits.Futex_Wait
           (Done.all'Address, Unsigned_64 (Value), CuBit.Waits.Forever_Ms);
      end loop;
   end Join;

   procedure Finish is
   begin
      CuBit.Thread_Areas.Exit_Thread;
   end Finish;
end Test_Threads;
