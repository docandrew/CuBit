pragma Ada_2022;
with System.Machine_Code; use System.Machine_Code;
with System.Storage_Elements; use System.Storage_Elements;
with CuBit.Monotonic;
with CuBit.Process_Calls;

package body Memory_Objects_Check_Support is

   Stack_Size : constant := 32 * 1024;
   --  Create_Thread's join word (unused: the thread never joins).
   Exit_Word : aliased Unsigned_32 := 1 with Volatile;

   function Read_FS return Unsigned_64 is
      Value : Unsigned_64;
   begin
      Asm ("rdfsbase %0", Outputs => Unsigned_64'Asm_Output ("=r", Value), Volatile => True);
      return Value;
   end Read_FS;

   function Spawn (Code : Entry_Point; Argument : Unsigned_64) return Boolean is
      Base : constant Unsigned_64 := CuBit.Process_Calls.Grow_Heap (Stack_Size);
      Stack : Unsigned_64;
   begin
      if Base = Unsigned_64'Last or else Base = 0 then
         return False;
      end if;
      --  A SysV function expects RSP + 8 to be 16-byte aligned.
      Stack := ((Base + Stack_Size) and not 15) - 8;
      return CuBit.Process_Calls.Create_Thread
        (Unsigned_64 (To_Integer (Code.all'Address)), Stack, Argument, Read_FS,
         Unsigned_64 (To_Integer (Exit_Word'Address))) /= Unsigned_64'Last;
   end Spawn;

   function Now_Us return Unsigned_64 is (CuBit.Monotonic.Microseconds);

   procedure Exit_Mid_Close (Argument : Unsigned_64) is
      Until_Us : Unsigned_64;
   begin
      while not Closing loop
         CuBit.Process_Calls.Yield;
      end loop;
      Until_Us := Now_Us + Argument;
      while Now_Us < Until_Us loop
         null;
      end loop;
      CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Success);
   end Exit_Mid_Close;

end Memory_Objects_Check_Support;
