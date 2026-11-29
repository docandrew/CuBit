pragma Ada_2022;
with System.Machine_Code; use System.Machine_Code;
with System.Storage_Elements; use System.Storage_Elements;
with CuBit.Handles.Endpoint_Objects;
with CuBit.Process_Calls;

package body Endpoint_Churn_Support is

   package EP renames CuBit.Handles.Endpoint_Objects;
   use type EP.ABI.Outcome;

   Stack_Size : constant := 32 * 1024;

   --  A started thread clears this when it ends (it never does here).
   type Word is mod 2 ** 32 with Atomic, Size => 32;
   Exit_Words : array (1 .. 8) of aliased Word := [others => 0];
   Started : Natural := 0;

   function Read_FS return Unsigned_64 is
      Value : Unsigned_64;
   begin
      Asm ("rdfsbase %0", Outputs => Unsigned_64'Asm_Output ("=r", Value), Volatile => True);
      return Value;
   end Read_FS;

   procedure Churn (Argument : Unsigned_64) is
      pragma Unreferenced (Argument);
      Right : EP.Receive_Right;
   begin
      loop
         if EP.Create (Self, Right) = EP.ABI.Ok then
            if EP.Close (Right) then
               Closes := Closes + 1;
            end if;
         else
            Refused := Refused + 1;
         end if;
      end loop;
   end Churn;

   function Start_Churner return Boolean is
      Base : Unsigned_64;
      Stack : Unsigned_64;
   begin
      if Started = Exit_Words'Last then
         return False;
      end if;
      Base := CuBit.Process_Calls.Grow_Heap (Stack_Size);
      if Base = Unsigned_64'Last or else Base = 0 then
         return False;
      end if;
      Started := Started + 1;
      --  A SysV function expects RSP + 8 to be 16-byte aligned.
      Stack := ((Base + Stack_Size) and not 15) - 8;
      Exit_Words (Started) := 1;
      return CuBit.Process_Calls.Create_Thread
        (Unsigned_64 (To_Integer (Churn'Address)), Stack, 0, Read_FS,
         Unsigned_64 (To_Integer (Exit_Words (Started)'Address))) /= Unsigned_64'Last;
   end Start_Churner;

end Endpoint_Churn_Support;
