------------------------------------------------------------------------------
--  CuBit userspace runtime: protected objects without entries.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces;
with System.Machine_Code;
with CuBit.Atomics;
with CuBit.Futex_Locks;

package body System.Tasking.Protected_Objects is
   use type Interfaces.Unsigned_64;

   No_Owner : constant Interfaces.Unsigned_64 := 0;

   function Current_Thread_Id return Interfaces.Unsigned_64;
   function Current_Thread_Id return Interfaces.Unsigned_64 is
      FS : Interfaces.Unsigned_64;
   begin
      System.Machine_Code.Asm
        ("rdfsbase %0",
         Outputs  => Interfaces.Unsigned_64'Asm_Output ("=r", FS),
         Volatile => True);
      return (if FS = No_Owner then 1 else FS);
   end Current_Thread_Id;

   function Get_Ceiling
     (Object : Protection_Access) return System.Any_Priority is
   begin
      return Object.Ceiling;
   end Get_Ceiling;

   procedure Initialize_Protection
     (Object           : Protection_Access;
      Ceiling_Priority : Integer) is
   begin
      Object.Ceiling :=
        (if Ceiling_Priority in System.Any_Priority
         then Ceiling_Priority else System.Any_Priority'Last);
      CuBit.Atomics.Store_32
        (Object.Lock_State'Address, 0, CuBit.Atomics.Relaxed);
      CuBit.Atomics.Store_64
        (Object.Owner_Thread'Address, No_Owner, CuBit.Atomics.Relaxed);
   end Initialize_Protection;

   procedure Finalize_Protection (Object : in out Protection) is
   begin
      CuBit.Atomics.Store_32
        (Object.Lock_State'Address, 0, CuBit.Atomics.Relaxed);
      CuBit.Atomics.Store_64
        (Object.Owner_Thread'Address, No_Owner, CuBit.Atomics.Relaxed);
   end Finalize_Protection;

   procedure Lock (Object : Protection_Access) is
      Me : constant Interfaces.Unsigned_64 := Current_Thread_Id;
   begin
      if CuBit.Atomics.Load_64
           (Object.Owner_Thread'Address, CuBit.Atomics.Relaxed) = Me
      then
         raise Program_Error;
      end if;
      CuBit.Futex_Locks.Lock_Word (Object.Lock_State'Address);
      CuBit.Atomics.Store_64
        (Object.Owner_Thread'Address, Me, CuBit.Atomics.Relaxed);
   end Lock;

   procedure Lock_Read_Only (Object : Protection_Access) is
   begin
      Lock (Object);
   end Lock_Read_Only;

   procedure Set_Ceiling
     (Object : Protection_Access;
      Prio   : System.Any_Priority) is
   begin
      Object.Ceiling := Prio;
   end Set_Ceiling;

   procedure Unlock (Object : Protection_Access) is
   begin
      CuBit.Atomics.Store_64
        (Object.Owner_Thread'Address, No_Owner, CuBit.Atomics.Relaxed);
      CuBit.Futex_Locks.Unlock_Word (Object.Lock_State'Address);
   end Unlock;

end System.Tasking.Protected_Objects;
