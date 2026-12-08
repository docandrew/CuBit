------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with System;
with System.Storage_Elements; use System.Storage_Elements;
with Notification_ABI;
with CuBit.Kernel_ABI; use CuBit.Kernel_ABI;
with CuBit.Kernel_Calls;
with CuBit.Libc_Startup;
with CuBit.Startup_Tables;

package body CuBit.Libc_Activity is

   package NA renames Notification_ABI;

   Seq_Cst : constant Interfaces.C.int := 5;
   function Atomic_Exchange_32 (Where : System.Address; Value : Unsigned_32; Order : Interfaces.C.int)
     return Unsigned_32
   with Import, Convention => Intrinsic, External_Name => "__atomic_exchange_4";
   procedure Atomic_Store_32 (Where : System.Address; Value : Unsigned_32; Order : Interfaces.C.int)
   with Import, Convention => Intrinsic, External_Name => "__atomic_store_4";

   Pending_Wake : aliased Unsigned_32 := 0 with Volatile;
   Activity_Waker : Unsigned_64 := 0 with Volatile;
   Bound_Attempted : aliased Unsigned_32 := 0 with Volatile;

   procedure Ensure_Activity_Waker;

   procedure Ensure_Activity_Waker is
      Self_Proc : Unsigned_64;
      M : aliased Message := (others => <>);
      Tag : Unsigned_64;
      Root : Unsigned_64;
      Ignore : Unsigned_64;
   begin
      if Activity_Waker /= 0 then
         return;
      end if;
      if Atomic_Exchange_32 (Bound_Attempted'Address, 1, Seq_Cst) /= 0 then
         return;
      end if;
      Self_Proc := CuBit.Libc_Startup.Granted
        (CuBit.Startup_Tables.Self_Process_Text, CuBit.Startup_Tables.Process);
      if Self_Proc = 0 then
         return;
      end if;
      M := (Label => NA.Create_Label, Length => 0, others => <>);
      Tag := CuBit.Kernel_Calls.Call
        (Call_Endpoint, Self_Proc, Unsigned_64 (To_Integer (M'Address)), 0, Forever);
      if Tag = 0 or else Tag = Failed or else M.Words (0) /= 0 or else M.Words (1) = 0 then
         return;
      end if;
      Root := M.Words (1);
      M := (Label => NA.Bind_Thread_Label, Length => 0, others => <>);
      Tag := CuBit.Kernel_Calls.Call
        (Call_Endpoint, Root, Unsigned_64 (To_Integer (M'Address)), 0, Forever);
      if Tag = 0 or else Tag = Failed or else M.Words (0) /= 0 then
         Ignore := CuBit.Kernel_Calls.Call (Close_Handle, Root);
         pragma Unreferenced (Ignore);
         return;
      end if;
      M := (Label => NA.Mint_Wake_Label, Length => 2, Words => [1, 0, 0, 0], others => <>);
      Tag := CuBit.Kernel_Calls.Call
        (Call_Endpoint, Root, Unsigned_64 (To_Integer (M'Address)), 0, Forever);
      if Tag /= 0 and then Tag /= Failed and then M.Words (0) = 0 and then M.Words (1) /= 0 then
         Activity_Waker := M.Words (1);
      end if;
   end Ensure_Activity_Waker;

   Microseconds_Per_Millisecond : constant := 1_000;

   function To_Microseconds (Deadline_Ms : Unsigned_64) return Unsigned_64 is
     (if Deadline_Ms = NA.Now or else Deadline_Ms = NA.Forever then Deadline_Ms
      elsif Deadline_Ms > (NA.Forever - 1) / Microseconds_Per_Millisecond then NA.Forever
      else Deadline_Ms * Microseconds_Per_Millisecond);

   function Wait_Activity (Deadline : Unsigned_64) return Interfaces.C.int is
      Result : Unsigned_64;
   begin
      Ensure_Activity_Waker;
      if Atomic_Exchange_32 (Pending_Wake'Address, 0, Seq_Cst) /= 0 then
         return Activity_Work;
      end if;
      Result := CuBit.Kernel_Calls.Call
        (Wait_One, NA.Endpoint_Activity, 0, 0, To_Microseconds (Deadline));
      if Atomic_Exchange_32 (Pending_Wake'Address, 0, Seq_Cst) /= 0 then
         return Activity_Work;
      end if;
      return (if Result = NA.Activity_Work or else Result = NA.Activity_Event
                then Activity_Work
              elsif Result = NA.Activity_Deadline then Activity_Deadline
              else Activity_Unavailable);
   end Wait_Activity;

   procedure Wake_Activity is
      W : constant Unsigned_64 := Activity_Waker;
      Ignore : Unsigned_64;
   begin
      Atomic_Store_32 (Pending_Wake'Address, 1, Seq_Cst);
      if W /= 0 then
         Ignore := CuBit.Kernel_Calls.Call (Wake, NA.Notification, W, NA.Wake_Default);
         pragma Unreferenced (Ignore);
      end if;
   end Wake_Activity;

end CuBit.Libc_Activity;
