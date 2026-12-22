------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Lock-free SPSC ring + notification-driven background worker for CuBit.UI.
--  UI thread is the sole producer of Jobs and sole consumer of Results;
--  worker thread is the sole consumer of Jobs and sole producer of Results.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Handles.Notifications;
with CuBit.UI.App;

package body CuBit.UI.Async_Worker is
   package N renames CuBit.Handles.Notifications;

   Ring_Size : constant Positive := Queue_Capacity + 1;
   subtype Ring_Index is Natural range 0 .. Ring_Size - 1;

   Job_Ring    : array (Ring_Index) of Job_Type := [others => Empty_Job];
   Job_Head    : Natural := 0 with Atomic;
   Job_Tail    : Natural := 0 with Atomic;

   Res_Ring    : array (Ring_Index) of Result_Type := [others => Empty_Result];
   Res_Head    : Natural := 0 with Atomic;
   Res_Tail    : Natural := 0 with Atomic;

   Work_Notif  : N.Waitable := N.No_Waitable;
   Work_Waker  : N.Waker := N.No_Waker;

   Running         : Boolean := False with Atomic;
   Stop_Req        : Boolean := False with Atomic;
   Submitted_Count : Unsigned_64 := 0 with Atomic;
   Completed_Count : Unsigned_64 := 0 with Atomic;

   function Next_Idx (I : Natural) return Natural is
     (if I + 1 >= Ring_Size then 0 else I + 1);

   procedure Worker_Loop (Arg : Unsigned_64) is
      pragma Unreferenced (Arg);
      Wait_Bits : Unsigned_64;
      pragma Unreferenced (Wait_Bits);
      Cur_Job  : Job_Type;
      Cur_Res  : Result_Type;
   begin
      while not Stop_Req loop
         declare
            H : constant Natural := Job_Head;
            T : constant Natural := Job_Tail;
         begin
            if H /= T then
               Cur_Job := Job_Ring (H);
               Job_Head := Next_Idx (H);

               Cur_Res := Empty_Result;
               Execute (Cur_Job, Cur_Res);

               --  Publish result into bounded completion ring (drop oldest slot
               --  only if UI hasn't drained; never stall the worker forever).
               declare
                  RH    : constant Natural := Res_Head;
                  RT    : constant Natural := Res_Tail;
                  Nxt_T : constant Natural := Next_Idx (RT);
               begin
                  if Nxt_T /= RH then
                     Res_Ring (RT) := Cur_Res;
                     Res_Tail := Nxt_T;
                  end if;
               end;

               Completed_Count := Completed_Count + 1;
               CuBit.UI.App.Wake_UI;
            else
               --  0% idle CPU sleep until Submit or Stop wakes Work_Waker.
               Wait_Bits := N.Wait (Work_Notif, N.Forever);
            end if;
         end;
      end loop;
      Running := False;
   end Worker_Loop;

   procedure Start (Started : out Boolean) is
      OK      : Boolean := False;
      Outc    : N.ABI.Outcome;
      pragma Unreferenced (Outc);
   begin
      if Running then
         Started := True;
         return;
      end if;

      Stop_Req := False;
      Job_Head := 0;
      Job_Tail := 0;
      Res_Head := 0;
      Res_Tail := 0;
      Submitted_Count := 0;
      Completed_Count := 0;

      if not N.Valid (Work_Notif) then
         Outc := N.Create (N.Own_Process, Work_Notif);
         if not N.Valid (Work_Notif) then
            Started := False;
            return;
         end if;
         Outc := N.Mint_Waker (Work_Notif, Badge => 1, Grant => False, Result => Work_Waker);
         if not N.Valid (Work_Waker) then
            Started := False;
            return;
         end if;
      end if;

      Running := True;
      CuBit.Threads.Start (Worker_Entry, 0, OK, Stack_Size => Stack_Bytes);
      if not OK then
         Running := False;
      end if;
      Started := OK;
   end Start;

   procedure Stop is
      Ignored : Unsigned_64;
      pragma Unreferenced (Ignored);
   begin
      Stop_Req := True;
      if N.Valid (Work_Waker) then
         Ignored := N.Wake (Work_Waker);
      end if;
   end Stop;

   procedure Submit (Job : Job_Type; Accepted : out Boolean) is
      H       : constant Natural := Job_Head;
      T       : constant Natural := Job_Tail;
      Nxt_T   : constant Natural := Next_Idx (T);
      Ignored : Unsigned_64;
      pragma Unreferenced (Ignored);
   begin
      if not Running or else Stop_Req or else Nxt_T = H then
         Accepted := False;
         return;
      end if;
      Job_Ring (T) := Job;
      Job_Tail := Nxt_T;
      Submitted_Count := Submitted_Count + 1;
      if N.Valid (Work_Waker) then
         Ignored := N.Wake (Work_Waker);
      end if;
      Accepted := True;
   end Submit;

   procedure Take_Result (Result : out Result_Type; Available : out Boolean) is
      H : constant Natural := Res_Head;
      T : constant Natural := Res_Tail;
   begin
      if H = T then
         Result := Empty_Result;
         Available := False;
         return;
      end if;
      Result := Res_Ring (H);
      Res_Head := Next_Idx (H);
      Available := True;
   end Take_Result;

   function Is_Running return Boolean is (Running);
   function Pending_Count return Natural is
      S : constant Unsigned_64 := Submitted_Count;
      C : constant Unsigned_64 := Completed_Count;
   begin
      return (if S >= C then Natural (Unsigned_64'Min (Unsigned_64 (Natural'Last), S - C)) else 0);
   end Pending_Count;
   function Is_Busy return Boolean is (Pending_Count > 0);

end CuBit.UI.Async_Worker;
