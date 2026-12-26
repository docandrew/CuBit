------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Exceptions;
with CuBit.Deadlines.Clock;
with CuBit.Futex_Locks;
with CuBit.Handles.Notifications;
with CuBit.Messages;
with CuBit.Threads;

package body Desktop_Async_Worker with SPARK_Mode => Off is
   package N renames CuBit.Handles.Notifications;
   use type N.ABI.Outcome;

   Queue_Lock     : CuBit.Futex_Locks.Mutex;
   Work_Available : CuBit.Futex_Locks.Condvar;
   Main_Waker     : N.Waker := N.No_Waker;
   Worker_Handle  : CuBit.Threads.Thread_Handle := CuBit.Threads.No_Thread;
   Worker_Started : Boolean := False;
   Stop_Flag      : Boolean := False;

   type Pending_Array is array (Job_ID) of Boolean;
   type Handler_Array is array (Job_ID) of Step_Procedure;

   Pending_Bits : Pending_Array := [others => False];
   Ready_Bits   : Pending_Array := [others => False];
   Handlers     : Handler_Array := [others => null];

   Lane2_Jobs : constant array (0 .. 5) of Job_ID :=
     [Job_Launch_Refresh, Job_Trust_Refresh, Job_Power_Refresh,
      Job_Network_Watch, Job_Config_Sync, Job_Desktop_Icons_Refresh];
   Lane2_Cursor : Natural range 0 .. 5 := 0;

   procedure Log_Worker_Error (Where : String; E : Ada.Exceptions.Exception_Occurrence) is
   begin
      declare
         Msg : constant String := Where & ": " & Ada.Exceptions.Exception_Information (E);
      begin
         CuBit.Messages.debugPrint (Msg & ASCII.LF);
      end;
   exception
      when others =>
         null;
   end Log_Worker_Error;

   procedure Pick_Next_Job_Locked
     (Found : out Boolean;
      Job   : out Job_ID;
      Step  : out Step_Procedure)
   is
   begin
      Found := False;
      Job := Job_Child_Ops;
      Step := null;

      --  Lane 0: Control & Lifecycle (highest priority)
      for J in Job_Child_Ops .. Job_Process_List loop
         if Pending_Bits (J) and then Handlers (J) /= null then
            Found := True;
            Job := J;
            Step := Handlers (J);
            return;
         end if;
      end loop;

      --  Lane 1: Interactive User Actions & Startup Assets (medium priority)
      for J in Job_Launch .. Job_Startup_Assets loop
         if Pending_Bits (J) and then Handlers (J) /= null then
            Found := True;
            Job := J;
            Step := Handlers (J);
            return;
         end if;
      end loop;

      --  Lane 2: Coalesced Background Refreshes (lowest priority, round-robin)
      for Offset in 0 .. 5 loop
         declare
            Idx : constant Natural := (Lane2_Cursor + Offset) mod 6;
            J   : constant Job_ID := Lane2_Jobs (Idx);
         begin
            if Pending_Bits (J) and then Handlers (J) /= null then
               Found := True;
               Job := J;
               Step := Handlers (J);
               Lane2_Cursor := (Idx + 1) mod 6;
               return;
            end if;
         end;
      end loop;
   end Pick_Next_Job_Locked;

   procedure Worker_Loop (Argument : Unsigned_64) is
      pragma Unreferenced (Argument);
      Found       : Boolean;
      Chosen      : Job_ID;
      Step        : Step_Procedure;
      More_Work   : Boolean;
      Notify_Main : Boolean;
   begin
      loop
         CuBit.Futex_Locks.Lock (Queue_Lock);
         loop
            exit when Stop_Flag;
            Pick_Next_Job_Locked (Found, Chosen, Step);
            exit when Found;
            CuBit.Futex_Locks.Wait (Work_Available, Queue_Lock);
         end loop;
         if Stop_Flag then
            CuBit.Futex_Locks.Unlock (Queue_Lock);
            exit;
         end if;
         Pending_Bits (Chosen) := False;
         CuBit.Futex_Locks.Unlock (Queue_Lock);

         More_Work := False;
         Notify_Main := False;
         begin
            Step (More_Work, Notify_Main);
         exception
            when E : others =>
               More_Work := False;
               Notify_Main := False;
               Log_Worker_Error ("desktop: async worker job " & Job_ID'Image (Chosen), E);
         end;

         if More_Work then
            CuBit.Futex_Locks.Lock (Queue_Lock);
            Pending_Bits (Chosen) := True;
            CuBit.Futex_Locks.Unlock (Queue_Lock);
         end if;
         if Notify_Main then
            Wake_Main;
         end if;
      end loop;
   end Worker_Loop;

   procedure Start is
      Started : Boolean := False;
   begin
      CuBit.Futex_Locks.Lock (Queue_Lock);
      if Worker_Started then
         CuBit.Futex_Locks.Unlock (Queue_Lock);
         return;
      end if;
      if not N.Valid (Main_Waker) then
         if N.Mint_Thread_Waker (Worker_Wake_Badge, Grant => False, Result => Main_Waker) /= N.ABI.Ok then
            CuBit.Futex_Locks.Unlock (Queue_Lock);
            return;
         end if;
      end if;
      Stop_Flag := False;
      CuBit.Threads.Start_Managed
        (Worker_Loop'Access, 0, Worker_Handle, Started, Isolate_Exceptions => True);
      Worker_Started := Started;
      CuBit.Futex_Locks.Unlock (Queue_Lock);
   end Start;

   procedure Stop is
      Exited : Boolean := False;
   begin
      CuBit.Futex_Locks.Lock (Queue_Lock);
      if not Worker_Started then
         CuBit.Futex_Locks.Unlock (Queue_Lock);
         return;
      end if;
      Worker_Started := False;
      Stop_Flag := True;
      CuBit.Futex_Locks.Broadcast (Work_Available);
      CuBit.Futex_Locks.Unlock (Queue_Lock);

      CuBit.Threads.Join (Worker_Handle, CuBit.Deadlines.Clock.After (250), Exited);
      if not Exited then
         CuBit.Threads.Detach (Worker_Handle);
      end if;
   end Stop;

   function Ready return Boolean is
      Result : Boolean;
   begin
      CuBit.Futex_Locks.Lock (Queue_Lock);
      Result := Worker_Started and then not Stop_Flag;
      CuBit.Futex_Locks.Unlock (Queue_Lock);
      return Result;
   end Ready;

   procedure Register_Handler
     (Job  : Job_ID;
      Step : not null Step_Procedure)
   is
   begin
      CuBit.Futex_Locks.Lock (Queue_Lock);
      Handlers (Job) := Step;
      CuBit.Futex_Locks.Unlock (Queue_Lock);
   end Register_Handler;

   procedure Register_Handler_Locked
     (Job  : Job_ID;
      Step : not null Step_Procedure)
   is
   begin
      Handlers (Job) := Step;
   end Register_Handler_Locked;

   procedure Lock is
   begin
      CuBit.Futex_Locks.Lock (Queue_Lock);
      Lock_Held := True;
   end Lock;

   procedure Unlock is
   begin
      Lock_Held := False;
      CuBit.Futex_Locks.Unlock (Queue_Lock);
   end Unlock;

   procedure Signal_Work is
   begin
      CuBit.Futex_Locks.Signal (Work_Available);
   end Signal_Work;

   procedure Set_Pending_Locked (Job : Job_ID; Pending : Boolean := True) is
   begin
      Pending_Bits (Job) := Pending;
      if Pending then
         CuBit.Futex_Locks.Signal (Work_Available);
      end if;
   end Set_Pending_Locked;

   procedure Set_Ready_Locked (Job : Job_ID; Is_Ready : Boolean) is
   begin
      Ready_Bits (Job) := Is_Ready;
   end Set_Ready_Locked;

   function Has_Ready return Boolean is
      Result : Boolean := False;
   begin
      CuBit.Futex_Locks.Lock (Queue_Lock);
      for J in Job_ID loop
         if Ready_Bits (J) then
            Result := True;
            exit;
         end if;
      end loop;
      CuBit.Futex_Locks.Unlock (Queue_Lock);
      return Result;
   end Has_Ready;

   function Higher_Priority_Pending (Above_Lane : Priority_Lane) return Boolean is
      Result : Boolean := False;
   begin
      if Above_Lane = Lane_Control then
         return False;
      end if;
      CuBit.Futex_Locks.Lock (Queue_Lock);
      for J in Job_Child_Ops .. Job_Process_List loop
         if Pending_Bits (J) then
            Result := True;
            exit;
         end if;
      end loop;
      if not Result and then Above_Lane = Lane_Background then
         for J in Job_Launch .. Job_Desktop_Icons_Cmd loop
            if Pending_Bits (J) then
               Result := True;
               exit;
            end if;
         end loop;
      end if;
      CuBit.Futex_Locks.Unlock (Queue_Lock);
      return Result;
   end Higher_Priority_Pending;

   procedure Wake_Main is
      Ignored : Unsigned_64;
      pragma Unreferenced (Ignored);
   begin
      if N.Valid (Main_Waker) then
         Ignored := N.Wake (Main_Waker);
      end if;
   end Wake_Main;
end Desktop_Async_Worker;
