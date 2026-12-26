------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.Foundation.Net_Driver is

   package LC renames CuBit.Foundation.Lifecycle;
   package RT renames CuBit.Foundation.Runtime;
   use type CuBit.Messages.Activity_Result;
   use type LC.Configure_Policy;
   use type LC.Missing_Device_Policy;
   use type LC.Readiness_Mode;
   use type RT.Microseconds;

   Quiesced_Flag : Unsigned_32 := 0 with Atomic;
   Active_IRQ    : RT.IRQ_Handle := RT.No_IRQ_Handle;

   procedure Run_Quiesce_Once is
   begin
      if Quiesced_Flag = 0 then
         Quiesced_Flag := 1;
         Quiesce;
         RT.Close_IRQ (Active_IRQ);
      end if;
   end Run_Quiesce_Once;

   procedure Drain_Events (Done : in out Boolean) is
   begin
      if Deliver_Control_Events then
         declare
            Evt       : CuBit.Control_Events.Event;
            Evt_Found : Boolean;
         begin
            loop
               RT.Next_Control_Event (Evt, Evt_Found);
               exit when not Evt_Found or else Done or else RT.Stop_Requested;
               On_Event (Evt, Done);
            end loop;
         end;
      else
         RT.Serve_Control_Events;
      end if;
   end Drain_Events;

   procedure Drain_Requests (Done : in out Boolean) is
      From    : CuBit.Messages.Process_ID;
      Request : CuBit.Messages.Message;
      Found   : Boolean;
   begin
      loop
         RT.Poll_Request (From, Request, Found);
         exit when not Found;
         if Hot_Swap_Stop_Label /= No_Operation
           and then Request.tag.label = Raw_Label (Hot_Swap_Stop_Label)
           and then (Hot_Swap_Stop_Badge = No_Badge
                     or else Request.authorityTag = Raw_Badge (Hot_Swap_Stop_Badge))
         then
            Run_Quiesce_Once;
            RT.Reply_Message (From, Label => Reply_OK_Label, Length => 0);
            Done := True;
         else
            Handle_Request (From, Request, Done);
         end if;
         if Max_Carried_Handles > 0 then
            RT.Drain_Carried_Handles (From, Max_Carried_Handles);
         end if;
         exit when Done or else RT.Stop_Requested;
      end loop;
   end Drain_Requests;

   procedure Emit_Readiness
     (Devmgr : CuBit.Handles.Endpoint;
      Ready  : Boolean)
   is
   begin
      case Readiness is
         when LC.Immediate_Zero_Word =>
            if CuBit.Handles.Valid (Devmgr) then
               RT.Report_Driver_Ready (Devmgr, Ready => Ready);
            end if;
         when LC.Custom_Report =>
            Send_Readiness (Ready);
         when LC.Deferred_From_Loop | LC.No_Ready_Endpoint =>
            null;
      end case;
   end Emit_Readiness;

   procedure Run_Retained_Wait_Loop is
      Now      : Milliseconds;
      Deadline : Milliseconds;
      Activity : CuBit.Messages.Activity_Result;
      Done     : Boolean := False;
   begin
      while not Done and then not RT.Stop_Requested loop
         Drain_Events (Done);
         exit when Done or else RT.Stop_Requested;
         Now := RT.Now_Ms;
         Deadline :=
           (if Now <= Milliseconds'Last - 5_000 then Now + 5_000
            else Milliseconds'Last);
         Activity := RT.Wait_Activity_Until (Deadline);
         if Activity = CuBit.Messages.Unavailable then
            RT.Sleep_Fallback (50);
         end if;
      end loop;
   end Run_Retained_Wait_Loop;

   procedure Run
     (Devmgr       : CuBit.Handles.Endpoint     := CuBit.Handles.No_Endpoint;
      Registration : CuBit.Handles.Notification := CuBit.Handles.No_Notification)
   is
      Present             : Boolean := False;
      IRQ_Cap             : CuBit.Handles.Interrupt := CuBit.Handles.No_Interrupt;
      IRQ_Count           : Positive := 1;
      Reg_OK              : Boolean := False;
      Done                : Boolean := False;
      From                : CuBit.Messages.Process_ID := CuBit.Messages.No_Process;
      Request             : CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Found               : Boolean;
      IRQ_Bits            : Unsigned_64;
      Did_Work            : Boolean;
      Work_Found          : Boolean;
      Woke                : Boolean := True;
      Last_Activity_Ticks : RT.TSC_Ticks := 0;
      Sleep_Now_Ms        : Milliseconds;
      Deadline            : Milliseconds;
      Activity            : CuBit.Messages.Activity_Result;
   begin
      Quiesced_Flag := 0;
      Active_IRQ := RT.No_IRQ_Handle;

      if Route_Console_To_Logstore then
         RT.Route_Logstore;
      end if;

      RT.Register_Stop (Run_Quiesce_Once'Unrestricted_Access);

      if Max_Carried_Handles > 0 then
         RT.Accept_Carried_Handles (Max_Carried_Handles);
      end if;

      RT.Calibrate_Busy_Poll;

      if Configure_Mode = LC.Wait_Configure_IPC then
         declare
            Has_Cfg          : Boolean := False;
            Cfg_Deadline     : Milliseconds := RT.Wait_Forever_Ms;
            Cfg_OK           : Boolean := False;
            Cfg_IRQ          : CuBit.Handles.Interrupt := CuBit.Handles.No_Interrupt;
            Cfg_IRQ_Count    : Positive := 1;
            Bind_Thread      : Boolean := True;
            Send_Reply       : Boolean := False;
            Reply_Label      : Operation_Label := Reply_OK_Label;
            IRQ_Before_Reply : Boolean := False;
            Now              : Milliseconds;
         begin
            if Configure_Timeout_Ms /= RT.Wait_Forever_Ms then
               Now := RT.Now_Ms;
               Cfg_Deadline :=
                 (if Now <= Milliseconds'Last - Configure_Timeout_Ms
                  then Now + Configure_Timeout_Ms
                  else Milliseconds'Last);
            end if;

            loop
               Drain_Events (Done);
               exit when Done or else RT.Stop_Requested;

               RT.Poll_Request (From, Request, Found);
               if Found then
                  Has_Cfg := True;
                  exit;
               end if;

               if Cfg_Deadline /= RT.Wait_Forever_Ms
                 and then RT.Now_Ms >= Cfg_Deadline
               then
                  exit;
               end if;

               Activity := RT.Wait_Activity_Until (Cfg_Deadline);
               if Activity = CuBit.Messages.Unavailable then
                  RT.Sleep_Fallback (10);
               end if;
            end loop;

            if Done or else RT.Stop_Requested then
               Run_Quiesce_Once;
               return;
            end if;

            Configure_And_Bind
              (Has_Config            => Has_Cfg,
               From                  => From,
               Request               => Request,
               Config_OK             => Cfg_OK,
               IRQ                   => Cfg_IRQ,
               IRQ_Count             => Cfg_IRQ_Count,
               Bind_IRQ_To_Thread    => Bind_Thread,
               Send_Reply            => Send_Reply,
               Reply_Label           => Reply_Label,
               Bind_IRQ_Before_Reply => IRQ_Before_Reply);

            if Has_Cfg and then Max_Carried_Handles > 0 then
               RT.Drain_Carried_Handles (From, Max_Carried_Handles);
            end if;

            if IRQ_Before_Reply and then CuBit.Handles.Valid (Cfg_IRQ) then
               Active_IRQ := RT.Open_IRQ
                 (Cfg_IRQ, Count => Cfg_IRQ_Count, Bind_To_Thread => Bind_Thread);
            end if;

            if Has_Cfg and then Send_Reply then
               RT.Reply_Message (From, Label => Reply_Label, Length => 0);
            end if;

            if not IRQ_Before_Reply
              and then not RT.Is_IRQ_Open (Active_IRQ)
              and then CuBit.Handles.Valid (Cfg_IRQ)
            then
               Active_IRQ := RT.Open_IRQ
                 (Cfg_IRQ, Count => Cfg_IRQ_Count, Bind_To_Thread => Bind_Thread);
            end if;

            if not Cfg_OK and then Missing_Policy = LC.Exit_On_Missing then
               Emit_Readiness (Devmgr, Ready => False);
               Run_Quiesce_Once;
               return;
            end if;
         end;
      end if;

      Probe_And_Init (Present, IRQ_Cap, IRQ_Count);

      if RT.Stop_Requested then
         Run_Quiesce_Once;
         return;
      end if;

      if not Present then
         case Missing_Policy is
            when LC.Exit_On_Missing =>
               Emit_Readiness (Devmgr, Ready => False);
               Run_Quiesce_Once;
               return;
            when LC.Wait_Retained =>
               Emit_Readiness (Devmgr, Ready => False);
               Run_Retained_Wait_Loop;
               Run_Quiesce_Once;
               return;
            when LC.Serve_Faulted_State =>
               null;
         end case;
      end if;

      if Present
        and then not RT.Is_IRQ_Open (Active_IRQ)
        and then CuBit.Handles.Valid (IRQ_Cap)
      then
         Active_IRQ := RT.Open_IRQ (IRQ_Cap, Count => IRQ_Count, Bind_To_Thread => True);
      end if;

      if Service_Role /= No_Role then
         RT.Register_Service (Service_Role, Registration, Reg_OK);
         if not Reg_OK then
            Emit_Readiness (Devmgr, Ready => False);
            Run_Quiesce_Once;
            return;
         end if;
      end if;

      Emit_Readiness (Devmgr, Ready => True);
      Last_Activity_Ticks := RT.Busy_Now;

      --  Hot-path loop: RT.Now_Ms and RT.Poll_Request stay strictly OFF the
      --  Poll_Data_Plane + Poll_While_Busy loop (SPEC §2.4).
      loop
         exit when Done or else RT.Stop_Requested;

         Drain_Events (Done);
         exit when Done or else RT.Stop_Requested;

         Did_Work := False;

         if Woke then
            Woke := False;
            Drain_Requests (Done);
            exit when Done or else RT.Stop_Requested;
            Slow_Tick (RT.Now_Ms, Done);
            exit when Done or else RT.Stop_Requested;
         end if;

         if RT.Is_IRQ_Open (Active_IRQ) then
            IRQ_Bits := RT.Poll_IRQ (Active_IRQ);
            if IRQ_Bits /= 0 then
               Did_Work := True;
               On_IRQ (IRQ_Bits, Done);
               exit when Done or else RT.Stop_Requested;
            end if;
         end if;

         declare
            DP_Worked : Boolean := False;
         begin
            Poll_Data_Plane (DP_Worked, Done);
            if DP_Worked then
               Did_Work := True;
            end if;
         end;
         exit when Done or else RT.Stop_Requested;

         if Did_Work then
            Last_Activity_Ticks := RT.Busy_Now;
         else
            --  NAPI-style hybrid interrupt-when-idle / poll-when-busy window:
            --  keep spinning for Poll_While_Busy_Window_Us (typically 50 us)
            --  after the last activity so packet/TX bursts drain in userspace,
            --  suppressing hardware DMA interrupt storms, VM-exits, and
            --  cross-CPU IPIs/syscalls. Quick_Work_Pending checks TX completion
            --  descriptors alongside RX/TX rings so completions are reclaimed
            --  without waiting on TX IRQs.
            if Poll_While_Busy_Window_Us > 0 then
               while not Done
                 and then not RT.Stop_Requested
                 and then RT.Busy_Within (Last_Activity_Ticks, Poll_While_Busy_Window_Us)
               loop
                  if Use_Quick_Work_Pending then
                     if Quick_Work_Pending then
                        Did_Work := True;
                        Last_Activity_Ticks := RT.Busy_Now;
                        exit;
                     end if;
                  else
                     declare
                        Spin_Worked : Boolean := False;
                     begin
                        Poll_Data_Plane (Spin_Worked, Done);
                        if Spin_Worked then
                           Did_Work := True;
                           Last_Activity_Ticks := RT.Busy_Now;
                           exit;
                        end if;
                     end;
                  end if;
                  RT.Relax;
               end loop;
               exit when Done or else RT.Stop_Requested;
            end if;

            if not Did_Work then
               --  Burst went quiet: arm shared-memory doorbells and hardware
               --  interrupts with a Full_Barrier + final recheck (Dekker
               --  protocol) before sleeping at 0% CPU when idle.
               Arm_Doorbell_And_Recheck (Work_Found);
               if Work_Found then
                  Last_Activity_Ticks := RT.Busy_Now;
               else
                  Sleep_Now_Ms := (if Needs_Deadline_Clock then RT.Now_Ms else 0);
                  Deadline := Next_Deadline (Sleep_Now_Ms);
                  Activity := RT.Wait_Activity_Until (Deadline);
                  Woke := True;
                  --  Refresh Last_Activity_Ticks on sleep wake so an IRQ or
                  --  netstack TX doorbell wake immediately opens a fresh
                  --  Poll_While_Busy window for follow-up packets/completions.
                  if Poll_While_Busy_Window_Us > 0 then
                     Last_Activity_Ticks := RT.Busy_Now;
                  end if;
                  if Activity = CuBit.Messages.Unavailable then
                     RT.Sleep_Fallback (10);
                  end if;
               end if;
            end if;
         end if;
      end loop;

      Run_Quiesce_Once;
   end Run;

end CuBit.Foundation.Net_Driver;
