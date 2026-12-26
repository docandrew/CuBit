------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.Foundation.Audio_Driver is

   package LC renames CuBit.Foundation.Lifecycle;
   package RT renames CuBit.Foundation.Runtime;
   use type CuBit.Messages.Activity_Result;
   use type LC.Missing_Device_Policy;
   use type LC.Readiness_Mode;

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
            RT.Sleep_Fallback (Fallback_Period);
         end if;
      end loop;
   end Run_Retained_Wait_Loop;

   procedure Run
     (Devmgr             : CuBit.Handles.Endpoint     := CuBit.Handles.No_Endpoint;
      Registration       : CuBit.Handles.Notification := CuBit.Handles.No_Notification;
      Realtime_Authority : CuBit.Handles.Scheduling   := CuBit.Handles.No_Scheduling)
   is
      Present     : Boolean := False;
      IRQ_Cap     : CuBit.Handles.Interrupt := CuBit.Handles.No_Interrupt;
      IRQ_Count   : Positive := 1;
      RT_OK       : Boolean := False;
      Reg_OK      : Boolean := False;
      Done        : Boolean := False;
      From        : CuBit.Messages.Process_ID;
      Request     : CuBit.Messages.Message;
      Found       : Boolean;
      IRQ_Bits    : Unsigned_64;
      Did_Work    : Boolean;
      Woke_Poll   : Boolean := False;
      Now         : Milliseconds;
      Deadline    : Milliseconds;
      Poll_Limit  : Milliseconds;
      Activity    : CuBit.Messages.Activity_Result;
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

      if Reserve_Realtime and then CuBit.Handles.Valid (Realtime_Authority) then
         RT.Reserve_Realtime (Period_Us, Budget_Us, Realtime_Authority, RT_OK);
         if not RT_OK and then Realtime_Required then
            Emit_Readiness (Devmgr, Ready => False);
            Run_Quiesce_Once;
            return;
         end if;
      elsif Realtime_Required then
         Emit_Readiness (Devmgr, Ready => False);
         Run_Quiesce_Once;
         return;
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

      if Present and then CuBit.Handles.Valid (IRQ_Cap) then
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

      loop
         exit when Done or else RT.Stop_Requested;

         Drain_Events (Done);
         exit when Done or else RT.Stop_Requested;

         Did_Work := False;

         if RT.Is_IRQ_Open (Active_IRQ) then
            IRQ_Bits := RT.Poll_IRQ (Active_IRQ);
            if IRQ_Bits /= 0 then
               Did_Work := True;
               On_IRQ (IRQ_Bits, Done);
               exit when Done or else RT.Stop_Requested;
            end if;
         elsif Woke_Poll and then Stream_Active then
            Woke_Poll := False;
            Did_Work := True;
            Now := RT.Now_Ms;
            On_Polled_Period (Now, Done);
            exit when Done or else RT.Stop_Requested;
         end if;
         Woke_Poll := False;

         RT.Poll_Request (From, Request, Found);
         if Found then
            Did_Work := True;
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
         end if;

         if not Did_Work then
            Now := RT.Now_Ms;
            Deadline := Next_Deadline (Now);
            if not RT.Is_IRQ_Open (Active_IRQ) and then Stream_Active then
               Poll_Limit :=
                 (if Now <= Milliseconds'Last - Fallback_Period
                  then Now + Fallback_Period
                  else Milliseconds'Last);
               if Poll_Limit < Deadline then
                  Deadline := Poll_Limit;
               end if;
            end if;
            Activity := RT.Wait_Activity_Until (Deadline);
            if not RT.Is_IRQ_Open (Active_IRQ) and then Stream_Active then
               Woke_Poll := True;
            end if;
            if Activity = CuBit.Messages.Unavailable then
               RT.Sleep_Fallback (Fallback_Period);
            end if;
         end if;
      end loop;

      Run_Quiesce_Once;
   end Run;

end CuBit.Foundation.Audio_Driver;
