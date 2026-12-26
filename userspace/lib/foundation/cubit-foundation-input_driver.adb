------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.Foundation.Input_Driver is

   package LC renames CuBit.Foundation.Lifecycle;
   package RT renames CuBit.Foundation.Runtime;
   use type CuBit.Messages.Activity_Result;
   use type LC.Configure_Policy;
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
            RT.Sleep_Fallback (Sleep_Fallback_Ms);
         end if;
      end loop;
   end Run_Retained_Wait_Loop;

   procedure Run
     (Devmgr            : CuBit.Handles.Endpoint     := CuBit.Handles.No_Endpoint;
      Registration      : CuBit.Handles.Notification := CuBit.Handles.No_Notification;
      Urgency_Authority : CuBit.Handles.Scheduling   := CuBit.Handles.No_Scheduling)
   is
      Present       : Boolean := False;
      IRQ_1_Cap     : CuBit.Handles.Interrupt := CuBit.Handles.No_Interrupt;
      IRQ_1_Count   : Positive := 1;
      IRQ_2_Cap     : CuBit.Handles.Interrupt := CuBit.Handles.No_Interrupt;
      IRQ_2_Badge   : RT.IRQ_Badge := RT.Default_IRQ_Badge;
      Attached_2    : Boolean;
      pragma Unreferenced (Attached_2);
      Urgency_OK    : Boolean := False;
      Reg_OK        : Boolean := False;
      Done          : Boolean := False;
      From          : CuBit.Messages.Process_ID := CuBit.Messages.No_Process;
      Request       : CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Found         : Boolean;
      IRQ_Bits      : Unsigned_64;
      Did_Work      : Boolean;
      Tick_Worked   : Boolean;
      Sleep_Allowed : Boolean;
      Now           : Milliseconds;
      Deadline      : Milliseconds;
      Activity      : CuBit.Messages.Activity_Result;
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

      if Reserve_Urgency and then CuBit.Handles.Valid (Urgency_Authority) then
         RT.Reserve_Interactive_Input (Urgency_Authority, Urgency_OK);
         if not Urgency_OK and then Urgency_Required then
            Emit_Readiness (Devmgr, Ready => False);
            Run_Quiesce_Once;
            return;
         end if;
      elsif Urgency_Required then
         Emit_Readiness (Devmgr, Ready => False);
         Run_Quiesce_Once;
         return;
      end if;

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
                  RT.Sleep_Fallback (Sleep_Fallback_Ms);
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

      Probe_And_Init (Present, IRQ_1_Cap, IRQ_1_Count, IRQ_2_Cap, IRQ_2_Badge);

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

      if Present then
         if not RT.Is_IRQ_Open (Active_IRQ) and then CuBit.Handles.Valid (IRQ_1_Cap) then
            Active_IRQ := RT.Open_IRQ
              (IRQ_1_Cap, Count => IRQ_1_Count, Bind_To_Thread => True);
         end if;
         if RT.Is_IRQ_Open (Active_IRQ) and then CuBit.Handles.Valid (IRQ_2_Cap) then
            Attached_2 := RT.Attach_IRQ
              (Active_IRQ, IRQ_2_Cap, Offset => 0, Badge => IRQ_2_Badge);
         end if;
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

         Did_Work    := False;
         Tick_Worked := False;

         if RT.Is_IRQ_Open (Active_IRQ) then
            IRQ_Bits := RT.Poll_IRQ (Active_IRQ);
            if IRQ_Bits /= 0 then
               Did_Work := True;
               On_IRQ (IRQ_Bits, Done);
               exit when Done or else RT.Stop_Requested;
            end if;
         end if;

         if Serve_Requests or else Hot_Swap_Stop_Label /= No_Operation then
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
         end if;

         declare
            Input_Worked : Boolean := False;
         begin
            Poll_Input (Input_Worked, Done);
            if Input_Worked then
               Did_Work := True;
            end if;
         end;
         exit when Done or else RT.Stop_Requested;

         if Needs_Tick_Clock then
            Now := RT.Now_Ms;
         else
            Now := 0;
         end if;
         Tick (Now, Tick_Worked, Done);
         if Tick_Worked then
            Did_Work := True;
         end if;
         exit when Done or else RT.Stop_Requested;

         if (if Sleep_After_Work then not Tick_Worked else not Did_Work) then
            Before_Sleep (Sleep_Allowed);
            if Sleep_Allowed then
               if Use_Clock_Backoff then
                  RT.Sleep_Fallback (Sleep_Fallback_Ms);
               else
                  if not Needs_Tick_Clock and then Needs_Deadline_Clock then
                     Now := RT.Now_Ms;
                  end if;
                  Deadline := Next_Deadline (Now);
                  Activity := RT.Wait_Activity_Until (Deadline);
                  if Activity = CuBit.Messages.Unavailable then
                     RT.Sleep_Fallback (Sleep_Fallback_Ms);
                  end if;
               end if;
            end if;
         end if;
      end loop;

      Run_Quiesce_Once;
   end Run;

end CuBit.Foundation.Input_Driver;
