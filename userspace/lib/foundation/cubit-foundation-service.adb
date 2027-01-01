------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Foundation.Sleep_Guard;

package body CuBit.Foundation.Service is

   package RT renames CuBit.Foundation.Runtime;
   package SG renames CuBit.Foundation.Sleep_Guard;
   use type CuBit.Messages.Activity_Result;
   use type RT.Microseconds;

   Quiesced_Flag : Unsigned_32 := 0 with Atomic;

   procedure Run_Quiesce_Once is
   begin
      if Quiesced_Flag = 0 then
         Quiesced_Flag := 1;
         Quiesce;
      end if;
   end Run_Quiesce_Once;

   procedure Run
     (Registration : CuBit.Handles.Notification := CuBit.Handles.No_Notification)
   is
      Init_OK             : Boolean := False;
      Reg_OK              : Boolean := False;
      Done                : Boolean := False;
      From                : CuBit.Messages.Process_ID := CuBit.Messages.No_Process;
      Request             : CuBit.Messages.Message    := CuBit.Messages.NULL_MESSAGE;
      Found               : Boolean := False;
      Found_Work          : Boolean := False;
      Got_Request         : Boolean := False;
      Skip_Sleep          : Boolean := False;
      Now                 : Milliseconds := 0;
      Deadline            : Milliseconds := RT.Wait_Forever_Ms;
      Activity            : CuBit.Messages.Activity_Result;
      Last_Activity_Ticks : RT.TSC_Ticks := 0;
      Guard               : SG.Guard;
      Permit              : RT.Service_Sleep_Permit;

      procedure Dispatch_Request is
      begin
         if Poll_While_Busy_Window_Us > 0 then
            Last_Activity_Ticks := RT.Busy_Now;
         end if;
         if not Handle_Handoff (From, Request, Done) then
            Handle_Request (From, Request, Done);
         end if;
         if Max_Carried_Handles > 0 then
            RT.Drain_Carried_Handles (From, Max_Carried_Handles);
         end if;
      end Dispatch_Request;
   begin
      Quiesced_Flag := 0;

      if Route_Console_To_Logstore then
         RT.Route_Logstore;
      end if;

      RT.Register_Stop (Run_Quiesce_Once'Unrestricted_Access);

      if Max_Carried_Handles > 0 then
         RT.Accept_Carried_Handles (Max_Carried_Handles);
      end if;

      if Enable_Main_Wake then
         RT.Init_Main_Wake;
      end if;

      if Poll_While_Busy_Window_Us > 0 then
         RT.Calibrate_Busy_Poll;
      end if;

      Init (Init_OK);
      if not Init_OK or else RT.Stop_Requested then
         Run_Quiesce_Once;
         return;
      end if;

      if Service_Role /= No_Role then
         RT.Register_Service (Service_Role, Registration, Reg_OK);
         if not Reg_OK then
            Run_Quiesce_Once;
            return;
         end if;
         On_Registered;
      end if;

      if Poll_While_Busy_Window_Us > 0 then
         Last_Activity_Ticks := RT.Busy_Now;
      end if;

      loop
         exit when Done or else RT.Stop_Requested;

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
         exit when Done or else RT.Stop_Requested;

         if Use_Before_Request_Tick then
            Now := RT.Now_Ms;
            Tick (Now, Done);
            exit when Done or else RT.Stop_Requested;
         end if;

         if Use_Before_Request_Tick
           and then Poll_While_Busy_Window_Us = 0
           and then Direct_Receive_On_Sleep
           and then not Deferred_Work_Pending
         then
            --  Fast blocking-receive path: Tick has already run above, so
            --  skip the redundant pre-sleep Poll_Request syscall and let
            --  Before_Sleep arm doorbells (Full_Barrier + recheck) before
            --  blocking directly in Receive_Request_Armed (1 syscall/turn).
            Guard := SG.Begin_Prepare;
            Before_Sleep (Skip_Sleep, Done);
            if Done or else RT.Stop_Requested then
               SG.Abort_Prepare (Guard);
               exit;
            end if;

            if not Skip_Sleep then
               SG.Mark_Armed (Guard);
               RT.Authorize_Service_Sleep (Guard, Permit);
               Now := RT.Now_Ms;
               Deadline := Next_Deadline (Now);
               SG.Enter_Sleep (Guard);
               RT.Receive_Request_Armed (Permit, Deadline, From, Request, Got_Request);
               After_Sleep;
               SG.Finish_Sleep (Guard);
               if Got_Request
                 and then CuBit.Messages."=" (From, CuBit.Messages.No_Process)
               then
                  Got_Request := False;
               end if;
               exit when Done or else RT.Stop_Requested;
               if Got_Request then
                  Dispatch_Request;
               end if;
            else
               SG.Abort_Prepare (Guard);
               --  Active queues requested Skip_Sleep; poll once so IPC callers
               --  are never starved.
               RT.Poll_Request (From, Request, Got_Request);
               if Got_Request
                 and then CuBit.Messages."=" (From, CuBit.Messages.No_Process)
               then
                  Got_Request := False;
               end if;
               if Got_Request then
                  Dispatch_Request;
               end if;
            end if;
         else
            --  CuBit uses a NAPI-style hybrid interrupt-when-idle / poll-when-busy
            --  window (Poll_While_Busy_Window_Us, typically 50 us): spinning in
            --  userspace during bursts suppresses cross-CPU notification IPIs and
            --  kernel wait/receive syscalls, while Before_Sleep arms doorbells
            --  with a Full_Barrier + recheck before sleeping at 0% CPU when idle.
            --  Kernel notification wakes (e.g., driver RX wakers and channel
            --  kicks) surface with From = No_Process; refresh Last_Activity_Ticks
            --  before discarding No_Process as an IPC request, otherwise
            --  data-plane wakes never re-arm the Poll_While_Busy window and fall
            --  straight back to kernel waits/doorbells.
            RT.Poll_Request (From, Request, Found);
            if Found and then Poll_While_Busy_Window_Us > 0 then
               Last_Activity_Ticks := RT.Busy_Now;
            end if;
            if Found and then CuBit.Messages."=" (From, CuBit.Messages.No_Process) then
               Found := False;
            end if;

            if Found then
               Dispatch_Request;
            else
               if not Use_Before_Request_Tick then
                  Now := RT.Now_Ms;
                  Tick (Now, Done);
                  exit when Done or else RT.Stop_Requested;
               end if;

               if Deferred_Work_Pending then
                  Service_Deferred_Work (Done);
                  exit when Done or else RT.Stop_Requested;
               else
                  Got_Request := False;

                  if Poll_While_Busy_Window_Us > 0
                    and then Poll_While_Busy_Active
                    and then RT.Busy_Within (Last_Activity_Ticks, Poll_While_Busy_Window_Us)
                  then
                     Deadline := Next_Deadline (Now);
                     while not Done
                       and then not RT.Stop_Requested
                       and then Poll_While_Busy_Active
                       and then RT.Busy_Within (Last_Activity_Ticks, Poll_While_Busy_Window_Us)
                     loop
                        Poll_While_Busy (Found_Work, From, Request, Got_Request, Done);
                        if Found_Work or else Got_Request then
                           Last_Activity_Ticks := RT.Busy_Now;
                        end if;
                        if Got_Request
                          and then CuBit.Messages."=" (From, CuBit.Messages.No_Process)
                        then
                           Got_Request := False;
                        end if;
                        exit when Got_Request or else Done or else RT.Stop_Requested;
                        if Deadline /= RT.Wait_Forever_Ms
                          and then RT.Now_Ms >= Deadline
                        then
                           exit;
                        end if;
                        RT.Relax;
                     end loop;
                     exit when Done or else RT.Stop_Requested;
                  end if;

                  if Got_Request then
                     Dispatch_Request;
                  else
                     --  Burst went quiet: Before_Sleep arms shared-memory
                     --  doorbells with a Full_Barrier + recheck before sleeping.
                     Guard := SG.Begin_Prepare;
                     Before_Sleep (Skip_Sleep, Done);
                     if Done or else RT.Stop_Requested then
                        SG.Abort_Prepare (Guard);
                        exit;
                     end if;

                     if Skip_Sleep then
                        SG.Abort_Prepare (Guard);
                        --  Re-arm the Poll_While_Busy window when Before_Sleep
                        --  drained ring work so bursts stay in the NAPI window.
                        if Poll_While_Busy_Window_Us > 0 then
                           Last_Activity_Ticks := RT.Busy_Now;
                        end if;
                     else
                        SG.Mark_Armed (Guard);
                        RT.Authorize_Service_Sleep (Guard, Permit);
                        if Use_Before_Request_Tick or else Poll_While_Busy_Window_Us > 0 then
                           Now := RT.Now_Ms;
                        end if;
                        Deadline := Next_Deadline (Now);
                        SG.Enter_Sleep (Guard);
                        if Direct_Receive_On_Sleep then
                           RT.Receive_Request_Armed (Permit, Deadline, From, Request, Got_Request);
                           After_Sleep;
                           SG.Finish_Sleep (Guard);
                           --  A kernel notification wake (N.Wake, From =
                           --  No_Process, e.g. driver RX waker or channel kick)
                           --  returns Got_Request = True; refresh
                           --  Last_Activity_Ticks before clearing Got_Request so
                           --  the next loop turn opens a fresh Poll_While_Busy
                           --  window instead of sleeping immediately.
                           if Got_Request and then Poll_While_Busy_Window_Us > 0 then
                              Last_Activity_Ticks := RT.Busy_Now;
                           end if;
                           if Got_Request
                             and then CuBit.Messages."=" (From, CuBit.Messages.No_Process)
                           then
                              Got_Request := False;
                           end if;
                           exit when Done or else RT.Stop_Requested;
                           if Got_Request then
                              Dispatch_Request;
                           end if;
                        else
                           Activity := RT.Wait_Activity_Armed (Permit, Deadline);
                           After_Sleep;
                           SG.Finish_Sleep (Guard);
                           if Activity = CuBit.Messages.Unavailable then
                              RT.Sleep_Fallback (10);
                           end if;
                        end if;
                     end if;
                  end if;
               end if;
            end if;
         end if;
      end loop;

      Run_Quiesce_Once;
   end Run;

end CuBit.Foundation.Service;
