------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.Foundation.App is

   package RT renames CuBit.Foundation.Runtime;
   use type CuBit.Messages.Activity_Result;

   Quiesced_Flag : Unsigned_32 := 0 with Atomic;

   procedure Run_Quiesce_Once is
   begin
      if Quiesced_Flag = 0 then
         Quiesced_Flag := 1;
         Quiesce;
      end if;
   end Run_Quiesce_Once;

   procedure Run is
      Init_OK  : Boolean := False;
      Done     : Boolean := False;
      Now      : Milliseconds;
      Deadline : Milliseconds;
      Activity : CuBit.Messages.Activity_Result;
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

      if Deliver_Raw_Reports then
         RT.Enable_Raw_Reports (True);
      end if;

      Init (Init_OK);
      if not Init_OK or else RT.Stop_Requested then
         if Deliver_Raw_Reports then
            RT.Enable_Raw_Reports (False);
         end if;
         Run_Quiesce_Once;
         return;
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

         if Deliver_Raw_Reports then
            declare
               Rep       : CuBit.Messages.Message;
               Rep_Found : Boolean;
            begin
               loop
                  RT.Next_Raw_Report (Rep, Rep_Found);
                  exit when not Rep_Found or else Done or else RT.Stop_Requested;
                  On_Raw_Report (Rep, Done);
               end loop;
            end;
            exit when Done or else RT.Stop_Requested;
         end if;

         Now := RT.Now_Ms;
         Step (Now, Done);
         exit when Done or else RT.Stop_Requested;

         if not Skip_Activity_Wait then
            Deadline := Next_Deadline (Now);
            Activity := RT.Wait_Activity_Until (Deadline);
            if Activity = CuBit.Messages.Unavailable then
               RT.Sleep_Fallback (10);
            end if;
         end if;
      end loop;

      if Deliver_Raw_Reports then
         RT.Enable_Raw_Reports (False);
      end if;
      Run_Quiesce_Once;
   end Run;

end CuBit.Foundation.App;
