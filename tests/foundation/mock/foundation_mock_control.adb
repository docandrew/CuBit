------------------------------------------------------------------------------
--  CuBit Foundation Hosted Test Fixture Control Body
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body Foundation_Mock_Control is

   procedure Mock_Reset_Bridge with Import, External_Name => "foundation_mock_reset";
   procedure Mock_Stop_Bridge with Import, External_Name => "foundation_mock_stop";
   procedure Mock_Enqueue_Bridge (Item : Queued_Req)
     with Import, External_Name => "foundation_mock_enqueue";
   procedure Mock_Enqueue_Event_Bridge (Item : CuBit.Control_Events.Event)
     with Import, External_Name => "foundation_mock_enqueue_event";
   procedure Mock_Enqueue_Report_Bridge (Report : CuBit.Messages.Message)
     with Import, External_Name => "foundation_mock_enqueue_report";

   procedure Reset is
   begin
      Logstore_Routed        := False;
      Accepted_Handles       := 0;
      Registered_Role        := F.No_Role;
      Register_Succeeds      := True;
      Control_Polls          := 0;
      Carried_Drains         := 0;
      Carried_Closed         := 0;
      Wait_Calls             := 0;
      Block_Wait_Calls       := 0;
      Service_Armed_Receives := 0;
      Service_Armed_Waits    := 0;
      Sleep_Calls            := 0;
      Main_Wake_Init         := False;
      Main_Wake_Signals      := 0;
      Ready_Reports          := 0;
      Not_Present_Reports    := 0;
      IRQ_Opened             := 0;
      IRQ_Attached           := 0;
      Last_IRQ_Badge         := 0;
      IRQ_Closed             := 0;
      Pending_IRQ_Bits       := 0;
      Replies_Sent           := 0;
      Saved_Replies_Kept     := 0;
      Saved_Answers_Sent     := 0;
      Keep_Reply_Succeeds    := True;
      Last_Reply_Label       := F.No_Operation;
      Last_Reply_W0          := 0;
      Last_Reply_Msg         := CuBit.Messages.NULL_MESSAGE;
      Raw_Reports_Enabled    := False;
      Raw_Report_Polls       := 0;
      Busy_Calibrated        := False;
      Realtime_Reserved      := False;
      Reserved_Period_Us     := 0;
      Reserved_Budget_Us     := 0;
      Realtime_Succeeds      := True;
      Input_Urgency_Reserved := False;
      Input_Urgency_Succeeds := True;
      Block_Rings_Accepted   := 0;
      Block_Ring_Accept_OK   := True;
      Block_Rings_Replied    := 0;
      Block_Rings_Closed     := 0;
      Block_Ring_Wakes       := 0;
      Block_Ring_Alive       := True;
      Block_Admits           := 0;
      Block_Admit_OK         := True;
      Block_Settles          := 0;
      Clock_Ms               := 1_000;
      Clock_Step_On_Relax    := 0;
      Clock_Step_On_Wait     := 5;
      Busy_Ticks             := 0;
      Busy_Step_On_Relax     := 10;
      Inject_Stop_On_Wait    := 0;
      Return_Unavailable     := False;
      Mock_Reset_Bridge;
   end Reset;

   procedure Enqueue_Request
     (Sender          : CuBit.Messages.Process_ID;
      Request         : CuBit.Messages.Message;
      Carried_Handles : Natural := 0)
   is
   begin
      Mock_Enqueue_Bridge
        ((Sender          => Sender,
          Request         => Request,
          Carried_Handles => Carried_Handles));
   end Enqueue_Request;

   procedure Enqueue_Control_Event (Item : CuBit.Control_Events.Event) is
   begin
      Mock_Enqueue_Event_Bridge (Item);
   end Enqueue_Control_Event;

   procedure Enqueue_Raw_Report (Report : CuBit.Messages.Message) is
   begin
      Mock_Enqueue_Report_Bridge (Report);
   end Enqueue_Raw_Report;

   procedure Trigger_Stop_Now is
   begin
      Mock_Stop_Bridge;
   end Trigger_Stop_Now;

end Foundation_Mock_Control;
