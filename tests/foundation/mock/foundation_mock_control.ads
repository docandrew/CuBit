------------------------------------------------------------------------------
--  CuBit Foundation Hosted Test Fixture Control
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Control_Events;
with CuBit.Foundation;
with CuBit.Messages;

package Foundation_Mock_Control is

   package F renames CuBit.Foundation;

   Max_Queue : constant := 16;

   type Queued_Req is record
      Sender          : CuBit.Messages.Process_ID := CuBit.Messages.No_Process;
      Request         : CuBit.Messages.Message    := CuBit.Messages.NULL_MESSAGE;
      Carried_Handles : Natural                   := 0;
   end record;

   --  Observable fixture state & counters
   Logstore_Routed          : Boolean := False;
   Accepted_Handles         : Natural := 0;
   Registered_Role          : F.Role_ID := F.No_Role;
   Register_Succeeds        : Boolean := True;
   Control_Polls            : Natural := 0;
   Carried_Drains           : Natural := 0;
   Carried_Closed           : Natural := 0;
   Wait_Calls               : Natural := 0;
   Block_Wait_Calls         : Natural := 0;
   Service_Armed_Receives   : Natural := 0;
   Service_Armed_Waits      : Natural := 0;
   Sleep_Calls              : Natural := 0;
   Main_Wake_Init           : Boolean := False;
   Main_Wake_Signals        : Natural := 0;
   Ready_Reports            : Natural := 0;
   Not_Present_Reports      : Natural := 0;
   IRQ_Opened               : Natural := 0;
   IRQ_Attached             : Natural := 0;
   Last_IRQ_Badge           : Unsigned_64 := 0;
   IRQ_Closed               : Natural := 0;
   Pending_IRQ_Bits         : Unsigned_64 := 0;
   Replies_Sent             : Natural := 0;
   Saved_Replies_Kept       : Natural := 0;
   Saved_Answers_Sent       : Natural := 0;
   Keep_Reply_Succeeds      : Boolean := True;
   Last_Reply_Label         : F.Operation_Label := F.No_Operation;
   Last_Reply_W0            : Unsigned_64 := 0;
   Last_Reply_Msg           : CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
   Raw_Reports_Enabled      : Boolean := False;
   Raw_Report_Polls         : Natural := 0;
   Busy_Calibrated          : Boolean := False;
   Realtime_Reserved        : Boolean := False;
   Reserved_Period_Us       : Unsigned_64 := 0;
   Reserved_Budget_Us       : Unsigned_64 := 0;
   Realtime_Succeeds        : Boolean := True;
   Input_Urgency_Reserved   : Boolean := False;
   Input_Urgency_Succeeds   : Boolean := True;
   Block_Rings_Accepted     : Natural := 0;
   Block_Ring_Accept_OK     : Boolean := True;
   Block_Rings_Replied      : Natural := 0;
   Block_Rings_Closed       : Natural := 0;
   Block_Ring_Wakes         : Natural := 0;
   Block_Ring_Alive         : Boolean := True;
   Block_Admits             : Natural := 0;
   Block_Admit_OK           : Boolean := True;
   Block_Settles            : Natural := 0;

   --  Deterministic clock & scripted Stop injection
   Clock_Ms            : F.Milliseconds := 1_000;
   Clock_Step_On_Relax : F.Milliseconds := 0;
   Clock_Step_On_Wait  : F.Milliseconds := 5;
   Busy_Ticks          : Unsigned_64 := 0;
   Busy_Step_On_Relax  : Unsigned_64 := 10;
   Inject_Stop_On_Wait : Natural := 0;  --  0 = disabled, N = fire Stop on Nth Wait
   Return_Unavailable  : Boolean := False;

   procedure Reset;
   procedure Enqueue_Request
     (Sender          : CuBit.Messages.Process_ID;
      Request         : CuBit.Messages.Message;
      Carried_Handles : Natural := 0);
   procedure Enqueue_Control_Event (Item : CuBit.Control_Events.Event);
   procedure Enqueue_Raw_Report (Report : CuBit.Messages.Message);
   procedure Trigger_Stop_Now;

end Foundation_Mock_Control;
