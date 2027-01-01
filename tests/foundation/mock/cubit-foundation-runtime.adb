------------------------------------------------------------------------------
--  CuBit Foundation Hosted Test Fixture
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with System.Storage_Elements;
with CuBit.Handles.Foundation_Fixture;
with Foundation_Mock_Control;

package body CuBit.Foundation.Runtime is

   package MC renames Foundation_Mock_Control;
   use System.Storage_Elements;

   Stop_Hook    : Stop_Callback := null;
   Stopped      : Boolean := False;

   Queue        : array (1 .. MC.Max_Queue) of MC.Queued_Req;
   Q_Head       : Natural := 1;
   Q_Count      : Natural := 0;
   Last_Carried : Natural := 0;

   Event_Queue  : array (1 .. MC.Max_Queue) of CuBit.Control_Events.Event;
   EQ_Head      : Natural := 1;
   EQ_Count     : Natural := 0;

   Report_Queue : array (1 .. MC.Max_Queue) of Message;
   RQ_Head      : Natural := 1;
   RQ_Count     : Natural := 0;

   --  64 KiB aligned scratch buffer for mock Block_Admit / OP_IDENTIFY_DEVICE
   Block_Scratch   : aliased Storage_Array (1 .. 65_536) := [others => 0]
     with Alignment => 4096;
   Client_Ring_Mem : aliased Storage_Array (1 .. 3 * 4096) := [others => 0]
     with Alignment => 4096;
   Server_Ring_Mem : aliased Storage_Array (1 .. 3 * 4096) := [others => 0]
     with Alignment => 4096;

   procedure Deliver_Stop is
   begin
      if not Stopped then
         Stopped := True;
         if Stop_Hook /= null then
            Stop_Hook.all;
         end if;
      end if;
   end Deliver_Stop;

   procedure Reset_Internal is
   begin
      Stop_Hook := null;
      Stopped := False;
      Q_Head := 1;
      Q_Count := 0;
      Last_Carried := 0;
      EQ_Head := 1;
      EQ_Count := 0;
      RQ_Head := 1;
      RQ_Count := 0;
      Block_Scratch := [others => 0];
      Client_Ring_Mem := [others => 0];
      Server_Ring_Mem := [others => 0];
   end Reset_Internal;

   procedure Enqueue_Internal (Item : MC.Queued_Req) is
      Tail : Natural;
   begin
      if Q_Count < MC.Max_Queue then
         Tail := ((Q_Head - 1 + Q_Count) mod MC.Max_Queue) + 1;
         Queue (Tail) := Item;
         Q_Count := Q_Count + 1;
      end if;
   end Enqueue_Internal;

   procedure Enqueue_Event_Internal (Item : CuBit.Control_Events.Event) is
      Tail : Natural;
   begin
      if EQ_Count < MC.Max_Queue then
         Tail := ((EQ_Head - 1 + EQ_Count) mod MC.Max_Queue) + 1;
         Event_Queue (Tail) := Item;
         EQ_Count := EQ_Count + 1;
      end if;
   end Enqueue_Event_Internal;

   procedure Enqueue_Report_Internal (Report : Message) is
      Tail : Natural;
   begin
      if RQ_Count < MC.Max_Queue then
         Tail := ((RQ_Head - 1 + RQ_Count) mod MC.Max_Queue) + 1;
         Report_Queue (Tail) := Report;
         RQ_Count := RQ_Count + 1;
      end if;
   end Enqueue_Report_Internal;

   procedure Route_Logstore (Service_Name : String := "logstore") is
      pragma Unreferenced (Service_Name);
   begin
      MC.Logstore_Routed := True;
   end Route_Logstore;

   procedure Accept_Carried_Handles (Capacity : Natural) is
   begin
      MC.Accepted_Handles := Capacity;
   end Accept_Carried_Handles;

   procedure Drain_Carried_Handles (From : Process_ID; Max_Handles : Natural) is
      pragma Unreferenced (From);
      To_Close : constant Natural := Natural'Min (Last_Carried, Max_Handles);
   begin
      MC.Carried_Drains := MC.Carried_Drains + 1;
      MC.Carried_Closed := MC.Carried_Closed + To_Close;
      Last_Carried := 0;
   end Drain_Carried_Handles;

   procedure Register_Stop (Handler : not null Stop_Callback) is
   begin
      Stop_Hook := Handler;
      Stopped := False;
      MC.Busy_Calibrated := True;
   end Register_Stop;

   function Stop_Requested return Boolean is (Stopped);

   procedure Register_Service
     (Role         : Role_ID;
      Registration : CuBit.Handles.Notification;
      OK           : out Boolean)
   is
      pragma Unreferenced (Registration);
   begin
      MC.Registered_Role := Role;
      OK := MC.Register_Succeeds;
   end Register_Service;

   procedure Serve_Control_Events is
   begin
      MC.Control_Polls := MC.Control_Polls + 1;
   end Serve_Control_Events;

   procedure Next_Control_Event
     (Item  : out CuBit.Control_Events.Event;
      Found : out Boolean)
   is
   begin
      MC.Control_Polls := MC.Control_Polls + 1;
      if EQ_Count = 0 then
         Item := (Kind => CuBit.Control_Events.Not_Ours);
         Found := False;
      else
         Item := Event_Queue (EQ_Head);
         EQ_Head := (EQ_Head mod MC.Max_Queue) + 1;
         EQ_Count := EQ_Count - 1;
         Found := True;
      end if;
   end Next_Control_Event;

   procedure Enable_Raw_Reports (Enabled : Boolean := True) is
   begin
      MC.Raw_Reports_Enabled := Enabled;
   end Enable_Raw_Reports;

   procedure Next_Raw_Report
     (Report : out Message;
      Found  : out Boolean)
   is
   begin
      MC.Raw_Report_Polls := MC.Raw_Report_Polls + 1;
      if not MC.Raw_Reports_Enabled or else RQ_Count = 0 then
         Report := CuBit.Messages.NULL_MESSAGE;
         Found := False;
      else
         Report := Report_Queue (RQ_Head);
         RQ_Head := (RQ_Head mod MC.Max_Queue) + 1;
         RQ_Count := RQ_Count - 1;
         Found := True;
      end if;
   end Next_Raw_Report;

   procedure Poll_Request
     (Sender  : out Process_ID;
      Request : out Message;
      Found   : out Boolean)
   is
   begin
      if Q_Count = 0 then
         Sender := CuBit.Messages.No_Process;
         Request := CuBit.Messages.NULL_MESSAGE;
         Found := False;
         Last_Carried := 0;
      else
         Sender := Queue (Q_Head).Sender;
         Request := Queue (Q_Head).Request;
         Last_Carried := Queue (Q_Head).Carried_Handles;
         Q_Head := (Q_Head mod MC.Max_Queue) + 1;
         Q_Count := Q_Count - 1;
         Found := True;
      end if;
   end Poll_Request;

   procedure Receive_Request_Until
     (Deadline : Milliseconds;
      Sender   : out Process_ID;
      Request  : out Message;
      Received : out Boolean)
   is
      pragma Unreferenced (Deadline);
   begin
      if Stopped then
         Sender := CuBit.Messages.No_Process;
         Request := CuBit.Messages.NULL_MESSAGE;
         Received := False;
         return;
      end if;

      Poll_Request (Sender, Request, Received);
      if Received then
         return;
      end if;

      MC.Wait_Calls := MC.Wait_Calls + 1;
      MC.Clock_Ms := MC.Clock_Ms + MC.Clock_Step_On_Wait;
      if MC.Inject_Stop_On_Wait > 0 and then MC.Wait_Calls >= MC.Inject_Stop_On_Wait then
         Deliver_Stop;
      end if;
      Sender := CuBit.Messages.No_Process;
      Request := CuBit.Messages.NULL_MESSAGE;
      Received := False;
   end Receive_Request_Until;

   function Wait_Activity_Until (Deadline : Milliseconds) return Activity_Result is
      pragma Unreferenced (Deadline);
   begin
      MC.Wait_Calls := MC.Wait_Calls + 1;
      MC.Clock_Ms := MC.Clock_Ms + MC.Clock_Step_On_Wait;
      if MC.Inject_Stop_On_Wait > 0 and then MC.Wait_Calls >= MC.Inject_Stop_On_Wait then
         Deliver_Stop;
         return CuBit.Messages.Work_Available;
      end if;
      if MC.Return_Unavailable then
         return CuBit.Messages.Unavailable;
      end if;
      return CuBit.Messages.Deadline_Reached;
   end Wait_Activity_Until;

   procedure Sleep_Fallback (Duration_Ms : Milliseconds := 10) is
   begin
      MC.Sleep_Calls := MC.Sleep_Calls + 1;
      MC.Clock_Ms := MC.Clock_Ms + Duration_Ms;
      if MC.Inject_Stop_On_Wait > 0 and then MC.Sleep_Calls >= MC.Inject_Stop_On_Wait then
         Deliver_Stop;
      end if;
   end Sleep_Fallback;

   function Now_Ms return Milliseconds is (MC.Clock_Ms);

   procedure Relax is
   begin
      MC.Clock_Ms := MC.Clock_Ms + MC.Clock_Step_On_Relax;
      MC.Busy_Ticks := MC.Busy_Ticks + MC.Busy_Step_On_Relax;
   end Relax;

   procedure Calibrate_Busy_Poll is
   begin
      MC.Busy_Calibrated := True;
   end Calibrate_Busy_Poll;

   function Busy_Now return TSC_Ticks is (TSC_Ticks (MC.Busy_Ticks));

   function Busy_Within
     (Since  : TSC_Ticks;
      Window : Microseconds) return Boolean
   is
      Now_T : constant Unsigned_64 := MC.Busy_Ticks;
      S     : constant Unsigned_64 := Unsigned_64 (Since);
   begin
      if not MC.Busy_Calibrated then
         return False;
      end if;
      return Now_T >= S and then (Now_T - S) < Unsigned_64 (Window);
   end Busy_Within;

   procedure Reply_Message
     (To     : Process_ID;
      Label  : Operation_Label;
      Length : Unsigned_8 := 0;
      W0     : Unsigned_64 := 0;
      W1     : Unsigned_64 := 0;
      W2     : Unsigned_64 := 0;
      W3     : Unsigned_64 := 0)
   is
      pragma Unreferenced (To, Length, W1, W2, W3);
   begin
      MC.Replies_Sent := MC.Replies_Sent + 1;
      MC.Last_Reply_Label := Label;
      MC.Last_Reply_W0 := W0;
   end Reply_Message;

   procedure Keep_Reply (Saved : out CuBit.Handles.Reply; Kept : out Boolean) is
   begin
      if MC.Keep_Reply_Succeeds then
         MC.Saved_Replies_Kept := MC.Saved_Replies_Kept + 1;
         Saved := CuBit.Handles.Foundation_Fixture.Mock_Reply;
         Kept := True;
      else
         Saved := CuBit.Handles.No_Reply;
         Kept := False;
      end if;
   end Keep_Reply;

   procedure Answer_Saved (Saved : CuBit.Handles.Reply; Response : Message) is
      pragma Unreferenced (Saved);
   begin
      MC.Saved_Answers_Sent := MC.Saved_Answers_Sent + 1;
      MC.Replies_Sent := MC.Replies_Sent + 1;
      MC.Last_Reply_Label := Operation_Label (Response.tag.label);
      MC.Last_Reply_W0 := Response.words (0);
      MC.Last_Reply_Msg := Response;
   end Answer_Saved;

   procedure Send_Reply (To : Process_ID; Response : Message) is
      pragma Unreferenced (To);
   begin
      MC.Replies_Sent := MC.Replies_Sent + 1;
      MC.Last_Reply_Label := Operation_Label (Response.tag.label);
      MC.Last_Reply_W0 := Response.words (0);
      MC.Last_Reply_Msg := Response;
   end Send_Reply;

   procedure Init_Main_Wake is
   begin
      MC.Main_Wake_Init := True;
   end Init_Main_Wake;

   procedure Wake_Main is
   begin
      MC.Main_Wake_Signals := MC.Main_Wake_Signals + 1;
   end Wake_Main;

   procedure Report_Driver_Ready
     (Devmgr : CuBit.Handles.Endpoint;
      Ready  : Boolean)
   is
      pragma Unreferenced (Devmgr);
   begin
      if Ready then
         MC.Ready_Reports := MC.Ready_Reports + 1;
      else
         MC.Not_Present_Reports := MC.Not_Present_Reports + 1;
      end if;
   end Report_Driver_Ready;

   procedure Reserve_Realtime
     (Period_Us : Microseconds;
      Budget_Us : Microseconds;
      Authority : CuBit.Handles.Scheduling;
      OK        : out Boolean)
   is
      pragma Unreferenced (Authority);
   begin
      OK := MC.Realtime_Succeeds;
      if OK then
         MC.Realtime_Reserved := True;
         MC.Reserved_Period_Us := Unsigned_64 (Period_Us);
         MC.Reserved_Budget_Us := Unsigned_64 (Budget_Us);
      end if;
   end Reserve_Realtime;

   procedure Reserve_Interactive_Input
     (Authority : CuBit.Handles.Scheduling;
      OK        : out Boolean)
   is
      pragma Unreferenced (Authority);
   begin
      OK := MC.Input_Urgency_Succeeds;
      if OK then
         MC.Input_Urgency_Reserved := True;
      end if;
   end Reserve_Interactive_Input;

   function Open_IRQ
     (Item           : CuBit.Handles.Interrupt;
      Count          : Positive := 1;
      Bind_To_Thread : Boolean := True) return IRQ_Handle
   is
      pragma Unreferenced (Item, Count, Bind_To_Thread);
   begin
      MC.IRQ_Opened := MC.IRQ_Opened + 1;
      return (Open => True, Slot => 1);
   end Open_IRQ;

   function Attach_IRQ
     (H      : IRQ_Handle;
      Item   : CuBit.Handles.Interrupt;
      Offset : Natural   := 0;
      Badge  : IRQ_Badge := Default_IRQ_Badge) return Boolean
   is
      pragma Unreferenced (Offset);
   begin
      if not H.Open or else not CuBit.Handles.Valid (Item) then
         return False;
      end if;
      MC.IRQ_Attached := MC.IRQ_Attached + 1;
      MC.Last_IRQ_Badge := Unsigned_64 (Badge);
      return True;
   end Attach_IRQ;

   function Is_IRQ_Open (H : IRQ_Handle) return Boolean is (H.Open);

   function Poll_IRQ (H : IRQ_Handle) return Unsigned_64 is
      Bits : Unsigned_64 := 0;
   begin
      if H.Open and then MC.Pending_IRQ_Bits /= 0 then
         Bits := MC.Pending_IRQ_Bits;
         MC.Pending_IRQ_Bits := 0;
      end if;
      return Bits;
   end Poll_IRQ;

   procedure Close_IRQ (H : in out IRQ_Handle) is
   begin
      if H.Open then
         MC.IRQ_Closed := MC.IRQ_Closed + 1;
         H := No_IRQ_Handle;
      end if;
   end Close_IRQ;

   procedure Accept_Block_Ring
     (Sender          : Process_ID;
      Data_Pages      : Unsigned_64;
      Client_Base     : out System.Address;
      Server_Base     : out System.Address;
      Arena_Bytes     : out Unsigned_64;
      Client_Mem_Word : out Unsigned_64;
      Server_Mem_Word : out Unsigned_64;
      Peer_Waker_Word : out Unsigned_64;
      Accepted        : out Boolean)
   is
      pragma Unreferenced (Sender);
   begin
      MC.Block_Rings_Accepted := MC.Block_Rings_Accepted + 1;
      if MC.Block_Ring_Accept_OK and then Data_Pages = 1 then
         Client_Ring_Mem := [others => 0];
         Server_Ring_Mem := [others => 0];
         Client_Base := Client_Ring_Mem'Address;
         Server_Base := Server_Ring_Mem'Address;
         Arena_Bytes := 4096;
         Client_Mem_Word := 16#0001_0001#;
         Server_Mem_Word := 16#0001_0002#;
         Peer_Waker_Word := 16#0001_0003#;
         Accepted := True;
      else
         Client_Base := System.Null_Address;
         Server_Base := System.Null_Address;
         Arena_Bytes := 0;
         Client_Mem_Word := 0;
         Server_Mem_Word := 0;
         Peer_Waker_Word := 0;
         Accepted := False;
      end if;
   end Accept_Block_Ring;

   procedure Reply_Block_Ring_Open
     (To              : Process_ID;
      Server_Mem_Word : Unsigned_64;
      Arena_Bytes     : Unsigned_64;
      Sent            : out Boolean)
   is
      pragma Unreferenced (To, Server_Mem_Word, Arena_Bytes);
   begin
      MC.Block_Rings_Replied := MC.Block_Rings_Replied + 1;
      Sent := True;
   end Reply_Block_Ring_Open;

   procedure Close_Block_Ring
     (Client_Mem_Word : Unsigned_64;
      Server_Mem_Word : Unsigned_64;
      Peer_Waker_Word : Unsigned_64)
   is
      pragma Unreferenced (Client_Mem_Word, Server_Mem_Word, Peer_Waker_Word);
   begin
      MC.Block_Rings_Closed := MC.Block_Rings_Closed + 1;
   end Close_Block_Ring;

   procedure Wake_Block_Ring_Peer (Peer_Waker_Word : Unsigned_64) is
      pragma Unreferenced (Peer_Waker_Word);
   begin
      MC.Block_Ring_Wakes := MC.Block_Ring_Wakes + 1;
   end Wake_Block_Ring_Peer;

   function Block_Ring_Peer_Alive (Client_Mem_Word : Unsigned_64) return Boolean is
      pragma Unreferenced (Client_Mem_Word);
   begin
      return MC.Block_Ring_Alive;
   end Block_Ring_Peer_Alive;

   procedure Block_Admit
     (Sender  : Process_ID;
      Item    : CuBit.Block_Requests.Transfer_Request;
      Granted : out CuBit.Block_Requests.Loan;
      Success : out Boolean)
   is
      pragma Unreferenced (Sender);
   begin
      MC.Block_Admits := MC.Block_Admits + 1;
      if MC.Block_Admit_OK
        and then CuBit.Block_Requests.Bytes (Item) <= Block_Scratch'Length
      then
         Block_Scratch := [others => 0];
         Granted := (Item     => Item,
                     Buffer   => Block_Scratch'Address,
                     Mem_Word => 16#0002_0001#);
         Success := True;
      else
         Granted := (Item     => Item,
                     Buffer   => System.Null_Address,
                     Mem_Word => 0);
         Success := False;
      end if;
   end Block_Admit;

   procedure Block_Settle
     (Granted  : CuBit.Block_Requests.Loan;
      Moved    : Unsigned_64;
      Response : out Message)
   is
   begin
      MC.Block_Settles := MC.Block_Settles + 1;
      Response := CuBit.Block_Requests.Transfer_Reply
        (Item     => Granted.Item,
         Returned => True,
         Moved    => Moved);
   end Block_Settle;

   procedure Authorize_Wait
     (Guard  : CuBit.Block_Ring_Layout.Wait_Guard;
      Permit : out Armed_Wait)
   is
      pragma Unreferenced (Guard);
   begin
      Permit.Authorized := True;
   end Authorize_Wait;

   function Wait_Block_Activity_Until
     (Permit   : Armed_Wait;
      Deadline : Milliseconds) return Activity_Result
   is
   begin
      if not Permit.Authorized then
         return CuBit.Messages.Unavailable;
      end if;
      MC.Block_Wait_Calls := MC.Block_Wait_Calls + 1;
      return Wait_Activity_Until (Deadline);
   end Wait_Block_Activity_Until;

   procedure Authorize_Service_Sleep
     (Guard  : CuBit.Foundation.Sleep_Guard.Guard;
      Permit : out Service_Sleep_Permit)
   is
   begin
      Permit.Authorized := CuBit.Foundation.Sleep_Guard.Sleep_Ready (Guard);
   end Authorize_Service_Sleep;

   procedure Receive_Request_Armed
     (Permit   : Service_Sleep_Permit;
      Deadline : Milliseconds;
      Sender   : out Process_ID;
      Request  : out Message;
      Received : out Boolean)
   is
   begin
      if not Permit.Authorized then
         Sender   := CuBit.Messages.No_Process;
         Request  := CuBit.Messages.NULL_MESSAGE;
         Received := False;
         return;
      end if;
      MC.Service_Armed_Receives := MC.Service_Armed_Receives + 1;
      Receive_Request_Until (Deadline, Sender, Request, Received);
   end Receive_Request_Armed;

   function Wait_Activity_Armed
     (Permit   : Service_Sleep_Permit;
      Deadline : Milliseconds) return Activity_Result
   is
   begin
      if not Permit.Authorized then
         return CuBit.Messages.Unavailable;
      end if;
      MC.Service_Armed_Waits := MC.Service_Armed_Waits + 1;
      return Wait_Activity_Until (Deadline);
   end Wait_Activity_Armed;

   --  Bridge callbacks for Foundation_Mock_Control
   procedure Mock_Reset_Bridge with Export, External_Name => "foundation_mock_reset";
   procedure Mock_Reset_Bridge is
   begin
      Reset_Internal;
   end Mock_Reset_Bridge;

   procedure Mock_Stop_Bridge with Export, External_Name => "foundation_mock_stop";
   procedure Mock_Stop_Bridge is
   begin
      Deliver_Stop;
   end Mock_Stop_Bridge;

   procedure Mock_Enqueue_Bridge (Item : MC.Queued_Req)
     with Export, External_Name => "foundation_mock_enqueue";
   procedure Mock_Enqueue_Bridge (Item : MC.Queued_Req) is
   begin
      Enqueue_Internal (Item);
   end Mock_Enqueue_Bridge;

   procedure Mock_Enqueue_Event_Bridge (Item : CuBit.Control_Events.Event)
     with Export, External_Name => "foundation_mock_enqueue_event";
   procedure Mock_Enqueue_Event_Bridge (Item : CuBit.Control_Events.Event) is
   begin
      Enqueue_Event_Internal (Item);
   end Mock_Enqueue_Event_Bridge;

   procedure Mock_Enqueue_Report_Bridge (Report : Message)
     with Export, External_Name => "foundation_mock_enqueue_report";
   procedure Mock_Enqueue_Report_Bridge (Report : Message) is
   begin
      Enqueue_Report_Internal (Report);
   end Mock_Enqueue_Report_Bridge;

end CuBit.Foundation.Runtime;
