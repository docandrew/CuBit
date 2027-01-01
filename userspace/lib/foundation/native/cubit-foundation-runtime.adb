------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Native CuBitOS implementation of CuBit.Foundation.Runtime.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Block_Devices;
with CuBit.Busy_Poll;
with CuBit.Console_Route;
with CuBit.Device_Interrupts;
with CuBit.Driver_Readiness;
with CuBit.Handles.Devices;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Handles.Notifications;
with CuBit.Memory_Loans;
with CuBit.Monotonic;
with CuBit.Process_Events;
with CuBit.Waits;
with Latency_Contract_ABI;
with Memory_Object_ABI;
with Notification_ABI;

package body CuBit.Foundation.Runtime is

   package H    renames CuBit.Handles;
   package HIPC renames CuBit.Handles.IPC;
   package MA   renames Memory_Object_ABI;
   package MO   renames CuBit.Handles.Memory_Objects;
   package N    renames CuBit.Handles.Notifications;
   package DI   renames CuBit.Device_Interrupts;
   use type MA.Outcome;
   use type HIPC.Reply_Outcome;
   use type Notification_ABI.Outcome;

   Input_Urgency_Period_Us : constant Unsigned_64 := 10_000;
   Input_Urgency_Budget_Us : constant Unsigned_64 := 1_000;

   User_Stop_Hook : Stop_Callback := null;
   Stopped_Flag   : Unsigned_32 := 0 with Atomic;

   Wake_Send  : N.Waker := N.No_Waker;
   Wake_Ready : Boolean := False with Atomic;

   --  Small fixed table of bound Device_Interrupts receivers (up to 4 per driver).
   Max_IRQ_Slots : constant := 4;
   IRQ_Receivers : array (1 .. Max_IRQ_Slots) of DI.Receiver := [others => DI.No_Receiver];
   IRQ_Used      : array (1 .. Max_IRQ_Slots) of Boolean     := [others => False];

   procedure On_Kernel_Stop is
   begin
      Stopped_Flag := 1;
      if User_Stop_Hook /= null then
         User_Stop_Hook.all;
      end if;
   end On_Kernel_Stop;

   procedure Route_Logstore (Service_Name : String := "logstore") is
   begin
      CuBit.Console_Route.Route_Named (Service_Name);
   end Route_Logstore;

   procedure Accept_Carried_Handles (Capacity : Natural) is
      Bounded : constant Natural :=
        Natural'Min (Capacity, H.ABI.Max_Message_Handles);
   begin
      HIPC.Accept_Handles (Bounded);
   end Accept_Carried_Handles;

   procedure Drain_Carried_Handles (From : Process_ID; Max_Handles : Natural) is
      Bounded : constant Natural :=
        Natural'Min (Max_Handles, H.ABI.Max_Message_Handles);
   begin
      if Bounded = 0 or else CuBit.Messages."=" (From, CuBit.Messages.No_Process) then
         return;
      end if;
      declare
         Rec    : constant HIPC.Received_Handles :=
           HIPC.Take_Offered (From, HIPC.Handle_Count (Bounded));
         Ignore : HIPC.Close_Result;
         pragma Unreferenced (Ignore);
      begin
         for I in 1 .. Rec.Count loop
            Ignore := HIPC.Close_Word (Rec.Words (I));
         end loop;
      end;
   end Drain_Carried_Handles;

   procedure Register_Stop (Handler : not null Stop_Callback) is
   begin
      User_Stop_Hook := Handler;
      Stopped_Flag := 0;
      CuBit.Messages.On_Stop (On_Kernel_Stop'Access);
      --  Every Foundation container registers its Stop hook on startup;
      --  calibrating here makes it impossible for any container or embedded
      --  Block_Endpoint to run Busy_Within against an uncalibrated TSC rate.
      CuBit.Busy_Poll.Calibrate;
   end Register_Stop;

   function Stop_Requested return Boolean is
     (Stopped_Flag /= 0);

   procedure Register_Service
     (Role         : Role_ID;
      Registration : CuBit.Handles.Notification;
      OK           : out Boolean)
   is
      Res : Unsigned_64;
   begin
      if Role = No_Role then
         OK := True;
         return;
      end if;
      Res := CuBit.Messages.registerDriver (Raw_Role (Role), Registration);
      OK := Res /= Unsigned_64'Last;
   end Register_Service;

   procedure Serve_Control_Events is
   begin
      CuBit.Process_Events.Serve_Defaults;
   end Serve_Control_Events;

   procedure Next_Control_Event
     (Item  : out CuBit.Control_Events.Event;
      Found : out Boolean)
   is
   begin
      CuBit.Process_Events.Next (Item, Found);
   end Next_Control_Event;

   procedure Enable_Raw_Reports (Enabled : Boolean := True) is
   begin
      CuBit.Process_Events.Keep_Unconsumed_Reports (Enabled);
   end Enable_Raw_Reports;

   procedure Next_Raw_Report
     (Report : out Message;
      Found  : out Boolean)
   is
   begin
      CuBit.Process_Events.Next_Unconsumed_Report (Report, Found);
   end Next_Raw_Report;

   procedure Poll_Request
     (Sender  : out Process_ID;
      Request : out Message;
      Found   : out Boolean)
   is
   begin
      CuBit.Messages.Poll_Service_Request (Sender, Request, Found);
   end Poll_Request;

   procedure Receive_Request_Until
     (Deadline : Milliseconds;
      Sender   : out Process_ID;
      Request  : out Message;
      Received : out Boolean)
   is
   begin
      CuBit.Messages.receiveUntil
        (Unsigned_64 (Deadline), Sender, Request, Received);
   end Receive_Request_Until;

   function Wait_Activity_Until (Deadline : Milliseconds) return Activity_Result is
      Raw_Deadline : constant Unsigned_64 :=
        (if Deadline = Wait_Forever_Ms then CuBit.Messages.Wait_Forever
         else Unsigned_64 (Deadline));
   begin
      return CuBit.Messages.Wait_For_Activity_Until (Raw_Deadline);
   end Wait_Activity_Until;

   procedure Sleep_Fallback (Duration_Ms : Milliseconds := 10) is
      Ignore : Unsigned_64;
      pragma Unreferenced (Ignore);
   begin
      Ignore := CuBit.Waits.Sleep_For (Unsigned_64 (Duration_Ms));
   end Sleep_Fallback;

   function Now_Ms return Milliseconds is
     (Milliseconds (CuBit.Monotonic.Milliseconds));

   procedure Relax is
   begin
      CuBit.Busy_Poll.Relax;
   end Relax;

   procedure Calibrate_Busy_Poll is
   begin
      CuBit.Busy_Poll.Calibrate;
   end Calibrate_Busy_Poll;

   function Busy_Now return TSC_Ticks is
     (TSC_Ticks (CuBit.Busy_Poll.Now));

   function Busy_Within
     (Since  : TSC_Ticks;
      Window : Microseconds) return Boolean
   is
     (CuBit.Busy_Poll.Within (Unsigned_64 (Since), Unsigned_64 (Window)));

   procedure Reply_Message
     (To     : Process_ID;
      Label  : Operation_Label;
      Length : Unsigned_8 := 0;
      W0     : Unsigned_64 := 0;
      W1     : Unsigned_64 := 0;
      W2     : Unsigned_64 := 0;
      W3     : Unsigned_64 := 0)
   is
      Ignore : Unsigned_64;
      pragma Unreferenced (Ignore);
   begin
      Ignore := CuBit.Messages.reply
        (To,
         (tag          => (label => Raw_Label (Label), length => Length,
                           protocol => 0, ipc => <>, reserved => 0),
          authorityTag => 0,
          words        => [W0, W1, W2, W3],
          senderDomain => <>));
   end Reply_Message;

   procedure Keep_Reply (Saved : out CuBit.Handles.Reply; Kept : out Boolean) is
      Result : constant HIPC.Saved_Reply := HIPC.Save_Reply;
   begin
      Kept := Result.Saved;
      Saved := (if Result.Saved then Result.Handle else H.No_Reply);
   end Keep_Reply;

   procedure Answer_Saved (Saved : CuBit.Handles.Reply; Response : Message) is
      Ignore : Unsigned_64;
      pragma Unreferenced (Ignore);
   begin
      Ignore := CuBit.Messages.replyCap (Saved, Response);
   end Answer_Saved;

   procedure Send_Reply (To : Process_ID; Response : Message) is
      Ignore : Unsigned_64;
      pragma Unreferenced (Ignore);
   begin
      Ignore := CuBit.Messages.reply (To, Response);
   end Send_Reply;

   procedure Init_Main_Wake is
      Out_M : Notification_ABI.Outcome;
   begin
      if Wake_Ready then
         return;
      end if;
      Out_M := N.Mint_Thread_Waker (N.Self_Root_Badge, Grant => False, Result => Wake_Send);
      if Out_M = Notification_ABI.Ok then
         Wake_Ready := True;
      end if;
   end Init_Main_Wake;

   procedure Wake_Main is
      Ignore : Unsigned_64;
      pragma Unreferenced (Ignore);
   begin
      if Wake_Ready then
         Ignore := N.Wake (Wake_Send);
      end if;
   end Wake_Main;

   procedure Report_Driver_Ready
     (Devmgr : CuBit.Handles.Endpoint;
      Ready  : Boolean)
   is
      Label : constant Unsigned_32 :=
        (if Ready then CuBit.Driver_Readiness.Ready_Label
         else CuBit.Driver_Readiness.Not_Present_Label);
      Msg   : CuBit.Messages.Message :=
        (tag          => (label => Label, length => 0, protocol => 0,
                          ipc => <>, reserved => 0),
         authorityTag => 0,
         words        => [others => 0],
         senderDomain => <>);
      Ignore : CuBit.Messages.MessageTag;
      pragma Unreferenced (Ignore);
   begin
      if H.Valid (Devmgr) then
         Ignore := HIPC.Call (Devmgr, Msg, CuBit.Messages.Deadline_After (2_000));
      end if;
   end Report_Driver_Ready;

   procedure Reserve_Realtime
     (Period_Us : Microseconds;
      Budget_Us : Microseconds;
      Authority : CuBit.Handles.Scheduling;
      OK        : out Boolean)
   is
   begin
      if not H.Valid (Authority) then
         OK := False;
         return;
      end if;
      OK := CuBit.Handles.Devices.Reserve_Realtime
        (Period_Us => Unsigned_64 (Period_Us),
         Budget_Us => Unsigned_64 (Budget_Us),
         Flags     => 0,
         Authority => Authority) /= Unsigned_64'Last;
   end Reserve_Realtime;

   procedure Reserve_Interactive_Input
     (Authority : CuBit.Handles.Scheduling;
      OK        : out Boolean)
   is
   begin
      if not H.Valid (Authority) then
         OK := False;
         return;
      end if;
      OK := CuBit.Handles.Devices.Reserve_Interactive
        (Period_Us => Input_Urgency_Period_Us,
         Budget_Us => Input_Urgency_Budget_Us,
         Authority => Authority,
         Flags     => Latency_Contract_ABI.Input_Wakes_Only) /= Unsigned_64'Last;
   end Reserve_Interactive_Input;

   function Open_IRQ
     (Item           : CuBit.Handles.Interrupt;
      Count          : Positive := 1;
      Bind_To_Thread : Boolean := True) return IRQ_Handle
   is
   begin
      for I in 1 .. Max_IRQ_Slots loop
         if not IRQ_Used (I) then
            IRQ_Receivers (I) := DI.Open (Item, Count => Count, Bind_To_Thread => Bind_To_Thread);
            if DI.Is_Open (IRQ_Receivers (I)) then
               IRQ_Used (I) := True;
               return (Open => True, Slot => I);
            end if;
            return No_IRQ_Handle;
         end if;
      end loop;
      return No_IRQ_Handle;
   end Open_IRQ;

   function Attach_IRQ
     (H      : IRQ_Handle;
      Item   : CuBit.Handles.Interrupt;
      Offset : Natural   := 0;
      Badge  : IRQ_Badge := Default_IRQ_Badge) return Boolean
   is
   begin
      if not Is_IRQ_Open (H) then
         return False;
      end if;
      return DI.Attach
        (IRQ_Receivers (H.Slot), Item, Offset => Offset, Badge => Unsigned_64 (Badge));
   end Attach_IRQ;

   function Is_IRQ_Open (H : IRQ_Handle) return Boolean is
     (H.Open and then H.Slot in 1 .. Max_IRQ_Slots and then IRQ_Used (H.Slot)
      and then DI.Is_Open (IRQ_Receivers (H.Slot)));

   function Poll_IRQ (H : IRQ_Handle) return Unsigned_64 is
   begin
      if not Is_IRQ_Open (H) then
         return 0;
      end if;
      return DI.Poll (IRQ_Receivers (H.Slot));
   end Poll_IRQ;

   procedure Close_IRQ (H : in out IRQ_Handle) is
   begin
      if H.Open and then H.Slot in 1 .. Max_IRQ_Slots and then IRQ_Used (H.Slot) then
         DI.Close (IRQ_Receivers (H.Slot));
         IRQ_Used (H.Slot) := False;
      end if;
      H := No_IRQ_Handle;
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
      Rec             : constant HIPC.Received_Handles := HIPC.Take_Offered (Sender, 2);
      Client_Mem      : MO.Memory := MO.No_Memory;
      Mapped_Bytes    : Unsigned_64 := 0;
      Mapped_OK       : Boolean := False;
      Min_Client      : constant Unsigned_64 :=
        (CuBit.Block_Ring_Layout.Client_Ring_Pages + Data_Pages)
        * CuBit.Block_Ring_Layout.Page_Bytes;
      Server_Pages    : constant Unsigned_64 :=
        CuBit.Block_Ring_Layout.Server_Ring_Pages + Data_Pages;
      Server_Buf      : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
      Server_OK       : Boolean := False;
      Peer_Wake       : HIPC.Accepted_Waker;
      Ignore_Close    : HIPC.Close_Result;
      Ignore_Waker    : Boolean;
      pragma Unreferenced (Ignore_Close, Ignore_Waker);
   begin
      Client_Base := System.Null_Address;
      Server_Base := System.Null_Address;
      Arena_Bytes := 0;
      Client_Mem_Word := 0;
      Server_Mem_Word := 0;
      Peer_Waker_Word := 0;
      Accepted := False;

      if Rec.Count /= 2 then
         for I in 1 .. Rec.Count loop
            Ignore_Close := HIPC.Close (HIPC.Carried_At (Rec, I));
         end loop;
         return;
      end if;

      CuBit.Memory_Loans.Map_Carried
        (Item         => HIPC.Carried_At (Rec, 1),
         Min_Bytes    => Min_Client,
         Writable     => False,
         Mem          => Client_Mem,
         Base         => Client_Base,
         Mapped_Bytes => Mapped_Bytes,
         OK           => Mapped_OK);
      if not Mapped_OK or else Mapped_Bytes < Min_Client then
         if MO.Valid (Client_Mem) then
            CuBit.Memory_Loans.Close_Mapped (Client_Mem);
         end if;
         Ignore_Close := HIPC.Close (HIPC.Carried_At (Rec, 2));
         Client_Base := System.Null_Address;
         return;
      end if;

      Peer_Wake := HIPC.Accept_Waker (HIPC.Carried_At (Rec, 2));
      if not Peer_Wake.OK then
         Ignore_Close := HIPC.Close (HIPC.Carried_At (Rec, 2));
         CuBit.Memory_Loans.Close_Mapped (Client_Mem);
         Client_Base := System.Null_Address;
         return;
      end if;

      CuBit.Memory_Loans.Create_Mapped (Server_Pages, Server_Buf, Server_OK);
      if not Server_OK then
         Ignore_Waker := N.Close (Peer_Wake.Value);
         CuBit.Memory_Loans.Close_Mapped (Client_Mem);
         Client_Base := System.Null_Address;
         return;
      end if;

      Server_Base := Server_Buf.Base;
      Arena_Bytes := Data_Pages * CuBit.Block_Ring_Layout.Page_Bytes;
      Client_Mem_Word := MO.Word_Of (Client_Mem);
      Server_Mem_Word := MO.Word_Of (Server_Buf.Mem);
      Peer_Waker_Word := N.Word_Of (Peer_Wake.Value);
      Accepted := True;
   end Accept_Block_Ring;

   procedure Reply_Block_Ring_Open
     (To              : Process_ID;
      Server_Mem_Word : Unsigned_64;
      Arena_Bytes     : Unsigned_64;
      Sent            : out Boolean)
   is
      Server_Mem   : constant MO.Memory := MO.From_Word (Server_Mem_Word);
      Own_Waker    : N.Waker := N.No_Waker;
      Msg          : Message := CuBit.Messages.NULL_MESSAGE;
      Result       : HIPC.Reply_Result;
      Ignore_Close : Boolean;
      Ignore_Reply : Unsigned_64;
      pragma Unreferenced (Ignore_Close, Ignore_Reply);
   begin
      Sent := False;
      if not MO.Valid (Server_Mem)
        or else N.Mint_Thread_Waker (N.Channel_Root_Badge, Grant => False, Result => Own_Waker)
          /= Notification_ABI.Ok
      then
         Msg.tag := (label => CuBit.Block_Devices.REPLY_ERROR, length => 1,
                     protocol => 0, ipc => <>, reserved => 0);
         Ignore_Reply := CuBit.Messages.reply (To, Msg);
         return;
      end if;

      Msg.tag := (label => CuBit.Block_Devices.REPLY_OK, length => 1,
                  protocol => 0, ipc => <>, reserved => 0);
      Msg.words := [0 => Arena_Bytes, others => 0];
      Result := HIPC.Reply_With
        (To, Msg,
         [1 => HIPC.Copied (MO.Copy (Server_Mem, H.Read_Only)),
          2 => HIPC.Moved (Own_Waker)]);
      if Result.Outcome /= HIPC.Transferred then
         Ignore_Close := N.Close (Own_Waker);
         if Result.Outcome = HIPC.Refused then
            Msg.tag.label := CuBit.Block_Devices.REPLY_ERROR;
            Msg.words := [others => 0];
            Ignore_Reply := CuBit.Messages.reply (To, Msg);
         end if;
         return;
      end if;
      Sent := True;
   end Reply_Block_Ring_Open;

   procedure Close_Block_Ring
     (Client_Mem_Word : Unsigned_64;
      Server_Mem_Word : Unsigned_64;
      Peer_Waker_Word : Unsigned_64)
   is
      Client_Mem   : MO.Memory := MO.From_Word (Client_Mem_Word);
      Server_Mem   : constant MO.Memory := MO.From_Word (Server_Mem_Word);
      Ignore_Rev   : MA.Outcome;
      Ignore_Wake  : Unsigned_64;
      Ignore_Close : Boolean;
      pragma Unreferenced (Ignore_Rev, Ignore_Wake, Ignore_Close);
   begin
      if MO.Valid (Client_Mem) then
         CuBit.Memory_Loans.Close_Mapped (Client_Mem);
      end if;
      if MO.Valid (Server_Mem) then
         Ignore_Rev := MO.Revoke (Server_Mem);
         Ignore_Close := MO.Close (Server_Mem);
      end if;
      if Peer_Waker_Word /= 0 then
         --  Revoke Server_Mem first so any sleeping client woken here sees
         --  Describe_Current = 0 immediately and exits Submit_And_Wait.
         Ignore_Wake := N.Wake (N.To_Waker (Peer_Waker_Word));
         Ignore_Close := N.Close (N.To_Waker (Peer_Waker_Word));
      end if;
   end Close_Block_Ring;

   procedure Wake_Block_Ring_Peer (Peer_Waker_Word : Unsigned_64) is
      Ignore : Unsigned_64;
      pragma Unreferenced (Ignore);
   begin
      if Peer_Waker_Word /= 0 then
         Ignore := N.Wake (N.To_Waker (Peer_Waker_Word));
      end if;
   end Wake_Block_Ring_Peer;

   function Block_Ring_Peer_Alive (Client_Mem_Word : Unsigned_64) return Boolean is
      Client_Mem : constant MO.Memory := MO.From_Word (Client_Mem_Word);
      Desc       : MO.Description;
   begin
      if not MO.Valid (Client_Mem) then
         return False;
      end if;
      if MO.Describe (Client_Mem, MA.Handle_View, Desc) /= MA.Done then
         return False;
      end if;
      return (Desc.Flags and MA.Describe_Current) /= 0
        and then (Desc.Flags and MA.Describe_Creator_Live) /= 0;
   end Block_Ring_Peer_Alive;

   procedure Block_Admit
     (Sender  : Process_ID;
      Item    : CuBit.Block_Requests.Transfer_Request;
      Granted : out CuBit.Block_Requests.Loan;
      Success : out Boolean)
   is
   begin
      CuBit.Block_Requests.Admit (Sender, Item, Granted, Success);
   end Block_Admit;

   procedure Block_Settle
     (Granted  : CuBit.Block_Requests.Loan;
      Moved    : Unsigned_64;
      Response : out Message)
   is
   begin
      CuBit.Block_Requests.Settle (Granted, Moved, Response);
   end Block_Settle;

   procedure Authorize_Wait
     (Guard  : CuBit.Block_Ring_Layout.Wait_Guard;
      Permit : out Armed_Wait)
   is
   begin
      Permit.Authorized := CuBit.Block_Ring_Layout.Sleep_Allowed (Guard);
   end Authorize_Wait;

   function Wait_Block_Activity_Until
     (Permit   : Armed_Wait;
      Deadline : Milliseconds) return Activity_Result
   is
   begin
      if not Permit.Authorized then
         return CuBit.Messages.Deadline_Reached;
      end if;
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
      Receive_Request_Until (Deadline, Sender, Request, Received);
   end Receive_Request_Armed;

   function Wait_Activity_Armed
     (Permit   : Service_Sleep_Permit;
      Deadline : Milliseconds) return Activity_Result
   is
   begin
      if not Permit.Authorized then
         return CuBit.Messages.Deadline_Reached;
      end if;
      return Wait_Activity_Until (Deadline);
   end Wait_Activity_Armed;

end CuBit.Foundation.Runtime;
