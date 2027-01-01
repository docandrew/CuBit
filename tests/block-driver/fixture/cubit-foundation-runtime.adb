------------------------------------------------------------------------------
--  Block Driver Hosted Test Fixture: CuBit.Foundation.Runtime Body
--  Drives CuBit.Foundation.Block_Endpoint and CuBit.Foundation.Block_Driver
--  over Block_Script and CuBit.Memory_Grants.
------------------------------------------------------------------------------
pragma Ada_2022;
with System.Storage_Elements;
with Block_Script;
with CuBit.Block_Devices;
with CuBit.Handles.Block_Fixture;
with CuBit.Memory_Grants;

package body CuBit.Foundation.Runtime is

   package BF renames CuBit.Handles.Block_Fixture;
   package BS renames Block_Script;
   package MG renames CuBit.Memory_Grants;
   use System.Storage_Elements;

   use type CuBit.Block_Requests.Transfer_Direction;
   use type CuBit.Handles.Reply;

   Max_Fixture_Pages : constant := 4;
   Region_Bytes      : constant Storage_Offset := (2 + Max_Fixture_Pages) * 4096;
   type Ring_Storage is
     array (BF.Ring_Slot_Id) of Storage_Array (1 .. Region_Bytes);
   Client_Arenas : Ring_Storage with Alignment => 4096;
   Server_Arenas : Ring_Storage with Alignment => 4096;

   Stop_Hook : Stop_Callback := null;
   Stopped   : Boolean := False;

   procedure Deliver_Stop is
   begin
      if not Stopped then
         Stopped := True;
         if Stop_Hook /= null then
            Stop_Hook.all;
         end if;
      end if;
   end Deliver_Stop;

   procedure Route_Logstore (Service_Name : String := "logstore") is
      pragma Unreferenced (Service_Name);
   begin
      null;
   end Route_Logstore;

   procedure Accept_Carried_Handles (Capacity : Natural) is
      pragma Unreferenced (Capacity);
   begin
      null;
   end Accept_Carried_Handles;

   procedure Drain_Carried_Handles (From : Process_ID; Max_Handles : Natural) is
      pragma Unreferenced (From, Max_Handles);
   begin
      null;
   end Drain_Carried_Handles;

   procedure Register_Stop (Handler : not null Stop_Callback) is
   begin
      Stop_Hook := Handler;
      Stopped := False;
   end Register_Stop;

   function Stop_Requested return Boolean is (Stopped);

   procedure Register_Service
     (Role         : Role_ID;
      Registration : CuBit.Handles.Notification;
      OK           : out Boolean)
   is
      pragma Unreferenced (Role, Registration);
   begin
      OK := True;
   end Register_Service;

   procedure Serve_Control_Events is
   begin
      null;
   end Serve_Control_Events;

   procedure Next_Control_Event
     (Item  : out CuBit.Control_Events.Event;
      Found : out Boolean)
   is
   begin
      Item := (Kind => CuBit.Control_Events.Not_Ours);
      Found := False;
   end Next_Control_Event;

   procedure Enable_Raw_Reports (Enabled : Boolean := True) is
      pragma Unreferenced (Enabled);
   begin
      null;
   end Enable_Raw_Reports;

   procedure Next_Raw_Report
     (Report : out Message;
      Found  : out Boolean)
   is
   begin
      Report := CuBit.Messages.NULL_MESSAGE;
      Found := False;
   end Next_Raw_Report;

   procedure Poll_Request
     (Sender  : out Process_ID;
      Request : out Message;
      Found   : out Boolean)
   is
   begin
      Found := BS.Waiting > 0;
      if Found then
         BS.Taken := BS.Taken + 1;
         Sender := BS.Queue (BS.Taken).Sender;
         Request := BS.Queue (BS.Taken).Request;
      else
         Sender := CuBit.Messages.No_Process;
         Request := CuBit.Messages.NULL_MESSAGE;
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

      if BS.Stop_When_Idle and then BS.Waiting = 0 then
         Deliver_Stop;
      end if;
      Sender := CuBit.Messages.No_Process;
      Request := CuBit.Messages.NULL_MESSAGE;
      Received := False;
   end Receive_Request_Until;

   function Wait_Activity_Until (Deadline : Milliseconds) return Activity_Result is
      pragma Unreferenced (Deadline);
   begin
      if BS.Stop_When_Idle and then BS.Waiting = 0 then
         Deliver_Stop;
         return CuBit.Messages.Work_Available;
      end if;
      return CuBit.Messages.Deadline_Reached;
   end Wait_Activity_Until;

   procedure Sleep_Fallback (Duration_Ms : Milliseconds := 10) is
   begin
      BS.Clock := BS.Clock + Unsigned_64 (Duration_Ms) * 1_000;
      if BS.Stop_When_Idle and then BS.Waiting = 0 then
         Deliver_Stop;
      end if;
   end Sleep_Fallback;

   function Now_Ms return Milliseconds is (Milliseconds (BS.Clock / 1_000));

   procedure Relax is
   begin
      BS.Clock := BS.Clock + 1;
   end Relax;

   procedure Calibrate_Busy_Poll is
   begin
      null;
   end Calibrate_Busy_Poll;

   function Busy_Now return TSC_Ticks is (TSC_Ticks (BS.Clock));

   function Busy_Within
     (Since  : TSC_Ticks;
      Window : Microseconds) return Boolean
   is
      Now_T : constant Unsigned_64 := BS.Clock;
      S     : constant Unsigned_64 := Unsigned_64 (Since);
   begin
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
   begin
      BS.Answered := BS.Answered + 1;
      BS.Answers (BS.Answered) :=
        (Saved      => False,
         Reply_Word => 0,
         To         => To,
         Response   =>
           (tag          => (label    => Unsigned_32 (Label),
                             length   => Length,
                             protocol => 0,
                             ipc      => CuBit.Messages.No_IPC_Flags,
                             reserved => 0),
            authorityTag => 0,
            words        => [W0, W1, W2, W3],
            senderDomain => <>));
   end Reply_Message;

   procedure Keep_Reply (Saved : out CuBit.Handles.Reply; Kept : out Boolean) is
   begin
      Kept := not BS.Refuse_Keep;
      Saved :=
        (if Kept then CuBit.Handles.Block_Fixture.Reply_Of (Unsigned_64 (BS.Taken))
         else CuBit.Handles.No_Reply);
      if Kept then
         BS.Kept_Replies := BS.Kept_Replies + 1;
      end if;
   end Keep_Reply;

   procedure Answer_Saved (Saved : CuBit.Handles.Reply; Response : Message) is
   begin
      pragma Assert (Saved /= CuBit.Handles.No_Reply);
      BS.Answered := BS.Answered + 1;
      BS.Answers (BS.Answered) :=
        (Saved      => True,
         Reply_Word => CuBit.Handles.Block_Fixture.Word_Of (Saved),
         To         => CuBit.Messages.No_Process,
         Response   => Response);
   end Answer_Saved;

   procedure Send_Reply (To : Process_ID; Response : Message) is
   begin
      BS.Answered := BS.Answered + 1;
      BS.Answers (BS.Answered) :=
        (Saved      => False,
         Reply_Word => 0,
         To         => To,
         Response   => Response);
   end Send_Reply;

   procedure Init_Main_Wake is
   begin
      null;
   end Init_Main_Wake;

   procedure Wake_Main is
   begin
      null;
   end Wake_Main;

   procedure Report_Driver_Ready
     (Devmgr : CuBit.Handles.Endpoint;
      Ready  : Boolean)
   is
      pragma Unreferenced (Devmgr, Ready);
   begin
      null;
   end Report_Driver_Ready;

   procedure Reserve_Realtime
     (Period_Us : Microseconds;
      Budget_Us : Microseconds;
      Authority : CuBit.Handles.Scheduling;
      OK        : out Boolean)
   is
      pragma Unreferenced (Period_Us, Budget_Us, Authority);
   begin
      OK := True;
   end Reserve_Realtime;

   procedure Reserve_Interactive_Input
     (Authority : CuBit.Handles.Scheduling;
      OK        : out Boolean)
   is
      pragma Unreferenced (Authority);
   begin
      OK := True;
   end Reserve_Interactive_Input;

   function Open_IRQ
     (Item           : CuBit.Handles.Interrupt;
      Count          : Positive := 1;
      Bind_To_Thread : Boolean := True) return IRQ_Handle
   is
      pragma Unreferenced (Item, Count, Bind_To_Thread);
   begin
      return No_IRQ_Handle;
   end Open_IRQ;

   function Attach_IRQ
     (H      : IRQ_Handle;
      Item   : CuBit.Handles.Interrupt;
      Offset : Natural   := 0;
      Badge  : IRQ_Badge := Default_IRQ_Badge) return Boolean
   is
      pragma Unreferenced (H, Item, Offset, Badge);
   begin
      return False;
   end Attach_IRQ;

   function Is_IRQ_Open (H : IRQ_Handle) return Boolean is (H.Open);

   function Poll_IRQ (H : IRQ_Handle) return Unsigned_64 is
      pragma Unreferenced (H);
   begin
      return 0;
   end Poll_IRQ;

   procedure Close_IRQ (H : in out IRQ_Handle) is
   begin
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
      pragma Unreferenced (Sender);
   begin
      Client_Base := System.Null_Address;
      Server_Base := System.Null_Address;
      Arena_Bytes := 0;
      Client_Mem_Word := 0;
      Server_Mem_Word := 0;
      Peer_Waker_Word := 0;
      Accepted := False;

      if BF.Refuse_Ring_Accept
        or else Data_Pages = 0
        or else Data_Pages > Unsigned_64 (Max_Fixture_Pages)
      then
         return;
      end if;

      for S in BF.Ring_Slot_Id loop
         if not BF.Ring_In_Use (S) then
            Client_Arenas (S) := [others => 0];
            Server_Arenas (S) := [others => 0];
            BF.Ring_In_Use (S) := True;
            BF.Ring_Peer_Alive (S) := True;
            Client_Base := Client_Arenas (S)'Address;
            Server_Base := Server_Arenas (S)'Address;
            Arena_Bytes := Data_Pages * 4096;
            Client_Mem_Word := Unsigned_64 (S);
            Server_Mem_Word := Unsigned_64 (S);
            Peer_Waker_Word := Unsigned_64 (S);
            Accepted := True;
            return;
         end if;
      end loop;
   end Accept_Block_Ring;

   procedure Reply_Block_Ring_Open
     (To              : Process_ID;
      Server_Mem_Word : Unsigned_64;
      Arena_Bytes     : Unsigned_64;
      Sent            : out Boolean)
   is
      S : constant Natural := Natural (Server_Mem_Word);
      Client_Word : Unsigned_64 := 0;
      Server_Word : Unsigned_64 := 0;
   begin
      if BF.Refuse_Ring_Reply then
         BS.Answered := BS.Answered + 1;
         BS.Answers (BS.Answered) :=
           (Saved      => False,
            Reply_Word => 0,
            To         => To,
            Response   =>
              (tag          => (label    => CuBit.Block_Devices.REPLY_ERROR,
                                length   => 1,
                                protocol => 0,
                                ipc      => CuBit.Messages.No_IPC_Flags,
                                reserved => 0),
               authorityTag => 0,
               words        => [others => 0],
               senderDomain => <>));
         Sent := False;
         return;
      end if;

      if S in BF.Ring_Slot_Id then
         Client_Word := Unsigned_64 (To_Integer (Client_Arenas (S)'Address));
         Server_Word := Unsigned_64 (To_Integer (Server_Arenas (S)'Address));
      end if;
      BS.Answered := BS.Answered + 1;
      BS.Answers (BS.Answered) :=
        (Saved      => False,
         Reply_Word => 0,
         To         => To,
         Response   =>
           (tag          => (label    => CuBit.Block_Devices.REPLY_OK,
                             length   => 1,
                             protocol => 0,
                             ipc      => CuBit.Messages.No_IPC_Flags,
                             reserved => 0),
            authorityTag => 0,
            words        => [0 => Arena_Bytes,
                             1 => Server_Mem_Word,
                             2 => Client_Word,
                             3 => Server_Word],
            senderDomain => <>));
      Sent := True;
   end Reply_Block_Ring_Open;

   procedure Close_Block_Ring
     (Client_Mem_Word : Unsigned_64;
      Server_Mem_Word : Unsigned_64;
      Peer_Waker_Word : Unsigned_64)
   is
      pragma Unreferenced (Server_Mem_Word, Peer_Waker_Word);
      S : constant Natural := Natural (Client_Mem_Word);
   begin
      if S in BF.Ring_Slot_Id and then BF.Ring_In_Use (S) then
         BF.Ring_In_Use (S) := False;
         BF.Ring_Closes (S) := BF.Ring_Closes (S) + 1;
         BF.Total_Ring_Closes := BF.Total_Ring_Closes + 1;
      end if;
   end Close_Block_Ring;

   procedure Wake_Block_Ring_Peer (Peer_Waker_Word : Unsigned_64) is
      S : constant Natural := Natural (Peer_Waker_Word);
   begin
      if S in BF.Ring_Slot_Id then
         BF.Ring_Wakes (S) := BF.Ring_Wakes (S) + 1;
         BF.Total_Ring_Wakes := BF.Total_Ring_Wakes + 1;
      end if;
   end Wake_Block_Ring_Peer;

   function Block_Ring_Peer_Alive (Client_Mem_Word : Unsigned_64) return Boolean is
      S : constant Natural := Natural (Client_Mem_Word);
   begin
      if S in BF.Ring_Slot_Id then
         return BF.Ring_Peer_Alive (S);
      end if;
      return False;
   end Block_Ring_Peer_Alive;

   procedure Block_Admit
     (Sender  : Process_ID;
      Item    : CuBit.Block_Requests.Transfer_Request;
      Granted : out CuBit.Block_Requests.Loan;
      Success : out Boolean)
   is
      Loan_Slot : constant Natural := BS.Active_Loan_Slot;
      Ref       : constant MG.Grant_Reference :=
        (slot => Unsigned_64 (Loan_Slot), generation => 7);
      Access_Op : constant MG.Required_Access :=
        (if Item.Direction = CuBit.Block_Requests.Device_Read
         then MG.Write_Access else MG.Read_Access);
      Buffer    : System.Address;
   begin
      MG.Acquire
        (reference      => Ref,
         expectedOwner  => Sender,
         byteOffset     => 0,
         byteLength     => CuBit.Block_Requests.Bytes (Item),
         requiredAccess => Access_Op,
         mappedAddress  => Buffer,
         success        => Success);
      Granted :=
        (Item     => Item,
         Buffer   => Buffer,
         Mem_Word => (if Success then Unsigned_64 (Loan_Slot) else 0));
   end Block_Admit;

   procedure Block_Settle
     (Granted  : CuBit.Block_Requests.Loan;
      Moved    : Unsigned_64;
      Response : out Message)
   is
      Returned : Boolean;
   begin
      MG.Return_Acquisition
        (reference => (slot => Granted.Mem_Word, generation => 7),
         success   => Returned);
      Response := CuBit.Block_Requests.Transfer_Reply
        (Item     => Granted.Item,
         Returned => Returned,
         Moved    => Moved);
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
         return CuBit.Messages.Unavailable;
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
         return CuBit.Messages.Unavailable;
      end if;
      return Wait_Activity_Until (Deadline);
   end Wait_Activity_Armed;

end CuBit.Foundation.Runtime;
