------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  CuBit.Handles.IPC - implementation
------------------------------------------------------------------------------
pragma Ada_2022;
with Endpoint_ABI;
with Ada.Unchecked_Conversion;
with System;
with System.Storage_Elements;
with CuBit.Bootstrap_Client;
with CuBit.Handles.Kernel;
with CuBit.Startup_State;

package body CuBit.Handles.IPC is

   package K renames CuBit.Handles.Kernel;
   use type ABI.Refusal;
   use type ABI.Kind;

   Own_Recv_Word    : Unsigned_64 := 0;
   Own_Process_Word : Unsigned_64 := 0;

   procedure Use_Own_Endpoint (Handle_Word : Unsigned_64) is
   begin
      if ABI.Is_Handle_Word (Handle_Word) then
         Own_Recv_Word := Handle_Word;
      end if;
   end Use_Own_Endpoint;

   procedure Use_Self_Process (Handle_Word : Unsigned_64) is
   begin
      if ABI.Is_Handle_Word (Handle_Word) then
         Own_Process_Word := Handle_Word;
      end if;
   end Use_Self_Process;

   function Own_Recv_Handle return Unsigned_64;
   function Own_Recv_Handle return Unsigned_64 is
   begin
      if Own_Recv_Word = 0 then
         Own_Recv_Word := CuBit.Startup_State.Self_Recv;
      end if;
      return Own_Recv_Word;
   end Own_Recv_Handle;

   function Own_Process_Handle return Unsigned_64;
   function Own_Process_Handle return Unsigned_64 is
   begin
      if Own_Process_Word = 0 then
         Own_Process_Word := CuBit.Startup_State.Self_Process;
      end if;
      return Own_Process_Word;
   end Own_Process_Handle;

   function Word_Tag is new Ada.Unchecked_Conversion (Unsigned_64, MessageTag);

   function Address_Word (A : System.Address) return Unsigned_64;
   function Closing (Word : Unsigned_64) return Close_Result;
   function Describing (Word : Unsigned_64) return Description;
   function Accepting (Msg : Message) return Message;
   function Kind_Of (Item : Carried) return Description;

   function Address_Word (A : System.Address) return Unsigned_64 is
     (Unsigned_64 (System.Storage_Elements.To_Integer (A)));

   package EP renames Endpoint_ABI;

   --  A deadline of this package's (an absolute monotonic millisecond, or
   --  Wait_Forever) in Endpoint_ABI's microseconds: CuBit.Monotonic's clock
   --  is on the millisecond clock's epoch.
   function Microseconds (Deadline : Unsigned_64) return Unsigned_64 is
     (if Deadline = CuBit.Messages.Wait_Forever then EP.Forever
      elsif Deadline >= (EP.Forever - 1) / 1_000 then EP.Forever - 1
      else Deadline * 1_000);

   function Call (Target : Endpoint; Msg : in out Message; Deadline : Unsigned_64)
     return MessageTag is
   begin
      if Deadline = CuBit.Messages.Wait_Forever then
         return Word_Tag (K.Call_Registers (K.Word (Target), Msg'Address));
      end if;
      return Word_Tag (K.Call (K.Call_Endpoint, K.Word (Target),
                               Address_Word (Msg'Address), 0, Microseconds (Deadline)));
   end Call;

   function Send (Target : Endpoint; Msg : Message; Deadline : Unsigned_64)
     return MessageTag
   is
      Request : aliased Message := Msg;
   begin
      return Call (Target, Request, Deadline);
   end Send;

   function After (Timeout : Positive_Timeout_Ms) return Send_Deadline is
     ((Forever => False, Timeout_Ms => Timeout));

   function Indefinitely return Send_Deadline is
     ((Forever => True, Timeout_Ms => 1));

   function Send_One_Way
     (Target   : Endpoint;
      Msg      : Message;
      Deadline : Send_Deadline) return Send_Outcome
   is
      Deadline_Ms : constant Unsigned_64 :=
        (if Deadline.Forever then CuBit.Messages.Wait_Forever
         else CuBit.Messages.Deadline_After (Unsigned_64 (Deadline.Timeout_Ms)));
      Request     : aliased Message := Msg;
      Result      : constant Unsigned_64 :=
        K.Call (K.Send_Endpoint, K.Word (Target), Address_Word (Request'Address), 0,
                Microseconds (Deadline_Ms));
   begin
      return (if Result = EP.Taken then Taken
              elsif Result = EP.Send_Timed_Out then Timed_Out
              else Not_Delivered);
   end Send_One_Way;

   function Send_One_Way
     (Target  : Endpoint;
      Msg     : Message;
      Timeout : Positive_Timeout_Ms) return Send_Outcome
   is
   begin
      return Send_One_Way (Target, Msg, After (Timeout));
   end Send_One_Way;

   function Try_Send_Drop_If_Busy
     (Target : Endpoint;
      Msg    : Message) return Send_Outcome
   is
      Request : aliased Message := Msg;
      Result  : constant Unsigned_64 :=
        K.Call (K.Send_Endpoint, K.Word (Target), Address_Word (Request'Address), 0, 0);
   begin
      return (if Result = EP.Taken then Taken
              elsif Result = EP.Send_Timed_Out then Timed_Out
              else Not_Delivered);
   end Try_Send_Drop_If_Busy;

   function Save_Reply return Saved_Reply is
      Result : constant Unsigned_64 :=
        K.Call (K.Reply_Recv, EP.Save_Current, 0, 0, 0, 0, 0, EP.Now);
   begin
      if ABI.Is_Handle_Word (Result) then
         return (Saved => True, Handle => K.To_Reply (Result));
      end if;
      return (Saved => False, Why => K.Refusal_Of (Result));
   end Save_Reply;

   function Answer (Item : Reply; Msg : Message) return Boolean is
      Answering : aliased Message := Msg;
   begin
      return K.Call (K.Reply_Recv, K.Word (Item), Address_Word (Answering'Address),
                     0, 0, 0, 0, EP.Now) = 1;
   end Answer;

   function Closing (Word : Unsigned_64) return Close_Result is
      Result : constant Unsigned_64 := K.Call (K.Close_Handle, Word);
   begin
      if Result = 0 then
         return (Closed => True);
      end if;
      return (Closed => False, Why => K.Refusal_Of (Result));
   end Closing;

   function Close (Item : Endpoint) return Close_Result is (Closing (K.Word (Item)));
   function Close (Item : Reply) return Close_Result is (Closing (K.Word (Item)));
   function Close (Item : Process) return Close_Result is (Closing (K.Word (Item)));
   function Close (Item : Device_Memory) return Close_Result is (Closing (K.Word (Item)));
   function Close (Item : IO_Ports) return Close_Result is (Closing (K.Word (Item)));
   function Close (Item : Interrupt) return Close_Result is (Closing (K.Word (Item)));
   function Close (Item : Notification) return Close_Result is (Closing (K.Word (Item)));
   function Close (Item : Scheduling) return Close_Result is (Closing (K.Word (Item)));
   function Close_Word (Word : Unsigned_64) return Close_Result is (Closing (Word));
   function Close (Item : Carried) return Close_Result is
     (if Item.Kind = Present then Closing (Item.Word) else (Closed => True));

   function Describing (Word : Unsigned_64) return Description is
      Self_Proc : constant Unsigned_64 := Own_Process_Handle;
      Info      : aliased ABI.Inspection := [others => 0];
      Msg       : aliased Message := CuBit.Messages.NULL_MESSAGE;
      Tag       : Unsigned_64;
      Result    : Unsigned_64;
      Kind_Word : Unsigned_64;
   begin
      if not ABI.Is_Handle_Word (Self_Proc) then
         return (Current => False, Why => ABI.Invalid_Handle);
      end if;
      Msg.tag.label := ABI.Inspect_Label;
      Msg.tag.length := 2;
      Msg.words := [Word, Address_Word (Info'Address), 0, 0];
      Tag := K.Call (K.Call_Endpoint, Self_Proc, Address_Word (Msg'Address),
                     0, EP.Forever);
      if Tag = 0 or else Tag = Unsigned_64'Last or else Msg.tag.label /= ABI.Inspect_Label then
         return (Current => False,
                 Why     => (if Word = Self_Proc then ABI.Stale_Handle else ABI.Invalid_Handle));
      end if;
      Result := Msg.words (0);
      if Result /= 0 then   --  Inspect_Label Call: 0, or a refusal code
         return (Current => False, Why => K.Refusal_Of (Result));
      end if;
      Kind_Word := Info (ABI.Capability_Kind);
      if Kind_Word > ABI.Kind'Enum_Rep (ABI.Kind'Last) then
         return (Current => False, Why => ABI.Invalid_Argument);
      end if;
      return
        (Current       => True,
         Kind          => ABI.Kind'Enum_Val (Kind_Word),
         Held          =>
           (Read    => (Info (ABI.Rights_Mask) and ABI.Right_Read) /= 0,
            Write   => (Info (ABI.Rights_Mask) and ABI.Right_Write) /= 0,
            Execute => (Info (ABI.Rights_Mask) and ABI.Right_Execute) /= 0,
            Grant   => (Info (ABI.Rights_Mask) and ABI.Right_Grant) /= 0,
            Revoke  => (Info (ABI.Rights_Mask) and ABI.Right_Revoke) /= 0),
         Authority_Tag => Info (ABI.Authority_Tag),
         Object        => Info (ABI.Object),
         Parameter     => Info (ABI.Parameter));
   end Describing;

   function Describe (Item : Endpoint) return Description is (Describing (K.Word (Item)));
   function Describe (Item : Process) return Description is (Describing (K.Word (Item)));
   function Describe (Item : Device_Memory) return Description is
     (Describing (K.Word (Item)));
   function Describe (Item : IO_Ports) return Description is (Describing (K.Word (Item)));
   function Describe (Item : Platform_Power) return Description is
     (Describing (K.Word (Item)));
   function Describe (Item : Trace) return Description is (Describing (K.Word (Item)));
   function Describe (Item : Process_Listing) return Description is (Describing (K.Word (Item)));
   function Describe (Item : Test_Console) return Description is (Describing (K.Word (Item)));
   function Describe (Item : VM_Create) return Description is (Describing (K.Word (Item)));
   function Describe (Item : Domain) return Description is (Describing (K.Word (Item)));
   function Describe (Item : Interrupt) return Description is (Describing (K.Word (Item)));
   function Describe (Item : Notification) return Description is
     (Describing (K.Word (Item)));
   function Describe (Item : Scheduling) return Description is (Describing (K.Word (Item)));

   function Carried_By (Reply_Message : Message) return Carried is
   begin
      if Reply_Message.tag.ipc.Capability_Transferred
        and then ABI.Is_Handle_Word (Reply_Message.authorityTag)
      then
         return (Kind => Present, Word => Reply_Message.authorityTag);
      elsif Reply_Message.tag.ipc.Capability_Refused then
         return (Kind => Refused, Why => K.Refusal_Of (Reply_Message.authorityTag));
      end if;
      return (Kind => Absent);
   end Carried_By;

   function Accepting (Msg : Message) return Message is
     ((tag => (label    => Msg.tag.label,
               length   => Msg.tag.length,
               protocol => Msg.tag.protocol,
               ipc      => (Msg.tag.ipc with delta Accepts_Capability => True),
               reserved => Msg.tag.reserved),
       authorityTag => Msg.authorityTag,
       words => Msg.words,
       senderDomain => Msg.senderDomain));

   function Call_Accepting
     (Target   : Endpoint;
      Msg      : in out Message;
      Deadline : Unsigned_64;
      Received : out Carried) return MessageTag
   is
      Result : MessageTag;
   begin
      Msg := Accepting (Msg);
      Result := Call (Target, Msg, Deadline);
      Received := Carried_By (Msg);
      return Result;
   end Call_Accepting;

   --  The kind of a carried word, checked with the kernel.
   function Describe_Word (Word : Unsigned_64) return Description is (Describing (Word));

   function Kind_Of (Item : Carried) return Description is
     (if Item.Kind = Present then Describing (Item.Word)
      else (Current => False,
            Why => (if Item.Kind = Refused then Item.Why else ABI.Invalid_Handle)));

   function Accept_Endpoint (Item : Carried) return Accepted_Endpoint is
      D : constant Description := Kind_Of (Item);
   begin
      if not D.Current then
         return (OK => False, Why => D.Why);
      elsif D.Kind /= ABI.Endpoint then
         return (OK => False, Why => ABI.Wrong_Kind);
      end if;
      return (OK => True, Value => K.To_Endpoint (Item.Word));
   end Accept_Endpoint;

   function Accept_Device_Memory (Item : Carried) return Accepted_Device_Memory is
      D : constant Description := Kind_Of (Item);
   begin
      if not D.Current then
         return (OK => False, Why => D.Why);
      elsif D.Kind /= ABI.Device_Memory then
         return (OK => False, Why => ABI.Wrong_Kind);
      end if;
      return (OK => True, Value => K.To_Device_Memory (Item.Word));
   end Accept_Device_Memory;

   function Accept_IO_Ports (Item : Carried) return Accepted_IO_Ports is
      D : constant Description := Kind_Of (Item);
   begin
      if not D.Current then
         return (OK => False, Why => D.Why);
      elsif D.Kind /= ABI.IO_Ports then
         return (OK => False, Why => ABI.Wrong_Kind);
      end if;
      return (OK => True, Value => K.To_IO_Ports (Item.Word));
   end Accept_IO_Ports;

   function Accept_Interrupt (Item : Carried) return Accepted_Interrupt is
      D : constant Description := Kind_Of (Item);
   begin
      if not D.Current then
         return (OK => False, Why => D.Why);
      elsif D.Kind /= ABI.Interrupt then
         return (OK => False, Why => ABI.Wrong_Kind);
      end if;
      return (OK => True, Value => K.To_Interrupt (Item.Word));
   end Accept_Interrupt;

   function Accept_Notification (Item : Carried) return Accepted_Notification is
      D : constant Description := Kind_Of (Item);
   begin
      if not D.Current then
         return (OK => False, Why => D.Why);
      elsif D.Kind /= ABI.Notification then
         return (OK => False, Why => ABI.Wrong_Kind);
      end if;
      return (OK => True, Value => K.To_Notification (Item.Word));
   end Accept_Notification;

   function Accept_Waker (Item : Carried) return Accepted_Waker is
      D : Description;
   begin
      if Item.Kind /= Present then
         return (OK => False, Why => ABI.Invalid_Handle);
      end if;
      D := Describe_Word (Item.Word);
      if not D.Current then
         return (OK => False, Why => D.Why);
      elsif D.Kind /= ABI.Notification_Object then
         return (OK => False, Why => ABI.Wrong_Kind);
      end if;
      return (OK => True, Value => Notifications.To_Waker (Item.Word));
   end Accept_Waker;

   function Accept_Memory (Item : Carried) return Accepted_Memory is
      D : Description;
   begin
      if Item.Kind /= Present then
         return (OK => False, Why => ABI.Invalid_Handle);
      end if;
      D := Describe_Word (Item.Word);
      if not D.Current then
         return (OK => False, Why => D.Why);
      elsif D.Kind /= ABI.Memory then
         return (OK => False, Why => ABI.Wrong_Kind);
      end if;
      return (OK => True, Value => Memory_Objects.From_Word (Item.Word));
   end Accept_Memory;

   ---------------------------------------------------------------------------
   --  Handles in messages
   ---------------------------------------------------------------------------
   function Moved_Word (Word : Unsigned_64) return Sent_Handle is
     ((Words => [ABI.Source => Word, others => 0]));

   function Moved (Item : Endpoint) return Sent_Handle is (Moved_Word (K.Word (Item)));
   function Moved (Item : Process) return Sent_Handle is (Moved_Word (K.Word (Item)));
   function Moved (Item : Device_Memory) return Sent_Handle is (Moved_Word (K.Word (Item)));
   function Moved (Item : IO_Ports) return Sent_Handle is (Moved_Word (K.Word (Item)));
   function Moved (Item : Interrupt) return Sent_Handle is (Moved_Word (K.Word (Item)));
   function Moved (Item : Notification) return Sent_Handle is (Moved_Word (K.Word (Item)));
   function Moved (Item : Notifications.Waker) return Sent_Handle is
     (Moved_Word (Notifications.Word_Of (Item)));
   function Moved (Item : Memory_Objects.Memory) return Sent_Handle is
     (Moved_Word (Memory_Objects.Word_Of (Item)));
   function Moved (Item : Scheduling) return Sent_Handle is (Moved_Word (K.Word (Item)));

   function Moved (Item : Carried) return Sent_Handle is (Moved_Word (Item.Word));

   function Copied (Copy : Derivation) return Sent_Handle is
      Words : ABI.Derivation := K.Derivation_Words (Copy);
   begin
      Words (ABI.Flags) := Words (ABI.Flags) or ABI.Copy_Handle;
      return (Words => Words);
   end Copied;

   --  A Capability_ABI.Transfer_List, as the kernel reads and writes it.
   type Entry_List is array (Handle_Index) of ABI.Derivation;
   type Transfer_List is record
      Header  : ABI.Transfer_Header := [others => 0];
      Entries : Entry_List := [others => [others => 0]];
      Words   : Handle_Words := [others => 0];
   end record
     with Size => ABI.Transfer_List_Bytes * 8;
   for Transfer_List use record
      Header  at 0 range 0 .. ABI.Transfer_Header_Bytes * 8 - 1;
      Entries at ABI.Transfer_Entries_Offset
        range 0 .. Max_Message_Handles * ABI.Derivation_Bytes * 8 - 1;
      Words   at ABI.Transfer_Words_Offset
        range 0 .. Max_Message_Handles * ABI.Word_Bytes * 8 - 1;
   end record;

   function List_Of (Handles : Sent_Handles; Capacity : Handle_Count) return Transfer_List;
   function Received_Of (List : Transfer_List) return Received_Handles;
   function Reply_Result_Of (Result : Unsigned_64; List : Transfer_List) return Reply_Result;

   function List_Of (Handles : Sent_Handles; Capacity : Handle_Count) return Transfer_List is
      List : Transfer_List;
   begin
      List.Header (ABI.Sent_Count) := Unsigned_64 (Handles'Length);
      List.Header (ABI.Take_Capacity) := Unsigned_64 (Capacity);
      for K in Handles'Range loop
         List.Entries (K - Handles'First + 1) := Handles (K).Words;
      end loop;
      return List;
   end List_Of;

   function Received_Of (List : Transfer_List) return Received_Handles is
      Count : constant Unsigned_64 := List.Header (ABI.Received_Count);
      Code  : constant Unsigned_64 := List.Header (ABI.Refusal_Code);
   begin
      if Count in 1 .. Max_Message_Handles then
         return (Count => Handle_Count (Count), Words => List.Words, Why => ABI.Not_Accepted);
      end if;
      return (Count => 0, Words => [others => 0],
              Why => (if ABI.Is_Refusal_Word (Code) then ABI.To_Refusal (Code)
                      else ABI.Not_Accepted));
   end Received_Of;

   function Carried_At (Item : Received_Handles; K : Handle_Index) return Carried is
     (if Item.Count = 0 then (Kind => Refused, Why => Item.Why)
      elsif K > Item.Count then (Kind => Absent)
      else (Kind => Present, Word => Item.Words (K)));

   function Reply_Result_Of (Result : Unsigned_64; List : Transfer_List) return Reply_Result is
      Why : Refusal;
      At_Entry : constant Unsigned_64 := List.Header (ABI.Refused_Entry);
   begin
      if ABI.Is_Handle_Word (Result) then
         return (Outcome => Transferred);
      end if;
      Why := K.Refusal_Of (Result);
      if Why in ABI.Limit_Reached | ABI.Table_Full | ABI.Out_Of_Memory then
         return (Outcome => Delivered_Refused, Why => Why, Refused_Entry => 0);
      end if;
      return (Outcome => Refused, Why => Why,
              Refused_Entry => (if At_Entry <= Max_Message_Handles
                                then Handle_Count (At_Entry) else 0));
   end Reply_Result_Of;

   function Reply_With
     (Requester : CuBit.Messages.Process_ID;
      Msg       : Message;
      Handles   : Sent_Handles) return Reply_Result
   is
      pragma Unreferenced (Requester);
      List   : aliased Transfer_List := List_Of (Handles, 0);
      Answer : aliased Message := Msg;
      Result : constant Unsigned_64 :=
        K.Call (K.Reply_Recv, EP.Reply_Current,
                Address_Word (Answer'Address), Address_Word (List'Address),
                0, 0, 0, EP.Now);
   begin
      return Reply_Result_Of (Result, List);
   end Reply_With;

   function Reply_Saved_With
     (Item : Reply; Msg : Message; Handles : Sent_Handles) return Reply_Result
   is
      List   : aliased Transfer_List := List_Of (Handles, 0);
      Answer : aliased Message := Msg;
      Result : constant Unsigned_64 :=
        K.Call (K.Reply_Recv, K.Word (Item),
                Address_Word (Answer'Address), Address_Word (List'Address),
                0, 0, 0, EP.Now);
   begin
      return Reply_Result_Of (Result, List);
   end Reply_Saved_With;

   function Call_With
     (Target   : Endpoint;
      Msg      : in out Message;
      Deadline : Unsigned_64;
      Handles  : Sent_Handles;
      Capacity : Handle_Count) return Call_Result
   is
      List : aliased Transfer_List := List_Of (Handles, Capacity);
      Tag  : constant MessageTag :=
        Word_Tag (K.Call (K.Call_Endpoint, K.Word (Target),
                          Address_Word (Msg'Address), Address_Word (List'Address),
                          Microseconds (Deadline)));
      At_Entry : constant Unsigned_64 := List.Header (ABI.Refused_Entry);
      Answered : constant Boolean :=
        List.Header (ABI.Outcome) = ABI.Call_Outcome'Enum_Rep (ABI.Answered);
   begin
      --  Answered (the kernel says so, never the tag): Refusal_Code is 0
      --  when the call met its server (its handles went) and Not_Accepted
      --  when they are still this process's.
      return (Tag           => Tag,
              Received      => Received_Of (List),
              Refused_Entry => (if At_Entry <= Max_Message_Handles
                                then Handle_Count (At_Entry) else 0),
              Answered      => Answered,
              Sent_Taken    => Answered
                               and then Handles'Length > 0
                               and then List.Header (ABI.Refusal_Code) = 0);
   end Call_With;

   function Offers (Request : Message) return Boolean is
     (Request.tag.ipc.Capability_Offered);

   ---------------------------------------------------------------------------
   --  Receiving
   ---------------------------------------------------------------------------
   --  This process's receive capacity (every receiving thread's), and what
   --  each thread's last request brought (made on its first).
   Receive_Capacity : Handle_Count := 0 with Atomic;
   type Arrival is record
      Count   : Handle_Count := 0;
      Words   : Handle_Words := [others => 0];
      From    : Unsigned_64 := 0;
      Pending : Boolean := False;
   end record;
   --  The thread's own (no allocation: the libc's Ada has no allocator).
   Arrivals : Arrival :=
     (Count => 0, Words => [others => 0], From => 0, Pending => False)
   with Thread_Local_Storage;

   procedure Accept_Handles (Capacity : Natural) is
   begin
      Receive_Capacity := Capacity;
   end Accept_Handles;

   --  Handles a request brought that nobody took: closed before the next
   --  receive (they are this process's; nothing else will name them).
   procedure Drop_Untaken;
   procedure Drop_Untaken is
      Ignore : Unsigned_64;
   begin
      if Arrivals.Pending then
         for J in 1 .. Arrivals.Count loop
            Ignore := K.Call (K.Close_Handle, Arrivals.Words (J));
         end loop;
         Arrivals.Pending := False;
         Arrivals.Count := 0;
      end if;
   end Drop_Untaken;

   --  REPLY_RECV with a receive list on the stack. Only its header is set
   --  (a Transfer_List is kilobytes, and a server's every receive passes
   --  one): the kernel reads Sent_Count and Take_Capacity, and writes the
   --  results and the words only when handles came.
   function Receive_Taking
     (Target, Answer_At, Recv_EP, Msg_At, Deadline_Us : Unsigned_64) return Unsigned_64;
   function Receive_Taking
     (Target, Answer_At, Recv_EP, Msg_At, Deadline_Us : Unsigned_64) return Unsigned_64
   is
      Result : Unsigned_64;
      Count  : Unsigned_64;
      Raw    : aliased array (1 .. ABI.Transfer_List_Bytes / 8) of Unsigned_64;
      List   : Transfer_List with Import, Address => Raw'Address;
   begin
      List.Header (ABI.Sent_Count) := 0;
      List.Header (ABI.Take_Capacity) := Unsigned_64 (Receive_Capacity);
      List.Header (ABI.Take_Adopted_Pages) := 0;
      List.Header (ABI.Received_Count) := 0;
      Result := K.Call (K.Reply_Recv, Target, Answer_At, 0, Recv_EP, Msg_At,
                        Address_Word (Raw'Address), Deadline_Us);
      Count := List.Header (ABI.Received_Count);
      if EP.Received (Result) and then Count in 1 .. Max_Message_Handles then
         Arrivals.Count := Handle_Count (Count);
         --  Only the words that came, one by one in general registers: a
         --  receive leaves the caller's vector registers as they were (no
         --  SSE block copy; async-ipc's fpu-server-restore probe).
         for K in 1 .. Handle_Count (Count) loop
            pragma Loop_Optimize (No_Vector);
            Arrivals.Words (K) := List.Words (K);
         end loop;
         Arrivals.From := Result;
         Arrivals.Pending := True;
      end if;
      return Result;
   end Receive_Taking;

   function Receive_With
     (Target, Answer_At, Msg_At, Deadline_Us : Unsigned_64) return Unsigned_64;
   function Receive_With
     (Target, Answer_At, Msg_At, Deadline_Us : Unsigned_64) return Unsigned_64
   is
      Recv_EP : constant Unsigned_64 := Own_Recv_Handle;
   begin
      Drop_Untaken;
      if Receive_Capacity > 0 then
         return Receive_Taking (Target, Answer_At, Recv_EP, Msg_At, Deadline_Us);
      end if;
      return K.Call (K.Reply_Recv, Target, Answer_At, 0, Recv_EP, Msg_At, 0, Deadline_Us);
   end Receive_With;

   function Receive_Request
     (Msg : out Message; Deadline : Unsigned_64; Requests_Only : Boolean := False)
      return Unsigned_64
   is
   begin
      if Requests_Only and then Deadline /= 0 then
         --  A requests-only receive must be a look (Now); ask the kernel with
         --  an invalid action word so the refusal comes from ReplyRecv itself.
         return K.Call (K.Reply_Recv, 99, 0, 0, 0, 0, 0, 0);
      end if;
      if CuBit.Bootstrap_Client.Has_Deferred then
         declare
            From  : Unsigned_64;
            Found : Boolean;
         begin
            CuBit.Bootstrap_Client.Pop_Deferred (Msg'Address, From, Found);
            if Found then
               return From;
            end if;
         end;
      end if;
      --  Msg is written only by the kernel (or pure GP stores in
      --  Reply_Recv_Registers): no SSE block copy touches caller XMM registers.
      if Deadline = CuBit.Messages.Wait_Forever and then Receive_Capacity = 0 then
         Drop_Untaken;
         return K.Reply_Recv_Registers
           (EP.No_Reply_In_Registers, Own_Recv_Handle, System.Null_Address, Msg'Address);
      end if;
      return Receive_With
        (EP.No_Reply, 0, Address_Word (Msg'Address), Microseconds (Deadline));
   end Receive_Request;

   function Reply_And_Receive
     (Requester : CuBit.Messages.Process_ID; Answer : Message; Msg : out Message)
      return Unsigned_64
   is
      pragma Unreferenced (Requester);
   begin
      if Receive_Capacity = 0 then
         Drop_Untaken;
         return K.Reply_Recv_Registers
           (EP.Reply_Current_In_Registers, Own_Recv_Handle, Answer'Address, Msg'Address);
      end if;
      declare
         Answering : aliased Message := Answer;
      begin
         return Receive_With
           (EP.Reply_Current, Address_Word (Answering'Address),
            Address_Word (Msg'Address), EP.Forever);
      end;
   end Reply_And_Receive;

   function Answer_Current
     (Requester : CuBit.Messages.Process_ID; Answer : Message) return Boolean
   is
      pragma Unreferenced (Requester);
      Answering : aliased Message := Answer;
   begin
      return K.Call (K.Reply_Recv, EP.Reply_Current,
                     Address_Word (Answering'Address), 0, 0, 0, 0, EP.Now) = 1;
   end Answer_Current;

   function Take_Offered
     (Requester : CuBit.Messages.Process_ID;
      Capacity  : Handle_Count := Max_Message_Handles) return Received_Handles is
   begin
      if not Arrivals.Pending
        or else Arrivals.From /= CuBit.Messages.To_Word (Requester)
        or else Arrivals.Count > Capacity
      then
         return (Count => 0, Words => [others => 0], Why => ABI.Not_Accepted);
      end if;
      Arrivals.Pending := False;
      return (Count => Arrivals.Count, Words => Arrivals.Words, Why => ABI.Not_Accepted);
   end Take_Offered;

end CuBit.Handles.IPC;
