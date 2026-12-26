------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  IPC by handle (CAP-002): calls through endpoints, receives, saved
--  replies, giving a handle up, and capabilities carried by calls and
--  replies.
--
--  @description
--  Calls meet their receiver at an endpoint (IPC revision 2, S2;
--  Endpoint_ABI): CALL, SEND and REPLY_RECV. A capability enters a running
--  process's table only by its own act: in a reply to its own request that
--  said it takes some (Call_Accepting, Call_With's Capacity), or with a
--  request its receive said it takes some with (Accept_Handles). Accept_*
--  then checks the kind of what arrived.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Handles.Memory_Objects;
with CuBit.Handles.Notifications;
with CuBit.Messages;

package CuBit.Handles.IPC is

   subtype Message is CuBit.Messages.Message;
   subtype MessageTag is CuBit.Messages.MessageTag;

   ---------------------------------------------------------------------------
   --  Endpoints. The deadline is an absolute monotonic millisecond or
   --  CuBit.Messages.Wait_Forever, spelled out; it covers the meeting and
   --  the reply.
   ---------------------------------------------------------------------------
   --  Register this process's own created-endpoint receive right (used by
   --  devmgr and procmgr, whose handle arrives in Boot_Roots rather than a
   --  startup table). All other programs load "self-recv" lazily from Startup.
   procedure Use_Own_Endpoint (Handle_Word : Unsigned_64);

   --  Register this process's own CAP_PROCESS handle (used by devmgr and
   --  procmgr via CuBit.Handles.Control.Use_Self_Process; all other programs
   --  load "self-process" lazily from Startup_State).
   procedure Use_Self_Process (Handle_Word : Unsigned_64);

   --  A call whose reply's tag is all that is wanted.
   function Send (Target : Endpoint; Msg : Message; Deadline : Unsigned_64)
     return MessageTag;
   function Call (Target : Endpoint; Msg : in out Message; Deadline : Unsigned_64)
     return MessageTag;

   --  A one-way meeting (SEND): it returns once the receiver has taken the
   --  message, which it receives as a one-way message (no reply). Nothing
   --  is queued: Timed_Out when no receiver took it by the deadline.
   type Positive_Timeout_Ms is range 1 .. 3_600_000;
   type Send_Deadline is private;

   function After (Timeout : Positive_Timeout_Ms) return Send_Deadline;
   function Indefinitely return Send_Deadline;

   type Send_Outcome is (Taken, Not_Delivered, Timed_Out);

   function Send_One_Way
     (Target   : Endpoint;
      Msg      : Message;
      Deadline : Send_Deadline) return Send_Outcome;

   function Send_One_Way
     (Target  : Endpoint;
      Msg     : Message;
      Timeout : Positive_Timeout_Ms) return Send_Outcome;

   --  Explicitly non-blocking one-way send (deadline = now): returns Taken
   --  only if the receiver is already waiting; drops immediately otherwise.
   --  Never use in ring, doorbell, audio, GPU, or readiness paths.
   function Try_Send_Drop_If_Busy
     (Target : Endpoint;
      Msg    : Message) return Send_Outcome;

   ---------------------------------------------------------------------------
   --  Receiving (REPLY_RECV). Each receive takes the next request (a call,
   --  an asynchronous request, a one-way message) or, unless Requests_Only,
   --  an event or kernel notice; callers waiting at this process's endpoint
   --  are taken one process at a time. Deadline: an absolute monotonic
   --  millisecond, CuBit.Messages.Wait_Forever, or 0 (look once).
   --  The result is the request's sender identity word (0: the kernel's
   --  notice or event), or Endpoint_ABI.Nothing when none came. These are
   --  what CuBit.Messages' receive family is made of.
   ---------------------------------------------------------------------------
   function Receive_Request
     (Msg : out Message; Deadline : Unsigned_64; Requests_Only : Boolean := False)
      return Unsigned_64;

   --  Answer Requester's request (the thread's current reply authority),
   --  then receive the next one (for ever) in the same call.
   function Reply_And_Receive
     (Requester : CuBit.Messages.Process_ID; Answer : Message; Msg : out Message)
      return Unsigned_64;

   --  Answer Requester's request (the thread's current reply authority).
   --  True when it was delivered.
   function Answer_Current
     (Requester : CuBit.Messages.Process_ID; Answer : Message) return Boolean;

   --  How many handles this process's receives take with a request (none
   --  until it says; every receiving thread's): they arrive in the meeting,
   --  in this process's table, and Take_Offered names them. A request
   --  carrying more is refused to its caller, and nothing moves. Handles
   --  that came and were not taken with Take_Offered are closed when the
   --  thread receives again.
   procedure Accept_Handles (Capacity : Natural)
   with Pre => Capacity <= ABI.Max_Message_Handles;

   ---------------------------------------------------------------------------
   --  Saved replies (answer a request later).
   ---------------------------------------------------------------------------
   type Saved_Reply (Saved : Boolean := False) is record
      case Saved is
         when True  => Handle : Reply;
         when False => Why    : Refusal := ABI.Invalid_Argument;
      end case;
   end record;

   --  The calling thread's current reply authority becomes a handle. On a
   --  refusal the thread keeps it (and can still answer now).
   function Save_Reply return Saved_Reply;

   --  Answer a saved request; the saved reply is used up either way.
   --  True when the answer was delivered.
   function Answer (Item : Reply; Msg : Message) return Boolean;

   ---------------------------------------------------------------------------
   --  Giving a handle up. Closing a saved reply unanswered ends its
   --  request: a synchronous caller wakes with CuBit.Messages.REPLY_ENDED
   --  (Ending_Of gives Call_Ended), an asynchronous one completes
   --  COMPLETION_CANCELLED.
   ---------------------------------------------------------------------------
   type Close_Result (Closed : Boolean := False) is record
      case Closed is
         when True  => null;
         when False => Why : Refusal := ABI.Invalid_Handle;
      end case;
   end record;
   function Close (Item : Endpoint) return Close_Result;
   function Close (Item : Reply) return Close_Result;
   function Close (Item : Process) return Close_Result;
   function Close (Item : Device_Memory) return Close_Result;
   function Close (Item : IO_Ports) return Close_Result;
   function Close (Item : Interrupt) return Close_Result;
   function Close (Item : Notification) return Close_Result;
   function Close (Item : Scheduling) return Close_Result;
   function Close_Word (Word : Unsigned_64) return Close_Result;

   ---------------------------------------------------------------------------
   --  What a handle names (INSPECT_CAPABILITY on this process's table).
   ---------------------------------------------------------------------------
   type Description (Current : Boolean := False) is record
      case Current is
         when True =>
            Kind          : ABI.Kind := ABI.No_Capability;
            Held          : Rights;
            Authority_Tag : Unsigned_64 := 0;
            --  A process identity for endpoint, process and CSPACE kinds;
            --  the first address, port, vector or role for ranges.
            Object        : Unsigned_64 := 0;
            Parameter     : Unsigned_64 := 0;
         when False =>
            Why           : Refusal := ABI.Invalid_Handle;
      end case;
   end record;
   function Describe (Item : Endpoint) return Description;
   function Describe (Item : Process) return Description;
   function Describe (Item : Device_Memory) return Description;
   function Describe (Item : IO_Ports) return Description;
   function Describe (Item : Platform_Power) return Description;
   function Describe (Item : Trace) return Description;
   function Describe (Item : Process_Listing) return Description;
   function Describe (Item : Test_Console) return Description;
   function Describe (Item : VM_Create) return Description;
   function Describe (Item : Domain) return Description;
   function Describe (Item : Interrupt) return Description;
   function Describe (Item : Notification) return Description;
   function Describe (Item : Scheduling) return Description;
   --  The same for a handle word of any kind (a carried word, a debug
   --  session's): what CuBit.Handles.Debug checks a carried session with.
   function Describe_Word (Word : Unsigned_64) return Description;

   ---------------------------------------------------------------------------
   --  Capabilities in replies.
   ---------------------------------------------------------------------------
   --  What a reply carried. Absent: nothing (the server answered without
   --  one). Present: a handle in this process's table. Refused: the server sent one and this process's table could not
   --  take it (its limit or memory).
   type Carried_Kind is (Absent, Present, Refused);
   type Carried (Kind : Carried_Kind := Absent) is record
      case Kind is
         when Absent  => null;
         when Present => Word : Unsigned_64 := 0;
         when Refused => Why  : Refusal := ABI.Limit_Reached;
      end case;
   end record;
   --  Giving up whatever a reply carried, whatever its kind: Present is
   --  closed like any handle; Absent and Refused hold nothing and report
   --  Closed. Item is left as it was, so a failed close keeps the handle.
   function Close (Item : Carried) return Close_Result;

   --  What a delivered reply (or an asynchronous completion's message)
   --  carries, from the flags only the kernel sets.
   function Carried_By (Reply_Message : Message) return Carried;

   --  A request that accepts one capability in its reply: Call with the
   --  Accepts_Capability flag, then Carried_By on the reply.
   function Call_Accepting
     (Target   : Endpoint;
      Msg      : in out Message;
      Deadline : Unsigned_64;
      Received : out Carried) return MessageTag;

   --  Typed acceptance: the carried handle, if it is of this kind (checked
   --  with the kernel); otherwise the null handle, and Why says.
   type Accepted_Endpoint (OK : Boolean := False) is record
      case OK is
         when True  => Value : Endpoint;
         when False => Why   : Refusal := ABI.Wrong_Kind;
      end case;
   end record;
   type Accepted_Device_Memory (OK : Boolean := False) is record
      case OK is
         when True  => Value : Device_Memory;
         when False => Why   : Refusal := ABI.Wrong_Kind;
      end case;
   end record;
   type Accepted_IO_Ports (OK : Boolean := False) is record
      case OK is
         when True  => Value : IO_Ports;
         when False => Why   : Refusal := ABI.Wrong_Kind;
      end case;
   end record;
   type Accepted_Interrupt (OK : Boolean := False) is record
      case OK is
         when True  => Value : Interrupt;
         when False => Why   : Refusal := ABI.Wrong_Kind;
      end case;
   end record;
   type Accepted_Notification (OK : Boolean := False) is record
      case OK is
         when True  => Value : Notification;
         when False => Why   : Refusal := ABI.Wrong_Kind;
      end case;
   end record;
   type Accepted_Waker (OK : Boolean := False) is record
      case OK is
         when True  => Value : Notifications.Waker;
         when False => Why   : Refusal := ABI.Wrong_Kind;
      end case;
   end record;
   type Accepted_Memory (OK : Boolean := False) is record
      case OK is
         when True  => Value : Memory_Objects.Memory;
         when False => Why   : Refusal := ABI.Wrong_Kind;
      end case;
   end record;
   function Accept_Endpoint (Item : Carried) return Accepted_Endpoint;
   function Accept_Device_Memory (Item : Carried) return Accepted_Device_Memory;
   function Accept_IO_Ports (Item : Carried) return Accepted_IO_Ports;
   function Accept_Interrupt (Item : Carried) return Accepted_Interrupt;
   function Accept_Notification (Item : Carried) return Accepted_Notification;
   function Accept_Waker (Item : Carried) return Accepted_Waker;
   function Accept_Memory (Item : Carried) return Accepted_Memory;

   ---------------------------------------------------------------------------
   --  Handles in messages (IPC-013 H1, IPC revision 2 S2). A call or a
   --  reply carries up to Max_Message_Handles handles. Each is MOVED (it
   --  leaves this process's table in the meeting) or COPIED (Copy: the
   --  source needs Grant, and the copy can only keep or narrow it). All or
   --  nothing: a message goes with every handle it names or with none, and
   --  the result says which entry was refused and why. Nothing enters a
   --  table unasked: a reply carries handles only to a call that takes them
   --  (Capacity), a request only to a receive that takes them
   --  (Accept_Handles). A call's handles stay usable here until it meets its
   --  receiver; if it never does (refused, its deadline while it waited, the
   --  server gone) they are still this process's under the same words.
   ---------------------------------------------------------------------------
   Max_Message_Handles : constant := ABI.Max_Message_Handles;
   subtype Handle_Count is Natural range 0 .. Max_Message_Handles;
   subtype Handle_Index is Handle_Count range 1 .. Max_Message_Handles;

   --  One handle a message sends.
   type Sent_Handle is private;
   function Moved (Item : Endpoint) return Sent_Handle;
   function Moved (Item : Process) return Sent_Handle;
   function Moved (Item : Device_Memory) return Sent_Handle;
   function Moved (Item : IO_Ports) return Sent_Handle;
   function Moved (Item : Interrupt) return Sent_Handle;
   function Moved (Item : Notification) return Sent_Handle;
   function Moved (Item : Notifications.Waker) return Sent_Handle;
   function Moved (Item : Memory_Objects.Memory) return Sent_Handle;
   function Moved (Item : Scheduling) return Sent_Handle;
   --  Whatever a message brought, passed on as it is (a broker forwarding a
   --  handle it never uses).
   function Moved (Item : Carried) return Sent_Handle
   with Pre => Item.Kind = Present;
   function Moved_Word (Word : Unsigned_64) return Sent_Handle;
   function Copied (Copy : Derivation) return Sent_Handle;
   type Sent_Handles is array (Positive range <>) of Sent_Handle;

   --  The handles a message brought (in this process's table), or why none.
   type Handle_Words is array (Handle_Index) of Unsigned_64;
   type Received_Handles is record
      Count : Handle_Count := 0;
      Words : Handle_Words := [others => 0];
      --  Count = 0: why (Not_Accepted: nothing came).
      Why   : Refusal := ABI.Not_Accepted;
   end record;
   --  Handle K of what came, as a Carried (Absent past Count; Refused with
   --  Why when nothing came).
   function Carried_At (Item : Received_Handles; K : Handle_Index) return Carried;

   --  Answer the request just received from Requester, carrying Handles.
   --  Refused when the request did not take that many (Not_Accepted: the
   --  reply authority is kept, answer normally) or an entry may not be sent
   --  (Refused_Entry names it): nothing moved. Transferred when every handle
   --  was placed in the requester's table and the reply delivered;
   --  Delivered_Refused when the requester's table refused them (the reply
   --  still went, saying why, and every handle stayed here).
   type Reply_Outcome is (Transferred, Delivered_Refused, Refused);
   type Reply_Result (Outcome : Reply_Outcome := Refused) is record
      case Outcome is
         when Transferred => null;
         when Delivered_Refused | Refused =>
            Why           : Refusal := ABI.Not_Accepted;
            Refused_Entry : Handle_Count := 0;
      end case;
   end record;
   function Reply_With
     (Requester : CuBit.Messages.Process_ID;
      Msg       : Message;
      Handles   : Sent_Handles) return Reply_Result
   with Pre => Handles'Length in 1 .. Max_Message_Handles;

   --  The same for a request set aside with Save_Reply. Refused (the saved
   --  reply kept) when it did not take them or an entry may not be sent.
   function Reply_Saved_With
     (Item : Reply; Msg : Message; Handles : Sent_Handles) return Reply_Result
   with Pre => Handles'Length in 1 .. Max_Message_Handles;

   --  A call carrying Handles (none is fine) that takes up to Capacity
   --  handles back in its reply (Received). Answered: a reply arrived (the
   --  server's, whatever its label: a label-0 reply has Tag NULL_TAG, or
   --  the kernel's: the deadline, the server gone). Not Answered: the call
   --  was not delivered, Received.Why says why (Refused_Entry the entry) and
   --  nothing moved. Sent_Taken: the call met its server, so Handles went
   --  there (the moved ones are no longer this process's). When it did not
   --  (refused, its deadline while it waited, the server gone) every handle
   --  sent is still this process's under the same handle word.
   type Call_Result is record
      Tag           : MessageTag := CuBit.Messages.NULL_TAG;
      Received      : Received_Handles;
      Refused_Entry : Handle_Count := 0;
      Answered      : Boolean := False;
      Sent_Taken    : Boolean := False;
   end record;
   function Call_With
     (Target   : Endpoint;
      Msg      : in out Message;
      Deadline : Unsigned_64;
      Handles  : Sent_Handles;
      Capacity : Handle_Count) return Call_Result
   with Pre => Handles'Length <= Max_Message_Handles;

   --  Whether a received request carries handles.
   function Offers (Request : Message) return Boolean;

   --  The handles Requester's request (the one this thread received last)
   --  brought, at most Capacity: they are this process's now. Count = 0:
   --  Why says why (Not_Accepted: nothing came with it, it was another
   --  sender's, or more than Capacity came: then they stay, and close when
   --  the thread receives again). Taken once.
   function Take_Offered
     (Requester : CuBit.Messages.Process_ID;
      Capacity  : Handle_Count := Max_Message_Handles) return Received_Handles;

private
   type Send_Deadline is record
      Forever    : Boolean := False;
      Timeout_Ms : Positive_Timeout_Ms := 1;
   end record;

   type Sent_Handle is record
      Words : ABI.Derivation := [others => 0];
   end record;

end CuBit.Handles.IPC;
