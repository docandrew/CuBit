------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Call, Send and ReplyRecv (IPC revision 2, S2): the meetings at an
--  endpoint. Shared by the kernel (Syscall.Calls) and the runtime
--  (CuBit.Handles.IPC, CuBit.Messages).
--
--  @description
--  An endpoint holds only blocked threads. A caller meets a receiver: the
--  message and the call's handles (Capability_ABI.Transfer_List) pass in
--  the meeting, all or none, within what the receiver declared it takes;
--  nothing is queued. Today's endpoint capabilities name a process: they
--  meet at that process's default endpoint, and the capability's
--  authority tag is the badge the receiver sees.
--
--  CALL (Call_Number): arg0 the handle (an endpoint, or a kernel object
--  the call invokes), arg1 the address of the Message (in: the request;
--  out: the reply), arg2 the address of a Transfer_List or 0, arg3 the
--  deadline. Returns the reply's tag word (label 0: not delivered). The
--  deadline covers the meeting and the reply. With a list, its
--  Take_Capacity is how many handles the reply may carry; the kernel
--  writes the results (Received_Count, Refused_Entry, Refusal_Code,
--  Outcome) and the reply's handle words.
--
--  SEND (Send_Number): arg0 an endpoint handle, arg1 the Message, arg2 a
--  Transfer_List or 0, arg3 the deadline. A meeting without a reply: it
--  returns when the receiver has taken the message (Taken), or not
--  (Not_Delivered, Send_Timed_Out). The receiver sees a one-way message
--  (no reply authority).
--
--  REPLY_RECV (Reply_Recv_Number): answer, then wait for the next request.
--    arg0  whom the reply answers: the requester's identity word (the
--          thread's current reply authority), a saved reply's handle
--          (Saved_Reply), or 0 (no reply);
--    arg1  the reply Message's address (0 with arg0 = 0);
--    arg2  a Transfer_List of handles the reply carries, or 0;
--    arg3  where the next request goes (a Message), or 0: no receive;
--    arg4  a Transfer_List whose Take_Capacity is how many handles this
--          receive takes with a request (they are installed at the
--          meeting; when some came the kernel writes the results, from
--          Received_Count on, and their words; the caller zeroes
--          Received_Count first), or 0: none;
--    arg5  the deadline (Now: look once);
--    arg6  the Flags.
--  With a receive, the result is the request's sender identity word (0:
--  the kernel's notice or event), or Nothing when the deadline passed.
--  Without one, the reply's result: 1 delivered, 0 not; with handles, as
--  a reply with handles answers (the first handle word in the requester's
--  table, or a refusal word). With Save_Current alone, the thread's
--  current reply authority becomes a handle in its table (the handle
--  word, or a refusal word).
--
--  Deadlines (all three): an absolute microsecond on the user monotonic
--  clock (CuBit.Monotonic, the kernel's Time.Read_User_Monotonic), Now or
--  Forever, spelled out.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package Endpoint_ABI with Pure, SPARK_Mode is

   Call_Number       : constant := 152;
   Send_Number       : constant := 153;
   Reply_Recv_Number : constant := 154;

   Now     : constant Unsigned_64 := 0;
   Forever : constant Unsigned_64 := Unsigned_64'Last;

   --  REPLY_RECV's Flags (arg6).
   Saved_Reply   : constant := 2 ** 0;   --  arg0 is a saved reply's handle
   Requests_Only : constant := 2 ** 1;   --  take requests, never events
   Save_Current  : constant := 2 ** 2;   --  set the current reply aside
   Known_Flags   : constant := Saved_Reply + Requests_Only + Save_Current;

   --  REPLY_RECV with a receive: nothing came before the deadline (or
   --  the receiving process is ending). A Forever receive returns only
   --  with something received.
   Nothing : constant Unsigned_64 := Unsigned_64'Last;
   --  REPLY_RECV refused its arguments (unknown flags, an address the
   --  caller may not write, a malformed list, Save_Current with a reply
   --  or a receive): nothing was answered or received.
   Refused : constant Unsigned_64 := Unsigned_64'Last - 1;

   --  REPLY_RECV on an endpoint's receive right (IPC revision 2, S2b; not
   --  answered yet): the endpoint has ended (its right closed, its holder
   --  gone), or the handle no longer names the receive right (moved or
   --  closed). Nothing was received.
   Endpoint_Ended : constant Unsigned_64 := Unsigned_64'Last - 2;
   Right_Moved    : constant Unsigned_64 := Unsigned_64'Last - 3;

   --  A receive's result names something received: a sender's identity
   --  word, or 0 (the kernel's notice or event). Nothing, Refused,
   --  Endpoint_Ended and Right_Moved name no sender: an identity word has a
   --  32-bit generation above a 24-bit slot (Process_Identities), so none
   --  reaches Right_Moved. Every consumer tests this, never the words one
   --  by one.
   function Received (Result : Unsigned_64) return Boolean is
     (Result < Right_Moved);

   --  SEND's results.
   Not_Delivered  : constant Unsigned_64 := 0;
   Taken          : constant Unsigned_64 := 1;
   Send_Timed_Out : constant Unsigned_64 := 2;
   --  The send waited with a send capability that a Revoke made stale
   --  (S2b; not answered yet).
   Send_Revoked   : constant Unsigned_64 := 3;

   ---------------------------------------------------------------------------
   --  Created endpoints (IPC revision 2, S2b; PLAN-V2 12.3, 12.6). The
   --  object operations are Calls, with the reply's word 0 an Outcome:
   --    Create  on the caller's own process handle (Write): a new endpoint,
   --            charged to the caller; (1) = its receive right, or with
   --            Handle_Refused the table's refusal word
   --            (Capability_ABI.Endpoint_Recv), one per endpoint. Closing
   --            it, or the holder's exit, ends the endpoint.
   --  A process holds at most Per_Process_Endpoints receive rights, so
   --  every process may hold its whole limit at once in the id space.
   ---------------------------------------------------------------------------
   --  Endpoint ids: 1 .. Default_Endpoints are processes' own endpoints
   --  (id = PID, never revocable); created ones come after.
   Default_Endpoints : constant := 255;
   Max_Endpoint_Id   : constant := 4096;
   Per_Process_Endpoints : constant := 15;
   pragma Compile_Time_Error
     ((Max_Endpoint_Id - Default_Endpoints) / Default_Endpoints < Per_Process_Endpoints,
      "every process must be able to hold its whole endpoint limit at once");

   --  Labels (one block, after Memory_Object_ABI's 16#10xx#).
   Create_Label : constant := 16#1101#;

   function Is_Label (Label : Unsigned_64) return Boolean is
     (Label = Create_Label);

   --  Limit_Reached: the caller holds Per_Process_Endpoints already.
   --  Handle_Refused: the caller's table refused the receive right; (1) =
   --  its Capability_ABI refusal word (its handle limit, say). Nothing is
   --  left behind either way: no endpoint, no charge.
   type Outcome is (Ok, Refused_Call, Limit_Reached, No_Memory, Handle_Refused);
   for Outcome use
     (Ok => 0, Refused_Call => 1, Limit_Reached => 2, No_Memory => 3, Handle_Refused => 4);

end Endpoint_ABI;
