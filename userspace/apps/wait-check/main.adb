------------------------------------------------------------------------------
--  WAIT (ABI-002 slice 2) and the readiness page (KERN-013).
--
--  Each source class polled with Now, empty and then with an entry this
--  program queued to itself (a request by capSubmit to its own endpoint, a
--  completion by answering it, an event sent to itself); a deadline that
--  expires (Messages and Ready forms); the timer; the forms the kernel does
--  not offer refused; and the readiness counters: each moves by exactly one
--  per entry queued and never goes down.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Console_Route;
with Interfaces; use Interfaces;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Handles; use CuBit.Handles;
with CuBit.Handles.Startup;
with CuBit.Process_Calls;
with CuBit.Startup_Tables;
with CuBit.Readiness;
with CuBit.Monotonic;
with CuBit.Waits;
with Clock_Publication;
with Notification_ABI;
with Endpoint_ABI;
with CuBit.Handles.IPC;
with CuBit.Handles.Notifications;
with Wait_Check_Helper;

procedure Main is
   package NA renames Notification_ABI;
   --  A look (REPLY_RECV with deadline Now): the sender word, or Nothing.
   function Look (M : out Message; Requests_Only : Boolean := False) return Unsigned_64 is
     (CuBit.Handles.IPC.Receive_Request (M, 0, Requests_Only));
   package R renames CuBit.Readiness;
   package ST renames CuBit.Startup_Tables;
   use type R.Count;
   use type Clock_Publication.Milliseconds;
   use type Clock_Publication.Microseconds;
   LF : constant Character := ASCII.LF;
   Passed : Boolean := True;
   Probe_Label : constant Unsigned_32 := 16#0A17#;
   Expiry_Ms   : constant Clock_Publication.Milliseconds := 30;
   Timer_Us    : constant Clock_Publication.Microseconds := 5_000;
   Activity_Us : constant Clock_Publication.Microseconds := 2_000;
   Max_Activity_Us : constant Clock_Publication.Microseconds := 500_000;
   Self : Endpoint;

   procedure Check (Condition : Boolean; Name : String) is
   begin
      debugPrint ("wait-check: " & Name & (if Condition then " PASS" else " FAIL") & LF);
      Passed := Passed and Condition;
   end Check;

   function Probe return Message is
     ((tag => (label => Probe_Label, length => 1, protocol => 0, ipc => <>, reserved => 0),
       authorityTag => 0, words => [1, 0, 0, 0], senderDomain => <>));

   M : aliased Message := NULL_MESSAGE;
   Word : aliased Unsigned_32 := 7;
   Result : Unsigned_64;
   Before, After : R.Count;
   Started_Ms : Clock_Publication.Milliseconds;
   Started_Us : Clock_Publication.Microseconds;
   Elapsed_Us : Clock_Publication.Microseconds;
begin
   --  ABI-002: debug text into its logstore ring, never the kernel console.
   CuBit.Console_Route.Route_Named ("logstore");
   Self := CuBit.Handles.Startup.Endpoint_Named (ST.Self_Text);

   --  Every class empty: Now looks once and finds nothing.
   Check (Look (M, Requests_Only => True) = Endpoint_ABI.Nothing,
          "Now on requests, empty");
   Check (Look (M) = Endpoint_ABI.Nothing, "Now on messages, empty");
   Check (CuBit.Waits.Wait_Activity (CuBit.Waits.Now_Ms) = NA.Activity_Deadline,
          "Now on readiness, nothing ready");
   Check (CuBit.Waits.Wait_Activity_Until (CuBit.Waits.Now_Us) = NA.Activity_Deadline,
          "Now on readiness (us), nothing ready");
   Check (CuBit.Waits.Futex_Wait (Word'Address, 6, CuBit.Waits.Now_Ms) = CuBit.Waits.Futex_Retry,
          "Now on a futex word holding another value");
   Check (CuBit.Waits.Futex_Wait (Word'Address, 7, CuBit.Waits.Now_Ms) = CuBit.Waits.Futex_Timed_Out,
          "Now on a futex word holding the value");

   --  Deadlines expire.
   Started_Ms := CuBit.Monotonic.Now_Ms;
   Result := CuBit.Handles.IPC.Receive_Request (M, Unsigned_64 (Started_Ms + Expiry_Ms));
   Check (Result = Endpoint_ABI.Nothing and then CuBit.Monotonic.Now_Ms >= Started_Ms + Expiry_Ms,
          "a receive deadline expires");
   --  An argument error (a requests-only receive must be a look) is
   --  Refused, never Nothing, and names no sender (S2 review).
   Result := CuBit.Handles.IPC.Receive_Request
     (M, Unsigned_64 (CuBit.Monotonic.Now_Ms + Expiry_Ms), Requests_Only => True);
   Check (Result = Endpoint_ABI.Refused and then not Endpoint_ABI.Received (Result),
          "a receive's refused arguments answer Refused");
   Started_Ms := CuBit.Monotonic.Now_Ms;
   Check (CuBit.Waits.Wait_Activity (Started_Ms + Expiry_Ms) = NA.Activity_Deadline
          and then CuBit.Monotonic.Now_Ms >= Started_Ms + Expiry_Ms,
          "a readiness deadline expires");
   Started_Us := CuBit.Monotonic.Now_Us;
   Result := CuBit.Waits.Wait_Activity_Until (Started_Us + Activity_Us);
   Elapsed_Us := CuBit.Monotonic.Now_Us - Started_Us;
   Check (Result = NA.Activity_Deadline
          and then Elapsed_Us >= Activity_Us
          and then Elapsed_Us < Max_Activity_Us,
          "a readiness deadline (us) expires promptly");
   Started_Us := CuBit.Monotonic.Now_Us;
   Check (CuBit.Waits.Wait_Activity_Until (Started_Us / 2) = NA.Activity_Deadline
          and then CuBit.Monotonic.Now_Us - Started_Us < Timer_Us,
          "a past readiness instant (us) returns at once");
   Started_Us := CuBit.Monotonic.Now_Us;
   CuBit.Waits.Sleep_Until (Started_Us + Timer_Us);
   Check (CuBit.Monotonic.Now_Us >= Started_Us + Timer_Us, "the timer sleeps until its instant");
   Started_Us := CuBit.Monotonic.Now_Us;
   CuBit.Waits.Sleep_Until (Started_Us / 2);
   Check (CuBit.Monotonic.Now_Us - Started_Us < Timer_Us, "a past instant returns at once");

   --  A request waiting at this process's endpoint from a sibling thread:
   --  the requests counter moves by one, the readiness wait reports work,
   --  Now takes it and unblocks the sender.
   Before := R.Produced (R.Requests);
   Check (Wait_Check_Helper.Start_Send (Self, Probe),
          "request sent to itself");
   After := R.Produced (R.Requests);
   Check (After = Before + 1, "requests counter moved by one");
   Check (CuBit.Waits.Wait_Activity (CuBit.Waits.Now_Ms) = NA.Activity_Work,
          "readiness wait sees the request");
   Check (CuBit.Waits.Wait_Activity_Until (CuBit.Waits.Now_Us) = NA.Activity_Work,
          "readiness wait (us) sees the request");
   M := NULL_MESSAGE;
   Result := Look (M, Requests_Only => True);
   Check (Endpoint_ABI.Received (Result) and then M.tag.label = Probe_Label
          and then Wait_Check_Helper.Finish_Send,
          "Now on requests takes it");
   Check (R.Produced (R.Requests) = After, "taking does not move the counter");

   --  The tracker: pending exactly while unconsumed.
   declare
      T : R.Tracker;
      Seen : R.Count;
   begin
      Seen := R.Produced (R.Requests);
      R.Caught_Up (T, R.Requests, Seen);
      Check (not R.Pending (T, R.Requests), "caught up: requests not pending");
      Check (Wait_Check_Helper.Start_Send (Self, Probe),
             "second request sent");
      Check (R.Pending (T, R.Requests), "a new request is pending");
      Result := Look (M, Requests_Only => True);
      Check (Wait_Check_Helper.Finish_Send, "second request completed");
      R.Took (T, R.Requests);
      Check (not R.Pending (T, R.Requests), "taking every counted request needs no empty poll");
   end;

   --  Regression check: a non-blocking poll (deadline Now / Poll_Request)
   --  must never consume a pending bound thread notification before a
   --  blocking Receive_Request enters RECEIVING (prevents Dekker lost wakes
   --  on Volume_Backend_Channel / netstack rings).
   declare
      package N renames CuBit.Handles.Notifications;
      use type NA.Outcome;
      W : N.Waker := N.No_Waker;
      Wake_Out : Unsigned_64;
      Poll_Out : Unsigned_64;
      Recv_Out : Unsigned_64;
      Ignore_Close : Boolean;
      pragma Unreferenced (Wake_Out, Ignore_Close);
   begin
      if N.Mint_Thread_Waker (N.Channel_Root_Badge, Grant => False, Result => W) = NA.Ok then
         Wake_Out := N.Wake (W);
         Poll_Out := Look (M, Requests_Only => True);
         Recv_Out := CuBit.Handles.IPC.Receive_Request
           (M, Unsigned_64 (CuBit.Monotonic.Now_Ms + 500));
         Ignore_Close := N.Close (W);
         Check (Poll_Out = Endpoint_ABI.Nothing and then Recv_Out = Endpoint_ABI.Notification_Woken,
                "Now poll preserves pending bound thread wake for blocking receive");
      else
         Check (False, "Now poll preserves pending bound thread wake for blocking receive");
      end if;
   end;

   debugPrint ((if Passed then "wait-check: ALL PASS" else "wait-check: SOME FAIL") & LF);
   CuBit.Process_Calls.Exit_Process ((if Passed then CuBit.Process_Calls.Success else CuBit.Process_Calls.Failure));
end Main;
