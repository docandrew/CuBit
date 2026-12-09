------------------------------------------------------------------------------
--  CuBit IPC benchmark server
--
--  Responds immediately to synchronous calls and async submitted requests.
--  Keep this intentionally boring: benchmark clients should measure kernel IPC
--  and scheduler behavior, not app-side business logic.
------------------------------------------------------------------------------
with Bench_Activity;
with CuBit.Console_Route;
with CuBit.Monotonic;
with System.Storage_Elements;
with CuBit.Owned_Reservations;
with CuBit.Waits;
with CuBit.Handles.IPC;
with Interfaces; use Interfaces;

with CuBit.Messages; use CuBit.Messages;
with Startup;

procedure main is
   use ASCII;

   OP_BENCH_ECHO : constant Unsigned_32 := 16#0910#;
   OP_BENCH_DIE  : constant Unsigned_32 := 16#0911#;
   OP_BENCH_HOLD : constant Unsigned_32 := 16#0912#;
   --  IPC-013 H1: take the handle the call carries and move it back.
   OP_BENCH_HANDLE_ECHO : constant Unsigned_32 := 16#0913#;
   --  From now on each receive takes a handle (the handle phases): until
   --  then the receives declare no capacity, so the zero-handle round trip
   --  pays for no receive list (IPC revision 2, S2).
   OP_BENCH_ACCEPT      : constant Unsigned_32 := 16#0914#;
   --  Answer, then take no request for words (0) milliseconds (callers
   --  pile up at the endpoint: tests/ipc-fairness refusal-burst).
   OP_BENCH_PAUSE       : constant Unsigned_32 := 16#0915#;
   --  The receives take no handle again.
   OP_BENCH_DECLINE     : constant Unsigned_32 := 16#0916#;
   --  Answer with the value of the last echo taken (tests/ipc-fairness
   --  submit-order: a submit made before a call is taken before it).
   OP_BENCH_LAST_ECHO   : constant Unsigned_32 := 16#0917#;
   Last_Echo : Unsigned_64 := 0;
   --  Answer with how many echoes were taken so far (submit-backlog: a
   --  backlog of one process delays another's call by one item a turn).
   OP_BENCH_ECHOES_TAKEN : constant Unsigned_32 := 16#0918#;
   --  Start a second thread that waits for activity here, ahead of the
   --  receiving thread (tests/ipc-fairness activity-first, S2 review 6).
   OP_BENCH_ACTIVITY_THREAD : constant Unsigned_32 := 16#0919#;
   --  Long enough for the new thread to queue before the receive.
   Activity_Settle_Ms : constant := 50;
   --  undelivered-call (S2 review): receive once into a page another
   --  thread frees meanwhile; the call taken there must be answered by the
   --  kernel at once, not when this server next receives (it sleeps first).
   OP_BENCH_UNMAPPED_RECEIVE : constant Unsigned_32 := 16#091A#;
   --  An echo that takes Slow_Echo_Us to serve (call-under-stream: a
   --  stream of these outpaces this server, so its ring stays full).
   OP_BENCH_SLOW_ECHO : constant Unsigned_32 := 16#091B#;
   Slow_Echo_Us       : constant := 20;
   Release_After_Ms : constant := 50;
   Linger_Ms        : constant := 500;
   Echoes_Taken : Unsigned_64 := 0;
   REPLY_OK      : constant Unsigned_32 := 16#F000#;
   XOR_MAGIC     : constant Unsigned_64 := 16#C0B1_7000_BE11#;

   from : Process_ID;
   msg  : Message;
   ret  : Unsigned_64;

   function makeReply (value : Unsigned_64) return Message is
      replyMsg : Message := NULL_MESSAGE;
   begin
      replyMsg.tag := (label  => REPLY_OK,
                       length => 3,
                       protocol  => 0, ipc => <>,
                       reserved  => 0);
      replyMsg.words (0) := value;
      replyMsg.words (1) := value xor XOR_MAGIC;
      replyMsg.words (2) := To_Word (from);
      return replyMsg;
   end makeReply;

begin
   --  A request may bring handles (IPC revision 2, S2) once a client asks
   --  (OP_BENCH_ACCEPT): they arrive at the meeting, within what the
   --  receive takes (Take_Offered names them).
   --  ABI-002: debug text into its logstore ring, never the kernel console.
   CuBit.Console_Route.Route_Named ("logstore");
   ret := registerDriver (DRIVER_IPCTEST, Startup.Registration);
   if ret = Unsigned_64'Last then
      debugPrint ("BENCH: FAIL ipc server-register" & LF);
      loop
         ret := CuBit.Waits.Sleep_For (1000);
      end loop;
   end if;

   debugPrint ("bench-ipc-server: registered" & LF);

   receive (from, msg);

   loop
      --  A receive for ever returns with a request, an event or a kernel
      --  notice, never with nothing (S2 review).
      if msg.tag.label = 0 and then from = No_Process then
         debugPrint ("BENCH: FAIL ipc receive woke with nothing" & LF);
      end if;
      if msg.tag.label = OP_BENCH_ECHO then
         Last_Echo := msg.words (0);
         Echoes_Taken := Echoes_Taken + 1;
         declare
            Asker    : constant Process_ID := from;
            replyMsg : constant Message := makeReply (msg.words (0));
         begin
            replyWait (Asker, replyMsg, from, msg);
         end;
      elsif msg.tag.label = OP_BENCH_LAST_ECHO then
         declare
            Asker : constant Process_ID := from;
            replyMsg : constant Message := makeReply (Last_Echo);
         begin
            replyWait (Asker, replyMsg, from, msg);
         end;
      elsif msg.tag.label = OP_BENCH_ECHOES_TAKEN then
         declare
            Asker : constant Process_ID := from;
            replyMsg : constant Message := makeReply (Echoes_Taken);
         begin
            replyWait (Asker, replyMsg, from, msg);
         end;
      elsif msg.tag.label = OP_BENCH_ACTIVITY_THREAD then
         declare
            Started : constant Boolean := Bench_Activity.Start;
            Asker : constant Process_ID := from;
            replyMsg : constant Message := makeReply (if Started then 1 else 0);
         begin
            CuBit.Waits.Sleep_For (Activity_Settle_Ms);
            replyWait (Asker, replyMsg, from, msg);
         end;
      elsif msg.tag.label = OP_BENCH_SLOW_ECHO then
         declare
            Until_Us : constant Unsigned_64 := CuBit.Monotonic.Microseconds + Slow_Echo_Us;
            Asker : constant Process_ID := from;
            replyMsg : constant Message := makeReply (msg.words (0));
         begin
            while CuBit.Monotonic.Microseconds < Until_Us loop
               null;
            end loop;
            replyWait (Asker, replyMsg, from, msg);
         end;
      elsif msg.tag.label = OP_BENCH_UNMAPPED_RECEIVE then
         declare
            Page : constant Unsigned_64 :=
              CuBit.Owned_Reservations.Allocate (CuBit.Owned_Reservations.Page_Bytes);
            Started : constant Boolean := Page /= 0
              and then Bench_Activity.Start_Release
                         (Page, CuBit.Owned_Reservations.Page_Bytes, Release_After_Ms);
            Ignore : Unsigned_64;
         begin
            ret := reply (from, makeReply (if Started then 1 else 0));
            if Started then
               --  The page is writable now (the receive checks that first)
               --  and freed while this thread waits in the receive, which
               --  takes one handle (so a call moving one is taken too).
               declare
                  In_Page : Message
                    with Import, Address => System.Storage_Elements.To_Address
                                              (System.Storage_Elements.Integer_Address (Page));
               begin
                  CuBit.Handles.IPC.Accept_Handles (1);
                  Ignore := CuBit.Handles.IPC.Receive_Request (In_Page, Wait_Forever);
                  CuBit.Handles.IPC.Accept_Handles (0);
               end;
               CuBit.Waits.Sleep_For (Linger_Ms);
            end if;
            receive (from, msg);
         end;
      elsif msg.tag.label = OP_BENCH_PAUSE then
         ret := reply (from, makeReply (msg.words (0)));
         --  The whole pause: a submit wakes a sleeping main thread early,
         --  so sleep again until the pause's end.
         declare
            Until_Us : constant Unsigned_64 :=
              CuBit.Monotonic.Microseconds + msg.words (0) * 1_000;
         begin
            while CuBit.Monotonic.Microseconds < Until_Us loop
               CuBit.Waits.Sleep_Until (CuBit.Waits.Microseconds (Until_Us));
            end loop;
         end;
         receive (from, msg);
      elsif msg.tag.label = OP_BENCH_ACCEPT or else msg.tag.label = OP_BENCH_DECLINE then
         CuBit.Handles.IPC.Accept_Handles (if msg.tag.label = OP_BENCH_ACCEPT then 1 else 0);
         declare
            Asker : constant Process_ID := from;
            replyMsg : constant Message := makeReply (msg.words (0));
         begin
            replyWait (Asker, replyMsg, from, msg);
         end;
      elsif msg.tag.label = OP_BENCH_HANDLE_ECHO then
         declare
            package IPC renames CuBit.Handles.IPC;
            use type IPC.Reply_Outcome;
            Taken : constant IPC.Received_Handles := IPC.Take_Offered (from, 1);
            Asker : constant Process_ID := from;
            Given : IPC.Reply_Result;
         begin
            if Taken.Count /= 1 then
               debugPrint ("BENCH: FAIL ipc handle-take" & LF);
               replyWait (Asker, makeReply (msg.words (0)), from, msg);
            else
               Given := IPC.Reply_With
                 (from, makeReply (msg.words (0)), (1 => IPC.Moved (IPC.Carried_At (Taken, 1))));
               if Given.Outcome /= IPC.Transferred then
                  debugPrint ("BENCH: FAIL ipc handle-give" & LF);
               end if;
               receive (from, msg);
            end if;
         end;
      elsif msg.tag.label = OP_BENCH_DIE then
         ret := syscall (SYSCALL_EXIT);
      elsif msg.tag.label = OP_BENCH_HOLD then
         -- Deliberately abandon this async reply authority. This receive
         -- displaces it, so the kernel completes the held request
         -- COMPLETION_CANCELLED (BUG-004), or TARGET_DIED if the client's
         -- DIE arrives before the hold was received.
         receive (from, msg);
      else
         declare
            Asker    : constant Process_ID := from;
            replyMsg : Message := NULL_MESSAGE;
         begin
            replyMsg.tag := (label  => 16#F001#,
                             length => 1,
                             protocol  => 0, ipc => <>,
                             reserved  => 0);
            replyMsg.words (0) := Unsigned_64 (msg.tag.label);
            replyWait (Asker, replyMsg, from, msg);
         end;
      end if;
   end loop;
end main;
