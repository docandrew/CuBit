------------------------------------------------------------------------------
--  CuBit headless IPC regression server
--
--  Receives async requests, saves each request's reply (a Reply handle,
--  CAP-002), and completes the request later with replyCap.
------------------------------------------------------------------------------
with CuBit.Console_Route;
with CuBit.Waits;
with Interfaces; use Interfaces;
with System.Machine_Code; use System.Machine_Code;

with CuBit.Messages; use CuBit.Messages;
with CuBit.Handles;
with CuBit.Handles.IPC;
with Startup;
with Channel_Session;
with IPCtest_Channel;
with CuBit.Monotonic;

procedure main is
   use ASCII;

   OP_ASYNC_ECHO     : constant Unsigned_32 := 16#0901#;
   OP_REVERSE_ECHO   : constant Unsigned_32 := 16#0902#;
   OP_ONEWAY_PROBE   : constant Unsigned_32 := 16#0903#;
   OP_DOUBLE_REPLY   : constant Unsigned_32 := 16#0904#;
   OP_STATUS         : constant Unsigned_32 := 16#0905#;
   OP_PRESSURE_HOLD  : constant Unsigned_32 := 16#0906#;
   OP_PRESSURE_RELEASE : constant Unsigned_32 := 16#0907#;
   OP_DIE            : constant Unsigned_32 := 16#0908#;
   OP_OCCUPIED_HOLD  : constant Unsigned_32 := 16#0909#;
   OP_OCCUPIED_PROBE : constant Unsigned_32 := 16#090A#;
   OP_DEPARTING_HOLD : constant Unsigned_32 := 16#090B#;
   OP_DEPARTING_READY : constant Unsigned_32 := 16#090C#;
   OP_RETIRE_DEPARTED : constant Unsigned_32 := 16#090D#;
   OP_FAIR_BEGIN : constant Unsigned_32 := 16#090E#;
   OP_FAIR_POLL : constant Unsigned_32 := 16#090F#;
   OP_FAIR_QUEUED : constant Unsigned_32 := 16#0910#;
   OP_FAIR_END : constant Unsigned_32 := 16#0911#;
   --  Call deadlines (docs/ipc-fastpath.md): a call never answered, a late
   --  answer to it, a request held up behind a busy server, and the report.
   OP_DEADLINE_SILENT : constant Unsigned_32 := 16#0912#;
   OP_DEADLINE_LATE   : constant Unsigned_32 := 16#0913#;
   OP_DEADLINE_BUSY   : constant Unsigned_32 := 16#0914#;
   OP_DEADLINE_QUEUED : constant Unsigned_32 := 16#0915#;
   OP_DEADLINE_STATUS : constant Unsigned_32 := 16#0916#;
   OP_RESTORE_ECHO    : constant Unsigned_32 := 16#0917#;
   --  BUG-004 (IPC-000 rule 3): a request the server receives and then
   --  leaves unanswered while it receives again ends; it is never stranded.
   --  (16#0918# .. 16#091D# are the channel session's, IPCtest_Channel.)
   OP_DISPLACE_FIRST  : constant Unsigned_32 := 16#0920#;
   OP_DISPLACE_SECOND : constant Unsigned_32 := 16#0921#;
   OP_DISPLACE_ASYNC  : constant Unsigned_32 := 16#0922#;
   OP_DISPLACE_STATUS : constant Unsigned_32 := 16#0923#;
   --  Answered with label 0 and ZERO_LABEL_WORD: a normal reply.
   OP_ZERO_LABEL_REPLY : constant Unsigned_32 := 16#0924#;
   ZERO_LABEL_WORD : constant Unsigned_64 := 16#2E40_0000#;
   --  IPC-013 H1, handles in messages (Handle_Transfer_Tests): take the
   --  call's handles (first with room for words (0), then for all) and keep
   --  them; move every kept handle back in the reply; answer without taking.
   --  IPC revision 2, S2: a call's handles arrive at the meeting (this
   --  process's receives take up to 64), so the operations that do not
   --  take them keep them anyway, for OP_HANDLES_RETURN.
   OP_HANDLES_KEEP   : constant Unsigned_32 := 16#0925#;
   OP_HANDLES_RETURN : constant Unsigned_32 := 16#0926#;
   OP_HANDLES_IGNORE : constant Unsigned_32 := 16#0927#;
   --  Review C1: a call ended without a take never loses its handles. Save
   --  the reply and never answer (the caller's deadline ends the call);
   --  answer that saved reply late (refused) and report; save the reply
   --  and answer it at once without a take.
   OP_HANDLES_SILENT     : constant Unsigned_32 := 16#0928#;
   OP_HANDLES_SILENT_END : constant Unsigned_32 := 16#0929#;
   OP_HANDLES_SAVED      : constant Unsigned_32 := 16#092A#;
   --  Review MC-3: take the call's handles, then answer with label 0 and
   --  no words (its tag is NULL_TAG): the caller must still learn that it
   --  was answered and that they were taken.
   OP_HANDLES_TAKE_ZERO    : constant Unsigned_32 := 16#092B#;
   --  Review MC-4: refuse the take (room for none), then answer without
   --  one: the caller has them back.
   OP_HANDLES_REFUSE_TAKE  : constant Unsigned_32 := 16#092C#;
   --  Review HC-1: an asynchronous request whose thread ends before the
   --  answer. HOLD saves its reply; ANSWER answers it moving the kept
   --  handle and says how it went (words: held, the reply's refusal word,
   --  the handle still here). ASYNC_NOT_HELD: not received yet.
   OP_HANDLES_ASYNC_HOLD   : constant Unsigned_32 := 16#092D#;
   OP_HANDLES_ASYNC_ANSWER : constant Unsigned_32 := 16#092E#;
   ASYNC_NOT_HELD : constant Unsigned_64 := 0;
   ASYNC_ANSWERED : constant Unsigned_64 := 1;
   Async_Held_Reply : CuBit.Handles.Reply := CuBit.Handles.No_Reply;
   Async_Held : Boolean := False;
   --  Review HC-2: move the registration notification, bound to this
   --  process by REGISTER_DRIVER, in a reply: refused (words: the reply's
   --  refusal word, the refused entry, the handle still here).
   OP_HANDLES_BOUND        : constant Unsigned_32 := 16#092F#;
   --  Review MC-4: hold the call (saved, its handles not taken) and never
   --  answer it: it ends when this server dies (OP_DIE).
   OP_HANDLES_HOLD_TO_DEATH : constant Unsigned_32 := 16#0930#;
   Death_Held : CuBit.Handles.Reply := CuBit.Handles.No_Reply;
   --  Review MC-2: calls from ipctest-departing's threads, held unanswered
   --  until that process ends with its threads still in them.
   OP_HANDLES_HOLD_CALL    : constant Unsigned_32 := 16#0931#;
   --  S2: how many handles this process's receives take (words (0)); and a
   --  pause of words (0) ms in which this server receives nothing (a call
   --  made meanwhile waits at the endpoint, unmet).
   OP_HANDLES_CAPACITY     : constant Unsigned_32 := 16#0932#;
   OP_HANDLES_PAUSE        : constant Unsigned_32 := 16#0933#;
   --  S1 follow-up (S2b slice 1 review): save the call's reply and close
   --  it unanswered; the kernel answers the caller REPLY_ENDED in the same
   --  hold that drops the handle.
   OP_CLOSE_SAVED_REPLY    : constant Unsigned_32 := 16#0934#;
   Held_Calls_Most : constant := 8;
   Held_Calls : array (1 .. Held_Calls_Most) of CuBit.Handles.Reply :=
     (others => CuBit.Handles.No_Reply);
   Held_Call_Count : Natural := 0;
   Handles_Silent : CuBit.Handles.Reply := CuBit.Handles.No_Reply;
   Handles_Silent_Held : Boolean := False;
   Kept_Handles : CuBit.Handles.IPC.Received_Handles;
   secondWhileHeld : Boolean := False;
   secondSeenEarly : Boolean := False;
   SILENT_SLOT : CuBit.Handles.Reply := CuBit.Handles.No_Reply;
   --  Long enough for the caller's 50 ms deadline to pass while queued.
   BUSY_MS : constant Unsigned_64 := 300;
   LATE_MARK : constant Unsigned_64 := 16#1A7E_0000#;
   silentHeld : Boolean := False;
   lateRefused : Boolean := False;
   forgedRefused : Boolean := False;
   queuedSeen : Boolean := False;
   type Receive_Mode is (Blocking, Service_Poll, Mixed_Poll, Timed, Activity);
   mode : Receive_Mode := Blocking;
   fairSeen : Boolean := False;
   found : Boolean;
   REPLY_OK      : constant Unsigned_32 := 16#F000#;
   REPLY_ERR     : constant Unsigned_32 := 16#F001#;

   REPLY_SLOT : CuBit.Handles.Reply := CuBit.Handles.No_Reply;
   REVERSE_COUNT : constant Natural := 3;
   PRESSURE_COUNT : constant Natural := 16;
   XOR_MAGIC  : constant Unsigned_64 := 16#C0B1_7000#;
   FPU_SENTINEL : constant Unsigned_64 := 16#51D0_CAFE_F00D_BAAD#;

   reverseSlots  : array (1 .. REVERSE_COUNT) of CuBit.Handles.Reply :=
      (others => CuBit.Handles.No_Reply);
   reverseValues : array (1 .. REVERSE_COUNT) of Unsigned_64 :=
      (others => 0);
   reverseFrom   : array (1 .. REVERSE_COUNT) of Process_ID :=
      (others => No_Process);
   reversePending : Natural := 0;

   pressureSlots  : array (1 .. PRESSURE_COUNT) of CuBit.Handles.Reply :=
      (others => CuBit.Handles.No_Reply);
   pressureValues : array (1 .. PRESSURE_COUNT) of Unsigned_64 :=
      (others => 0);
   pressureFrom   : array (1 .. PRESSURE_COUNT) of Process_ID :=
      (others => No_Process);
   pressurePending : Natural := 0;

   oneWaySaveRejected : Boolean := False;
   doubleUseRejected  : Boolean := False;
   occupiedValue      : Unsigned_64 := 0;
   DEPARTING_SLOT : CuBit.Handles.Reply := CuBit.Handles.No_Reply;
   departingCaller : Process_ID := No_Process;
   departingReady : Boolean := False;

   from : Process_ID;
   msg  : Message;
   ret  : Unsigned_64;
   timedDeadline : Unsigned_64 := 0;

   --  Set the request being served aside into Saved: 1 when saved, 0 when
   --  the kernel refused.
   function Save_Into (Saved : out CuBit.Handles.Reply) return Unsigned_64 is
      Result : constant CuBit.Handles.IPC.Saved_Reply := CuBit.Handles.IPC.Save_Reply;
   begin
      Saved := (if Result.Saved then Result.Handle else CuBit.Handles.No_Reply);
      return (if Result.Saved then 1 else 0);
   end Save_Into;

   --  What a call brought at its meeting (IPC revision 2, S2), kept for
   --  OP_HANDLES_RETURN when the operation does not take it itself.
   procedure Keep_Arrived (From : Process_ID) is
      Arrived : constant CuBit.Handles.IPC.Received_Handles :=
        CuBit.Handles.IPC.Take_Offered (From);
   begin
      if Arrived.Count > 0 then
         Kept_Handles := Arrived;
      end if;
   end Keep_Arrived;

   function boolWord (value : Boolean) return Unsigned_64 is
   begin
      if value then
         return 1;
      else
         return 0;
      end if;
   end boolWord;

   procedure loadFPUProbe is
   begin
      --  XMM0 carries this context-isolation probe. The program is built
      --  with SSE, so set it just before the system call under test and
      --  read it just after.
      Asm ("movq %0, %%xmm0",
           Inputs   => Unsigned_64'Asm_Input ("r", FPU_SENTINEL),
           Volatile => True);
   end loadFPUProbe;

   function readFPUProbe return Unsigned_64 is
      value : Unsigned_64;
   begin
      Asm ("movq %%xmm0, %0",
           Outputs  => Unsigned_64'Asm_Output ("=r", value),
           Volatile => True);
      return value;
   end readFPUProbe;

   procedure sendReply
     (replyTo : Process_ID;
      label   : Unsigned_32;
      word0   : Unsigned_64 := 0;
      word1   : Unsigned_64 := 0;
      word2   : Unsigned_64 := 0)
   is
      replyMsg : Message := NULL_MESSAGE;
      ignore   : Unsigned_64;
   begin
      replyMsg.tag := (label  => label,
                       length => 3,
                       protocol  => 0, ipc => <>,
                       reserved  => 0);
      replyMsg.words (0) := word0;
      replyMsg.words (1) := word1;
      replyMsg.words (2) := word2;
      ignore := reply (replyTo, replyMsg);
   end sendReply;

   function makeEchoReply
     (value    : Unsigned_64;
      sender   : Process_ID) return Message
   is
      replyMsg : Message := NULL_MESSAGE;
   begin
      replyMsg.tag := (label  => REPLY_OK,
                       length => 3,
                       protocol  => 0, ipc => <>,
                       reserved  => 0);
      replyMsg.words (0) := value;
      replyMsg.words (1) := value xor XOR_MAGIC;
      replyMsg.words (2) := To_Word (sender);
      return replyMsg;
   end makeEchoReply;
begin
   --  A request may bring handles (IPC revision 2, S2): they arrive at
   --  the meeting, within what the receive takes (Take_Offered names them).
   CuBit.Handles.IPC.Accept_Handles (64);
   --  ABI-002: debug text into its logstore ring, never the kernel console.
   CuBit.Console_Route.Route_Named ("logstore");
   debugPrint ("ipctest-server: starting" & LF);

   ret := registerDriver (DRIVER_IPCTEST, Startup.Registration);
   if ret = Unsigned_64'Last then
      debugPrint ("TEST: FAIL async-ipc server-register" & LF);
      loop
         ret := CuBit.Waits.Sleep_For (1000);
      end loop;
   end if;

   debugPrint ("ipctest-server: registered" & LF);

   loop
      loop
         --  Leave a distinctive value live in XMM0 across the receive: a
         --  newly started process must never inherit it, and every return
         --  to this process must restore it. Set before each receive, since
         --  this program's own record copies may use XMM0 (it is built with
         --  SSE).
         --  The deadline first: reading the clock is Ada code (it may use
         --  XMM0), not a system call.
         timedDeadline := CuBit.Monotonic.Milliseconds + 1000;
         loadFPUProbe;
         found := True;
         case mode is
            when Blocking => receive (from, msg);
            when Service_Poll => Poll_Service_Request (from, msg, found);
            when Mixed_Poll => Poll_Any_Ipc (from, msg, found);
            when Timed =>
               receiveUntil (timedDeadline, from, msg, found);
            when Activity =>
               declare
                  activity : constant Activity_Result :=
                    Wait_For_Activity_Until (Unsigned_64'Last);
               begin
                  if activity /= Work_Available then
                     debugPrint ("TEST: FAIL async-ipc activity-server-wake" & LF);
                  end if;
                  Poll_Any_Ipc (from, msg, found);
               end;
         end case;
         exit when found;
      end loop;

      --  Only the modes that are a bare system call (peer message, not a
      --  runtime-synthesized notification notice): the runtime's helpers use
      --  XMM0 themselves.
      if mode in Blocking | Timed and then from /= No_Process
        and then readFPUProbe /= FPU_SENTINEL
      then
         debugPrint ("TEST: FAIL async-ipc fpu-server-restore" & LF);
      end if;

      if msg.tag.label = OP_FAIR_BEGIN then
         mode := Receive_Mode'Val (msg.words (0));
         fairSeen := False;
         sendReply (from, REPLY_OK);
         -- Let the caller enqueue a one-way request AND block in a synchronous
         -- poll before the next receive. On CPU 0, direct reply handoff then
         -- keeps that poller hot, reproducing the closed-window starvation.
         ret := CuBit.Waits.Sleep_For (25);
      elsif msg.tag.label = OP_FAIR_QUEUED then
         fairSeen := True;
         if CuBit.Handles.IPC.Save_Reply.Saved then
            debugPrint ("TEST: FAIL async-ipc fairness-oneway-authority" & LF);
         end if;
      elsif msg.tag.label = OP_FAIR_POLL then
         sendReply (from, REPLY_OK, boolWord (fairSeen));
      elsif msg.tag.label = OP_FAIR_END then
         mode := Blocking;
         sendReply (from, REPLY_OK);
      elsif msg.tag.label = OP_ASYNC_ECHO then
         declare
            activity : constant Activity_Result :=
              Wait_For_Activity_Until (CuBit.Monotonic.Milliseconds);
         begin
            -- Readiness must not clear the current request's reply authority.
            if activity = Unavailable then
               debugPrint ("TEST: FAIL async-ipc activity-reply-authority" & LF);
            end if;
         end;
         ret := Save_Into (REPLY_SLOT);
         if ret /= 1 then
            debugPrint ("TEST: FAIL async-ipc save-reply-cap" & LF);
         else
            ret := CuBit.Waits.Sleep_For (25);

            declare
               replyMsg : constant Message := makeEchoReply (msg.words (0), from);
            begin
               ret := replyCap (REPLY_SLOT, replyMsg);
               if ret /= 1 then
                  debugPrint ("TEST: FAIL async-ipc reply-cap" & LF);
               end if;
            end;
         end if;
      elsif msg.tag.label = OP_REVERSE_ECHO then
         if msg.words (1) /= 16#1122_3344_5566_7788# or else
            msg.words (2) /= 16#8877_6655_4433_2211# or else
            msg.words (3) /= 16#FEDC_BA98_7654_3210#
         then
            debugPrint ("TEST: FAIL async-ipc four-word payload" & LF);
         end if;
         if reversePending < REVERSE_COUNT then
            reversePending := reversePending + 1;
            reverseValues (reversePending) := msg.words (0);
            reverseFrom (reversePending) := from;
            ret := Save_Into (reverseSlots (reversePending));
            if ret /= 1 then
               debugPrint ("TEST: FAIL async-ipc reverse-save" & LF);
            end if;
         else
            debugPrint ("TEST: FAIL async-ipc reverse-overflow" & LF);
         end if;

         if reversePending = REVERSE_COUNT then
            for i in reverse 1 .. REVERSE_COUNT loop
               declare
                  replyMsg : constant Message :=
                     makeEchoReply (reverseValues (i), reverseFrom (i));
               begin
                  ret := replyCap (reverseSlots (i), replyMsg);
                  if ret /= 1 then
                     debugPrint ("TEST: FAIL async-ipc reverse-reply" & LF);
                  end if;
               end;
            end loop;
            reversePending := 0;
         end if;
      elsif msg.tag.label = OP_ONEWAY_PROBE then
         ret := Save_Into (REPLY_SLOT);
         if ret = 0 then
            oneWaySaveRejected := True;
         else
            debugPrint ("TEST: FAIL async-ipc oneway-reply-cap" & LF);
         end if;
      elsif msg.tag.label = OP_DOUBLE_REPLY then
         ret := Save_Into (REPLY_SLOT);
         if ret /= 1 then
            debugPrint ("TEST: FAIL async-ipc double-save" & LF);
         else
            declare
               replyMsg : constant Message := makeEchoReply (msg.words (0), from);
            begin
               ret := replyCap (REPLY_SLOT, replyMsg);
               if ret /= 1 then
                  debugPrint ("TEST: FAIL async-ipc double-first" & LF);
               end if;

               ret := replyCap (REPLY_SLOT, replyMsg);
               if ret = 0 then
                  doubleUseRejected := True;
               else
                  debugPrint ("TEST: FAIL async-ipc double-second" & LF);
               end if;
            end;
         end if;
      elsif msg.tag.label = OP_OCCUPIED_HOLD then
         occupiedValue := msg.words (0);
         ret := Save_Into (REPLY_SLOT);
         if ret /= 1 then
            debugPrint ("TEST: FAIL async-ipc occupied-hold-save" & LF);
         end if;
      elsif msg.tag.label = OP_OCCUPIED_PROBE then
         --  REPLY_SLOT still holds the preceding HOLD request. Saving this
         --  request too places a second, distinct handle: the held one is
         --  untouched and each answers its own call.
         declare
            probe : CuBit.Handles.Reply;
         begin
            ret := Save_Into (probe);
            if ret /= 1 or else CuBit.Handles."=" (probe, REPLY_SLOT) then
               debugPrint ("TEST: FAIL async-ipc occupied-overwrite" & LF);
            end if;
            declare
               currentReply : constant Message := makeEchoReply (msg.words (0), from);
               heldReply    : constant Message := makeEchoReply (occupiedValue, from);
            begin
               ret := replyCap (probe, currentReply);
               if ret /= 1 then
                  debugPrint
                    ("TEST: FAIL async-ipc occupied-current-reply" & LF);
               end if;

               ret := replyCap (REPLY_SLOT, heldReply);
               if ret /= 1 then
                  debugPrint
                    ("TEST: FAIL async-ipc occupied-held-reply" & LF);
               end if;
            end;
         end;
      elsif msg.tag.label = OP_STATUS then
         sendReply (from,
                    REPLY_OK,
                    boolWord (oneWaySaveRejected),
                    boolWord (doubleUseRejected),
                    Unsigned_64 (reversePending));
      elsif msg.tag.label = OP_PRESSURE_HOLD then
         if pressurePending < PRESSURE_COUNT then
            pressurePending := pressurePending + 1;
            pressureValues (pressurePending) := msg.words (0);
            pressureFrom (pressurePending) := from;
            ret := Save_Into (pressureSlots (pressurePending));
            if ret /= 1 then
               debugPrint ("TEST: FAIL async-ipc pressure-save" & LF);
            end if;
         else
            debugPrint ("TEST: FAIL async-ipc pressure-overflow" & LF);
         end if;
      elsif msg.tag.label = OP_PRESSURE_RELEASE then
         for i in 1 .. pressurePending loop
            declare
               replyMsg : constant Message :=
                  makeEchoReply (pressureValues (i), pressureFrom (i));
            begin
               ret := replyCap (pressureSlots (i), replyMsg);
               if ret /= 1 then
                  debugPrint ("TEST: FAIL async-ipc pressure-reply" & LF);
               end if;
            end;
         end loop;
         pressurePending := 0;
      elsif msg.tag.label = OP_DEPARTING_HOLD then
         ret := Save_Into (DEPARTING_SLOT);
         if ret /= 1 then
            debugPrint ("TEST: FAIL async-ipc departing save" & LF);
            sendReply (from, REPLY_ERR);
         else
            departingCaller := from;
         end if;
      elsif msg.tag.label = OP_DEPARTING_READY then
         departingReady := from = departingCaller;
         sendReply (from, (if departingReady then REPLY_OK else REPLY_ERR));
      elsif msg.tag.label = OP_RETIRE_DEPARTED then
         if not departingReady then
            sendReply (from, REPLY_ERR, 1);
         else
            -- Test-only scheduling allowance after the barrier acknowledgement.
            -- Sleep is not the oracle: delivery MUST fail, then the same slot
            -- MUST accept a fresh reply and complete the survivor's token.
            ret := CuBit.Waits.Sleep_For (50);
            ret := replyCap (DEPARTING_SLOT, makeEchoReply (0, departingCaller));
            if ret /= 0 then
               debugPrint ("TEST: FAIL async-ipc dead caller reply delivered" & LF);
            end if;
            ret := replyCap (DEPARTING_SLOT, makeEchoReply (0, departingCaller));
            if ret /= 0 then
               debugPrint ("TEST: FAIL async-ipc dead caller double reply" & LF);
            end if;
            ret := Save_Into (DEPARTING_SLOT);
            if ret /= 1 then
               debugPrint ("TEST: FAIL async-ipc dead caller reply slot leaked" & LF);
               sendReply (from, REPLY_ERR, 2);
            else
               ret := replyCap (DEPARTING_SLOT, makeEchoReply (msg.words (0), from));
               if ret /= 1 then
                  debugPrint ("TEST: FAIL async-ipc reused reply slot" & LF);
               else
                  debugPrint ("ipctest-server: dead caller reply retired and slot reused" & LF);
               end if;
            end if;
         end if;
      elsif msg.tag.label = OP_RESTORE_ECHO then
         -- Set aside, then answered through the saved handle (RESTORE is
         -- retired: a saved reply answers its call directly). The handle is
         -- used up: answering through it again is refused.
         declare
            saved : CuBit.Handles.Reply;
            answer : Message := NULL_MESSAGE;
         begin
            answer.tag := (label => REPLY_OK, length => 3, protocol => 0, ipc => <>, reserved => 0);
            answer.words (0) := msg.words (0) xor XOR_MAGIC;
            if Save_Into (saved) /= 1 then
               debugPrint ("TEST: FAIL async-ipc restore-save" & LF);
            elsif replyCap (saved, answer) /= 1 then
               debugPrint ("TEST: FAIL async-ipc restore-reply-cap" & LF);
            elsif replyCap (saved, answer) /= 0 then
               debugPrint ("TEST: FAIL async-ipc restore-twice" & LF);
            end if;
         end;
      elsif msg.tag.label = OP_DEADLINE_SILENT then
         -- Hold the call and never answer it: the caller's deadline ends it.
         silentHeld := Save_Into (SILENT_SLOT) = 1;
      elsif msg.tag.label = OP_DEADLINE_LATE then
         -- The silent call's caller timed out and is now in this call. The
         -- late answer must be refused, not delivered to this call.
         if silentHeld then
            ret := replyCap (SILENT_SLOT, makeEchoReply (LATE_MARK, from));
            lateRefused := ret = 0;
         end if;
         -- A server cannot answer with a label only the kernel gives, and
         -- the refusal leaves its reply authority in place.
         declare
            forged : Message := NULL_MESSAGE;
         begin
            forged.tag := (label => REPLY_TIMEOUT, length => 0, protocol => 0, ipc => <>,
                           reserved => 0);
            forgedRefused := reply (from, forged) /= 1;
         end;
         sendReply (from, REPLY_OK, msg.words (0), boolWord (lateRefused),
                    boolWord (forgedRefused));
      elsif msg.tag.label = OP_DEADLINE_BUSY then
         -- One way: keep the server from receiving while a call waits.
         ret := CuBit.Waits.Sleep_For (BUSY_MS);
      elsif msg.tag.label = OP_DEADLINE_QUEUED then
         -- Its caller timed out while queued: this must never be seen.
         queuedSeen := True;
         sendReply (from, REPLY_OK);
      elsif msg.tag.label = OP_DISPLACE_FIRST then
         -- Hold the call unanswered and receive again: the queued one-way
         -- OP_DISPLACE_SECOND (or nothing, if it was taken first). Either
         -- receive replaces this call's reply authority, and the kernel
         -- must end the call (the caller gets REPLY_ENDED), not strand
         -- it until its deadline.
         declare
            second : Message;
            secondFrom : Process_ID;
            secondFound : Boolean;
         begin
            Poll_Service_Request (secondFrom, second, secondFound);
            if secondFound and then second.tag.label = OP_DISPLACE_SECOND then
               secondWhileHeld := True;
            elsif secondFound then
               debugPrint ("TEST: FAIL async-ipc displace-unexpected-request" & LF);
            end if;
         end;
      elsif msg.tag.label = OP_DISPLACE_SECOND then
         -- One way, taken before the held call: nothing to answer.
         secondSeenEarly := True;
      elsif msg.tag.label = OP_DISPLACE_ASYNC then
         -- An asynchronous request left unanswered: the next receive ends
         -- it (its submitter's completion says COMPLETION_CANCELLED).
         null;
      elsif msg.tag.label = OP_HANDLES_KEEP then
         declare
            package IPC renames CuBit.Handles.IPC;
            Capacity : constant IPC.Handle_Count :=
              IPC.Handle_Count (Unsigned_64'Min (msg.words (0), IPC.Max_Message_Handles));
            --  A take refused for capacity leaves them in flight: the second
            --  take (room for all) gets them.
            First : constant IPC.Received_Handles := IPC.Take_Offered (from, Capacity);
            Taken : constant IPC.Received_Handles :=
              (if First.Count > 0 then First else IPC.Take_Offered (from));
            --  A handle that arrived is usable here: the kernel describes it.
            Usable : constant Boolean :=
              Taken.Count > 0
              and then IPC.Accept_Endpoint (IPC.Carried_At (Taken, 1)).OK;
         begin
            if Taken.Count > 0 then
               Kept_Handles := Taken;
            end if;
            sendReply (from, REPLY_OK, Unsigned_64 (Taken.Count),
                       (if First.Count > 0 then 0
                        else CuBit.Handles.ABI.Refusal_Word (First.Why)),
                       boolWord (Usable));
         end;
      elsif msg.tag.label = OP_HANDLES_RETURN then
         declare
            package IPC renames CuBit.Handles.IPC;
            use type IPC.Reply_Outcome;
            Count   : constant IPC.Handle_Count := Kept_Handles.Count;
            Handles : IPC.Sent_Handles (1 .. Count);
            Answer  : Message := NULL_MESSAGE;
            Given   : IPC.Reply_Result;
         begin
            for K in Handles'Range loop
               Handles (K) := IPC.Moved (IPC.Carried_At (Kept_Handles, K));
            end loop;
            Answer.tag := (label => REPLY_OK, length => 1, protocol => 0, ipc => <>, reserved => 0);
            Answer.words (0) := Unsigned_64 (Count);
            if Count = 0 then
               sendReply (from, REPLY_ERR);
            else
               Given := IPC.Reply_With (from, Answer, Handles);
               if Given.Outcome = IPC.Transferred then
                  Kept_Handles := (others => <>);
               else
                  --  Refused (the call takes fewer): answered plainly with
                  --  why; the handles stay here.
                  sendReply (from, REPLY_ERR, 0, CuBit.Handles.ABI.Refusal_Word (Given.Why));
               end if;
            end if;
         end;
      elsif msg.tag.label = OP_HANDLES_IGNORE then
         Keep_Arrived (from);
         sendReply (from, REPLY_OK, boolWord (CuBit.Handles.IPC.Offers (msg)));
      elsif msg.tag.label = OP_HANDLES_SILENT then
         Keep_Arrived (from);
         Handles_Silent_Held := Save_Into (Handles_Silent) = 1;
      elsif msg.tag.label = OP_HANDLES_SILENT_END then
         declare
            Late : Unsigned_64 := 1;
         begin
            if Handles_Silent_Held then
               Late := replyCap (Handles_Silent, makeEchoReply (LATE_MARK, from));
               Handles_Silent_Held := False;
            end if;
            sendReply (from, REPLY_OK, Late);
         end;
      elsif msg.tag.label = OP_HANDLES_SAVED then
         declare
            Saved : CuBit.Handles.Reply;
            Answer : Message := NULL_MESSAGE;
            Ignore : Unsigned_64;
         begin
            Keep_Arrived (from);
            if Save_Into (Saved) = 1 then
               Answer.tag := (label => REPLY_OK, length => 1, protocol => 0,
                              ipc => <>, reserved => 0);
               Answer.words (0) := boolWord (CuBit.Handles.IPC.Offers (msg));
               Ignore := replyCap (Saved, Answer);
            else
               sendReply (from, REPLY_ERR);
            end if;
         end;
      elsif msg.tag.label = OP_HANDLES_TAKE_ZERO then
         declare
            Taken : constant CuBit.Handles.IPC.Received_Handles :=
              CuBit.Handles.IPC.Take_Offered (from);
         begin
            if Taken.Count > 0 then
               Kept_Handles := Taken;
            end if;
            ret := reply (from, NULL_MESSAGE);
         end;
      elsif msg.tag.label = OP_HANDLES_REFUSE_TAKE then
         declare
            Refused : constant CuBit.Handles.IPC.Received_Handles :=
              CuBit.Handles.IPC.Take_Offered (from, 0);
         begin
            Keep_Arrived (from);
            sendReply (from, REPLY_OK, Unsigned_64 (Refused.Count),
                       CuBit.Handles.ABI.Refusal_Word (Refused.Why));
         end;
      elsif msg.tag.label = OP_HANDLES_ASYNC_HOLD then
         Async_Held := Save_Into (Async_Held_Reply) = 1;
      elsif msg.tag.label = OP_HANDLES_ASYNC_ANSWER then
         declare
            package IPC renames CuBit.Handles.IPC;
            use type IPC.Reply_Outcome;
            Answer : Message := NULL_MESSAGE;
            Given  : IPC.Reply_Result;
         begin
            if not Async_Held or else Kept_Handles.Count = 0 then
               sendReply (from, REPLY_OK, ASYNC_NOT_HELD);
            else
               Answer.tag := (label => REPLY_OK, length => 0, protocol => 0,
                              ipc => <>, reserved => 0);
               Given := IPC.Reply_Saved_With
                 (Async_Held_Reply, Answer, (1 => IPC.Moved (IPC.Carried_At (Kept_Handles, 1))));
               Async_Held := False;
               if Given.Outcome = IPC.Transferred then
                  Kept_Handles := (others => <>);
               end if;
               sendReply (from, REPLY_OK, ASYNC_ANSWERED,
                          (if Given.Outcome = IPC.Transferred then 0
                           else CuBit.Handles.ABI.Refusal_Word (Given.Why)),
                          boolWord (Kept_Handles.Count > 0
                                    and then IPC.Accept_Endpoint
                                               (IPC.Carried_At (Kept_Handles, 1)).OK));
            end if;
         end;
      elsif msg.tag.label = OP_HANDLES_BOUND then
         declare
            package IPC renames CuBit.Handles.IPC;
            use type IPC.Reply_Outcome;
            Answer : Message := NULL_MESSAGE;
            Given  : IPC.Reply_Result;
         begin
            Answer.tag := (label => REPLY_OK, length => 0, protocol => 0,
                           ipc => <>, reserved => 0);
            Given := IPC.Reply_With (from, Answer, (1 => IPC.Moved (Startup.Registration)));
            if Given.Outcome = IPC.Transferred then
               --  Moved away: wrong; the caller reports it.
               null;
            else
               sendReply (from, REPLY_OK, CuBit.Handles.ABI.Refusal_Word (Given.Why),
                          Unsigned_64 (Given.Refused_Entry),
                          boolWord (IPC.Describe (Startup.Registration).Current));
            end if;
         end;
      elsif msg.tag.label = OP_HANDLES_CAPACITY then
         CuBit.Handles.IPC.Accept_Handles
           (Natural (Unsigned_64'Min (msg.words (0), CuBit.Handles.IPC.Max_Message_Handles)));
         sendReply (from, REPLY_OK);
      elsif msg.tag.label = OP_HANDLES_PAUSE then
         sendReply (from, REPLY_OK);
         ret := CuBit.Waits.Sleep_For (msg.words (0));
      elsif msg.tag.label = OP_CLOSE_SAVED_REPLY then
         declare
            Closing : CuBit.Handles.Reply := CuBit.Handles.No_Reply;
         begin
            if Save_Into (Closing) /= 1
              or else not CuBit.Handles.IPC.Close (Closing).Closed
            then
               sendReply (from, REPLY_ERR);
            end if;
         end;
      elsif msg.tag.label = OP_HANDLES_HOLD_TO_DEATH then
         Keep_Arrived (from);
         if Save_Into (Death_Held) /= 1 then
            sendReply (from, REPLY_ERR);
         end if;
      elsif msg.tag.label = OP_HANDLES_HOLD_CALL then
         if Held_Call_Count < Held_Calls_Most
           and then Save_Into (Held_Calls (Held_Call_Count + 1)) = 1
         then
            Held_Call_Count := Held_Call_Count + 1;
         else
            sendReply (from, REPLY_ERR);
         end if;
      elsif msg.tag.label = OP_ZERO_LABEL_REPLY then
         sendReply (from, 0, ZERO_LABEL_WORD);
      elsif msg.tag.label = OP_DISPLACE_STATUS then
         sendReply (from, REPLY_OK, boolWord (secondWhileHeld),
                    boolWord (secondSeenEarly));
      elsif msg.tag.label = OP_DEADLINE_STATUS then
         sendReply (from, REPLY_OK, boolWord (queuedSeen));
      elsif msg.tag.label = IPCtest_Channel.OP_CHANNEL_SESSION then
         -- Serve channels (CAP-002 step 3) until the client ends the session.
         sendReply (from, REPLY_OK);
         Channel_Session;
      elsif msg.tag.label = OP_DIE then
         -- Give the submitter time to enter its combined readiness wait.
         ret := CuBit.Waits.Sleep_For (25);
         ret := syscall (SYSCALL_EXIT);
         loop
            ret := CuBit.Waits.Sleep_For (1000);
         end loop;
      else
         sendReply (from, REPLY_ERR, Unsigned_64 (msg.tag.label));
      end if;
   end loop;
end main;
