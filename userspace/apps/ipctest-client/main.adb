with CuBit.Console_Route;
with CuBit.Waits;
with CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Handles.Notifications;
with Startup;
with Channel_Tests;
with Handle_Transfer_Tests;
------------------------------------------------------------------------------
--  CuBit headless IPC regression client
--
--  Submits multiple async capability calls and verifies completions preserve
--  request identity, token identity, and reply payload identity.
------------------------------------------------------------------------------
with Interfaces; use Interfaces;
with System.Machine_Code; use System.Machine_Code;

with CuBit.Messages; use CuBit.Messages;
with CuBit.Monotonic;

procedure main is
   use ASCII;

   IPC_Test : constant CuBit.Handles.Endpoint := Startup.Ipc_Test;
   --  No capability at all: the kernel must refuse it.
   No_Capability   : constant CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;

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
   OP_RETIRE_DEPARTED : constant Unsigned_32 := 16#090D#;
   OP_FAIR_BEGIN : constant Unsigned_32 := 16#090E#;
   OP_FAIR_POLL : constant Unsigned_32 := 16#090F#;
   OP_FAIR_QUEUED : constant Unsigned_32 := 16#0910#;
   OP_FAIR_END : constant Unsigned_32 := 16#0911#;
   OP_DEADLINE_SILENT : constant Unsigned_32 := 16#0912#;
   OP_DEADLINE_LATE   : constant Unsigned_32 := 16#0913#;
   OP_DEADLINE_BUSY   : constant Unsigned_32 := 16#0914#;
   OP_DEADLINE_QUEUED : constant Unsigned_32 := 16#0915#;
   OP_DEADLINE_STATUS : constant Unsigned_32 := 16#0916#;
   OP_RESTORE_ECHO    : constant Unsigned_32 := 16#0917#;
   OP_DISPLACE_FIRST  : constant Unsigned_32 := 16#0920#;
   OP_DISPLACE_SECOND : constant Unsigned_32 := 16#0921#;
   OP_DISPLACE_ASYNC  : constant Unsigned_32 := 16#0922#;
   OP_DISPLACE_STATUS : constant Unsigned_32 := 16#0923#;
   --  Long enough that a stranded call is told apart from an ended one:
   --  ended, it returns at once; stranded (BUG-004), only at this deadline.
   DISPLACE_DEADLINE_MS : constant Unsigned_64 := 2_000;
   DISPLACE_TOKEN : constant Unsigned_64 := 16#D15C_A5D0#;
   --  A server's own reply with label 0 (and this word): a normal answer,
   --  never read as the kernel's REPLY_ENDED.
   OP_ZERO_LABEL_REPLY : constant Unsigned_32 := 16#0924#;
   ZERO_LABEL_WORD : constant Unsigned_64 := 16#2E40_0000#;
   RESTORE_WORD       : constant Unsigned_64 := 5;
   RESTORE_DEADLINE_MS : constant Unsigned_64 := 1_000;
   DEADLINE_MS : constant Unsigned_64 := 50;
   --  The server's busy time (300 ms) less a margin: a timeout must come
   --  from the deadline, not from the server getting round to the call.
   DEADLINE_LATEST_MS : constant Unsigned_64 := 250;
   LATE_TOKEN : constant Unsigned_64 := 16#1A7E_0001#;
   RETIRE_TOKEN : constant Unsigned_64 := 16#D1ED_0003#;
   REPLY_OK          : constant Unsigned_32 := 16#F000#;
   REPLY_ERR         : constant Unsigned_32 := 16#F001#;

   REQUEST_COUNT : constant Natural := 3;
   PRESSURE_COUNT : constant Natural := 16;
   TOKEN_BASE    : constant Unsigned_64 := 16#A510_0000#;
   DOUBLE_TOKEN  : constant Unsigned_64 := 16#D0B1_E000#;
   PRESSURE_TOKEN_BASE : constant Unsigned_64 := 16#BEEF_0000#;
   RECOVERY_TOKEN : constant Unsigned_64 := 16#BEEF_F00D#;
   DEATH_TOKEN    : constant Unsigned_64 := 16#DEAD_D1ED#;
   OCCUPIED_HOLD_TOKEN  : constant Unsigned_64 := 16#0CC0_0001#;
   OCCUPIED_PROBE_TOKEN : constant Unsigned_64 := 16#0CC0_0002#;
   XOR_MAGIC     : constant Unsigned_64 := 16#C0B1_7000#;
   FPU_SENTINEL  : constant Unsigned_64 := 16#C11E_17F0_CAFE_5AFE#;

   ok         : Boolean := True;
   ret        : Unsigned_64;
   --  The first FP/SIMD read's verdict (fpu-initial-isolation).
   Initial_FPU_Clear : Boolean := False;

   procedure fail (reason : String) is
   begin
      debugPrint ("TEST: FAIL async-ipc ");
      debugPrint (reason);
      debugPrint (LF & "");
      ok := False;
   end fail;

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

begin
   --  This must be the first explicit FP/SIMD access made by the process,
   --  before any other code of its own runs (routing below copies records
   --  through XMM registers). A zero result proves that the initialized
   --  process image was restored, rather than exposing XMM state left by
   --  the previously running server. Its verdict is printed once routed.
   Initial_FPU_Clear := readFPUProbe = 0;
   --  ABI-002: debug text into its logstore ring, never the kernel console.
   CuBit.Console_Route.Route_Named ("logstore");
   if not Initial_FPU_Clear then
      fail ("fpu-initial-isolation");
   end if;

   debugPrint ("ipctest-client: starting" & LF);

   --  An endpoint cannot be used as reply authority: the handle types keep
   --  it from being passed as one (and the kernel checks the kind).

   declare
      msg : Message := NULL_MESSAGE;
   begin
      msg.tag := (label  => OP_ASYNC_ECHO,
                  length => 1,
                  protocol  => 0, ipc => <>,
                  reserved  => 0);
      msg.words (0) := 99;
      if CuBit.Handles.IPC."="
           (CuBit.Handles.IPC.Send_One_Way (No_Capability, msg, Deadline => 0),
            CuBit.Handles.IPC.Taken)
      then
         fail ("cap-denial");
      end if;
   end;

   if ok then
      declare
         msg : Message := NULL_MESSAGE;
      begin
         msg.tag := (label  => OP_ONEWAY_PROBE,
                     length => 1,
                     protocol  => 0, ipc => <>,
                     reserved  => 0);
         msg.words (0) := 77;
         if CuBit.Handles.IPC."/="
              (CuBit.Handles.IPC.Send_One_Way (IPC_Test, msg, Deadline => Deadline_After (1_000)),
               CuBit.Handles.IPC.Taken)
         then
            fail ("oneway-submit");
         end if;
      end;
   end if;

   if ok then
      declare
         msg : Message := NULL_MESSAGE;
         tag : MessageTag;
      begin
         msg.tag := (label  => OP_DOUBLE_REPLY,
                     length => 1,
                     protocol  => 0, ipc => <>,
                     reserved  => 0);
         msg.words (0) := 42;
         tag := capCall (IPC_Test, msg, Deadline_After (3_000));
         if tag.label /= REPLY_OK or else msg.words (0) /= 42 then
            fail ("double-reply");
         end if;
      end;
   end if;

   if ok then
      declare
         msg : Message := NULL_MESSAGE;
         tag : MessageTag;
      begin
         msg.tag := (label  => OP_STATUS,
                     length => 0,
                     protocol  => 0, ipc => <>,
                     reserved  => 0);
         loadFPUProbe;
         tag := capCall (IPC_Test, msg, CuBit.Messages.Wait_Forever);
         if readFPUProbe /= FPU_SENTINEL then
            fail ("fpu-direct-switch");
         elsif tag.label /= REPLY_OK then
            fail ("status-label");
         elsif msg.words (0) /= 1 then
            fail ("oneway-reply-cap");
         elsif msg.words (1) /= 1 then
            fail ("reply-cap-single-use");
         elsif msg.words (2) /= 0 then
            fail ("reverse-pending");
         end if;
      end;
   end if;

   if ok then
      declare
         msg : Message := NULL_MESSAGE;
         tag : MessageTag;
         ignore : Unsigned_64;
      begin
         for attempt in 1 .. 150 loop
            msg := NULL_MESSAGE;
            msg.tag := (label => OP_RETIRE_DEPARTED, length => 1,
                        protocol => 0, ipc => <>, reserved => 0);
            msg.words (0) := 77;
            tag := capCall (IPC_Test, msg, Deadline_After (3_000));
            exit when tag.label /= REPLY_ERR or else msg.words (0) /= 1;
            ignore := CuBit.Waits.Sleep_For (20);
         end loop;
         if tag.label /= REPLY_OK or else
            msg.words (0) /= 77 or else
            msg.words (1) /= (77 xor XOR_MAGIC)
         then
            fail ("retire-slot-reuse");
         end if;
      end;
   end if;

   -- Call deadlines (docs/ipc-fastpath.md, "Call deadlines").
   if ok then
      declare
         msg : Message := NULL_MESSAGE;
         tag : MessageTag;
         started, elapsed : Unsigned_64;
      begin
         -- A server that never answers: the call ends at its deadline.
         msg.tag := (label => OP_DEADLINE_SILENT, length => 0,
                     protocol => 0, ipc => <>, reserved => 0);
         started := CuBit.Monotonic.Milliseconds;
         tag := capCall (IPC_Test, msg, Deadline_After (DEADLINE_MS));
         elapsed := CuBit.Monotonic.Milliseconds - started;
         if tag.label /= REPLY_TIMEOUT then
            fail ("deadline-silent-not-timed-out");
         elsif elapsed < DEADLINE_MS or else elapsed >= DEADLINE_LATEST_MS then
            fail ("deadline-silent-timing");
         end if;

         -- The server now answers the timed-out call while this thread
         -- waits in its next call: only this call's own reply arrives.
         msg := NULL_MESSAGE;
         msg.tag := (label => OP_DEADLINE_LATE, length => 1,
                     protocol => 0, ipc => <>, reserved => 0);
         msg.words (0) := LATE_TOKEN;
         tag := capCall (IPC_Test, msg, Wait_Forever);
         if tag.label /= REPLY_OK or else msg.words (0) /= LATE_TOKEN then
            fail ("deadline-late-reply-delivered");
         elsif msg.words (1) /= 1 then
            fail ("deadline-late-reply-accepted");
         elsif msg.words (2) /= 1 then
            fail ("deadline-forged-kernel-label");
         end if;

         --  Timed out while queued (the server was busy, not receiving):
         --  the server never sees the request.
         msg := NULL_MESSAGE;
         msg.tag := (label => OP_DEADLINE_BUSY, length => 0,
                     protocol => 0, ipc => <>, reserved => 0);
         if CuBit.Handles.IPC."/="
              (CuBit.Handles.IPC.Send_One_Way (IPC_Test, msg, Deadline => Deadline_After (1_000)),
               CuBit.Handles.IPC.Taken)
         then
            fail ("deadline-busy-submit");
         end if;
         -- Let the server take the busy request first.
         ret := CuBit.Waits.Sleep_For (10);
         msg := NULL_MESSAGE;
         msg.tag := (label => OP_DEADLINE_QUEUED, length => 0,
                     protocol => 0, ipc => <>, reserved => 0);
         started := CuBit.Monotonic.Milliseconds;
         tag := capCall (IPC_Test, msg, Deadline_After (DEADLINE_MS));
         elapsed := CuBit.Monotonic.Milliseconds - started;
         if tag.label /= REPLY_TIMEOUT then
            fail ("deadline-queued-not-timed-out");
         elsif elapsed < DEADLINE_MS or else elapsed >= DEADLINE_LATEST_MS then
            fail ("deadline-queued-timing");
         end if;
         msg := NULL_MESSAGE;
         msg.tag := (label => OP_DEADLINE_STATUS, length => 0,
                     protocol => 0, ipc => <>, reserved => 0);
         tag := capCall (IPC_Test, msg, Wait_Forever);
         if tag.label /= REPLY_OK then
            fail ("deadline-status");
         elsif msg.words (0) /= 0 then
            fail ("deadline-queued-request-seen");
         end if;
         if ok then
            debugPrint ("ipctest-client: call deadlines PASS" & LF);
         end if;
      end;
   end if;

   --  A reply capability saved and restored (RESTORE_REPLY_CAPABILITY)
   --  answers the call it came with.
   if ok then
      declare
         msg : Message := NULL_MESSAGE;
         tag : MessageTag;
      begin
         msg.tag := (label => OP_RESTORE_ECHO, length => 1,
                     protocol => 0, ipc => <>, reserved => 0);
         msg.words (0) := RESTORE_WORD;
         tag := capCall (IPC_Test, msg, Deadline_After (RESTORE_DEADLINE_MS));
         if tag.label /= REPLY_OK or else msg.words (0) /= (RESTORE_WORD xor XOR_MAGIC) then
            fail ("restore-reply-answer");
         else
            debugPrint ("ipctest-client: restored reply capability PASS" & LF);
         end if;
      end;
   end if;

   --  BUG-004 (IPC-000 rule 3, "every request ends"): a server that
   --  receives again before answering ends the request it held. The call
   --  gets REPLY_ENDED at once (not REPLY_TIMEOUT at its deadline).
   if ok then
      declare
         msg : Message := NULL_MESSAGE;
         tag : MessageTag;
         started, elapsed : Unsigned_64;
      begin
         --  Keep the server busy (300 ms) so that both requests below are
         --  queued when it next receives: the call first (blocked senders
         --  follow queued messages in the receive rotation), then the
         --  one-way request its second receive takes.
         msg.tag := (label => OP_DEADLINE_BUSY, length => 0,
                     protocol => 0, ipc => <>, reserved => 0);
         if CuBit.Handles.IPC."/="
              (CuBit.Handles.IPC.Send_One_Way (IPC_Test, msg, Deadline => Deadline_After (1_000)),
               CuBit.Handles.IPC.Taken)
         then
            fail ("displace-busy-submit");
         end if;
         ret := CuBit.Waits.Sleep_For (10);
         msg := NULL_MESSAGE;
         msg.tag := (label => OP_DISPLACE_SECOND, length => 0,
                     protocol => 0, ipc => <>, reserved => 0);
         if CuBit.Handles.IPC."/="
              (CuBit.Handles.IPC.Send_One_Way (IPC_Test, msg, Deadline => Deadline_After (1_000)),
               CuBit.Handles.IPC.Taken)
         then
            fail ("displace-second-submit");
         end if;
         msg := NULL_MESSAGE;
         msg.tag := (label => OP_DISPLACE_FIRST, length => 0,
                     protocol => 0, ipc => <>, reserved => 0);
         started := CuBit.Monotonic.Milliseconds;
         tag := capCall (IPC_Test, msg, Deadline_After (DISPLACE_DEADLINE_MS));
         elapsed := CuBit.Monotonic.Milliseconds - started;
         if tag.label = REPLY_TIMEOUT then
            fail ("displaced-call-stranded-until-deadline");
         elsif tag.label /= REPLY_ENDED or else Ending_Of (tag) /= Call_Ended then
            fail ("displaced-call-not-reply-ended");
         elsif elapsed >= DISPLACE_DEADLINE_MS then
            fail ("displaced-call-ended-late");
         end if;

         --  A server's own label-0 answer is that answer, not an end.
         msg := NULL_MESSAGE;
         msg.tag := (label => OP_ZERO_LABEL_REPLY, length => 0,
                     protocol => 0, ipc => <>, reserved => 0);
         tag := capCall (IPC_Test, msg, Deadline_After (DISPLACE_DEADLINE_MS));
         if tag.label /= 0 or else Ending_Of (tag) = Call_Ended
           or else msg.words (0) /= ZERO_LABEL_WORD
         then
            fail ("zero-label-reply-not-an-answer");
         end if;

         msg := NULL_MESSAGE;
         msg.tag := (label => OP_DISPLACE_STATUS, length => 0,
                     protocol => 0, ipc => <>, reserved => 0);
         tag := capCall (IPC_Test, msg, Deadline_After (DISPLACE_DEADLINE_MS));
         if tag.label /= REPLY_OK then
            fail ("displace-status");
         end if;
         if msg.words (0) = 1 then
            debugPrint ("ipctest-client: displaced call: second request received while held" & LF);
         elsif msg.words (1) = 1 then
            debugPrint ("ipctest-client: displaced call: second request taken first, empty poll displaced" & LF);
         else
            fail ("displace-second-never-received");
         end if;
         if ok then
            debugPrint ("ipctest-client: displaced reply ended PASS" & LF);
         end if;
      end;
   end if;

   --  S1 follow-up (S2b slice 1 review): a server that closes a saved
   --  reply unanswered ends the call at once (REPLY_ENDED, not the
   --  deadline): the kernel drops the reply and answers its caller in one
   --  hold.
   if ok then
      declare
         OP_CLOSE_SAVED_REPLY : constant Unsigned_32 := 16#0934#;
         msg : Message := NULL_MESSAGE;
         tag : MessageTag;
         started : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      begin
         msg.tag := (label => OP_CLOSE_SAVED_REPLY, length => 0,
                     protocol => 0, ipc => <>, reserved => 0);
         tag := capCall (IPC_Test, msg, Deadline_After (DISPLACE_DEADLINE_MS));
         if Ending_Of (tag) /= Call_Ended
           or else CuBit.Monotonic.Milliseconds - started >= DISPLACE_DEADLINE_MS
         then
            fail ("closed-saved-reply-not-ended");
         else
            debugPrint ("ipctest-client: closed saved reply ended PASS" & LF);
         end if;
      end;
   end if;

   if ok then
      declare
         msg : Message := NULL_MESSAGE;
      begin
         -- All shared request receive variants must service the queued
         -- message despite repeated synchronous calls from this process.
         for mode in Unsigned_64 range 0 .. 4 loop
            declare
               tag : MessageTag;
               served : Boolean := False;
            begin
               msg := NULL_MESSAGE;
               msg.tag := (label => OP_FAIR_BEGIN, length => 1,
                           protocol => 0, ipc => <>, reserved => 0);
               msg.words (0) := mode;
               tag := capCall (IPC_Test, msg, CuBit.Messages.Wait_Forever);
               if tag.label /= REPLY_OK then fail ("fairness-begin"); end if;
               if mode = 4 then
                  -- Server has entered an infinite activity wait before the
                  -- one-way submission, then again before the synchronous call.
                  ret := CuBit.Waits.Sleep_For (50);
               end if;
               msg := NULL_MESSAGE;
               msg.tag := (label => OP_FAIR_QUEUED, length => 0,
                           protocol => 0, ipc => <>, reserved => 0);
               if CuBit.Handles.IPC."/="
                    (CuBit.Handles.IPC.Send_One_Way (IPC_Test, msg, Deadline => Deadline_After (1_000)),
                     CuBit.Handles.IPC.Taken)
               then
                  fail ("fairness-submit");
               end if;
               if mode = 4 then ret := CuBit.Waits.Sleep_For (50); end if;
               for poll in 1 .. 2 loop
                  msg := NULL_MESSAGE;
                  msg.tag := (label => OP_FAIR_POLL, length => 0,
                              protocol => 0, ipc => <>, reserved => 0);
                  tag := capCall (IPC_Test, msg, CuBit.Messages.Wait_Forever);
                  if tag.label /= REPLY_OK then fail ("fairness-poll"); end if;
                  served := served or else msg.words (0) = 1;
               end loop;
               if not served then fail ("queued-request-starved"); end if;
            end;
         end loop;
         declare
            tag : MessageTag;
         begin
            msg := NULL_MESSAGE;
            msg.tag := (label => OP_FAIR_END, length => 0, protocol => 0, ipc => <>, reserved => 0);
            tag := capCall (IPC_Test, msg, CuBit.Messages.Wait_Forever);
            if tag.label /= REPLY_OK then fail ("fairness-end"); end if;
         end;
         if ok then
            debugPrint ("ipctest-client: four receive fairness paths PASS" & LF);
            debugPrint ("ipctest-client: activity request wake PASS" & LF);
         end if;

         --  Activity wait: deadline expires when idle, and a bound notification
         --  waker wakes it immediately.
         declare
            package N renames CuBit.Handles.Notifications;
            use type N.ABI.Outcome;
            event : Message;
            found : Boolean;
            started : Unsigned_64;
            waker : N.Waker := N.No_Waker;
            ignore_b : Boolean;
            pragma Unreferenced (ignore_b);
         begin
            loop
               found := Poll_Event (event);
               exit when not found;
            end loop;
            if Wait_For_Activity_Until (CuBit.Monotonic.Milliseconds + 10) /=
              Deadline_Reached
            then fail ("activity-empty-deadline"); end if;
            if N.Mint_Thread_Waker (N.Self_Root_Badge, Grant => False, Result => waker) /= N.ABI.Ok then
               fail ("activity-waker-mint");
            else
               started := CuBit.Monotonic.Milliseconds;
               ret := N.Wake (waker);
               if Wait_For_Activity_Until (started + 5000) /= Work_Available then
                  fail ("activity-waker-wake");
               elsif CuBit.Monotonic.Milliseconds - started >= 2500 then
                  fail ("activity-waker-only-woke-at-deadline");
               end if;
               ignore_b := N.Close (waker);
            end if;
            if ok then debugPrint ("ipctest-client: activity wait PASS" & LF); end if;
         end;
         --  Channels (CAP-002 step 3), before the server is told to die.
         Channel_Tests (IPC_Test, ok);
         --  Handles in messages (IPC-013 H1); gives up the self endpoint.
         Handle_Transfer_Tests.Run (IPC_Test, ok);
         --  A call holding a moved handle, ended by the server's death.
         Handle_Transfer_Tests.Start_Death_Call (IPC_Test, ok);
         declare
            tag : MessageTag;
         begin
            msg := NULL_MESSAGE;
            msg.tag := (label  => OP_DIE,
                        length => 0,
                        protocol  => 0, ipc => <>,
                        reserved  => 0);
            tag := capCall (IPC_Test, msg, Deadline_After (5_000));
            if Ending_Of (tag) /= Call_Ended then
               fail ("death-call-ending");
            else
               debugPrint ("ipctest-client: activity target death wake PASS" & LF);
            end if;
         end;
         if ok then
            Handle_Transfer_Tests.Finish_Death_Call (ok);
         end if;
      end;
   end if;

   if ok then
      debugPrint ("TEST: PASS async-ipc" & LF);
   end if;

   loop
      ret := CuBit.Waits.Sleep_For (1000);
   end loop;
end main;
