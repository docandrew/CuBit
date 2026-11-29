--  fairness-client (tests/ipc-fairness, headless bench-fairness-*): one
--  client process of the endpoint fairness benchmark (IPC revision 2, S0).
--  It starts its threads, each calling bench-ipc-server's endpoint in a loop
--  until the window ends, then prints one summary line:
--
--    FAIRNESS: client label=L threads=M calls=C p50_us=.. p99_us=..
--      max_us=.. worst_p99_us=.. starved=.. ticks_per_ms=..
--
--  With one thread the quantiles are that thread's. With more, p50/p99 are
--  the medians over its threads and max/worst_p99 the largest; starved
--  counts threads that made no call in the window. Quantiles
--  are histogram bucket upper bounds (CuBit.Timing_Histograms).
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Benchmark_Clock;
with CuBit.Console_Route;
with CuBit.Handles.IPC;
with CuBit.Handles.Startup;
with CuBit.Handles.Tracing;
with CuBit.Messages;
with CuBit.Monotonic;
with CuBit.Timing_Histograms;
with CuBit.Waits;
with Fair_Threads; use Fair_Threads;
with Parameters;
with Startup;

procedure Main is
   package Timing renames CuBit.Timing_Histograms;
   use type Parameters.Fair_Handles_Value, Parameters.Fair_Switch_Value,
            Parameters.Fair_Role_Value;
   P : constant Parameters.Fair_Parameters_Value := Parameters.Value;
   Label : constant Unsigned_64 := Unsigned_64 (P.label);
   Count : constant Thread_Index := Thread_Index (P.threads);
   Rate : Unsigned_64;
   Started : Natural := 0;
   Total : Unsigned_64 := 0;
   Any_Failed : Boolean := False;
   Starved : Unsigned_64 := 0;

   type Values is array (Thread_Index range <>) of Unsigned_64;
   P50s, P99s : Values (1 .. Count);
   Max, Worst : Unsigned_64 := 0;

   function Image (V : Unsigned_64) return String is
      S : constant String := Unsigned_64'Image (V);
   begin
      return S (S'First + 1 .. S'Last);
   end Image;

   function Micros (Ticks : Unsigned_64) return String is
     (if Rate >= 1_000 then Image (Ticks / (Rate / 1_000)) else "?");

   function Median (V : in out Values) return Unsigned_64 is
      Swap : Unsigned_64;
   begin
      for I in V'First + 1 .. V'Last loop
         for J in reverse V'First + 1 .. I loop
            exit when V (J - 1) <= V (J);
            Swap := V (J); V (J) := V (J - 1); V (J - 1) := Swap;
         end loop;
      end loop;
      return V ((V'First + V'Last) / 2);
   end Median;

   procedure Say (Text : String) is
   begin
      CuBit.Messages.debugPrint ("FAIRNESS: " & Text & ASCII.LF);
   end Say;
begin
   --  ABI-002: debug text into its logstore ring, never the kernel console.
   CuBit.Console_Route.Route_Named ("logstore");
   CuBit.Benchmark_Clock.Calibrate (Rate);
   Window_Start := Unsigned_64 (P.start);
   Window_End := Unsigned_64 (P.start) + Unsigned_64 (P.window);
   if CuBit.Monotonic.Milliseconds >= Window_Start then
      Say ("FAIL label=" & Image (Label) & " started after its window opened");
      return;
   end if;
   --  refusal-burst (S2 review): one call each, then a report.
   if P.role /= 0 then
      declare
         package IPC renames CuBit.Handles.IPC;
         OP_BENCH_ECHO  : constant := 16#0910#;
         OP_BENCH_PAUSE : constant := 16#0915#;
         OP_BENCH_LAST_ECHO : constant := 16#0917#;
         Submit_Value   : constant := 16#5EED#;
         OP_BENCH_ECHOES_TAKEN : constant := 16#0918#;
         OP_BENCH_ACTIVITY_THREAD : constant := 16#0919#;
         Answer_Wait_Ms : constant := 1_000;
         Backlog        : constant := 64;
         --  S2 review 5: the other process's call waits for at most one
         --  item of the backlog per turn of each receive lane that serves
         --  it (the queued messages and the endpoint), plus the one the
         --  server may be taking when the call arrives.
         Backlog_Bound  : constant := 3;
         REPLY_OK       : constant := 16#F000#;
         Pause_Ms       : constant := 1_000;
         Plain_After_Ms : constant := 100;
         --  submit-backlog: the other call comes well after the backlog
         --  and its call are queued (a submit wakes the paused server's
         --  sleep, which costs the submitter time), and well before the
         --  pause ends.
         Other_After_Ms   : constant := 600;
         Backlog_Limit_Ms : constant := 500;
         --  call-under-stream: the stream lasts this long; the call must be
         --  answered within the bound.
         Stream_Ms            : constant := 600;
         Stream_Call_Bound_Ms : constant := 50;
         --  undelivered-call: the server receives into a page it frees
         --  meanwhile; this call, taken there, must be answered at once.
         OP_BENCH_UNMAPPED_RECEIVE : constant := 16#091A#;
         REPLY_ENDED     : constant := 16#FFFF_0002#;
         Freed_After_Ms  : constant := 100;
         Undelivered_Wait_Ms : constant := 300;
         --  undelivered-burst: more one-way losses inside one window than
         --  the kernel prints (Undelivered_Reports: four lines per
         --  receiving process per five seconds), then one more after the
         --  window: its line says how many the window did not print.
         Burst_Lines     : constant := 4;
         Burst_Window_Ms : constant := 5_000;
         Burst_Losses    : constant := Burst_Lines + 2;
         --  A round is longer than the server's linger after a loss.
         Round_Ms        : constant := 700;
         Plain_Wait_Ms  : constant := 2_000;
         M : CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
         Tag : CuBit.Messages.MessageTag;
         R : IPC.Call_Result;
         Ok_First : Boolean;
         use type CuBit.Handles.ABI.Refusal;
         procedure Line (Text : String) is
         begin
            CuBit.Messages.debugPrint ("REFUSAL-BURST: " & Text & ASCII.LF);
         end Line;
      begin
         M.tag := (label => OP_BENCH_ECHO, length => 1, protocol => 0, ipc => <>, reserved => 0);
         M.words (0) := Label;
         if P.role = 3 then
            CuBit.Waits.Sleep_Until ((Window_Start - 50) * 1_000);
            M.tag.label := OP_BENCH_PAUSE;
            M.words (0) := Pause_Ms;
            Tag := CuBit.Messages.capCall (Startup.Ipc_Test, M, CuBit.Messages.Wait_Forever);
            Line ((if Tag.label = REPLY_OK then "paused" else "FAIL pause"));
         elsif P.role = 4 then
            --  The server is paused: two submits and the call all wait, and
            --  the submits, made first, must be taken first. (Two: a
            --  receive alternates between the queued messages and the
            --  endpoint, so without the order rule a call overtakes at
            --  least the second submit, whichever lane comes first.)
            CuBit.Waits.Sleep_Until (Window_Start * 1_000);
            M.words (0) := Submit_Value - 1;
            Ok_First := CuBit.Messages.capSubmit (Startup.Ipc_Test, M, CuBit.Messages.NO_COMPLETION_TOKEN);
            M.words (0) := Submit_Value;
            if not Ok_First
              or else not CuBit.Messages.capSubmit (Startup.Ipc_Test, M, CuBit.Messages.NO_COMPLETION_TOKEN)
            then
               Line ("FAIL submit refused");
            else
               M := CuBit.Messages.NULL_MESSAGE;
               M.tag := (label => OP_BENCH_LAST_ECHO, length => 1, protocol => 0, ipc => <>,
                         reserved => 0);
               Tag := CuBit.Messages.capCall (Startup.Ipc_Test, M, CuBit.Messages.Wait_Forever);
               Line ((if Tag.label = REPLY_OK and then M.words (0) = Submit_Value
                      then "submit taken before the later call"
                      else "FAIL the call overtook the earlier submit"));
            end if;
         elsif P.role = 5 then
            --  A backlog of echo submits (the credit admits QUEUE_CREDIT,
            --  the rest are refused Busy), then a call that must come
            --  after all of them.
            CuBit.Waits.Sleep_Until (Window_Start * 1_000);
            declare
               Admitted : Unsigned_64 := 0;
               Count : Natural := 0;
            begin
               for V in 1 .. Backlog loop
                  M.words (0) := Unsigned_64 (V);
                  if CuBit.Messages.capSubmit (Startup.Ipc_Test, M, CuBit.Messages.NO_COMPLETION_TOKEN) then
                     Admitted := Unsigned_64 (V);
                     Count := Count + 1;
                  end if;
               end loop;
               --  The other call must find this one queued already.
               if CuBit.Monotonic.Milliseconds > Window_Start + Backlog_Limit_Ms then
                  Line ("FAIL the backlog took past" & Backlog_Limit_Ms'Image & " ms");
               end if;
               Line ("admitted" & Count'Image & " of" & Backlog'Image);
               M := CuBit.Messages.NULL_MESSAGE;
               M.tag := (label => OP_BENCH_LAST_ECHO, length => 1, protocol => 0, ipc => <>,
                         reserved => 0);
               Tag := CuBit.Messages.capCall (Startup.Ipc_Test, M, CuBit.Messages.Wait_Forever);
               Line ((if Tag.label = REPLY_OK and then Admitted > 0 and then M.words (0) = Admitted
                      then "backlog of" & Admitted'Image & " taken before its call"
                      else "FAIL the backlog's call overtook its submits"));
            end;
         elsif P.role = 6 then
            CuBit.Waits.Sleep_Until ((Window_Start + Other_After_Ms) * 1_000);
            M := CuBit.Messages.NULL_MESSAGE;
            M.tag := (label => OP_BENCH_ECHOES_TAKEN, length => 1, protocol => 0, ipc => <>,
                      reserved => 0);
            Tag := CuBit.Messages.capCall (Startup.Ipc_Test, M, Window_Start + Plain_Wait_Ms);
            if Tag.label /= REPLY_OK then
               Line ("FAIL the other call was not answered");
            else
               Line ((if M.words (0) <= Backlog_Bound then "other call within the bound"
                      else "FAIL other call") & " after" & M.words (0)'Image & " echoes");
            end if;
         elsif P.role = 7 then
            --  S2 review 6: the server's activity waiter queues ahead of its
            --  receiving thread; one echo submit must still be answered.
            CuBit.Waits.Sleep_Until (Window_Start * 1_000);
            M.tag := (label => OP_BENCH_ACTIVITY_THREAD, length => 1, protocol => 0, ipc => <>,
                      reserved => 0);
            Tag := CuBit.Messages.capCall (Startup.Ipc_Test, M, Window_Start + Plain_Wait_Ms);
            if Tag.label /= REPLY_OK or else M.words (0) /= 1 then
               Line ("FAIL no activity thread");
            else
               M := CuBit.Messages.NULL_MESSAGE;
               M.tag := (label => OP_BENCH_ECHO, length => 1, protocol => 0, ipc => <>, reserved => 0);
               M.words (0) := Submit_Value;
               if not CuBit.Messages.capSubmit (Startup.Ipc_Test, M, 1) then
                  Line ("FAIL submit refused");
               else
                  declare
                     Done : aliased CuBit.Messages.CompletionEntry;
                     Until_Ms : constant Unsigned_64 := CuBit.Monotonic.Milliseconds + Answer_Wait_Ms;
                     Got : Boolean := False;
                  begin
                     while not Got and then CuBit.Monotonic.Milliseconds < Until_Ms loop
                        Got := CuBit.Messages.Poll_Completion (Done'Address) = 1;
                        if not Got then
                           CuBit.Waits.Sleep_For (1);
                        end if;
                     end loop;
                     Line ((if Got and then Done.status = CuBit.Messages.COMPLETION_OK
                            then "activity-first submit answered"
                            else "FAIL activity-first submit not answered"));
                  end;
               end if;
            end if;
         elsif P.role = 10 or else P.role = 11 then
            --  S2 third review: the server receives into a page it frees
            --  meanwhile; a call moving a handle (10) or a one-way send
            --  (11) is taken there. The kernel closes the handle in the
            --  server, or records the lost message, and says so (checked by
            --  run.sh in the kernel log).
            CuBit.Waits.Sleep_Until (Window_Start * 1_000);
            M.tag := (label => OP_BENCH_UNMAPPED_RECEIVE, length => 1, protocol => 0, ipc => <>,
                      reserved => 0);
            Tag := CuBit.Messages.capCall (Startup.Ipc_Test, M, Window_Start + Plain_Wait_Ms);
            if Tag.label /= REPLY_OK or else M.words (0) /= 1 then
               Line ("FAIL no receive into a freed page");
            else
               CuBit.Waits.Sleep_Until ((Window_Start + Freed_After_Ms) * 1_000);
               M := CuBit.Messages.NULL_MESSAGE;
               M.tag := (label => OP_BENCH_ECHO, length => 1, protocol => 0, ipc => <>,
                         reserved => 0);
               M.words (0) := Submit_Value;
               if P.role = 10 then
                  R := IPC.Call_With
                    (Startup.Ipc_Test, M, CuBit.Monotonic.Milliseconds + Undelivered_Wait_Ms,
                     [IPC.Moved (CuBit.Handles.Startup.Endpoint_Named ("self"))], 0);
                  Line ((if R.Tag.label = REPLY_ENDED
                         then "undelivered handle call ended"
                         else "FAIL the undelivered handle call (label"
                              & Unsigned_32'Image (R.Tag.label) & ")"));
               else
                  --  SEND (one-way): told Taken when the server takes it.
                  Line ((if IPC."=" (IPC.Send_One_Way
                                      (Startup.Ipc_Test, M,
                                       CuBit.Monotonic.Milliseconds + Undelivered_Wait_Ms),
                                    IPC.Taken)
                         then "undelivered one-way send returned"
                         else "FAIL the one-way send was not taken"));
               end if;
            end if;
         elsif P.role = 12 then
            --  S2 review LOW (in S2b): the losses of (11), one after
            --  another; the kernel's lines about them are bounded and the
            --  rest counted (checked by run.sh in the kernel log).
            CuBit.Waits.Sleep_Until (Window_Start * 1_000);
            declare
               First_Loss : Unsigned_64 := 0;
               Sent : Natural := 0;
               procedure Lose_One is
               begin
                  M := CuBit.Messages.NULL_MESSAGE;
                  M.tag := (label => OP_BENCH_UNMAPPED_RECEIVE, length => 1, protocol => 0,
                            ipc => <>, reserved => 0);
                  Tag := CuBit.Messages.capCall
                    (Startup.Ipc_Test, M, CuBit.Monotonic.Milliseconds + Plain_Wait_Ms);
                  if Tag.label /= REPLY_OK or else M.words (0) /= 1 then
                     Line ("FAIL no receive into a freed page");
                     return;
                  end if;
                  CuBit.Waits.Sleep_For (Freed_After_Ms);
                  M := CuBit.Messages.NULL_MESSAGE;
                  M.tag := (label => OP_BENCH_ECHO, length => 1, protocol => 0, ipc => <>,
                            reserved => 0);
                  M.words (0) := Submit_Value;
                  if IPC."=" (IPC.Send_One_Way
                                (Startup.Ipc_Test, M,
                                 CuBit.Monotonic.Milliseconds + Undelivered_Wait_Ms),
                              IPC.Taken)
                  then
                     Sent := Sent + 1;
                  else
                     Line ("FAIL a burst send was not taken");
                  end if;
               end Lose_One;
            begin
               for K in 1 .. Burst_Losses loop
                  Lose_One;
                  if K = 1 then
                     First_Loss := CuBit.Monotonic.Milliseconds;
                  end if;
               end loop;
               if CuBit.Monotonic.Milliseconds - First_Loss >= Burst_Window_Ms then
                  Line ("FAIL the burst outlasted one window");
               end if;
               --  One more, after the window the first loss opened.
               CuBit.Waits.Sleep_Until ((First_Loss + Burst_Window_Ms + Round_Ms) * 1_000);
               Lose_One;
               Line ("undelivered burst sent" & Sent'Image & " of" &
                     Natural'Image (Burst_Losses + 1));
            end;
         elsif P.role = 9 then
            CuBit.Waits.Sleep_Until (Window_Start * 1_000);
            M.tag := (label => OP_BENCH_UNMAPPED_RECEIVE, length => 1, protocol => 0, ipc => <>,
                      reserved => 0);
            Tag := CuBit.Messages.capCall (Startup.Ipc_Test, M, Window_Start + Plain_Wait_Ms);
            if Tag.label /= REPLY_OK or else M.words (0) /= 1 then
               Line ("FAIL no receive into a freed page");
            else
               CuBit.Waits.Sleep_Until ((Window_Start + Freed_After_Ms) * 1_000);
               M := CuBit.Messages.NULL_MESSAGE;
               M.tag := (label => OP_BENCH_ECHO, length => 1, protocol => 0, ipc => <>,
                         reserved => 0);
               M.words (0) := Submit_Value;
               Tag := CuBit.Messages.capCall
                 (Startup.Ipc_Test, M, CuBit.Monotonic.Milliseconds + Undelivered_Wait_Ms);
               Line ((if Tag.label = REPLY_ENDED then "undelivered call answered Ended at once"
                      else "FAIL the undelivered call was not answered (label"
                           & Unsigned_32'Image (Tag.label) & ")"));
            end if;
         elsif P.role = 8 then
            --  S2 review N1: a stream of submits from one thread must not
            --  hold back another thread's call, made after the stream
            --  began, past a bound while the stream goes on.
            Fair_Threads.Stream_Until := Window_Start + Stream_Ms;
            CuBit.Waits.Sleep_Until (Window_Start * 1_000);
            if not Fair_Threads.Start_Streamer (1) then
               Line ("FAIL no stream thread");
            else
               CuBit.Waits.Sleep_Until ((Window_Start + Plain_After_Ms) * 1_000);
               declare
                  Asked : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
                  Answered_At : Unsigned_64;
                  Streamed_Before : constant Unsigned_64 := Fair_Threads.Streamed;
               begin
                  M := CuBit.Messages.NULL_MESSAGE;
                  M.tag := (label => OP_BENCH_ECHO, length => 1, protocol => 0, ipc => <>,
                            reserved => 0);
                  M.words (0) := Submit_Value;
                  Tag := CuBit.Messages.capCall (Startup.Ipc_Test, M, Window_Start + Plain_Wait_Ms);
                  Answered_At := CuBit.Monotonic.Milliseconds;
                  if Tag.label /= REPLY_OK then
                     Line ("FAIL the call under the stream was not answered");
                  elsif Answered_At - Asked > Stream_Call_Bound_Ms then
                     Line ("FAIL the call under the stream took" & Unsigned_64'Image (Answered_At - Asked)
                           & " ms");
                  elsif Fair_Threads.Streamed = Streamed_Before
                    or else Answered_At >= Window_Start + Stream_Ms
                  then
                     Line ("FAIL the stream was not running during the call");
                  else
                     Line ("call under the stream answered in" & Unsigned_64'Image (Answered_At - Asked)
                           & " ms");
                  end if;
               end;
               Fair_Threads.Join (1);
            end if;
         elsif P.role = 1 then
            CuBit.Waits.Sleep_Until (Window_Start * 1_000);
            R := IPC.Call_With
              (Startup.Ipc_Test, M, Window_Start + Plain_Wait_Ms,
               [IPC.Moved (CuBit.Handles.Startup.Endpoint_Named ("self"))], 0);
            if not R.Answered and then not R.Sent_Taken
              and then R.Received.Why = CuBit.Handles.ABI.Not_Accepted
            then
               Line ("refused label=" & Image (Label));
            else
               Line ("FAIL label=" & Image (Label) & " not refused");
            end if;
         else
            CuBit.Waits.Sleep_Until ((Window_Start + Plain_After_Ms) * 1_000);
            Tag := CuBit.Messages.capCall (Startup.Ipc_Test, M, Window_Start + Plain_Wait_Ms);
            Line ((if Tag.label = REPLY_OK then "plain answered" else "plain timed out"));
         end if;
      end;
      return;
   end if;
   Carry_Handle := P.handles = 1;
   if Carry_Handle and then Count > 1 then
      Say ("FAIL label=" & Image (Label) & " handles need one thread (one self endpoint)");
      return;
   end if;
   --  The server's receives take a handle only once asked (bench-ipc-
   --  server's OP_BENCH_ACCEPT, 16#0914#): every client of an -h1 case asks.
   if Carry_Handle then
      declare
         M : CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
         Tag : CuBit.Messages.MessageTag;
         pragma Unreferenced (Tag);
      begin
         M.tag := (label => 16#0914#, length => 1, protocol => 0, ipc => <>, reserved => 0);
         Tag := CuBit.Messages.capCall (Startup.Ipc_Test, M, CuBit.Messages.Wait_Forever);
      end;
   end if;
   for I in 1 .. Count loop
      exit when not Start (I);
      Started := Started + 1;
   end loop;
   --  The kernel trace over the window: every lock's wait and hold, and
   --  the endpoint and table locks' apart (Trace's lock classes).
   if P.traced = 1 then
      CuBit.Waits.Sleep_Until (Window_Start * 1_000);
      if not CuBit.Handles.Tracing.Done
               (CuBit.Handles.Tracing.Perform (Startup.Trace, CuBit.Handles.Tracing.ABI.Reset))
      then
         Say ("FAIL label=" & Image (Label) & " trace reset");
      end if;
      CuBit.Waits.Sleep_Until (Window_End * 1_000);
      if not CuBit.Handles.Tracing.Done
               (CuBit.Handles.Tracing.Perform (Startup.Trace, CuBit.Handles.Tracing.ABI.Summary))
      then
         Say ("FAIL label=" & Image (Label) & " trace summary");
      end if;
   end if;
   for I in 1 .. Started loop
      Join (I);
   end loop;
   if Started < Count then
      Say ("FAIL label=" & Image (Label) & " started" & Natural'Image (Started) &
           " of" & Thread_Index'Image (Count) & " threads");
      return;
   end if;
   for I in 1 .. Count loop
      Total := Total + Calls (I);
      Any_Failed := Any_Failed or else Failed (I);
      if Calls (I) = 0 then
         Starved := Starved + 1;
      end if;
      P50s (I) := Timing.Quantile_Upper (Samples (I), 50);
      P99s (I) := Timing.Quantile_Upper (Samples (I), 99);
      Worst := Unsigned_64'Max (Worst, P99s (I));
      Max := Unsigned_64'Max (Max, Timing.Maximum (Samples (I)));
   end loop;
   if Any_Failed then
      Say ("FAIL label=" & Image (Label) & " a wrong reply");
      return;
   end if;
   Say ("client label=" & Image (Label) & " threads=" & Image (Unsigned_64 (Count)) &
        " handles=" & Image (Unsigned_64 (P.handles)) &
        " calls=" & Image (Total) &
        " p50_us=" & Micros (Median (P50s)) & " p99_us=" & Micros (Median (P99s)) &
        " max_us=" & Micros (Max) & " worst_p99_us=" & Micros (Worst) &
        " starved=" & Image (Starved) & " ticks_per_ms=" & Image (Rate));
end Main;
