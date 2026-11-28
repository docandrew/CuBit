------------------------------------------------------------------------------
--  CuBit headless IPC regression: handles in messages (IPC-013 H1)
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Handles; use CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Handles.Startup;
with CuBit.Waits;
with Test_Threads;

package body Handle_Transfer_Tests is
   package IPC renames CuBit.Handles.IPC;
   use type ABI.Refusal;

   OP_HANDLES_KEEP   : constant Unsigned_32 := 16#0925#;
   OP_HANDLES_RETURN : constant Unsigned_32 := 16#0926#;
   OP_HANDLES_IGNORE : constant Unsigned_32 := 16#0927#;
   OP_HANDLES_SILENT     : constant Unsigned_32 := 16#0928#;
   OP_HANDLES_SILENT_END : constant Unsigned_32 := 16#0929#;
   OP_HANDLES_SAVED      : constant Unsigned_32 := 16#092A#;
   OP_HANDLES_TAKE_ZERO    : constant Unsigned_32 := 16#092B#;
   OP_HANDLES_REFUSE_TAKE  : constant Unsigned_32 := 16#092C#;
   OP_HANDLES_ASYNC_HOLD   : constant Unsigned_32 := 16#092D#;
   OP_HANDLES_ASYNC_ANSWER : constant Unsigned_32 := 16#092E#;
   OP_HANDLES_BOUND        : constant Unsigned_32 := 16#092F#;
   OP_HANDLES_HOLD_TO_DEATH : constant Unsigned_32 := 16#0930#;
   OP_HANDLES_CAPACITY     : constant Unsigned_32 := 16#0932#;
   OP_HANDLES_PAUSE        : constant Unsigned_32 := 16#0933#;
   --  The server's pause, and a call deadline well inside it.
   PAUSE_MS       : constant := 400;
   PAUSED_CALL_MS : constant := 100;
   ASYNC_ANSWERED : constant Unsigned_64 := 1;
   --  Rounds of the asynchronous-exit race, and how long to wait for the
   --  server to have received the held request.
   ASYNC_ROUNDS     : constant := 16;
   ASYNC_TRIES      : constant := 100;
   ASYNC_RETRY_MS   : constant Unsigned_64 := 5;
   ASYNC_TOKEN      : constant Unsigned_64 := 16#A51C_0001#;
   --  The words probed for the handle an undelivered reply would install:
   --  each slot's next generation (the first that is Invalid).
   PROBE_SLOTS       : constant := 256;
   PROBE_GENERATIONS : constant := 64;
   DEATH_CALL_MS     : constant Unsigned_64 := 10_000;
   DEATH_SETTLE_MS   : constant Unsigned_64 := 100;
   SILENT_MS : constant Unsigned_64 := 200;
   REPLY_OK  : constant Unsigned_32 := 16#F000#;
   REPLY_ERR : constant Unsigned_32 := 16#F001#;
   CALL_MS   : constant Unsigned_64 := 2_000;

   procedure Report (Name : String; Passed : Boolean; OK : in out Boolean) is
   begin
      if Passed then
         debugPrint ("ipctest-client: handles " & Name & " PASS" & ASCII.LF);
      else
         debugPrint ("TEST: FAIL async-ipc handles-" & Name & ASCII.LF);
         OK := False;
      end if;
   end Report;

   function Request (Label : Unsigned_32; Word : Unsigned_64 := 0) return Message is
     ((tag => (label => Label, length => 1, protocol => 0, ipc => <>, reserved => 0),
       authorityTag => 0, words => [Word, 0, 0, 0]));

   function Current (Item : Endpoint) return Boolean is (IPC.Describe (Item).Current);

   --  This process's self endpoint: it moves to the server and back.
   Self : Endpoint := CuBit.Handles.Startup.Endpoint_Named ("self");

   --  Moved back by the server (OP_HANDLES_RETURN); False if not.
   function Take_Self_Back (Server : Endpoint) return Boolean is
      Msg    : Message := Request (OP_HANDLES_RETURN);
      Result : constant IPC.Call_Result :=
        IPC.Call_With (Server, Msg, Deadline_After (CALL_MS), [], 1);
      Back   : constant IPC.Accepted_Endpoint :=
        IPC.Accept_Endpoint (IPC.Carried_At (Result.Received, 1));
   begin
      if Back.OK then
         Self := Back.Value;
      end if;
      return Back.OK;
   end Take_Self_Back;

   ---------------------------------------------------------------------------
   --  Review HC-1: the asynchronous-exit race.
   ---------------------------------------------------------------------------
   type Word_List is array (1 .. PROBE_SLOTS) of Unsigned_64;
   Candidates      : Word_List := [others => 0];
   Candidate_Count : Natural := 0;
   Stop_Watch      : Boolean := False with Atomic;
   Watch_Saw       : Boolean := False with Atomic;
   Async_Server    : Endpoint;
   Submitter_Done, Watcher_Done, Death_Done : aliased Test_Threads.Exit_Word := 0;
   Submitter_Stack, Watcher_Stack, Death_Stack : Test_Threads.Stack;

   function Word_At (Slot, Generation : Unsigned_64) return Unsigned_64 is
     (Shift_Left (Generation, ABI.Slot_Field_Bits) or Slot);

   function Probe (Word : Unsigned_64) return IPC.Accepted_Endpoint is
     (IPC.Accept_Endpoint ((Kind => IPC.Present, Word => Word)));

   function Invalid (Word : Unsigned_64) return Boolean is
      Found : constant IPC.Accepted_Endpoint := Probe (Word);
   begin
      return not Found.OK and then Found.Why = ABI.Invalid_Handle;
   end Invalid;

   --  For each slot, the word its next occupant gets: the first generation
   --  never issued there. A reply installed here and taken out again would
   --  leave one of them Stale.
   procedure Find_Candidates is
   begin
      Candidate_Count := 0;
      for Slot in 0 .. Unsigned_64 (PROBE_SLOTS - 1) loop
         for Generation in 1 .. Unsigned_64 (PROBE_GENERATIONS) loop
            if Invalid (Word_At (Slot, Generation)) then
               Candidate_Count := Candidate_Count + 1;
               Candidates (Candidate_Count) := Word_At (Slot, Generation);
               exit;
            end if;
         end loop;
      end loop;
   end Find_Candidates;

   procedure Submitter (Argument : Unsigned_64) with Convention => C, No_Return;
   procedure Submitter (Argument : Unsigned_64) is
      pragma Unreferenced (Argument);
      Msg : Message := Request (OP_HANDLES_ASYNC_HOLD);
   begin
      Msg.tag.ipc.Accepts_Capability := True;
      if not capSubmit (Async_Server, Msg, ASYNC_TOKEN) then
         debugPrint ("TEST: FAIL async-ipc handles-async-exit submit" & ASCII.LF);
      end if;
      --  Ends with its request outstanding: the kernel drops it.
      Test_Threads.Finish;
   end Submitter;

   --  The sibling: watches every candidate word while the server answers.
   procedure Watcher (Argument : Unsigned_64) with Convention => C, No_Return;
   procedure Watcher (Argument : Unsigned_64) is
      pragma Unreferenced (Argument);
   begin
      while not Stop_Watch loop
         for K in 1 .. Candidate_Count loop
            if Probe (Candidates (K)).OK then
               Watch_Saw := True;
            end if;
         end loop;
      end loop;
      Test_Threads.Finish;
   end Watcher;

   procedure Async_Exit_Rounds (Server : Endpoint; OK : in out Boolean) is
      Msg      : Message;
      Result   : IPC.Call_Result;
      Answered : Boolean;
      Passed   : Boolean := True;
      Ignore   : Unsigned_64;
   begin
      Async_Server := Server;
      Submitter_Stack := Test_Threads.New_Stack;
      Watcher_Stack := Test_Threads.New_Stack;
      for Round in 1 .. ASYNC_ROUNDS loop
         --  The server keeps Self, the handle its answer will move.
         Msg := Request (OP_HANDLES_KEEP, 1);
         Result := IPC.Call_With (Server, Msg, Deadline_After (CALL_MS), [IPC.Moved (Self)], 0);
         if not Result.Sent_Taken then
            Report ("async-exit-setup", False, OK);
            return;
         end if;
         Find_Candidates;
         if not Test_Threads.Start (Submitter'Access, 0, Submitter_Stack,
                                    Submitter_Done'Access)
         then
            Report ("async-exit-thread", False, OK);
            return;
         end if;
         Test_Threads.Join (Submitter_Done'Access);
         Stop_Watch := False;
         if not Test_Threads.Start (Watcher'Access, 0, Watcher_Stack, Watcher_Done'Access) then
            Report ("async-exit-thread", False, OK);
            return;
         end if;
         Answered := False;
         for Try in 1 .. ASYNC_TRIES loop
            Msg := Request (OP_HANDLES_ASYNC_ANSWER);
            Result := IPC.Call_With (Server, Msg, Deadline_After (CALL_MS), [], 0);
            Answered := Result.Tag.label = REPLY_OK and then Msg.words (0) = ASYNC_ANSWERED;
            exit when Answered;
            Ignore := CuBit.Waits.Sleep_For (ASYNC_RETRY_MS);
         end loop;
         Stop_Watch := True;
         Test_Threads.Join (Watcher_Done'Access);
         --  Refused before anything moved: the server still has it, and
         --  nothing was installed here, not even for a moment.
         Passed := Passed and then Answered
           and then Msg.words (1) = ABI.Refusal_Word (ABI.Target_Gone)
           and then Msg.words (2) = 1
           and then not Watch_Saw
           and then (for all K in 1 .. Candidate_Count => Invalid (Candidates (K)));
         if not Take_Self_Back (Server) then
            Report ("async-exit-back", False, OK);
            return;
         end if;
         exit when not Passed;
      end loop;
      Report ("async-exit-not-delivered", Passed and then Current (Self), OK);
   end Async_Exit_Rounds;

   ---------------------------------------------------------------------------
   --  Review MC-4: the server's death ends a call holding a moved handle.
   ---------------------------------------------------------------------------
   Death_Server : Endpoint;
   Death_Result : IPC.Call_Result;

   procedure Death_Caller (Argument : Unsigned_64) with Convention => C, No_Return;
   procedure Death_Caller (Argument : Unsigned_64) is
      pragma Unreferenced (Argument);
      Msg : Message := Request (OP_HANDLES_HOLD_TO_DEATH);
   begin
      Death_Result := IPC.Call_With
        (Death_Server, Msg, Deadline_After (DEATH_CALL_MS), [IPC.Moved (Self)], 0);
      Test_Threads.Finish;
   end Death_Caller;

   procedure Start_Death_Call (Server : Endpoint; OK : in out Boolean) is
      Ignore : Unsigned_64;
   begin
      Death_Server := Server;
      Death_Stack := Test_Threads.New_Stack;
      if not Test_Threads.Start (Death_Caller'Access, 0, Death_Stack, Death_Done'Access) then
         Report ("server-death-thread", False, OK);
         return;
      end if;
      --  Let the server receive and hold it before it is told to die.
      Ignore := CuBit.Waits.Sleep_For (DEATH_SETTLE_MS);
   end Start_Death_Call;

   procedure Finish_Death_Call (OK : in out Boolean) is
   begin
      Test_Threads.Join (Death_Done'Access);
      --  IPC revision 2, S2: the call met the server, so its handle went
      --  there and ended with it (it was never without a live holder).
      Report ("server-death-moved",
              Death_Result.Answered and then Death_Result.Sent_Taken
              and then not Current (Self), OK);
   end Finish_Death_Call;

   procedure Run (Server : Endpoint; OK : in out Boolean) is
      Msg    : Message;
      Result : IPC.Call_Result;
   begin
      --  A copy needs Grant (the self endpoint has none): refused, named.
      Msg := Request (OP_HANDLES_KEEP, 1);
      Result := IPC.Call_With
        (Server, Msg, Deadline_After (CALL_MS), [IPC.Copied (Copy (Self, Read_Only))], 0);
      Report ("copy-needs-grant",
              Result.Tag = NULL_TAG and then Result.Received.Why = ABI.Insufficient_Rights
              and then Result.Refused_Entry = 1 and then Current (Self), OK);

      --  One refused entry refuses the message: the move in entry 1 stays.
      Msg := Request (OP_HANDLES_KEEP, 2);
      Result := IPC.Call_With
        (Server, Msg, Deadline_After (CALL_MS),
         [IPC.Moved (Self), IPC.Copied (Copy (Server, Read_Only))], 0);
      Report ("all-or-nothing",
              Result.Tag = NULL_TAG and then Result.Refused_Entry = 2
              and then Current (Self), OK);

      --  A handle named twice with a move is refused.
      Msg := Request (OP_HANDLES_KEEP, 2);
      Result := IPC.Call_With
        (Server, Msg, Deadline_After (CALL_MS), [IPC.Moved (Self), IPC.Moved (Self)], 0);
      Report ("named-twice",
              Result.Tag = NULL_TAG and then Result.Received.Why = ABI.Named_Twice
              and then Current (Self), OK);

      --  A move: the server's first take (room for none) is refused and
      --  leaves it in flight, the second gets it, usable there; here the
      --  handle is Stale.
      Msg := Request (OP_HANDLES_KEEP, 0);
      Result := IPC.Call_With (Server, Msg, Deadline_After (CALL_MS), [IPC.Moved (Self)], 0);
      Report ("move",
              Result.Tag.label = REPLY_OK and then Msg.words (0) = 1
              and then Msg.words (1) = ABI.Refusal_Word (ABI.Not_Accepted)
              and then Msg.words (2) = 1 and then Result.Sent_Taken
              and then not Current (Self), OK);

      --  Moved back only to a call that takes it: refused with capacity 0
      --  (the server keeps it), then taken with capacity 1.
      Msg := Request (OP_HANDLES_RETURN);
      Result := IPC.Call_With (Server, Msg, Deadline_After (CALL_MS), [], 0);
      if Result.Tag.label /= REPLY_ERR
        or else Msg.words (1) /= ABI.Refusal_Word (ABI.Not_Accepted)
      then
         Report ("reply-capacity", False, OK);
      end if;
      Report ("reply-move",
              Take_Self_Back (Server) and then Current (Self)
              and then IPC.Describe (Self).Held = Read_Write, OK);

      --  IPC revision 2, S2: a call's handles move at its meeting, whatever
      --  the server then does; the server keeps what it did not take, and
      --  it comes back here (Take_Self_Back). Answered without a take.
      Msg := Request (OP_HANDLES_IGNORE);
      Result := IPC.Call_With (Server, Msg, Deadline_After (CALL_MS), [IPC.Moved (Self)], 0);
      Report ("not-taken-moved",
              Result.Tag.label = REPLY_OK and then Msg.words (0) = 1
              and then Result.Sent_Taken and then not Current (Self), OK);
      Report ("not-taken-back", Take_Self_Back (Server), OK);
      --  Its deadline passed while the server held the call (saved, never
      --  answered); the late answer is refused.
      Msg := Request (OP_HANDLES_SILENT);
      Result := IPC.Call_With
        (Server, Msg, Deadline_After (SILENT_MS), [IPC.Moved (Self)], 0);
      Report ("deadline-moved",
              Result.Tag.label = REPLY_TIMEOUT and then Result.Sent_Taken
              and then not Current (Self), OK);
      Msg := Request (OP_HANDLES_SILENT_END);
      Result := IPC.Call_With (Server, Msg, Deadline_After (CALL_MS), [], 0);
      Report ("deadline-late-refused",
              Result.Tag.label = REPLY_OK and then Msg.words (0) = 0, OK);
      Report ("deadline-back", Take_Self_Back (Server), OK);
      --  Answered through a saved reply, without a take.
      Msg := Request (OP_HANDLES_SAVED);
      Result := IPC.Call_With (Server, Msg, Deadline_After (CALL_MS), [IPC.Moved (Self)], 0);
      Report ("saved-reply-moved",
              Result.Tag.label = REPLY_OK and then Msg.words (0) = 1
              and then Result.Sent_Taken and then not Current (Self), OK);
      Report ("saved-reply-back", Take_Self_Back (Server), OK);
      --  A call that never meets its receiver keeps its handles: refused by
      --  a receive that takes none, or its deadline while it waited.
      Msg := Request (OP_HANDLES_CAPACITY, 0);
      Result := IPC.Call_With (Server, Msg, Deadline_After (CALL_MS), [], 0);
      Report ("capacity-none", Result.Tag.label = REPLY_OK, OK);
      Msg := Request (OP_HANDLES_KEEP, 1);
      Result := IPC.Call_With (Server, Msg, Deadline_After (CALL_MS), [IPC.Moved (Self)], 0);
      Report ("receive-refuses-kept",
              Result.Tag = NULL_TAG and then not Result.Answered
              and then Result.Received.Why = ABI.Not_Accepted
              and then not Result.Sent_Taken and then Current (Self), OK);
      Msg := Request (OP_HANDLES_CAPACITY, IPC.Max_Message_Handles);
      Result := IPC.Call_With (Server, Msg, Deadline_After (CALL_MS), [], 0);
      Report ("capacity-all", Result.Tag.label = REPLY_OK, OK);
      Msg := Request (OP_HANDLES_PAUSE, PAUSE_MS);
      Result := IPC.Call_With (Server, Msg, Deadline_After (CALL_MS), [], 0);
      Report ("pause", Result.Tag.label = REPLY_OK, OK);
      Msg := Request (OP_HANDLES_KEEP, 1);
      Result := IPC.Call_With
        (Server, Msg, Deadline_After (PAUSED_CALL_MS), [IPC.Moved (Self)], 0);
      Report ("waiting-deadline-kept",
              Result.Tag.label = REPLY_TIMEOUT and then not Result.Sent_Taken
              and then Current (Self), OK);
      --  Refused before the meeting (no such endpoint): still here, usable
      --  (Self is the same handle word throughout).
      Msg := Request (OP_HANDLES_KEEP, 1);
      Result := IPC.Call_With
        (CuBit.Handles.No_Endpoint, Msg, Deadline_After (CALL_MS), [IPC.Moved (Self)], 0);
      Report ("refused-kept",
              Result.Tag = NULL_TAG and then not Result.Answered
              and then not Result.Sent_Taken and then Current (Self), OK);

      --  Review MC-3: taken, then answered with label 0 (tag NULL_TAG):
      --  answered and taken all the same.
      Msg := Request (OP_HANDLES_TAKE_ZERO);
      Result := IPC.Call_With (Server, Msg, Deadline_After (CALL_MS), [IPC.Moved (Self)], 0);
      Report ("zero-label-answered",
              Result.Tag = NULL_TAG and then Result.Answered and then Result.Sent_Taken
              and then not Current (Self), OK);
      Report ("zero-label-back", Take_Self_Back (Server), OK);

      --  Review MC-4: the take is refused (room for none), the call
      --  answered without one: S2, the handle went at the meeting and the
      --  server kept it; it comes back.
      Msg := Request (OP_HANDLES_REFUSE_TAKE);
      Result := IPC.Call_With (Server, Msg, Deadline_After (CALL_MS), [IPC.Moved (Self)], 0);
      Report ("refused-take-moved",
              Result.Tag.label = REPLY_OK and then Result.Answered
              and then Msg.words (0) = 0
              and then Msg.words (1) = ABI.Refusal_Word (ABI.Not_Accepted)
              and then Result.Sent_Taken and then not Current (Self), OK);
      Report ("refused-take-back", Take_Self_Back (Server), OK);

      --  Review HC-2: the server's registration notification is bound to
      --  it (REGISTER_DRIVER): its reply moving it is refused, and it stays.
      Msg := Request (OP_HANDLES_BOUND);
      Result := IPC.Call_With (Server, Msg, Deadline_After (CALL_MS), [], 1);
      Report ("bound-refused",
              Result.Tag.label = REPLY_OK and then Result.Received.Count = 0
              and then Msg.words (0) = ABI.Refusal_Word (ABI.Bound_To_Holder)
              and then Msg.words (1) = 1 and then Msg.words (2) = 1, OK);

      --  Review HC-1: an undelivered reply moves nothing.
      Async_Exit_Rounds (Server, OK);
   end Run;
end Handle_Transfer_Tests;
