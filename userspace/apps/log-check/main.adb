--  The log-authority guest test (tests/headless, log-authority): typed
--  logging's authority and its publisher rings (docs/logstore-architecture.md,
--  step 1; backlog LOG-001). Started trusted, it is an observer as well as a
--  publisher; it then launches itself (OP_LAUNCH, with the one argument
--  "launched", through its Launch badge). The child holds what the user
--  session approves for it, observation included (CAP-012, docs/authority-
--  model.md 7.5), and runs the publisher's checks: a forged observer tag on its
--  publisher endpoint, a burst, a disconnect and its collector's death.
with CuBit.Console_Route;
with CuBit.Process_Calls;
with CuBit.Waits;
with Interfaces; use Interfaces;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Log_Protocol;
with CuBit.Log_Records;
with CuBit.Log_Records.Texts;
with CuBit.Logging;
with CuBit.Channel_Contracts;
with CuBit.Channel_Protocol;
with CuBit.Kernel_ABI;
with CuBit.Log_Publish_Rings;
with CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Handles.Services;
with CuBit.Launch_Arguments;
with CuBit.Launching;
with Ada.Command_Line;
with Startup;
with CuBit.Monotonic;

procedure Main is
   package P renames CuBit.Log_Protocol;
   package L renames CuBit.Log_Records;
   use type P.Status;
   --  Records published in the delivery check, all read back in order.
   Delivered : constant := 19;
   --  A burst well past logstore's per-pool budget (Log_Budgets.Burst,
   --  2048): logstore sheds the excess and says so.
   Burst_Records : constant := 3_000;
   Reader : CuBit.Logging.Reader := CuBit.Logging.Bound_To (Startup.Log_Observer);
   Writer : CuBit.Logging.Publisher := CuBit.Logging.Bound_To (Startup.Logstore);
   --  Logstore as publisher, and as observer (absent for the ordinary
   --  child: only trusted startup is granted it).
   Logstore : constant CuBit.Handles.Endpoint :=
     CuBit.Handles.Services.Logstore.Handle (Startup.Logstore);
   Observer : constant CuBit.Handles.Endpoint :=
     (if Startup.Log_Observer.Present
      then CuBit.Handles.Services.Log_Observer.Handle (Startup.Log_Observer.Value)
      else CuBit.Handles.No_Endpoint);
   Value : P.Event;
   Result : P.Status;
   Lost, Ignore : Unsigned_64;
   Msg : Message;
   Tag : MessageTag;
   Submitted, Drained : Boolean;
   Never_Issued_Handle : constant Unsigned_64 := 16#DEAD_0000#;
   --  The one argument the trusted instance launches its child with.
   Launched_Argument : constant String := "launched";
   Saw_Clock : Boolean := False;

   procedure Check (Condition : Boolean; Name : String) is
      Ignore_Sleep : Unsigned_64;
      Warn_Rec : constant L.Decoded := L.Make ("TEST: FAIL log-authority: " & Name, L.Warning);
      Warn_Sent : Boolean;
      pragma Unreferenced (Ignore_Sleep);
      pragma Warnings (Off, Warn_Sent);
   begin
      if not Condition then
         if Warn_Rec.Success then
            CuBit.Logging.Emit (Writer, Warn_Rec.Value, Warn_Sent);
            CuBit.Logging.Flush (Writer, Warn_Sent);
         end if;
         debugPrint ("TEST: FAIL log-authority: " & Name & ASCII.LF);
         CuBit.Console_Route.Flush;
         Ignore_Sleep := CuBit.Waits.Sleep_For (100);
         CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Failure);
      end if;
   end Check;

   function Request (Op : P.Operation) return Message is
      Item : Message := NULL_MESSAGE;
   begin
      Item.tag := (label => P.Operation'Enum_Rep (Op), length => 4,
                   protocol => 0, ipc => <>, reserved => 0);
      return Item;
   end Request;

   package CP renames CuBit.Channel_Protocol;

   --  A raw request to open a publishing log channel, with Grant (wire form)
   --  as the publisher's data region.
   function Open_Publishing (Grant : Unsigned_64) return Message is
      Words : constant CuBit.Channel_Contracts.Words :=
        CuBit.Channel_Contracts.Encode (CuBit.Log_Publish_Rings.CONTRACT);
      Item : Message := NULL_MESSAGE;
   begin
      Item.tag := (label => CP.OP_OPEN_PRODUCING, length => CP.Open_Words,
                   protocol => 0, ipc => <>, reserved => 0);
      Item.words := [Words (0), Words (1), Words (2), Grant];
      return Item;
   end Open_Publishing;

   --  One record into the channel: no IPC after the first (the open), no
   --  waiting.
   procedure Publish_Record (Text : String := "native log check") is
      Record_Value : constant L.Decoded := L.Make (Text);
   begin
      Check (Record_Value.Success, "make record");
      CuBit.Logging.Emit (Writer, Record_Value.Value, Submitted);
      Check (Submitted, "record written into the ring");
   end Publish_Record;

   --  Far more records than the budget admits, as fast as possible: the
   --  publisher never waits, and what logstore cannot keep is shed and
   --  counted, never refused back.
   procedure Check_Burst is
      Record_Value : constant L.Decoded := L.Make ("burst check");
      Start : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Written : Natural := 0;
   begin
      for I in 1 .. Burst_Records loop
         CuBit.Logging.Emit (Writer, Record_Value.Value, Submitted);
         if Submitted then
            Written := Written + 1;
         end if;
      end loop;
      debugPrint ("log-check: burst of" & Natural'Image (Burst_Records) & " records in" &
                  Unsigned_64'Image (CuBit.Monotonic.Milliseconds - Start) & " ms, ring shed" &
                  Unsigned_64'Image (CuBit.Logging.Dropped (Writer)) & ASCII.LF);
      Check (Written + Natural (CuBit.Logging.Dropped (Writer)) = Burst_Records,
             "every burst record written or counted");
      CuBit.Logging.Flush (Writer, Drained, Wait_Ms => 2_000);
      Check (Drained, "logstore drains the ring");
      debugPrint ("TEST: PASS log-burst" & ASCII.LF);
   end Check_Burst;

   procedure Check_Disconnect is
      Logger : CuBit.Logging.Publisher := CuBit.Logging.Bound_To (Startup.Logstore);
      Fresh : CuBit.Logging.Publisher := CuBit.Logging.Bound_To (Startup.Logstore);
      Record_Value : constant L.Decoded := L.Make ("disconnect check");
      Done : Boolean;
      Deadline : constant Unsigned_64 := CuBit.Monotonic.Milliseconds + 2000;
   begin
      CuBit.Logging.Disconnect (Fresh, Done);
      Check (Done, "unused publisher disconnects immediately");
      CuBit.Logging.Emit (Fresh, Record_Value.Value, Submitted);
      Check (not Submitted, "disconnected publisher cannot reconnect");
      CuBit.Logging.Emit (Logger, Record_Value.Value, Submitted);
      Check (Submitted, "disconnect fixture written");
      loop
         --  logstore drains and returns the ring (Detach); then the grant
         --  retires.
         CuBit.Logging.Disconnect (Logger, Done);
         exit when Done;
         Check (CuBit.Monotonic.Milliseconds < Deadline, "disconnect timeout");
         Ignore := CuBit.Waits.Sleep_For (1);
      end loop;
      CuBit.Logging.Emit (Logger, Record_Value.Value, Submitted);
      Check (not Submitted, "disconnect stops new publication");
      CuBit.Logging.Disconnect (Logger, Done);
      Check (Done, "disconnect idempotent");
      debugPrint ("TEST: PASS log-disconnect" & ASCII.LF);
   end Check_Disconnect;

   --  The ipc-test entry is log-retire (the fault fixture): it maps the
   --  ring region and exits without answering Attach.
   procedure Check_Collector_Death is
      --  log-retire stands in for logstore here, deliberately.
      Retiring : constant CuBit.Handles.Services.Logstore.Endpoint :=
        CuBit.Handles.Services.Logstore.Granted (Startup.Ipc_Test);
      Logger : CuBit.Logging.Publisher := CuBit.Logging.Bound_To (Retiring);
      Stale : CuBit.Logging.Publisher := CuBit.Logging.Bound_To (Retiring);
      Record_Value : constant L.Decoded := L.Make ("collector death check");
      Done : Boolean;
      Deadline : constant Unsigned_64 := CuBit.Monotonic.Milliseconds + 2000;
   begin
      CuBit.Logging.Emit (Logger, Record_Value.Value, Submitted);
      Check (not Submitted and then CuBit.Logging.Dropped (Logger) = 1,
             "a collector dying in Attach costs one counted record, no wait");
      --  Its mapping retires with it; then the grant does.
      loop
         CuBit.Logging.Disconnect (Logger, Done);
         exit when Done;
         Check (CuBit.Monotonic.Milliseconds < Deadline, "retirement timeout");
         Ignore := CuBit.Waits.Sleep_For (1);
      end loop;
      CuBit.Logging.Emit (Stale, Record_Value.Value, Submitted);
      Check (not Submitted, "dead endpoint cannot take a new ring");
      CuBit.Logging.Disconnect (Stale, Done);
      Check (Done, "failed fresh binding has no grant to retire");
      debugPrint ("TEST: PASS log-collector-death" & ASCII.LF);
   end Check_Collector_Death;
begin
   --  ABI-002: debug text into its logstore ring, never the kernel console.
   CuBit.Console_Route.Route_Named ("logstore");
   --  The launched child (its argument says so): the publisher's checks.
   if Ada.Command_Line.Argument_Count = 1
     and then Ada.Command_Line.Argument (1) = Launched_Argument
   then
      Check (CuBit.Handles.Valid (Observer),
             "a launched child holds the observation its session approves");
      Msg := Request (P.Subscribe);
      Msg.authorityTag := P.Observer_Authority_Tag;
      Tag := capCall (Logstore, Msg, CuBit.Messages.Wait_Forever);
      Check (Tag.label = P.Status'Enum_Rep (P.Denied) and then
             Msg.words = [0, 0, 0, 0], "forged observer tag denied");
      Publish_Record;
      Check_Burst;
      Check_Disconnect;
      Check_Collector_Death;
      debugPrint ("TEST: PASS log-launched" & ASCII.LF);
      return;
   end if;
   CuBit.Logging.Subscribe (Reader, Result);
   Check (Result = P.OK, "trusted startup observes");

   declare
      Wait_Deadline : constant Unsigned_64 := CuBit.Monotonic.Milliseconds + 500;
   begin
      loop
         CuBit.Logging.Read_Next (Reader, Value, Lost, Result);
         if Result = P.Empty then
            exit when Saw_Clock or else CuBit.Monotonic.Milliseconds >= Wait_Deadline;
            Ignore := CuBit.Waits.Sleep_For (5);
         else
            Check (Result = P.OK, "initial retained records");
            if L.Texts.Text (Value.Data) = "clock: service ready" then
               Saw_Clock := Value.Source =
                 To_Word (Registered_Driver (DRIVER_CLOCK)) and then
                 P.Is_Publisher (Value.Publication_Tag);
            end if;
         end if;
      end loop;
   end;
   Check (Saw_Clock, "native clock emitted authenticated diagnostics");

   Msg := Request (P.Subscribe);
   Msg.authorityTag := P.Observer_Authority_Tag;
   Tag := capCall (Logstore, Msg, CuBit.Messages.Wait_Forever);
   Check (Tag.label = P.Status'Enum_Rep (P.Denied) and then
          Msg.words = [0, 0, 0, 0], "publisher cannot observe with forged tag");
   Msg := Open_Publishing (0);
   Tag := capCall (Observer, Msg, CuBit.Messages.Wait_Forever);
   Check (Tag.label = CuBit.Kernel_ABI.Reply_Error, "observer cannot publish");
   --  Subscribing again renews the lease and keeps the stream.
   CuBit.Logging.Subscribe (Reader, Result);
   Check (Result = P.OK, "idempotent subscribe");

   --  A region that is not the channel's: refused before it is used.
   declare
      package HIPC renames CuBit.Handles.IPC;
      package MO renames CuBit.Handles.Memory_Objects;
      use type MO.ABI.Outcome;
      Small : MO.Memory;
      Res : HIPC.Call_Result;
      Closed_OK : Boolean;
   begin
      Check (MO.Create (MO.Own_Process, 1, True, Small, Grant => True) = MO.ABI.Done,
             "malformed-input memory object created");
      Msg := Open_Publishing (0);
      Res := HIPC.Call_With
        (Logstore, Msg, CuBit.Messages.Wait_Forever,
         [1 => HIPC.Copied (MO.Copy (Small, CuBit.Handles.Read_Only))], Capacity => 2);
      Check (Res.Answered and then Res.Tag.label = CuBit.Kernel_ABI.Reply_Error
             and then Msg.words (0) = CP.Open_Refusal'Enum_Rep (CP.Bad_Grant),
             "a one-page region is not the channel's ring");
      Msg := Open_Publishing (0);
      Tag := capCall (Logstore, Msg, CuBit.Messages.Wait_Forever);
      Check (Tag.label = CuBit.Kernel_ABI.Reply_Error
             and then Msg.words (0) = CP.Open_Refusal'Enum_Rep (CP.Bad_Grant),
             "missing memory handle rejected");
      Closed_OK := MO.Close (Small);
      Check (Closed_OK, "malformed-input memory object closed");
   end;

   Msg := Request (P.Subscribe);
   Msg.tag.length := 3;
   Tag := capCall (Observer, Msg, CuBit.Messages.Wait_Forever);
   Check (Tag.label = P.Status'Enum_Rep (P.Invalid_Request),
          "malformed IPC header rejected");
   Msg := Request (P.Subscribe);
   Msg.tag.label := 16#0800#;
   Tag := capCall (Observer, Msg, CuBit.Messages.Wait_Forever);
   Check (Tag.label = P.Status'Enum_Rep (P.Denied), "retired query rejected");

   --  Every record arrives, in order, from this publisher, with no gap.
   for I in 1 .. Delivered loop
      Publish_Record;
   end loop;
   CuBit.Logging.Flush (Writer, Drained);
   Check (Drained, "logstore took the records");
   for I in 1 .. Delivered loop
      CuBit.Logging.Read_Next (Reader, Value, Lost, Result);
      Check (Result = P.OK and then
             Value.Source = Own_Process_Word and then
             P.Is_Publisher (Value.Publication_Tag) and then
             L.Texts.Text (Value.Data) = "native log check",
             "source identity and typed payload");
   end loop;
   CuBit.Logging.Read_Next (Reader, Value, Lost, Result);
   Check (Result = P.Empty, "bounded queue drained");
   CuBit.Logging.Close (Reader, Result);
   Check (Result = P.OK, "close reader");
   --  A handle logstore never issued (or no longer holds) names nothing.
   Msg := Request (P.Close);
   Msg.words (0) := Never_Issued_Handle;
   Tag := capCall (Observer, Msg, CuBit.Messages.Wait_Forever);
   Check (Tag.label = P.Status'Enum_Rep (P.Denied), "stale handle rejected");

   --  Launch the same executable, as a program launches another
   --  (OP_LAUNCH), not through startup.
   declare
      package LA renames CuBit.Launch_Arguments;
      Arguments : LA.Builder;
      Length : LA.Present_Length;
      Added, Finished : Boolean;
      Started : CuBit.Launching.Child;
      Outcome : CuBit.Launching.Launch_Result;
      Failure : LA.Launch_Failure;
      use type CuBit.Launching.Launch_Result;
   begin
      LA.Start (Arguments);
      LA.Add_Argument (Arguments, "log-check.app", Added);
      Check (Added, "child program name added");
      LA.Add_Argument (Arguments, Launched_Argument, Added);
      LA.Finish (Arguments, Length, Finished);
      Check (Added and then Finished, "child launch block built");
      CuBit.Launching.Launch
        (CuBit.Launching.Using (Startup.Process_Manager), "log-check.app",
         Arguments.Data (1 .. Length), [], Started, Outcome, Failure);
      Check (Outcome = CuBit.Launching.Launched, "launched child started");
   end;
   debugPrint ("TEST: PASS log-authority" & ASCII.LF);
end Main;
