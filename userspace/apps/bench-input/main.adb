with CuBit.Console_Route;
with CuBit.Process_Calls;
with CuBit.Waits;
with Interfaces; use Interfaces;
with System;
with System.Storage_Elements;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Channel_Protocol;
with CuBit.Channels;
with CuBit.Handles;
with CuBit.Handles.Services;
with CuBit.Input;
with CuBit.Input_Rings;
with CuBit.Desktop_Protocol; use CuBit.Desktop_Protocol;
with CuBit.Desktop_Messages; use CuBit.Desktop_Messages;
with CuBit.Benchmark_Clock;
with CuBit.Timing_Histograms;
with Startup;
with CuBit.Handles.Tracing;
with CuBit.Handles.Devices;
with CuBit.Monotonic;

--  Closed-loop diagnostic, NOT an interrupt-to-app or open-loop SLA test.
--  The same process publishes a normalized key through an input source ring
--  and receives the focused surface event through the production desktop
--  protocol. No timing fields or test bypasses are added to either protocol.
procedure Main is
   package Clock renames CuBit.Benchmark_Clock;
   package Timing renames CuBit.Timing_Histograms;
   package Input renames CuBit.Input;
   package IR renames CuBit.Input_Rings;
   Consumer : Process_ID := No_Process;
   Desktop_Input : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
   Input_Channel : CuBit.Channels.Channel;
   Input_Ring    : IR.Channels.Producer;
   function Address_Of (Base : Unsigned_64) return System.Address is
     (System.Storage_Elements.To_Address (System.Storage_Elements.Integer_Address (Base)));
   Surface : Live_Surface_Name := 1;
   Serial, Sequence, Rate, Ignored : Unsigned_64 := 0;
   Passed : Boolean := True;
   Trace_Active : Boolean := False;
   --  The urgency reservation (manifest "urgency"), and whether it holds.
   Urgency_Budget_Us : constant := 1_500;
   Urgency_Period_Us : constant := 10_000;
   Urgent : Boolean := False;
   Trace_Frozen : Boolean := False;
   package Tracing renames CuBit.Handles.Tracing;
   --  One timeline operation on the kernel trace object (LATENCY_TRACE
   --  kernels); its answer is not needed (Trace_Active said it works).
   procedure Timeline (Operation : Tracing.ABI.Operation) is
      Ignore : constant Tracing.Outcome := Tracing.Perform (Startup.Trace, Operation);
   begin
      null;
   end Timeline;
   type Tail_Sample is record
      Started, Published, Finished : Unsigned_64 := 0;
   end record;
   type Scenario is (Continuous, Paced, Repainting);
   Sample_Count : constant := 2_048;
   -- The freestanding runtime discards enumeration image names.
   function Name (Mode : Scenario) return String is
     (case Mode is
         when Continuous => "CONTINUOUS",
         when Paced => "PACED",
         when Repainting => "REPAINTING");

   procedure Fail (Reason : String) is
   begin
      Passed := False;
      debugPrint ("BENCH: FAIL input " & Reason & ASCII.LF);
   end Fail;

   function Send (Wire : Wire_Message) return Wire_Message is
      Msg : Message := From_Wire (Wire);
   begin
      Msg.tag := capCall (Startup.Desktop, Msg, CuBit.Messages.Wait_Forever);
      return To_Wire (Msg);
   end Send;

   procedure Run (Mode : Scenario) is
      Samples : Timing.Histogram;
      Publication, Reception : Timing.Histogram;
      Misses : Natural := 0;
      Started, Published, Finished, Deadline : Unsigned_64;
      Report : Input.Source_Report := Input.NULL_SOURCE_REPORT;
      Request : Message;
      Response : Wire_Message;
      Event : Input_Result;
      Expected : Input_Event_Kind;
      Tail : array (1 .. 32) of Tail_Sample;
      Tail_Count : Natural range 0 .. Tail'Length := 0;
   begin
      for I in 1 .. Sample_Count loop
         if Mode = Paced then
            Ignored := CuBit.Waits.Sleep_For (1);
         elsif Mode = Repainting then
            -- Force ordinary surface damage while the compositor is receiving
            -- input. Completion of this request is not a scanout fence.
            Response := Send (Encode_Present ((Surface, (0, 0, 320, 200))));
            if Decode_Status (Response, Present_Surface) /= Success then
               Fail ("repaint"); return;
            end if;
         end if;
         Sequence := Input.Next_Sequence (Sequence);
         Expected := (if I mod 2 = 1 then Key_Pressed else Key_Released);
         Report.sequence := Sequence;
         Report.generation := 1;
         Report.device := Input.KEYBOARD;
         Report.delivery := Input.ORDERED_TRANSITION;
         -- Non-extended Set-1 0x48 (Keypad 8 -> USB HID Keyboard/Keypad 0x0060):
         -- no additional text event or desktop modifier shortcut.
         Report.payload := (if Expected = Key_Pressed then 16#48# else 16#C8#);
         Request := Input.Encode (Report);
         Deadline := CuBit.Monotonic.Milliseconds + 1_000;
         Started := Clock.Read_Counter;
         declare
            Words : constant Input.Report_Words :=
              (Sequence => Request.words (0), Header => Request.words (1),
               Payload  => Request.words (2), Snapshot => Request.words (3));
            Pushed, Need_Ring : Boolean := False;
            Sig_Res : CuBit.Channels.Signal_Result;
         begin
            IR.Channels.Push (Input_Ring, Words, Pushed, Need_Ring);
            if not Pushed then
               Fail ("publication rejected"); return;
            end if;
            if Need_Ring then
               CuBit.Channels.Signal (Input_Channel, Sync => False, Result => Sig_Res, Urgent => True);
            end if;
         end;
         Published := Clock.Read_Counter;
         Response := Send (Encode_Input_Request
           ((Wait_Input, Surface, Serial, Deadline)));
         Finished := Clock.Read_Counter;
         Event := Decode_Input_Result (Response, Wait_Input);
         if Event.Status /= Success then
            Fail ("input response"); return;
         elsif Event.Value.Kind /= Expected or else
           Event.Value.Payload0 /=
             Encode_Key_Payload ((Usage => (16#0060#, HID_Page_Keyboard), Reserved => 0)) or else
           Event.Value.Serial /= Serial + 1 or else Event.Value.More_Pending
         then
            Fail ("timeout/loss/duplicate/unexpected event"); return;
         elsif Published < Started or else Finished < Published then
            Fail ("counter backwards"); return;
         end if;
         Serial := Event.Value.Serial;
         Timing.Add (Samples, Finished - Started);
         Timing.Add (Publication, Published - Started);
         Timing.Add (Reception, Finished - Published);
         -- Exact threshold count: histogram buckets are upper bounds and may
         -- straddle 1 ms. Equality misses the strictly-less-than target.
         if Finished - Started >= Rate then
            Misses := Misses + 1;
            if Tail_Count < Tail'Length then
               Tail_Count := Tail_Count + 1;
               Tail(Tail_Count) := (Started, Published, Finished);
            end if;
            if Trace_Active and then not Trace_Frozen and then
              Finished - Started >= 4 * Rate
            then
               -- Freeze in memory, with no serial output in the measurement.
               Timeline (Tracing.ABI.Freeze_Local);
               Trace_Frozen := True;
            end if;
         end if;
      end loop;
      Clock.Report ("input-" & Name (Mode), Samples);
      Clock.Report ("input-publish-call-" & Name (Mode), Publication);
      Clock.Report ("input-receive-call-" & Name (Mode), Reception);
      debugPrint ("INPUT-BENCH: scenario=" & Name (Mode) &
        " delivered=" & Sample_Count'Image & " misses_1ms=" & Misses'Image &
        " failures=0" & ASCII.LF);
      for I in 1 .. Tail_Count loop
         debugPrint ("INPUT-TAIL: scenario=" & Name(Mode) &
           " started=" & Tail(I).Started'Image &
           " published=" & Tail(I).Published'Image &
           " finished=" & Tail(I).Finished'Image & ASCII.LF);
      end loop;
   end Run;

   procedure Exercise is
      Created : Creation_Result;
      Response : Wire_Message;
      Event : Input_Result;
   begin
      for Attempt in 1 .. 200 loop
         Consumer := Registered_Driver (DRIVER_KEYBOARD);
         exit when Consumer /= No_Process and then Consumer =
           Registered_Driver (DRIVER_DESKTOP);
         Ignored := CuBit.Waits.Sleep_For (10);
      end loop;
      if Consumer = No_Process or else Consumer /=
        Registered_Driver (DRIVER_DESKTOP)
      then Fail ("desktop unavailable"); return; end if;
      declare
         use type CuBit.Channels.Introduction_Result, CuBit.Channels.Open_Result;
         Introduced : CuBit.Channels.Introduction_Result;
         Opened     : CuBit.Channels.Open_Result;
         Refusal    : CuBit.Channel_Protocol.Open_Refusal;
      begin
         CuBit.Channels.Introduce
           (CuBit.Handles.Services.Process_Manager.Handle (Startup.Procmgr),
            IR.Contract, Desktop_Input, Introduced, Refusal,
            Deadline => Deadline_After (5_000));
         if Introduced /= CuBit.Channels.Introduced then
            Fail ("input introduction"); return;
         end if;
         CuBit.Channels.Open
           (Desktop_Input, IR.Contract, CuBit.Channels.Producing, Input_Channel, Opened, Refusal,
            Deadline => Deadline_After (5_000));
         if Opened /= CuBit.Channels.Opened then
            Fail ("input ring open"); return;
         end if;
         IR.Channels.Attach_Producer
           (Input_Ring, Address_Of (Input_Channel.Own_Base), Address_Of (Input_Channel.Peer_Base));
      end;
      Created := Decode_Creation_Result
        (Send (Encode_Create ((320, 200, Window_Surface, Desktop_Sized))));
      if Created.Status /= Success then Fail ("create"); return; end if;
      Surface := Created.Surface;
      -- Drain startup/configure events before accepting a strictly contiguous
      -- sequence of measured key transitions. Subsequent changes fail.
      loop
         Event := Decode_Input_Result (Send (Encode_Input_Request
           ((Poll_Input, Surface, Serial))), Poll_Input);
         if Event.Status /= Success then Fail ("startup input"); return; end if;
         exit when Event.Value.Kind = No_Input;
         Serial := Event.Value.Serial;
      end loop;
      --  The input source's urgency (SCHED-001), as an input driver holds:
      --  each key it publishes lends Desktop an urgent turn.
      if Startup.Urgency.Present then
         Urgent := CuBit.Handles.Devices.Reserve_Interactive
           (Period_Us => Urgency_Period_Us, Budget_Us => Urgency_Budget_Us,
            Authority => Startup.Urgency.Value) /= Unsigned_64'Last;
      end if;
      Clock.Calibrate (Rate);
      if Rate = 0 then Fail ("uncalibrated clock"); return; end if;
      debugPrint ("INPUT-BENCH: START boundary=publication-to-app closed_loop=1 urgency=" &
        (if Urgent then "1" else "0") & ASCII.LF);
      --  Done only on LATENCY_TRACE kernels (else Not_In_This_Kernel).
      Trace_Active := Tracing.Done
        (Tracing.Perform (Startup.Trace, Tracing.ABI.Start_Local));
      for Mode in Scenario loop
         Run (Mode);
         exit when not Passed;
      end loop;
      if Trace_Active then
         Timeline (Tracing.ABI.Freeze_Local);
         Timeline (Tracing.ABI.Dump_Local);
      end if;
      if Passed then
         debugPrint ("INPUT-BENCH: COMPLETE" & ASCII.LF);
         debugPrint ("BENCH: PASS input integrity" & ASCII.LF);
      end if;
      Response := Send (Encode_Destroy ((Surface => Surface)));
      if Decode_Status (Response, Destroy_Surface) /= Success then
         Fail ("destroy");
      end if;
   end Exercise;
begin
   --  ABI-002: debug text into its logstore ring, never the kernel console.
   CuBit.Console_Route.Route_Named ("logstore");
   Exercise;
   CuBit.Process_Calls.Exit_Process ((if Passed then CuBit.Process_Calls.Success else CuBit.Process_Calls.Failure));
end Main;
