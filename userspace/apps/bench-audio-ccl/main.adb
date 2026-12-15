------------------------------------------------------------------------------
--  CuBit Real-Time Multi-Process CCL Audio Patchbay Benchmark
--  (bench-audio-ccl.app)
--
--  Proves end-to-end LIVE on CuBit OS:
--    1. Launches 3 zero-authority isolated VST processes:
--         vst-osc.app, vst-filter.app, vst-fx.app
--    2. Discovers all 4 endpoints via live CCL.IPC DESCRIBE (including
--       live mixer.svc!) and validates 256-bit FIPS SHA-256 AudioBlock_48k
--       schemas locally via SPARKTLSCrypto.
--    3. Executes real CCL |> pipeline expressions that perform zero-snooping
--       peer-to-peer CAP_MEMORY Slot_Ring negotiation straight into mixer.svc:
--         Phase 1 (0..2s): (osc.out) |> filter.in |> fx.in |> mixer.in
--         Phase 2 (2..4s): (osc.out) |> fx.in |> filter.in |> mixer.in (live swap!)
--         Phase 3 (4..6s): (osc.out) |> filter.in |> mixer.in          (live bypass!)
--         Phase 4 (6..8s): (osc.out) |> mixer.in                       (live direct!)
--    4. Calls live parameter Operations (osc.set-wave, osc.set-note,
--       filter.set-cutoff, fx.set-delay, mixer.latency) mid-stream.
--    5. Reports TIMING: ccl-audio-rewire-swap + triggers mixer.svc's
--       TIMING: ccl-audio-e2e-pipeline & check-audio-periods.py!
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CCL.Catalog;
with CCL.Evaluation;
with CCL.Host_Values;
with CCL.Interactive;
with CCL.IPC;
with CCL.IPC.Client;
with CCL.IPC.Patchbay;
with CCL.IPC.Wire;
with CCL.Language;
with CuBit.Benchmark_Clock;
with CuBit.Console_Route;
with CuBit.Failures;
with CuBit.Handles;
with CuBit.Launching;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Monotonic;
with CuBit.Protocols;
with CuBit.Timing_Histograms;
with CuBit.Waits;
with Startup;
with VST_Introducer;

procedure Main is
   package Clock  renames CuBit.Benchmark_Clock;
   package Timing renames CuBit.Timing_Histograms;
   use type CCL.IPC.Client.Attach_Status;
   use type CCL.Language.Interpretation_Status;
   use type CuBit.Launching.Launch_Result;

   REPLY_OK : constant Unsigned_32 := 16#F000#;

   type Endpoint_Array is array (CCL.IPC.Client.Endpoint_Slot) of CuBit.Handles.Endpoint;

   type Bench_Context is record
      Registry   : CCL.IPC.Client.Registry;
      Endpoints  : Endpoint_Array := [others => CuBit.Handles.No_Endpoint];
      Loan       : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
      Next_Gen   : Unsigned_64 := 1;
      Rewire_Log : Timing.Histogram := Timing.Empty;
   end record;

   procedure Round_Trip
     (Ctx     : in out Bench_Context;
      Target  : CuBit.Handles.Endpoint;
      Request : CCL.IPC.Wire.Request_Envelope;
      Reply   : out CCL.IPC.Wire.Reply_Envelope)
   is
      Loan_Ok : Boolean := True;
      Call_Ok : Boolean := False;
      Msg     : Message := NULL_MESSAGE;
      Rep_Msg : Message;
      Now_Ms  : Unsigned_64;
   begin
      Reply := CCL.IPC.Wire.Failed_Reply
        (CuBit.Failures.Failed (CuBit.Failures.Unavailable, "ipc target unavailable"));
      if not CuBit.Handles.Valid (Target) then
         return;
      end if;
      if not CuBit.Memory_Loans.Ready (Ctx.Loan) then
         CuBit.Memory_Loans.Create_Mapped (CCL.IPC.Wire.Loan_Pages, Ctx.Loan, Loan_Ok);
      end if;
      if not Loan_Ok then
         return;
      end if;
      declare
         Req_Overlay : CCL.IPC.Wire.Request_Envelope with Import, Address => Ctx.Loan.Base;
      begin
         Req_Overlay := Request;
      end;
      Msg.tag :=
        (label => CuBit.Protocols.CCL_IPC_LABEL, length => 1,
         protocol => 0, ipc => <>, reserved => 0);
      Msg.words (0) := CuBit.Protocols.CCL_IPC_VERSION;
      Now_Ms := CuBit.Monotonic.Milliseconds;
      CuBit.Memory_Loans.Call_Lending
        (Target   => Target,
         Item     => Ctx.Loan,
         Writable => True,
         Request  => Msg,
         Reply    => Rep_Msg,
         OK       => Call_Ok,
         Deadline => (if Now_Ms <= Unsigned_64'Last - 5_000
                      then Now_Ms + 5_000 else Unsigned_64'Last));
      CuBit.Memory_Loans.Revoke_Peers (Ctx.Loan);
      if not Call_Ok or else Rep_Msg.tag.label /= REPLY_OK then
         return;
      end if;
      declare
         Rep_Overlay : CCL.IPC.Wire.Reply_Envelope with Import, Address => Ctx.Loan.Base;
      begin
         Reply := Rep_Overlay;
      end;
   end Round_Trip;

   procedure Invoke_Slot
     (Ctx     : in out Bench_Context;
      Slot    : CCL.IPC.Client.Endpoint_Slot;
      Request : CCL.IPC.Wire.Request_Envelope;
      Reply   : out CCL.IPC.Wire.Reply_Envelope)
   is
   begin
      Round_Trip (Ctx, Ctx.Endpoints (Slot), Request, Reply);
   end Invoke_Slot;

   procedure Splice_Slot
     (Ctx       : in out Bench_Context;
      From_Slot : CCL.IPC.Client.Endpoint_Slot;
      From_Port : CCL.IPC.Port_Index;
      To_Slot   : CCL.IPC.Client.Endpoint_Slot;
      To_Port   : CCL.IPC.Port_Index;
      Plan      : CCL.IPC.Patchbay.Ring_Wiring_Plan;
      OK        : out Boolean;
      Detail    : out CCL.Host_Values.Text)
   is
      pragma Unreferenced (Plan);
      Gen    : constant Unsigned_64 := Ctx.Next_Gen;
      T0, T1 : Unsigned_64;
      Copied : Boolean;
   begin
      Ctx.Next_Gen := Ctx.Next_Gen + 1;
      T0 := Clock.Read_Counter;
      VST_Introducer.Splice_Endpoints
        (Producer_EP => Ctx.Endpoints (From_Slot),
         Outlet_Port => Positive (From_Port),
         Consumer_EP => Ctx.Endpoints (To_Slot),
         Inlet_Port  => Positive (To_Port),
         Generation  => Gen,
         Channel_Key => 0,
         OK          => OK);
      T1 := Clock.Read_Counter;
      if OK and then T1 >= T0 then
         Timing.Add (Ctx.Rewire_Log, T1 - T0);
      end if;
      CCL.Host_Values.Copy_Text
        ((if OK then "spliced" else "splice failed"), Detail, Copied);
      pragma Unreferenced (Copied);
   end Splice_Slot;

   procedure Dispatch_Bench is new CCL.IPC.Client.Dispatch_Call
     (Transport_Context => Bench_Context,
      Invoke_Transport  => Invoke_Slot,
      Splice_Transport  => Splice_Slot);

   procedure Host_Adapter
     (Ctx      : in out Bench_Context;
      Binding  : Unsigned_32;
      Argument : CCL.Host_Values.Value;
      Reply    : out CCL.Host_Values.Call_Result)
   is
   begin
      Dispatch_Bench (Ctx.Registry, Ctx, Binding, Argument, Reply);
   end Host_Adapter;

   procedure Eval_CCL is new CCL.Evaluation.Evaluate_With_Values
     (Host_Context => Bench_Context,
      Invoke       => Host_Adapter);

   Ctx      : Bench_Context;
   Catalog  : CCL.Catalog.Interface_Catalog := CCL.Catalog.Empty_Catalog;
   Grants   : CCL.Catalog.Granted_Bindings;
   Launcher : constant CuBit.Launching.Launcher :=
     CuBit.Launching.Using (Startup.Process_Manager);
   Rate     : Unsigned_64 := 0;

   Osc_EP, Filt_EP, FX_EP : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
   Osc_Ch, Filt_Ch, FX_Ch : CuBit.Launching.Child;
   Slot     : CCL.IPC.Client.Endpoint_Slot;
   St       : CCL.IPC.Client.Attach_Status;
   Desc_Rep : CCL.IPC.Wire.Reply_Envelope;
   OK       : Boolean;
   Ignore_W : Unsigned_64;
   Ignore_R : CuBit.Launching.Launch_Result;
   pragma Unreferenced (Ignore_W);

   procedure Run_Expr (Source : String; Label : String) is
      Lowered : constant String := CCL.Interactive.Lower (Source);
      Outcome : CCL.Language.Interpretation_Result;
   begin
      Eval_CCL (Lowered, 100_000, Catalog, Grants, Ctx, Outcome);
      if Outcome.Status /= CCL.Language.Succeeded then
         debugPrint ("AUDIO-BENCH-CCL: FAIL expr [" & Label & "] status=" &
                     CCL.Language.Interpretation_Status'Image (Outcome.Status) & ASCII.LF);
      elsif Outcome.Has_Text then
         debugPrint ("AUDIO-BENCH-CCL: " & Label & " => " &
                     Outcome.Result_Text.Data (1 .. Outcome.Result_Text.Length) & ASCII.LF);
      else
         debugPrint ("AUDIO-BENCH-CCL: " & Label & " => OK" & ASCII.LF);
      end if;
   end Run_Expr;

   procedure Attach_EP (EP : CuBit.Handles.Endpoint; Name : String; Attached : out Boolean) is
   begin
      Attached := False;
      Round_Trip (Ctx, EP, CCL.IPC.Wire.Describe_Request, Desc_Rep);
      CCL.IPC.Client.Attach_From_Describe
        (Ctx.Registry, Desc_Rep, Catalog, Grants, Slot, St, Override_Name => Name);
      if St = CCL.IPC.Client.Attached then
         Ctx.Endpoints (Slot) := EP;
         Attached := True;
         debugPrint ("AUDIO-BENCH-CCL: attached " & Name & " via DESCRIBE" & ASCII.LF);
      else
         debugPrint ("AUDIO-BENCH-CCL: FAIL attach " & Name & " status=" &
                     CCL.IPC.Client.Attach_Status'Image (St) & ASCII.LF);
      end if;
   end Attach_EP;
begin
   CuBit.Console_Route.Route_Named ("logstore");
   Clock.Calibrate (Rate);
   if Rate = 0 then
      debugPrint ("AUDIO-BENCH-CCL: FAIL calibration" & ASCII.LF);
      return;
   end if;

   CCL.Catalog.Initialize (Grants);
   CCL.IPC.Client.Initialize (Ctx.Registry);
   debugPrint ("AUDIO-BENCH-CCL: START multi-process CCL VST patchbay benchmark" & ASCII.LF);

   --  1. Spawn the 3 isolated zero-authority VST plugins.
   VST_Introducer.Spawn_Node (Launcher, "vst-osc.app", Osc_EP, Osc_Ch, OK);
   if not OK then
      debugPrint ("AUDIO-BENCH-CCL: FAIL spawn vst-osc.app" & ASCII.LF);
      return;
   end if;
   VST_Introducer.Spawn_Node (Launcher, "vst-filter.app", Filt_EP, Filt_Ch, OK);
   if not OK then
      debugPrint ("AUDIO-BENCH-CCL: FAIL spawn vst-filter.app" & ASCII.LF);
      return;
   end if;
   VST_Introducer.Spawn_Node (Launcher, "vst-fx.app", FX_EP, FX_Ch, OK);
   if not OK then
      debugPrint ("AUDIO-BENCH-CCL: FAIL spawn vst-fx.app" & ASCII.LF);
      return;
   end if;

   --  2. Self-describing DESCRIBE attach for all 3 plugins + live mixer.svc!
   Attach_EP (Osc_EP,        "osc",    OK); if not OK then return; end if;
   Attach_EP (Filt_EP,       "filter", OK); if not OK then return; end if;
   Attach_EP (FX_EP,         "fx",     OK); if not OK then return; end if;
   Attach_EP (Startup.Mixer, "mixer",  OK); if not OK then return; end if;

   --  3. Phase 1 (0..2s): Full 4-process chain: osc -> filter -> fx -> mixer.svc
   Run_Expr ("(osc.set-wave ""saw"")", "phase1-wave");
   Run_Expr ("(osc.set-arp ""synthwave"")", "phase1-arp");
   Run_Expr ("(filter.set-cutoff 900)", "phase1-cutoff");
   Run_Expr ("(fx.set-delay 220)", "phase1-delay");
   Run_Expr ("(osc.out) |> filter.in |> fx.in |> mixer.in", "phase1-pipe");
   Ignore_W := CuBit.Waits.Sleep_For (2_000);
   Run_Expr ("(mixer.latency)", "phase1-latency");

   --  4. Phase 2 (2..4s): LIVE MID-STREAM RE-WIRE (swap filter <-> fx order!)
   VST_Introducer.Unsplice_Endpoint (Osc_EP,  1, 1, 0);
   VST_Introducer.Unsplice_Endpoint (Filt_EP, 1, 1, 0);
   VST_Introducer.Unsplice_Endpoint (FX_EP,   1, 1, 0);
   Run_Expr ("(osc.out) |> fx.in |> filter.in |> mixer.in", "phase2-rewire-swap");
   Run_Expr ("(filter.set-resonance 70)", "phase2-res");
   Run_Expr ("(fx.set-drive 40)", "phase2-drive");
   Ignore_W := CuBit.Waits.Sleep_For (2_000);
   Run_Expr ("(mixer.latency)", "phase2-latency");

   --  5. Phase 3 (4..6s): LIVE BYPASS RE-WIRE (remove fx: osc -> filter -> mixer)
   VST_Introducer.Unsplice_Endpoint (Osc_EP,  1, 1, 0);
   VST_Introducer.Unsplice_Endpoint (Filt_EP, 1, 1, 0);
   VST_Introducer.Unsplice_Endpoint (FX_EP,   1, 1, 0);
   Run_Expr ("(osc.set-note ""A4"")", "phase3-note");
   Run_Expr ("(osc.set-wave ""square"")", "phase3-wave");
   Run_Expr ("(osc.out) |> filter.in |> mixer.in", "phase3-rewire-bypass");
   Ignore_W := CuBit.Waits.Sleep_For (2_000);
   Run_Expr ("(mixer.latency)", "phase3-latency");

   --  6. Phase 4 (6..8s): LIVE DIRECT RE-WIRE (dry osc -> mixer.svc!)
   VST_Introducer.Unsplice_Endpoint (Osc_EP,  1, 1, 0);
   VST_Introducer.Unsplice_Endpoint (Filt_EP, 1, 1, 0);
   Run_Expr ("(osc.set-wave ""sine"")", "phase4-wave");
   Run_Expr ("(osc.out) |> mixer.in", "phase4-rewire-direct");
   Ignore_W := CuBit.Waits.Sleep_For (2_000);
   Run_Expr ("(mixer.latency)", "phase4-latency");

   --  7. Clean teardown: unsplice mixer.svc (triggers HDA stop + E2E timing report!)
   VST_Introducer.Unsplice_Endpoint (Startup.Mixer, 0, 1, 0);
   VST_Introducer.Unsplice_Endpoint (Osc_EP,  1, 1, 0);
   CuBit.Launching.End_Child (Osc_Ch,  Ignore_R);
   CuBit.Launching.End_Child (Filt_Ch, Ignore_R);
   CuBit.Launching.End_Child (FX_Ch,   Ignore_R);
   if Ignore_R = CuBit.Launching.Launched then
      null;
   end if;

   Clock.Report ("ccl-audio-rewire-swap", Ctx.Rewire_Log);
   debugPrint ("AUDIO-BENCH-CCL: COMPLETE" & ASCII.LF);
end Main;
