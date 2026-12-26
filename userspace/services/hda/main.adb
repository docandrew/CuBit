------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Intel HDA audio driver (userspace, CuBit.Foundation.Audio_Driver)
--
--  @description
--  Handles HDA hardware bring-up and PCM DMA-period ownership.  It grants
--  only the PCM data page to the mixer, retains descriptors and controller
--  authority, and reports completed periods through one-way capability IPC.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System.Storage_Elements; use System.Storage_Elements;

with CuBit.Audio_Periods;
with CuBit.Benchmark_Clock;
with CuBit.Foundation;
with CuBit.Foundation.Audio_Driver;
with CuBit.Foundation.Lifecycle;
with CuBit.Foundation.Runtime;
with CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Timing_Histograms;
with HDA;
with Memory_Object_ABI;
with Startup;

procedure main is
   use ASCII;

   package F  renames CuBit.Foundation;
   package RT renames CuBit.Foundation.Runtime;

   --  IPC labels (must match kernel/src/ipc_labels.ads)
   OP_AUDIO_HW_INIT   : constant F.Operation_Label := 16#0510#;
   OP_AUDIO_HW_START  : constant F.Operation_Label := 16#0511#;
   OP_AUDIO_HW_STOP   : constant F.Operation_Label := 16#0512#;
   OP_AUDIO_HW_FILL   : constant F.Operation_Label := 16#0513#;
   OP_AUDIO_HW_DRAIN  : constant F.Operation_Label := 16#0514#;
   OP_AUDIO_HW_CAPS   : constant F.Operation_Label := 16#0515#;
   OP_AUDIO_HW_PERIOD : constant Unsigned_32       := 16#0516#;
   REPLY_OK           : constant F.Operation_Label := 16#F000#;
   REPLY_ERR          : constant F.Operation_Label := 16#F001#;

   buffersGranted : Boolean := False;
   buffersMem     : CuBit.Handles.Memory_Objects.Memory :=
     CuBit.Handles.Memory_Objects.No_Memory;
   streamRunning  : Boolean := False;
   periodSequence : Unsigned_64 := 0;
   previousSlot   : Natural := HDA.NUM_BDL_ENTRIES - 1;
   --  Each period interrupt's handling, from its event's receipt to the
   --  mixer's notification submitted (hda.drv's CPU time per period).
   Period_Timing : CuBit.Timing_Histograms.Histogram;

   procedure Send_Reply
     (To    : Process_ID;
      Label : F.Operation_Label;
      W0    : Unsigned_64 := 0;
      W1    : Unsigned_64 := 0;
      W2    : Unsigned_64 := 0;
      W3    : Unsigned_64 := 0)
   is
   begin
      RT.Reply_Message
        (To     => To,
         Label  => Label,
         Length => 4,
         W0     => W0,
         W1     => W1,
         W2     => W2,
         W3     => W3);
   end Send_Reply;

   procedure Process_Period_Tick is
      Received_At   : constant Unsigned_64 := CuBit.Benchmark_Clock.Read_Counter;
      completedSlot : Natural;
      advance       : Natural;
      position      : Unsigned_32;
      completed     : Boolean;
      submitted     : Boolean;
      periodMsg     : Message;
      Handled_At    : Unsigned_64;
   begin
      --  Acknowledge the device before notifying the mixer so the line cannot
      --  remain asserted while userspace is scheduled.
      HDA.acknowledgePeriod (completedSlot, position, completed);
      if completed and then streamRunning then
         advance := CuBit.Audio_Periods.Advance
           (previousSlot, completedSlot, HDA.NUM_BDL_ENTRIES);
         previousSlot := completedSlot;
         if advance > 0 then
            periodSequence := periodSequence + Unsigned_64 (advance);
            periodMsg :=
              (tag          => (label     => OP_AUDIO_HW_PERIOD,
                                length    => 4,
                                protocol  => 0,
                                ipc       => <>,
                                reserved  => 0),
               authorityTag => 0,
               words        =>
                 [0 => Unsigned_64 (completedSlot),
                  1 => periodSequence,
                  2 => Unsigned_64 (position),
                  3 => CuBit.Benchmark_Clock.Read_Counter],
               senderDomain => <>);
            submitted := CuBit.Handles.IPC."="
              (CuBit.Handles.IPC.Send_One_Way
                 (Startup.Mixer, periodMsg, Timeout => 5),
               CuBit.Handles.IPC.Taken);
            if not submitted then
               debugPrint ("hda: mixer period notification dropped" & LF);
            end if;
            Handled_At := CuBit.Benchmark_Clock.Read_Counter;
            if Handled_At >= Received_At then
               CuBit.Timing_Histograms.Add (Period_Timing, Handled_At - Received_At);
            end if;
         end if;
      end if;
   end Process_Period_Tick;

   procedure Probe_HDA
     (Present   : out Boolean;
      IRQ       : out CuBit.Handles.Interrupt;
      IRQ_Count : out Positive)
   is
   begin
      debugPrint ("hda: starting" & LF);
      HDA.initController;
      if HDA.codecFound then
         HDA.configureOutput;
      end if;

      if not HDA.outputConfigured then
         HDA.abortInitialization;
         debugPrint ("hda: no usable output, exiting" & LF);
         Present   := False;
         IRQ       := CuBit.Handles.No_Interrupt;
         IRQ_Count := 1;
         return;
      end if;

      Present   := True;
      IRQ_Count := 1;
      if Startup.Controller.Present then
         IRQ := Startup.Controller.Value;
      else
         IRQ := CuBit.Handles.No_Interrupt;
         debugPrint ("hda: controller IRQ absent, using polled mode" & LF);
      end if;
   end Probe_HDA;

   function HDA_Stream_Active return Boolean is (streamRunning);

   procedure On_HDA_IRQ
     (Bits : Unsigned_64;
      Done : in out Boolean)
   is
      pragma Unreferenced (Bits, Done);
   begin
      Process_Period_Tick;
   end On_HDA_IRQ;

   procedure On_HDA_Polled_Period
     (Now  : F.Milliseconds;
      Done : in out Boolean)
   is
      pragma Unreferenced (Now, Done);
   begin
      Process_Period_Tick;
   end On_HDA_Polled_Period;

   procedure Handle_HDA_Request
     (From    : Process_ID;
      Request : Message;
      Done    : in out Boolean)
   is
      pragma Unreferenced (Done);
   begin
      case F.Operation_Label (Request.tag.label) is
         when OP_AUDIO_HW_INIT =>
            declare
               package MO renames CuBit.Handles.Memory_Objects;
               package HIPC renames CuBit.Handles.IPC;
               use type Memory_Object_ABI.Outcome;
               use type HIPC.Reply_Outcome;
               Reply_Msg : Message := NULL_MESSAGE;
               Given     : HIPC.Reply_Result;
            begin
               if not buffersGranted then
                  buffersGranted :=
                    MO.Wrap_Owned
                      (Self     => MO.Own_Process,
                       Base     => To_Address
                         (Integer_Address
                            (HDA.DMA_VIRT_BASE + HDA.DMA_PCMBUF_OFF)),
                       Pages    => HDA.PCM_BUFFER_PAGES,
                       Writable => True,
                       Item     => buffersMem,
                       Grant    => True) = Memory_Object_ABI.Done;
               end if;

               if buffersGranted then
                  HDA.clearOutputBuffers;
                  Reply_Msg :=
                    (tag          => (label    => F.Raw_Label (REPLY_OK),
                                      length   => 4,
                                      protocol => 0,
                                      ipc      => <>,
                                      reserved => 0),
                     authorityTag => 0,
                     words        =>
                       [0,
                        Unsigned_64 (HDA.PCM_PERIOD_BYTES),
                        Unsigned_64 (HDA.NUM_BDL_ENTRIES),
                        0],
                     senderDomain => <>);
                  Given := HIPC.Reply_With
                    (From, Reply_Msg,
                     [1 => HIPC.Copied (MO.Copy (buffersMem, CuBit.Handles.Read_Write))]);
                  if Given.Outcome = HIPC.Refused then
                     Send_Reply (From, REPLY_ERR);
                  end if;
               else
                  debugPrint ("hda: PCM grant creation failed" & LF);
                  Send_Reply (From, REPLY_ERR);
               end if;
            end;

         when OP_AUDIO_HW_START =>
            if buffersGranted then
               Period_Timing := CuBit.Timing_Histograms.Empty;
               previousSlot  := HDA.NUM_BDL_ENTRIES - 1;
               HDA.startStream;
               streamRunning := True;
               --  Keep completion numbering monotonic across restarts. The
               --  mixer rejects queued notifications from an earlier run.
               Send_Reply (From, REPLY_OK, W0 => periodSequence);
            else
               Send_Reply (From, REPLY_ERR);
            end if;

         when OP_AUDIO_HW_STOP =>
            HDA.stopStream;
            streamRunning := False;
            Send_Reply (From, REPLY_OK);
            CuBit.Benchmark_Clock.Report ("audio-hda-period-handling", Period_Timing);

         when OP_AUDIO_HW_FILL =>
            --  Payload copying is intentionally unsupported.  The mixer owns
            --  a restricted grant to the PCM period page and writes it
            --  directly.
            Send_Reply (From, REPLY_ERR);

         when OP_AUDIO_HW_DRAIN =>
            --  Wait for current buffers to finish, then stop
            HDA.stopStream;
            streamRunning := False;
            Send_Reply (From, REPLY_OK);

         when OP_AUDIO_HW_CAPS =>
            --  Return hardware capabilities in reply
            --  words(0) = sample rate (48000)
            --  words(1) = channels (2)
            --  words(2) = format (0 = S16LE)
            Send_Reply (From, REPLY_OK, W0 => 48_000, W1 => 2, W2 => 0);

         when others =>
            Send_Reply (From, REPLY_ERR);
      end case;
   end Handle_HDA_Request;

   procedure Quiesce_HDA is
   begin
      if streamRunning then
         HDA.stopStream;
         streamRunning := False;
      end if;
   end Quiesce_HDA;

   package HDA_Driver is new CuBit.Foundation.Audio_Driver
     (Service_Role              => (if Startup.Registration.Present
                                    then F.Role_ID (DRIVER_HDA)
                                    else F.No_Role),
      Max_Carried_Handles       => 4,
      Route_Console_To_Logstore => True,
      Deliver_Control_Events    => False,
      Reserve_Realtime          => True,
      Realtime_Required         => False,
      Period_Us                 => 5_000,
      Budget_Us                 => 250,
      Fallback_Period           => 5,
      Readiness                 => CuBit.Foundation.Lifecycle.Immediate_Zero_Word,
      Missing_Policy            => CuBit.Foundation.Lifecycle.Exit_On_Missing,
      Probe_And_Init            => Probe_HDA,
      Stream_Active             => HDA_Stream_Active,
      On_IRQ                    => On_HDA_IRQ,
      On_Polled_Period          => On_HDA_Polled_Period,
      Handle_Request            => Handle_HDA_Request,
      Quiesce                   => Quiesce_HDA);

begin
   HDA_Driver.Run
     (Devmgr             => Startup.Ready,
      Registration       => (if Startup.Registration.Present
                             then Startup.Registration.Value
                             else CuBit.Handles.No_Notification),
      Realtime_Authority => Startup.Scheduling);
end main;
