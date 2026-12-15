------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Intel HDA audio driver (userspace)
--
--  @description
--  Handles HDA hardware bring-up and PCM DMA-period ownership.  It grants
--  only the PCM data page to the mixer, retains descriptors and controller
--  authority, and reports completed periods through one-way capability IPC.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Console_Route;
with Interfaces; use Interfaces;
with CuBit.Benchmark_Clock;
with CuBit.Process_Calls;
with CuBit.Timing_Histograms;
with System.Storage_Elements; use System.Storage_Elements;

with CuBit.Messages; use CuBit.Messages;
with CuBit.Handles;
with CuBit.Handles.Memory_Objects;
with Memory_Object_ABI;
with HDA;
with CuBit.Audio_Periods;
with CuBit.Device_Interrupts;
with CuBit.Handles.Devices;
with CuBit.Handles.IPC;
with Startup;

procedure main is
   use ASCII;

   --  IPC labels (must match kernel/src/ipc_labels.ads)
   OP_AUDIO_HW_INIT  : constant Unsigned_32 := 16#0510#;
   OP_AUDIO_HW_START : constant Unsigned_32 := 16#0511#;
   OP_AUDIO_HW_STOP  : constant Unsigned_32 := 16#0512#;
   OP_AUDIO_HW_FILL  : constant Unsigned_32 := 16#0513#;
   OP_AUDIO_HW_DRAIN : constant Unsigned_32 := 16#0514#;
   OP_AUDIO_HW_CAPS  : constant Unsigned_32 := 16#0515#;
   OP_AUDIO_HW_PERIOD : constant Unsigned_32 := 16#0516#;
   REPLY_OK           : constant Unsigned_32 := 16#F000#;
   REPLY_ERR          : constant Unsigned_32 := 16#F001#;

   --  Capability slots (assigned by devmgr)

   msg  : Message;
   from : Process_ID;
   ret  : Unsigned_64;
   buffersGranted : Boolean := False;
   buffersMem     : CuBit.Handles.Memory_Objects.Memory :=
     CuBit.Handles.Memory_Objects.No_Memory;
   streamRunning  : Boolean := False;
   periodSequence : Unsigned_64 := 0;
   previousSlot : Natural := HDA.NUM_BDL_ENTRIES - 1;
   --  Each period interrupt's handling, from its event's receipt to the
   --  mixer's notification submitted (hda.drv's CPU time per period).
   Period_Timing : CuBit.Timing_Histograms.Histogram;
   Received_At : Unsigned_64;

   procedure sendReply (label : Unsigned_32;
                        w0    : Unsigned_64 := 0;
                        w1    : Unsigned_64 := 0;
                        w2    : Unsigned_64 := 0;
                        w3    : Unsigned_64 := 0) is
      ignore : Unsigned_64;
   begin
      --  The request just received from from (its current reply).
      ignore := reply (from,
         (tag => (label  => label,
                  length => 4,
                  protocol  => 0, ipc => <>,
                  reserved  => 0),
          authorityTag => 0,
          words => [0 => w0, 1 => w1, 2 => w2, 3 => w3], senderDomain => <>));
   end sendReply;

begin
   --  ABI-002: debug text into its logstore ring, never the kernel console;
   --  queued until devmgr introduces logstore (CuBit.Late_Introduction).
   CuBit.Console_Route.Route_Named ("logstore");
   --  Stop (devmgr's, at shutdown): nothing to finish; the runtime ends
   --  the process when a receive returns it (CuBit.Messages).
   CuBit.Messages.Exit_On_Stop;
   debugPrint ("hda: starting" & ASCII.LF);

   --  The real-time reservation its manifest's scheduling binding covers:
   --  each period interrupt is taken within it, ahead of ordinary work.
   declare
      Realtime_Period_Us : constant := 5_000;  --  About one 256-frame period.
      Realtime_Budget_Us : constant := 250;    --  Acknowledge and notify.
   begin
      ret := CuBit.Handles.Devices.Reserve_Realtime
        (Period_Us => Realtime_Period_Us,
         Budget_Us => Realtime_Budget_Us,
         Flags     => 0,
         Authority => Startup.Scheduling);
      if ret = Unsigned_64'Last then
         debugPrint ("hda: latency contract rejected" & ASCII.LF);
      end if;
   end;

   --  Initialize HDA controller
   HDA.initController;

   if HDA.codecFound then
      HDA.configureOutput;
   end if;

   if not HDA.outputConfigured then
      HDA.abortInitialization;
      debugPrint ("hda: no usable output, exiting" & ASCII.LF);
      --  Failed setup must not be advertised to the mixer as usable audio.
      declare
         OP_NOT_PRESENT  : constant Unsigned_32 := 16#FF01#;
         rdyIgnore : MessageTag;
      begin
         rdyIgnore := capSend (Startup.Ready,
            (tag      => (label => OP_NOT_PRESENT, length => 0,
                          protocol => 0, ipc => <>, reserved => 0),
             authorityTag => 0,
             words    => [others => 0], senderDomain => <>), CuBit.Messages.Wait_Forever);
      end;
      CuBit.Process_Calls.Exit_Process;
   end if;

   --  Register as HDA driver: devmgr gives the role to the driver of the
   --  mixer's output alone (the first controller ready).
   if Startup.Registration.Present then
      ret := registerDriver (DRIVER_HDA, Startup.Registration.Value);
   end if;

   --  Bind the controller's MSI vector to a thread-bound notification before
   --  telling devmgr we are ready, or use polled mode when no IRQ was given.
   declare
      Has_IRQ     : Boolean := Startup.Controller.Present;
      irqReceiver : CuBit.Device_Interrupts.Receiver :=
        CuBit.Device_Interrupts.No_Receiver;
      OP_READY    : constant Unsigned_32 := 16#FF00#;
      ignore      : MessageTag;
      Poll_Ms     : constant Unsigned_64 := 5;
      gotMsg      : Boolean;
   begin
      if Has_IRQ then
         irqReceiver := CuBit.Device_Interrupts.Open (Startup.Controller.Value);
         Has_IRQ := CuBit.Device_Interrupts.Is_Open (irqReceiver);
      end if;
      if not Has_IRQ then
         debugPrint ("hda: controller IRQ absent, using polled mode" & ASCII.LF);
      end if;
      ignore := capSend (Startup.Ready,
         (tag      => (label => OP_READY, length => 0,
                       protocol => 0, ipc => <>, reserved => 0),
          authorityTag => 0,
          words    => [others => 0], senderDomain => <>), CuBit.Messages.Wait_Forever);

      debugPrint ("hda: registered, entering service loop" & ASCII.LF);

      --  Service loop: handle IPC from mixer
      loop
         if Has_IRQ or else not streamRunning then
            receive (from, msg);
            gotMsg := True;
         else
            receiveUntil (Deadline_After (Poll_Ms), from, msg, gotMsg);
         end if;
         Received_At := CuBit.Benchmark_Clock.Read_Counter;

         if not gotMsg or else (from = No_Process and then Has_IRQ
                                and then CuBit.Device_Interrupts.Poll (irqReceiver) /= 0)
         then
            --  Hardware IRQs (or polled period ticks) arrive here.  Acknowledge
            --  the device before notifying the mixer so the line cannot remain
            --  asserted while userspace is scheduled.
            irqEvent : declare
            completedSlot, advance : Natural;
            position      : Unsigned_32;
            completed     : Boolean;
            submitted     : Boolean;
            periodMsg     : Message;
         begin
            HDA.acknowledgePeriod (completedSlot, position, completed);
            if completed and then streamRunning then
               advance := CuBit.Audio_Periods.Advance
                 (previousSlot, completedSlot, HDA.NUM_BDL_ENTRIES);
               previousSlot := completedSlot;
               if advance > 0 then
                  periodSequence := periodSequence + Unsigned_64 (advance);
                  periodMsg :=
                    (tag => (label  => OP_AUDIO_HW_PERIOD,
                             length => 4,
                             protocol  => 0, ipc => <>,
                             reserved  => 0),
                     authorityTag => 0,
                     words =>
                       [0 => Unsigned_64 (completedSlot),
                        1 => periodSequence,
                        2 => Unsigned_64 (position),
                        3 => CuBit.Benchmark_Clock.Read_Counter], senderDomain => <>);
                  submitted := CuBit.Handles.IPC."="
                    (CuBit.Handles.IPC.Send_One_Way
                       (Startup.Mixer, periodMsg, Deadline => 0),
                     CuBit.Handles.IPC.Taken);
                  if not submitted then
                     debugPrint ("hda: mixer period notification dropped" & LF);
                  end if;
                  declare
                     Handled_At : constant Unsigned_64 := CuBit.Benchmark_Clock.Read_Counter;
                  begin
                     if Handled_At >= Received_At then
                        CuBit.Timing_Histograms.Add (Period_Timing, Handled_At - Received_At);
                     end if;
                  end;
               end if;
            end if;
         end irqEvent;

      elsif gotMsg and then from /= No_Process then
      case msg.tag.label is
         when OP_AUDIO_HW_INIT =>
            declare
               package MO renames CuBit.Handles.Memory_Objects;
               package HIPC renames CuBit.Handles.IPC;
               use type Memory_Object_ABI.Outcome;
               use type HIPC.Reply_Outcome;
               Reply_Msg : Message := NULL_MESSAGE;
               Given : HIPC.Reply_Result;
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
                    (tag          => (label => REPLY_OK, length => 4,
                                      protocol => 0, ipc => <>, reserved => 0),
                     authorityTag => 0,
                     words        =>
                       [0,
                        Unsigned_64 (HDA.PCM_PERIOD_BYTES),
                        Unsigned_64 (HDA.NUM_BDL_ENTRIES),
                        0], senderDomain => <>);
                  Given := HIPC.Reply_With
                    (from, Reply_Msg,
                     [1 => HIPC.Copied (MO.Copy (buffersMem, CuBit.Handles.Read_Write))]);
                  if Given.Outcome = HIPC.Refused then
                     sendReply (REPLY_ERR);
                  end if;
               else
                  debugPrint ("hda: PCM grant creation failed" & LF);
                  sendReply (REPLY_ERR);
               end if;
            end;

         when OP_AUDIO_HW_START =>
            if buffersGranted then
               Period_Timing := CuBit.Timing_Histograms.Empty;
               previousSlot := HDA.NUM_BDL_ENTRIES - 1;
               HDA.startStream;
               streamRunning := True;
               --  Keep completion numbering monotonic across restarts. The
               --  mixer rejects queued notifications from an earlier run.
               sendReply (REPLY_OK, w0 => periodSequence);
            else
               sendReply (REPLY_ERR);
            end if;

         when OP_AUDIO_HW_STOP =>
            HDA.stopStream;
            streamRunning := False;
            sendReply (REPLY_OK);
            CuBit.Benchmark_Clock.Report ("audio-hda-period-handling", Period_Timing);

         when OP_AUDIO_HW_FILL =>
            --  Payload copying is intentionally unsupported.  The mixer owns
            --  a restricted grant to the PCM period page and writes it
            --  directly.
            sendReply (REPLY_ERR);

         when OP_AUDIO_HW_DRAIN =>
            --  Wait for current buffers to finish, then stop
            HDA.stopStream;
            streamRunning := False;
            sendReply (REPLY_OK);

         when OP_AUDIO_HW_CAPS =>
            --  Return hardware capabilities in reply
            --  words(0) = sample rate (48000)
            --  words(1) = channels (2)
            --  words(2) = format (0 = S16LE)
            sendReply (REPLY_OK, w0 => 48_000, w1 => 2, w2 => 0);

         when others =>
            sendReply (REPLY_ERR);
      end case;
      end if;
   end loop;
   end;
end main;
