------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Audio mixer service (userspace)
--
--  @description
--  Central audio hub. Manages client stream grants, mixes PCM data from
--  multiple clients, and writes completed mixes directly into the isolated
--  HDA PCM DMA grant.  Device-period notifications and client wakeups arrive
--  through one-way capability IPC; control operations use capCall.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with System.Storage_Elements; use System.Storage_Elements;

with CCL.IPC;
with CCL.IPC.Audio_Contract;
with CCL.IPC.Server;
with CCL.IPC.Wire;
with CuBit.Foundation;
with CuBit.Foundation.Authority_Policy;
with CuBit.Foundation.Contracts.Mixer;
with CuBit.Foundation.Runtime;
with CuBit.Foundation.Service;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Futex_Locks;
with CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Handles.Notifications;
with CuBit.Memory_Loans;
with CuBit.Protocols;
with CuBit.Threads;
with CuBit.Waits;
with Domain_Identities;
with Memory_Object_ABI;
with Notification_ABI;
with USB_Music_Protocol;
with VST_Audio_Ring;
with Mixer;
with Mixer_Control;
with CuBit.Audio_Control;
with CuBit.Audio_Periods;
with CuBit.Bluetooth_Protocol;
with CuBit.Benchmark_Clock;
with CuBit.Timing_Histograms;

with Startup;
with CuBit.Monotonic;

procedure main is
   use ASCII;
   package F      renames CuBit.Foundation;
   package FAP    renames CuBit.Foundation.Authority_Policy;
   package CM     renames CuBit.Foundation.Contracts.Mixer;
   package RT     renames CuBit.Foundation.Runtime;
   package Clock  renames CuBit.Benchmark_Clock;
   package Timing renames CuBit.Timing_Histograms;
   Mix_Timing, Publication_Timing : Timing.Histogram;
   --  Each period's handling, from its notification's receipt to the
   --  mixed periods written (the mixer's CPU time per period).
   Period_Timing : Timing.Histogram;
   Received_At : Unsigned_64;
   TSC_Rate    : Unsigned_64 := 0;
   hdaReady    : Boolean := False;
   hdaRunning  : Boolean := False;

   --  Hardware output selection & USB Isoch OUT pump state (shared with
   --  USB_Output_Thread).  Mix_Lock serializes Mixer.streams / VST_Inlets
   --  access between the main IPC/HDA loop and the USB output pump thread.
   package AC renames CuBit.Audio_Control;
   package UMP renames USB_Music_Protocol;
   use type AC.Output_Device;

   Mix_Lock          : CuBit.Futex_Locks.Mutex;
   USB_Ready_Flag    : Unsigned_32 := 0 with Atomic;
   Active_Output_Raw : Unsigned_32 := 0 with Atomic;

   function Current_Output return AC.Output_Device is
     (case Active_Output_Raw is
         when 1      => AC.Output_HDA,
         when 2      => AC.Output_USB,
         when 3      => AC.Output_Bluetooth,
         when others => AC.Output_None);

   function Any_Output_Ready return Boolean is
     (hdaReady or else USB_Ready_Flag /= 0 or else Mixer.Has_BT_Sink);

   --  Self-describing CCL.IPC.Server + peer-to-peer Stream<AudioBlock_48k> inlet
   package Notif renames CuBit.Handles.Notifications;
   CCL_Srv        : CCL.IPC.Server.Instance;
   VST_Wake_Notif : Notif.Waitable := Notif.No_Waitable;
   type Mixer_CCL_State is null record;
   Empty_CCL_State : Mixer_CCL_State;

   function U64_Img (V : Unsigned_64) return String is
      Buf : String (1 .. 20);
      Pos : Natural := Buf'Last;
      N   : Unsigned_64 := V;
   begin
      if N = 0 then
         return "0";
      end if;
      while N > 0 loop
         Buf (Pos) := Character'Val (Character'Pos ('0') + Natural (N mod 10));
         N := N / 10;
         Pos := Pos - 1;
      end loop;
      return Buf (Pos + 1 .. Buf'Last);
   end U64_Img;

   function Ticks_To_Us (Ticks : Unsigned_64) return Unsigned_64 is
     (if TSC_Rate = 0 then 0 else (Ticks * 1_000) / TSC_Rate);

   procedure Execute_Mixer_CCL_Op
     (State   : in out Mixer_CCL_State;
      Role    : CCL.IPC.Role_Index;
      Ordinal : CCL.IPC.Op_Ordinal;
      Request : CCL.IPC.Wire.Request_Envelope;
      Reply   : out CCL.IPC.Wire.Reply_Envelope)
   is
      pragma Unreferenced (State, Role, Request);
   begin
      if Ordinal = 1 then
         --  latency: end-to-end multi-process pipeline latency + underruns
         declare
            Cnt           : Natural;
            P50, P99, Max : Unsigned_64;
            Inlets        : Unsigned_64;
            Blocks        : Unsigned_64;
            Underruns     : Unsigned_64;
         begin
            CuBit.Futex_Locks.Lock (Mix_Lock);
            Cnt := Timing.Count (Mixer.VST_Pipeline_Timing);
            P50 :=
              (if Cnt > 0 then Ticks_To_Us (Timing.Quantile_Upper (Mixer.VST_Pipeline_Timing, 50)) else 0);
            P99 :=
              (if Cnt > 0 then Ticks_To_Us (Timing.Quantile_Upper (Mixer.VST_Pipeline_Timing, 99)) else 0);
            Max :=
              (if Cnt > 0 then Ticks_To_Us (Timing.Maximum (Mixer.VST_Pipeline_Timing)) else 0);
            Inlets    := Unsigned_64 (Mixer.VST_Active_Count);
            Blocks    := Mixer.VST_Total_Blocks;
            Underruns := Mixer.VST_Total_Underruns;
            CuBit.Futex_Locks.Unlock (Mix_Lock);
            Reply := CCL.IPC.Wire.Ok_Text_Reply
              ("inlets=" & U64_Img (Inlets) &
               " blocks=" & U64_Img (Blocks) &
               " underruns=" & U64_Img (Underruns) &
               " e2e_p50_us=" & U64_Img (P50) &
               " e2e_p99_us=" & U64_Img (P99) &
               " e2e_max_us=" & U64_Img (Max));
         end;
      elsif Ordinal = 2 then
         CuBit.Futex_Locks.Lock (Mix_Lock);
         Mixer.Reset_VST_Stats;
         CuBit.Futex_Locks.Unlock (Mix_Lock);
         Reply := CCL.IPC.Wire.Ok_Text_Reply ("stats reset");
      elsif Ordinal = 3 then
         declare
            Inlets  : Unsigned_64;
            Level   : Unsigned_64;
            Running : Boolean;
         begin
            CuBit.Futex_Locks.Lock (Mix_Lock);
            Inlets  := Unsigned_64 (Mixer.VST_Active_Count);
            Level   := Unsigned_64 (Mixer.Master.Level);
            Running := hdaRunning;
            CuBit.Futex_Locks.Unlock (Mix_Lock);
            Reply := CCL.IPC.Wire.Ok_Text_Reply
              ("mixer inlets=" & U64_Img (Inlets) &
               " level=" & U64_Img (Level) &
               " hda=" & (if Running then "running" else "idle"));
         end;
      else
         Reply := CCL.IPC.Wire.Unsupported_Op_Reply;
      end if;
   end Execute_Mixer_CCL_Op;

   procedure Handle_Mixer_CCL_IPC is new CCL.IPC.Server.Handle_Request
     (Service_State => Mixer_CCL_State,
      Execute_Op    => Execute_Mixer_CCL_Op);

   --  IPC labels (static constants for case dispatch)
   OP_AUDIO_OPEN      : constant Unsigned_32 := Unsigned_32 (CM.Op_Audio_Open_Label);
   OP_AUDIO_CLOSE     : constant Unsigned_32 := Unsigned_32 (CM.Op_Audio_Close_Label);
   OP_AUDIO_SET_VOL   : constant Unsigned_32 := Unsigned_32 (CM.Op_Audio_Set_Vol_Label);
   OP_AUDIO_GET_VOL   : constant Unsigned_32 := Unsigned_32 (CM.Op_Audio_Get_Vol_Label);
   OP_AUDIO_SET_PAN   : constant Unsigned_32 := Unsigned_32 (CM.Op_Audio_Set_Pan_Label);
   OP_AUDIO_SET_FMT   : constant Unsigned_32 := Unsigned_32 (CM.Op_Audio_Set_Fmt_Label);
   OP_AUDIO_WAKE      : constant Unsigned_32 := Unsigned_32 (CM.Op_Audio_Wake_Label);
   OP_AUDIO_PLAYBACK  : constant Unsigned_32 := Unsigned_32 (CM.Op_Audio_Playback_Label);
   OP_AUDIO_HW_INIT   : constant Unsigned_32 := 16#0510#;
   OP_AUDIO_HW_START  : constant Unsigned_32 := 16#0511#;
   OP_AUDIO_HW_STOP   : constant Unsigned_32 := 16#0512#;
   OP_AUDIO_HW_PERIOD : constant Unsigned_32 := 16#0516#;
   REPLY_OK           : constant Unsigned_32 := 16#F000#;
   REPLY_ERR          : constant Unsigned_32 := 16#F001#;

   --  The HDA driver's endpoint, or the null handle without audio hardware
   --  (its manifest's optional "hda" binding): calls through it fail.
   function HDA_Endpoint return CuBit.Handles.Endpoint is
     (if Startup.Hda.Present then Startup.Hda.Value else CuBit.Handles.No_Endpoint);

   mixBuf             : Mixer.MixBuffer;
   mixFrames          : Natural;
   HDA_DMA_Mem        : CuBit.Handles.Memory_Objects.Memory :=
     CuBit.Handles.Memory_Objects.No_Memory;
   dmaRingAddr        : Unsigned_64 := 0;
   periodBytes        : Unsigned_32 := 0;
   periodCount        : Natural := 0;
   lastPeriodSequence : Unsigned_64 := 0;
   statsStartMs       : Unsigned_64 := 0;
   statsPeriods       : Unsigned_64 := 0;
   statsActivePeriods : Unsigned_64 := 0;
   statsSilentPeriods : Unsigned_64 := 0;
   statsMissedPeriods : Unsigned_64 := 0;
   statsUnderrunsLast : Unsigned_64 := 0;
   periodIRQObserved  : Boolean := False;
   hdaPID             : Process_ID := No_Process;
   BT_Sink_Owner_PID  : Unsigned_64 := 0;
   USB_Stop_Flag      : Unsigned_32 := 0 with Atomic;
   USB_Thread_Done    : Unsigned_32 := 0 with Atomic;
   USB_Thread_Started : Boolean := False;

   function clientRequestAllowed
     (From : Process_ID;
      Req  : Message) return Boolean
   is
      Owners     : Mixer_Control.Owner_Table (Mixer.streams'Range);
      Is_Capture : Mixer_Control.Capture_Table (Mixer.streams'Range);
      Flags      : constant Unsigned_8 :=
        (if Req.tag.label = OP_AUDIO_OPEN
           and then Req.tag.ipc.Accepts_Capability
           and then not Req.tag.ipc.Capability_Transferred
           and then not Req.tag.ipc.Capability_Refused
           and then not Req.tag.ipc.Capability_Offered
         then Unsigned_8 (Req.tag.protocol)
         else CuBit.Messages.Flag_Byte (Req.tag));
   begin
      for I in Owners'Range loop
         Owners (I) := (if Mixer.streams (I).active then Mixer.streams (I).pid else 0);
         Is_Capture (I) :=
           Mixer.streams (I).active and then Mixer.streams (I).direction = Mixer.DIRECTION_INPUT;
      end loop;
      return Mixer_Control.Allowed
        (Label              => Req.tag.label,
         Length             => Req.tag.length,
         Flags              => Flags,
         Reserved           => Req.tag.reserved,
         Data               => [Req.words (0), Req.words (1), Req.words (2), Req.words (3)],
         Caller             => To_Word (From),
         Authority_Tag      => Req.authorityTag,
         Playback_Authority => CuBit.Audio_Control.Playback_Authority_Tag,
         Capture_Authority  => CuBit.Audio_Control.Capture_Authority_Tag,
         Owners             => Owners,
         Stream_Is_Capture  => Is_Capture) and then
        (Req.tag.label /= OP_AUDIO_OPEN or else Any_Output_Ready);
   end clientRequestAllowed;

   procedure printDec (val : Unsigned_64) is
      buf : String (1 .. 20);
      pos : Natural := buf'Last;
      v   : Unsigned_64 := val;
   begin
      if v = 0 then
         debugPrint ("0");
         return;
      end if;

      while v > 0 loop
         buf (pos) := Character'Val (Character'Pos ('0') +
                                      Natural (v mod 10));
         v := v / 10;
         pos := pos - 1;
      end loop;

      debugPrint (buf (pos + 1 .. buf'Last));
   end printDec;

   function totalUnderruns return Unsigned_64 is
      total : Unsigned_64 := 0;
   begin
      for i in Mixer.streams'Range loop
         if Mixer.streams (i).active and then Mixer.streams (i).ringAddr /= 0
         then
            declare
               hdr : Mixer.RingHeader
                  with Import,
                       Address => To_Address
                         (Integer_Address (Mixer.streams (i).ringAddr)),
                       Volatile;
            begin
               total := total + Unsigned_64 (hdr.underruns);
            end;
         end if;
      end loop;

      total := total + Mixer.VST_Total_Underruns;
      return total;
   end totalUnderruns;

   procedure maybePrintStats is
      now : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      underruns : Unsigned_64;
   begin
      if now = Unsigned_64'Last then
         return;
      end if;

      if statsStartMs = 0 then
         statsStartMs := now;
         statsUnderrunsLast := totalUnderruns;
         return;
      end if;

      if now < statsStartMs or else now - statsStartMs < 1000 then
         return;
      end if;

      underruns := totalUnderruns;
      debugPrint ("mixer: stats periods=");
      printDec (statsPeriods);
      debugPrint (" active=");
      printDec (statsActivePeriods);
      debugPrint (" silent=");
      printDec (statsSilentPeriods);
      debugPrint (" missed_periods=");
      printDec (statsMissedPeriods);
      debugPrint (" underruns=");
      if underruns >= statsUnderrunsLast then
         printDec (underruns - statsUnderrunsLast);
      else
         printDec (underruns);
      end if;
      debugPrint ("" & LF);

      statsStartMs := now;
      statsPeriods := 0;
      statsActivePeriods := 0;
      statsSilentPeriods := 0;
      statsMissedPeriods := 0;
      statsUnderrunsLast := underruns;
   end maybePrintStats;

   procedure sendReply (To    : Process_ID;
                        label : Unsigned_32;
                        w0    : Unsigned_64 := 0;
                        w1    : Unsigned_64 := 0;
                        w2    : Unsigned_64 := 0;
                        w3    : Unsigned_64 := 0)
   is
   begin
      RT.Reply_Message
        (To     => To,
         Label  => F.Operation_Label (label),
         Length => 4,
         W0     => w0,
         W1     => w1,
         W2     => w2,
         W3     => w3);
   end sendReply;

   procedure mixIntoPeriod (slot : Natural) is
      target : Unsigned_64;
      Before, After : Unsigned_64;
   begin
      if not hdaReady or else slot >= periodCount then
         return;
      end if;

      target := dmaRingAddr + Unsigned_64 (slot) * Unsigned_64 (periodBytes);
      Before := Clock.Read_Counter;
      CuBit.Futex_Locks.Lock (Mix_Lock);
      mixFrames := Mixer.mixPeriod (mixBuf, target, slot, Mixer.MIX_FRAMES);
      CuBit.Futex_Locks.Unlock (Mix_Lock);
      After := Clock.Read_Counter;
      if After >= Before then
         Timing.Add (Mix_Timing, After - Before);
      end if;
      statsPeriods := statsPeriods + 1;
      if mixFrames > 0 then
         statsActivePeriods := statsActivePeriods + 1;
      else
         statsSilentPeriods := statsSilentPeriods + 1;
      end if;
   end mixIntoPeriod;

   HW_Lock : CuBit.Futex_Locks.Mutex;

   procedure startHardware is
      ctlMsg : Message;
      Has_Out : Boolean;
   begin
      CuBit.Futex_Locks.Lock (HW_Lock);
      CuBit.Futex_Locks.Lock (Mix_Lock);
      Has_Out := Mixer.hasRunningOutput;
      CuBit.Futex_Locks.Unlock (Mix_Lock);
      if Current_Output /= AC.Output_HDA or else not hdaReady or else hdaRunning or else
         not Has_Out
      then
         CuBit.Futex_Locks.Unlock (HW_Lock);
         return;
      end if;

      --  Before the device starts, every period belongs to the mixer.  Prime
      Mix_Timing := Timing.Empty;
      Publication_Timing := Timing.Empty;
      Period_Timing := Timing.Empty;
      --  the complete cyclic buffer so the first sample can play immediately.
      for slot in 0 .. periodCount - 1 loop
         mixIntoPeriod (slot);
      end loop;

      ctlMsg :=
        (tag => (label => OP_AUDIO_HW_START, length => 0,
                 protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0,
         words => [others => 0], senderDomain => <>);
      ctlMsg.tag := capCall (HDA_Endpoint, ctlMsg, CuBit.Messages.Deadline_After (5_000));
      if ctlMsg.tag.label = REPLY_OK then
         hdaRunning := True;
         --  HDA returns its pre-start completion baseline. Old queued events
         --  must not release/refill periods belonging to this new run.
         lastPeriodSequence := ctlMsg.words (0);
      else
         debugPrint ("mixer: HDA start failed" & LF);
      end if;
      CuBit.Futex_Locks.Unlock (HW_Lock);
   end startHardware;

   procedure stopHardware is
      ctlMsg : Message;
   begin
      CuBit.Futex_Locks.Lock (HW_Lock);
      if not hdaReady or else not hdaRunning then
         CuBit.Futex_Locks.Unlock (HW_Lock);
         return;
      end if;

      ctlMsg :=
        (tag => (label => OP_AUDIO_HW_STOP, length => 0,
                 protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0,
         words => [others => 0], senderDomain => <>);
      ctlMsg.tag := capCall (HDA_Endpoint, ctlMsg, CuBit.Messages.Deadline_After (1_000));
      if ctlMsg.tag.label = REPLY_OK then
         hdaRunning := False;
         -- The measured stream has stopped; no per-sample serial output.
         Clock.Report ("audio-mix-and-copy", Mix_Timing);
         Clock.Report ("audio-driver-publication-to-mixer", Publication_Timing);
         Clock.Report ("audio-mixer-period-handling", Period_Timing);
         if Timing.Count (Mixer.VST_Pipeline_Timing) > 0 then
            Clock.Report ("ccl-audio-e2e-pipeline", Mixer.VST_Pipeline_Timing);
         end if;
      end if;
      CuBit.Futex_Locks.Unlock (HW_Lock);
   end stopHardware;

   ---------------------------------------------------------------------------
   --  Background USB Audio Output Discovery & Real-Time Pump Thread
   --
   --  Discovers xhci.drv instances from devmgr (Op_Devmgr_Get_USB_Music),
   --  polls for attached UAC1/UAC2 playback endpoints (Flag_Has_Audio_Out),
   --  attaches a dedicated 4-page VST_Audio_Ring (Op_USB_Music_Attach_Mixer_Out)
   --  that coexists cleanly with usb-audio.svc's CCL ring, and pumps mixed
   --  48 kHz stereo S16LE blocks whenever Active_Output = Output_USB.
   ---------------------------------------------------------------------------
   procedure USB_Output_Thread (Argument : Unsigned_64) is
      pragma Unreferenced (Argument);
      package H    renames CuBit.Handles;
      package HIPC renames CuBit.Handles.IPC;
      package MO   renames CuBit.Handles.Memory_Objects;
      use type Memory_Object_ABI.Outcome;
      use type System.Address;

      Max_XHCI : constant := 8;
      Controllers : array (1 .. Max_XHCI) of H.Endpoint := [others => H.No_Endpoint];
      Ctrl_Count  : Natural := 0;
      Active_Ctrl : Natural := 0;
      Active_Gen  : Unsigned_64 := 0;

      USB_Out_Mem  : MO.Memory := MO.No_Memory;
      USB_Out_Addr : System.Address := System.Null_Address;
      USB_Out_Prod : VST_Audio_Ring.Block_Rings.Producer :=
        VST_Audio_Ring.Block_Rings.New_Producer;
      USB_Block_Seq : Unsigned_64 := 0;

      type Period_PCM is array (0 .. Mixer.MIX_SAMPLES - 1) of Integer_16
        with Convention => C;
      USB_Mix_Buf    : Mixer.MixBuffer;
      USB_Period_Buf : Period_PCM;
      Last_Poll_Ms   : Unsigned_64 := 0;

      procedure Ensure_Ring is
      begin
         if USB_Out_Addr /= System.Null_Address then
            return;
         end if;
         if MO.Create (MO.Own_Process, VST_Audio_Ring.Ring_Pages, Writable => True,
                       Item => USB_Out_Mem, Grant => True) = Memory_Object_ABI.Done
           and then MO.Map (USB_Out_Mem, Writable => True, Address => USB_Out_Addr)
              = Memory_Object_ABI.Done
           and then USB_Out_Addr /= System.Null_Address
         then
            declare
               Ring : VST_Audio_Ring.Shared_Ring with Import, Address => USB_Out_Addr;
            begin
               VST_Audio_Ring.Initialize_Header
                 (Ring.Header, Generation => 1,
                  Target_Depth => VST_Audio_Ring.Mixer_Sink_Depth);
            end;
            USB_Out_Prod := VST_Audio_Ring.Block_Rings.New_Producer;
         end if;
      end Ensure_Ring;

      procedure Discover_Controllers is
         Total  : Unsigned_64 := 0;
         Req    : Message;
         Res    : HIPC.Call_Result;
         Now_Ms : Unsigned_64;
      begin
         if not H.Valid (Startup.Ready) or else Ctrl_Count >= Max_XHCI then
            return;
         end if;
         for Idx in Ctrl_Count .. Max_XHCI - 1 loop
            Req := NULL_MESSAGE;
            Req.tag := (label => UMP.Op_Devmgr_Get_USB_Music, length => 1,
                        protocol => 0, ipc => <>, reserved => 0);
            Req.words (0) := Unsigned_64 (Idx);
            Now_Ms := CuBit.Monotonic.Milliseconds;
            Res := HIPC.Call_With
              (Target   => Startup.Ready,
               Msg      => Req,
               Deadline => (if Now_Ms <= Unsigned_64'Last - 1_000
                            then Now_Ms + 1_000 else Unsigned_64'Last),
               Handles  => [],
               Capacity => 1);
            exit when not Res.Answered or else Req.tag.label /= REPLY_OK;
            Total := Req.words (0);
            if Req.words (1) = 1 and then Res.Received.Count = 1 then
               declare
                  Acc : constant HIPC.Accepted_Endpoint :=
                    HIPC.Accept_Endpoint (HIPC.Carried_At (Res.Received, 1));
               begin
                  if Acc.OK and then Ctrl_Count < Max_XHCI then
                     Ctrl_Count := Ctrl_Count + 1;
                     Controllers (Ctrl_Count) := Acc.Value;
                  end if;
               end;
            else
               exit;
            end if;
            exit when Unsigned_64 (Idx + 1) >= Total;
         end loop;
      end Discover_Controllers;

      function Attach_Ring (Ctrl : H.Endpoint) return Boolean is
         Req    : Message := NULL_MESSAGE;
         Res    : HIPC.Call_Result;
         Now_Ms : Unsigned_64;
      begin
         Ensure_Ring;
         if USB_Out_Addr = System.Null_Address or else not H.Valid (Ctrl) then
            return False;
         end if;
         declare
            Ring : VST_Audio_Ring.Shared_Ring with Import, Address => USB_Out_Addr;
         begin
            VST_Audio_Ring.Initialize_Header
              (Ring.Header, Generation => Active_Gen + 1,
               Target_Depth => VST_Audio_Ring.Mixer_Sink_Depth);
         end;
         USB_Out_Prod := VST_Audio_Ring.Block_Rings.New_Producer;
         Req.tag := (label => UMP.Op_USB_Music_Attach_Mixer_Out, length => 0,
                     protocol => 0, ipc => <>, reserved => 0);
         Now_Ms := CuBit.Monotonic.Milliseconds;
         Res := HIPC.Call_With
           (Target   => Ctrl,
            Msg      => Req,
            Deadline => (if Now_Ms <= Unsigned_64'Last - 1_500
                         then Now_Ms + 1_500 else Unsigned_64'Last),
            Handles  => [1 => HIPC.Copied (MO.Copy (USB_Out_Mem, H.Read_Write))],
            Capacity => 0);
         return Res.Answered and then Req.tag.label = REPLY_OK;
      end Attach_Ring;

      procedure Poll_USB_Audio is
         Req       : Message;
         Tag       : MessageTag;
         Now_Ms    : Unsigned_64;
         Found_Idx : Natural := 0;
         Found_Gen : Unsigned_64 := 0;
      begin
         Discover_Controllers;
         for I in 1 .. Ctrl_Count loop
            if H.Valid (Controllers (I)) then
               Req := NULL_MESSAGE;
               Req.tag := (label => UMP.Op_USB_Music_Status, length => 0,
                           protocol => 0, ipc => <>, reserved => 0);
               Now_Ms := CuBit.Monotonic.Milliseconds;
               Tag := HIPC.Call
                 (Controllers (I), Req,
                  (if Now_Ms <= Unsigned_64'Last - 500
                   then Now_Ms + 500 else Unsigned_64'Last));
               if Tag.label = REPLY_OK
                 and then (Req.words (0) and UMP.Flag_Has_Audio_Out) /= 0
               then
                  Found_Idx := I;
                  Found_Gen := Req.words (2);
                  exit;
               end if;
            end if;
         end loop;

         if Found_Idx /= 0 then
            if Active_Ctrl /= Found_Idx or else Active_Gen /= Found_Gen
              or else USB_Ready_Flag = 0
            then
               if Attach_Ring (Controllers (Found_Idx)) then
                  Active_Ctrl := Found_Idx;
                  Active_Gen := Found_Gen;
                  USB_Ready_Flag := 1;
                  debugPrint ("mixer: USB audio output attached" & LF);
                  CuBit.Futex_Locks.Lock (Mix_Lock);
                  if Active_Output_Raw = 0 then
                     Mixer.Clear_Pending;
                     Active_Output_Raw := 2;
                  end if;
                  CuBit.Futex_Locks.Unlock (Mix_Lock);
               end if;
            end if;
         else
            if USB_Ready_Flag /= 0 then
               debugPrint ("mixer: USB audio output detached" & LF);
            end if;
            USB_Ready_Flag := 0;
            Active_Ctrl := 0;
            Active_Gen := 0;
            declare
               Need_HDA_Start : Boolean := False;
            begin
               CuBit.Futex_Locks.Lock (Mix_Lock);
               if Active_Output_Raw = 2 then
                  Mixer.Clear_Pending;
                  if Mixer.Has_BT_Sink then
                     Mixer.Set_BT_Routing (True);
                     Active_Output_Raw := 3;
                  elsif hdaReady then
                     Mixer.Set_BT_Routing (False);
                     Active_Output_Raw := 1;
                     Need_HDA_Start := True;
                  else
                     Mixer.Set_BT_Routing (False);
                     Active_Output_Raw := 0;
                  end if;
               end if;
               CuBit.Futex_Locks.Unlock (Mix_Lock);
               if Need_HDA_Start then
                  startHardware;
               end if;
            end;
         end if;
      end Poll_USB_Audio;

      Now_Ms     : Unsigned_64;
      Pumped     : Boolean;
      BT_Next_Ms : Unsigned_64 := 0;
      BT_Phase   : Natural range 0 .. 2 := 0;
   begin
      --  Wait briefly so devmgr finishes bootstrap and enters its service loop,
      --  while checking shutdown promptly.
      for Wait_Step in 1 .. 20 loop
         exit when USB_Stop_Flag /= 0 or else RT.Stop_Requested;
         CuBit.Waits.Sleep_For (25);
      end loop;
      loop
         exit when USB_Stop_Flag /= 0 or else RT.Stop_Requested;
         Now_Ms := CuBit.Monotonic.Milliseconds;
         if Last_Poll_Ms = 0 or else Now_Ms >= Last_Poll_Ms + 500 then
            Last_Poll_Ms := Now_Ms;
            Poll_USB_Audio;
         end if;

         Pumped := False;
         if Active_Output_Raw = 2 and then USB_Ready_Flag /= 0
           and then USB_Out_Addr /= System.Null_Address
         then
            BT_Next_Ms := 0;
            BT_Phase := 0;
            declare
               Ring    : VST_Audio_Ring.Shared_Ring with Import, Address => USB_Out_Addr;
               Queued  : Natural := 0;
               Running : Boolean := False;
               Mixed   : Natural := 0;
               Block   : VST_Audio_Ring.Audio_Block;
               Pushed  : Boolean;
               Blocks_Per_Period : constant Natural :=
                 Mixer.MIX_FRAMES / VST_Audio_Ring.Block_Frames;
               pragma Unreferenced (Mixed);
            begin
               CuBit.Futex_Locks.Lock (Mix_Lock);
               Running := Mixer.hasRunningOutput;
               if Running then
                  VST_Audio_Ring.Peek_Queued (USB_Out_Prod, Ring, Queued);
                  if Queued <= 2 then
                     Mixed := Mixer.mixPeriod
                       (USB_Mix_Buf,
                        Unsigned_64 (To_Integer (USB_Period_Buf'Address)),
                        Slot => 0,
                        maxFrames => Mixer.MIX_FRAMES);
                     Pumped := True;
                  end if;
               end if;
               CuBit.Futex_Locks.Unlock (Mix_Lock);

               if Pumped then
                  for B in 0 .. Blocks_Per_Period - 1 loop
                     USB_Block_Seq := USB_Block_Seq + 1;
                     Block.Sequence := USB_Block_Seq;
                     Block.Produced_TSC := Clock.Read_Counter;
                     Block.Generation := Active_Gen;
                     Block.Frame_Count := VST_Audio_Ring.Block_Frames;
                     Block.Flags := 0;
                     declare
                        Base : constant Natural := B * VST_Audio_Ring.Block_Samples;
                     begin
                        for S in 0 .. VST_Audio_Ring.Block_Samples - 1 loop
                           Block.Samples (S) := USB_Period_Buf (Base + S);
                        end loop;
                     end;
                     VST_Audio_Ring.Try_Push (USB_Out_Prod, Ring, Block, Pushed);
                     if not Pushed then
                        exit;
                     end if;
                  end loop;
               end if;
            end;
            CuBit.Waits.Sleep_For (2);
         elsif Active_Output_Raw = 3 and then Mixer.Has_BT_Sink then
            --  Exact 48,000 Hz pacing for Bluetooth A2DP: 3 x 256-frame periods
            --  = 768 frames every 16 ms (5, 5, 6 ms cadence) with ring backpressure.
            if BT_Next_Ms = 0 or else Now_Ms > BT_Next_Ms + 50 then
               BT_Next_Ms := Now_Ms;
               BT_Phase := 0;
            end if;
            if Now_Ms >= BT_Next_Ms then
               declare
                  Mixed : Natural := 0;
                  Step  : constant Unsigned_64 := (if BT_Phase = 2 then 6 else 5);
                  pragma Unreferenced (Mixed);
               begin
                  pragma Warnings (Off, "condition is always False");
                  pragma Compile_Time_Error
                    (Mixer.MIX_FRAMES / VST_Audio_Ring.Block_Frames
                     /= Natural (CuBit.Bluetooth_Protocol.A2DP_Mixer_Period_Blocks),
                     "mixer period blocks must match CuBit.Bluetooth_Protocol contract");
                  pragma Compile_Time_Error
                    (VST_Audio_Ring.Slot_Count
                     /= Natural (CuBit.Bluetooth_Protocol.A2DP_Ring_Capacity_Blocks),
                     "VST_Audio_Ring capacity must match CuBit.Bluetooth_Protocol contract");
                  pragma Warnings (On, "condition is always False");
                  CuBit.Futex_Locks.Lock (Mix_Lock);
                  if Mixer.BT_Needs_Pump
                    and then Mixer.BT_Ring_Queued
                             <= Natural (CuBit.Bluetooth_Protocol.A2DP_Mixer_High_Water_Blocks)
                  then
                     Mixed := Mixer.mixPeriod
                       (USB_Mix_Buf,
                        Unsigned_64 (To_Integer (USB_Period_Buf'Address)),
                        Slot => 0,
                        maxFrames => Mixer.MIX_FRAMES);
                  end if;
                  CuBit.Futex_Locks.Unlock (Mix_Lock);
                  BT_Next_Ms := BT_Next_Ms + Step;
                  BT_Phase := (BT_Phase + 1) mod 3;
               end;
            end if;
            CuBit.Waits.Sleep_For (2);
         else
            BT_Next_Ms := 0;
            BT_Phase := 0;
            CuBit.Waits.Sleep_For (20);
         end if;
      end loop;

      if MO.Valid (USB_Out_Mem) then
         declare
            Ignore_MO : Memory_Object_ABI.Outcome;
            Ignore_B  : Boolean;
            pragma Unreferenced (Ignore_MO, Ignore_B);
         begin
            if USB_Out_Addr /= System.Null_Address then
               Ignore_MO := MO.Unmap (USB_Out_Mem);
               USB_Out_Addr := System.Null_Address;
            end if;
            Ignore_B := MO.Close (USB_Out_Mem);
            USB_Out_Mem := MO.No_Memory;
         end;
      end if;
      for I in 1 .. Ctrl_Count loop
         if H.Valid (Controllers (I)) then
            declare
               Ignore_C : HIPC.Close_Result;
               pragma Unreferenced (Ignore_C);
            begin
               Ignore_C := HIPC.Close (Controllers (I));
               Controllers (I) := H.No_Endpoint;
            end;
         end if;
      end loop;
      USB_Thread_Done := 1;
   end USB_Output_Thread;

   procedure Init_Mixer (OK : out Boolean) is
      RT_OK : Boolean := False;
   begin
      Mixer.Master.Level := 70;
      debugPrint ("mixer: starting" & ASCII.LF);

      --  The real-time reservation its manifest's scheduling binding covers.
      RT.Reserve_Realtime
        (Period_Us => 5_000,   --  One 256-frame period is about 5.3 ms at 48 kHz.
         Budget_Us => 1_500,   --  Mix and submit one short audio period.
         Authority => Startup.Scheduling,
         OK        => RT_OK);
      if not RT_OK then
         debugPrint ("mixer: latency contract rejected" & ASCII.LF);
      end if;

      --  Pre-allocate CAP_MEMORY ring buffers for all stream slots.
      declare
         package MO renames CuBit.Handles.Memory_Objects;
         use type Memory_Object_ABI.Outcome;
         mapped : System.Address;
         allOK  : Boolean := True;
      begin
         for i in 0 .. Mixer.MAX_STREAMS - 1 loop
            if MO.Create (MO.Own_Process, Mixer.RING_PAGES, Writable => True,
                          Item => Mixer.ringBufMem (i), Grant => True) = Memory_Object_ABI.Done
              and then MO.Map (Mixer.ringBufMem (i), Writable => True, Address => mapped)
                         = Memory_Object_ABI.Done
              and then System."/=" (mapped, System.Null_Address)
            then
               Mixer.ringBufBase (i) := Unsigned_64 (To_Integer (mapped));
            else
               allOK := False;
            end if;
         end loop;
         if allOK then
            debugPrint ("mixer: ring buffers allocated" & ASCII.LF);
         else
            debugPrint ("mixer: ring buffer allocation failed" & ASCII.LF);
         end if;
      end;

      --  Ask HDA to share only its DMA-visible PCM period page as CAP_MEMORY.
      --  Descriptor, CORB/RIRB, and MMIO pages remain inaccessible here.
      declare
         package HIPC renames CuBit.Handles.IPC;
         initMsg       : Message;
         bytes         : Unsigned_64;
         count         : Unsigned_64;
         callRes       : HIPC.Call_Result;
         dmaMem        : CuBit.Handles.Memory_Objects.Memory;
         mappedAddress : System.Address := System.Null_Address;
         mappedBytes   : Unsigned_64 := 0;
         acquired      : Boolean := False;
      begin
         initMsg :=
           (tag => (label => OP_AUDIO_HW_INIT, length => 0,
                    protocol => 0, ipc => <>, reserved => 0),
            authorityTag => 0,
            words => [others => 0], senderDomain => <>);
         callRes := HIPC.Call_With
           (HDA_Endpoint, initMsg, CuBit.Messages.Deadline_After (5_000), [], Capacity => 1);

         bytes := initMsg.words (1);
         count := initMsg.words (2);
         if callRes.Answered and then initMsg.tag.label = REPLY_OK and then
            callRes.Received.Count = 1 and then
            bytes = Unsigned_64 (Mixer.MIX_FRAMES * 4) and then
            count >= 2 and then count <= 32 and then
            bytes * count <= 32 * 1024
         then
            CuBit.Memory_Loans.Map_Carried
              (HIPC.Carried_At (callRes.Received, 1), bytes * count, Writable => True,
               Mem => dmaMem, Base => mappedAddress, Mapped_Bytes => mappedBytes, OK => acquired);
            if acquired then
               HDA_DMA_Mem := dmaMem;
               dmaRingAddr := Unsigned_64 (To_Integer (mappedAddress));
               periodBytes := Unsigned_32 (bytes);
               periodCount := Natural (count);
               hdaReady := True;
               Active_Output_Raw := 1;
               debugPrint ("mixer: acquired HDA period grant" & LF);
            else
               debugPrint ("mixer: HDA period grant acquisition failed" & LF);
            end if;
         else
            debugPrint ("mixer: HDA period grant failed" & LF);
         end if;
      end;

      hdaPID := Registered_Driver (DRIVER_HDA);
      OK := True;
   end Init_Mixer;

   procedure On_Mixer_Registered is
      USB_Thread_OK : Boolean;
   begin
      RT.Report_Driver_Ready (Startup.Ready, Ready => True);
      debugPrint ("mixer: registered, entering service loop" & ASCII.LF);

      --  Calibrate benchmark clock & initialize self-describing CCL.IPC endpoint
      --  for com.cubit-os.mixer (Inlet "in" : AudioBlock_48k, Multiple_Producers)
      --  after signalling OP_READY so devmgr unblocks procmgr.svc immediately.
      Clock.Calibrate (TSC_Rate);
      declare
         Role_Id  : CCL.IPC.Role_Index;
         Op_Ord   : CCL.IPC.Op_Ordinal;
         Added    : Boolean;
         Ignore_N : Notification_ABI.Outcome;
      begin
         Ignore_N := Notif.Create (Notif.Own_Process, VST_Wake_Notif);
         pragma Unreferenced (Ignore_N);
         CCL.IPC.Server.Initialize (CCL_Srv);
         CCL.IPC.Server.Add_Role
           (CCL_Srv, CCL.IPC.Audio_Contract.MIXER_ROLE_BADGE, CCL.IPC.Standard,
            CCL.IPC.Audio_Contract.MIXER_DESCRIPTOR, Role_Id, Added);
         if Added then
            CCL.IPC.Server.Add_Operation
              (CCL_Srv, Role_Id,
               (Defined => True, Has_Param => False, Arg_Kind => CCL.IPC.Wire.None_Payload,
                Arg_Text_Limit => 0, Arg_Binding => <>,
                Result_Kind => CCL.IPC.Wire.Text_Payload, Result_Text_Limit => 512,
                Result_Binding => <>), Op_Ord, Added);
            CCL.IPC.Server.Add_Operation
              (CCL_Srv, Role_Id,
               (Defined => True, Has_Param => False, Arg_Kind => CCL.IPC.Wire.None_Payload,
                Arg_Text_Limit => 0, Arg_Binding => <>,
                Result_Kind => CCL.IPC.Wire.Text_Payload, Result_Text_Limit => 128,
                Result_Binding => <>), Op_Ord, Added);
            CCL.IPC.Server.Add_Operation
              (CCL_Srv, Role_Id,
               (Defined => True, Has_Param => False, Arg_Kind => CCL.IPC.Wire.None_Payload,
                Arg_Text_Limit => 0, Arg_Binding => <>,
                Result_Kind => CCL.IPC.Wire.Text_Payload, Result_Text_Limit => 256,
                Result_Binding => <>), Op_Ord, Added);
         end if;
         pragma Unreferenced (Op_Ord, Added);
      end;

      --  Start background USB audio output discovery & real-time pump thread.
      CuBit.Threads.Start (USB_Output_Thread'Unrestricted_Access, 0, USB_Thread_OK);
      if USB_Thread_OK then
         USB_Thread_Started := True;
      else
         debugPrint ("mixer: USB output thread failed to start" & LF);
      end if;
   end On_Mixer_Registered;

   procedure Quiesce_Mixer is
      package MO renames CuBit.Handles.Memory_Objects;
      Ignore_MO       : Memory_Object_ABI.Outcome;
      Ignore_B        : Boolean;
      Ignore_Detached : Boolean;
      pragma Unreferenced (Ignore_MO, Ignore_B);
   begin
      USB_Stop_Flag := 1;
      if USB_Thread_Started then
         for I in 1 .. 20 loop
            exit when USB_Thread_Done /= 0;
            RT.Sleep_Fallback (5);
         end loop;
      end if;

      stopHardware;

      CuBit.Futex_Locks.Lock (Mix_Lock);
      for I in Mixer.streams'Range loop
         if Mixer.streams (I).active then
            Mixer.closeStream (I);
         end if;
      end loop;
      for I in Mixer.VST_Inlet_Index loop
         if Mixer.VST_Inlets (I).Active then
            Mixer.Detach_VST_Inlet (Mixer.VST_Inlets (I).Owner_PID, 0);
         end if;
      end loop;
      if Mixer.Has_BT_Sink and then BT_Sink_Owner_PID /= 0 then
         Mixer.Detach_BT_Sink (BT_Sink_Owner_PID, Ignore_Detached);
         BT_Sink_Owner_PID := 0;
      end if;
      CuBit.Futex_Locks.Unlock (Mix_Lock);

      for I in Mixer.ringBufMem'Range loop
         if MO.Valid (Mixer.ringBufMem (I)) then
            Ignore_MO := MO.Unmap (Mixer.ringBufMem (I));
            Ignore_B  := MO.Close (Mixer.ringBufMem (I));
            Mixer.ringBufMem (I) := MO.No_Memory;
            Mixer.ringBufBase (I) := 0;
         end if;
      end loop;

      if MO.Valid (HDA_DMA_Mem) then
         Ignore_MO := MO.Unmap (HDA_DMA_Mem);
         Ignore_B  := MO.Close (HDA_DMA_Mem);
         HDA_DMA_Mem := MO.No_Memory;
         dmaRingAddr := 0;
         hdaReady := False;
      end if;

      if Notif.Valid (VST_Wake_Notif) then
         Ignore_B := Notif.Close (VST_Wake_Notif);
         VST_Wake_Notif := Notif.No_Waitable;
      end if;
   end Quiesce_Mixer;

   procedure Handle_Mixer_Request
     (from : Process_ID;
      msg  : Message;
      Done : in out Boolean)
   is
      pragma Unreferenced (Done);
   begin
      Received_At := Clock.Read_Counter;

      if msg.tag.label = OP_AUDIO_HW_PERIOD then
         if hdaReady and then hdaRunning and then hdaPID /= No_Process and then
           from = hdaPID and then msg.tag.length = 4 and then
           msg.tag.protocol = 0 and then msg.tag.reserved = 0 and then
           msg.words (0) < Unsigned_64 (periodCount)
         then
            if not periodIRQObserved then
               debugPrint ("mixer: HDA period IRQ active" & LF);
               periodIRQObserved := True;
            end if;
            if lastPeriodSequence /= 0 and then
               msg.words (1) > lastPeriodSequence + 1
            then
               statsMissedPeriods := statsMissedPeriods +
                 (msg.words (1) - lastPeriodSequence - 1);
            end if;
            if msg.words (1) > lastPeriodSequence then
               declare
                  Number : constant Natural := Natural (Unsigned_64'Min
                    (msg.words (1) - lastPeriodSequence, Unsigned_64 (periodCount - 1)));
               begin
                  for Offset in 0 .. Number - 1 loop
                     mixIntoPeriod (CuBit.Audio_Periods.Refill
                       (Natural (msg.words (0)), periodCount, Number, Offset));
                  end loop;
               end;
               lastPeriodSequence := msg.words (1);
               if msg.tag.length = 4 and then msg.words (3) /= 0 and then
                 Received_At >= msg.words (3)
               then
                  Timing.Add (Publication_Timing, Received_At - msg.words (3));
               end if;
               declare
                  Handled_At : constant Unsigned_64 := Clock.Read_Counter;
               begin
                  if Handled_At >= Received_At then
                     Timing.Add (Period_Timing, Handled_At - Received_At);
                  end if;
               end;

            end if;
         end if;

      elsif msg.tag.label = OP_AUDIO_WAKE then
         declare
            Has_Out : Boolean;
         begin
            CuBit.Futex_Locks.Lock (Mix_Lock);
            Has_Out := Mixer.hasRunningOutput;
            CuBit.Futex_Locks.Unlock (Mix_Lock);
            if Has_Out then
               startHardware;
            else
               stopHardware;
            end if;
         end;

      elsif msg.tag.label = CuBit.Protocols.CCL_IPC_LABEL then
         declare
            package MO renames CuBit.Handles.Memory_Objects;
            Loan_Mem   : MO.Memory := MO.No_Memory;
            Loan_Base  : System.Address := System.Null_Address;
            Mapped     : Unsigned_64 := 0;
            Loan_Ok    : Boolean := False;
            Req_Copy   : CCL.IPC.Wire.Request_Envelope;
            Rep_Env    : CCL.IPC.Wire.Reply_Envelope;
         begin
            if msg.words (0) = CuBit.Protocols.CCL_IPC_VERSION then
               CuBit.Memory_Loans.Map_Offered
                 (From         => from,
                  Min_Bytes    => CCL.IPC.Wire.Loan_Bytes,
                  Writable     => True,
                  Mem          => Loan_Mem,
                  Base         => Loan_Base,
                  Mapped_Bytes => Mapped,
                  OK           => Loan_Ok);
               pragma Unreferenced (Mapped);
            end if;
            if Loan_Ok then
               declare
                  Req_View : CCL.IPC.Wire.Request_Envelope
                    with Import, Address => Loan_Base;
               begin
                  Req_Copy := Req_View;
               end;
               Handle_Mixer_CCL_IPC
                 (S             => CCL_Srv,
                  State         => Empty_CCL_State,
                  Caller_Domain => msg.senderDomain,
                  Caller_Badge  => msg.authorityTag,
                  Request       => Req_Copy,
                  Reply         => Rep_Env);
               declare
                  Rep_View : CCL.IPC.Wire.Reply_Envelope
                    with Import, Address => Loan_Base;
               begin
                  Rep_View := Rep_Env;
               end;
               CuBit.Memory_Loans.Close_Mapped (Loan_Mem);
               sendReply (from, REPLY_OK);
            else
               sendReply (from, REPLY_ERR);
            end if;
         end;

      elsif msg.tag.label = CuBit.Protocols.CCL_IPC_CONNECT_INLET then
         declare
            package HIPC renames CuBit.Handles.IPC;
            package MO   renames CuBit.Handles.Memory_Objects;
            use type Memory_Object_ABI.Outcome;
            use type Notification_ABI.Outcome;
            use type System.Address;
            Gen        : constant Unsigned_64 := msg.words (1);
            Chan_Key   : constant Unsigned_64 := msg.words (2);
            Offered    : constant HIPC.Received_Handles := HIPC.Take_Offered (from, 1);
            Acc_EP     : constant HIPC.Accepted_Endpoint :=
              (if Offered.Count = 1 then HIPC.Accept_Endpoint (HIPC.Carried_At (Offered, 1))
               else (OK => False, Why => <>));
            New_Mem    : MO.Memory := MO.No_Memory;
            New_Addr   : System.Address := System.Null_Address;
            Waker_Out  : Notif.Waker := Notif.No_Waker;
            Attach_Msg : Message := NULL_MESSAGE;
            Attach_Res : HIPC.Call_Result;
            Now_Ms     : Unsigned_64;
            Slot_Out   : Natural := 0;
            Attached   : Boolean := False;
            Allowed    : Boolean := False;
            Ignore_MO  : Memory_Object_ABI.Outcome;
            Ignore_B   : Boolean;
            Ignore_C   : HIPC.Close_Result;
         begin
            CCL.IPC.Server.Validate_Splice_Control
              (CCL_Srv, msg.senderDomain, msg.authorityTag, Allowed);
            if Allowed and then Any_Output_Ready and then Acc_EP.OK then
               if MO.Create (MO.Own_Process, VST_Audio_Ring.Ring_Pages,
                             Writable => True, Item => New_Mem, Grant => True)
                    = Memory_Object_ABI.Done
                 and then MO.Map (New_Mem, Writable => True, Address => New_Addr)
                    = Memory_Object_ABI.Done
                 and then New_Addr /= System.Null_Address
                 and then Notif.Valid (VST_Wake_Notif)
                 and then Notif.Mint_Waker (VST_Wake_Notif, Badge => 1, Grant => True,
                                            Result => Waker_Out) = Notification_ABI.Ok
               then
                  declare
                     Ring_View : VST_Audio_Ring.Shared_Ring
                       with Import, Address => New_Addr;
                  begin
                     VST_Audio_Ring.Initialize_Header
                       (Ring_View.Header, Gen,
                        Target_Depth => VST_Audio_Ring.Mixer_Sink_Depth);
                  end;
                  Attach_Msg.tag :=
                    (label => CuBit.Protocols.CCL_IPC_ATTACH_RING, length => 1,
                     protocol => 0, ipc => <>, reserved => 0);
                  Attach_Msg.words (0) := Gen;
                  Now_Ms := CuBit.Monotonic.Milliseconds;
                  Attach_Res := HIPC.Call_With
                    (Target   => Acc_EP.Value,
                     Msg      => Attach_Msg,
                     Deadline => (if Now_Ms <= Unsigned_64'Last - 2_000
                                  then Now_Ms + 2_000 else Unsigned_64'Last),
                     Handles  =>
                       [1 => HIPC.Copied (MO.Copy (New_Mem, CuBit.Handles.Read_Write)),
                        2 => HIPC.Moved (Waker_Out)],
                     Capacity => 0);
                  if not Attach_Res.Sent_Taken and then Notif.Valid (Waker_Out) then
                     Ignore_B := Notif.Close (Waker_Out);
                  end if;
                  if Attach_Res.Answered and then Attach_Msg.tag.label = REPLY_OK then
                     CuBit.Futex_Locks.Lock (Mix_Lock);
                     Mixer.Attach_VST_Inlet
                       (To_Word (from), Chan_Key, Gen, New_Mem, New_Addr, Slot_Out, Attached);
                     CuBit.Futex_Locks.Unlock (Mix_Lock);
                  end if;
               end if;
               Ignore_C := HIPC.Close (Acc_EP.Value);
            elsif Acc_EP.OK then
               Ignore_C := HIPC.Close (Acc_EP.Value);
            elsif Offered.Count >= 1 then
               Ignore_C := HIPC.Close (HIPC.Carried_At (Offered, 1));
            end if;

            if Attached then
               startHardware;
               sendReply (from, REPLY_OK, Unsigned_64 (Slot_Out), Gen);
            else
               if MO.Valid (New_Mem) then
                  Ignore_MO := MO.Unmap (New_Mem);
                  Ignore_B := MO.Close (New_Mem);
               end if;
               sendReply (from, REPLY_ERR);
            end if;
            pragma Unreferenced (Ignore_MO, Ignore_B, Ignore_C);
         end;

      elsif msg.tag.label = CuBit.Protocols.CCL_IPC_UNSPLICE then
         declare
            Allowed : Boolean := False;
         begin
            CCL.IPC.Server.Validate_Splice_Control
              (CCL_Srv, msg.senderDomain, msg.authorityTag, Allowed);
            if Allowed then
               declare
                  Has_Out : Boolean;
               begin
                  CuBit.Futex_Locks.Lock (Mix_Lock);
                  Mixer.Detach_VST_Inlet (To_Word (from), msg.words (2));
                  Has_Out := Mixer.hasRunningOutput;
                  CuBit.Futex_Locks.Unlock (Mix_Lock);
                  if not Has_Out then
                     stopHardware;
                  end if;
               end;
               sendReply (from, REPLY_OK);
            else
               sendReply (from, REPLY_ERR);
            end if;
         end;

      elsif msg.tag.label = F.Raw_Label (CM.Contract (CM.Op_Attach_BT_Sink).Label) then
         declare
            package HIPC renames CuBit.Handles.IPC;
            package MO   renames CuBit.Handles.Memory_Objects;
            use type Memory_Object_ABI.Outcome;
            use type System.Address;
            Authorized : constant Boolean :=
              msg.senderDomain = Domain_Identities.System_Domain
              and then FAP.Badge_Satisfies
                (F.Authority_Badge (msg.authorityTag),
                 FAP.Provider_Mixer,
                 CM.Contract (CM.Op_Attach_BT_Sink).Required_Auth);
            Ignore_MO  : Memory_Object_ABI.Outcome;
            Ignore_B   : Boolean;
            Ignore_C   : HIPC.Close_Result;
            pragma Unreferenced (Ignore_MO, Ignore_B, Ignore_C);
         begin
            if not Authorized then
               if HIPC.Offers (msg) then
                  declare
                     Dropped : constant HIPC.Received_Handles := HIPC.Take_Offered (from, 2);
                  begin
                     for I in 1 .. Dropped.Count loop
                        Ignore_C := HIPC.Close (HIPC.Carried_At (Dropped, I));
                     end loop;
                  end;
               end if;
               debugPrint ("mixer: Op_Mixer_Attach_BT_Sink unauthorized" & LF);
               sendReply (from, REPLY_ERR);
            else
               declare
                  Offered  : constant HIPC.Received_Handles := HIPC.Take_Offered (from, 2);
                  Acc_Mem  : constant HIPC.Accepted_Memory :=
                    (if Offered.Count >= 1 then HIPC.Accept_Memory (HIPC.Carried_At (Offered, 1))
                     else (OK => False, Why => <>));
                  Acc_Wake : constant HIPC.Accepted_Waker :=
                    (if Offered.Count >= 2 then HIPC.Accept_Waker (HIPC.Carried_At (Offered, 2))
                     else (OK => False, Why => <>));
                  Mapped   : System.Address := System.Null_Address;

                  procedure Cleanup_Offered (Keep_Mem : Boolean := False; Keep_Wake : Boolean := False) is
                  begin
                     if not Keep_Mem then
                        if Acc_Mem.OK then
                           Ignore_B := MO.Close (Acc_Mem.Value);
                        elsif Offered.Count >= 1 then
                           Ignore_C := HIPC.Close (HIPC.Carried_At (Offered, 1));
                        end if;
                     end if;
                     if not Keep_Wake then
                        if Acc_Wake.OK then
                           Ignore_B := Notif.Close (Acc_Wake.Value);
                        elsif Offered.Count >= 2 then
                           Ignore_C := HIPC.Close (HIPC.Carried_At (Offered, 2));
                        end if;
                     end if;
                  end Cleanup_Offered;
               begin
                  if Acc_Mem.OK
                    and then MO.Page_Count_Of (Acc_Mem.Value) >= Unsigned_64 (VST_Audio_Ring.Ring_Pages)
                    and then MO.Adopt (Acc_Mem.Value) = Memory_Object_ABI.Done
                    and then MO.Map (Acc_Mem.Value, Writable => True, Address => Mapped)
                               = Memory_Object_ABI.Done
                    and then Mapped /= System.Null_Address
                  then
                     stopHardware;
                     CuBit.Futex_Locks.Lock (Mix_Lock);
                     Mixer.Clear_Pending;
                     Mixer.Attach_BT_Sink
                       (Owner_PID => To_Word (from),
                        Mem       => Acc_Mem.Value,
                        Addr      => Mapped,
                        Wake      => (if Acc_Wake.OK then Acc_Wake.Value else Notif.No_Waker),
                        Exclusive => msg.words (0) /= 0);
                     BT_Sink_Owner_PID := To_Word (from);
                     Mixer.Set_BT_Routing (True);
                     Active_Output_Raw := 3;
                     CuBit.Futex_Locks.Unlock (Mix_Lock);
                     if not Acc_Wake.OK then
                        Cleanup_Offered (Keep_Mem => True, Keep_Wake => False);
                     end if;
                     debugPrint ("mixer: Bluetooth A2DP attached (switched output to Bluetooth Audio)" & LF);
                     sendReply (from, REPLY_OK);
                  else
                     debugPrint ("mixer: Op_Mixer_Attach_BT_Sink rejected" & LF);
                     if Acc_Mem.OK then
                        Ignore_MO := MO.Unadopt (Acc_Mem.Value);
                     end if;
                     Cleanup_Offered;
                     sendReply (from, REPLY_ERR);
                  end if;
               end;
            end if;
         end;

      elsif msg.tag.label = F.Raw_Label (CM.Contract (CM.Op_Detach_BT_Sink).Label) then
         if msg.senderDomain = Domain_Identities.System_Domain
           and then FAP.Badge_Satisfies
             (F.Authority_Badge (msg.authorityTag),
              FAP.Provider_Mixer,
              CM.Contract (CM.Op_Detach_BT_Sink).Required_Auth)
         then
            declare
               Detached       : Boolean := False;
               Need_HDA_Start : Boolean := False;
            begin
               CuBit.Futex_Locks.Lock (Mix_Lock);
               Mixer.Detach_BT_Sink (To_Word (from), Detached);
               if Detached then
                  BT_Sink_Owner_PID := 0;
                  Mixer.Set_BT_Routing (False);
                  if Active_Output_Raw = 3 then
                     Mixer.Clear_Pending;
                     if USB_Ready_Flag /= 0 then
                        Active_Output_Raw := 2;
                     elsif hdaReady then
                        Active_Output_Raw := 1;
                        Need_HDA_Start := True;
                     else
                        Active_Output_Raw := 0;
                     end if;
                  end if;
               end if;
               CuBit.Futex_Locks.Unlock (Mix_Lock);
               if Need_HDA_Start then
                  startHardware;
                  debugPrint ("mixer: Bluetooth A2DP detached (fell back to Built-in HDA)" & LF);
               elsif Detached and then Active_Output_Raw = 2 then
                  debugPrint ("mixer: Bluetooth A2DP detached (fell back to USB Audio)" & LF);
               end if;
               sendReply (from, (if Detached then REPLY_OK else REPLY_ERR));
            end;
         else
            sendReply (from, REPLY_ERR);
         end if;

      elsif msg.tag.label in AC.Get_State | AC.Set_State | AC.Set_Output then
         if not Mixer_Control.Master_Allowed
           (msg.tag.label, msg.tag.length, CuBit.Messages.Flag_Byte (msg.tag), msg.tag.reserved,
            [msg.words (0), msg.words (1), msg.words (2), msg.words (3)], msg.authorityTag,
            AC.Authority_Tag)
         then
            sendReply (from, REPLY_ERR);
         else
            declare
               Accepted : Boolean := True;
            begin
               if msg.tag.label = AC.Set_State then
                  CuBit.Futex_Locks.Lock (Mix_Lock);
                  Mixer.Master.Level := AC.Percent (msg.words (0));
                  Mixer.Master.Muted := msg.words (1) = 1;
                  CuBit.Futex_Locks.Unlock (Mix_Lock);
               elsif msg.tag.label = AC.Set_Output then
                  declare
                     Target : constant AC.Output_Device := AC.Active_Of (msg.words (0));
                  begin
                     if Target = AC.Output_HDA and then hdaReady then
                        CuBit.Futex_Locks.Lock (Mix_Lock);
                        Mixer.Clear_Pending;
                        Mixer.Set_BT_Routing (False);
                        Active_Output_Raw := 1;
                        CuBit.Futex_Locks.Unlock (Mix_Lock);
                        startHardware;
                        debugPrint ("mixer: switched output to Built-in HDA" & LF);
                     elsif Target = AC.Output_USB and then USB_Ready_Flag /= 0 then
                        stopHardware;
                        CuBit.Futex_Locks.Lock (Mix_Lock);
                        Mixer.Clear_Pending;
                        Mixer.Set_BT_Routing (False);
                        Active_Output_Raw := 2;
                        CuBit.Futex_Locks.Unlock (Mix_Lock);
                        debugPrint ("mixer: switched output to USB Audio" & LF);
                     elsif Target = AC.Output_Bluetooth and then Mixer.Has_BT_Sink then
                        stopHardware;
                        CuBit.Futex_Locks.Lock (Mix_Lock);
                        Mixer.Clear_Pending;
                        Mixer.Set_BT_Routing (True);
                        Active_Output_Raw := 3;
                        CuBit.Futex_Locks.Unlock (Mix_Lock);
                        debugPrint ("mixer: switched output to Bluetooth Audio" & LF);
                     else
                        Accepted := False;
                     end if;
                  end;
               end if;
               if Accepted then
                  sendReply
                    (from,
                     REPLY_OK,
                     Unsigned_64 (Mixer.Master.Level),
                     Boolean'Pos (Mixer.Master.Muted),
                     Boolean'Pos (Any_Output_Ready),
                     AC.Pack_Output_Word
                       (Active         => Current_Output,
                        Has_HDA        => hdaReady,
                        Has_USB        => USB_Ready_Flag /= 0,
                        Has_Bluetooth  => Mixer.Has_BT_Sink,
                        Capture_Active => Mixer.Has_Active_Capture));
               else
                  sendReply (from, REPLY_ERR);
               end if;
            end;
         end if;
      elsif not clientRequestAllowed (from, msg) then
         sendReply (from, REPLY_ERR);
      else
         --  from is the kernel's sender identity: streams belong to it.
         case msg.tag.label is
            when OP_AUDIO_OPEN =>
               --  words(0) = sampleRate
               --  words(1) = channels(16) | format(16) | direction(32 high)
               openStream : declare
                  sampleRate : constant Unsigned_32 :=
                     Unsigned_32 (msg.words (0));
                  channels : constant Unsigned_16 :=
                     Unsigned_16 (msg.words (1) and 16#FFFF#);
                  format : constant Unsigned_16 :=
                     Unsigned_16 (Shift_Right (msg.words (1), 16) and 16#FFFF#);
                  direction : constant Unsigned_64 :=
                     Shift_Right (msg.words (1), 32);
                  idx : Integer;
               begin
                  CuBit.Futex_Locks.Lock (Mix_Lock);
                  idx := Mixer.openStream (To_Word (from), sampleRate,
                                           channels, format, direction);
                  CuBit.Futex_Locks.Unlock (Mix_Lock);
                  if idx >= 0 then
                     --  Reply: w0=streamIdx, w1=0 (CAP_MEMORY carried in reply),
                     --  w2=hdrSz, w3=dataSz
                     declare
                        package HIPC renames CuBit.Handles.IPC;
                        package MO renames CuBit.Handles.Memory_Objects;
                        use type HIPC.Reply_Outcome;
                        Reply_Msg : constant Message :=
                          (tag          => (label => REPLY_OK, length => 4,
                                            protocol => 0, ipc => <>, reserved => 0),
                           authorityTag => 0,
                           words        =>
                             [Unsigned_64 (idx),
                              0,
                              Unsigned_64 (Mixer.RING_HDR_SIZE),
                              Unsigned_64 (Mixer.RING_DATA_SIZE)], senderDomain => <>);
                        Given : constant HIPC.Reply_Result :=
                          HIPC.Reply_With
                            (from, Reply_Msg,
                             [1 => HIPC.Copied (MO.Copy (Mixer.streams (idx).mem,
                                                         CuBit.Handles.Read_Write))]);
                     begin
                        if Given.Outcome = HIPC.Refused then
                           CuBit.Futex_Locks.Lock (Mix_Lock);
                           Mixer.closeStream (idx);
                           CuBit.Futex_Locks.Unlock (Mix_Lock);
                           sendReply (from, REPLY_ERR);
                        end if;
                     end;
                  else
                     sendReply (from, REPLY_ERR);
                  end if;
               end openStream;

            when OP_AUDIO_PLAYBACK => -- Owner-scoped ring and device backlog query.
               declare
                  Index      : constant Natural := Natural (msg.words (0));
                  Buffered   : Unsigned_64;
                  Dev_Frames : Unsigned_64;
                  Dev_Total  : Unsigned_64;
                  Cur_Out    : AC.Output_Device;
               begin
                  CuBit.Futex_Locks.Lock (Mix_Lock);
                  Buffered := Mixer.Buffered_Frames (Index);
                  Cur_Out := Current_Output;
                  if Cur_Out = AC.Output_Bluetooth then
                     Dev_Frames :=
                       Unsigned_64 (Mixer.BT_Ring_Queued)
                       * Unsigned_64 (VST_Audio_Ring.Block_Frames);
                     Dev_Total :=
                       Unsigned_64 (CuBit.Bluetooth_Protocol.A2DP_Mixer_High_Water_Blocks)
                       * Unsigned_64 (VST_Audio_Ring.Block_Frames);
                  elsif Cur_Out = AC.Output_USB then
                     Dev_Frames := Mixer.Device_Frames (Index);
                     Dev_Total :=
                       VST_Audio_Ring.Mixer_Sink_Depth
                       * Unsigned_64 (VST_Audio_Ring.Block_Frames);
                  else
                     Dev_Frames := Mixer.Device_Frames (Index);
                     Dev_Total := Unsigned_64 (periodCount * Mixer.MIX_FRAMES);
                  end if;
                  CuBit.Futex_Locks.Unlock (Mix_Lock);
                  if Buffered = Unsigned_64'Last then
                     sendReply (from, REPLY_ERR);
                  else
                     sendReply (from, REPLY_OK, Buffered, Dev_Frames, Dev_Total);
                  end if;
               end;

            when OP_AUDIO_CLOSE =>
               --  words(0) = streamId
               closeStream : declare
                  streamIdx : constant Natural :=
                     Natural (msg.words (0));
                  Has_Out : Boolean;
               begin
                  CuBit.Futex_Locks.Lock (Mix_Lock);
                  Mixer.closeStream (streamIdx);
                  Has_Out := Mixer.hasRunningOutput;
                  CuBit.Futex_Locks.Unlock (Mix_Lock);
                  if not Has_Out then
                     stopHardware;
                  end if;
                  -- Complete final-stream shutdown before releasing the
                  -- caller. This also orders the stopped-stream timing
                  -- report before the producer's own report on another CPU.
                  sendReply (from, REPLY_OK);
               end closeStream;

            when OP_AUDIO_SET_VOL =>
               --  words(0) = streamId, words(1) = volume 16.16
               CuBit.Futex_Locks.Lock (Mix_Lock);
               Mixer.setVolume (Natural (msg.words (0)),
                                Unsigned_32 (msg.words (1)));
               CuBit.Futex_Locks.Unlock (Mix_Lock);
               sendReply (from, REPLY_OK);

            when OP_AUDIO_GET_VOL =>
               --  words(0) = streamId
               getVol : declare
                  idx : constant Natural := Natural (msg.words (0));
                  OK  : Boolean := False;
                  Raw : Unsigned_64 := 0;
               begin
                  CuBit.Futex_Locks.Lock (Mix_Lock);
                  if idx <= Mixer.streams'Last and then
                     Mixer.streams (idx).active
                  then
                     OK := True;
                     Raw := Unsigned_64 (Mixer.volToRaw (Mixer.streams (idx).vol));
                  end if;
                  CuBit.Futex_Locks.Unlock (Mix_Lock);
                  if OK then
                     sendReply (from, REPLY_OK, w0 => Raw);
                  else
                     sendReply (from, REPLY_ERR);
                  end if;
               end getVol;

            when OP_AUDIO_SET_PAN =>
               --  words(0) = streamId, words(1) = pan 16.16
               CuBit.Futex_Locks.Lock (Mix_Lock);
               Mixer.setPan (Natural (msg.words (0)),
                             Unsigned_32 (msg.words (1)));
               CuBit.Futex_Locks.Unlock (Mix_Lock);
               sendReply (from, REPLY_OK);

            when OP_AUDIO_SET_FMT =>
               --  Format change not yet supported at runtime
               sendReply (from, REPLY_ERR);

            when others =>
               sendReply (from, REPLY_ERR);
         end case;
      end if;

      maybePrintStats;
   end Handle_Mixer_Request;

   --  Real-time period handling uses Direct_Receive_On_Sleep => True so
   --  Wait_Forever blocks directly in Receive_Request_Until with zero extra
   --  Wait_Activity_Until/Poll_Request syscalls on HDA period wakes.
   package Mixer_Service is new CuBit.Foundation.Service
     (Service_Role            => FAP.Provider_Mixer,
      Max_Carried_Handles     => 4,
      Init                    => Init_Mixer,
      On_Registered           => On_Mixer_Registered,
      Handle_Request          => Handle_Mixer_Request,
      Quiesce                 => Quiesce_Mixer,
      Direct_Receive_On_Sleep => True);
begin
   Mixer_Service.Run (Startup.Registration);
end main;
