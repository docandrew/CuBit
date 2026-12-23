------------------------------------------------------------------------------
--  CuBit Bluetooth Stack
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Explicit, aerospace-grade pure SPARK state machines for the CuBitOS
--  Bluetooth Radio Arbiter and A2DP/AVDTP/RTP Audio Session.
--
--  @description
--  Eliminates implicit boolean flag combinations and wedged transient states
--  by modeling every permitted transition in explicit compile-time tables
--  indexed by (State, Event), paired with bounded watchdog deadlines and
--  proved RFC 3550 RTP monotonicity invariants:
--    1. Radio Arbiter FSM: guarantees mutual exclusion between Classic
--       Inquiry, passive BLE battery sniffing, and Classic/LE paging on
--       single-radio controllers (e.g. Realtek RTL8852BE). Passive BLE
--       sniffing can ONLY start from Radio_Idle and is unconditionally
--       preempted before any scan, pair, or connect command.
--    2. Audio Session FSM: models SDP -> AVDTP Sig -> Discover -> Caps ->
--       Config -> Open -> Media -> Start -> Streaming <-> Suspended with
--       automatic SDP-timeout direct-AVDTP fallback, bounded AVDTP_START
--       retries, and proved monotonic RTP sequence/timestamp continuity
--       across AVDTP_SUSPEND -> AVDTP_START resumes.
--    3. Authoritative Peer_Phase derivation: gives Settings and Deskbar a
--       single source of truth so UI layers remain 100% stateless.
--
--  Verified at GNATprove Level 2 (0 unproved VCs, 0 pragma Assume).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Bluetooth_Types; use CuBit.Bluetooth_Types;

package CuBit.Bluetooth_Session with
   Pure,
   SPARK_Mode => On
is
   ---------------------------------------------------------------------------
   --  Bounded Watchdog Durations (Strong Duration_Ms Units)
   ---------------------------------------------------------------------------
   Scan_Timeout_Ms          : constant Duration_Ms := 12_000;
   Sniff_Window_Ms          : constant Duration_Ms := 2_500;
   Sniff_Initial_Delay_Ms   : constant Duration_Ms := 1_500;
   Sniff_Cooldown_Ms        : constant Duration_Ms := 25_000;
   Connect_Timeout_Ms       : constant Duration_Ms := 15_000;
   Pair_Timeout_Ms          : constant Duration_Ms := 20_000;

   Audio_SDP_Timeout_Ms     : constant Duration_Ms := 3_000;
   Audio_Phase_Timeout_Ms   : constant Duration_Ms := 4_000;
   Audio_Start_Timeout_Ms   : constant Duration_Ms := 2_500;

   --  100 ms gap at 48 kHz injected into RTP timestamp upon AVDTP resume.
   RTP_Resume_Gap_Samples   : constant Unsigned_32 := 4_800;

   Max_Start_Retries        : constant := 3;
   subtype Start_Retry_Count is Natural range 0 .. Max_Start_Retries;

   ---------------------------------------------------------------------------
   --  1. Radio Arbiter Explicit State Machine
   ---------------------------------------------------------------------------
   type Radio_Event is
     (REv_Init_Start,
      REv_Init_Done,
      REv_Init_Failed,
      REv_Start_Scan,
      REv_Scan_Done,
      REv_Start_Sniff,
      REv_Sniff_Timeout,
      REv_Start_Pair,
      REv_Start_Connect,
      REv_Link_Settled,
      REv_Link_Failed,
      REv_Phase_Timeout,
      REv_Power_Off);

   type Radio_Action is
     (RAct_None,
      RAct_Start_Init,
      RAct_Start_Scan,
      RAct_Stop_Scan,
      RAct_Start_Passive_Sniff,
      RAct_Stop_Passive_Sniff,
      RAct_Stop_Scan_And_Connect,
      RAct_Stop_Sniff_And_Connect,
      RAct_Start_Connect,
      RAct_Cancel_Pending_And_Idle,
      RAct_Power_Down);

   type Radio_Transition is record
      Next      : Radio_State  := Radio_Off;
      Action    : Radio_Action := RAct_None;
      Permitted : Boolean      := False;
   end record;

   type Radio_Transition_Table is array (Radio_State, Radio_Event) of Radio_Transition;

   --  Complete compile-time transition matrix: every (State, Event) edge is
   --  explicitly enumerated and machine-checked.
   Radio_Table : constant Radio_Transition_Table :=
     [Radio_Off =>
        [REv_Init_Start    => (Radio_Initializing, RAct_Start_Init, True),
         REv_Power_Off     => (Radio_Off,          RAct_None,       True),
         others            => (Radio_Off,          RAct_None,       False)],
      Radio_Initializing =>
        [REv_Init_Done     => (Radio_Idle,         RAct_None,       True),
         REv_Init_Failed   => (Radio_Off,          RAct_Power_Down, True),
         REv_Power_Off     => (Radio_Off,          RAct_Power_Down, True),
         others            => (Radio_Initializing, RAct_None,       False)],
      Radio_Idle =>
        [REv_Start_Scan    => (Radio_Scanning,     RAct_Start_Scan,          True),
         REv_Start_Sniff   => (Radio_Sniffing_BLE, RAct_Start_Passive_Sniff, True),
         REv_Start_Pair    => (Radio_Pairing,      RAct_Start_Connect,       True),
         REv_Start_Connect => (Radio_Connecting,   RAct_Start_Connect,       True),
         REv_Power_Off     => (Radio_Off,          RAct_Power_Down,          True),
         REv_Init_Start    => (Radio_Initializing, RAct_Start_Init,          True),
         others            => (Radio_Idle,         RAct_None,                False)],
      Radio_Scanning =>
        [REv_Scan_Done     => (Radio_Idle,         RAct_Stop_Scan,             True),
         REv_Phase_Timeout => (Radio_Idle,         RAct_Stop_Scan,             True),
         REv_Start_Pair    => (Radio_Pairing,      RAct_Stop_Scan_And_Connect, True),
         REv_Start_Connect => (Radio_Connecting,   RAct_Stop_Scan_And_Connect, True),
         REv_Power_Off     => (Radio_Off,          RAct_Power_Down,            True),
         others            => (Radio_Scanning,     RAct_None,                  False)],
      Radio_Sniffing_BLE =>
        [REv_Sniff_Timeout => (Radio_Idle,         RAct_Stop_Passive_Sniff,     True),
         REv_Phase_Timeout => (Radio_Idle,         RAct_Stop_Passive_Sniff,     True),
         REv_Start_Scan    => (Radio_Scanning,     RAct_Start_Scan,             True),
         REv_Start_Pair    => (Radio_Pairing,      RAct_Stop_Sniff_And_Connect, True),
         REv_Start_Connect => (Radio_Connecting,   RAct_Stop_Sniff_And_Connect, True),
         REv_Power_Off     => (Radio_Off,          RAct_Power_Down,             True),
         others            => (Radio_Sniffing_BLE, RAct_None,                   False)],
      Radio_Connecting =>
        [REv_Link_Settled  => (Radio_Idle,         RAct_None,                    True),
         REv_Link_Failed   => (Radio_Idle,         RAct_Cancel_Pending_And_Idle, True),
         REv_Phase_Timeout => (Radio_Idle,         RAct_Cancel_Pending_And_Idle, True),
         REv_Start_Scan    => (Radio_Scanning,     RAct_Start_Scan,              True),
         REv_Start_Pair    => (Radio_Pairing,      RAct_Start_Connect,           True),
         REv_Start_Connect => (Radio_Connecting,   RAct_Start_Connect,           True),
         REv_Power_Off     => (Radio_Off,          RAct_Power_Down,              True),
         others            => (Radio_Connecting,   RAct_None,                    False)],
      Radio_Pairing =>
        [REv_Link_Settled  => (Radio_Idle,         RAct_None,                    True),
         REv_Link_Failed   => (Radio_Idle,         RAct_Cancel_Pending_And_Idle, True),
         REv_Phase_Timeout => (Radio_Idle,         RAct_Cancel_Pending_And_Idle, True),
         REv_Start_Scan    => (Radio_Scanning,     RAct_Start_Scan,              True),
         REv_Start_Pair    => (Radio_Pairing,      RAct_Start_Connect,           True),
         REv_Start_Connect => (Radio_Connecting,   RAct_Start_Connect,           True),
         REv_Power_Off     => (Radio_Off,          RAct_Power_Down,              True),
         others            => (Radio_Pairing,      RAct_None,                    False)]];

   function Is_Transient_Radio (S : Radio_State) return Boolean is
     (S in Radio_Scanning | Radio_Sniffing_BLE | Radio_Connecting | Radio_Pairing);

   --  Overflow-safe timestamp addition.
   function Add_Duration (Now : Timestamp_Ms; Delta_Ms : Duration_Ms) return Timestamp_Ms is
     (if Now <= Timestamp_Ms'Last - Timestamp_Ms (Delta_Ms)
      then Now + Timestamp_Ms (Delta_Ms)
      else Timestamp_Ms'Last);

   type Radio_Context is record
      State          : Radio_State  := Radio_Off;
      Has_Deadline   : Boolean      := False;
      Deadline_Ms    : Timestamp_Ms := 0;
      Next_Sniff_Ms  : Timestamp_Ms := 0;
      Target_Addr    : BD_Addr      := Null_BD_Addr;
      Epoch          : State_Epoch  := 0;
   end record;

   Initial_Radio_Context : constant Radio_Context := (others => <>);

   --  Core invariant: every transient Radio state carries a watchdog deadline.
   function Radio_Invariant (Ctx : Radio_Context) return Boolean is
     ((if Is_Transient_Radio (Ctx.State) then Ctx.Has_Deadline)
      and then (if Ctx.State in Radio_Off | Radio_Initializing | Radio_Idle
                then not Ctx.Has_Deadline));

   --  Execute one explicit Radio Arbiter transition.
   procedure Step_Radio
     (Ctx       : in out Radio_Context;
      Event     : Radio_Event;
      Now       : Timestamp_Ms;
      Target    : BD_Addr := Null_BD_Addr;
      Action    : out Radio_Action;
      Permitted : out Boolean)
   with
      Global => null,
      Pre    => Radio_Invariant (Ctx),
      Post   => Radio_Invariant (Ctx)
                and then Permitted = Radio_Table (Ctx'Old.State, Event).Permitted
                and then (if Permitted
                          then Ctx.State = Radio_Table (Ctx'Old.State, Event).Next
                               and then Action = Radio_Table (Ctx'Old.State, Event).Action
                          else Ctx.State = Ctx'Old.State
                               and then Action = RAct_None);

   --  Evaluate periodic Radio watchdogs & passive BLE telemetry sniff scheduling.
   procedure Tick_Radio
     (Ctx           : in out Radio_Context;
      Now           : Timestamp_Ms;
      Want_BLE_Sniff : Boolean;
      Action        : out Radio_Action)
   with
      Global => null,
      Pre    => Radio_Invariant (Ctx),
      Post   => Radio_Invariant (Ctx)
                and then (if Action = RAct_Start_Passive_Sniff
                          then Ctx'Old.State = Radio_Idle
                               and then Ctx.State = Radio_Sniffing_BLE);

   --  Schedule an early passive BLE sniff (e.g. shortly after an audio headset
   --  connects so AirPods L/R/Case battery populates within ~1.5 s).
   procedure Schedule_Soon_Sniff
     (Ctx : in out Radio_Context;
      Now : Timestamp_Ms)
   with
      Global => null,
      Pre    => Radio_Invariant (Ctx),
      Post   => Radio_Invariant (Ctx);

   ---------------------------------------------------------------------------
   --  2. A2DP / AVDTP / RTP Audio Session Explicit State Machine
   ---------------------------------------------------------------------------
   type Audio_State is
     (Audio_Idle,
      Audio_SDP_Wait,
      Audio_Sig_Wait,
      Audio_Discovering,
      Audio_Getting_Caps,
      Audio_Configuring,
      Audio_Opening,
      Audio_Media_Wait,
      Audio_Starting,
      Audio_Suspended,
      Audio_Streaming);

   type Audio_Event is
     (AEv_Begin_SDP,
      AEv_Begin_Direct_AVDTP,
      AEv_Incoming_AVDTP_Sig,
      AEv_SDP_Found_AVDTP,
      AEv_SDP_Failed,
      AEv_L2CAP_Sig_Open,
      AEv_Discover_OK,
      AEv_Caps_OK,
      AEv_Config_OK,
      AEv_Open_OK,
      AEv_L2CAP_Media_Open,
      AEv_Start_OK,
      AEv_Start_Reject,
      AEv_Peer_Suspend,
      AEv_Peer_Start,
      AEv_Audio_Available,
      AEv_Phase_Timeout,
      AEv_Close_Or_Disconnect);

   type Audio_Action is
     (AAct_None,
      AAct_Open_SDP,
      AAct_Open_AVDTP_Sig,
      AAct_Send_Discover,
      AAct_Send_Get_Caps,
      AAct_Send_Set_Config,
      AAct_Send_Open,
      AAct_Open_AVDTP_Media,
      AAct_Send_Start,
      AAct_Accept_Suspend,
      AAct_Resume_Stream,
      AAct_Start_Streaming,
      AAct_Reset_Session);

   type Audio_Transition is record
      Next      : Audio_State  := Audio_Idle;
      Action    : Audio_Action := AAct_None;
      Permitted : Boolean      := False;
   end record;

   type Audio_Transition_Table is array (Audio_State, Audio_Event) of Audio_Transition;

   Audio_Table : constant Audio_Transition_Table :=
     [Audio_Idle =>
        [AEv_Begin_SDP           => (Audio_SDP_Wait,     AAct_Open_SDP,       True),
         AEv_Begin_Direct_AVDTP  => (Audio_Sig_Wait,     AAct_Open_AVDTP_Sig, True),
         AEv_Incoming_AVDTP_Sig  => (Audio_Sig_Wait,     AAct_None,           True),
         AEv_Close_Or_Disconnect => (Audio_Idle,         AAct_Reset_Session,  True),
         others                  => (Audio_Idle,         AAct_None,           False)],
      Audio_SDP_Wait =>
        [AEv_SDP_Found_AVDTP     => (Audio_Sig_Wait,     AAct_Open_AVDTP_Sig, True),
         AEv_SDP_Failed          => (Audio_Sig_Wait,     AAct_Open_AVDTP_Sig, True),
         AEv_Phase_Timeout       => (Audio_Sig_Wait,     AAct_Open_AVDTP_Sig, True),
         AEv_Incoming_AVDTP_Sig  => (Audio_Sig_Wait,     AAct_None,           True),
         AEv_Close_Or_Disconnect => (Audio_Idle,         AAct_Reset_Session,  True),
         others                  => (Audio_SDP_Wait,     AAct_None,           False)],
      Audio_Sig_Wait =>
        [AEv_L2CAP_Sig_Open      => (Audio_Discovering,  AAct_Send_Discover,  True),
         AEv_Phase_Timeout       => (Audio_Idle,         AAct_Reset_Session,  True),
         AEv_Close_Or_Disconnect => (Audio_Idle,         AAct_Reset_Session,  True),
         others                  => (Audio_Sig_Wait,     AAct_None,           False)],
      Audio_Discovering =>
        [AEv_Discover_OK         => (Audio_Getting_Caps, AAct_Send_Get_Caps,  True),
         AEv_Phase_Timeout       => (Audio_Idle,         AAct_Reset_Session,  True),
         AEv_Close_Or_Disconnect => (Audio_Idle,         AAct_Reset_Session,  True),
         others                  => (Audio_Discovering,  AAct_None,           False)],
      Audio_Getting_Caps =>
        [AEv_Caps_OK             => (Audio_Configuring,  AAct_Send_Set_Config, True),
         AEv_Phase_Timeout       => (Audio_Idle,         AAct_Reset_Session,   True),
         AEv_Close_Or_Disconnect => (Audio_Idle,         AAct_Reset_Session,   True),
         others                  => (Audio_Getting_Caps, AAct_None,            False)],
      Audio_Configuring =>
        [AEv_Config_OK           => (Audio_Opening,      AAct_Send_Open,       True),
         AEv_Phase_Timeout       => (Audio_Idle,         AAct_Reset_Session,   True),
         AEv_Close_Or_Disconnect => (Audio_Idle,         AAct_Reset_Session,   True),
         others                  => (Audio_Configuring,  AAct_None,            False)],
      Audio_Opening =>
        [AEv_Open_OK             => (Audio_Media_Wait,   AAct_Open_AVDTP_Media, True),
         AEv_Phase_Timeout       => (Audio_Idle,         AAct_Reset_Session,    True),
         AEv_Close_Or_Disconnect => (Audio_Idle,         AAct_Reset_Session,    True),
         others                  => (Audio_Opening,      AAct_None,             False)],
      Audio_Media_Wait =>
        [AEv_L2CAP_Media_Open    => (Audio_Starting,     AAct_Send_Start,       True),
         AEv_Phase_Timeout       => (Audio_Idle,         AAct_Reset_Session,    True),
         AEv_Close_Or_Disconnect => (Audio_Idle,         AAct_Reset_Session,    True),
         others                  => (Audio_Media_Wait,   AAct_None,             False)],
      Audio_Starting =>
        [AEv_Start_OK            => (Audio_Streaming,    AAct_Start_Streaming,  True),
         AEv_Peer_Start          => (Audio_Streaming,    AAct_Resume_Stream,    True),
         AEv_Start_Reject        => (Audio_Suspended,    AAct_None,             True),
         AEv_Peer_Suspend        => (Audio_Suspended,    AAct_Accept_Suspend,   True),
         AEv_Phase_Timeout       => (Audio_Suspended,    AAct_None,             True),
         AEv_Close_Or_Disconnect => (Audio_Idle,         AAct_Reset_Session,    True),
         others                  => (Audio_Starting,     AAct_None,             False)],
      Audio_Suspended =>
        [AEv_Audio_Available     => (Audio_Starting,     AAct_Send_Start,       True),
         AEv_Peer_Start          => (Audio_Streaming,    AAct_Resume_Stream,    True),
         AEv_Peer_Suspend        => (Audio_Suspended,    AAct_Accept_Suspend,   True),
         AEv_Close_Or_Disconnect => (Audio_Idle,         AAct_Reset_Session,    True),
         others                  => (Audio_Suspended,    AAct_None,             False)],
      Audio_Streaming =>
        [AEv_Peer_Suspend        => (Audio_Suspended,    AAct_Accept_Suspend,   True),
         AEv_Peer_Start          => (Audio_Streaming,    AAct_Resume_Stream,    True),
         AEv_Close_Or_Disconnect => (Audio_Idle,         AAct_Reset_Session,    True),
         others                  => (Audio_Streaming,    AAct_None,             False)]];

   function Is_Transient_Audio (S : Audio_State) return Boolean is
     (S in Audio_SDP_Wait .. Audio_Starting);

   type Audio_Context is record
      State             : Audio_State       := Audio_Idle;
      Has_Deadline      : Boolean           := False;
      Deadline_Ms       : Timestamp_Ms      := 0;
      Start_Retries     : Start_Retry_Count := 0;
      RTP_Seq           : Unsigned_16       := 0;
      RTP_TS            : Unsigned_32       := 0;
      Stream_Has_Played : Boolean           := False;
      Epoch             : State_Epoch       := 0;
   end record;

   Initial_Audio_Context : constant Audio_Context := (others => <>);

   function Audio_Invariant (Ctx : Audio_Context) return Boolean is
     ((if Is_Transient_Audio (Ctx.State) then Ctx.Has_Deadline)
      and then (if Ctx.State in Audio_Idle | Audio_Suspended | Audio_Streaming
                then not Ctx.Has_Deadline)
      and then (if Ctx.State = Audio_Idle
                then Ctx.RTP_Seq = 0 and then Ctx.RTP_TS = 0
                     and then not Ctx.Stream_Has_Played
                     and then Ctx.Start_Retries = 0));

   --  Execute one explicit Audio Session transition.
   --  Proved RFC 3550 property: RTP_Seq & RTP_TS NEVER reset except on
   --  AAct_Reset_Session; resuming after Stream_Has_Played advances RTP_TS
   --  by RTP_Resume_Gap_Samples so AirPods' jitter buffer never drops audio.
   procedure Step_Audio
     (Ctx       : in out Audio_Context;
      Event     : Audio_Event;
      Now       : Timestamp_Ms;
      Action    : out Audio_Action;
      Permitted : out Boolean)
   with
      Global => null,
      Pre    => Audio_Invariant (Ctx),
      Post   => Audio_Invariant (Ctx)
                and then (if Action /= AAct_Reset_Session then
                             Ctx.RTP_Seq = Ctx'Old.RTP_Seq
                             and then (if Ctx'Old.Stream_Has_Played then
                                          Ctx.Stream_Has_Played
                                          and then (Ctx.RTP_TS = Ctx'Old.RTP_TS
                                                    or else Ctx.RTP_TS = Ctx'Old.RTP_TS + RTP_Resume_Gap_Samples)
                                       else
                                          Ctx.RTP_TS = Ctx'Old.RTP_TS))
                and then (if Action = AAct_Reset_Session then
                             Ctx.State = Audio_Idle
                             and then Ctx.RTP_Seq = 0
                             and then Ctx.RTP_TS = 0
                             and then not Ctx.Stream_Has_Played);

   --  Evaluate bounded Audio phase watchdogs.
   --  SDP timeout automatically falls back to direct AVDTP signaling;
   --  AVDTP_START retry exhaustion cleanly resets the session.
   procedure Tick_Audio
     (Ctx    : in out Audio_Context;
      Now    : Timestamp_Ms;
      Action : out Audio_Action)
   with
      Global => null,
      Pre    => Audio_Invariant (Ctx),
      Post   => Audio_Invariant (Ctx);

   --  Advance RTP sequence number and timestamp after transmitting one A2DP
   --  RTP packet carrying Sample_Frames PCM frames (e.g. 128 .. 512).
   procedure Advance_RTP_Packet
     (Ctx           : in out Audio_Context;
      Sample_Frames : Positive)
   with
      Global => null,
      Pre    => Audio_Invariant (Ctx)
                and then Ctx.State = Audio_Streaming
                and then Sample_Frames <= 2048,
      Post   => Audio_Invariant (Ctx)
                and then Ctx.State = Audio_Streaming
                and then Ctx.Stream_Has_Played
                and then Ctx.RTP_Seq = Ctx'Old.RTP_Seq + 1
                and then Ctx.RTP_TS = Ctx'Old.RTP_TS + Unsigned_32 (Sample_Frames);

   --  Map Audio_State to legacy Op_Audio_Status w0 code (0 .. 4).
   function Audio_Status_Code (S : Audio_State) return Unsigned_64 is
     (case S is
        when Audio_Idle | Audio_SDP_Wait | Audio_Sig_Wait               => 0,
        when Audio_Discovering | Audio_Getting_Caps                     => 1,
        when Audio_Configuring                                          => 2,
        when Audio_Opening | Audio_Media_Wait | Audio_Starting
           | Audio_Suspended                                            => 3,
        when Audio_Streaming                                            => 4);

   ---------------------------------------------------------------------------
   --  3. Authoritative Peer_Phase Projection (Stateless UI Source of Truth)
   ---------------------------------------------------------------------------
   function Derive_Peer_Phase
     (Radio           : Radio_Context;
      Audio           : Audio_Context;
      Peer_Addr       : BD_Addr;
      Audio_Sink_Addr : BD_Addr;
      Is_Paired       : Boolean;
      Is_Connected    : Boolean;
      Is_HID          : Boolean;
      Last_Failed     : Boolean) return Peer_Phase
   with Global => null;

end CuBit.Bluetooth_Session;
