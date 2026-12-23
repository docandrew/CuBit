------------------------------------------------------------------------------
--  CuBit Bluetooth Stack
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.Bluetooth_Session with
   SPARK_Mode => On
is
   function Radio_Deadline_For (S : Radio_State; Now : Timestamp_Ms) return Timestamp_Ms is
     (case S is
        when Radio_Scanning     => Add_Duration (Now, Scan_Timeout_Ms),
        when Radio_Sniffing_BLE => Add_Duration (Now, Sniff_Window_Ms),
        when Radio_Connecting   => Add_Duration (Now, Connect_Timeout_Ms),
        when Radio_Pairing      => Add_Duration (Now, Pair_Timeout_Ms),
        when Radio_Off | Radio_Initializing | Radio_Idle => 0);

   function Audio_Deadline_For (S : Audio_State; Now : Timestamp_Ms) return Timestamp_Ms is
     (case S is
        when Audio_SDP_Wait => Add_Duration (Now, Audio_SDP_Timeout_Ms),
        when Audio_Starting => Add_Duration (Now, Audio_Start_Timeout_Ms),
        when Audio_Sig_Wait | Audio_Discovering | Audio_Getting_Caps
           | Audio_Configuring | Audio_Opening | Audio_Media_Wait =>
          Add_Duration (Now, Audio_Phase_Timeout_Ms),
        when Audio_Idle | Audio_Suspended | Audio_Streaming => 0);

   procedure Step_Radio
     (Ctx       : in out Radio_Context;
      Event     : Radio_Event;
      Now       : Timestamp_Ms;
      Target    : BD_Addr := Null_BD_Addr;
      Action    : out Radio_Action;
      Permitted : out Boolean)
   is
      T : constant Radio_Transition := Radio_Table (Ctx.State, Event);
   begin
      Permitted := T.Permitted;
      if not T.Permitted then
         Action := RAct_None;
         return;
      end if;

      Ctx.State := T.Next;
      Action := T.Action;
      Ctx.Epoch := Ctx.Epoch + 1;

      if Is_Transient_Radio (Ctx.State) then
         Ctx.Has_Deadline := True;
         Ctx.Deadline_Ms := Radio_Deadline_For (Ctx.State, Now);
      else
         Ctx.Has_Deadline := False;
         Ctx.Deadline_Ms := 0;
      end if;

      case Ctx.State is
         when Radio_Pairing | Radio_Connecting =>
            Ctx.Target_Addr := Target;
         when Radio_Off | Radio_Initializing | Radio_Idle | Radio_Scanning | Radio_Sniffing_BLE =>
            Ctx.Target_Addr := Null_BD_Addr;
      end case;

      if T.Action in RAct_Stop_Passive_Sniff | RAct_Stop_Sniff_And_Connect then
         Ctx.Next_Sniff_Ms := Add_Duration (Now, Sniff_Cooldown_Ms);
      elsif Ctx.State = Radio_Off then
         Ctx.Next_Sniff_Ms := 0;
      end if;
   end Step_Radio;

   procedure Tick_Radio
     (Ctx            : in out Radio_Context;
      Now            : Timestamp_Ms;
      Want_BLE_Sniff : Boolean;
      Action         : out Radio_Action)
   is
      Permitted : Boolean;
   begin
      Action := RAct_None;
      if Is_Transient_Radio (Ctx.State) and then Ctx.Has_Deadline and then Now >= Ctx.Deadline_Ms then
         if Ctx.State = Radio_Sniffing_BLE then
            Step_Radio (Ctx, REv_Sniff_Timeout, Now, Null_BD_Addr, Action, Permitted);
         else
            Step_Radio (Ctx, REv_Phase_Timeout, Now, Null_BD_Addr, Action, Permitted);
         end if;
         return;
      end if;

      if Ctx.State = Radio_Idle and then Want_BLE_Sniff
        and then (Ctx.Next_Sniff_Ms = 0 or else Now >= Ctx.Next_Sniff_Ms)
      then
         Step_Radio (Ctx, REv_Start_Sniff, Now, Null_BD_Addr, Action, Permitted);
      end if;
      pragma Unreferenced (Permitted);
   end Tick_Radio;

   procedure Schedule_Soon_Sniff
     (Ctx : in out Radio_Context;
      Now : Timestamp_Ms)
   is
      Soon : constant Timestamp_Ms := Add_Duration (Now, Sniff_Initial_Delay_Ms);
   begin
      if Ctx.Next_Sniff_Ms = 0 or else Soon < Ctx.Next_Sniff_Ms then
         Ctx.Next_Sniff_Ms := Soon;
      end if;
   end Schedule_Soon_Sniff;

   procedure Reset_Audio_Fields (Ctx : in out Audio_Context)
   with
      Post => Ctx.State = Audio_Idle
              and then not Ctx.Has_Deadline
              and then Ctx.Deadline_Ms = 0
              and then Ctx.Start_Retries = 0
              and then Ctx.RTP_Seq = 0
              and then Ctx.RTP_TS = 0
              and then not Ctx.Stream_Has_Played
   is
   begin
      Ctx.State := Audio_Idle;
      Ctx.Has_Deadline := False;
      Ctx.Deadline_Ms := 0;
      Ctx.Start_Retries := 0;
      Ctx.RTP_Seq := 0;
      Ctx.RTP_TS := 0;
      Ctx.Stream_Has_Played := False;
   end Reset_Audio_Fields;

   procedure Step_Audio
     (Ctx       : in out Audio_Context;
      Event     : Audio_Event;
      Now       : Timestamp_Ms;
      Action    : out Audio_Action;
      Permitted : out Boolean)
   is
      Prev : constant Audio_State := Ctx.State;
      T    : constant Audio_Transition := Audio_Table (Prev, Event);
   begin
      Permitted := T.Permitted;
      if not T.Permitted then
         Action := AAct_None;
         return;
      end if;

      Ctx.Epoch := Ctx.Epoch + 1;

      --  Bounded retry guard on AVDTP_START rejection/timeout: after
      --  Max_Start_Retries consecutive failures, cleanly reset the session
      --  instead of looping forever.
      if Prev = Audio_Starting and then Event in AEv_Start_Reject | AEv_Phase_Timeout then
         if Ctx.Start_Retries = Max_Start_Retries then
            Reset_Audio_Fields (Ctx);
            Action := AAct_Reset_Session;
            return;
         else
            Ctx.Start_Retries := Ctx.Start_Retries + 1;
            Ctx.State := Audio_Suspended;
            Ctx.Has_Deadline := False;
            Ctx.Deadline_Ms := 0;
            Action := AAct_None;
            return;
         end if;
      end if;

      if T.Action = AAct_Reset_Session then
         Reset_Audio_Fields (Ctx);
         Action := AAct_Reset_Session;
         return;
      end if;

      Ctx.State := T.Next;
      Action := T.Action;

      if Is_Transient_Audio (Ctx.State) then
         Ctx.Has_Deadline := True;
         Ctx.Deadline_Ms := Audio_Deadline_For (Ctx.State, Now);
      else
         Ctx.Has_Deadline := False;
         Ctx.Deadline_Ms := 0;
      end if;

      if Ctx.State = Audio_Streaming then
         Ctx.Start_Retries := 0;
         if Ctx.Stream_Has_Played then
            Ctx.RTP_TS := Ctx.RTP_TS + RTP_Resume_Gap_Samples;
         end if;
      end if;
   end Step_Audio;

   procedure Tick_Audio
     (Ctx    : in out Audio_Context;
      Now    : Timestamp_Ms;
      Action : out Audio_Action)
   is
      Permitted : Boolean;
   begin
      Action := AAct_None;
      if Is_Transient_Audio (Ctx.State) and then Ctx.Has_Deadline and then Now >= Ctx.Deadline_Ms then
         Step_Audio (Ctx, AEv_Phase_Timeout, Now, Action, Permitted);
         pragma Unreferenced (Permitted);
      end if;
   end Tick_Audio;

   procedure Advance_RTP_Packet
     (Ctx           : in out Audio_Context;
      Sample_Frames : Positive)
   is
   begin
      Ctx.RTP_Seq := Ctx.RTP_Seq + 1;
      Ctx.RTP_TS := Ctx.RTP_TS + Unsigned_32 (Sample_Frames);
      Ctx.Stream_Has_Played := True;
   end Advance_RTP_Packet;

   function Derive_Peer_Phase
     (Radio           : Radio_Context;
      Audio           : Audio_Context;
      Peer_Addr       : BD_Addr;
      Audio_Sink_Addr : BD_Addr;
      Is_Paired       : Boolean;
      Is_Connected    : Boolean;
      Is_HID          : Boolean;
      Last_Failed     : Boolean) return Peer_Phase
   is
      Is_Target : constant Boolean :=
        not Is_Zero (Peer_Addr) and then Peer_Addr = Radio.Target_Addr;
      Is_Audio_Peer : constant Boolean :=
        not Is_Zero (Peer_Addr) and then Peer_Addr = Audio_Sink_Addr;
   begin
      if Is_Connected then
         if Is_Audio_Peer then
            case Audio.State is
               when Audio_Streaming =>
                  return Peer_Connected_Audio;
               when Audio_Suspended =>
                  return Peer_Audio_Suspended;
               when Audio_SDP_Wait .. Audio_Starting =>
                  return Peer_Configuring_Audio;
               when Audio_Idle =>
                  null;
            end case;
         end if;
         if Is_HID then
            return Peer_Connected_HID;
         end if;
         return Peer_Connected_Generic;
      end if;

      if Is_Target then
         if Radio.State = Radio_Pairing then
            return Peer_Pairing;
         elsif Radio.State = Radio_Connecting then
            return Peer_Connecting;
         end if;
      end if;

      if Last_Failed then
         return Peer_Failed;
      elsif Is_Paired then
         return Peer_Paired;
      else
         return Peer_Discovered;
      end if;
   end Derive_Peer_Phase;

end CuBit.Bluetooth_Session;
