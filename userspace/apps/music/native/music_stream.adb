------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Implementation of Music_Stream: background tls.svc Ogg-FLAC decoder +
--  phase-continuous 48 kHz resampler + lock-free 5.46 s stereo PCM ring +
--  dedicated 2 ms CuBit.Audio feeder thread (zero underruns).
------------------------------------------------------------------------------
pragma Ada_2022;
with System;
with System.Storage_Elements; use System.Storage_Elements;
with CuBit.Atomics;
with CuBit.Audio_Codecs.MP3;
with CuBit.Deadlines;
with CuBit.Futex_Locks;
with CuBit.Kernel_ABI;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Monotonic;
with CuBit.Owned_Reservations;
with CuBit.Process_Calls;
with CuBit.Thread_Areas;
with CuBit.TLS_Protocol;
with CuBit.Waits;
with Music_PCM_Ring;

package body Music_Stream is
   use ASCII;
   package AC  renames CuBit.Audio_Codecs;
   package ABI renames CuBit.Kernel_ABI;
   package H   renames CuBit.Handles;
   use type H.Endpoint, CuBit.Audio.StreamHandle;

   --  Thread stacks (each with a guard page at bottom; large decode workspaces
   --  live in static package storage below so stacks stay lean).
   Audio_Stack_Bytes    : constant := 131_072;
   Net_Stack_Bytes      : constant := 131_072;
   Stack_Alignment      : constant := 16;
   Return_Address_Bytes : constant := 8;

   --  Mixer ring parameters (proven zero-underrun under QEMU in Neon_Audio):
   --  Mixer ring holds 2,048 stereo frames (42.67 ms); keep 1,792 frames
   --  (~37.3 ms) queued by waking every 2 ms.
   AUDIO_TARGET_FRAMES  : constant := 1_792;
   AUDIO_CHUNK_MAX      : constant := 512;
   AUDIO_INTERVAL_MS    : constant := 2;
   AUDIO_IDLE_MS        : constant := 20;

   --  Lock-free SPSC stereo PCM ring buffer: 262,144 frames (~5.461 s @ 48 kHz;
   --  1 MiB static BSS).
   PCM_RING_FRAMES      : constant := Music_PCM_Ring.PCM_RING_FRAMES;
   --  Pre-buffer 1,500 ms (72,000 stereo frames) before opening the audio gate
   --  so playback tolerates transient network stalls without underrun drops.
   PREBUFFER_FRAMES     : constant := Music_PCM_Ring.PREBUFFER_FRAMES;

   --  TLS shared loan buffer (4 pages = 16 KiB).
   TLS_LOAN_PAGES       : constant := 4;
   TLS_LOAN_BYTES       : constant := TLS_LOAN_PAGES * 4096;
   TLS_OPEN_TIMEOUT_MS  : constant := 8_000;
   TLS_READ_TIMEOUT_MS  : constant := 6_000;

   --  Shared endpoints & thread handles.
   TLS_EP     : H.Endpoint := H.No_Endpoint;
   Out_Stream : CuBit.Audio.StreamHandle := CuBit.Audio.NULL_STREAM;

   Exit_Word_Audio : aliased CuBit.Futex_Locks.Word := 1;
   Exit_Word_Net   : aliased CuBit.Futex_Locks.Word := 1;

   State_Lock : CuBit.Futex_Locks.Mutex;
   Net_Wake   : CuBit.Futex_Locks.Event;

   Stopping   : Boolean := False with Atomic;
   Started    : Boolean := False with Atomic;

   --  Desired playback / stream generation (bumped on every Tune or Stop).
   Stream_Gen : aliased Unsigned_32 := 0;
   Want_Live  : Boolean := False with Atomic;
   Paused_Flg : Boolean := False with Atomic;
   Net_State  : Stream_State := State_Idle with Atomic;

   --  Target URL parts (guarded by State_Lock).
   Target_Host     : String (1 .. 128) := [others => ' '];
   Target_Host_Len : Natural := 0;
   Target_Port     : Positive := 443;
   Target_Path     : String (1 .. 128) := [others => ' '];
   Target_Path_Len : Natural := 0;

   --  Error & live metadata exchange (guarded by State_Lock).
   Pending_Meta   : Boolean := False;
   Meta_Artist    : AC.Text_64;
   Meta_Title     : AC.Text_64;
   Last_Err       : AC.Text_64;

   --  DSP controls (UI writes under State_Lock, Audio thread reads under State_Lock).
   DSP_EQ_Enabled : Boolean := True;
   DSP_EQ_Preamp  : AC.EQ_Slider_Level := 12;
   DSP_EQ_Bands   : AC.EQ_Band_Array := [others => 12];
   DSP_EQ_Preset  : AC.EQ_Preset := AC.Preset_Flat;
   DSP_Volume_Pct : Natural := 82;
   DSP_Muted      : Boolean := False;
   DSP_Balance    : Natural := 50;

   --  Published telemetry from Audio thread (guarded by State_Lock / Atomic).
   Pub_Spectrum   : AC.Spectrum_State;
   Pub_Underruns  : Unsigned_32 := 0 with Atomic;

   --  Lock-free SPSC stereo PCM ring (Producer = Net thread, Consumer = Audio thread).
   Ring_PCM        : Music_PCM_Ring.PCM_Storage := [others => 0];
   Ring_Write      : aliased Unsigned_32 := 0;
   Ring_Read       : aliased Unsigned_32 := 0;
   --  Ring generation so the Audio thread only drains frames belonging to the
   --  current Stream_Gen (prevents stale audio bursts across station switches).
   Ring_Gen        : aliased Unsigned_32 := 0;
   Consumer_In_Pop : aliased Unsigned_32 := 0;

   --  Static BSS workspaces owned exclusively by Net_Decode_Loop.
   Net_Work    : AC.FLAC_Workspace;
   Net_Demux   : AC.Ogg_FLAC_Demuxer;
   Net_Resamp  : AC.Stream_Resampler;
   Net_Raw_PCM : AC.PCM_Buffer (0 .. AC.FLAC_Max_Block * 2 - 1) := [others => 0];
   Net_Out_PCM : AC.PCM_Buffer (0 .. 19_199) := [others => 0];
   Net_MP3_Buf : AC.Byte_Array (1 .. 16_384) := [others => 0];
   Net_MP3_Len : Natural := 0;
   Net_Hdr_Buf : String (1 .. 2_048) := [others => ' '];
   Net_ICY_Buf : String (1 .. 4_096) := [others => ' '];

   --  Static BSS workspaces owned exclusively by Audio_Feeder_Loop.
   Audio_EQ    : AC.EQ_State;
   Audio_Spec  : AC.Spectrum_State;
   Audio_Chunk : AC.PCM_Buffer (0 .. AUDIO_CHUNK_MAX * 2 - 1) := [others => 0];

   function Ring_Count return Natural is
      W1, R, W2 : Unsigned_32;
      G         : constant Unsigned_32 :=
        CuBit.Atomics.Load_Acquire_32 (Ring_Gen'Address);
      Cur_G     : constant Unsigned_32 :=
        CuBit.Atomics.Load_Acquire_32 (Stream_Gen'Address);
   begin
      if G = 0 or else G /= Cur_G then
         return 0;
      end if;
      for Attempt in 1 .. 4 loop
         W1 := CuBit.Atomics.Load_Acquire_32 (Ring_Write'Address);
         R  := CuBit.Atomics.Load_Acquire_32 (Ring_Read'Address);
         W2 := CuBit.Atomics.Load_Acquire_32 (Ring_Write'Address);
         exit when W1 = W2;
      end loop;
      if W2 - R > Unsigned_32 (PCM_RING_FRAMES) then
         return 0;
      end if;
      return Music_PCM_Ring.Buffered_Frames (W2, R);
   end Ring_Count;

   procedure Set_Error (Msg : String) is
   begin
      debugPrint ("music-app: stream error: " & Msg & LF);
      CuBit.Futex_Locks.Lock (State_Lock);
      AC.Set_Text (Last_Err, Msg);
      CuBit.Futex_Locks.Unlock (State_Lock);
      Net_State := State_Error;
   end Set_Error;

   procedure Publish_Meta (Artist, Title : String) is
   begin
      CuBit.Futex_Locks.Lock (State_Lock);
      AC.Set_Text (Meta_Artist, Artist);
      AC.Set_Text (Meta_Title, Title);
      Pending_Meta := True;
      CuBit.Futex_Locks.Unlock (State_Lock);
   end Publish_Meta;

   --  Push decoded 48 kHz stereo PCM into the lock-free ring with gentle
   --  backpressure if the ring is full (sleeping 10 ms at a time).
   procedure Push_PCM_To_Ring (Buf : AC.PCM_Buffer; Frames : Natural; My_Gen : Unsigned_32) is
      Pos    : Natural := 0;
      Ignore : Unsigned_64;
      pragma Unreferenced (Ignore);
   begin
      while Pos < Frames loop
         exit when Stopping
           or else CuBit.Atomics.Load_Acquire_32 (Stream_Gen'Address) /= My_Gen
           or else not Want_Live;
         declare
            W     : constant Unsigned_32 :=
              CuBit.Atomics.Load_Acquire_32 (Ring_Write'Address);
            R     : constant Unsigned_32 :=
              CuBit.Atomics.Load_Acquire_32 (Ring_Read'Address);
            Space : constant Natural := Music_PCM_Ring.Free_Frames (W, R);
            Take  : constant Natural := Natural'Min (Space, Frames - Pos);
         begin
            if Take = 0 then
               Ignore := CuBit.Waits.Sleep_For (10);
            else
               for K in 0 .. Take - 1 loop
                  declare
                     Src : constant Natural := (Pos + K) * 2;
                  begin
                     Music_PCM_Ring.Write_Frame
                       (Ring_PCM,
                        W + Unsigned_32 (K),
                        Buf (Src),
                        Buf (Src + 1));
                  end;
               end loop;
               CuBit.Atomics.Store_Release_32 (Ring_Write'Address, W + Unsigned_32 (Take));
               Pos := Pos + Take;
            end if;
         end;
      end loop;
   end Push_PCM_To_Ring;

   --  Copy Audio_Chunk (0 .. Frames*2 - 1) into a CuBit.Audio BufferSpan.
   procedure Copy_Span (Span : CuBit.Audio.BufferSpan; From_Frame : Natural) is
   begin
      if Span.frames = 0 then
         return;
      end if;
      for F in 0 .. Span.frames - 1 loop
         declare
            Pair : array (0 .. 1) of Integer_16
              with Import, Address => Span.address + Storage_Offset (F * 4);
            Idx  : constant Natural := (From_Frame + F) * 2;
         begin
            Pair (0) := Audio_Chunk (Idx);
            Pair (1) := Audio_Chunk (Idx + 1);
         end;
      end loop;
   end Copy_Span;

   --  Dedicated 2 ms Audio Feeder Thread.
   procedure Audio_Feeder_Loop (Argument : Unsigned_64) with Convention => C, No_Return;
   procedure Audio_Feeder_Loop (Argument : Unsigned_64) is
      pragma Unreferenced (Argument);
      use type Music_PCM_Ring.Gate_State;
      Stream_Active : Boolean := False;
      Gate          : Music_PCM_Ring.Gate_State := Music_PCM_Ring.Buffering;
      Active_Gen    : Unsigned_32 := 0;
      Spec_Tick     : Natural := 0;
      Ignore        : Unsigned_64;
      pragma Unreferenced (Ignore);
   begin
      loop
         exit when Stopping;

         if Out_Stream = CuBit.Audio.NULL_STREAM then
            Ignore := CuBit.Waits.Sleep_For (AUDIO_IDLE_MS);
         else
            declare
               Cur_Gen : constant Unsigned_32 :=
                 CuBit.Atomics.Load_Acquire_32 (Stream_Gen'Address);
               Live    : constant Boolean := Want_Live;
               Paused  : constant Boolean := Paused_Flg;
            begin
               --  Handle generation change (new station or stop).
               if Cur_Gen /= Active_Gen then
                  Active_Gen := Cur_Gen;
                  Gate       := Music_PCM_Ring.Buffering;
                  if Stream_Active then
                     CuBit.Audio.stop (Out_Stream);
                     Stream_Active := False;
                  end if;
                  AC.Decay_Spectrum (Audio_Spec);
                  CuBit.Futex_Locks.Lock (State_Lock);
                  Pub_Spectrum := Audio_Spec;
                  CuBit.Futex_Locks.Unlock (State_Lock);
               end if;

               if not Live or else Paused then
                  if Stream_Active then
                     if Paused and then Live then
                        CuBit.Audio.pause (Out_Stream);
                     else
                        CuBit.Audio.stop (Out_Stream);
                     end if;
                     Stream_Active := False;
                  end if;
                  Ignore := CuBit.Waits.Sleep_For (AUDIO_IDLE_MS);
               else
                  --  Check pre-buffer gate before opening audio output.
                  declare
                     R_Gen : constant Unsigned_32 :=
                       CuBit.Atomics.Load_Acquire_32 (Ring_Gen'Address);
                     W_Now : constant Unsigned_32 :=
                       (if R_Gen = Cur_Gen and then R_Gen /= 0
                        then CuBit.Atomics.Load_Acquire_32 (Ring_Write'Address) else 0);
                     R_Now : constant Unsigned_32 :=
                       (if R_Gen = Cur_Gen and then R_Gen /= 0
                        then CuBit.Atomics.Load_Acquire_32 (Ring_Read'Address) else 0);
                     Avail : constant Music_PCM_Ring.Frame_Count :=
                       (if R_Gen = Cur_Gen and then R_Gen /= 0
                        then Music_PCM_Ring.Buffered_Frames (W_Now, R_Now) else 0);
                  begin
                     if Gate = Music_PCM_Ring.Buffering then
                        declare
                           Can_Emit : Boolean := False;
                           Dummy_U  : Unsigned_32 := 0;
                        begin
                           Music_PCM_Ring.Evaluate_Gate (Gate, Avail, Dummy_U, Can_Emit);
                           if Can_Emit then
                              Net_State := State_Live;
                           else
                              if Stream_Active then
                                 CuBit.Audio.pause (Out_Stream);
                                 Stream_Active := False;
                              end if;
                              Ignore := CuBit.Waits.Sleep_For (10);
                           end if;
                        end;
                     end if;

                     if Gate = Music_PCM_Ring.Live then
                        if Net_State /= State_Live then
                           Net_State := State_Live;
                        end if;
                        if not Stream_Active then
                           CuBit.Audio.start (Out_Stream);
                           Stream_Active := True;
                        end if;

                        --  Snapshot live EQ/volume/balance (keeping filter memory intact).
                        declare
                           Vol_P : Natural;
                           Muted : Boolean;
                           Bal   : Natural;
                        begin
                           CuBit.Futex_Locks.Lock (State_Lock);
                           Audio_EQ.Enabled := DSP_EQ_Enabled;
                           Audio_EQ.Preamp  := DSP_EQ_Preamp;
                           Audio_EQ.Bands   := DSP_EQ_Bands;
                           Audio_EQ.Preset  := DSP_EQ_Preset;
                           Vol_P            := DSP_Volume_Pct;
                           Muted            := DSP_Muted;
                           Bal              := DSP_Balance;
                           CuBit.Futex_Locks.Unlock (State_Lock);

                           --  Top up mixer ring to AUDIO_TARGET_FRAMES (~37.3 ms).
                           for Round in 1 .. 4 loop
                              exit when CuBit.Atomics.Load_Acquire_32 (Stream_Gen'Address) /= Cur_Gen;
                              declare
                                 Stat : constant CuBit.Audio.Stream_Statistics :=
                                   CuBit.Audio.Statistics (Out_Stream);
                                 Wanted, Frames : Natural;
                                 Res            : CuBit.Audio.WriteReservation;
                                 Committed      : Boolean := False;
                              begin
                                 exit when not Stat.Valid;
                                 Pub_Underruns := Stat.Underruns;
                                 exit when Stat.Queued_Frames >= AUDIO_TARGET_FRAMES;

                                 Wanted := Natural'Min
                                   (AUDIO_CHUNK_MAX, AUDIO_TARGET_FRAMES - Stat.Queued_Frames);

                                 --  Check available frames in our SPSC ring.
                                 declare
                                    G_Now : constant Unsigned_32 :=
                                      CuBit.Atomics.Load_Acquire_32 (Ring_Gen'Address);
                                    R_Cur : constant Unsigned_32 :=
                                      CuBit.Atomics.Load_Acquire_32 (Ring_Read'Address);
                                    W_Cur : constant Unsigned_32 :=
                                      CuBit.Atomics.Load_Acquire_32 (Ring_Write'Address);
                                    Have  : constant Music_PCM_Ring.Frame_Count :=
                                      (if G_Now = Cur_Gen and then G_Now /= 0
                                       then Music_PCM_Ring.Buffered_Frames (W_Cur, R_Cur) else 0);
                                 begin
                                    if Have = 0 then
                                       --  Network stall: re-enter buffering cleanly (silence, no buzz).
                                       Gate := Music_PCM_Ring.Buffering;
                                       if G_Now = Cur_Gen and then Net_State = State_Live then
                                          Net_State := State_Buffering;
                                       end if;
                                       exit;
                                    end if;

                                    Wanted := Natural'Min (Wanted, Have);
                                    Res := CuBit.Audio.reserveWrite (Out_Stream, Wanted);
                                    exit when not CuBit.Audio.isReservationValid (Res);
                                    Frames := CuBit.Audio.reservedFrames (Res);
                                    if Frames = 0 then
                                       CuBit.Audio.cancelWrite (Res);
                                       exit;
                                    end if;

                                    --  Pop Frames from SPSC ring into Audio_Chunk under Seq_Cst fence.
                                    CuBit.Atomics.Store_32
                                      (Consumer_In_Pop'Address, 1, CuBit.Atomics.Seq_Cst);
                                    if CuBit.Atomics.Load_Acquire_32 (Ring_Gen'Address) /= Cur_Gen
                                      or else CuBit.Atomics.Load_Acquire_32 (Stream_Gen'Address) /= Cur_Gen
                                    then
                                       CuBit.Atomics.Store_Release_32 (Consumer_In_Pop'Address, 0);
                                       CuBit.Audio.cancelWrite (Res);
                                       Gate := Music_PCM_Ring.Buffering;
                                       exit;
                                    end if;

                                    for K in 0 .. Frames - 1 loop
                                       Music_PCM_Ring.Read_Frame
                                         (Ring_PCM,
                                          R_Cur + Unsigned_32 (K),
                                          Audio_Chunk (K * 2),
                                          Audio_Chunk (K * 2 + 1));
                                    end loop;
                                    CuBit.Atomics.Store_Release_32
                                      (Ring_Read'Address, R_Cur + Unsigned_32 (Frames));
                                    CuBit.Atomics.Store_Release_32 (Consumer_In_Pop'Address, 0);

                                    --  Apply zero-alloc 10-band EQ + volume + balance.
                                    AC.Process_EQ_And_Gain
                                      (Audio_EQ, Audio_Chunk, Frames,
                                       (if Muted then 0 else Vol_P), Bal);

                                    --  Copy into mixer shared ring spans & commit.
                                    declare
                                       S1 : constant CuBit.Audio.BufferSpan :=
                                         CuBit.Audio.firstSpan (Res);
                                       S2 : constant CuBit.Audio.BufferSpan :=
                                         CuBit.Audio.secondSpan (Res);
                                    begin
                                       Copy_Span (S1, 0);
                                       Copy_Span (S2, S1.frames);
                                    end;
                                    CuBit.Audio.commitWrite (Out_Stream, Res, Frames, Committed);
                                    exit when not Committed;

                                    --  Update 16-band spectrum analyzer (~every 4 chunks -> ~60 Hz).
                                    Spec_Tick := Spec_Tick + 1;
                                    if Spec_Tick >= 3 then
                                       Spec_Tick := 0;
                                       AC.Analyze_Spectrum (Audio_Spec, Audio_Chunk, Frames);
                                       CuBit.Futex_Locks.Lock (State_Lock);
                                       Pub_Spectrum := Audio_Spec;
                                       CuBit.Futex_Locks.Unlock (State_Lock);
                                    end if;
                                 end;
                              end;
                           end loop;
                        end;

                        Ignore := CuBit.Waits.Sleep_For (AUDIO_INTERVAL_MS);
                     end if;
                  end;
               end if;
            end;
         end if;
      end loop;

      if Out_Stream /= CuBit.Audio.NULL_STREAM then
         CuBit.Audio.stop (Out_Stream);
      end if;
      CuBit.Thread_Areas.Exit_Thread;
   end Audio_Feeder_Loop;

   function Trim_Nat (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      return S (S'First + 1 .. S'Last);
   end Trim_Nat;

   function To_Lower_Char (C : Character) return Character is
     (if C in 'A' .. 'Z' then Character'Val (Character'Pos (C) + 32) else C);

   function Contains_CI (Hay, Needle : String) return Boolean is
   begin
      if Needle'Length = 0 or else Needle'Length > Hay'Length then
         return False;
      end if;
      for I in Hay'First .. Hay'Last - Needle'Length + 1 loop
         declare
            OK : Boolean := True;
         begin
            for J in 0 .. Needle'Length - 1 loop
               if To_Lower_Char (Hay (I + J)) /= To_Lower_Char (Needle (Needle'First + J)) then
                  OK := False;
                  exit;
               end if;
            end loop;
            if OK then
               return True;
            end if;
         end;
      end loop;
      return False;
   end Contains_CI;

   procedure Parse_URL_Parts
     (URL      : String;
      Host     : out String;
      Host_Len : out Natural;
      Port     : out Positive;
      Path     : out String;
      Path_Len : out Natural;
      OK       : out Boolean)
   is
      Start_Idx : Natural := URL'First;
      Slash_Idx : Natural := 0;
      Colon_Idx : Natural := 0;
   begin
      Host     := [others => ' '];
      Host_Len := 0;
      Port     := 443;
      Path     := [others => ' '];
      Path_Len := 0;
      OK       := False;

      if URL'Length > 8 and then URL (URL'First .. URL'First + 7) = "https://" then
         Start_Idx := URL'First + 8;
      elsif URL'Length > 7 and then URL (URL'First .. URL'First + 6) = "http://" then
         Start_Idx := URL'First + 7;
      end if;

      for I in Start_Idx .. URL'Last loop
         if URL (I) = '/' then
            Slash_Idx := I;
            exit;
         end if;
      end loop;

      declare
         Host_Port : constant String :=
           (if Slash_Idx > Start_Idx then URL (Start_Idx .. Slash_Idx - 1)
            elsif Slash_Idx = 0 then URL (Start_Idx .. URL'Last)
            else "");
         Path_Str  : constant String :=
           (if Slash_Idx > 0 then URL (Slash_Idx .. URL'Last) else "/");
      begin
         if Host_Port'Length = 0 then
            return;
         end if;
         for I in reverse Host_Port'Range loop
            if Host_Port (I) = ':' then
               Colon_Idx := I;
               exit;
            end if;
         end loop;

         declare
            H_Only : constant String :=
              (if Colon_Idx > Host_Port'First then Host_Port (Host_Port'First .. Colon_Idx - 1)
               else Host_Port);
         begin
            if H_Only'Length = 0 then
               return;
            end if;
            if Colon_Idx > Host_Port'First and then Colon_Idx < Host_Port'Last then
               declare
                  P_Val : Natural := 0;
                  Valid : Boolean := True;
               begin
                  for C of Host_Port (Colon_Idx + 1 .. Host_Port'Last) loop
                     if C not in '0' .. '9' or else P_Val > 6553 then
                        Valid := False;
                        exit;
                     end if;
                     P_Val := P_Val * 10 + (Character'Pos (C) - Character'Pos ('0'));
                  end loop;
                  if Valid and then P_Val in 1 .. 65_535 then
                     Port := P_Val;
                  end if;
               end;
            end if;

            Host_Len := Natural'Min (Host'Length, H_Only'Length);
            Host (Host'First .. Host'First + Host_Len - 1) :=
              H_Only (H_Only'First .. H_Only'First + Host_Len - 1);
            Path_Len := Natural'Min (Path'Length, Path_Str'Length);
            Path (Path'First .. Path'First + Path_Len - 1) :=
              Path_Str (Path_Str'First .. Path_Str'First + Path_Len - 1);
            OK := True;
         end;
      end;
   end Parse_URL_Parts;

   procedure Extract_Location_Header
     (Headers : String;
      Loc     : out String;
      Loc_Len : out Natural)
   is
      Pos : Natural := Headers'First;
   begin
      Loc     := [others => ' '];
      Loc_Len := 0;
      while Pos <= Headers'Last loop
         declare
            Line_End : Natural := Pos;
         begin
            while Line_End <= Headers'Last and then Headers (Line_End) /= LF and then Headers (Line_End) /= CR loop
               Line_End := Line_End + 1;
            end loop;
            declare
               Line : constant String := Headers (Pos .. Line_End - 1);
            begin
               if Line'Length > 9 and then Contains_CI (Line (Line'First .. Line'First + 8), "location:") then
                  declare
                     S : Natural := Line'First + 9;
                  begin
                     while S <= Line'Last and then (Line (S) = ' ' or else Line (S) = HT) loop
                        S := S + 1;
                     end loop;
                     if S <= Line'Last then
                        Loc_Len := Natural'Min (Loc'Length, Line'Last - S + 1);
                        Loc (Loc'First .. Loc'First + Loc_Len - 1) := Line (S .. S + Loc_Len - 1);
                        return;
                     end if;
                  end;
               end if;
            end;
            Pos := Line_End + 1;
         end;
      end loop;
   end Extract_Location_Header;

   --  Stream one live HTTPS Ogg-FLAC or MP3+ICY session over tls.svc until
   --  stopped, station-switched, or EOF/error (follows up to 3 HTTP redirects).
   procedure Stream_One_Session
     (Init_Host : String;
      Init_Port : Positive;
      Init_Path : String;
      My_Gen    : Unsigned_32)
   is
      type Stream_Codec is (Codec_Auto, Codec_Ogg_FLAC, Codec_MP3);

      Cur_Host     : String (1 .. 128) := [others => ' '];
      Cur_Host_Len : Natural := Natural'Min (128, Init_Host'Length);
      Cur_Port     : Positive := Init_Port;
      Cur_Path     : String (1 .. 128) := [others => ' '];
      Cur_Path_Len : Natural := Natural'Min (128, Init_Path'Length);

      function Make_Deadline (Ms : Unsigned_64) return Unsigned_64 is
        (CuBit.Deadlines.Kernel_Word
           (CuBit.Deadlines.At_Monotonic (CuBit.Monotonic.Milliseconds + Ms)));

      procedure Push_Decoded_Frames (Raw_F : Natural; Rate : Natural) is
         Out_F : Natural := 0;
      begin
         if Raw_F = 0 then
            return;
         end if;
         if Rate = 48_000 then
            Push_PCM_To_Ring (Net_Raw_PCM, Raw_F, My_Gen);
         else
            AC.Resample_Stereo_Stream
              (R          => Net_Resamp,
               Src        => Net_Raw_PCM,
               Src_Frames => Raw_F,
               Src_Rate   => (if Rate > 0 then Rate else 44_100),
               Dst        => Net_Out_PCM,
               Dst_Rate   => 48_000,
               Dst_Frames => Out_F);
            if Out_F > 0 then
               Push_PCM_To_Ring (Net_Out_PCM, Out_F, My_Gen);
            end if;
         end if;
      end Push_Decoded_Frames;
   begin
      if TLS_EP = H.No_Endpoint then
         Set_Error ("TLS service unavailable");
         return;
      end if;

      Cur_Host (1 .. Cur_Host_Len) := Init_Host (Init_Host'First .. Init_Host'First + Cur_Host_Len - 1);
      Cur_Path (1 .. Cur_Path_Len) := Init_Path (Init_Path'First .. Init_Path'First + Cur_Path_Len - 1);

      for Hop in 1 .. 4 loop
         exit when Stopping
           or else CuBit.Atomics.Load_Acquire_32 (Stream_Gen'Address) /= My_Gen
           or else not Want_Live;
         declare
            Host      : constant String := Cur_Host (1 .. Cur_Host_Len);
            Path      : constant String := Cur_Path (1 .. Cur_Path_Len);
            Port_S    : constant String := Trim_Nat (Cur_Port);
            Scheme    : constant String := Host & ":" & Port_S;
            Host_Hdr  : constant String := (if Cur_Port = 443 then Host else Scheme);
            HTTP_Req  : constant String :=
              "GET " & Path & " HTTP/1.1" & CR & LF
              & "Host: " & Host_Hdr & CR & LF
              & "User-Agent: CuBit-Amp/1.0 (+https://cubit-os.com)" & CR & LF
              & "Icy-MetaData: 1" & CR & LF
              & "Accept: audio/mpeg, audio/ogg, application/ogg, audio/flac, */*" & CR & LF
              & "Connection: close" & CR & LF & CR & LF;
            Transfer  : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
            Loan_OK   : Boolean := False;
            Msg       : Message;
            Tag       : MessageTag;
            Chan      : Unsigned_64 := 0;
            Opened    : Boolean := False;
            Redirected : Boolean := False;

            Headers_Done    : Boolean := False;
            Logged_First_Fr : Boolean := False;
            CRLF_State      : Natural range 0 .. 4 := 0;
            Hdr_Len         : Natural := 0;
            Status_Code     : Natural := 0;
            Codec           : Stream_Codec := Codec_Auto;
            Sniff_Buf       : AC.Byte_Array (1 .. 4) := [others => 0];
            Sniff_Len       : Natural := 0;

            --  ICY inline metadata de-interleaver state.
            ICY_Info        : AC.ICY_Header_Info;
            Meta_Int        : Natural := 0;
            Meta_Audio_Rem  : Natural := 0;
            In_ICY_Len_Byte : Boolean := False;
            ICY_Block_Rem   : Natural := 0;
            ICY_Block_Len   : Natural := 0;

            procedure Close_This_Channel is
            begin
               if Opened then
                  Msg := NULL_MESSAGE;
                  Msg.tag := (label => CuBit.TLS_Protocol.Shut_Operation,
                              length => 1, protocol => 0, ipc => <>, reserved => 0);
                  Msg.words (0) := Chan;
                  declare
                     Ignore : MessageTag;
                  begin
                     Ignore := capCall (TLS_EP, Msg, Make_Deadline (1_000));
                     pragma Unreferenced (Ignore);
                  end;
                  Opened := False;
               end if;
               CuBit.Memory_Loans.Close (Transfer);
            end Close_This_Channel;

            procedure Feed_Audio_Byte (B : Unsigned_8) is
               Pkt_Ready, Is_Audio : Boolean := False;
            begin
               if Codec = Codec_Auto then
                  Sniff_Len := Sniff_Len + 1;
                  Sniff_Buf (Sniff_Len) := B;
                  if Sniff_Len < 4 then
                     return;
                  end if;
                  if Sniff_Buf (1) = Character'Pos ('O')
                    and then Sniff_Buf (2) = Character'Pos ('g')
                    and then Sniff_Buf (3) = Character'Pos ('g')
                    and then Sniff_Buf (4) = Character'Pos ('S')
                  then
                     Codec := Codec_Ogg_FLAC;
                     debugPrint ("music-app: auto-detected Ogg-FLAC stream" & LF);
                  else
                     Codec := Codec_MP3;
                     debugPrint ("music-app: auto-detected MP3 stream" & LF);
                  end if;
                  for K in 1 .. 4 loop
                     Feed_Audio_Byte (Sniff_Buf (K));
                  end loop;
                  return;
               end if;

               if Codec = Codec_Ogg_FLAC then
                  AC.Ogg_Feed_Byte (Net_Demux, B, Pkt_Ready, Is_Audio);
                  if Pkt_Ready then
                     if Net_Demux.Meta_Changed then
                        Net_Demux.Meta_Changed := False;
                        Publish_Meta (AC.Image (Net_Demux.Artist), AC.Image (Net_Demux.Title));
                     end if;
                     if Is_Audio then
                        declare
                           Raw_F  : Natural := 0;
                           Rate   : Natural := 0;
                           Dec_OK : Boolean := False;
                        begin
                           AC.Decode_FLAC_Frame
                             (Work         => Net_Work,
                              Frame        => Net_Demux.Packet (1 .. Net_Demux.Packet_Len),
                              Default_Rate => Net_Demux.Sample_Rate,
                              Default_BPS  => Net_Demux.Bits_Per_Samp,
                              Out_PCM      => Net_Raw_PCM,
                              Frames_Out   => Raw_F,
                              Sample_Rate  => Rate,
                              OK           => Dec_OK);
                           if Dec_OK and then Raw_F > 0 then
                              if not Logged_First_Fr then
                                 Logged_First_Fr := True;
                                 debugPrint
                                   ("music-app: decoded first FLAC frame ("
                                    & Natural'Image (Raw_F) & " frames @"
                                    & Natural'Image (Rate) & " Hz)" & LF);
                              end if;
                              Push_Decoded_Frames (Raw_F, Rate);
                           end if;
                        end;
                     end if;
                  end if;
               else
                  --  Codec_MP3: accumulate into 16 KiB staging buffer and decode with
                  --  >= 4 KiB lookahead so nanomp3-core validates frame consistency.
                  if Net_MP3_Len < Net_MP3_Buf'Last then
                     Net_MP3_Len := Net_MP3_Len + 1;
                     Net_MP3_Buf (Net_MP3_Len) := B;
                  end if;
                  if Net_MP3_Len >= 6_144 then
                     declare
                        Off : Natural := 1;
                     begin
                        while Net_MP3_Len - Off + 1 >= 4_096 loop
                           exit when Stopping
                             or else CuBit.Atomics.Load_Acquire_32 (Stream_Gen'Address) /= My_Gen
                             or else not Want_Live;
                           declare
                              Used, Raw_F, Ch, Rate, BR : Natural := 0;
                           begin
                              AC.MP3.Decode_Frame
                                (Data         => Net_MP3_Buf (Off .. Net_MP3_Len),
                                 Out_PCM      => Net_Raw_PCM,
                                 Consumed     => Used,
                                 Frames_Out   => Raw_F,
                                 Channels     => Ch,
                                 Sample_Rate  => Rate,
                                 Bitrate_Kbps => BR);
                              pragma Unreferenced (Ch, BR);
                              if Used = 0 then
                                 exit;
                              end if;
                              Off := Off + Used;
                              if Raw_F > 0 then
                                 if not Logged_First_Fr then
                                    Logged_First_Fr := True;
                                    debugPrint
                                      ("music-app: decoded first MP3 frame ("
                                       & Natural'Image (Raw_F) & " frames @"
                                       & Natural'Image (Rate) & " Hz)" & LF);
                                 end if;
                                 Push_Decoded_Frames (Raw_F, Rate);
                              end if;
                           end;
                        end loop;
                        if Off > 1 then
                           declare
                              Rem_Len : constant Natural := Net_MP3_Len - Off + 1;
                           begin
                              if Rem_Len > 0 then
                                 Net_MP3_Buf (1 .. Rem_Len) := Net_MP3_Buf (Off .. Net_MP3_Len);
                              end if;
                              Net_MP3_Len := Rem_Len;
                           end;
                        end if;
                     end;
                  end if;
               end if;
            end Feed_Audio_Byte;

            procedure Feed_Payload_Byte (B : Unsigned_8) is
            begin
               if Meta_Int = 0 then
                  Feed_Audio_Byte (B);
                  return;
               end if;

               if In_ICY_Len_Byte then
                  In_ICY_Len_Byte := False;
                  ICY_Block_Rem   := Natural (B) * 16;
                  ICY_Block_Len   := 0;
                  if ICY_Block_Rem = 0 then
                     Meta_Audio_Rem := Meta_Int;
                  end if;
               elsif ICY_Block_Rem > 0 then
                  if ICY_Block_Len < Net_ICY_Buf'Last and then B /= 0 then
                     ICY_Block_Len := ICY_Block_Len + 1;
                     Net_ICY_Buf (ICY_Block_Len) := Character'Val (B);
                  end if;
                  ICY_Block_Rem := ICY_Block_Rem - 1;
                  if ICY_Block_Rem = 0 then
                     if ICY_Block_Len > 0 then
                        declare
                           Art, Tit : AC.Text_64;
                           Found    : Boolean := False;
                        begin
                           AC.Parse_ICY_Stream_Title
                             (Net_ICY_Buf (1 .. ICY_Block_Len), Art, Tit, Found);
                           if Found then
                              Publish_Meta (AC.Image (Art), AC.Image (Tit));
                           end if;
                        end;
                     end if;
                     Meta_Audio_Rem := Meta_Int;
                  end if;
               else
                  Feed_Audio_Byte (B);
                  if Meta_Audio_Rem > 1 then
                     Meta_Audio_Rem := Meta_Audio_Rem - 1;
                  else
                     Meta_Audio_Rem  := 0;
                     In_ICY_Len_Byte := True;
                  end if;
               end if;
            end Feed_Payload_Byte;

            function Parse_HTTP_Status (H : String) return Natural is
               Sp : Natural := 0;
            begin
               for I in H'Range loop
                  exit when H (I) = CR or else H (I) = LF;
                  if H (I) = ' ' then
                     Sp := I + 1;
                     exit;
                  end if;
               end loop;
               if Sp = 0 or else Sp + 2 > H'Last then
                  return 0;
               end if;
               if H (Sp) in '0' .. '9' and then H (Sp + 1) in '0' .. '9' and then H (Sp + 2) in '0' .. '9' then
                  return (Character'Pos (H (Sp)) - 48) * 100
                       + (Character'Pos (H (Sp + 1)) - 48) * 10
                       + (Character'Pos (H (Sp + 2)) - 48);
               end if;
               return 0;
            end Parse_HTTP_Status;
         begin
            Net_State := State_Connecting;
            debugPrint ("music-app: tuning https://" & Scheme & Path & LF);
            CuBit.Memory_Loans.Create_Mapped (TLS_LOAN_PAGES, Transfer, Loan_OK);
            if not Loan_OK then
               Set_Error ("TLS buffer allocation failed");
               return;
            end if;

            AC.Ogg_Reset (Net_Demux);
            AC.MP3.Reset;
            AC.Resampler_Reset (Net_Resamp);
            Net_MP3_Len := 0;

            CuBit.Atomics.Store_32 (Ring_Gen'Address, 0, CuBit.Atomics.Seq_Cst);
            while CuBit.Atomics.Load_Acquire_32 (Consumer_In_Pop'Address) /= 0 loop
               exit when Stopping
                 or else CuBit.Atomics.Load_Acquire_32 (Stream_Gen'Address) /= My_Gen
                 or else not Want_Live;
               declare
                  Ignore : constant Unsigned_64 := CuBit.Waits.Sleep_For (1);
                  pragma Unreferenced (Ignore);
               begin
                  null;
               end;
            end loop;
            if Stopping
              or else CuBit.Atomics.Load_Acquire_32 (Stream_Gen'Address) /= My_Gen
              or else not Want_Live
            then
               CuBit.Memory_Loans.Close (Transfer);
               return;
            end if;
            CuBit.Atomics.Store_Release_32 (Ring_Read'Address, 0);
            CuBit.Atomics.Store_Release_32 (Ring_Write'Address, 0);
            if CuBit.Atomics.Load_Acquire_32 (Stream_Gen'Address) = My_Gen and then Want_Live then
               CuBit.Atomics.Store_Release_32 (Ring_Gen'Address, My_Gen);
            end if;

            --  1. OP_NET_OPEN (TLS handshake via tls.svc)
            declare
               Bytes : array (0 .. Scheme'Length - 1) of Unsigned_8
                 with Import, Address => Transfer.Base;
            begin
               for I in 0 .. Scheme'Length - 1 loop
                  Bytes (I) := Unsigned_8 (Character'Pos (Scheme (Scheme'First + I)));
               end loop;
            end;

            Msg := NULL_MESSAGE;
            Msg.tag := (label    => CuBit.TLS_Protocol.Open_Operation,
                        length   => Unsigned_8 (Scheme'Length),
                        protocol => 0, ipc => <>, reserved => 0);
            Msg.words (0) := 0;
            Msg.words (1) := Unsigned_64 (TLS_LOAN_BYTES);
            Msg.words (3) := 0;
            Tag := CuBit.Memory_Loans.Call_Lending
              (TLS_EP, Msg, Transfer, Writable => True,
               Deadline => Make_Deadline (TLS_OPEN_TIMEOUT_MS));
            if Tag.label /= CuBit.TLS_Protocol.Reply_OK then
               Set_Error ("TLS connect failed to " & Scheme);
               CuBit.Memory_Loans.Close (Transfer);
               return;
            end if;
            Chan   := Msg.words (0);
            Opened := True;

            if Stopping
              or else CuBit.Atomics.Load_Acquire_32 (Stream_Gen'Address) /= My_Gen
              or else not Want_Live
            then
               Close_This_Channel;
               return;
            end if;

            --  2. OP_NET_WRITE (HTTP/1.1 GET with Icy-MetaData: 1)
            declare
               Bytes : array (0 .. HTTP_Req'Length - 1) of Unsigned_8
                 with Import, Address => Transfer.Base;
            begin
               for I in 0 .. HTTP_Req'Length - 1 loop
                  Bytes (I) := Unsigned_8 (Character'Pos (HTTP_Req (HTTP_Req'First + I)));
               end loop;
            end;

            Msg := NULL_MESSAGE;
            Msg.tag := (label => CuBit.TLS_Protocol.Write_Operation,
                        length => 3, protocol => 0, ipc => <>, reserved => 0);
            Msg.words (0) := Chan;
            Msg.words (1) := 0;
            Msg.words (2) := Unsigned_64 (HTTP_Req'Length);
            Tag := capCall (TLS_EP, Msg, Make_Deadline (TLS_OPEN_TIMEOUT_MS));
            if Tag.label /= CuBit.TLS_Protocol.Reply_OK then
               Set_Error ("HTTP request write failed");
               Close_This_Channel;
               return;
            end if;

            Net_State := State_Buffering;

            --  3. Continuous OP_NET_READ -> HTTP/ICY -> Ogg-FLAC or MP3 -> 48k -> Ring
            Read_Loop :
            loop
               exit Read_Loop when Stopping
                 or else CuBit.Atomics.Load_Acquire_32 (Stream_Gen'Address) /= My_Gen
                 or else not Want_Live;

               while Paused_Flg and then Ring_Count > (PCM_RING_FRAMES * 3) / 4 loop
                  exit Read_Loop when Stopping
                    or else CuBit.Atomics.Load_Acquire_32 (Stream_Gen'Address) /= My_Gen
                    or else not Want_Live;
                  declare
                     Ignore : constant Unsigned_64 := CuBit.Waits.Sleep_For (25);
                     pragma Unreferenced (Ignore);
                  begin
                     null;
                  end;
               end loop;
               exit Read_Loop when Stopping
                 or else CuBit.Atomics.Load_Acquire_32 (Stream_Gen'Address) /= My_Gen
                 or else not Want_Live;

               Msg := NULL_MESSAGE;
               Msg.tag := (label => CuBit.TLS_Protocol.Read_Operation,
                           length => 3, protocol => 0, ipc => <>, reserved => 0);
               Msg.words (0) := Chan;
               Msg.words (1) := 0;
               Msg.words (2) := Unsigned_64 (TLS_LOAN_BYTES);
               Tag := capCall (TLS_EP, Msg, Make_Deadline (TLS_READ_TIMEOUT_MS));

               if Tag.label = CuBit.TLS_Protocol.Reply_EOF then
                  exit Read_Loop;
               elsif Tag.label /= CuBit.TLS_Protocol.Reply_OK then
                  if CuBit.Atomics.Load_Acquire_32 (Stream_Gen'Address) = My_Gen
                    and then Want_Live and then not Stopping
                  then
                     Set_Error ("Stream read timed out");
                  end if;
                  exit Read_Loop;
               end if;

               declare
                  Recv : constant Natural := Natural'Min (Natural (Msg.words (0)), TLS_LOAN_BYTES);
               begin
                  exit Read_Loop when Recv = 0;
                  declare
                     Chunk : array (0 .. Recv - 1) of Unsigned_8
                       with Import, Address => Transfer.Base;
                  begin
                     for I in 0 .. Recv - 1 loop
                        exit Read_Loop when Stopping
                          or else CuBit.Atomics.Load_Acquire_32 (Stream_Gen'Address) /= My_Gen
                          or else not Want_Live;
                        declare
                           B : constant Unsigned_8 := Chunk (I);
                        begin
                           if not Headers_Done then
                              if Hdr_Len < Net_Hdr_Buf'Last then
                                 Hdr_Len := Hdr_Len + 1;
                                 Net_Hdr_Buf (Hdr_Len) := Character'Val (B);
                              end if;
                              if B = 13 then
                                 CRLF_State := (if CRLF_State = 2 then 3 else 1);
                              elsif B = 10 then
                                 if CRLF_State = 1 then
                                    CRLF_State := 2;
                                 elsif CRLF_State = 3 then
                                    CRLF_State := 4;
                                    Headers_Done := True;
                                    Status_Code := Parse_HTTP_Status (Net_Hdr_Buf (1 .. Hdr_Len));
                                    if Status_Code in 301 | 302 | 303 | 307 | 308 and then Hop < 4 then
                                       declare
                                          Loc_Buf : String (1 .. 192);
                                          Loc_Len : Natural := 0;
                                          NH      : String (1 .. 128);
                                          NHL     : Natural := 0;
                                          NP      : Positive := 443;
                                          NPth    : String (1 .. 128);
                                          NPL     : Natural := 0;
                                          P_OK    : Boolean := False;
                                       begin
                                          Extract_Location_Header (Net_Hdr_Buf (1 .. Hdr_Len), Loc_Buf, Loc_Len);
                                          if Loc_Len > 0 then
                                             Parse_URL_Parts (Loc_Buf (1 .. Loc_Len), NH, NHL, NP, NPth, NPL, P_OK);
                                             if P_OK then
                                                Cur_Host     := NH;
                                                Cur_Host_Len := NHL;
                                                Cur_Port     := NP;
                                                Cur_Path     := NPth;
                                                Cur_Path_Len := NPL;
                                                Redirected   := True;
                                                exit Read_Loop;
                                             end if;
                                          end if;
                                       end;
                                    end if;
                                    if Status_Code /= 200 then
                                       Set_Error ("Stream HTTP status" & Natural'Image (Status_Code));
                                       exit Read_Loop;
                                    end if;
                                    AC.Parse_ICY_Headers (Net_Hdr_Buf (1 .. Hdr_Len), ICY_Info);
                                    Meta_Int       := ICY_Info.Meta_Int;
                                    Meta_Audio_Rem := Meta_Int;
                                    declare
                                       CT : constant String := AC.Image (ICY_Info.Content_Type);
                                    begin
                                       if Contains_CI (CT, "mpeg") or else Contains_CI (CT, "mp3") then
                                          Codec := Codec_MP3;
                                          debugPrint ("music-app: HTTP 200 OK, streaming MP3 (metaint="
                                                      & Trim_Nat (Meta_Int) & ")" & LF);
                                       elsif Contains_CI (CT, "ogg") or else Contains_CI (CT, "flac") then
                                          Codec := Codec_Ogg_FLAC;
                                          debugPrint ("music-app: HTTP 200 OK, streaming Ogg-FLAC (metaint="
                                                      & Trim_Nat (Meta_Int) & ")" & LF);
                                       else
                                          Codec := Codec_Auto;
                                          debugPrint ("music-app: HTTP 200 OK, sniffing stream format" & LF);
                                       end if;
                                    end;
                                 else
                                    CRLF_State := 0;
                                 end if;
                              else
                                 CRLF_State := 0;
                              end if;
                           else
                              Feed_Payload_Byte (B);
                           end if;
                        end;
                     end loop;
                  end;
               end;
            end loop Read_Loop;

            Close_This_Channel;
            exit when not Redirected;
         end;
      end loop;
   end Stream_One_Session;

   --  Background Network + Ogg-FLAC Decode Thread.
   procedure Net_Decode_Loop (Argument : Unsigned_64) with Convention => C, No_Return;
   procedure Net_Decode_Loop (Argument : Unsigned_64) is
      pragma Unreferenced (Argument);
      Handled_Gen : Unsigned_32 := 0;
   begin
      loop
         declare
            Seen    : constant Unsigned_32 := CuBit.Futex_Locks.Current (Net_Wake);
            Cur_Gen : constant Unsigned_32 :=
              CuBit.Atomics.Load_Acquire_32 (Stream_Gen'Address);
         begin
            if (not Want_Live or else Cur_Gen = Handled_Gen) and then not Stopping then
               declare
                  Ignore : constant Boolean :=
                    CuBit.Futex_Locks.Wait (Net_Wake, Seen, CuBit.Deadlines.Forever);
                  pragma Unreferenced (Ignore);
               begin
                  null;
               end;
            end if;
         end;
         exit when Stopping;

         declare
            My_Gen : constant Unsigned_32 :=
              CuBit.Atomics.Load_Acquire_32 (Stream_Gen'Address);
         begin
            if Want_Live and then My_Gen /= Handled_Gen then
               declare
                  H_Buf  : String (1 .. 128);
                  H_Len  : Natural := 0;
                  Port_V : Positive := 443;
                  P_Buf  : String (1 .. 128);
                  P_Len  : Natural := 0;
               begin
                  Handled_Gen := My_Gen;
                  CuBit.Futex_Locks.Lock (State_Lock);
                  H_Len  := Target_Host_Len;
                  H_Buf (1 .. H_Len) := Target_Host (1 .. H_Len);
                  Port_V := Target_Port;
                  P_Len  := Target_Path_Len;
                  P_Buf (1 .. P_Len) := Target_Path (1 .. P_Len);
                  CuBit.Futex_Locks.Unlock (State_Lock);

                  if H_Len > 0 and then P_Len > 0 then
                     Stream_One_Session (H_Buf (1 .. H_Len), Port_V, P_Buf (1 .. P_Len), My_Gen);
                  end if;
                  if CuBit.Atomics.Load_Acquire_32 (Stream_Gen'Address) = My_Gen
                    and then not Want_Live
                  then
                     Net_State := State_Idle;
                  end if;
               end;
            end if;
         end;
      end loop;
      CuBit.Thread_Areas.Exit_Thread;
   end Net_Decode_Loop;

   function Spawn_Thread
     (Entry_Addr  : System.Address;
      Stack_Size  : Unsigned_64;
      Exit_Addr   : System.Address) return Boolean
   is
      Stack, Area : Unsigned_64;
   begin
      Stack := CuBit.Owned_Reservations.Reserve (Stack_Size);
      if Stack = 0 then
         return False;
      end if;
      if not CuBit.Owned_Reservations.Change
        (Stack + ABI.Page_Bytes, Stack_Size - ABI.Page_Bytes,
         CuBit.Owned_Reservations.Commit)
      then
         return False;
      end if;
      Area := CuBit.Thread_Areas.Create;
      if Area = CuBit.Thread_Areas.No_Area then
         return False;
      end if;
      if CuBit.Process_Calls.Create_Thread
        (Unsigned_64 (To_Integer (Entry_Addr)),
         ((Stack + Stack_Size) and not (Stack_Alignment - 1)) - Return_Address_Bytes,
         0, Area, Unsigned_64 (To_Integer (Exit_Addr))) = ABI.Failed
      then
         CuBit.Thread_Areas.Discard (Area);
         return False;
      end if;
      return True;
   end Spawn_Thread;

   procedure Start
     (TLS_Endpoint : CuBit.Handles.Endpoint;
      Audio_Stream : CuBit.Audio.StreamHandle)
   is
      OK1, OK2 : Boolean;
   begin
      if Started then
         return;
      end if;
      TLS_EP     := TLS_Endpoint;
      Out_Stream := Audio_Stream;
      Stopping   := False;
      Started    := True;
      OK1 := Spawn_Thread (Audio_Feeder_Loop'Address, Audio_Stack_Bytes, Exit_Word_Audio'Address);
      OK2 := Spawn_Thread (Net_Decode_Loop'Address, Net_Stack_Bytes, Exit_Word_Net'Address);
      pragma Unreferenced (OK1, OK2);
   end Start;

   procedure Stop_All is
      Ignore_Gen : Unsigned_32;
      pragma Unreferenced (Ignore_Gen);
   begin
      Stopping  := True;
      Want_Live := False;
      CuBit.Atomics.Store_Release_32 (Ring_Gen'Address, 0);
      Ignore_Gen := CuBit.Atomics.Fetch_Add_32 (Stream_Gen'Address, 1, CuBit.Atomics.Acq_Rel);
      CuBit.Futex_Locks.Signal (Net_Wake);
   end Stop_All;

   procedure Tune_Live_URL (URL : String) is
      H_Buf      : String (1 .. 128);
      H_Len      : Natural := 0;
      P_Val      : Positive := 443;
      P_Buf      : String (1 .. 128);
      P_Len      : Natural := 0;
      OK         : Boolean := False;
      Ignore_Gen : Unsigned_32;
      pragma Unreferenced (Ignore_Gen);
   begin
      Parse_URL_Parts (URL, H_Buf, H_Len, P_Val, P_Buf, P_Len, OK);
      if not OK then
         return;
      end if;

      CuBit.Futex_Locks.Lock (State_Lock);
      Target_Host     := H_Buf;
      Target_Host_Len := H_Len;
      Target_Port     := P_Val;
      Target_Path     := P_Buf;
      Target_Path_Len := P_Len;
      Pending_Meta    := False;
      AC.Set_Text (Last_Err, "");
      CuBit.Futex_Locks.Unlock (State_Lock);

      Paused_Flg := False;
      Want_Live  := True;
      Net_State  := State_Connecting;
      CuBit.Atomics.Store_Release_32 (Ring_Gen'Address, 0);
      Ignore_Gen := CuBit.Atomics.Fetch_Add_32 (Stream_Gen'Address, 1, CuBit.Atomics.Acq_Rel);
      CuBit.Futex_Locks.Signal (Net_Wake);
   end Tune_Live_URL;

   procedure Set_Paused (Paused : Boolean) is
   begin
      Paused_Flg := Paused;
      if Paused and then Want_Live then
         Net_State := State_Paused;
      elsif not Paused and then Want_Live then
         Net_State := (if Ring_Count >= PREBUFFER_FRAMES then State_Live else State_Buffering);
      end if;
   end Set_Paused;

   procedure Stop_Playback is
      Ignore_Gen : Unsigned_32;
      pragma Unreferenced (Ignore_Gen);
   begin
      Want_Live  := False;
      Paused_Flg := False;
      Net_State  := State_Idle;
      CuBit.Atomics.Store_Release_32 (Ring_Gen'Address, 0);
      Ignore_Gen := CuBit.Atomics.Fetch_Add_32 (Stream_Gen'Address, 1, CuBit.Atomics.Acq_Rel);
      CuBit.Futex_Locks.Signal (Net_Wake);
   end Stop_Playback;

   procedure Sync_DSP
     (EQ         : CuBit.Audio_Codecs.EQ_State;
      Volume_Pct : Natural;
      Muted      : Boolean;
      Balance    : Natural)
   is
   begin
      CuBit.Futex_Locks.Lock (State_Lock);
      DSP_EQ_Enabled := EQ.Enabled;
      DSP_EQ_Preamp  := EQ.Preamp;
      DSP_EQ_Bands   := EQ.Bands;
      DSP_EQ_Preset  := EQ.Preset;
      DSP_Volume_Pct := Volume_Pct;
      DSP_Muted      := Muted;
      DSP_Balance    := Balance;
      CuBit.Futex_Locks.Unlock (State_Lock);
   end Sync_DSP;

   procedure Poll_Status
     (Spectrum    : out CuBit.Audio_Codecs.Spectrum_State;
      State       : out Stream_State;
      Buffered_Ms : out Natural;
      Underruns   : out Unsigned_32;
      Has_Meta    : out Boolean;
      Artist      : out CuBit.Audio_Codecs.Text_64;
      Title       : out CuBit.Audio_Codecs.Text_64;
      Err_Msg     : out CuBit.Audio_Codecs.Text_64)
   is
   begin
      State       := Net_State;
      Buffered_Ms := Music_PCM_Ring.Frames_To_Ms (Ring_Count);
      Underruns   := Pub_Underruns;
      Has_Meta    := False;
      AC.Set_Text (Artist, "");
      AC.Set_Text (Title, "");

      CuBit.Futex_Locks.Lock (State_Lock);
      Spectrum := Pub_Spectrum;
      Err_Msg  := Last_Err;
      if Pending_Meta then
         Has_Meta     := True;
         Artist       := Meta_Artist;
         Title        := Meta_Title;
         Pending_Meta := False;
      end if;
      CuBit.Futex_Locks.Unlock (State_Lock);
   end Poll_Status;

end Music_Stream;
