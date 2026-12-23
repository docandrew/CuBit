------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Audio mixer service implementation
------------------------------------------------------------------------------
with Ada.Unchecked_Conversion;
with System.Storage_Elements; use System.Storage_Elements;

with Memory_Object_ABI;
with CuBit.Benchmark_Clock;
with CuBit.Messages; use CuBit.Messages;

package body Mixer is
   type Pending_Table is array (streams'Range, Period_Slot) of Natural range 0 .. 256;
   Pending : Pending_Table := (others => (others => 0));

   Master_Gain : Integer_64 := 70 * 70 * 65_536 / 10_000;

   BT_Sink_Active    : Boolean := False with Atomic;
   BT_Routing_Active : Boolean := False with Atomic;
   BT_Sink_Owner     : Unsigned_64 := 0;
   BT_Sink_Mem       : CuBit.Handles.Memory_Objects.Memory :=
     CuBit.Handles.Memory_Objects.No_Memory;
   BT_Sink_Addr      : System.Address := System.Null_Address;
   BT_Sink_Wake      : CuBit.Handles.Notifications.Waker :=
     CuBit.Handles.Notifications.No_Waker;
   BT_Sink_Prod      : VST_Audio_Ring.Block_Rings.Producer :=
     VST_Audio_Ring.Block_Rings.New_Producer;
   BT_Sink_Exclusive : Boolean := False;
   BT_Idle_Limit     : constant Natural := 375;  --  ~2.0 s of trailing silence before idle
   BT_Idle_Periods   : Natural := BT_Idle_Limit;
   BT_Block_Seq      : Unsigned_64 := 0;
   --  ~8 s of uninterrupted zero-progress underruns while STATE_RUNNING
   --  indicates a crashed/dead client; auto-pause and mark slot reclaimable.
   Stale_Stream_Limit : constant Natural := 1_500;

   function toVolume is new Ada.Unchecked_Conversion (Unsigned_32, Volume);
   function fromVolume is new Ada.Unchecked_Conversion (Volume, Unsigned_32);
   function toPan is new Ada.Unchecked_Conversion (Unsigned_32, Pan);

   function readAtomicU32 (addr : Unsigned_64) return Unsigned_32 is
      value : Unsigned_32
         with Import,
              Address => To_Address (Integer_Address (addr)),
              Atomic;
   begin
      return value;
   end readAtomicU32;

   procedure writeAtomicU32 (addr : Unsigned_64; value : Unsigned_32) is
      target : Unsigned_32
         with Import,
              Address => To_Address (Integer_Address (addr)),
              Atomic;
   begin
      target := value;
   end writeAtomicU32;

   function volToRaw (v : Volume) return Unsigned_32 is
   begin
      return fromVolume (v);
   end volToRaw;

   ---------------------------------------------------------------------------
   --  openStream
   ---------------------------------------------------------------------------
   function openStream (clientPID  : Unsigned_64;
                        sampleRate : Unsigned_32;
                        channels   : Unsigned_16;
                        format     : Unsigned_16;
                        direction  : Unsigned_64) return Integer
   is
      slotIdx   : Integer := -1;
      grantAddr : Unsigned_64;
   begin
      --  Find a free slot. CAP_MEMORY Revoke swaps peer mappings synchronously
      --  in closeStream, so inactive slots are immediately safe to reuse.
      for i in streams'Range loop
         if not streams (i).active then
            slotIdx := i;
            exit;
         end if;
      end loop;

      --  If all slots are occupied, reclaim any stale/crashed stream whose
      --  producer stopped advancing its write pointer past Stale_Stream_Limit.
      if slotIdx < 0 then
         for i in streams'Range loop
            if streams (i).active and then streams (i).stalePeriods >= Stale_Stream_Limit then
               closeStream (i);
               slotIdx := i;
               exit;
            end if;
         end loop;
      end if;

      if slotIdx < 0 then
         return -1;
      end if;

      --  Use pre-allocated CAP_MEMORY ring buffer for this slot
      grantAddr := ringBufBase (slotIdx);
      if grantAddr = 0 or else not CuBit.Handles.Memory_Objects.Valid (ringBufMem (slotIdx)) then
         return -1;
      end if;

      streams (slotIdx) := (active       => True,
                            pid          => clientPID,
                            mem          => ringBufMem (slotIdx),
                            ringAddr     => grantAddr,
                            vol          => 1.0,
                            panPos       => 0.5,
                            direction    => direction,
                            stalePeriods => 0,
                            lastWritePtr => 0);

      --  Initialize ring header in the granted region
      initHeader : declare
         hdrMem : RingHeader
            with Import,
                 Address => To_Address (Integer_Address (grantAddr)),
                 Volatile;
      begin
         hdrMem.writePtr   := 0;
         hdrMem.readPtr    := 0;
         hdrMem.bufferSize := RING_DATA_SIZE;
         hdrMem.sampleRate := sampleRate;
         hdrMem.channels   := channels;
         hdrMem.format     := format;
         hdrMem.underruns  := 0;
         hdrMem.overruns   := 0;
         hdrMem.state      := STATE_STOPPED;
      end initHeader;

      return slotIdx;
   end openStream;

   ---------------------------------------------------------------------------
   --  closeStream
   ---------------------------------------------------------------------------
   procedure closeStream (streamIdx : Natural) is
      use type Memory_Object_ABI.Outcome;
   begin
      if streamIdx > streams'Last or else not streams (streamIdx).active then
         return;
      end if;

      --  Revoke the peer copy synchronously (swaps client PTEs to zero page).
      if CuBit.Handles.Memory_Objects.Revoke (streams (streamIdx).mem)
           /= Memory_Object_ABI.Done
      then
         debugPrint ("mixer: stream grant revoke refused" & ASCII.LF);
      end if;

      for Slot in Period_Slot loop
         Pending (streamIdx, Slot) := 0;
      end loop;
      streams (streamIdx).active := False;
      streams (streamIdx).pid := 0;
   end closeStream;

   ---------------------------------------------------------------------------
   --  setVolume
   ---------------------------------------------------------------------------
   procedure setVolume (streamIdx : Natural; vol : Unsigned_32) is
   begin
      if streamIdx <= streams'Last and then streams (streamIdx).active then
         streams (streamIdx).vol := toVolume (vol);
      end if;
   end setVolume;

   ---------------------------------------------------------------------------
   --  setPan
   ---------------------------------------------------------------------------
   procedure setPan (streamIdx : Natural; p : Unsigned_32) is
   begin
      if streamIdx <= streams'Last and then streams (streamIdx).active then
         streams (streamIdx).panPos := toPan (p);
      end if;
   end setPan;

   ---------------------------------------------------------------------------
   --  hasRunningOutput
   ---------------------------------------------------------------------------
   function hasRunningOutput return Boolean is
   begin
      for i in streams'Range loop
         if streams (i).active and then streams (i).direction = 0 and then
            streams (i).ringAddr /= 0
         then
            if readAtomicU32
                 (streams (i).ringAddr + 16#1C#) = STATE_RUNNING
            then
               return True;
            end if;
         end if;
      end loop;

      for I in VST_Inlet_Index loop
         if VST_Inlets (I).Active then
            return True;
         end if;
      end loop;

      return False;
   end hasRunningOutput;

   ---------------------------------------------------------------------------
   --  readAndMix - read samples from one stream and accumulate into mix buffer
   ---------------------------------------------------------------------------
   function readAndMix (streamIdx : Natural;
                        mixBuf    : in out MixBuffer;
                        maxFrames : Natural) return Natural
   is
      s         : StreamInfo renames streams (streamIdx);
      hdrAddr   : constant Unsigned_64 := s.ringAddr;
      dataAddr  : constant Unsigned_64 := s.ringAddr + Unsigned_64 (RING_HDR_SIZE);

      type SampleArray is array (Natural range <>) of Integer_16
         with Convention => C;

      ringData : SampleArray (0 .. Natural (RING_DATA_SIZE) / 2 - 1)
         with Import,
              Address => To_Address (Integer_Address (dataAddr)),
              Volatile;

      wp        : Unsigned_32;
      rp        : Unsigned_32;
      available : Unsigned_32;
      avFrames  : Natural;
      toRead    : Natural;
      ringIdx   : Natural;
      vol       : Volume;
      samp      : Sample;
      scaled    : MixSample;
   begin
      if readAtomicU32 (hdrAddr + 16#1C#) /= STATE_RUNNING then
         return 0;
      end if;

      wp := readAtomicU32 (hdrAddr);
      rp := readAtomicU32 (hdrAddr + 4);
      available := wp - rp;  --  Wrapping unsigned arithmetic

      --  Header memory is writable by the untrusted producer. Validate the
      --  complete S16LE ring invariant once before indexing shared samples.
      if available > RING_DATA_SIZE or else wp mod 4 /= 0 or else rp mod 4 /= 0
      then
         writeAtomicU32
           (hdrAddr + 16#18#, readAtomicU32 (hdrAddr + 16#18#) + 1);
         return 0;
      end if;

      --  Convert available bytes to frames (stereo 16-bit = 4 bytes/frame)
      avFrames := Natural (available) / 4;
      toRead := Natural'Min (avFrames, maxFrames);

      if toRead = 0 then
         --  Underrun: detect permanently dead/crashed producers that never
         --  advance writePtr while leaving STATE_RUNNING set.
         writeAtomicU32
           (hdrAddr + 16#14#, readAtomicU32 (hdrAddr + 16#14#) + 1);
         if wp = s.lastWritePtr then
            if s.stalePeriods < Stale_Stream_Limit then
               s.stalePeriods := s.stalePeriods + 1;
            end if;
            if s.stalePeriods >= Stale_Stream_Limit then
               writeAtomicU32 (hdrAddr + 16#1C#, STATE_STOPPED);
            end if;
         else
            s.lastWritePtr := wp;
            s.stalePeriods := 0;
         end if;
         return 0;
      end if;

      s.lastWritePtr := wp;
      s.stalePeriods := 0;
      vol := s.vol;

      --  Read samples from ring and accumulate
      for f in 0 .. toRead - 1 loop
         --  Ring offset in sample indices (2 samples per frame)
         ringIdx := Natural ((rp + Unsigned_32 (f * 4)) mod RING_DATA_SIZE) / 2;

         --  Left channel: fixed-point multiply handles scaling
         samp := Sample (ringData (ringIdx));
         scaled := MixSample (samp * vol);
         mixBuf (f * 2) := mixBuf (f * 2) + Integer_32 (scaled);

         --  Right channel
         samp := Sample (ringData (ringIdx + 1));
         scaled := MixSample (samp * vol);
         mixBuf (f * 2 + 1) := mixBuf (f * 2 + 1) + Integer_32 (scaled);
      end loop;

      --  Advance read pointer
      writeAtomicU32 (hdrAddr + 4, rp + Unsigned_32 (toRead * 4));

      return toRead;
   end readAndMix;

   ---------------------------------------------------------------------------
   --  mixPeriod - mix all active output streams into one HDA DMA period
   ---------------------------------------------------------------------------
   function Buffered_Frames (Index : Natural) return Unsigned_64 is
      W, R, Used : Unsigned_32;
   begin
      if Index not in streams'Range or else not streams (Index).active then
         return Unsigned_64'Last;
      end if;
      W := readAtomicU32 (streams (Index).ringAddr);
      R := readAtomicU32 (streams (Index).ringAddr + 4);
      Used := W - R;
      if Used > RING_DATA_SIZE or else W mod 4 /= 0 or else R mod 4 /= 0 then
         return Unsigned_64'Last;
      end if;
      return Unsigned_64 (Used / 4);
   end Buffered_Frames;

   function Device_Frames (Index : Natural) return Unsigned_64 is
      Total : Unsigned_64 := 0;
   begin
      for Slot in Period_Slot loop
         Total := Total + Unsigned_64 (Pending (Index, Slot));
      end loop;
      return Total;
   end Device_Frames;

   procedure Clear_Pending is
   begin
      Pending := (others => (others => 0));
   end Clear_Pending;

   function mixPeriod (mixBuf     : in out MixBuffer;
                       periodAddr : Unsigned_64;
                       Slot : Period_Slot;
                       maxFrames  : Natural) return Natural
   is
      type SampleArray is array (Natural range <>) of Integer_16
         with Convention => C;

      period : SampleArray (0 .. maxFrames * 2 - 1)
         with Import,
              Address => To_Address (Integer_Address (periodAddr)),
              Volatile;

      framesRead : Natural;
      maxRead    : Natural := 0;
      val        : Integer_32;
   begin
      --  Clear mix buffer
      for i in mixBuf'Range loop
         mixBuf (i) := 0;
      end loop;

      --  Accumulate from all active output streams
      for i in streams'Range loop
         Pending (i, Slot) := 0;
         if streams (i).active and streams (i).direction = 0 then
            framesRead := readAndMix (i, mixBuf, maxFrames);
            Pending (i, Slot) := framesRead;
            if framesRead > maxRead then
               maxRead := framesRead;
            end if;
         end if;
      end loop;

      --  Accumulate from all active CCL.IPC Stream<AudioBlock_48k> VST inlets
      for I in VST_Inlet_Index loop
         if VST_Inlets (I).Active
           and then System."/=" (VST_Inlets (I).Ring_Addr, System.Null_Address)
         then
            declare
               Ring_View : VST_Audio_Ring.Shared_Ring
                 with Import, Address => VST_Inlets (I).Ring_Addr;
               Block     : VST_Audio_Ring.Audio_Block;
               Avail     : Natural := 0;
               Taken     : Boolean;
               Pos       : Natural := 0;
               Now_TSC   : Unsigned_64;
            begin
               --  Wait for a healthy pre-buffer watermark (6 blocks = 8.0 ms)
               --  before starting playback so HDA never starts half-empty.
               if not VST_Inlets (I).Primed then
                  VST_Audio_Ring.Peek_Available (VST_Inlets (I).Consumer, Ring_View, Avail);
                  if Avail >= VST_Audio_Ring.Mixer_Prebuffer_Blocks then
                     VST_Inlets (I).Primed := True;
                  end if;
               end if;

               if VST_Inlets (I).Primed then
                  while Pos + VST_Audio_Ring.Block_Frames <= maxFrames loop
                     VST_Audio_Ring.Try_Take (VST_Inlets (I).Consumer, Ring_View, Block, Taken);
                     exit when not Taken;
                     VST_Inlets (I).Blocks_Mixed := VST_Inlets (I).Blocks_Mixed + 1;
                     if Block.Produced_TSC /= 0 then
                        Now_TSC := CuBit.Benchmark_Clock.Read_Counter;
                        if Now_TSC >= Block.Produced_TSC then
                           CuBit.Timing_Histograms.Add
                             (VST_Pipeline_Timing, Now_TSC - Block.Produced_TSC);
                        end if;
                     end if;
                     for F in 0 .. VST_Audio_Ring.Block_Frames - 1 loop
                        declare
                           Out_Idx : constant Natural := (Pos + F) * 2;
                        begin
                           mixBuf (Out_Idx) :=
                             mixBuf (Out_Idx) + Integer_32 (Block.Samples (F * 2));
                           mixBuf (Out_Idx + 1) :=
                             mixBuf (Out_Idx + 1) + Integer_32 (Block.Samples (F * 2 + 1));
                        end;
                     end loop;
                     VST_Inlets (I).Last_L :=
                       Block.Samples ((VST_Audio_Ring.Block_Frames - 1) * 2);
                     VST_Inlets (I).Last_R :=
                       Block.Samples ((VST_Audio_Ring.Block_Frames - 1) * 2 + 1);
                     Pos := Pos + VST_Audio_Ring.Block_Frames;
                  end loop;

                  if Pos < maxFrames then
                     --  Count ANY partial or full underrun honestly, ramp down
                     --  the final sample cleanly over 32 frames (no hard pop),
                     --  and re-buffer cleanly before resuming.
                     VST_Inlets (I).Underruns := VST_Inlets (I).Underruns + 1;
                     declare
                        Fade_Frames : constant Natural := Natural'Min (32, maxFrames - Pos);
                     begin
                        for F in 0 .. Fade_Frames - 1 loop
                           declare
                              Out_Idx : constant Natural := (Pos + F) * 2;
                              Scale   : constant Integer_32 := Integer_32 (Fade_Frames - F);
                              Denom   : constant Integer_32 := Integer_32 (Fade_Frames + 1);
                           begin
                              mixBuf (Out_Idx) := mixBuf (Out_Idx) +
                                (Integer_32 (VST_Inlets (I).Last_L) * Scale) / Denom;
                              mixBuf (Out_Idx + 1) := mixBuf (Out_Idx + 1) +
                                (Integer_32 (VST_Inlets (I).Last_R) * Scale) / Denom;
                           end;
                        end loop;
                     end;
                     VST_Inlets (I).Last_L := 0;
                     VST_Inlets (I).Last_R := 0;
                     VST_Inlets (I).Primed := False;
                  end if;

                  if Pos > maxRead then
                     maxRead := Pos;
                  end if;
               end if;
            end;
         end if;
      end loop;

      --  Clamp 32-bit mix to 16-bit and always write the full DMA period
      --  so DMA never loops stale data (unread portion is silence from
      --  the cleared mixBuf). Also mirror mixed PCM into an attached
      --  Bluetooth A2DP sink ring (fed only when Bluetooth output is selected
      --  and audio is active or within 2 s of trailing silence).
      if maxRead > 0 then
         BT_Idle_Periods := 0;
      elsif BT_Routing_Active and then BT_Idle_Periods < BT_Idle_Limit then
         BT_Idle_Periods := BT_Idle_Periods + 1;
      end if;

      declare
         BT_Active  : constant Boolean :=
           BT_Sink_Active and then BT_Routing_Active
           and then (maxRead > 0 or else BT_Idle_Periods < BT_Idle_Limit)
           and then System."/=" (BT_Sink_Addr, System.Null_Address);
         BT_Block   : VST_Audio_Ring.Audio_Block :=
           (Sequence     => 0,
            Produced_TSC => 0,
            Generation   => 1,
            Frame_Count  => VST_Audio_Ring.Block_Frames,
            Flags        => 0,
            Samples      => [others => 0]);
         BT_Frame   : Natural := 0;
         BT_Pushed  : Boolean := False;
      begin
         for i in 0 .. maxFrames * 2 - 1 loop
            if i mod 2 = 0 then
               declare
                  --  Quadratic perceptual volume curve (Level^2 / 10_000):
                  --  50% = -12 dB, 30% = -21 dB, 10% = -40 dB, 100% = 0 dB.
                  Target : constant Integer_64 :=
                    (if Master.Muted then 0
                     else Integer_64 (Master.Level) * Integer_64 (Master.Level) * 65_536 / 10_000);
               begin
                  --  At most 256 frames to traverse full scale; both channels
                  --  share one gain, avoiding a discontinuous mute/volume step.
                  if Master_Gain < Target then
                     Master_Gain := Integer_64'Min (Target, Master_Gain + 256);
                  else
                     Master_Gain := Integer_64'Max (Target, Master_Gain - 256);
                  end if;
               end;
            end if;
            val := Integer_32 (Integer_64 (mixBuf (i)) * Master_Gain / 65_536);
            if val > 32767 then
               val := 32767;
            elsif val < -32768 then
               val := -32768;
            end if;
            if BT_Active then
               BT_Block.Samples (BT_Frame * 2 + (i mod 2)) := Integer_16 (val);
               if i mod 2 = 1 then
                  BT_Frame := BT_Frame + 1;
                  if BT_Frame = VST_Audio_Ring.Block_Frames then
                     declare
                        BT_Ring : VST_Audio_Ring.Shared_Ring
                          with Import, Address => BT_Sink_Addr;
                        OK_Push : Boolean;
                     begin
                        BT_Block_Seq := BT_Block_Seq + 1;
                        BT_Block.Sequence := BT_Block_Seq;
                        BT_Block.Produced_TSC := 0;
                        VST_Audio_Ring.Try_Push (BT_Sink_Prod, BT_Ring, BT_Block, OK_Push);
                        if OK_Push then
                           BT_Pushed := True;
                        end if;
                     end;
                     BT_Frame := 0;
                  end if;
               end if;
               period (i) := (if BT_Sink_Exclusive then 0 else Integer_16 (val));
            else
               period (i) := Integer_16 (val);
            end if;
         end loop;
         if BT_Pushed and then CuBit.Handles.Notifications.Valid (BT_Sink_Wake) then
            declare
               Ignore_W : Unsigned_64;
               pragma Unreferenced (Ignore_W);
            begin
               Ignore_W := CuBit.Handles.Notifications.Wake (BT_Sink_Wake);
            end;
         end if;
      end;

      return maxRead;
   end mixPeriod;

   procedure Retire_VST_Slot (I : VST_Inlet_Index) is
      package MO renames CuBit.Handles.Memory_Objects;
      Ignore_MO : Memory_Object_ABI.Outcome;
      Ignore_B  : Boolean;
   begin
      if VST_Inlets (I).Active then
         if System."/=" (VST_Inlets (I).Ring_Addr, System.Null_Address) then
            declare
               Ring_View : VST_Audio_Ring.Shared_Ring
                 with Import, Address => VST_Inlets (I).Ring_Addr;
            begin
               VST_Audio_Ring.Mark_Inactive (Ring_View);
            end;
         end if;
         if MO.Valid (VST_Inlets (I).Mem) then
            Ignore_MO := MO.Unmap (VST_Inlets (I).Mem);
            Ignore_B := MO.Close (VST_Inlets (I).Mem);
         end if;
         VST_Inlets (I) := (others => <>);
      end if;
      pragma Unreferenced (Ignore_MO, Ignore_B);
   end Retire_VST_Slot;

   procedure Attach_VST_Inlet
     (Owner_PID   : Unsigned_64;
      Channel_Key : Unsigned_64;
      Generation  : Unsigned_64;
      Mem         : CuBit.Handles.Memory_Objects.Memory;
      Addr        : System.Address;
      Slot_Out    : out Natural;
      OK          : out Boolean)
   is
      Target : Natural := 0;
   begin
      Slot_Out := 0;
      OK := False;

      --  If Channel_Key = 0 (default re-wire on primary channel), replace any
      --  existing slot belonging to this same introducer/owner so live re-wiring
      --  swaps cleanly; non-zero Channel_Key allocates a parallel mix slot.
      for I in VST_Inlet_Index loop
         if VST_Inlets (I).Active
           and then VST_Inlets (I).Owner_PID = Owner_PID
           and then VST_Inlets (I).Channel_Key = Channel_Key
         then
            Retire_VST_Slot (I);
            Target := I;
            exit;
         end if;
      end loop;

      if Target = 0 then
         for I in VST_Inlet_Index loop
            if not VST_Inlets (I).Active then
               Target := I;
               exit;
            end if;
         end loop;
      end if;

      if Target = 0 then
         return;
      end if;

      VST_Inlets (Target) :=
        (Active       => True,
         Owner_PID    => Owner_PID,
         Channel_Key  => Channel_Key,
         Generation   => Generation,
         Mem          => Mem,
         Ring_Addr    => Addr,
         Consumer     => VST_Audio_Ring.Block_Rings.New_Consumer,
         Blocks_Mixed => 0,
         Underruns    => 0,
         Primed       => False,
         Last_L       => 0,
         Last_R       => 0);
      Slot_Out := Target;
      OK := True;
   end Attach_VST_Inlet;

   procedure Detach_VST_Inlet
     (Owner_PID  : Unsigned_64;
      Generation : Unsigned_64)
   is
   begin
      for I in VST_Inlet_Index loop
         if VST_Inlets (I).Active
           and then VST_Inlets (I).Owner_PID = Owner_PID
           and then (Generation = 0 or else VST_Inlets (I).Generation = Generation)
         then
            Retire_VST_Slot (I);
         end if;
      end loop;
   end Detach_VST_Inlet;

   function VST_Active_Count return Natural is
      N : Natural := 0;
   begin
      for I in VST_Inlet_Index loop
         if VST_Inlets (I).Active then
            N := N + 1;
         end if;
      end loop;
      return N;
   end VST_Active_Count;

   function Has_Active_Capture return Boolean is
   begin
      for I in streams'Range loop
         if streams (I).active and then streams (I).direction = DIRECTION_INPUT then
            return True;
         end if;
      end loop;
      return False;
   end Has_Active_Capture;

   function VST_Total_Blocks return Unsigned_64 is
      Total : Unsigned_64 := 0;
   begin
      for I in VST_Inlet_Index loop
         Total := Total + VST_Inlets (I).Blocks_Mixed;
      end loop;
      return Total;
   end VST_Total_Blocks;

   function VST_Total_Underruns return Unsigned_64 is
      Total : Unsigned_64 := 0;
   begin
      for I in VST_Inlet_Index loop
         Total := Total + VST_Inlets (I).Underruns;
      end loop;
      return Total;
   end VST_Total_Underruns;

   procedure Reset_VST_Stats is
   begin
      VST_Pipeline_Timing := CuBit.Timing_Histograms.Empty;
      for I in VST_Inlet_Index loop
         VST_Inlets (I).Blocks_Mixed := 0;
         VST_Inlets (I).Underruns := 0;
      end loop;
   end Reset_VST_Stats;

   procedure Retire_BT_Sink is
      package MO    renames CuBit.Handles.Memory_Objects;
      package Notif renames CuBit.Handles.Notifications;
      Ignore_MO : Memory_Object_ABI.Outcome;
      Ignore_B  : Boolean;
      pragma Unreferenced (Ignore_MO, Ignore_B);
   begin
      if BT_Sink_Active then
         if MO.Valid (BT_Sink_Mem) then
            Ignore_MO := MO.Unmap (BT_Sink_Mem);
            Ignore_MO := MO.Unadopt (BT_Sink_Mem);
            Ignore_B := MO.Close (BT_Sink_Mem);
            BT_Sink_Mem := MO.No_Memory;
         end if;
         if Notif.Valid (BT_Sink_Wake) then
            Ignore_B := Notif.Close (BT_Sink_Wake);
            BT_Sink_Wake := Notif.No_Waker;
         end if;
         BT_Sink_Addr := System.Null_Address;
         BT_Sink_Owner := 0;
         BT_Sink_Exclusive := False;
         BT_Routing_Active := False;
         BT_Sink_Active := False;
      end if;
   end Retire_BT_Sink;

   procedure Attach_BT_Sink
     (Owner_PID : Unsigned_64;
      Mem       : CuBit.Handles.Memory_Objects.Memory;
      Addr      : System.Address;
      Wake      : CuBit.Handles.Notifications.Waker;
      Exclusive : Boolean)
   is
   begin
      Retire_BT_Sink;
      BT_Sink_Owner := Owner_PID;
      BT_Sink_Mem := Mem;
      BT_Sink_Addr := Addr;
      BT_Sink_Wake := Wake;
      BT_Sink_Prod := VST_Audio_Ring.Block_Rings.New_Producer;
      BT_Sink_Exclusive := Exclusive;
      BT_Idle_Periods := BT_Idle_Limit;
      BT_Block_Seq := 0;
      BT_Sink_Active := True;
   end Attach_BT_Sink;

   procedure Detach_BT_Sink (Owner_PID : Unsigned_64; Detached : out Boolean) is
   begin
      Detached := False;
      if BT_Sink_Active and then BT_Sink_Owner = Owner_PID then
         Retire_BT_Sink;
         Detached := True;
      end if;
   end Detach_BT_Sink;

   procedure Set_BT_Routing (Enabled : Boolean) is
   begin
      if Enabled and then not BT_Routing_Active then
         BT_Idle_Periods := BT_Idle_Limit;
      end if;
      BT_Routing_Active := Enabled;
   end Set_BT_Routing;

   function Has_BT_Sink return Boolean is (BT_Sink_Active);

   function BT_Needs_Pump return Boolean is
     (BT_Sink_Active and then BT_Routing_Active
      and then (hasRunningOutput or else BT_Idle_Periods < BT_Idle_Limit));

   function BT_Ring_Queued return Natural is
      Q : Natural := 0;
   begin
      if not BT_Sink_Active or else System."=" (BT_Sink_Addr, System.Null_Address) then
         return 0;
      end if;
      declare
         BT_Ring : VST_Audio_Ring.Shared_Ring with Import, Address => BT_Sink_Addr;
      begin
         VST_Audio_Ring.Peek_Queued (BT_Sink_Prod, BT_Ring, Q);
      end;
      return Q;
   end BT_Ring_Queued;

end Mixer;
