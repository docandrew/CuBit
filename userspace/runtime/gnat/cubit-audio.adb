pragma Ada_2022;
with CuBit.Audio_Playback;
------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Audio client API implementation
------------------------------------------------------------------------------
with Ada.Unchecked_Conversion;
with System.Storage_Elements; use System.Storage_Elements;

with CuBit.Handles.IPC;
with Memory_Object_ABI;
with CuBit.Messages; use CuBit.Messages;
with CuBit.String;

package body CuBit.Audio is

   Service         : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
   Capture_Service : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;

   procedure Bind (Service : CuBit.Handles.Endpoint) is
   begin
      Audio.Service := Service;
   end Bind;

   procedure Bind_Capture (Service : CuBit.Handles.Endpoint) is
   begin
      Audio.Capture_Service := Service;
   end Bind_Capture;

   --  IPC labels (must match kernel/src/ipc_labels.ads)
   OP_AUDIO_OPEN    : constant Unsigned_32 := 16#0500#;
   OP_AUDIO_CLOSE   : constant Unsigned_32 := 16#0501#;
   OP_AUDIO_SET_VOL : constant Unsigned_32 := 16#0502#;
   OP_AUDIO_WAKE    : constant Unsigned_32 := 16#0506#;
   OP_AUDIO_PLAYBACK : constant Unsigned_32 := 16#0509#;
   REPLY_OK         : constant Unsigned_32 := 16#F000#;

   function volToU32 is new Ada.Unchecked_Conversion (Volume, Unsigned_32);

   --  Ring buffer header offsets (bytes from grant base)
   HDR_WRITE_PTR    : constant := 16#00#;
   HDR_READ_PTR     : constant := 16#04#;
   HDR_STATE        : constant := 16#1C#;
   HDR_UNDERRUNS    : constant := 16#14#;
   HDR_OVERRUNS     : constant := 16#18#;

   --  Grant region base (must match mixer)

   --  Local stream table. A static aggregate, so the table needs no
   --  elaboration code and the unit also links into libc (docs/c-removal.md).
   streamTable : array (StreamIndex) of StreamRecord :=
     (others => (active => False, isCapture => False, streamId => 0, ringAddr => 0,
                 ring => CuBit.Handles.Memory_Objects.No_Memory,
                 bufferSize => 0, hdrSize => 0, channels => 2));

   ---------------------------------------------------------------------------
   --  Atomic U32 read/write at an address. Publishing writePtr is the release
   --  edge for sample data; observing it is the consumer's acquire edge.
   ---------------------------------------------------------------------------
   procedure writeU32
     (addr : Unsigned_64; val : Unsigned_32);

   function readU32
     (addr : Unsigned_64) return Unsigned_32;

   procedure writeU32
     (addr : Unsigned_64; val : Unsigned_32) is
      mem : Unsigned_32
         with Import, Address => To_Address (Integer_Address (addr)), Atomic;
   begin
      mem := val;
   end writeU32;

   function readU32 (addr : Unsigned_64) return Unsigned_32 is
      mem : Unsigned_32
         with Import, Address => To_Address (Integer_Address (addr)), Atomic;
   begin
      return mem;
   end readU32;

   ---------------------------------------------------------------------------
   --  open
   ---------------------------------------------------------------------------
   function open
     (sampleRate : Unsigned_32;
      channels   : Unsigned_16;
      direction  : Unsigned_64 := DIRECTION_OUTPUT)
      return StreamHandle
   is
      msg      : Message;
      localIdx : StreamIndex;
      found    : Boolean := False;
      isCap    : constant Boolean := direction = DIRECTION_INPUT;
      targetEp : constant CuBit.Handles.Endpoint :=
        (if isCap then Capture_Service else Service);
   begin
      if not CuBit.Handles.Valid (targetEp) then
         return NULL_STREAM;
      end if;

      --  Find a free local slot
      for i in StreamIndex loop
         if not streamTable (i).active then
            localIdx := i;
            found := True;
            exit;
         end if;
      end loop;

      if not found then
         return NULL_STREAM;
      end if;

      --  Send OP_AUDIO_OPEN to mixer via capCall
      --  words(0) = sampleRate
      --  words(1) = channels(16) | format(16) | direction(32 high)
      msg := (tag => (label  => OP_AUDIO_OPEN,
                      length => 2,
                      protocol  => 0, ipc => <>,
                      reserved  => 0),
              authorityTag => 0,
              words => (0 => Unsigned_64 (sampleRate),
                        1 => Unsigned_64 (channels) or
                             Shift_Left (Unsigned_64 (FORMAT_S16LE), 16) or
                             Shift_Left (direction, 32),
                        others => 0), senderDomain => <>);

      declare
         package HIPC renames CuBit.Handles.IPC;
         package MO renames CuBit.Handles.Memory_Objects;
         package MA renames Memory_Object_ABI;
         use type MA.Outcome;
         callRes  : constant HIPC.Call_Result :=
           HIPC.Call_With (targetEp, msg, CuBit.Messages.Wait_Forever,
                           [], Capacity => 1);
         accepted : HIPC.Accepted_Memory;
         mapped   : System.Address := System.Null_Address;
         ok       : Boolean := False;
         needPgs  : Unsigned_64;
         ignoreC  : HIPC.Close_Result;
         ignoreB  : Boolean;
         pragma Unreferenced (ignoreC, ignoreB);
      begin
         if not callRes.Answered or else msg.tag.label /= REPLY_OK
           or else callRes.Received.Count /= 1
           or else msg.words (2) > Unsigned_64 (Unsigned_32'Last)
           or else msg.words (3) > Unsigned_64 (Unsigned_32'Last)
         then
            if callRes.Received.Count > 0 then
               ignoreC := HIPC.Close (HIPC.Carried_At (callRes.Received, 1));
            end if;
            return NULL_STREAM;
         end if;

         accepted := HIPC.Accept_Memory (HIPC.Carried_At (callRes.Received, 1));
         if not accepted.OK then
            ignoreC := HIPC.Close (HIPC.Carried_At (callRes.Received, 1));
         else
            needPgs := (msg.words (2) + msg.words (3) + MA.Page_Bytes - 1) / MA.Page_Bytes;
            if MO.Page_Count_Of (accepted.Value) >= needPgs
              and then MO.Map (accepted.Value, Writable => True, Address => mapped) = MA.Done
              and then System."/=" (mapped, System.Null_Address)
            then
               ok := True;
            else
               ignoreB := MO.Close (accepted.Value);
            end if;
         end if;

         if not ok then
            --  Unusable: let the mixer close the stream it opened.
            msg := (tag => (label  => OP_AUDIO_CLOSE,
                            length => 1,
                            protocol  => 0, ipc => <>,
                            reserved  => 0),
                    authorityTag => 0,
                    words => (0 => msg.words (0), others => 0), senderDomain => <>);
            msg.tag := capCall (targetEp, msg, CuBit.Messages.Wait_Forever);
            return NULL_STREAM;
         end if;
         streamTable (localIdx) :=
           (active     => True,
            isCapture  => isCap,
            streamId   => msg.words (0),
            ringAddr   => Unsigned_64 (To_Integer (mapped)),
            ring       => accepted.Value,
            hdrSize    => Unsigned_32 (msg.words (2)),
            bufferSize => Unsigned_32 (msg.words (3)),
            channels   => channels);
      end;

      return (idx => localIdx, valid => True);
   end open;

   ---------------------------------------------------------------------------
   --  reserveWrite
   ---------------------------------------------------------------------------
   function reserveWrite
     (stream    : StreamHandle;
      maxFrames : Natural) return WriteReservation
   is
      s         : StreamRecord renames streamTable (stream.idx);
      hdrAddr   : constant Unsigned_64 := s.ringAddr;
      dataAddr  : constant Unsigned_64 := s.ringAddr + Unsigned_64 (s.hdrSize);
      wp        : Unsigned_32;
      rp        : Unsigned_32;
      used      : Unsigned_32;
      space     : Unsigned_32;
      frameSize : constant Unsigned_32 := Unsigned_32 (s.channels) * 2;
      toReserve : Natural;
      totalBytes : Unsigned_32;
      ringOff   : Unsigned_32;
      firstBytes : Unsigned_32;
      secondBytes : Unsigned_32;
   begin
      if not stream.valid or else not s.active or else maxFrames = 0 then
         return NULL_WRITE_RESERVATION;
      end if;

      wp := readU32 (hdrAddr + HDR_WRITE_PTR);
      rp := readU32 (hdrAddr + HDR_READ_PTR);

      --  The peer can modify shared header words, so validate the complete
      --  ring invariant once at this trust boundary before doing arithmetic.
      used := wp - rp;
      if s.bufferSize = 0 or else
         (s.bufferSize and (s.bufferSize - 1)) /= 0 or else frameSize = 0 or else
         s.bufferSize mod frameSize /= 0 or else used > s.bufferSize or else
         wp mod frameSize /= 0 or else rp mod frameSize /= 0
      then
         return NULL_WRITE_RESERVATION;
      end if;

      space := s.bufferSize - used;
      toReserve := Natural'Min
        (maxFrames, Natural (space / frameSize));
      if toReserve = 0 then
         return NULL_WRITE_RESERVATION;
      end if;

      totalBytes := Unsigned_32 (toReserve) * frameSize;
      ringOff := wp mod s.bufferSize;
      firstBytes := Unsigned_32'Min
        (totalBytes, s.bufferSize - ringOff);
      secondBytes := totalBytes - firstBytes;

      return
        (streamIdx     => stream.idx,
         startWritePtr => wp,
         frameBytes    => frameSize,
         frameCount    => toReserve,
         first         =>
           (address => To_Address
              (Integer_Address (dataAddr + Unsigned_64 (ringOff))),
            frames  => Natural (firstBytes / frameSize)),
         second        =>
           (address => (if secondBytes = 0 then System.Null_Address
                        else To_Address (Integer_Address (dataAddr))),
            frames  => Natural (secondBytes / frameSize)),
         valid         => True);
   end reserveWrite;

   function isReservationValid
     (reservation : WriteReservation) return Boolean is
   begin
      return reservation.valid;
   end isReservationValid;

   function reservedFrames (reservation : WriteReservation) return Natural is
   begin
      if reservation.valid then
         return reservation.frameCount;
      else
         return 0;
      end if;
   end reservedFrames;

   function firstSpan (reservation : WriteReservation) return BufferSpan is
   begin
      if reservation.valid then
         return reservation.first;
      else
         return (address => System.Null_Address, frames => 0);
      end if;
   end firstSpan;

   function secondSpan (reservation : WriteReservation) return BufferSpan is
   begin
      if reservation.valid then
         return reservation.second;
      else
         return (address => System.Null_Address, frames => 0);
      end if;
   end secondSpan;

   procedure commitWrite
     (stream      : StreamHandle;
      reservation : in out WriteReservation;
      frames      : Natural;
      committed   : out Boolean)
   is
      s : StreamRecord renames streamTable (stream.idx);
      expectedFrameBytes : constant Unsigned_32 :=
        Unsigned_32 (s.channels) * 2;
   begin
      committed := False;
      if not stream.valid or else not s.active or else
         not reservation.valid or else
         reservation.streamIdx /= stream.idx or else
         frames = 0 or else frames > reservation.frameCount or else
         reservation.frameBytes /= expectedFrameBytes or else
         readU32 (s.ringAddr + HDR_WRITE_PTR) /= reservation.startWritePtr
      then
         return;
      end if;

      writeU32
        (s.ringAddr + HDR_WRITE_PTR,
         reservation.startWritePtr +
           Unsigned_32 (frames) * reservation.frameBytes);
      reservation := NULL_WRITE_RESERVATION;
      committed := True;
      notify;
   end commitWrite;

   procedure cancelWrite (reservation : in out WriteReservation) is
   begin
      reservation := NULL_WRITE_RESERVATION;
   end cancelWrite;

   ---------------------------------------------------------------------------
   --  write
   ---------------------------------------------------------------------------
   function write (stream : StreamHandle;
                   buf    : System.Address;
                   frames : Natural) return Natural
   is
      reservation : WriteReservation := reserveWrite (stream, frames);
      span1       : constant BufferSpan := firstSpan (reservation);
      span2       : constant BufferSpan := secondSpan (reservation);
      frameBytes  : constant Natural :=
        (if reservation.valid then Natural (reservation.frameBytes) else 0);
      copiedFrames : Natural := 0;
      committed    : Boolean;
   begin
      if not reservation.valid then
         return 0;
      end if;

      if span1.frames > 0 then
         copyFirst : declare
            result : constant System.Address := CuBit.String.memcpy
              (span1.address, buf,
               Storage_Count (span1.frames * frameBytes));
            pragma Unreferenced (result);
         begin
            null;
         end copyFirst;
         copiedFrames := span1.frames;
      end if;
      if span2.frames > 0 then
         copySecond : declare
            result : constant System.Address := CuBit.String.memcpy
              (span2.address,
               buf + Storage_Offset (copiedFrames * frameBytes),
               Storage_Count (span2.frames * frameBytes));
            pragma Unreferenced (result);
         begin
            null;
         end copySecond;
         copiedFrames := copiedFrames + span2.frames;
      end if;

      commitWrite (stream, reservation, copiedFrames, committed);
      if committed then
         return copiedFrames;
      else
         return 0;
      end if;
   end write;

   ---------------------------------------------------------------------------
   --  read
   ---------------------------------------------------------------------------
   function read (stream : StreamHandle;
                  buf    : System.Address;
                  frames : Natural) return Natural
   is
      s         : StreamRecord renames streamTable (stream.idx);
      hdrAddr   : constant Unsigned_64 := s.ringAddr;
      dataAddr  : constant Unsigned_64 := s.ringAddr + Unsigned_64 (s.hdrSize);

      wp        : Unsigned_32;
      rp        : Unsigned_32;
      available : Unsigned_32;
      frameSize : constant Unsigned_32 := Unsigned_32 (s.channels) * 2;
      toRead    : Natural;
      readBytes : Unsigned_32;
      ringOff   : Unsigned_32;

      type ByteArray is array (Natural range <>) of Unsigned_8
         with Convention => C;

      dst : ByteArray (0 .. frames * Natural (frameSize) - 1)
         with Import, Address => buf;
   begin
      if not stream.valid or not s.active then
         return 0;
      end if;

      wp := readU32 (hdrAddr + HDR_WRITE_PTR);
      rp := readU32 (hdrAddr + HDR_READ_PTR);
      available := wp - rp;

      toRead := Natural'Min (frames, Natural (available / frameSize));
      if toRead = 0 then
         return 0;
      end if;

      readBytes := Unsigned_32 (toRead) * frameSize;

      for i in 0 .. Natural (readBytes) - 1 loop
         ringOff := (rp + Unsigned_32 (i)) mod s.bufferSize;
         copyByte : declare
            srcByte : Unsigned_8
               with Import,
                    Address => To_Address (Integer_Address (
                       dataAddr + Unsigned_64 (ringOff))),
                    Volatile;
         begin
            dst (i) := srcByte;
         end copyByte;
      end loop;

      --  Advance read pointer
      writeU32 (hdrAddr + HDR_READ_PTR, rp + readBytes);

      return toRead;
   end read;

   ---------------------------------------------------------------------------
   --  start
   ---------------------------------------------------------------------------
   procedure start (stream : StreamHandle) is
      s : StreamRecord renames streamTable (stream.idx);
   begin
      if stream.valid and s.active then
         writeU32 (s.ringAddr + HDR_STATE, STATE_RUNNING);
         notify;
      end if;
   end start;

   ---------------------------------------------------------------------------
   --  pause
   ---------------------------------------------------------------------------
   procedure pause (stream : StreamHandle) is
      s : StreamRecord renames streamTable (stream.idx);
   begin
      if stream.valid and s.active then
         writeU32 (s.ringAddr + HDR_STATE, STATE_PAUSED);
         notify;
      end if;
   end pause;

   ---------------------------------------------------------------------------
   --  stop
   ---------------------------------------------------------------------------
   procedure stop (stream : StreamHandle) is
      s : StreamRecord renames streamTable (stream.idx);
   begin
      if stream.valid and s.active then
         writeU32 (s.ringAddr + HDR_STATE, STATE_STOPPED);
         notify;
      end if;
   end stop;

   ---------------------------------------------------------------------------
   --  setVolume
   ---------------------------------------------------------------------------
   procedure setVolume (stream : StreamHandle;
                        vol : Volume)
   is
      msg    : Message;
      ignore : MessageTag;
      pragma Warnings (Off, ignore);
      s   : StreamRecord renames streamTable (stream.idx);
   begin
      if not stream.valid or not s.active then
         return;
      end if;

      msg := (tag => (label  => OP_AUDIO_SET_VOL,
                      length => 2,
                      protocol  => 0, ipc => <>,
                      reserved  => 0),
              authorityTag => 0,
              words => (0 => s.streamId,
                        1 => Unsigned_64 (volToU32 (vol)),
                        others => 0), senderDomain => <>);

      ignore := capCall
        ((if s.isCapture then Capture_Service else Service),
         msg, CuBit.Messages.Wait_Forever);
   end setVolume;

   ---------------------------------------------------------------------------
   --  close
   ---------------------------------------------------------------------------
   procedure close (stream : in out StreamHandle) is
      msg    : Message;
      ignore : MessageTag;
      pragma Warnings (Off, ignore);
      s   : StreamRecord renames streamTable (stream.idx);
      returned : Boolean;
      pragma Warnings (Off, returned);
   begin
      if not stream.valid or not s.active then
         return;
      end if;

      msg := (tag => (label  => OP_AUDIO_CLOSE,
                      length => 1,
                      protocol  => 0, ipc => <>,
                      reserved  => 0),
              authorityTag => 0,
              words => (0 => s.streamId, others => 0), senderDomain => <>);

      --  Close our CAP_MEMORY ring handle before closing the stream in mixer.
      returned := CuBit.Handles.Memory_Objects.Close (s.ring);
      s.ring := CuBit.Handles.Memory_Objects.No_Memory;
      ignore := capCall
        ((if s.isCapture then Capture_Service else Service),
         msg, CuBit.Messages.Wait_Forever);

      s.active := False;
      s.isCapture := False;
      stream.valid := False;
   end close;

   ---------------------------------------------------------------------------
   --  isValid
   ---------------------------------------------------------------------------
   function isValid (stream : StreamHandle) return Boolean is
   begin
      return stream.valid;
   end isValid;

   ---------------------------------------------------------------------------
   --  notify
   ---------------------------------------------------------------------------
   function Statistics (Stream : StreamHandle) return Stream_Statistics is
      S : StreamRecord renames streamTable (Stream.idx);
      Used, Frame_Bytes : Unsigned_32;
   begin
      if not Stream.valid or else not S.active then
         return (others => <>);
      end if;
      Frame_Bytes := Unsigned_32 (S.channels) * 2;
      Used := readU32 (S.ringAddr + HDR_WRITE_PTR) -
        readU32 (S.ringAddr + HDR_READ_PTR);
      if Frame_Bytes = 0 or else Used > S.bufferSize or else
        S.bufferSize mod Frame_Bytes /= 0 or else Used mod Frame_Bytes /= 0
      then
         return (others => <>);
      end if;
      return (True, Natural (Used / Frame_Bytes),
              Natural (S.bufferSize / Frame_Bytes),
              readU32 (S.ringAddr + HDR_UNDERRUNS),
              readU32 (S.ringAddr + HDR_OVERRUNS));
   end Statistics;

   function Playback (Stream : StreamHandle) return Playback_Status is
      Msg : Message;
      S : StreamRecord renames streamTable (Stream.idx);
      Frame_Bytes : constant Unsigned_32 := Unsigned_32 (S.channels) * 2;
   begin
      if not Stream.valid or else not S.active or else Frame_Bytes = 0 then
         return (others => <>);
      end if;
      Msg := (tag => (label => OP_AUDIO_PLAYBACK, length => 1, protocol => 0, ipc => <>, reserved => 0),
              authorityTag => 0,
              words => (0 => streamTable (Stream.idx).streamId, others => 0), senderDomain => <>);
      Msg.tag := capCall
        ((if S.isCapture then Capture_Service else Service),
         Msg, CuBit.Messages.Wait_Forever);
      if Msg.tag.label /= REPLY_OK or else Msg.tag.length /= 4 or else
        Msg.tag.protocol /= 0 or else Msg.tag.reserved /= 0 or else
        not CuBit.Audio_Playback.Valid
          (Msg.words (0), Msg.words (1), Msg.words (2),
           Unsigned_64 (S.bufferSize / Frame_Bytes), Msg.words (3))
      then
         return (others => <>);
      end if;
      return (True, Natural (Msg.words (0)), Natural (Msg.words (1)),
              Natural (S.bufferSize / Frame_Bytes), Natural (Msg.words (2)));
   end Playback;

   procedure notify is
      msg : constant Message :=
        (tag => (label => OP_AUDIO_WAKE, length => 0,
                 protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0,
         words => (others => 0), senderDomain => <>);
   begin
      if not CuBit.Handles.Valid (Service) then
         return;
      end if;

      --  Bound the synchronous handoff so a wake right after Audio.open or a
      --  previous notify waits briefly for mixer.svc to re-enter Receive
      --  without stalling indefinitely during active mixing.
      case CuBit.Handles.IPC.Send_One_Way
             (Service, msg, Timeout => 20)
      is
         when CuBit.Handles.IPC.Taken
            | CuBit.Handles.IPC.Timed_Out
            | CuBit.Handles.IPC.Not_Delivered =>
            null;
      end case;
   end notify;

end CuBit.Audio;
