pragma Ada_2022;
------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Userspace virtio-net driver — thin packet mover.
--
--  Initializes a virtio-net device (legacy or modern transport), reads its
--  MAC address, sets up RX and TX virtqueues and attaches to netstack as
--  one interface (CuBit.Net_Link, docs/net-link.md): frames through the
--  frame grant, the link's state in the grant's link block. All protocol
--  processing is netstack's.
--
--  DMA region at 0x7000_0000_0000 (mapped by kernel):
--    0x0000 .. 0x2FFF : RX vring (3 pages)
--    0x3000 .. 0x5FFF : TX vring (3 pages)
--    0x6000+          : Packet buffers (112 x 2K: 0-31 RX, 32-111 TX; the
--                       256 KiB region devmgr allocates holds 116)
------------------------------------------------------------------------------
with CuBit.Barriers;
with CuBit.Foundation;
with CuBit.Foundation.Lifecycle;
with CuBit.Foundation.Net_Driver;
with CuBit.Foundation.Runtime;
with Interfaces; use Interfaces;
with System; use System;
with System.Storage_Elements; use System.Storage_Elements;

with CuBit.Messages; use CuBit.Messages;
with CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Handles.Notifications;
with CuBit.Launch_Configurations;
with Launch_Configuration;
with Virtio;
with Virtio.Modern;
with Descriptor_Pool;
with CuBit.Frame_Rings;
with CuBit.Net_Link;
with CuBit.Kernel_ABI;
with CuBit.Handles.Memory_Objects;
with CuBit.Memory_Loans;
with Virtqueue_Index;
with CuBit.Virtio_Net_Control;
with CuBit.Device_Interrupts;
with Startup;

procedure main is
   use ASCII;

   DMA_BASE      : constant System.Address :=
      To_Address (16#0000_7000_0000_0000#);
   DMA_PHYS_BASE : Unsigned_64;

   --  RX queue = 0, TX queue = 1
   RX_QUEUE : constant Unsigned_16 := 0;
   TX_QUEUE : constant Unsigned_16 := 1;

   --  Buffer layout (devmgr maps 1 MiB): a receive buffer for every queue
   --  entry, so the device can hold a full window of frames while we are
   --  busy, then 80 TX buffers; each 2KB. TCP sends in bursts; the device
   --  may not have consumed earlier frames yet.
   NUM_RX_BUFS  : constant := Virtio.QUEUE_SIZE;
   NUM_TX_BUFS  : constant := 80;
   TX_BUF_FIRST : constant := NUM_RX_BUFS;
   package TX_Descriptors is new Descriptor_Pool (Count => NUM_TX_BUFS);
   --  Receive buffers with the device (posted): the device's returned ids
   --  are accepted only for buffers it holds, so none is posted twice.
   package RX_Buffers is new Descriptor_Pool (Count => NUM_RX_BUFS);
   RX_BUF_SIZE  : constant := 2048;

   --  The virtio-net header prepended to every packet: 10 bytes on a
   --  legacy device, 12 on a modern one (VERSION_1 adds num_buffers).
   LEGACY_NET_HDR_SIZE : constant := 10;
   MODERN_NET_HDR_SIZE : constant := 12;
   VIRTIO_NET_HDR_SIZE : Natural := LEGACY_NET_HDR_SIZE;
   --  The device is modern (virtio 1.0): registers in a memory BAR.
   modern : Boolean := False;

   --  vring area offsets within DMA region
   RX_VRING_OFFSET : constant Storage_Offset := 0;

   --  I/O base from sysinfo
   ioBase : Unsigned_16 := 0;

   --  MAC address (raw bytes)
   mac : array (0 .. 5) of Unsigned_8;

   package NL renames CuBit.Net_Link;
   package HIPC renames CuBit.Handles.IPC;
   package N renames CuBit.Handles.Notifications;
   REPLY_OK  : constant Unsigned_32 := CuBit.Kernel_ABI.Reply_OK;
   REPLY_ERR : constant Unsigned_32 := CuBit.Kernel_ABI.Reply_Error;
   --  The MTU we attach with (Ethernet's).
   ETHERNET_MTU : constant := 1_500;

   --  Where the device is (devmgr's launch configuration): names the
   --  interface.
   pciLocation : NL.PCI_Location := 0;

   --  Netstack connection state: the interface handle Attach answered and
   --  the frame grant.
   ifHandle       : NL.Interface_Handle;
   packetMem      : CuBit.Handles.Memory_Objects.Memory :=
     CuBit.Handles.Memory_Objects.No_Memory;
   grantBase      : System.Address := System.Null_Address;
   netstackWaker  : N.Waker := N.No_Waker;

   --  The link (VIRTIO_NET_F_STATUS): whether the device reports it; without
   --  it the link is always up (virtio 1.x 5.1.4).
   statusFeature    : Boolean := False;
   linkUp           : Boolean := True;
   hasIRQ           : Boolean := False;
   transportBound   : Boolean := False;
   deviceConfigured : Boolean := False;
   linkGeneration   : NL.Generation := NL.Never_Reported;

   ---------------------------------------------------------------------------
   --  RX vring components (overlay on DMA memory)
   ---------------------------------------------------------------------------
   rxDescs : Virtio.DescArray with
      Import, Address => DMA_BASE + RX_VRING_OFFSET;

   rxAvail : Virtio.VringAvail with
      Import, Address => DMA_BASE + RX_VRING_OFFSET + 16#1000#;

   rxUsed : Virtio.VringUsed with
      Import, Address => DMA_BASE + RX_VRING_OFFSET + 16#2000#;

   --  TX vring (starts at 0x3000)
   TX_VRING_OFFSET : constant Storage_Offset := 16#3000#;

   txDescs : Virtio.DescArray with
      Import, Address => DMA_BASE + TX_VRING_OFFSET;

   txAvail : Virtio.VringAvail with
      Import, Address => DMA_BASE + TX_VRING_OFFSET + 16#1000#;

   txUsed : Virtio.VringUsed with
      Import, Address => DMA_BASE + TX_VRING_OFFSET + 16#2000#;

   --  Packet buffers start at offset 0x6000
   PACKET_BUF_OFFSET : constant Storage_Offset := 16#6000#;

   --  Track our position in the used rings
   lastRXUsedIdx : Unsigned_16 := 0;
   lastTXUsedIdx : Unsigned_16 := 0;

   --  VIRTIO_F_EVENT_IDX (virtio 1.x 2.7.10): each side names the index at
   --  which it wants to hear from the other. Ours (used_event) follows our
   --  avail ring; the device's (avail_event) follows its used ring.
   eventIdx : Boolean := False;
   USED_EVENT_AT  : constant Storage_Offset := 4 + 2 * Virtio.QUEUE_SIZE;
   AVAIL_EVENT_AT : constant Storage_Offset := 4 + 8 * Virtio.QUEUE_SIZE;
   rxUsedEvent : Unsigned_16 with Volatile, Import,
     Address => DMA_BASE + RX_VRING_OFFSET + 16#1000# + USED_EVENT_AT;
   rxAvailEvent : Unsigned_16 with Volatile, Import,
     Address => DMA_BASE + RX_VRING_OFFSET + 16#2000# + AVAIL_EVENT_AT;
   txUsedEvent : Unsigned_16 with Volatile, Import,
     Address => DMA_BASE + TX_VRING_OFFSET + 16#1000# + USED_EVENT_AT;
   txAvailEvent : Unsigned_16 with Volatile, Import,
     Address => DMA_BASE + TX_VRING_OFFSET + 16#2000# + AVAIL_EVENT_AT;
   --  Our avail indices when we last decided whether to notify.
   rxKickedIdx, txKickedIdx : Unsigned_16 := 0;
   --  With EVENT_IDX, "no interrupt" is an event index half the index
   --  space ahead: the device will not reach it.
   FAR_AHEAD : constant Unsigned_16 := 16#8000#;

   --  Whether the device should interrupt on transmit completions.
   procedure setTXInterrupts (wanted : Boolean) is
      VRING_AVAIL_F_NO_INTERRUPT : constant Unsigned_16 := 1;
   begin
      if eventIdx then
         txUsedEvent := (if wanted then lastTXUsedIdx else lastTXUsedIdx + FAR_AHEAD);
      else
         txAvail.flags := (if wanted then 0 else VRING_AVAIL_F_NO_INTERRUPT);
      end if;
   end setTXInterrupts;

   --  A kick is due for a ring whose avail index moved from old to now.
   function kickDue (availEvent, now, old : Unsigned_16; usedFlags : Unsigned_16)
     return Boolean
   is
      VRING_USED_F_NO_NOTIFY : constant Unsigned_16 := 1;
      use Virtqueue_Index;
   begin
      if eventIdx then
         return Needs_Event (Index (availEvent), Index (now), Index (old));
      end if;
      return (usedFlags and VRING_USED_F_NO_NOTIFY) = 0;
   end kickDue;

   ---------------------------------------------------------------------------
   --  TX free descriptor stack
   ---------------------------------------------------------------------------
   --  Transmit descriptor ownership (proved, userspace/net/src
   --  descriptor_pool): the device's returned ids are accepted only for
   --  descriptors in flight, so no buffer is handed out twice.
   txPool : TX_Descriptors.Pool;
   rxPool : RX_Buffers.Pool;

   function allocTXDesc return Integer is
      d  : TX_Descriptors.Id;
      ok : Boolean;
   begin
      TX_Descriptors.Take (txPool, d, ok);
      return (if ok then d else -1);
   end allocTXDesc;

   procedure freeTXDesc (id : Unsigned_32) is
      ignore : Boolean;
   begin
      TX_Descriptors.Give_Back (txPool, id, ignore);
   end freeTXDesc;

   ---------------------------------------------------------------------------
   --  Print helpers (minimal set for driver diagnostics)
   ---------------------------------------------------------------------------
   function hexDigit (n : Unsigned_8) return Character is
      hex : constant String := "0123456789ABCDEF";
   begin
      return hex (Natural (n) + 1);
   end hexDigit;

   procedure printHex8 (val : Unsigned_8) is
      s : String (1 .. 2);
   begin
      s (1) := hexDigit (Shift_Right (val, 4) and 16#0F#);
      s (2) := hexDigit (val and 16#0F#);
      debugPrint (s);
   end printHex8;

   procedure printMAC is
   begin
      for i in mac'Range loop
         if i > 0 then
            debugPrint (":");
         end if;
         printHex8 (mac (i));
      end loop;
   end printMAC;

   procedure printDec (val : Unsigned_32) is
      buf : String (1 .. 10);
      pos : Natural := buf'Last;
      v   : Unsigned_32 := val;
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

   ---------------------------------------------------------------------------
   --  bufAddr - compute virtual address of a packet buffer by index
   ---------------------------------------------------------------------------
   function bufAddr (idx : Natural) return System.Address is
   begin
      return DMA_BASE + PACKET_BUF_OFFSET +
         Storage_Offset (idx) * Storage_Offset (RX_BUF_SIZE);
   end bufAddr;

   ---------------------------------------------------------------------------
   --  bufPhys - compute physical address of a packet buffer by index
   ---------------------------------------------------------------------------
   function bufPhys (idx : Natural) return Unsigned_64 is
   begin
      return DMA_PHYS_BASE +
         Unsigned_64 (PACKET_BUF_OFFSET) +
         Unsigned_64 (idx) * Unsigned_64 (RX_BUF_SIZE);
   end bufPhys;

   ---------------------------------------------------------------------------
   --  setupRXQueue
   ---------------------------------------------------------------------------
   procedure setupRXQueue is
      d  : RX_Buffers.Id;
      ok : Boolean;
   begin
      RX_Buffers.Initialize (rxPool);
      for i in 0 .. NUM_RX_BUFS - 1 loop
         rxDescs (i) := (addr  => bufPhys (i),
                         len   => RX_BUF_SIZE,
                         flags => Virtio.VRING_DESC_F_WRITE,
                         next  => 0);
      end loop;
      --  Post every buffer.
      for i in 0 .. NUM_RX_BUFS - 1 loop
         RX_Buffers.Take (rxPool, d, ok);
         rxAvail.ring (i) := Unsigned_16 (d);
      end loop;

      rxAvail.flags := 0;
      rxAvail.idx   := Unsigned_16 (NUM_RX_BUFS);
   end setupRXQueue;

   ---------------------------------------------------------------------------
   --  submitTX - send a frame via the TX virtqueue
   ---------------------------------------------------------------------------
   procedure notifyQueue (queue : Unsigned_16) is
   begin
      if modern then
         Virtio.Modern.Notify (queue);
      else
         Virtio.notifyQueue (ioBase, queue);
      end if;
   end notifyQueue;

   txPending : Boolean := False;
   --  At most this many frames in flight counts as sparse traffic.
   SPARSE_TX_FRAMES : constant := 2;

   procedure submitTX (frameAddr : System.Address; frameLen : Natural) is
      descIdx : Integer;
      txBuf   : System.Address;
   begin
      descIdx := allocTXDesc;
      if descIdx < 0 then
         debugPrint ("TX: no free descriptors" & LF);
         return;
      end if;

      --  TX descriptor D uses buffer TX_BUF_FIRST + D (the descriptor
      --  table has QUEUE_SIZE entries; buffer indices go past it).
      txBuf := bufAddr (TX_BUF_FIRST + descIdx);

      --  Zero the 10-byte virtio-net header
      declare
         vhdr : array (0 .. VIRTIO_NET_HDR_SIZE - 1) of Unsigned_8 with
            Import, Address => txBuf;
      begin
         for i in vhdr'Range loop
            vhdr (i) := 0;
         end loop;
      end;

      --  Copy frame data after the virtio-net header
      declare
         type Frame is array (0 .. frameLen - 1) of Unsigned_8;
         src : Frame with Import, Address => frameAddr;
         dst : Frame with
            Import, Address => txBuf + Storage_Offset (VIRTIO_NET_HDR_SIZE);
      begin
         dst := src;
      end;

      --  Set up the descriptor
      txDescs (descIdx) :=
         (addr  => bufPhys (TX_BUF_FIRST + descIdx),
          len   => Unsigned_32 (VIRTIO_NET_HDR_SIZE + frameLen),
          flags => 0,
          next  => 0);

      --  Add to available ring
      txAvail.ring (Natural (txAvail.idx mod Virtio.QUEUE_SIZE)) :=
         Unsigned_16 (descIdx);
      txAvail.idx := txAvail.idx + 1;

      --  The device is kicked once for a run of frames (kickTX).
      txPending := True;
   end submitTX;

   ---------------------------------------------------------------------------
   --  kickTX - tell the device about the frames added since the last kick,
   --  unless it asked not to be notified (it is already processing the
   --  ring: VRING_USED_F_NO_NOTIFY).
   ---------------------------------------------------------------------------
   procedure kickTX is
      usedFlags : Unsigned_16 with Volatile, Import, Address => txUsed'Address;
      now : constant Unsigned_16 := txAvail.idx;
   begin
      if txPending then
         txPending := False;
         --  The avail index must be visible before the device's event
         --  index (or flags) is read.
         CuBit.Barriers.Full_Barrier;
         if kickDue (txAvailEvent, now, txKickedIdx, usedFlags) then
            notifyQueue (TX_QUEUE);
         end if;
         txKickedIdx := now;
      end if;
   end kickTX;

   ---------------------------------------------------------------------------
   --  kickRX - after replenishing receive buffers, notify the device only
   --  if it asked to be (it had run out: VRING_USED_F_NO_NOTIFY clear).
   ---------------------------------------------------------------------------
   procedure kickRX is
      usedFlags : Unsigned_16 with Volatile, Import, Address => rxUsed'Address;
      now : constant Unsigned_16 := rxAvail.idx;
   begin
      --  The replenished avail index must be visible before the device's
      --  event index (or flags) is read.
      CuBit.Barriers.Full_Barrier;
      if now /= rxKickedIdx and then kickDue (rxAvailEvent, now, rxKickedIdx, usedFlags) then
         notifyQueue (RX_QUEUE);
      end if;
      rxKickedIdx := now;
   end kickRX;



   ---------------------------------------------------------------------------
   --  processTXUsed - reclaim completed TX descriptors
   ---------------------------------------------------------------------------
   procedure processTXUsed is
      use Virtqueue_Index;
      taken : constant Natural :=
        New_Entries (Index (lastTXUsedIdx), Index (txUsed.idx),
                     NUM_TX_BUFS - txPool.Top);
   begin
      for K in 1 .. taken loop
         freeTXDesc (txUsed.ring (Slot (Index (lastTXUsedIdx))).id);
         lastTXUsedIdx := lastTXUsedIdx + 1;
      end loop;
   end processTXUsed;

   --  Whether the device has returned completed TX descriptors in txUsed.
   function txUsedPending return Boolean is
      use Virtqueue_Index;
   begin
      return txPool.Top < NUM_TX_BUFS and then
        New_Entries (Index (lastTXUsedIdx), Index (txUsed.idx),
                     NUM_TX_BUFS - txPool.Top) > 0;
   end txUsedPending;

   ---------------------------------------------------------------------------
   --  The packet grant netstack lent us (layout in CuBit.Frame_Rings): we
   --  consume its transmit ring and produce into its receive ring.
   ---------------------------------------------------------------------------
   package Frames renames CuBit.Frame_Rings;
   package Frame_Ring renames CuBit.Frame_Rings.Rings;
   use type Frame_Ring.Index;
   attached : Boolean := False;   --  the grant is mapped and its size checked
   txRing   : Frame_Ring.Consumer;
   rxRing   : Frame_Ring.Producer;
   --  Our wake epoch in the transmit header (netstack reads it): a new
   --  nonzero value each time we are about to wait.
   txIdleEpoch : Unsigned_32 := 0;

   function txWord (Offset : Natural) return System.Address is
     (grantBase + Storage_Offset (Frames.Transmit_Header_At + Offset));
   function rxWord (Offset : Natural) return System.Address is
     (grantBase + Storage_Offset (Frames.Receive_Header_At + Offset));

   --  netstack has queued frames in the transmit ring.
   function txRingPending return Boolean is
   begin
      if not attached then
         return False;
      end if;
      declare
         produced : Unsigned_32 with Volatile, Import,
           Address => txWord (Frames.Produced_At);
      begin
         return Frame_Ring.Index (produced) /= txRing.Consumed;
      end;
   end txRingPending;

   --  Copy queued frames to the device; True if any were taken.
   function drainTXRing return Boolean is
      took : Boolean := False;
      ok   : Boolean;
   begin
      if not attached then
         return False;
      end if;
      declare
         produced : Unsigned_32 with Volatile, Import,
           Address => txWord (Frames.Produced_At);
         consumed : Unsigned_32 with Volatile, Import,
           Address => txWord (Frames.Consumed_At);
      begin
         --  netstack's count, read once; one that goes back or is more
         --  than a ring ahead is not ours to trust.
         Frame_Ring.Accept_Produced (txRing, Frame_Ring.Index (produced), ok);
         if not ok then
            return False;
         end if;
         --  The frames were written before the count was: read them after.
         CuBit.Barriers.Read_Barrier;
         while txRing.Available > 0 loop
            processTXUsed;
            if txPool.Top = 0 then
               --  Out of descriptors with frames waiting: let the device's
               --  completion wake us to reclaim them.
               setTXInterrupts (True);
               CuBit.Barriers.Full_Barrier;
               processTXUsed;
               exit when txPool.Top = 0;
            end if;
            setTXInterrupts (False);
            declare
               slot : constant System.Address :=
                 grantBase + Storage_Offset
                   (Frames.Transmit_Slot_At (Frame_Ring.Head_Slot (txRing)));
               len : Unsigned_32 with Volatile, Import,
                 Address => slot + Storage_Offset (Frames.Length_At);
               frameLen : constant Unsigned_32 := len;   --  read once
            begin
               if Frames.Fits (frameLen) then
                  submitTX (slot + Storage_Offset (Frames.Frame_At), Natural (frameLen));
               end if;
            end;
            Frame_Ring.Release (txRing);
            took := True;
         end loop;
         if took then
            --  Copied out before the slots are handed back.
            CuBit.Barriers.Write_Barrier;
            consumed := Unsigned_32 (txRing.Consumed);
            kickTX;
         end if;
      end;
      return took;
   end drainTXRing;

   ---------------------------------------------------------------------------
   --  processRX - check used ring, forward packets to netstack via grant
   ---------------------------------------------------------------------------
   --  Received frames go to netstack through the grant's receive ring
   --  (netstack's drainRXRing reads it; layout in CuBit.Frame_Rings).
   --  - produced (ours) and consumed (netstack's) are free-running counts;
   --  - space wanted (ours): the ring was full; netstack answers our parked
   --    transmit wait once it frees slots;
   --  - wake (netstack's): a nonzero epoch while netstack is idle; one
   --    receive doorbell (one-way) per epoch wakes it.
   --  No call and no reply per batch: we never wait for netstack.
   type Frame_Bytes is array (Natural range <>) of Unsigned_8;
   rxRungEpoch : Unsigned_32 := 0;   --  the netstack epoch we last woke
   --  processRX stopped at a full ring: the used entries left are not new
   --  work until netstack frees a slot.
   rxBlocked   : Boolean := False;

   --  Take netstack's consumed count if it is sane (a bad one frees
   --  nothing); True if a frame fits.
   function rxSpace return Boolean is
      consumed : Unsigned_32 with Volatile, Import,
        Address => rxWord (Frames.Consumed_At);
      ignore : Boolean;
   begin
      Frame_Ring.Accept_Consumed (rxRing, Frame_Ring.Index (consumed), ignore);
      return Frame_Ring.Space (rxRing) > 0;
   end rxSpace;

   --  Publish the frames written so far and wake netstack if it is idle.
   procedure publishRX is
      produced : Unsigned_32 with Volatile, Import,
        Address => rxWord (Frames.Produced_At);
      doorbell : Unsigned_32 with Volatile, Import,
        Address => rxWord (Frames.Wake_At);
      epoch : Unsigned_32;
      ignore : Unsigned_64;
   begin
      --  The frames were written before the count that hands them over.
      CuBit.Barriers.Write_Barrier;
      produced := Unsigned_32 (rxRing.Produced);
      --  The count must be visible before the flag is read.
      CuBit.Barriers.Full_Barrier;
      epoch := doorbell;
      if epoch /= 0 and then epoch /= rxRungEpoch then
         rxRungEpoch := epoch;
         if N.Valid (netstackWaker) then
            ignore := N.Wake (netstackWaker);
         end if;
      end if;
   end publishRX;

   --  Room for one more frame; if the ring is full, ask netstack to say
   --  when it has taken some (and look once more after asking).
   function rxRoom return Boolean is
      wanted : Unsigned_32 with Volatile, Import,
        Address => rxWord (Frames.Space_Wanted_At);
   begin
      if rxSpace then
         if wanted /= 0 then
            wanted := 0;
         end if;
         return True;
      end if;
      wanted := 1;
      CuBit.Barriers.Full_Barrier;
      if rxSpace then
         wanted := 0;
         return True;
      end if;
      return False;
   end rxRoom;

   --  The device returned receive buffer Raw: take it back if it is one it
   --  holds (True), and post a free buffer in its place.
   function takeBackRX (Raw : Unsigned_32) return Boolean is
      d  : RX_Buffers.Id;
      ok : Boolean;
   begin
      RX_Buffers.Give_Back (rxPool, Raw, ok);
      if ok then
         RX_Buffers.Take (rxPool, d, ok);
         rxAvail.ring (Virtqueue_Index.Slot (Virtqueue_Index.Index (rxAvail.idx))) :=
           Unsigned_16 (d);
         rxAvail.idx := rxAvail.idx + 1;
         return True;
      end if;
      return False;
   end takeBackRX;

   procedure processRX is
      usedIdx : Unsigned_16;
      descIdx : Unsigned_32;
      pktLen  : Unsigned_32;
      pktBuf  : System.Address;
      ethLen  : Natural;
      put     : Boolean := False;
   begin
      usedIdx := rxUsed.idx;
      declare
         use Virtqueue_Index;
         returned : constant Natural :=
           New_Entries (Index (lastRXUsedIdx), Index (usedIdx), NUM_RX_BUFS - rxPool.Top);
      begin
         --  A full ring leaves the rest in the device's used ring until
         --  netstack frees slots (it answers our transmit wait). Before netstack
         --  attaches, frames are dropped.
         for K in 1 .. returned loop
            exit when attached and then not rxRoom;
            descIdx := rxUsed.ring (Slot (Index (lastRXUsedIdx))).id;
            pktLen  := rxUsed.ring (Slot (Index (lastRXUsedIdx))).len;
            lastRXUsedIdx := lastRXUsedIdx + 1;
            --  Only a buffer the device holds is read, and posted again once
            --  copied; an id that is not one (a device fault) is skipped.
            if descIdx < NUM_RX_BUFS and then attached and then
              rxPool.In_Flight (Natural (descIdx)) and then
              pktLen > Unsigned_32 (VIRTIO_NET_HDR_SIZE + 14) and then
              Natural (pktLen) - VIRTIO_NET_HDR_SIZE <= Frames.Maximum_Frame
            then
               pktBuf := bufAddr (Natural (descIdx));
               ethLen := Natural (pktLen) - VIRTIO_NET_HDR_SIZE;
               declare
                  slot : constant System.Address :=
                    grantBase + Storage_Offset
                      (Frames.Receive_Slot_At (Frame_Ring.Next_Slot (rxRing)));
                  src : Frame_Bytes (0 .. ethLen - 1) with
                     Import, Address =>
                        pktBuf + Storage_Offset (VIRTIO_NET_HDR_SIZE);
                  dst : Frame_Bytes (0 .. ethLen - 1) with
                     Import, Address => slot + Storage_Offset (Frames.Frame_At);
                  lenField : Unsigned_32 with Import,
                    Address => slot + Storage_Offset (Frames.Length_At);
               begin
                  dst := src;
                  lenField := Unsigned_32 (ethLen);
               end;
               Frame_Ring.Commit (rxRing);   --  rxRoom found space
               put := True;
            end if;
            if takeBackRX (descIdx) then
               null;   --  replenished
            end if;
         end loop;
      end;
      rxBlocked := lastRXUsedIdx /= usedIdx;
      if put then
         publishRX;
      end if;
   end processRX;

   ---------------------------------------------------------------------------
   --  The link block (CuBit.Frame_Rings.Link_At, docs/net-link.md section
   --  3): the generation (a seqlock: odd while we write) and the report.
   ---------------------------------------------------------------------------
   function linkWord (W : Frames.Link_Word_Index) return System.Address is
     (grantBase + Storage_Offset (Frames.Link_Word_At (W)));

   --  Publish the link's state, then wake netstack if it is idle (the
   --  receive doorbell, once per netstack epoch: no message per change).
   procedure publishLink is
      generation : Unsigned_32 with Volatile, Import,
        Address => linkWord (Frames.Link_Generation_Word);
      state : constant NL.Link_State :=
        (if linkUp then (Condition => NL.Up, Detail => (Kind => NL.Ethernet, Speed => 0))
         else (Condition => NL.Down, Reason => NL.No_Carrier));
      report : constant NL.Report_Words := NL.Encode (state);
      doorbell : Unsigned_32 with Volatile, Import,
        Address => rxWord (Frames.Wake_At);
      epoch : Unsigned_32;
      ignore : Unsigned_64;
   begin
      if not attached then
         return;
      end if;
      linkGeneration := NL.Begin_Write (linkGeneration);
      generation := linkGeneration;
      CuBit.Barriers.Write_Barrier;
      for W in NL.Report_Index loop
         declare
            word : Unsigned_32 with Volatile, Import, Address => linkWord (W);
         begin
            word := report (W);
         end;
      end loop;
      CuBit.Barriers.Write_Barrier;
      linkGeneration := NL.End_Write (linkGeneration);
      generation := linkGeneration;
      --  The report must be visible before netstack's epoch is read.
      CuBit.Barriers.Full_Barrier;
      epoch := doorbell;
      if epoch /= 0 and then epoch /= rxRungEpoch then
         rxRungEpoch := epoch;
         if N.Valid (netstackWaker) then
            ignore := N.Wake (netstackWaker);
         end if;
      end if;
      debugPrint (if linkUp then "virtio-net: link up" & LF else "virtio-net: link down" & LF);
   end publishLink;

   --  The device's link now (always up without VIRTIO_NET_F_STATUS).
   function deviceLinkUp return Boolean is
      status : Unsigned_16;
   begin
      if not statusFeature then
         return True;
      end if;
      status := (if modern then Virtio.Modern.Net_Status else Virtio.netStatus (ioBase));
      return (status and Virtio.VIRTIO_NET_S_LINK_UP) /= 0;
   end deviceLinkUp;

   ---------------------------------------------------------------------------
   --  attachToNetstack - Attach (CuBit.Net_Link): our interface's handle and
   --  the frame grant back.
   ---------------------------------------------------------------------------
   procedure attachToNetstack is
      request : constant NL.Attach_Request :=
        (Kind     => NL.Ethernet,
         Address  => [for I in NL.Octet_Index => mac (I)],
         Size     => ETHERNET_MTU,
         Offload  => NL.No_Offloads,
         Identity => (Kind => NL.PCI_Function, Location => pciLocation));
      words : constant NL.Words3 := NL.Encode (request);
      attachMsg : Message :=
        (tag      => (label  => NL.Label (NL.Attach),
                      length => Unsigned_8 (NL.Request_Words (NL.Attach)),
                      protocol  => 0, ipc => <>,
                      reserved  => 0),
         authorityTag => 0,
         words    => [0 => words (0), 1 => words (1), 2 => words (2), others => 0], senderDomain => <>);
      replyTag : MessageTag;
      ownWaker : N.Waker := N.No_Waker;
      wakerOut : N.ABI.Outcome;
      result   : HIPC.Call_Result;
      ignoreClose : Boolean;
      use type N.ABI.Outcome;
   begin
      wakerOut := N.Mint_Thread_Waker (Badge => 2, Grant => False, Result => ownWaker);
      if wakerOut = N.ABI.Ok then
         result := HIPC.Call_With
           (Startup.Netstack, attachMsg, CuBit.Messages.Wait_Forever,
            [1 => HIPC.Moved (ownWaker)], Capacity => 2);
         if not result.Sent_Taken then
            ignoreClose := N.Close (ownWaker);
         end if;
      else
         result := HIPC.Call_With
           (Startup.Netstack, attachMsg, CuBit.Messages.Wait_Forever,
            HIPC.Sent_Handles'(1 .. 0 => <>), Capacity => 2);
      end if;
      replyTag := (if result.Answered then result.Tag else NULL_TAG);
      if replyTag.label /= REPLY_OK then
         for K in 1 .. result.Received.Count loop
            declare
               ignored : constant HIPC.Close_Result :=
                 HIPC.Close (HIPC.Carried_At (result.Received, K));
               pragma Unreferenced (ignored);
            begin
               null;
            end;
         end loop;
         debugPrint ("virtio-net: netstack refused the attach (");
         printDec (Unsigned_32 (attachMsg.words (0) and 16#FFFF_FFFF#));
         debugPrint (")" & LF);
         return;
      end if;
      declare
         memCarried : HIPC.Carried;
         hasMem : Boolean := False;
         mappedBytes : Unsigned_64;
      begin
         for K in 1 .. result.Received.Count loop
            declare
               carried : constant HIPC.Carried := HIPC.Carried_At (result.Received, K);
               taken : constant HIPC.Accepted_Waker := HIPC.Accept_Waker (carried);
            begin
               if taken.OK and then not N.Valid (netstackWaker) then
                  netstackWaker := taken.Value;
               elsif not hasMem then
                  memCarried := carried;
                  hasMem := True;
               else
                  declare
                     ignored : constant HIPC.Close_Result := HIPC.Close (carried);
                     pragma Unreferenced (ignored);
                  begin
                     null;
                  end;
               end if;
            end;
         end loop;
         attached := NL.Valid_Handle_Word (attachMsg.words (0)) and then hasMem;
         if attached then
            ifHandle := NL.Handle_Of (attachMsg.words (0));
            CuBit.Memory_Loans.Map_Carried
              (memCarried, Frames.Grant_Bytes, Writable => True,
               Mem => packetMem, Base => grantBase, Mapped_Bytes => mappedBytes,
               OK => attached);
         elsif hasMem then
            declare
               ignored : constant HIPC.Close_Result := HIPC.Close (memCarried);
               pragma Unreferenced (ignored);
            begin
               null;
            end;
         end if;
      end;
      if not attached then
         debugPrint ("virtio-net: packet grant refused" & LF);
         return;
      end if;
      debugPrint ("virtio-net: attached to netstack, interface ");
      printDec (ifHandle.Slot);
      debugPrint ("" & LF);
      --  The first report: until it, netstack counts the link down.
      linkUp := deviceLinkUp;
      publishLink;
   end attachToNetstack;

   ---------------------------------------------------------------------------
   --  Foundation lifecycle & fast-path callbacks
   ---------------------------------------------------------------------------
   procedure Reset_Transport is
   begin
      if transportBound then
         if modern then
            Virtio.Modern.Reset;
         elsif ioBase /= 0 then
            Virtio.resetDevice (ioBase);
         end if;
         transportBound := False;
      end if;
   end Reset_Transport;

   procedure Configure_Virtio_Net
     (Has_Config            : Boolean;
      From                  : CuBit.Messages.Process_ID;
      Request               : CuBit.Messages.Message;
      Config_OK             : out Boolean;
      IRQ                   : out CuBit.Handles.Interrupt;
      IRQ_Count             : out Positive;
      Bind_IRQ_To_Thread    : out Boolean;
      Send_Reply            : out Boolean;
      Reply_Label           : out CuBit.Foundation.Operation_Label;
      Bind_IRQ_Before_Reply : out Boolean)
   is
      devQSz : Unsigned_16;
      rxPFN  : Unsigned_32;
      txPFN  : Unsigned_32;
      ignore : Unsigned_64;
      pragma Unreferenced (ignore);
   begin
      Config_OK             := False;
      IRQ                   := CuBit.Handles.No_Interrupt;
      IRQ_Count             := 1;
      Bind_IRQ_To_Thread    := True;
      Send_Reply            := Has_Config and then From /= No_Process;
      Reply_Label           := CuBit.Foundation.Operation_Label (REPLY_ERR);
      Bind_IRQ_Before_Reply := False;
      deviceConfigured      := False;

      debugPrint ("virtio-net: starting..." & LF);
      --  The legacy transport's register ports (absent for a modern device,
      --  whose BAR devmgr maps).
      if Startup.Registers.Present then
         Virtio.Bind_Ports (Startup.Registers.Value);
      end if;

      --  Bind startup to the registered device manager's kernel-supplied sender
      --  identity; netstack's TX endpoint cannot impersonate the configurator.
      declare
         use CuBit.Virtio_Net_Control;
         valid : Boolean := Has_Config and then
           From /= No_Process and then
           From = Registered_Driver (DRIVER_DEVMGR);
      begin
         if valid and then Request.tag.label = Operation'Enum_Rep (Configure_MSIX) then
            valid := Request.tag.length = 1 and then
              Request.words (0) in 1 .. 16#FFE0# and then
              Startup.Registers.Present;
            if valid then
               ioBase := Unsigned_16 (Request.words (0));
               transportBound := True;
            end if;
         elsif valid and then Request.tag.label = Operation'Enum_Rep (Configure_Modern) then
            valid := Request.tag.length = 3 and then
              High (Request.words (2)) = 0;
            if valid then
               Virtio.Modern.Bind
                 (Common     => Low (Request.words (0)),
                  Device     => High (Request.words (0)),
                  Notify     => Low (Request.words (1)),
                  Multiplier => High (Request.words (1)),
                  Mapped     => Low (Request.words (2)),
                  OK         => valid);
               modern := valid;
               transportBound := valid;
            end if;
         else
            valid := False;
         end if;
         hasIRQ := Startup.Device.Present and then
           CuBit.Device_Interrupts.Block_Of (Startup.Device.Value).Valid;
         if not valid or else (not modern and then not hasIRQ) then
            modern := False;
            transportBound := False;
            return;
         end if;
      end;

      if modern then
         VIRTIO_NET_HDR_SIZE := MODERN_NET_HDR_SIZE;
         debugPrint ("virtio-net: modern (virtio 1.0) transport" & LF);
      else
         debugPrint ("virtio-net: ioBase=0x");
         printHex8 (Unsigned_8 (Shift_Right (ioBase, 8)));
         printHex8 (Unsigned_8 (ioBase and 16#FF#));
         debugPrint ("" & LF);
      end if;

      --  2. The DMA region's device address and the device's location, from
      --  devmgr's launch configuration (devmgr allocated the region at
      --  DMA_BASE).
      declare
         Configuration : Launch_Configuration.Network_Device_Configuration;
         Configured    : Boolean;
      begin
         CuBit.Launch_Configurations.Get (Configuration, Configured);
         if not Configured or else Configuration.DMA = 0 then
            Reset_Transport;
            debugPrint ("virtio-net: no DMA region configured." & LF);
            return;
         end if;
         DMA_PHYS_BASE := Configuration.DMA;
         pciLocation := NL.PCI_Location (Configuration.Location);
      end;

      --  3. Initialize the device and read its MAC address.
      if modern then
         declare
            agreed : Unsigned_64;
            ok     : Boolean;
         begin
            Virtio.Modern.Negotiate
              (Virtio.Modern.F_VERSION_1 or Virtio.Modern.F_NET_MAC or
               Virtio.Modern.F_EVENT_IDX or Virtio.Modern.F_NET_STATUS or
               Virtio.Modern.F_ACCESS_PLATFORM, agreed, ok);
            eventIdx := (agreed and Virtio.Modern.F_EVENT_IDX) /= 0;
            statusFeature := (agreed and Virtio.Modern.F_NET_STATUS) /= 0;
            if not ok then
               debugPrint ("virtio-net: feature negotiation failed" & LF);
               Reset_Transport;
               return;
            end if;
         end;
         for i in mac'Range loop
            mac (i) := Virtio.Modern.Device_Byte (i);
         end loop;
      else
         declare
            agreed : Unsigned_32;
         begin
            Virtio.initDevice (ioBase, agreed);
            statusFeature := (agreed and Virtio.VIRTIO_NET_F_STATUS) /= 0;
         end;
         --  MSI-X-enabled legacy MAC address (BAR0+0x18).
         for i in mac'Range loop
            mac (i) := Unsigned_8 (portInp8 (Virtio.Bound_Ports, ioBase + Virtio.REG_NET_MAC +
                                              Unsigned_16 (i)) and 16#FF#);
         end loop;
      end if;
      debugPrint ("virtio-net: MAC=");
      printMAC;
      debugPrint ("" & LF);

      --  4. The rings: zeroed (6 pages: 3 RX + 3 TX), every receive buffer
      --  posted, no transmit completion interrupts (descriptors are
      --  reclaimed on each pass of the loop; drainTXRing re-enables them if
      --  it runs out).
      declare
         zeroArea : array (0 .. 16#5FFF#) of Unsigned_8 with
            Import, Address => DMA_BASE;
      begin
         for i in zeroArea'Range loop
            zeroArea (i) := 0;
         end loop;
      end;
      setupRXQueue;
      txAvail.idx   := 0;
      if eventIdx then
         txAvail.flags := 0;
         rxUsedEvent := 0;   --  interrupt for the first frame
      end if;
      setTXInterrupts (False);
      rxKickedIdx := rxAvail.idx;
      TX_Descriptors.Initialize (txPool);

      --  5. Tell the device where they are; every vector is MSI-X entry
      --  CuBit.Virtio_Net_Control.MSIX_Entry.
      if modern then
         declare
            RING_AVAIL : constant := 16#1000#;
            RING_USED  : constant := 16#2000#;
            rxPhys : constant Unsigned_64 := DMA_PHYS_BASE + Unsigned_64 (RX_VRING_OFFSET);
            txPhys : constant Unsigned_64 := DMA_PHYS_BASE + Unsigned_64 (TX_VRING_OFFSET);
            msixVec : constant Unsigned_16 :=
              (if hasIRQ then CuBit.Virtio_Net_Control.MSIX_Entry else 16#FFFF#);
            ok, ok2, ok3 : Boolean;
         begin
            Virtio.Modern.Setup_Queue
              (RX_QUEUE, Virtio.QUEUE_SIZE, rxPhys, rxPhys + RING_AVAIL, rxPhys + RING_USED,
               msixVec, ok);
            Virtio.Modern.Setup_Queue
              (TX_QUEUE, Virtio.QUEUE_SIZE, txPhys, txPhys + RING_AVAIL, txPhys + RING_USED,
               msixVec, ok2);
            Virtio.Modern.Set_Config_Vector (msixVec, ok3);
            if not (ok and then ok2 and then ok3) then
               debugPrint ("virtio-net: queue setup failed" & LF);
               Reset_Transport;
               return;
            end if;
         end;
         Virtio.Modern.Start;
      else
         Virtio.selectQueue (ioBase, RX_QUEUE);
         devQSz := Virtio.getQueueSize (ioBase);
         if Natural (devQSz) /= Virtio.QUEUE_SIZE then
            debugPrint ("virtio-net: unexpected legacy queue size" & LF);
            Reset_Transport;
            return;
         end if;
         rxPFN := Unsigned_32 (DMA_PHYS_BASE / 4096);
         Virtio.setQueueAddr (ioBase, rxPFN);
         if not Virtio.setQueueVector (ioBase) then
            Reset_Transport;
            return;
         end if;
         Virtio.selectQueue (ioBase, TX_QUEUE);
         txPFN := Unsigned_32 ((DMA_PHYS_BASE + Unsigned_64 (TX_VRING_OFFSET)) / 4096);
         Virtio.setQueueAddr (ioBase, txPFN);
         if not Virtio.setQueueVector (ioBase) then
            Reset_Transport;
            return;
         end if;
         ignore := portOutp16 (Virtio.Bound_Ports, ioBase + Virtio.REG_CONFIG_MSIX_VECTOR,
                               CuBit.Virtio_Net_Control.MSIX_Entry);
         if portInp16 (Virtio.Bound_Ports, ioBase + Virtio.REG_CONFIG_MSIX_VECTOR) /=
           Unsigned_64 (CuBit.Virtio_Net_Control.MSIX_Entry)
         then
            Reset_Transport;
            return;
         end if;
         Virtio.startDevice (ioBase);
      end if;

      --  Devmgr may now unmask the function. Net_Driver binds our IRQ
      --  notification BEFORE replying REPLY_OK so any IRQ before our wait is
      --  retained by the kernel notification latch.
      deviceConfigured      := True;
      Config_OK             := True;
      IRQ                   := (if hasIRQ then Startup.Device.Value else CuBit.Handles.No_Interrupt);
      IRQ_Count             := 1;
      Bind_IRQ_To_Thread    := True;
      Send_Reply            := True;
      Reply_Label           := CuBit.Foundation.Operation_Label (REPLY_OK);
      Bind_IRQ_Before_Reply := hasIRQ;
      debugPrint (if hasIRQ then "virtio-net: MSI-X RX/TX/config vectors ready" & LF
                  else "virtio-net: RX/TX queues ready (polled)" & LF);
   end Configure_Virtio_Net;

   procedure Probe_Virtio_Net
     (Present   : out Boolean;
      IRQ       : out CuBit.Handles.Interrupt;
      IRQ_Count : out Positive)
   is
   begin
      Present   := deviceConfigured;
      IRQ       := CuBit.Handles.No_Interrupt;
      IRQ_Count := 1;
      if not Present then
         return;
      end if;

      --  7. Notify device that RX buffers are available
      notifyQueue (RX_QUEUE);

      debugPrint ("virtio-net: queues configured, waiting for netstack." & LF);

      --  8. Attach to netstack service
      attachToNetstack;
   end Probe_Virtio_Net;

   procedure On_Virtio_IRQ
     (Bits : Unsigned_64;
      Done : in out Boolean)
   is
      pragma Unreferenced (Bits, Done);
   begin
      --  A configuration change shares the vector with the queues: on an
      --  interrupt, look at the link.
      if statusFeature and then attached and then deviceLinkUp /= linkUp then
         linkUp := not linkUp;
         publishLink;
      end if;
   end On_Virtio_IRQ;

   procedure Poll_Virtio_Data_Plane
     (Did_Work : out Boolean;
      Done     : in out Boolean)
   is
      pragma Unreferenced (Done);
      txUsedBefore : constant Unsigned_16 := lastTXUsedIdx;
   begin
      Did_Work := False;

      --  Reclaim TX even when no RX arrives, before accepting another send.
      processTXUsed;
      if lastTXUsedIdx /= txUsedBefore then
         Did_Work := True;
      end if;

      --  Every frame netstack has queued, while descriptors last; one kick.
      if drainTXRing then
         Did_Work := True;
      end if;

      --  Inspect durable ring state, not the number of coalesced IRQs.
      if lastRXUsedIdx /= rxUsed.idx and then
        (not rxBlocked or else rxSpace)
      then
         Did_Work := True;
         processRX;
         processTXUsed;
         kickRX;
      end if;
   end Poll_Virtio_Data_Plane;

   --  Fast, VM-exit-free Poll_While_Busy probe: checks RX used entries,
   --  netstack's TX ring, and TX completion descriptors (txUsedPending) so
   --  in-flight TX buffers are reclaimed during the 50 us burst window while
   --  TX completion interrupts remain suppressed.
   function Quick_Virtio_Work_Pending return Boolean is
   begin
      return (lastRXUsedIdx /= rxUsed.idx and then (not rxBlocked or else rxSpace))
        or else (txPool.Top > 0 and then txRingPending)
        or else txUsedPending;
   end Quick_Virtio_Work_Pending;

   --  NAPI-style sleep-arming (Dekker protocol): once the 50 us Poll_While_Busy
   --  burst window goes quiet, arm netstack's TX wake epoch and virtqueue
   --  event indices, issue Full_Barrier, and recheck TX/RX/TX-used rings
   --  before sleeping at 0% CPU.
   procedure Arm_Virtio_Doorbell_And_Recheck (Work_Found : out Boolean) is
   begin
      Work_Found := False;
      --  About to wait: publish a new doorbell epoch so netstack wakes
      --  us once, then look at its TX ring once more (it may have
      --  published frames before it could see the epoch).
      if attached then
         declare
            epochWord : Unsigned_32 with Volatile, Import,
              Address => txWord (Frames.Wake_At);
            produced : Unsigned_32 with Volatile, Import,
              Address => txWord (Frames.Produced_At);
         begin
            txIdleEpoch :=
              (if txIdleEpoch = Unsigned_32'Last then 1 else txIdleEpoch + 1);
            epochWord := txIdleEpoch;
            --  A lone frame in flight (a request awaiting its reply) or an
            --  exhausted TX pool (waiting on a completion to drain queued
            --  frames): arm TX completion interrupts so we do not sleep
            --  until a descriptor finishes. Bulk sending with free space
            --  reclaims descriptors on the loop's passes instead.
            setTXInterrupts (txPool.Top = 0 or else
                             NUM_TX_BUFS - txPool.Top in 1 .. SPARSE_TX_FRAMES);
            --  Receive interrupts, off while we poll, are armed for the
            --  next frame only now that we are about to wait.
            if eventIdx then
               rxUsedEvent := lastRXUsedIdx;
            end if;
            CuBit.Barriers.Full_Barrier;
            if (txPool.Top > 0 and then
                Frame_Ring.Index (produced) /= txRing.Consumed)
              or else txUsedPending
              or else (eventIdx and then rxUsed.idx /= lastRXUsedIdx and then
                       (not rxBlocked or else rxSpace))
            then
               epochWord := 0;
               Work_Found := True;   --  work ready: drain, do not wait
            end if;
         end;
      end if;
   end Arm_Virtio_Doorbell_And_Recheck;

   procedure Slow_Tick_Virtio
     (Now  : CuBit.Foundation.Milliseconds;
      Done : in out Boolean)
   is
      pragma Unreferenced (Now, Done);
   begin
      if not hasIRQ and then statusFeature and then attached
        and then deviceLinkUp /= linkUp
      then
         linkUp := not linkUp;
         publishLink;
      end if;
   end Slow_Tick_Virtio;

   function Virtio_Needs_Deadline_Clock return Boolean is
   begin
      return not hasIRQ;
   end Virtio_Needs_Deadline_Clock;

   function Virtio_Next_Deadline
     (Now : CuBit.Foundation.Milliseconds) return CuBit.Foundation.Milliseconds
   is
      use type CuBit.Foundation.Milliseconds;
   begin
      if hasIRQ then
         return CuBit.Foundation.Runtime.Wait_Forever_Ms;
      elsif Now <= CuBit.Foundation.Milliseconds'Last - 5 then
         return Now + 5;
      else
         return CuBit.Foundation.Milliseconds'Last;
      end if;
   end Virtio_Next_Deadline;

   procedure Quiesce_Virtio_Net is
      Ignore_Close : Boolean;
      pragma Unreferenced (Ignore_Close);
   begin
      Reset_Transport;
      attached := False;
      grantBase := System.Null_Address;
      if CuBit.Handles.Memory_Objects.Valid (packetMem) then
         CuBit.Memory_Loans.Close_Mapped (packetMem);
      end if;
      if N.Valid (netstackWaker) then
         Ignore_Close := N.Close (netstackWaker);
         netstackWaker := N.No_Waker;
      end if;
   end Quiesce_Virtio_Net;

   --  NAPI-style hybrid interrupt-when-idle / poll-when-busy driver loop:
   --  the 50 us Poll_While_Busy window suppresses virtqueue interrupt storms,
   --  MMIO/PIO VM-exits, and cross-CPU IPIs/syscalls during bursts, then
   --  re-arms doorbells & event indices with Full_Barrier + recheck before
   --  sleeping at 0% CPU when idle.
   package Driver is new CuBit.Foundation.Net_Driver
     (Max_Carried_Handles       => 4,
      Route_Console_To_Logstore => True,
      Poll_While_Busy_Window_Us => 50,
      Use_Quick_Work_Pending    => True,
      Reply_OK_Label            => CuBit.Foundation.Operation_Label (REPLY_OK),
      Readiness                 => CuBit.Foundation.Lifecycle.Immediate_Zero_Word,
      Missing_Policy            => CuBit.Foundation.Lifecycle.Exit_On_Missing,
      Configure_Mode            => CuBit.Foundation.Lifecycle.Wait_Configure_IPC,
      Configure_And_Bind        => Configure_Virtio_Net,
      Probe_And_Init            => Probe_Virtio_Net,
      On_IRQ                    => On_Virtio_IRQ,
      Poll_Data_Plane           => Poll_Virtio_Data_Plane,
      Quick_Work_Pending        => Quick_Virtio_Work_Pending,
      Arm_Doorbell_And_Recheck  => Arm_Virtio_Doorbell_And_Recheck,
      Slow_Tick                 => Slow_Tick_Virtio,
      Handle_Request            => CuBit.Foundation.Lifecycle.Refuse_Unexpected_Request,
      Needs_Deadline_Clock      => Virtio_Needs_Deadline_Clock,
      Next_Deadline             => Virtio_Next_Deadline,
      Quiesce                   => Quiesce_Virtio_Net);

begin
   Driver.Run (Devmgr => Startup.Ready);
end main;
