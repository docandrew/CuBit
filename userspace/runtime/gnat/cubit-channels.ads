------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Channels (docs/data-plane.md): one side opens through an endpoint
--  capability (Open), the other answers the request in its service loop
--  (Accept_Open), and both then move typed elements through shared memory
--  with no IPC per element (Put, Take).
--
--  @description
--  The producer owns the data region and grants it read-only, with grant
--  events, to the consumer. When the policy needs it (Lossless,
--  Shed_Newest), the consumer owns an index page and grants it read-only
--  to the producer. Each side checks every word the other writes, through
--  the proved rings (CuBit.Channel_Rings, CuBit.Datagram_Rings,
--  CuBit.Stream_Rings); the ordering of those words is this package's.
--
--  Wakes: a side that would wait arms its waiting word, checks again, and
--  then sleeps; the other side kicks it after making progress. Only the
--  opener can kick (it holds the endpoint), so a side that accepted the
--  channel is kicked and the opener polls or waits by its own means.
--
--  A channel ends when either side closes it or dies. Close revokes this
--  side's grant and returns the peer's mapping; a peer's grant events
--  (CuBit.Process_Events) say the other side did (Ended).
--
--  Queues carry elements (bounded, or fixed-size: exactly their size);
--  arenas are regions of buffers the lending side owns and both sides write
--  (Buffer_Address), handed over by a companion queue; a duplex channel is
--  one region a side (Own_Base, Peer_Base), each written by its owner only,
--  in a layout the element names (a request ring one way, answers back).
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Handles;
with CuBit.Handles.Memory_Objects;
with CuBit.Handles.Notifications;
with Interfaces; use Interfaces;
with System;
with CuBit.Channel_Contracts;
with CuBit.Channel_Protocol;
with CuBit.Channel_Rings;
with CuBit.Control_Events;
with CuBit.Messages;

package CuBit.Channels is

   package CC renames CuBit.Channel_Contracts;
   package CP renames CuBit.Channel_Protocol;
   use type CC.Channel_Kind;

   type Side is (Producing, Consuming);

   --  Words the consumer publishes to the producer in its index page, by
   --  agreement of the channel's type (logging: the least severe record
   --  kept).
   Consumer_Words : constant := 8;
   subtype Consumer_Word_Index is Natural range 0 .. Consumer_Words - 1;

   type Channel is record
      Active    : Boolean := False;
      Item      : CC.Contract;
      This_Side : Side := Producing;
      Opener    : Boolean := False;
      --  The opener's way to the peer, or the acceptor's peer.
      Endpoint  : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
      Peer      : CuBit.Messages.Process_ID := CuBit.Messages.No_Process;
      --  The channel's number at the peer (an opener's OP_KICK and
      --  OP_CLOSE carry it).
      Peer_Number : Unsigned_64 := 0;
      --  This side's region (the data region, or the index page) and its
      --  CAP_MEMORY handle; the peer's, as mapped here.
      Own_Base    : Unsigned_64 := 0;
      Own_Bytes   : Unsigned_64 := 0;
      Own_Mem     : CuBit.Handles.Memory_Objects.Memory :=
        CuBit.Handles.Memory_Objects.No_Memory;
      Has_Own     : Boolean := False;
      Peer_Base   : Unsigned_64 := 0;
      Peer_Mem    : CuBit.Handles.Memory_Objects.Memory :=
        CuBit.Handles.Memory_Objects.No_Memory;
      Has_Peer    : Boolean := False;
      Writer      : CuBit.Channel_Rings.Producer;
      Reader      : CuBit.Channel_Rings.Consumer;
      Cursor      : CuBit.Channel_Rings.Index := 0;   --  drop-oldest readers
      --  This side's region belongs to something else (a broadcast
      --  outlet's ring, Accept_Shared): closing revokes only the grant.
      Shares_Region : Boolean := False;
      --  The peer's notification waker (IPC revision 2, E5), exchanged in
      --  Open/Reply_Open and closed in Close. Signalled by Signal via
      --  SYSCALL_WAKE.
      Peer_Waker    : CuBit.Handles.Notifications.Waker :=
        CuBit.Handles.Notifications.No_Waker;
      --  When Open fails at the kernel IPC boundary (e.g. Cross_Domain_Refused,
      --  Domain_Frozen, Stale_Handle), preserve the exact kernel refusal code
      --  and offending handle index instead of collapsing into opaque Failed.
      Open_Kernel_Refused : Boolean := False;
      Open_Kernel_Why     : CuBit.Handles.Refusal := CuBit.Handles.ABI.Not_Accepted;
      Open_Refused_Entry  : Natural := 0;
   end record;

   type Open_Result is (Opened, Refused, Failed);

   function Kernel_Refused (C : Channel) return Boolean is (C.Open_Kernel_Refused);
   function Kernel_Refusal (C : Channel) return CuBit.Handles.Refusal is (C.Open_Kernel_Why);
   function Kernel_Refused_Entry (C : Channel) return Natural is (C.Open_Refused_Entry);

   --  Open a channel to the service behind Endpoint, this side being
   --  This_Side, on the peer's Connector (an outlet or inlet number; 0 when
   --  the peer has one kind of channel). Refused: the peer said why
   --  (Refusal). The peer may answer with a different queue capacity (a
   --  consumer then uses the producer's).
   --  Deadline: the absolute time (CuBit.Messages.Deadline_After) after
   --  which the open counts as Failed instead of waiting for the peer.
   procedure Open
     (Endpoint : CuBit.Handles.Endpoint; Item : CC.Contract; This_Side : Side;
      C : out Channel; Result : out Open_Result; Refusal : out CP.Open_Refusal;
      Connector : Unsigned_16 := 0;
      Deadline : Unsigned_64 := CuBit.Messages.Wait_Forever)
   with Pre => CC.Valid (Item);

   --  Ask Broker for an endpoint to the peer that serves Item, then Open
   --  there (OP_INTRODUCE). Introduced: Peer is that endpoint (the caller
   --  closes it when done). Refused: the broker said why (Refusal); Failed:
   --  no usable answer by Deadline.
   type Introduction_Result is (Introduced, Refused, Failed);
   procedure Introduce
     (Broker : CuBit.Handles.Endpoint; Item : CC.Contract;
      Peer : out CuBit.Handles.Endpoint; Result : out Introduction_Result;
      Refusal : out CP.Open_Refusal; Connector : Unsigned_16 := 0;
      Deadline : Unsigned_64 := CuBit.Messages.Wait_Forever)
   with Pre => CC.Valid (Item);

   --  A broker's side: whether Request asks for an introduction, and to
   --  which contract (Valid: it decoded).
   procedure Decode_Introduce
     (Request : CuBit.Messages.Message; Is_Introduce : out Boolean; Valid : out Boolean;
      Item : out CC.Contract; Connector : out Unsigned_16);
   --  The reply that carries the peer's endpoint (CuBit.Handles.IPC.Reply_With);
   --  a refusal is Refusal_Reply.
   function Introduction_Reply return CuBit.Messages.Message;

   --  Whether Request is an open request; its contract, the side the
   --  opener takes and the connector it names when it is (Valid: the
   --  contract decoded).
   procedure Decode_Open
     (Request : CuBit.Messages.Message; Is_Open : out Boolean; Valid : out Boolean;
      Item : out CC.Contract; Opener_Side : out Side; Connector : out Unsigned_16);

   --  Answer an open request from From (Decode_Open said Valid), as this
   --  service's channel Number. Reply is the reply to send: REPLY_OK, or
   --  REPLY_ERR with a refusal when the opener's grant cannot be used or
   --  memory runs out (C is then inactive).
   procedure Accept_Open
     (From : CuBit.Messages.Process_ID; Request : CuBit.Messages.Message;
      Number : Unsigned_64; C : out Channel; Reply : out CuBit.Messages.Message);

   --  Answer a consuming open (Drop_Oldest) by sharing a CAP_MEMORY region
   --  this process already produces into: a broadcast outlet's control page
   --  and ring of Pages, backed by Shared_Mem at Base.
   procedure Accept_Shared
     (From : CuBit.Messages.Process_ID; Request : CuBit.Messages.Message;
      Number : Unsigned_64; Shared_Mem : CuBit.Handles.Memory_Objects.Memory;
      Base : Unsigned_64; Pages : CC.Ring_Pages;
      C : out Channel; Reply : out CuBit.Messages.Message);

   --  Send the Reply produced by Accept_Open / Accept_Shared, carrying this
   --  thread's channel waker when Reply is REPLY_OK.
   function Reply_Open
     (From : CuBit.Messages.Process_ID; Reply : CuBit.Messages.Message)
      return Unsigned_64;

   --  The refusal reply to an open request this service will not take.
   function Refusal_Reply (Why : CP.Open_Refusal) return CuBit.Messages.Message;

   type Put_Result is (Put, Full, Shed, Too_Large, Closed);

   --  One element of Length bytes at Data (producers). Full: lossless and
   --  no room; the producer's waiting word is armed, and the consumer's
   --  next Take kicks it if this side opened the channel. Shed: dropped
   --  and counted (Shed_Newest).
   procedure Put
     (C : in out Channel; Data : System.Address; Length : Natural; Result : out Put_Result);

   type Take_Result is (Taken, Empty, Malformed, Closed);

   --  The next element into Into (at most Maximum bytes; the rest of a
   --  longer one is dropped), consumers. Copied, then the caller validates
   --  it (Copy_Then_Validate). Hold: the producer is not told yet; Release
   --  tells it about everything taken so far (a consumer that must finish
   --  with what it took before the producer counts it done, as logstore
   --  stores records before their publisher's Flush may return).
   procedure Take
     (C : in out Channel; Into : System.Address; Maximum : Natural;
      Length : out Natural; Result : out Take_Result; Hold : Boolean := False);

   --  Tell the producer how far this side has taken (after Take with Hold).
   procedure Release (C : in out Channel);

   --  Before sleeping for more (consumers): arm the waiting word. False
   --  when an element arrived meanwhile (do not sleep; Take again).
   function Arm (C : Channel) return Boolean;
   procedure Disarm (C : Channel);

   --  Ask the peer to look now (an opener only; the acceptor is told).
   --  Replaced by Signal; deleted when its last user moves (CAP-002 step 3).
   procedure Kick (C : Channel);

   --  Wake the peer via its exchanged notification waker (SYSCALL_WAKE).
   --  Either side may signal; callers signal only when the peer armed its
   --  waiting word, so bulk traffic wakes once per batch. No_Region: this
   --  side owns no region (a drop-oldest reader); Ended: the peer's waker
   --  is absent, ended, or revoked.
   type Signal_Result is (Signalled, No_Region, Ended);
   --  Sync: retained for call sites (no-op on notifications).
   --  Urgent: the signal carries input (Notification_ABI.Wake_Urgent).
   procedure Signal
     (C : Channel; Sync : Boolean; Result : out Signal_Result; Urgent : Boolean := False);

   --  Producers: whether the consumer armed its waiting word (it sleeps
   --  until woken): an acceptor that produces signals only then.
   function Consumer_Waiting (C : Channel) return Boolean;

   --  Producers of a channel with a consumer index: whether the consumer
   --  has taken everything put so far.
   function All_Taken (C : in out Channel) return Boolean;

   --  Producers: the ring bytes free now, as far as the consumer's index
   --  says (a producer that must not lose an element checks before taking
   --  it from elsewhere).
   function Free_Bytes (C : in out Channel) return Natural;

   --  An arena's buffer Buffer (0 .. Buffers - 1): Pages pages, writable
   --  by both sides; who uses it when is the companion queue's business.
   function Buffer_Address (C : Channel; Buffer : Natural) return System.Address
   with Pre => C.Active and then C.Item.Kind = CC.Arena and then Buffer < C.Item.Buffers;

   --  The peer's OP_KICK or OP_CLOSE carries this side's channel number
   --  (word 0); the acceptor dispatches on it.
   function Number_Of (Request : CuBit.Messages.Message) return Unsigned_64;

   --  Whether Request, From's OP_CLOSE, names C: its peer, and one of its
   --  grants (not an earlier channel's with the same number).
   function Closed_By
     (C : Channel; From : CuBit.Messages.Process_ID; Request : CuBit.Messages.Message)
     return Boolean;

   --  Records the producer shed so far (Shed_Newest), as it published.
   function Shed_Count (C : Channel) return Unsigned_64;

   --  The consumer's published words (consumers write, producers read).
   procedure Set_Consumer_Word (C : Channel; Index : Consumer_Word_Index; Value : Unsigned_64);
   function Consumer_Word (C : Channel; Index : Consumer_Word_Index) return Unsigned_64;

   --  Whether Event (from CuBit.Process_Events) ends C: the peer revoked
   --  its grant or died, or took back what this side granted. The kernel
   --  tells both sides, always (docs/ipc-delivery.md).
   function Ended (C : Channel; Event : CuBit.Control_Events.Event) return Boolean;

   --  Whether C's peer has closed or exited (checked against Peer_Mem / Own_Mem).
   function Peer_Gone (C : Channel) return Boolean;

   --  End C from this side: the peer's mapping is returned, this side's
   --  grant revoked (the kernel tells the peer), and an opener tells the
   --  peer too (OP_CLOSE). Its memory is
   --  released when the kernel confirms the grant retired (the next Close
   --  of the same channel record, or Release_Retired).
   procedure Close (C : in out Channel);

   --  Release the memory of closed channels whose grants have retired
   --  since (Open does this too), and say how many regions still wait for
   --  their peer to let go. A process that wants to leave nothing behind
   --  (a diagnostic counting its own memory) waits for zero.
   function Retiring_Regions return Natural;

end CuBit.Channels;
