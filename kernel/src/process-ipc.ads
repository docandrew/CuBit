-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2021 Jon Andrew
--
-- @summary
-- CuBitOS IPC
--
-- Multi-word register-based IPC (L4/seL4 style). Messages carry a tag
-- (opcode, length, flags, authority tag), a kernel-stamped capability authority tag, and up to
-- 4 64-bit data words, for a total of 48 bytes.
--
-- Synchronous calls meet at endpoints (IPC revision 2, S2): a caller waits
-- at its server's default endpoint (Endpoints) until a receiver takes it,
-- and the call's handles move in that meeting. The mailbox is what is left
-- for S3: queued asynchronous requests and events, notices, doorbells.
--
-- IPC lock ordering (acquire in this order, never reverse):
--   1. mailtab(pid).lock    (ring, completions, pending requests, request IDs,
--                          reply-slot changes, and pid's default endpoint:
--                          its waiting callers and receivers)
--      Two-mailbox publication acquires distinct PIDs in ascending order.
--      Explicit reply retirement releases the caller lock before locking its
--      target. PID-based reply selection holds both, then drops the caller
--      lock before the target-locked completion/handoff. Self-reply locks once.
--   2. tableLock (pid)      (capability tables, ascending PID). A meeting's
--                          phase 1 (its handles move) holds the endpoint's
--                          lock and both tables; phase 2 (waking) holds the
--                          endpoint's lock and Process.lock, the tables
--                          released.
--   3. Process.lock         (global process table)
--   4. individual process queue locks (ready, sleep, receive)
-- Queue locks are leaves: release the sleep lock before acquiring a ready
-- lock. See docs/kernel-locking.md for allocator/grant dependencies and the
-- process-lifetime / mailbox teardown protocol in kernel-process-retirement.md.
-------------------------------------------------------------------------------
with System;
with Capabilities;
with Capability_Transfer;
with IPC_Labels;
with Kernel_Controls;
with Memory_Grants;

with Device_Vector_ABI;

with Endpoints;
package Process.IPC is
    -- Request/mixed receive variants share a mailbox-locked round-robin over
    -- queued messages, blocked synchronous senders, and persistent IRQ work.
    -- Service-only polls omit IRQs and preserve unsolicited events. Under
    -- continuous eligible traffic, neither synchronous calls nor queued
    -- submissions may monopolize receive selection. This is a dequeue-count
    -- fairness bound, not a scheduler/service-time or p99 latency guarantee.

    -- Victim is closed, off CPU and exclusively claimed by the reaper.
    -- Acquires each mailbox before Process.lock, never the reverse.
    procedure retireMailboxes (pid : ProcessID);

    -- An exiting thread: a client blocked on the reply this thread owed is
    -- woken with REPLY_ENDED; an asynchronous request it owed completes
    -- COMPLETION_CANCELLED (when the main thread exits, the process's
    -- teardown completes those TARGET_DIED instead).
    procedure retireThread (tid : ThreadID);

    -- t, a caller just taken off an ended endpoint's queue (Endpoints; a
    -- created endpoint's drain, Process.Created_Endpoints), wakes with
    -- REPLY_ENDED, as a default endpoint's callers do when its process
    -- retires. Caller holds that endpoint's lock, then Process.lock.
    procedure endWaitingCaller (t : ThreadID);

    -- Endpoints' operations that may free a list slot (the leaving
    -- caller's process's last one at the endpoint), under that process's
    -- listSlotLock, a leaf inside the endpoint's lock: a free and another
    -- thread's claim of the same slot at another endpoint are serialized,
    -- so all of the leave's stores are seen before the claim (Endpoints'
    -- stated assumption). Caller holds the endpoint's lock.
    procedure takeWaiter (E : Endpoints.Endpoint; T : out Endpoints.Waiter);
    procedure refuseStaleWaiter (E : Endpoints.Endpoint; T : out Endpoints.Waiter);
    procedure cancelWaiter (E : Endpoints.Endpoint; T : Endpoints.Waiter);

    -- The process and (for a synchronous reply) the thread a reply
    -- capability answers; NO_PROCESS if it is stale.
    procedure replyTargetOf (cap : Capabilities.Capability;
                             pid : out ProcessID;
                             tid : out ThreadID);

    ---------------------------------------------------------------------------
    -- Kernel notices (docs/ipc-delivery.md): grant ends, exit and fault
    -- reports, kept until read and delivered through the event receives.
    ---------------------------------------------------------------------------

    -- pid (its current life) is told of grant ends and sent reports from
    -- now: at publication.
    procedure openNotices (pid : ProcessID);
    -- pid ended: nothing more for it, and what it was owed is dropped
    -- (PIDs that waited only for its reading are freed). At reclamation,
    -- before its grants are revoked. Caller holds no IPC lock.
    procedure closeNotices (pid : ProcessID);
    procedure ringReport (recipient : ProcessID);
    -- A control message from sender to target (this life of each), kept
    -- until target reads it; Busy when every sender slot of target holds
    -- another sender's unread messages (the sender keeps its message).
    procedure sendControl
      (target : ProcessID; targetGeneration : Capabilities.Generation;
       sender : ProcessID; kind : IPC_Labels.Control_Kind;
       result : out Kernel_Controls.Send_Result);



    --  Non-blocking event publication with explicit backpressure. accepted is
    --  False when the destination is unavailable or its bounded event lane is
    --  full. Producers of stateful streams use this result to mark their next
    --  accepted report as a resynchronization snapshot.
    procedure trySendEvent (dest      : ProcessID;
                            msg       : Message;
                            publisher : ProcessID;
                            accepted  : out Boolean;
                            expectedGeneration : Capabilities.Generation := 0);

    -- Publish a coalescible, persistent device-work doorbell. It cannot be
    -- refused: it is a bit, not a queued message.
    procedure notifyIRQ (dest : ProcessID);

    -- The same doorbell for a message-signaled device vector, which also
    -- marks the vector in dest's pending set (Device_Vector_ABI).
    procedure notifyDeviceVector (dest   : ProcessID;
                                  vector : Device_Vector_ABI.Device_Vector);

    ---------------------------------------------------------------------------
    -- holdSlots (review N4: receive capacity is a reservation)
    -- The calling thread's reserved slots (heldSlots) become capacity, so
    -- every handle a meeting brings it within capacity has a slot that
    -- nobody else can take and that needs no allocation: its table grows
    -- now, by its own act, before it blocks. Nothing to do when they are
    -- already that many (a server's steady receive takes no lock here).
    -- held False: the table could not set them aside (why: Limit_Reached,
    -- Table_Full or Out_Of_Memory) and the thread holds what it held.
    -- Caller holds no IPC lock.
    ---------------------------------------------------------------------------
    procedure holdSlots (capacity : Capability_Transfer.Handle_Count;
                         held     : out Boolean;
                         why      : out Unsigned_64);

    ---------------------------------------------------------------------------
    -- receiveRequest (REPLY_RECV's receive, IPC revision 2 S2)
    -- Take one item, fairly between the default endpoint's waiting callers
    -- (each process in turn, Endpoints), queued messages, the IRQ doorbell
    -- and kernel notices; block until deadlineMs (absolute monotonic ms,
    -- Unsigned_64'Last for ever, 0 to look once) if there is none. A caller
    -- met here passes its handles into this process's table, all or none,
    -- at most capacity of them, their handles recorded in page (a
    -- Transfer_Bundles.Reply_Page; Null with capacity 0) and counted in
    -- count. serviceOnly (a look, deadline 0): requests only, never events.
    --
    -- Every receive replaces the thread's reply authority (even when it
    -- finds nothing). A request still unanswered then ends (IPC-000 rule
    -- 3, BUG-004): its synchronous caller wakes with REPLY_ENDED, an
    -- asynchronous one completes COMPLETION_CANCELLED, and the kernel
    -- prints a REPLY-ENDED line naming the server. A server that answers
    -- later sets the request aside first (REPLY_RECV's Save_Current).
    ---------------------------------------------------------------------------
    procedure receiveRequest
        (serviceOnly : in  Boolean;
         deadlineMs  : in  Unsigned_64;
         capacity    : in  Capability_Transfer.Handle_Count;
         page        : in  System.Address;
         from        : out ProcessID;
         msg         : out Message;
         received    : out Boolean;
         count       : out Capability_Transfer.Handle_Count);

    -- What waitForActivityUntil returns.
    Activity_Deadline : constant Unsigned_64 := 0;
    Activity_Work     : constant Unsigned_64 := 1;
    -- A kernel notice (grant lifecycle, child exit, channel wakes) was
    -- taken into event: the woken thread needs no second call to read it.
    Activity_Event    : constant Unsigned_64 := 2;
    -- The wake word moved, or was woken (IPC-010 option B).
    Activity_Word     : constant Unsigned_64 := 3;
    Activity_Closed   : constant Unsigned_64 := Unsigned_64'Last;

    -- Wait without consuming messages or completions (or reply authority).
    -- With takeEvent, a pending kernel notice is taken into event and the
    -- result is Activity_Event (nothing else is consumed); the caller must
    -- have checked that it can store event before asking.
    --
    -- With wakeWord /= 0 (an aligned word of the caller's own memory): it
    -- becomes the process's wake word, and the wait also returns
    -- Activity_Word, taking the pending wake, when the word no longer holds
    -- expected or a futex wake of it came (noteWakeWord). Both are checked
    -- under the mailbox lock, which noteWakeWord takes: no lost wake.
    procedure waitForActivityUntil
      (deadlineMs : Unsigned_64; takeEvent : Boolean;
       event : out Message; result : out Unsigned_64;
       wakeWord : Unsigned_64 := 0; expected : Unsigned_64 := 0);


    --  Called once per monotonic millisecond by the keeper of the system's
    --  time (Time.clockTick, Timekeeping_Turns). Timed receivers
    --  are removed from their one mailbox queue and made runnable when due.
    procedure expireReceiveDeadlines (nowMs : Unsigned_64);

    ---------------------------------------------------------------------------
    -- receiveEvent
    -- Block until an event is received, or return the event if one is already
    -- waiting. If multiple events are sent to this process between
    -- receiveEvent calls, only the latest one will be delivered.
    ---------------------------------------------------------------------------
    function receiveEvent return Message;

    ---------------------------------------------------------------------------
    -- receiveEventNB
    -- Non-blocking event receive. Pops from the event ring buffer.
    -- @param msg       - the event message (valid only if found is True)
    -- @param found     - True if an event was available
    -- @param publisher - the process that published it; NO_PROCESS for the
    --                    kernel's own notices and doorbells
    ---------------------------------------------------------------------------
    procedure receiveEventNB (msg : out Message; found : out Boolean;
                              publisher : out ProcessID);

    ---------------------------------------------------------------------------
    -- reply
    -- Reply to a process who made a call or submit() and unblock it.
    -- Dual-path: if the caller is in WAITINGFORREPLY (a call), stores reply
    -- and wakes them directly. If sender used submit() (async), enqueues a
    -- CompletionEntry matched by the reply cap's request ID and wakes them if
    -- in WAITINGFORCOMPLETION.
    -- @return 1 on success.
    ---------------------------------------------------------------------------
    function reply (replyTo : ProcessID; msg : Message) return Unsigned_64;

    ---------------------------------------------------------------------------
    -- replyCap
    -- Reply using a saved CAP_REPLY, named by its handle (REPLY_RECV's
    -- Save_Current placed it). The saved reply is consumed (its handle closed)
    -- even if the peer is dead/stale or delivery otherwise fails. A handle
    -- naming anything else is never changed by this operation.
    -- @return 1 on success.
    ---------------------------------------------------------------------------
    function replyCap
        (handle : Unsigned_64;
         msg    : Message) return Unsigned_64;

    ---------------------------------------------------------------------------
    -- replyWithHandles (REPLY_RECV with a reply Transfer_List, IPC-013 H1)
    -- Reply to replyTo with the calling thread's current reply authority,
    -- carrying entries 1 .. count (1 .. Max_Message_Handles, decoded from a
    -- Capability_ABI.Transfer_List): each moved or copied out of the
    -- caller's table (Capability_Transfer). Only when replyTo's request
    -- accepted handles (Accepts_Capability: the reply authority holds
    -- RIGHT_GRANT) and at most as many as it takes: the Take_Capacity of
    -- its call's Transfer_List, else one. All or nothing
    -- (Capability_Transfer.Moves.Transfer_Direct): every handle is placed in
    -- replyTo's table and only then do the moved ones leave the caller's.
    -- The delivered reply's authorityTag is the first handle's word, its
    -- flags say Capability_Transferred, and a caller with a Transfer_List
    -- gets every word. When replyTo's table cannot take them all (its limit, its
    -- memory), the reply is still delivered, with Capability_Refused and the
    -- refusal code, and the caller keeps every handle. Delivery is decided
    -- before any handle moves, under the lock hold that moves them (review
    -- HC-1): a reply that would not be delivered (the caller timed out or
    -- went, an asynchronous request whose thread ended) is refused with
    -- Target_Gone and nothing moves; one that moves handles is delivered,
    -- and the moves leave the replier in the same step. A handle bound to
    -- the replier (Bound_To_Holder) is refused by the same check.
    -- @param refusedAt - the entry a refused handle list is about, or 0.
    -- @return the first handle's word in replyTo's table, or a refusal
    --  code; the reply authority is kept unless the reply was delivered.
    ---------------------------------------------------------------------------
    function replyWithHandles
        (replyTo   : ProcessID;
         msg       : Message;
         entries   : Capability_Transfer.Entry_Array;
         count     : Capability_Transfer.Handle_Count;
         refusedAt : out Capability_Transfer.Handle_Count) return Unsigned_64;

    ---------------------------------------------------------------------------
    -- The request this thread just received could not be written to its
    -- receive buffer (another thread unmapped it after the receive's check;
    -- S2 review): its caller is answered now, as if the server had closed
    -- the reply, instead of waiting for a reply to a request the server
    -- never saw. A synchronous caller wakes with REPLY_ENDED, an
    -- asynchronous request completes COMPLETION_CANCELLED. Every such
    -- request is counted in the mailbox (undelivered), never lost
    -- silently, and logged within a per-process console bound
    -- (Undelivered_Reports): the line says whether its caller was
    -- answered, had already stopped waiting (a call that timed out), or
    -- was a one-way message nobody will hear of. closed: how many handles
    -- it brought, which the caller has closed. Caller holds no lock.
    procedure endUndelivered (from : ProcessID; closed : Natural);

    -- CLOSE_HANDLE of an unanswered reply authority (word, in holder's
    -- table): the handle is dropped and its caller answered (REPLY_ENDED,
    -- or COMPLETION_CANCELLED for an asynchronous request) with a spinlock
    -- held from before the drop until the answer, so no departure from the
    -- CPU (a preemption, a kill of the holder) falls between them and
    -- strands the caller (IPC revision 2, S1 follow-up). result: 0, or the
    -- refusal word. Caller holds no lock.
    procedure closeReplyHandle (holder : ProcessID; word : Unsigned_64; result : out Unsigned_64);

    ---------------------------------------------------------------------------
    -- replySavedWithHandles (REPLY_RECV, Saved_Reply, with a Transfer_List)
    -- replyWithHandles for a request set aside with REPLY_RECV's Save_Current,
    -- named by its saved reply's handle. Nothing is consumed (neither the
    -- saved reply nor any handle) unless the request accepted that many
    -- handles and every entry may be sent.
    ---------------------------------------------------------------------------
    function replySavedWithHandles
        (handle    : Unsigned_64;
         msg       : Message;
         entries   : Capability_Transfer.Entry_Array;
         count     : Capability_Transfer.Handle_Count;
         refusedAt : out Capability_Transfer.Handle_Count) return Unsigned_64;

    ---------------------------------------------------------------------------
    -- replyWait (REPLY_RECV: a reply, then a receive for ever)
    -- Reply then receive in one syscall; each operation has its own
    -- mailbox-locked publication boundary (not one atomic transaction).
    -- Replies to replyTo, then blocks receiving the next message, as
    -- receiveRequest (capacity, page, count) does: received is False only
    -- when the receiving process is ending. With a caller waiting
    -- on this CPU and nothing else pending, the reply switches to it
    -- directly (IPC-003).
    -- @param replyTo  - PID to reply to
    -- @param replyMsg - message to send as reply
    -- @param from     - out: sender PID of next received message
    -- @param msg      - out: next received message
    ---------------------------------------------------------------------------
    procedure replyWait (replyTo  : in  ProcessID;
                         replyMsg : in  Message;
                         capacity : in  Capability_Transfer.Handle_Count;
                         page     : in  System.Address;
                         from     : out ProcessID;
                         msg      : out Message;
                         count    : out Capability_Transfer.Handle_Count;
                         received : out Boolean);


    ---------------------------------------------------------------------------
    -- Async I/O Primitives
    ---------------------------------------------------------------------------

    ---------------------------------------------------------------------------
    -- waitCompletion
    -- Block until at least minWait completions are available, then drain
    -- up to maxEntries from the caller's completion queue.
    -- @param entries     - output array of completion entries
    -- @param maxEntries  - max completions to drain
    -- @param minWait     - minimum completions before returning (blocks if fewer)
    -- @param numReturned - actual number of completions returned
    ---------------------------------------------------------------------------
    -- Completions are written to the caller's user memory at destination
    -- (CompletionEntry each) through Process.User_Memory: the whole range
    -- must be the caller's own writable memory, checked before anything is
    -- taken (ok False otherwise, and nothing is taken).
    procedure waitCompletion (destination : in  Unsigned_64;
                              maxEntries  : in  Natural;
                              minWait     : in  Natural;
                              numReturned : out Natural;
                              ok          : out Boolean);

    ---------------------------------------------------------------------------
    -- pollCompletion
    -- Non-blocking single completion check.
    -- @param result - the completion entry if found
    -- @param found  - True if a completion was available
    ---------------------------------------------------------------------------
    procedure pollCompletion (result : out CompletionEntry;
                              found  : out Boolean);

    ---------------------------------------------------------------------------
    -- Shared Memory Grant Operations
    ---------------------------------------------------------------------------

    --  True when any byte in a page range lies in the virtual aperture used
    --  for received grants. Such pages are borrowed, not owned, and cannot be
    --  passed onward through ordinary createGrant. Future zero-copy chains use
    --  an explicit derived-loan operation with parent lifetime tracking.
    function overlapsGrantRegion (localAddr : System.Address;
                                  numPages  : Natural) return Boolean
        with Global     => null;

    ---------------------------------------------------------------------------
    -- createGrant
    -- Map pages from the caller's address space into grantee's address space.
    -- The caller (granter) owns the grant and can revoke it later.
    -- Borrowed pages in GRANT_REGION_BASE..GRANT_REGION_END are rejected.
    -- @param grantee   - PID of the process to grant access to
    -- @param localAddr - page-aligned virtual address in caller's space
    -- @param numPages  - number of 4K pages to grant
    -- @param perm      - read-only or read-write access
    -- @param id        - output: ID of the created grant
    -- @param success   - output: True on success
    ---------------------------------------------------------------------------
    procedure createGrant (grantee   : in  ProcessID;
                           localAddr : in  System.Address;
                           numPages  : in  Natural;
                           perm      : in  GrantPermission;
                           id        : out Natural;
                           success   : out Boolean;
                           expectedGeneration : Capabilities.Generation := 0;
                           forwardable : Boolean := False;
                           notify : Boolean := False);

    -- Derive a terminal mapping from an acquired, owner-forwardable parent.
    -- The caller must be the parent's receiver. Recipient identity comes from
    -- endpoint authority; its generation is rechecked under grantLock.
    procedure deriveGrant
      (parent : Memory_Grants.Reference; grantee : ProcessID;
       expectedGeneration : Capabilities.Generation;
       pageOffset : Memory_Grants.Page_Offset;
       numPages : Memory_Grants.Page_Count; perm : GrantPermission;
       derived : out Memory_Grants.Reference; success : out Boolean);

    ---------------------------------------------------------------------------
    -- revokeGrant
    -- Unmap granted pages from the grantee's address space.
    -- Only the granter (caller) can revoke.
    -- @param id - ID of the grant to revoke
    ---------------------------------------------------------------------------
    -- success reports whether an active owned grant was found under grantLock.
    procedure revokeGrant (id : Memory_Grants.Global_Slot; success : out Boolean);

    ---------------------------------------------------------------------------
    -- revokeAllGrants
    -- Revoke all active grants owned by the specified process.
    -- Called during process kill() to prevent dangling mappings.
    -- @param pid - PID of the process whose grants should be revoked
    ---------------------------------------------------------------------------
    procedure revokeAllGrants (pid : ProcessID);

    ---------------------------------------------------------------------------
    -- revokeAllGrantsTo
    -- Invalidate every grant whose grantee is the specified process. Called
    -- during process death so an owner cannot retain metadata naming a PID
    -- that may later be reused for an unrelated process.
    ---------------------------------------------------------------------------
    procedure revokeAllGrantsTo (pid : ProcessID);

    ---------------------------------------------------------------------------
    -- getOwnedGrantGeneration
    -- The generation of the caller's active grant at this slot (a pending
    -- revocation is still active), or zero when the caller has none there.
    -- Zero proves the caller's reference retired: a slot's generation only
    -- advances, so the caller's grant can't come back. The slot may already
    -- hold another process's grant (one global table, KERN-003 step 2a);
    -- that reads as zero too, so the query reveals nothing about it.
    ---------------------------------------------------------------------------
    procedure getOwnedGrantGeneration
      (slot       : Memory_Grants.Grant_Slot;
       generation : out Memory_Grants.Grant_Generation);

    ---------------------------------------------------------------------------
    -- acquireGrant
    -- Authoritatively validate and pin a generation-tagged grant for the
    -- current grantee.  The mapping remains valid until returnGrant.
    ---------------------------------------------------------------------------
    procedure acquireGrant
      (reference     : Memory_Grants.Reference;
       expectedOwner : ProcessID;
       byteOffset    : Unsigned_64;
       byteLength    : Unsigned_64;
       requiredWrite : Boolean;
       mappedAddress : out System.Address;
       success       : out Boolean);

    procedure returnGrant
      (reference : Memory_Grants.Reference;
       success   : out Boolean);

    procedure revokeGrantReference
      (reference : Memory_Grants.Reference;
       success   : out Boolean);

    -- A futex wake reached owner's word at ownerAddress (its own address):
    -- if that is owner's registered wake word (IPC-010 option B), its Ready
    -- wait and its receive wake as for a doorbell (one Channel_Wake_ABI
    -- notice, coalesced). True when it was. Caller holds no futex bucket
    -- lock, no grantLock and no mailbox lock.
    function noteWakeWord (owner : ProcessID; ownerAddress : Unsigned_64; sync : Boolean)
      return Boolean;

    -- IPC revision 2, S1 (Process.Notifications): a bound notification
    -- signalled with no waiter rings owner like a channel doorbell (one
    -- coalesced Channel_Wake_ABI notice), so its receive returns. The bridge
    -- to the old receive; it goes with that receive (S3c). Caller holds no
    -- futex, notification or mailbox lock. False: the mailbox is closed.
    function ringDoorbell (owner : ProcessID) return Boolean;

    -- Wake a channel peer (FUTEX_WAKE, Futex_ABI.Peer_Space): caller is a
    -- party of the live grant named by reference (generation << 32 | slot),
    -- made with the notify flag; the other party's wake word is woken (its
    -- Ready_Word wait or its receive: one coalesced Channel_Wake_ABI
    -- notice). Returns 1, or Futex_ABI.Wake_Refused. urgent: an input wake
    -- (Futex_ABI.Urgent_Hint).
    function wakePeer (caller : ProcessID; reference : Unsigned_64; sync : Boolean;
                       urgent : Boolean := False)
      return Unsigned_64;

    -- Called once after reserving a PID, before resetting/publishing its
    -- process record: True when no grant of an earlier life of this slot is
    -- still on its lists (they leave before the slot can be reused).
    function grantListsEmpty (pid : ProcessID) return Boolean;

    -- For Process.Teardown, which defers a process's teardown while its
    -- grants are live: whether owner has an active owned grant (caller
    -- holds grantLock), and ring every process grant work left a notice
    -- for (caller does not hold grantLock).
    function hasActiveGrants (owner : ProcessID) return Boolean;
    procedure ringGrantNotices;

    ---------------------------------------------------------------------------
    -- Capability-Aware IPC
    ---------------------------------------------------------------------------

    ---------------------------------------------------------------------------
    -- capCall (CALL, SEND: IPC revision 2 S2)
    -- Resolve the endpoint capability the handle names in the caller's
    -- table (it names a process: the call meets at its default endpoint),
    -- stamp the message's authority tag from it (the badge), and meet a
    -- receiver there. A call then waits for its reply (whose tag this
    -- returns; the full reply is in threadOf (pid).replyMsg); a Send
    -- (oneWay) returns once its message is taken (label Endpoint_ABI.Taken).
    -- deadlineMs covers the meeting and the reply.
    -- @return NULL_TAG when the call was not delivered (no or stale
    --  capability, the endpoint ended, refused at the meeting).
    ---------------------------------------------------------------------------
    function capCall (handle     : Unsigned_64;
                      msg        : Message;
                      deadlineMs : Unsigned_64;
                      oneWay     : Boolean := False) return MessageTag;

    ---------------------------------------------------------------------------
    -- capCallWithHandles (CALL or SEND with a Transfer_List)
    -- capCall carrying the count handles of the Capability_Transfer.
    -- Entry_Array at entries (the caller's decoded list, alive until this
    -- returns) and taking up to capacity handles back in the reply. The
    -- handles stay in the caller's table, usable, until the meeting: there
    -- they move or are copied into the receiver's table, all or none,
    -- within what its receive declared (both tables locked), so a
    -- capability always has a live holder. A refused meeting moves nothing.
    -- @param words, replyCount - out: the reply's handle words.
    -- @param answered - out: a reply arrived (the server's, whatever its
    --  label, or the kernel's: deadline, the server gone); False when the
    --  call was not delivered (review MC-3: never inferred from the tag).
    -- @param met - out: the call met its receiver (its handles moved).
    -- @param refusal, refusedAt - out: why the meeting refused the call (a
    --  Capability_ABI refusal word) and the entry, or 0.
    ---------------------------------------------------------------------------
    function capCallWithHandles
        (handle     : Unsigned_64;
         msg        : Message;
         deadlineMs : Unsigned_64;
         oneWay     : Boolean;
         entries    : System.Address;
         count      : Capability_Transfer.Handle_Count;
         capacity   : Capability_Transfer.Handle_Count;
         words      : out Capability_Transfer.Word_Array;
         replyCount : out Capability_Transfer.Handle_Count;
         answered   : out Boolean;
         met        : out Boolean;
         refusal    : out Unsigned_64;
         refusedAt  : out Capability_Transfer.Handle_Count) return MessageTag;

    ---------------------------------------------------------------------------
    -- capSubmit
    -- Resolve endpoint capability, stamp authority tag, perform async submit.
    -- @return True on success, False on capability error or mailbox full.
    ---------------------------------------------------------------------------
    function capSubmit (handle  : Unsigned_64;
                        msg     : Message;
                        token   : Unsigned_64) return Boolean;

    ---------------------------------------------------------------------------
    -- Supervisor Notification
    ---------------------------------------------------------------------------

    ---------------------------------------------------------------------------
    -- Shared futexes (IPC-010, Process.Futex, Futex_ABI)
    ---------------------------------------------------------------------------

    -- Where pid's 32-bit word at offset of the grant in slot lies in pid's
    -- own address space, and the grant life it belongs to. ok only when the
    -- grant is live (active, not being revoked, not ended), pid is its
    -- owner or its grantee (this life of the process), and offset is
    -- 4-aligned and inside the grant. Takes grantLock: callers may hold a
    -- futex bucket lock (bucket lock, then grantLock), never grantLock.
    procedure resolveSharedWord
      (pid        : ProcessID;
       slot       : Unsigned_64;
       offset     : Unsigned_64;
       generation : out Unsigned_32;
       address    : out Unsigned_64;
       owner      : out ProcessID;
       ownerAddress : out Unsigned_64;
       ok         : out Boolean);

    -- Whether that grant life is still live (the futex sweep after a
    -- sweep queue overflow). Takes grantLock, as above.
    function sharedLifeLive (slot, generation : Unsigned_32) return Boolean;

end Process.IPC;
