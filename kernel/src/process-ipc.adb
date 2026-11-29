-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2021 Jon Andrew
--
-- @summary
-- CuBitOS IPC
--
-- Multi-word register-based IPC with proper send-first/receive-first
-- handling, async submit/completion, and shared memory grants.
-- See process-ipc.ads for lock ordering documentation.
-------------------------------------------------------------------------------
with Readiness_Pages;
with Futex_ABI;
with Process.Futex;
with Process.Reports;
with Process.Teardown;
with Process.Object_Closes;
with Readiness_Publication;
with BuddyAllocator;
with Call_Sequences;
with Process_Identities;
with Capabilities.Operations;
with Capability_Install;
with Process_Capabilities;
with Transfer_Bundles;
with Endpoint_ABI;
with Endpoint_Lists;
with Config;
with Grant_Page_Installation;
with Grant_Sweeps;
with Channel_Wake_ABI;
with IPC_Labels;
with IPI;
with Memory_Grants;
with Memory_Grants.Loans;
with Retained_Record_Blocks;
with System.Storage_Elements;
with System.Address_To_Access_Conversions;
with PerCPUData;
with Process.Queues;
with Process.User_Memory;
with Process_Lifetime;
with TextIO;
with Time;
with TLB_Shootdown;
with Util;
with Virtmem;
with x86;

use type Capabilities.CapabilityType;
use type Capabilities.Operations.OperationStatus;
use type Memory_Grants.Return_Result;
use type Memory_Grants.Revocation_Result;
use type Memory_Grants.Reference;
use type Memory_Grants.Grant_Generation;
use type Memory_Grants.Hold_Release_Result;
use type Process_Identities.Identity;

-- Ada implementation: custom storage, address overlays or live context state.
-- Only separately annotated SPARK policy/state routines carry proof obligations.
package body Process.IPC is
    use type Process_Capabilities.Tables.Slot_Base;

    -- Endpoints: a list slot per thread slot (a process never lacks one
    -- for a joining thread), a waiter per thread, an endpoint per id.
    pragma Compile_Time_Error
      (Endpoint_Lists.List_Slots < Readiness_Publication.Maximum_Threads,
       "a process needs a list slot for each of its threads");
    pragma Compile_Time_Error
      (Natural (Endpoint_Lists.Real_Node'Last) < Natural (ThreadID'Last),
       "every thread must fit Endpoints' waiters");
    pragma Compile_Time_Error
      (Endpoint_Lists.Endpoint_Count /= Endpoint_ABI.Max_Endpoint_Id,
       "Endpoints' ids must be the endpoint objects'");

    -- Multi-owner IPC operations use ascending PID order. A completing reply
    -- releases its caller lock before the target-locked scheduling handoff.
    procedure lockMailboxes (A, B : ProcessID);
    procedure unlockMailboxes (A, B : ProcessID);
    procedure lockTables (A, B : ProcessID);
    procedure unlockTables (A, B : ProcessID);

    -- How an unanswered reply authority left its holder without an answer.
    type Reply_End is (Reply_Displaced, Reply_Closed, Reply_Holder_Exited, Reply_Undelivered);

    -- What a caller whose request will never be answered wakes with.
    ENDED_REPLY : constant Message :=
      (tag => (label => IPC_Labels.REPLY_ENDED, length => 0, protocol => 0,
               ipc => Capability_ABI.No_IPC_Flags, reserved => 0),
       authorityTag => 0, words => (others => 0));

    -- endReply: complete the request an unanswered reply authority (cap,
    -- held by replier) answers, since nobody will answer it now (IPC-000
    -- rule 3, BUG-004). A synchronous caller still waiting on that call
    -- wakes with REPLY_ENDED, as when its server exits; an asynchronous
    -- request completes COMPLETION_CANCELLED. Anything else (no authority,
    -- a caller that timed out or moved on) is left alone. Caller holds no
    -- mailbox lock and not Process.lock.
    procedure endReply (cap : Capabilities.Capability; replier : ProcessID;
                        reason : Reply_End);
    -- The same, saying whether anyone was waiting to be told (ended).
    procedure endReplyNoted (cap : Capabilities.Capability; replier : ProcessID;
                             reason : Reply_End; ended : out Boolean);

    ---------------------------------------------------------------------------
    -- getReceiver
    -- Determine which mailbox to use for receive operations. If the caller
    -- is a thread, use the parent's mailbox.
    ---------------------------------------------------------------------------
    function getReceiver (pid : ProcessID) return ProcessID
    is
    begin
        return pid;
    end getReceiver;

    ---------------------------------------------------------------------------
    -- Async I/O Helpers
    ---------------------------------------------------------------------------

    -- Empty every entry in place (a whole-ring aggregate would be a 5.8 KiB
    -- temporary on the kernel stack).
    procedure clearCompletionSlots (slots : in out CompletionSlots) is
    begin
        for i in slots.ring'Range loop
            slots.ring (i) := NULL_COMPLETION;
            slots.owners (i) := NO_THREAD;
        end loop;
    end clearCompletionSlots;

    -- pid's completion entries exist (allocating them on its first async
    -- submit). Caller holds mailtab(pid).lock. False: out of memory, and
    -- the submit is refused.
    package Completion_Conversion is
      new System.Address_To_Access_Conversions (CompletionSlots);

    function ensureCompletionSlots (pid : ProcessID) return Boolean is
        cq : CompletionQueue renames completionTab(pid);
        bytes : constant Storage_Count :=
          CompletionSlots'Object_Size / System.Storage_Unit;
        block : System.Address;
    begin
        if cq.slots /= null then
            return True;
        end if;
        BuddyAllocator.alloc (BuddyAllocator.getOrder (bytes), block);
        if block = System.Null_Address then
            return False;
        end if;
        cq.slots := CompletionSlotsAccess (Completion_Conversion.To_Pointer (block));
        clearCompletionSlots (cq.slots.all);
        return True;
    end ensureCompletionSlots;

    ---------------------------------------------------------------------------
    -- enqueueCompletion
    -- Add a completion entry to a process' completion queue.
    -- Caller must hold mailtab(owner).lock.
    -- @return True if enqueued, False if queue is full.
    ---------------------------------------------------------------------------
    ---------------------------------------------------------------------------
    -- The readiness page (KERN-013): one increment per entry queued to an
    -- open mailbox, one per wake. Caller holds mailtab(owner).lock.
    ---------------------------------------------------------------------------
    procedure noteQueued (owner : ProcessID; class : Readiness_Publication.Queue_Class) is
    begin
        if owner /= NO_PROCESS and then not mailtab(owner).closed then
            Readiness_Pages.Note (proctab(owner).readinessFrame, class);
        end if;
    end noteQueued;

    procedure noteWake (owner : ProcessID) is
    begin
        if owner /= NO_PROCESS and then not mailtab(owner).closed then
            Readiness_Pages.Note_Wake (proctab(owner).readinessFrame);
        end if;
    end noteWake;

    procedure enqueueCompletion (owner   : in  ProcessID;
                                 item    : in  CompletionEntry;
                                 thread  : in  ThreadID;
                                 success : out Boolean)

    is
        cq : CompletionQueue renames completionTab(owner);
    begin
        if mailtab(owner).closed or else cq.count >= COMPLETION_QUEUE_SIZE then
            success := False;
            return;
        end if;

        cq.slots.ring(cq.tail) := item;
        cq.slots.owners(cq.tail) := thread;
        cq.tail  := (cq.tail + 1) mod COMPLETION_QUEUE_SIZE;
        cq.count := cq.count + 1;
        success  := True;
        noteQueued (owner, Readiness_Publication.Completions);
    end enqueueCompletion;

    ---------------------------------------------------------------------------
    -- dequeueCompletion
    -- Remove a completion entry from a process' completion queue.
    -- Caller must hold mailtab(owner).lock.
    ---------------------------------------------------------------------------
    -- The oldest entry for thread (or, unless strict, one owned by no
    -- thread). Later entries shift toward the head, keeping FIFO order.
    procedure dequeueCompletion (owner   : in  ProcessID;
                                 thread  : in  ThreadID;
                                 item    : out CompletionEntry;
                                 success : out Boolean;
                                 strict  : in  Boolean := False)

    is
        cq : CompletionQueue renames completionTab(owner);
        idx, following : CompletionIndex;
    begin
        item    := NULL_COMPLETION;
        success := False;
        for i in 0 .. cq.count - 1 loop
            idx := (cq.head + i) mod COMPLETION_QUEUE_SIZE;
            if cq.slots.owners(idx) = thread or else
               (not strict and then cq.slots.owners(idx) = NO_THREAD)
            then
                item := cq.slots.ring(idx);
                for j in i .. cq.count - 2 loop
                    idx := (cq.head + j) mod COMPLETION_QUEUE_SIZE;
                    following := (idx + 1) mod COMPLETION_QUEUE_SIZE;
                    cq.slots.ring(idx) := cq.slots.ring(following);
                    cq.slots.owners(idx) := cq.slots.owners(following);
                end loop;
                cq.tail := (cq.tail + COMPLETION_QUEUE_SIZE - 1) mod COMPLETION_QUEUE_SIZE;
                cq.slots.ring(cq.tail) := NULL_COMPLETION;
                cq.slots.owners(cq.tail) := NO_THREAD;
                cq.count := cq.count - 1;
                success := True;
                return;
            end if;
        end loop;
    end dequeueCompletion;

    -- Completions waiting for thread (or owned by no thread).
    function completionsFor (owner : ProcessID; thread : ThreadID) return Natural is
        cq : CompletionQueue renames completionTab(owner);
        n : Natural := 0;
        idx : CompletionIndex;
    begin
        for i in 0 .. cq.count - 1 loop
            idx := (cq.head + i) mod COMPLETION_QUEUE_SIZE;
            if cq.slots.owners(idx) = thread or else cq.slots.owners(idx) = NO_THREAD then
                n := n + 1;
            end if;
        end loop;
        return n;
    end completionsFor;

    ---------------------------------------------------------------------------
    -- findAndRemovePending
    -- Scan the sender's pending requests for a specific kernel request ID.
    -- Returns the token and removes the entry (swap-remove). A zero request ID
    -- falls back to the legacy destination match for kernel/internal replies.
    ---------------------------------------------------------------------------
    procedure findAndRemovePending (sender  : in  ProcessID;
                                    replier : in  ProcessID;
                                    requestId : in Unsigned_64;
                                    token   : out Unsigned_64;
                                    thread  : out ThreadID;
                                    found   : out Boolean)

    is
    begin
        found := False;
        token := 0;
        thread := NO_THREAD;

        for i in 0 .. proctab(sender).numPending - 1 loop
            if (requestId /= NO_REQUEST_ID and then
                proctab(sender).pendingRequests(i).requestId = requestId)
               or else
               (requestId = NO_REQUEST_ID and then
                proctab(sender).pendingRequests(i).dest = replier)
            then
                token := proctab(sender).pendingRequests(i).token;
                thread := proctab(sender).pendingRequests(i).thread;

                -- Swap-remove: replace with last entry
                proctab(sender).numPending := proctab(sender).numPending - 1;

                if i < proctab(sender).numPending then
                    proctab(sender).pendingRequests(i) :=
                        proctab(sender).pendingRequests(proctab(sender).numPending);
                end if;

                proctab(sender).pendingRequests(proctab(sender).numPending) :=
                    NO_PENDING;

                found := True;
                return;
            end if;
        end loop;
    end findAndRemovePending;

    ---------------------------------------------------------------------------
    -- replyTargetOf
    -- Resolve a reply capability to the process and thread it answers. A
    -- synchronous reply (no request ID) names the blocked sender thread and
    -- carries that thread's generation; an asynchronous reply names the
    -- submitting process and carries its generation, since the completion
    -- belongs to the process. A stale capability resolves to NO_PROCESS.
    ---------------------------------------------------------------------------
    procedure replyTargetOf (cap : Capabilities.Capability;
                             pid : out ProcessID;
                             tid : out ThreadID)
    is
    begin
        pid := NO_PROCESS;
        tid := NO_THREAD;
        if cap.object.ref = 0 then
            return;
        end if;
        if cap.object.param = NO_REQUEST_ID then
            if cap.object.ref <= Unsigned_64 (ThreadID'Last) and then
               cap.gen = threadGenerationOf (ThreadID (cap.object.ref))
            then
                tid := ThreadID (cap.object.ref);
                pid := processOf (tid);
                if pid = NO_PROCESS then
                    tid := NO_THREAD;
                end if;
            end if;
        elsif cap.object.ref <= Unsigned_64 (ProcessID'Last) and then
              cap.gen = generationOf (ProcessID (cap.object.ref))
        then
            pid := ProcessID (cap.object.ref);
        end if;
    end replyTargetOf;

    ---------------------------------------------------------------------------
    -- consumeReplyAuthority
    -- Validate and consume the calling thread's current reply authority for
    -- replyTo (from its latest request-bearing receive). Returns the request
    -- ID and, for a synchronous reply, the waiting thread. A reply set aside
    -- with MOVE_REPLY_CAPABILITY is answered by its handle (replyCap), never
    -- found by searching the process's table.
    ---------------------------------------------------------------------------
    procedure consumeReplyAuthority
        (caller       : in  ProcessID;
         callerThread : in  ThreadID;
         replyTo      : in  ProcessID;
         replyThread  : out ThreadID;
         requestId    : out Unsigned_64;
         callSeq      : out Unsigned_64;
         ok           : out Boolean)

    is
        pragma Unreferenced (caller);
        cap        : Capabilities.Capability;
        targetPID  : ProcessID;
        targetTID  : ThreadID;
    begin
        requestId   := NO_REQUEST_ID;
        replyThread := NO_THREAD;
        callSeq     := 0;
        ok          := False;

        if threadtab (callerThread).mode = KERNEL then
            replyThread := mainThreadOf (replyTo);
            callSeq := threadtab (replyThread).callSequence;
            ok := True;
            return;
        end if;

        replyTargetOf (threadtab (callerThread).replyCap, targetPID, targetTID);
        if targetPID = replyTo then
            Capabilities.Operations.takeReplyCapFrom
              (source => threadtab (callerThread).replyCap,
               cap    => cap,
               taken  => ok);
            if ok then
                requestId := cap.object.param;
                callSeq := cap.authorityTag;
                replyThread := targetTID;
            end if;
        end if;
    end consumeReplyAuthority;

    ---------------------------------------------------------------------------
    -- Unified Ring Buffer Helpers
    ---------------------------------------------------------------------------

    ---------------------------------------------------------------------------
    -- takeIRQDoorbell
    -- Consume the persistent device-work notification for owner. The caller
    -- holds mailtab(owner).lock. The message deliberately matches the legacy
    -- IRQ event payload while transport no longer depends on ring capacity.
    ---------------------------------------------------------------------------
    procedure takeIRQDoorbell (owner   : in  ProcessID;
                               item    : out RingEntry;
                               success : out Boolean)

    is
    begin
        if not proctab(owner).irqNotificationPending then
            item := NULL_RING_ENTRY;
            success := False;
            return;
        end if;

        proctab(owner).irqNotificationPending := False;
        item :=
          (msg       =>
             (tag      => (label => IPC_Labels.EVENT_IRQ,
                           length => Device_Vector_ABI.Pending_Words,
                           protocol => 0, ipc => <>, reserved => 0),
              authorityTag => 0,
              words    => (others => 0)),
           sender    => NO_PROCESS,
           kind      => RING_EVENT,
           requestId => NO_REQUEST_ID,
           senderThread => NO_THREAD, publisher => NO_PROCESS, callSequence => 0);
        for w in Device_Vector_ABI.Pending_Word_Index loop
            item.msg.words (w) := proctab(owner).irqPendingVectors (w);
        end loop;
        proctab(owner).irqPendingVectors := (others => 0);
        success := True;
    end takeIRQDoorbell;

    ---------------------------------------------------------------------------
    -- A receiver's queue (IPC-002 step 3, docs/ipc-delivery.md): two
    -- classes (requests; published events), each a ring of QUEUE_CREDIT
    -- entries per sending process (Kernel_Credits), allocated when first
    -- needed. A flooding sender fills only its own ring and is told so; it
    -- never takes another sender's room. Callers hold mailtab(owner).lock.
    ---------------------------------------------------------------------------

    use type System.Address;
    use type BuddyAllocator.Order;
    package Credit_States is new System.Address_To_Access_Conversions
      (Kernel_Credits.Receiver_State);
    subtype Credit_State is Credit_States.Object_Pointer;
    use type Credit_State;

    type Entry_Chunk is array (0 .. SENDERS_PER_CHUNK * QUEUE_CREDIT - 1) of RingEntry;
    package Entry_Chunks is new System.Address_To_Access_Conversions (Entry_Chunk);

    Page_Bytes : constant := 4096;

    -- The smallest buddy order holding bytes.
    function orderFor (bytes : Natural) return BuddyAllocator.Order is
        ord : BuddyAllocator.Order := 0;
    begin
        while Page_Bytes * 2 ** Natural (ord) < bytes loop
            ord := ord + 1;
        end loop;
        return ord;
    end orderFor;

    State_Order : constant BuddyAllocator.Order :=
      orderFor (Kernel_Credits.Receiver_State'Max_Size_In_Storage_Elements);
    Chunk_Order : constant BuddyAllocator.Order :=
      orderFor (Entry_Chunk'Max_Size_In_Storage_Elements);

    function classOf (kind : RingEntryKind) return Queue_Class is
      (if kind = RING_EVENT then Event_Class else Request_Class);

    function stateOf (owner : ProcessID; class : Queue_Class) return Credit_State is
      (if mailtab(owner).queues (class).state = System.Null_Address then null
       else Credit_States.To_Pointer (mailtab(owner).queues (class).state));

    -- The entry for sender's ring at position.
    function entryAt
      (owner : ProcessID; class : Queue_Class; sender : Kernel_Credits.Sender;
       position : Kernel_Credits.Position) return Entry_Chunks.Object_Pointer
    is
      (Entry_Chunks.To_Pointer
         (mailtab(owner).queues (class).chunks ((sender - 1) / SENDERS_PER_CHUNK)));

    function entryIndex
      (sender : Kernel_Credits.Sender; position : Kernel_Credits.Position) return Natural is
      (((sender - 1) mod SENDERS_PER_CHUNK) * QUEUE_CREDIT + position);

    -- The class's state and sender's chunk, allocated if absent.
    procedure ensureStorage
      (owner : ProcessID; class : Queue_Class; sender : Kernel_Credits.Sender;
       ok : out Boolean)
    is
        q : Class_Queue renames mailtab(owner).queues (class);
        chunk : constant Natural := (sender - 1) / SENDERS_PER_CHUNK;
        block : System.Address;
    begin
        ok := False;
        if q.state = System.Null_Address then
            BuddyAllocator.alloc (State_Order, block);
            if block = BuddyAllocator.NO_BLOCK_AVAILABLE then
                return;
            end if;
            Kernel_Credits.Initialize (Credit_States.To_Pointer (block).all, QUEUE_CREDIT);
            q.state := block;
        end if;
        if q.chunks (chunk) = System.Null_Address then
            BuddyAllocator.alloc (Chunk_Order, block);
            if block = BuddyAllocator.NO_BLOCK_AVAILABLE then
                return;
            end if;
            q.chunks (chunk) := block;
        end if;
        ok := True;
    end ensureStorage;

    -- Anything queued for owner, in either class.
    function queued (owner : ProcessID) return Boolean is
      ((for some c in Queue_Class =>
          stateOf (owner, c) /= null and then not Kernel_Credits.Empty (stateOf (owner, c).all)));

    -- Nothing pending for owner's receive but what a sender brings: no
    -- queued messages, kernel notices, IRQ doorbell or blocked senders.
    -- Then its receive would take a new message first, so a call may be
    -- handed to a waiting receiver directly (IPC-003, docs/ipc-fastpath.md).
    -- Caller holds mailtab(owner).lock.
    function mailboxIdle (owner : ProcessID) return Boolean is
      (not queued (owner) and then
       not proctab(owner).kernelNoticePending and then
       not proctab(owner).wakeWordPending and then
       not proctab(owner).irqNotificationPending and then
       Endpoints.Is_Empty (Endpoints.Endpoint (owner)));

    -- Free owner's queue storage (its mailbox is closed and drained).
    procedure freeQueues (owner : ProcessID) is
    begin
        for c in Queue_Class loop
            declare
                q : Class_Queue renames mailtab(owner).queues (c);
            begin
                for chunk of q.chunks loop
                    if chunk /= System.Null_Address then
                        BuddyAllocator.free (Chunk_Order, chunk);
                        chunk := System.Null_Address;
                    end if;
                end loop;
                if q.state /= System.Null_Address then
                    BuddyAllocator.free (State_Order, q.state);
                    q.state := System.Null_Address;
                end if;
            end;
        end loop;
        mailtab(owner).nextClass := Request_Class;
    end freeQueues;

    -- sender ended: its rings at owner go.
    procedure forgetSender (owner : ProcessID; sender : ProcessID) is
    begin
        if sender = NO_PROCESS then
            return;
        end if;
        for c in Queue_Class loop
            if stateOf (owner, c) /= null then
                Kernel_Credits.Forget (stateOf (owner, c).all, Kernel_Credits.Sender (sender));
            end if;
        end loop;
    end forgetSender;

    ---------------------------------------------------------------------------
    -- enqueueRing
    -- Admit an entry into owner's queue, in its sender's ring.
    -- @return True if kept, False if refused: the mailbox is closed, the
    -- sender's ring is full, or no memory (the sender keeps its message).
    ---------------------------------------------------------------------------
    procedure enqueueRing (owner   : in  ProcessID;
                           item    : in  RingEntry;
                           success : out Boolean)
    is
        use type Kernel_Credits.Admit_Result;
        class : constant Queue_Class := classOf (item.kind);
        account : constant ProcessID :=
          (if item.kind = RING_EVENT then item.publisher else item.sender);
        position : Kernel_Credits.Position;
        result : Kernel_Credits.Admit_Result;
        ok : Boolean;
    begin
        success := False;
        -- Kernel events never use the queue (kernel notices).
        if mailtab(owner).closed or else account = NO_PROCESS then
            return;
        end if;
        ensureStorage (owner, class, Kernel_Credits.Sender (account), ok);
        if not ok then
            return;
        end if;
        Kernel_Credits.Admit
          (stateOf (owner, class).all, Kernel_Credits.Sender (account),
           Unsigned_64 (generationOf (account)), position, result);
        if result /= Kernel_Credits.Admitted then
            return;
        end if;
        entryAt (owner, class, Kernel_Credits.Sender (account), position).all
          (entryIndex (Kernel_Credits.Sender (account), position)) := item;
        success := True;
        noteQueued (owner, (if class = Request_Class then Readiness_Publication.Requests
                            else Readiness_Publication.Events));
    end enqueueRing;

    -- The next entry of one class, round-robin across its senders.
    procedure takeClass (owner   : in  ProcessID;
                         class   : in  Queue_Class;
                         item    : out RingEntry;
                         success : out Boolean)
    is
        state : constant Credit_State := stateOf (owner, class);
        sender : Kernel_Credits.Sender;
        position : Kernel_Credits.Position;
    begin
        item := NULL_RING_ENTRY;
        success := False;
        if state = null then
            return;
        end if;
        Kernel_Credits.Take (state.all, sender, position, success);
        if success then
            declare
                chunk : constant Entry_Chunks.Object_Pointer :=
                  entryAt (owner, class, sender, position);
                index : constant Natural := entryIndex (sender, position);
            begin
                item := chunk (index);
                chunk (index) := NULL_RING_ENTRY;
            end;
        end if;
    end takeClass;

    -- Where a call by sender now stands among sender's queued requests at
    -- owner (Kernel_Credits.Mark_Now; 0 with no queue yet, which counts
    -- nothing before it).
    function markFor (owner, sender : ProcessID) return Unsigned_64 is
        state : constant Credit_State := stateOf (owner, Request_Class);
    begin
        if state = null or else sender not in 1 .. Kernel_Credits.Maximum_Senders then
            return 0;
        end if;
        return Kernel_Credits.Mark_Now (state.all, Kernel_Credits.Sender (sender));
    end markFor;

    -- sender's next request queued at owner before mark, if any
    -- (Kernel_Credits.Take_Before): a call's earlier requests go first,
    -- and none sent after it (S2 review 5 and N1).
    procedure takeFromSender (owner   : in  ProcessID;
                              sender  : in  ProcessID;
                              mark    : in  Unsigned_64;
                              item    : out RingEntry;
                              success : out Boolean)
    is
        state : constant Credit_State := stateOf (owner, Request_Class);
        position : Kernel_Credits.Position;
    begin
        item := NULL_RING_ENTRY;
        success := False;
        if state = null or else sender not in 1 .. Kernel_Credits.Maximum_Senders then
            return;
        end if;
        Kernel_Credits.Take_Before (state.all, Kernel_Credits.Sender (sender), mark, position, success);
        if success then
            declare
                chunk : constant Entry_Chunks.Object_Pointer :=
                  entryAt (owner, Request_Class, Kernel_Credits.Sender (sender), position);
                index : constant Natural := entryIndex (Kernel_Credits.Sender (sender), position);
            begin
                item := chunk (index);
                chunk (index) := NULL_RING_ENTRY;
            end;
        end if;
    end takeFromSender;

    ---------------------------------------------------------------------------
    -- dequeueRing
    -- The next entry of either class; mixed receive alternates classes.
    ---------------------------------------------------------------------------
    procedure dequeueRing (owner   : in  ProcessID;
                           item    : out RingEntry;
                           success : out Boolean)
    is
        first : constant Queue_Class := mailtab(owner).nextClass;
        other : constant Queue_Class :=
          (if first = Request_Class then Event_Class else Request_Class);
    begin
        takeClass (owner, first, item, success);
        if not success then
            takeClass (owner, other, item, success);
        end if;
        if success then
            mailtab(owner).nextClass := other;
        end if;
    end dequeueRing;

    ---------------------------------------------------------------------------
    -- dequeueRingKind
    -- The next entry of kind's class (only published events are taken this
    -- way; a request kind takes the request class).
    ---------------------------------------------------------------------------
    procedure dequeueRingKind (owner   : in  ProcessID;
                               kind    : in  RingEntryKind;
                               item    : out RingEntry;
                               success : out Boolean)
    is
    begin
        takeClass (owner, classOf (kind), item, success);
    end dequeueRingKind;

    ---------------------------------------------------------------------------
    -- dequeueRingServiceRequest
    -- The next request (RING_SYNC, RING_ASYNC_REQUEST, RING_ONEWAY): service
    -- code does not consume published events while polling for client work.
    ---------------------------------------------------------------------------
    procedure dequeueRingServiceRequest (owner   : in  ProcessID;
                                         item    : out RingEntry;
                                         success : out Boolean)
    is
    begin
        takeClass (owner, Request_Class, item, success);
    end dequeueRingServiceRequest;

    -- One of receiver's kernel notices (grant ends, exit and fault reports,
    -- controls), or its wake-word notice. Called with the receiver mailbox
    -- locked (mailbox, then grant and report locks: docs/kernel-locking.md).
    procedure takeKernelNotice
      (receiver : ProcessID; item : out RingEntry; found : out Boolean);

    -- Whether receiver has a kernel notice to take (not counting the
    -- doorbell). Called with the receiver mailbox locked, as above.
    function noticeAvailableLocked (receiver : ProcessID) return Boolean;

    -- Called with the receiver mailbox locked. Each successful take advances
    -- a persistent lane cursor. A continuously available eligible lane waits
    -- behind at most two other takes (one for service-only receive). FIFO
    -- order within each lane is preserved; this is not a wall-clock guarantee.
    -- t no longer waits at the endpoint it waits at (its deadline, its
    -- death). Caller holds that endpoint's lock (its owner's mailbox
    -- lock).
    procedure cancelWait (t : ThreadID) is
        use type Endpoints.Endpoint_Or_None;
        E : constant Endpoints.Endpoint_Or_None := Endpoints.Endpoint_Of (Endpoints.Waiter (t));
    begin
        if E /= Endpoints.No_Endpoint then
            cancelWaiter (Endpoints.Endpoint (E), Endpoints.Waiter (t));
        end if;
    end cancelWait;

    -- Fewer than this many refused callers are passed over by one take
    -- (each is woken with its refusal): the lock's hold stays bounded
    -- whatever a hostile process queues; the rest wait for the next take.
    Refusals_Per_Take : constant := 16;

    procedure meet (sender, receiver : ThreadID; ok : out Boolean;
                    why : out Unsigned_64;
                    at_entry : out Capability_Transfer.Handle_Count);
    procedure refuseCall
      (sender : ThreadID; why : Unsigned_64;
       at_entry : Capability_Transfer.Handle_Count; wake : Boolean);
    procedure sendTaken (sender : ThreadID);
    function metItem (sender, receiver : ThreadID) return RingEntry;

    procedure takeMailboxWork
      (receiver : ProcessID; me : ThreadID; serviceOnly : Boolean;
       item : out RingEntry; found : out Boolean)
    is
        lane : Receive_Lane := mailtab(receiver).nextReceiveLane;
        sender : Endpoints.Waiter;
        met : Boolean;
        why : Unsigned_64;
        refusedAt : Capability_Transfer.Handle_Count;
    begin
        item := NULL_RING_ENTRY;
        found := False;
        for probe in Receive_Lane loop
            case lane is
                when Queued_Messages =>
                    if serviceOnly then
                        dequeueRingServiceRequest (receiver, item, found);
                    else
                        dequeueRing (receiver, item, found);
                    end if;
                when Waiting_Senders =>
                    -- The caller whose process's turn it is at the
                    -- endpoint (Endpoints): the meeting.
                    for refused in 0 .. Refusals_Per_Take - 1 loop
                        exit when Endpoints.Is_Empty (Endpoints.Endpoint (receiver));
                        -- Per-sender order (S0's, S2 review 5): requests
                        -- the caller's process queued before its call (its
                        -- mark), and only those (N1: a stream sent after
                        -- the call never holds it back), are taken first,
                        -- one per turn: the process goes to
                        -- the back of the ring with its call still waiting
                        -- (Rotate), so a backlog delays another process by
                        -- one item per turn, as in S0.
                        takeFromSender
                          (receiver,
                           ProcessID (Endpoints.Next_Process (Endpoints.Endpoint (receiver))),
                           threadtab (ThreadID (Endpoints.Next_Waiter
                                                  (Endpoints.Endpoint (receiver)))).callMark,
                           item, found);
                        if found then
                            Endpoints.Rotate (Endpoints.Endpoint (receiver));
                            exit;
                        end if;
                        takeWaiter (Endpoints.Endpoint (receiver), sender);
                        meet (ThreadID (sender), me, met, why, refusedAt);
                        if met then
                            item := metItem (ThreadID (sender), me);
                            if threadtab (ThreadID (sender)).oneWay then
                                sendTaken (ThreadID (sender));
                            else
                                threadtab (ThreadID (sender)).state := WAITINGFORREPLY;
                            end if;
                            found := True;
                            exit;
                        end if;
                        refuseCall (ThreadID (sender), why, refusedAt, wake => True);
                    end loop;
                when IRQ_Doorbell =>
                    if not serviceOnly then
                        takeIRQDoorbell (receiver, item, found);
                    end if;
                when Kernel_Notices =>
                    if not serviceOnly then
                        takeKernelNotice (receiver, item, found);
                    end if;
            end case;
            lane := (if lane = Receive_Lane'Last then Receive_Lane'First
                     else Receive_Lane'Succ (lane));
            if found then
                mailtab(receiver).nextReceiveLane := lane;
                return;
            end if;
        end loop;
    end takeMailboxWork;

    -- Only a successfully dequeued reply-bearing request mints authority.
    -- One-way messages, events and empty polls never inherit an older reply.
    -- The authority goes to the receiving thread. A synchronous request's
    -- authority names the blocked sender thread (see replyTargetOf).
    -- A reply authority holds RIGHT_GRANT only when its request said it
    -- accepts handles in the reply (Capability_ABI.Accepts_Capability): a
    -- reply with handles needs it, so nothing is placed in a table that
    -- did not ask.
    function replyRights (msg : Message) return Capabilities.CapabilityRights is
      ((Capabilities.RIGHT_READ  => True,
        Capabilities.RIGHT_WRITE => True,
        Capabilities.RIGHT_GRANT =>
          msg.tag.ipc.Accepts_Capability,
        others => False));

    -- The authority installed replaces the thread's previous one, which
    -- comes back as displaced (an unanswered request, or NULL_CAPABILITY).
    -- The caller ends it with endReply once it has released the mailbox
    -- lock (BUG-004: a receive or poll before answering used to strand that
    -- caller forever).
    procedure installReceivedWork
      (me : ThreadID; item : RingEntry; found : Boolean;
       from : out ProcessID; msg : out Message;
       displaced : out Capabilities.Capability)
    is
        incoming : Capabilities.Capability := Capabilities.NULL_CAPABILITY;
    begin
        from := (if found then item.sender else NO_PROCESS);
        msg := (if found then item.msg else NULL_MESSAGE);
        if found and then from /= NO_PROCESS and then
           item.kind = RING_SYNC and then item.senderThread /= NO_THREAD
        then
            -- A synchronous reply capability names the call it answers in
            -- authorityTag (unused for replies): its sender's call sequence.
            incoming :=
                (capType => Capabilities.CAP_REPLY,
                 rights => replyRights (item.msg),
                 authorityTag => item.callSequence,
                 object => (ref => Unsigned_64 (item.senderThread),
                            param => NO_REQUEST_ID),
                 gen => threadGenerationOf (item.senderThread));
        elsif found and then from /= NO_PROCESS and then
           item.kind = RING_ASYNC_REQUEST
        then
            incoming :=
                (capType => Capabilities.CAP_REPLY,
                 rights => replyRights (item.msg),
                 authorityTag => Capabilities.NO_AUTHORITY_TAG,
                 object => (ref => Unsigned_64 (from), param => item.requestId),
                 gen => generationOf (from));
        end if;
        Capabilities.Operations.replaceReplyCap
          (slot => threadtab (me).replyCap, incoming => incoming,
           displaced => displaced);
    end installReceivedWork;

    -- Caller holds mailtab(owner).lock AND Process.lock. Queue membership is
    -- stable under these locks; detach before making a waiter runnable.
    -- lend: the waker (the calling thread, in its system call) lends each
    -- woken thread an urgent turn if it holds INTERACTIVE budget
    -- (Process.lendUrgency). Never from an interrupt: the thread it
    -- interrupted did not wake anyone.
    -- input: the wake is an input wake (an event publication, or a channel
    -- wake marked Urgent_Hint), which an Input_Wakes_Only holder lends on.
    procedure wakeActivityWaitersLocked
      (owner : ProcessID; sync : Boolean := False; lend : Boolean := False;
       input : Boolean := False) is
        waiter : ThreadID;
        -- Only the first waiter woken takes the waker's CPU (readySync).
        handOver : Boolean := sync;
    begin
        -- Every thread waiting for activity on this mailbox is woken: they
        -- have a queue of their own, so this takes only them.
        while not Queues.isEmpty (mailtab(owner).activityQueue) loop
            Queues.dequeue (mailtab(owner).activityQueue, waiter);
            threadtab (waiter).receiveDeadlineActive := False;
            noteWake (owner);
            if lend then
                lendUrgency (waiter, input);
            end if;
            if handOver then
                readySync (waiter);
                handOver := False;
            else
                ready (waiter);
            end if;
        end loop;
    end wakeActivityWaitersLocked;

    -- Caller holds the mailbox lock. The common no-waiter path does not
    -- acquire the scheduler lock just to discover an empty receive queue.
    procedure wakeActivityWaiters (owner : ProcessID; lend : Boolean := False) is
    begin
        if not Queues.isEmpty (mailtab(owner).activityQueue) then
            Spinlocks.enterCriticalSection (lock);
            wakeActivityWaitersLocked (owner, lend => lend);
            Spinlocks.exitCriticalSection (lock);
        end if;
    end wakeActivityWaiters;

    -- Caller holds mailtab(owner).lock and Process.lock. Every thread waiting
    -- for an event or completion rechecks its condition when it runs.
    procedure wakeNotifyWaitersLocked
      (owner : ProcessID; lend : Boolean := False; input : Boolean := False) is
        waiter : ThreadID;
    begin
        while not Queues.isEmpty (mailtab(owner).notifyQueue) loop
            Queues.dequeue (mailtab(owner).notifyQueue, waiter);
            if threadtab (waiter).state in WAITINGFOREVENT | WAITINGFORCOMPLETION
               and then not Process_Lifetime.Closing (threadtab (waiter).lifetime)
            then
                noteWake (owner);
                if lend then
                    lendUrgency (waiter, input);
                end if;
                ready (waiter);
            end if;
        end loop;
    end wakeNotifyWaitersLocked;

    -- Caller holds mailtab(owner).lock.
    procedure wakeNotifyWaiters (owner : ProcessID; lend : Boolean := False) is
    begin
        if not Queues.isEmpty (mailtab(owner).notifyQueue) then
            Spinlocks.enterCriticalSection (lock);
            wakeNotifyWaitersLocked (owner, lend);
            Spinlocks.exitCriticalSection (lock);
        end if;
    end wakeNotifyWaiters;

    -- Caller holds mailtab(owner).lock. Unsolicited work (an event, IRQ
    -- doorbell or one-way message) wakes one blocked receiver, which may
    -- consume it, and every event waiter.
    procedure wakeForUnsolicitedWork
      (owner : ProcessID; sync : Boolean := False; lend : Boolean := False;
       input : Boolean := False) is
        receiver : ThreadID;
        -- A sync wake hands the waker's CPU to one thread; any others are
        -- readied as usual.
        handed : Boolean := False;
    begin
        Spinlocks.enterCriticalSection (lock);
        -- One thread that receives: the receive queue's head, the longest
        -- waiting (activity waiters have their own queue and are all woken
        -- below; S2 review: O(1) under Process.lock, no walk).
        receiver := NO_THREAD;
        if not Queues.isEmpty (mailtab(owner).recvQueue) then
            Queues.dequeue (mailtab(owner).recvQueue, receiver);
        end if;
        if receiver /= NO_THREAD then
            threadtab (receiver).receiveDeadlineActive := False;
            noteWake (owner);
            if lend then
                lendUrgency (receiver, input);
            end if;
            if sync then
                readySync (receiver);
                handed := True;
            else
                ready (receiver);
            end if;
        end if;
        wakeNotifyWaitersLocked (owner, lend, input);
        wakeActivityWaitersLocked (owner, sync and then not handed, lend, input);
        Spinlocks.exitCriticalSection (lock);
    end wakeForUnsolicitedWork;

    procedure waitForActivityUntil
      (deadlineMs : Unsigned_64; takeEvent : Boolean;
       event : out Message; result : out Unsigned_64;
       wakeWord : Unsigned_64 := 0; expected : Unsigned_64 := 0)
    is
        mypid : constant ProcessID := PerCPUData.getCurrentPID;
        me    : constant ThreadID := PerCPUData.getCurrentThread;
        receiver : constant ProcessID := getReceiver (mypid);
        ignored : ThreadID;
        notice  : RingEntry;
        taken   : Boolean;
    begin
        event := NULL_MESSAGE;
        loop
            Spinlocks.enterCriticalSection (mailtab(receiver).lock);
            if mailtab(receiver).closed then
                Spinlocks.exitCriticalSection (mailtab(receiver).lock);
                result := Activity_Closed;
                return;
            end if;
            if wakeWord /= 0 then
                -- The wake word first: registered, then checked, under the
                -- lock noteWakeWord takes.
                proctab(receiver).wakeWord := wakeWord;
                declare
                    value : Unsigned_32;
                    loaded : Boolean;
                begin
                    User_Memory.Load_Word32 (mypid, wakeWord, value, loaded);
                    if proctab(receiver).wakeWordPending or else
                       not loaded or else Unsigned_64 (value) /= expected
                    then
                        proctab(receiver).wakeWordPending := False;
                        Spinlocks.exitCriticalSection (mailtab(receiver).lock);
                        result := Activity_Word;
                        return;
                    end if;
                end;
            end if;
            if takeEvent then
                takeKernelNotice (receiver, notice, taken);
                if taken then
                    Spinlocks.exitCriticalSection (mailtab(receiver).lock);
                    event := notice.msg;
                    result := Activity_Event;
                    return;
                end if;
            end if;
            -- A doorbell whose notices were all taken already (a wait for
            -- events took them before it rang) is no work: forget it, or
            -- every activity wait would answer at once (devmgr spun about
            -- 1.4 million turns a second, 2026-11-19).
            if proctab(receiver).kernelNoticePending and then
               not noticeAvailableLocked (receiver)
            then
                proctab(receiver).kernelNoticePending := False;
            end if;
            if queued (receiver) or else
               not Endpoints.Is_Empty (Endpoints.Endpoint (receiver)) or else
               proctab(receiver).irqNotificationPending or else
               proctab(receiver).kernelNoticePending or else
               proctab(receiver).wakeWordPending or else
               completionsFor (receiver, me) /= 0
            then
                Spinlocks.exitCriticalSection (mailtab(receiver).lock);
                result := Activity_Work;
                return;
            end if;
            if Time.msTicks >= deadlineMs then
                Spinlocks.exitCriticalSection (mailtab(receiver).lock);
                result := Activity_Deadline;
                return;
            end if;
            threadtab (me).queueKey := receiver;
            threadtab (me).waitsForIPCActivity := True;
            threadtab (me).receiveDeadlineMs := deadlineMs;
            threadtab (me).receiveDeadlineReceiver := receiver;
            threadtab (me).receiveDeadlineActive :=
              deadlineMs /= Unsigned_64'Last;
            Queues.enqueue (mailtab(receiver).activityQueue, me, ignored);
            threadtab (me).state := RECEIVING;
            Spinlocks.exitCriticalSection (mailtab(receiver).lock);
            yieldToSyncWakee;
            Spinlocks.enterCriticalSection (mailtab(receiver).lock);
            threadtab (me).waitsForIPCActivity := False;
            threadtab (me).receiveDeadlineActive := False;
            threadtab (me).receiveDeadlineMs := 0;
            threadtab (me).receiveDeadlineReceiver := NO_PROCESS;
            Spinlocks.exitCriticalSection (mailtab(receiver).lock);
            -- A sibling receiver may have consumed the work. Recheck under
            -- the lock before sleeping again; no dequeue or reply-cap mint.
        end loop;
    end waitForActivityUntil;

    -- After a wake: a call handed over directly comes first (it was the
    -- only thing pending when it arrived), then the general selection.
    -- Caller holds mailtab(receiver).lock.
    procedure takeHandoffOrWork
      (me : ThreadID; receiver : ProcessID; item : out RingEntry; found : out Boolean;
       serviceOnly : Boolean := False) is
    begin
        if threadtab (me).handoffValid then
            item := threadtab (me).handoffItem;
            threadtab (me).handoffValid := False;
            threadtab (me).handoffItem := NULL_RING_ENTRY;
            found := True;
        else
            takeMailboxWork (receiver, me, serviceOnly, item, found);
        end if;
    end takeHandoffOrWork;

    -- tid's reserved slots become capacity. Caller holds
    -- mailtab(processOf (tid)).lock.
    procedure setHeldLocked (tid : ThreadID; capacity : Capability_Transfer.Handle_Count;
                             held : out Boolean; why : out Unsigned_64) is
        pid : constant ProcessID := processOf (tid);
        have : constant Natural := threadtab (tid).heldSlots;
        status : Process_Capabilities.Tables.Reserve_Status;
        use type Process_Capabilities.Tables.Reserve_Status;
    begin
        held := True;
        why := 0;
        if have = capacity then
            return;
        end if;
        Spinlocks.enterCriticalSection (tableLock (pid));
        if capacity > have then
            Process_Capabilities.Tables.Reserve
              (proctab(pid).caps, Process_Capabilities.Tables.Slot_Count (capacity - have), status);
            held := status = Process_Capabilities.Tables.Held;
            if held then
                threadtab (tid).heldSlots := capacity;
            else
                why := Capability_ABI.Refusal_Word
                  (case status is
                     when Process_Capabilities.Tables.Past_Limit => Capability_ABI.Limit_Reached,
                     when Process_Capabilities.Tables.No_Room => Capability_ABI.Table_Full,
                     when others => Capability_ABI.Out_Of_Memory);
            end if;
        else
            Process_Capabilities.Tables.Unreserve
              (proctab(pid).caps, Process_Capabilities.Tables.Slot_Count (have - capacity));
            threadtab (tid).heldSlots := capacity;
        end if;
        Spinlocks.exitCriticalSection (tableLock (pid));
    end setHeldLocked;

    procedure holdSlots (capacity : Capability_Transfer.Handle_Count;
                         held     : out Boolean;
                         why      : out Unsigned_64) is
        me  : constant ThreadID := PerCPUData.getCurrentThread;
        pid : constant ProcessID := PerCPUData.getCurrentPID;
    begin
        -- A steady receive declares what it holds: no lock. (Only this
        -- thread and the meetings with its own receive change heldSlots,
        -- and it is not receiving now.)
        if threadtab (me).heldSlots = capacity then
            held := True;
            why := 0;
            return;
        end if;
        Spinlocks.enterCriticalSection (mailtab(pid).lock);
        setHeldLocked (me, capacity, held, why);
        Spinlocks.exitCriticalSection (mailtab(pid).lock);
    end holdSlots;

    -- What this thread's receive takes with a request (its receive
    -- capacity and the page the handles' words go to), declared before it
    -- can meet anyone and withdrawn when it is over. Caller holds
    -- mailtab(processOf (me)).lock (the endpoint's lock).
    procedure declareReceive (me : ThreadID; capacity : Capability_Transfer.Handle_Count;
                              page : System.Address) is
    begin
        threadtab (me).recvCapacity :=
          (if page = System.Null_Address or else page /= threadtab (me).recvPage then 0
           else capacity);
        threadtab (me).recvCount := 0;
    end declareReceive;

    procedure endReceive (me : ThreadID) is
    begin
        threadtab (me).recvCapacity := 0;
    end endReceive;

    procedure receiveRequest
        (serviceOnly : in  Boolean;
         deadlineMs  : in  Unsigned_64;
         capacity    : in  Capability_Transfer.Handle_Count;
         page        : in  System.Address;
         from        : out ProcessID;
         msg         : out Message;
         received    : out Boolean;
         count       : out Capability_Transfer.Handle_Count)
    is
        mypid    : constant ProcessID := PerCPUData.getCurrentPID;
        me       : constant ThreadID := PerCPUData.getCurrentThread;
        receiver : constant ProcessID := getReceiver (mypid);
        hasDeadline : constant Boolean := deadlineMs /= Unsigned_64'Last;
        ignore   : ThreadID;
        re       : RingEntry;
        displaced : Capabilities.Capability;
    begin
        count := 0;
        if mypid = NO_PROCESS then
            from := NO_PROCESS;
            msg := NULL_MESSAGE;
            received := False;
            return;
        end if;

        Spinlocks.enterCriticalSection (mailtab(receiver).lock);
        declareReceive (me, capacity, page);
        -- Until something is received, the deadline passes (Now: once), or
        -- the mailbox closes. A receive never sleeps while callers wait at
        -- the endpoint: a take refuses at most Refusals_Per_Take of them
        -- (more handles than this receive takes), and when callers remain
        -- the lock is dropped (a preemption point) and the take repeated.
        -- A wake that brings nothing (an activity waiter's, a refused
        -- caller's) blocks again: a Forever receive returns only with an
        -- item.
        loop
            takeHandoffOrWork (me, receiver, re, received, serviceOnly);
            exit when received or else serviceOnly
              or else (hasDeadline and then Time.msTicks >= deadlineMs)
              or else mailtab(receiver).closed;
            if not Endpoints.Is_Empty (Endpoints.Endpoint (receiver)) then
                Spinlocks.exitCriticalSection (mailtab(receiver).lock);
                Spinlocks.enterCriticalSection (mailtab(receiver).lock);
            else
                -- Publication and registration of this wait share the
                -- mailbox lock.
                threadtab (me).queueKey := receiver;
                threadtab (me).receiveDeadlineMs := deadlineMs;
                threadtab (me).receiveDeadlineReceiver := receiver;
                threadtab (me).receiveDeadlineActive := hasDeadline;
                Queues.enqueue (mailtab(receiver).recvQueue, me, ignore);
                threadtab (me).state := RECEIVING;
                Spinlocks.exitCriticalSection (mailtab(receiver).lock);
                yieldToSyncWakee;
                Spinlocks.enterCriticalSection (mailtab(receiver).lock);
                threadtab (me).receiveDeadlineActive := False;
                threadtab (me).receiveDeadlineMs := 0;
                threadtab (me).receiveDeadlineReceiver := NO_PROCESS;
                -- Woken while its process ends (the reaper drained the
                -- receive queue): no more waiting.
                exit when Process_Lifetime.Closing (threadtab (me).lifetime);
            end if;
        end loop;
        installReceivedWork (me, re, received, from, msg, displaced);
        count := (if received then threadtab (me).recvCount else 0);
        endReceive (me);
        Spinlocks.exitCriticalSection (mailtab(receiver).lock);
        endReply (displaced, mypid, Reply_Displaced);
    end receiveRequest;

    ---------------------------------------------------------------------------
    -- expireReceiveDeadlines
    --
    -- Timed receivers stay only on their mailbox queue. The deadline fields
    -- use an atomic active flag as a lock-free hint for this bounded scan; all
    -- decisions are repeated while holding the mailbox and process locks that
    -- serialize receive, publication, and teardown.
    ---------------------------------------------------------------------------
    -- A synchronous call whose deadline passed (docs/ipc-fastpath.md, "Call
    -- deadlines"): its caller wakes with REPLY_TIMEOUT. Taken under the lock
    -- its other outcome uses, so a reply and a timeout cannot both win:
    -- still queued as a sender, the server's mailbox (the server never sees
    -- the request); waiting for the reply, the caller's own (as reply
    -- delivery locks it).
    procedure expireCall (tid : ThreadID; nowMs : Unsigned_64) is
        caller  : constant ProcessID := processOf (tid);
        server  : ProcessID;

        function due return Boolean is
          (threadtab (tid).callDeadlineActive and then
           threadtab (tid).callDeadlineMs <= nowMs);

        procedure timeOut is
        begin
            threadtab (tid).replyMsg :=
              (tag => (label => IPC_Labels.REPLY_TIMEOUT, length => 0, protocol => 0, ipc => <>, reserved => 0),
               authorityTag => 0, words => (others => 0));
            threadtab (tid).callDeadlineActive := False;
            ready (tid);
        end timeOut;
    begin
        if threadtab (tid).state = SENDING then
            -- queueKey names the server while SENDING (other states use it
            -- for scheduler keys): check its range before using it.
            if threadtab (tid).queueKey not in 1 .. Integer (ProcessID'Last) then
                return;
            end if;
            server := ProcessID (threadtab (tid).queueKey);
            Spinlocks.enterCriticalSection (mailtab(server).lock);
            Spinlocks.enterCriticalSection (lock);
            if threadtab (tid).state = SENDING and then due and then
               ProcessID (threadtab (tid).queueKey) = server and then
               Endpoints.Waits_At (Endpoints.Waiter (tid), Endpoints.Endpoint (server))
            then
                cancelWait (tid);
                timeOut;
            end if;
            Spinlocks.exitCriticalSection (lock);
            Spinlocks.exitCriticalSection (mailtab(server).lock);
        elsif threadtab (tid).state = WAITINGFORREPLY and then caller /= NO_PROCESS then
            Spinlocks.enterCriticalSection (mailtab(caller).lock);
            Spinlocks.enterCriticalSection (lock);
            if threadtab (tid).state = WAITINGFORREPLY and then due then
                timeOut;
            end if;
            Spinlocks.exitCriticalSection (lock);
            Spinlocks.exitCriticalSection (mailtab(caller).lock);
        end if;
    end expireCall;

    procedure expireReceiveDeadlines (nowMs : Unsigned_64)
    is
        receiver : ProcessID;
        removed  : ThreadID;
    begin
        for tid in ThreadID range 1 .. ThreadID (Thread_Table.High_Water) loop
            if threadtab (tid).receiveDeadlineActive and then
               threadtab (tid).receiveDeadlineMs <= nowMs
            then
                receiver := threadtab (tid).receiveDeadlineReceiver;
                if receiver /= NO_PROCESS then
                    Spinlocks.enterCriticalSection (mailtab(receiver).lock);
                    Spinlocks.enterCriticalSection (lock);
                    if threadtab (tid).state = RECEIVING and then
                       threadtab (tid).receiveDeadlineActive and then
                       threadtab (tid).receiveDeadlineReceiver = receiver and then
                       threadtab (tid).receiveDeadlineMs <= nowMs
                    then
                        if threadtab (tid).waitsForIPCActivity then
                            Queues.popItem
                              (mailtab(receiver).activityQueue, tid, removed);
                        else
                            Queues.popItem
                              (mailtab(receiver).recvQueue, tid, removed);
                        end if;
                        if removed = tid then
                            threadtab (tid).receiveDeadlineActive := False;
                            ready (tid);
                        end if;
                    end if;
                    Spinlocks.exitCriticalSection (lock);
                    Spinlocks.exitCriticalSection (mailtab(receiver).lock);
                end if;
            end if;
            if threadtab (tid).callDeadlineActive and then
               threadtab (tid).callDeadlineMs <= nowMs
            then
                expireCall (tid, nowMs);
            end if;
        end loop;
    end expireReceiveDeadlines;

    ---------------------------------------------------------------------------
    -- receiveEvent
    -- Blocking receive from the unified ring buffer.
    ---------------------------------------------------------------------------
    function receiveEvent return Message  is
        mypid    : constant ProcessID := PerCPUData.getCurrentPID;
        me       : constant ThreadID := PerCPUData.getCurrentThread;
        receiver : constant ProcessID := getReceiver (mypid);
        re       : RingEntry;
        ok       : Boolean;
        ignore   : ThreadID;
    begin
        loop
            Spinlocks.enterCriticalSection (mailtab(receiver).lock);

            takeKernelNotice (receiver, re, ok);
            if not ok then
                takeIRQDoorbell (receiver, re, ok);
            end if;
            if not ok then
                dequeueRingKind (receiver, RING_EVENT, re, ok);
            end if;

            if ok then
                Spinlocks.exitCriticalSection (mailtab(receiver).lock);
                return re.msg;
            end if;

            -- No entry available, block
            threadtab (me).state := WAITINGFOREVENT;
            Queues.enqueue (mailtab(receiver).notifyQueue, me, ignore);
            Spinlocks.exitCriticalSection (mailtab(receiver).lock);

            yield;
        end loop;
    end receiveEvent;

    ---------------------------------------------------------------------------
    -- receiveEventNB
    -- Non-blocking receive from the unified ring buffer.
    ---------------------------------------------------------------------------
    procedure receiveEventNB (msg : out Message; found : out Boolean;
                              publisher : out ProcessID)
    is
        mypid    : constant ProcessID := PerCPUData.getCurrentPID;
        receiver : constant ProcessID := getReceiver (mypid);
        re       : RingEntry;
        published : Boolean := False;
    begin
        msg   := NULL_MESSAGE;
        found := False;
        publisher := NO_PROCESS;

        if mypid = NO_PROCESS then
            return;
        end if;

        Spinlocks.enterCriticalSection (mailtab(receiver).lock);

        takeKernelNotice (receiver, re, found);
        if not found then
            takeIRQDoorbell (receiver, re, found);
        end if;
        if not found then
            dequeueRingKind (receiver, RING_EVENT, re, found);
            published := found;
        end if;
        if found then
            msg := re.msg;
        end if;
        if published then
            publisher := re.publisher;
        end if;

        Spinlocks.exitCriticalSection (mailtab(receiver).lock);
    end receiveEventNB;

    ---------------------------------------------------------------------------
    -- replyWait
    -- Fused reply+receive: reply to previous sender, then check for next
    -- message immediately without yielding. In the common server pattern
    -- (next client already waiting at the endpoint), this handles the full
    -- round-trip with zero context switches.
    ---------------------------------------------------------------------------
    -- Defined with reply, below.
    -- A reply as delivered: the server's protocol flags, and as IPC flags
    -- only the ones the kernel sets for this reply (a reply claiming the
    -- kernel's was refused before anything was consumed).
    function sanitizedReply (msg : Message; kernelFlags : Capability_ABI.IPC_Flags)
      return Message is
      ((tag => (label    => msg.tag.label,
                length   => msg.tag.length,
                protocol => msg.tag.protocol,
                ipc      => kernelFlags,
                reserved => msg.tag.reserved),
        authorityTag => msg.authorityTag,
        words => msg.words));

    function completeReplyLocked
      (replyTo : ProcessID; replyThread : ThreadID;
       requestId : Unsigned_64; callSeq : Unsigned_64; given : Message;
       kernelFlags : Capability_ABI.IPC_Flags := Capability_ABI.No_IPC_Flags)
      return Unsigned_64;

    procedure replyWait (replyTo : in ProcessID; replyMsg : in Message;
                         capacity : in Capability_Transfer.Handle_Count;
                         page : in System.Address;
                         from : out ProcessID; msg : out Message;
                         count : out Capability_Transfer.Handle_Count;
                         received : out Boolean) is
        mypid    : constant ProcessID := PerCPUData.getCurrentPID;
        me       : constant ThreadID := PerCPUData.getCurrentThread;
        receiver : constant ProcessID := getReceiver (mypid);
        requestId : Unsigned_64;
        callSeq : Unsigned_64;
        replyThread : ThreadID;
        ok : Boolean;
        ignored : Unsigned_64;
        ignoreT : ThreadID;
        re : RingEntry;
        displaced : Capabilities.Capability;

        procedure receiveNext is
        begin
            receiveRequest (False, Unsigned_64'Last, capacity, page, from, msg, received, count);
        end receiveNext;
    begin
        -- Labels only the kernel gives are refused before anything is
        -- consumed: the server keeps its authority and can reply properly.
        if IPC_Labels.Is_Kernel_Reply (replyMsg.tag.label)
          or else Capability_ABI.Claims_Kernel_Flags (replyMsg.tag.ipc)
        then
            receiveNext;
            return;
        end if;
        if replyTo = NO_PROCESS or else mypid = NO_PROCESS or else
           receiver /= mypid or else replyTo = mypid
        then
            if replyTo /= NO_PROCESS then
                ignored := reply (replyTo, replyMsg);
            end if;
            receiveNext;
            return;
        end if;

        -- The same generation-checked, mailbox-locked reply as reply().
        lockMailboxes (mypid, replyTo);
        if mailtab(replyTo).closed then
            unlockMailboxes (mypid, replyTo);
            receiveNext;
            return;
        end if;
        consumeReplyAuthority (mypid, me, replyTo, replyThread, requestId, callSeq, ok);
        if not ok then
            unlockMailboxes (mypid, replyTo);
            receiveNext;
            return;
        end if;

        -- Fast path (IPC-003, docs/ipc-fastpath.md): a synchronous reply to
        -- a caller waiting on this CPU, and nothing pending for this server,
        -- so its receive would block. Wait in receive and switch to the
        -- caller in one step, instead of making this thread runnable only
        -- for it to block again.
        if requestId = NO_REQUEST_ID and then replyThread /= NO_THREAD and then
           processOf (replyThread) = replyTo and then
           Call_Sequences.Accepts
             (threadtab (replyThread).state = WAITINGFORREPLY,
              threadtab (replyThread).callSequence, callSeq) and then
           threadtab (replyThread).cpu = PerCPUData.getCPUNumber and then
           not mailtab(mypid).closed and then mailboxIdle (mypid)
        then
            -- Register the wait, as receiveRequest does before blocking.
            declareReceive (me, capacity, page);
            threadtab (me).queueKey := receiver;
            threadtab (me).receiveDeadlineMs := 0;
            threadtab (me).receiveDeadlineReceiver := receiver;
            threadtab (me).receiveDeadlineActive := False;
            Queues.enqueue (mailtab(receiver).recvQueue, me, ignoreT);
            threadtab (me).state := RECEIVING;

            Spinlocks.enterCriticalSection (lock);
            Transfer_Bundles.Mark_Answered (threadtab (replyThread).callTransfer);
            threadtab (replyThread).callAnswered := True;
            threadtab (replyThread).replyMsg := sanitizedReply (replyMsg, Capability_ABI.No_IPC_Flags);
            unlockMailboxes (mypid, replyTo);
            lendUrgency (replyThread);
            directSwitch (me, replyThread);
            Spinlocks.exitCriticalSection (lock);

            -- Woken with work, as receiveRequest after its yield. A wake
            -- that brought nothing receives again (for ever).
            Spinlocks.enterCriticalSection (mailtab(receiver).lock);
            threadtab (me).receiveDeadlineReceiver := NO_PROCESS;
            takeHandoffOrWork (me, receiver, re, received);
            if not received and then not mailtab(receiver).closed
              and then not Process_Lifetime.Closing (threadtab (me).lifetime)
            then
                endReceive (me);
                Spinlocks.exitCriticalSection (mailtab(receiver).lock);
                receiveNext;
                return;
            end if;
            installReceivedWork (me, re, received, from, msg, displaced);
            count := (if received then threadtab (me).recvCount else 0);
            endReceive (me);
            Spinlocks.exitCriticalSection (mailtab(receiver).lock);
            endReply (displaced, mypid, Reply_Displaced);
            return;
        end if;

        -- General path: complete the reply, then receive.
        Spinlocks.exitCriticalSection (mailtab(mypid).lock);
        ignored := completeReplyLocked (replyTo, replyThread, requestId, callSeq, replyMsg);
        receiveNext;
    end replyWait;

    ---------------------------------------------------------------------------
    -- The meeting (IPC revision 2, S2)
    ---------------------------------------------------------------------------
    -- The meeting refused sender's call (its handles could not go, or the
    -- receiver takes fewer): it learns why, nothing delivered. wake: the
    -- sender is blocked (the receive side refused it), so it is woken;
    -- not when it is the running caller. Caller holds the endpoint's lock
    -- (its owner's mailbox lock), not Process.lock.
    procedure refuseCall
      (sender : ThreadID; why : Unsigned_64;
       at_entry : Capability_Transfer.Handle_Count; wake : Boolean) is
    begin
        threadtab (sender).callRefusal := why;
        threadtab (sender).callRefusedAt := at_entry;
        threadtab (sender).callDeadlineActive := False;
        threadtab (sender).replyMsg := NULL_MESSAGE;
        if wake then
            Spinlocks.enterCriticalSection (lock);
            ready (sender);
            Spinlocks.exitCriticalSection (lock);
        end if;
    end refuseCall;

    -- Phase 1 of a meeting: sender's handles move or are copied into
    -- receiver's table, all or none, within what receiver's receive
    -- declared it takes (recvCapacity), under both table locks (after the
    -- endpoint's lock, which the caller holds). Nothing is queued: the
    -- handles stay in sender's table, usable, until this moment, so a
    -- capability always has a live holder. False: refused (why, at_entry:
    -- a Capability_ABI refusal word and the entry); nothing moved. Phase 2
    -- (waking, scheduling) is the caller's, after the table locks are
    -- released.
    procedure meet (sender, receiver : ThreadID; ok : out Boolean;
                    why : out Unsigned_64;
                    at_entry : out Capability_Transfer.Handle_Count) is
        spid  : constant ProcessID := processOf (sender);
        rpid  : constant ProcessID := processOf (receiver);
        count : constant Natural := threadtab (sender).callCount;
    begin
        threadtab (receiver).recvCount := 0;
        ok := True;
        why := 0;
        at_entry := 0;
        if count = 0 then
            threadtab (sender).callMet := True;
            return;
        end if;
        ok := False;
        if count > threadtab (receiver).recvCapacity
          or else count > threadtab (receiver).heldSlots
          or else threadtab (receiver).recvPage = System.Null_Address
          or else spid = rpid
        then
            why := Capability_ABI.Refusal_Word (Capability_ABI.Not_Accepted);
            return;
        end if;
        declare
            entries : Capability_Transfer.Entry_Array
              with Import, Address => threadtab (sender).callEntries;
            R : Transfer_Bundles.Reply_Page
              with Import, Address => threadtab (receiver).recvPage;
            moved : Process_Capabilities.Transfers.Direct_Result;
        begin
            lockTables (spid, rpid);
            -- Into the slots the receiver holds reserved: the meeting
            -- allocates nothing and is never refused for room.
            Process_Capabilities.Transfers.Transfer_Direct
              (proctab(spid).caps, proctab(rpid).caps, entries, count,
               R.Handles, R.Items, moved, Reserved => True);
            unlockTables (spid, rpid);
            case moved.Status is
                when Process_Capabilities.Transfers.Transferred =>
                    threadtab (receiver).heldSlots := threadtab (receiver).heldSlots - count;
                    threadtab (receiver).recvCount := count;
                    threadtab (sender).callMet := True;
                    ok := True;
                when Process_Capabilities.Transfers.Entry_Refused =>
                    why := Capability_ABI.Refusal_Word (moved.Why);
                    at_entry := moved.At_Entry;
                when Process_Capabilities.Transfers.Target_Refused =>
                    why := Capability_ABI.Refusal_Word (moved.Target_Why);
            end case;
        end;
    end meet;

    -- What a receiver takes from a caller it met: a call (reply authority
    -- follows) or a Send's one-way message, flagged when handles came.
    function metItem (sender, receiver : ThreadID) return RingEntry is
        msg : Message := threadtab (sender).sendMsg;
    begin
        msg.tag.ipc.Capability_Offered := threadtab (receiver).recvCount > 0;
        return (msg       => msg,
                sender    => processOf (sender),
                kind      => (if threadtab (sender).oneWay then RING_ONEWAY else RING_SYNC),
                requestId => NO_REQUEST_ID,
                senderThread => (if threadtab (sender).oneWay then NO_THREAD else sender),
                publisher => NO_PROCESS,
                callSequence => threadtab (sender).callSequence);
    end metItem;

    -- A Send was taken: its sender's call is over. Caller holds the
    -- endpoint's lock, not Process.lock.
    procedure sendTaken (sender : ThreadID) is
    begin
        threadtab (sender).callDeadlineActive := False;
        threadtab (sender).replyMsg :=
          (tag => (label => Unsigned_32 (Endpoint_ABI.Taken), length => 0,
                   protocol => 0, ipc => <>, reserved => 0),
           authorityTag => 0, words => (others => 0));
        Spinlocks.enterCriticalSection (lock);
        ready (sender);
        Spinlocks.exitCriticalSection (lock);
    end sendTaken;

    ---------------------------------------------------------------------------
    -- call
    --
    -- The caller meets a receiver at dest's default endpoint (IPC revision
    -- 2, S2). Two paths, each blocking at most once:
    --
    -- * a receiver already waits and nothing else is pending for dest: the
    --   meeting happens now, in this system call (IPC-003's direct
    --   hand-off: switch straight to it on this CPU);
    -- * otherwise the caller waits at the endpoint (Endpoints.Wait, fair
    --   between processes), and the receive that takes it holds the
    --   meeting.
    --
    -- Then a call waits for its reply (WAITINGFORREPLY); a Send (oneWay)
    -- is over once taken.
    ---------------------------------------------------------------------------
    function call (dest : ProcessID; msg : Message;
                   expectedGeneration : Capabilities.Generation;
                   deadlineMs : Unsigned_64;
                   oneWay : Boolean := False) return MessageTag
    is
        pid      : constant ProcessID := PerCPUData.getCurrentPID;
        me       : constant ThreadID := PerCPUData.getCurrentThread;
        receiver : ThreadID;
        ignore   : ThreadID;
        met      : Boolean;
        why      : Unsigned_64;
        refusedAt : Capability_Transfer.Handle_Count;
    begin
        if dest = NO_PROCESS or else threadOf (dest).state = INVALID then
            return NULL_TAG;
        end if;

        Spinlocks.enterCriticalSection (mailtab(dest).lock);
        if mailtab(dest).closed or else Endpoints.Ended (Endpoints.Endpoint (dest))
          or else (expectedGeneration /= 0 and then
                   expectedGeneration /= generationOf (dest))
        then
            Spinlocks.exitCriticalSection (mailtab(dest).lock);
            return NULL_TAG;
        end if;
        -- Authority was checked by the caller of call: the slot's
        -- read-write rights and current generation, which is re-checked
        -- above under the endpoint's lock.

        -- A new call: only an answer to this one is delivered
        -- (Call_Sequences). At the last sequence the thread makes no more
        -- calls: retired, never wrapped.
        if not Call_Sequences.Can_Begin (threadtab (me).callSequence) then
            Spinlocks.exitCriticalSection (mailtab(dest).lock);
            return NULL_TAG;
        end if;
        threadtab (me).sendMsg := msg;
        threadtab (me).oneWay := oneWay;
        threadtab (me).callRefusal := 0;
        threadtab (me).callRefusedAt := 0;
        threadtab (me).callMet := False;
        threadtab (me).callSequence := Call_Sequences.Next (threadtab (me).callSequence);
        threadtab (me).callTarget := dest;
        threadtab (me).callStartMs := Time.msTicks;
        -- How long the caller waits (docs/ipc-fastpath.md, "Call
        -- deadlines"); armed under this lock, before the caller blocks.
        if deadlineMs /= Unsigned_64'Last then
            threadtab (me).callDeadlineMs := deadlineMs;
            threadtab (me).callDeadlineActive := True;
        end if;

        if mailboxIdle (dest) and then not Queues.isEmpty (mailtab(dest).recvQueue) then
            -- A receiving thread on this CPU, if dest has one, so the call
            -- can be a direct switch (else the longest waiter).
            Queues.dequeuePreferring
              (mailtab(dest).recvQueue, PerCPUData.getCPUNumber, receiver);
            -- Every thread on the receive queue receives (activity waiters
            -- have their own).
            begin
                -- The meeting, now.
                meet (me, receiver, met, why, refusedAt);
                if not met then
                    refuseCall (me, why, refusedAt, wake => False);
                    Queues.enqueue (mailtab(dest).recvQueue, receiver, ignore);
                    Spinlocks.exitCriticalSection (mailtab(dest).lock);
                    return NULL_TAG;
                end if;
                threadtab (receiver).handoffItem := metItem (me, receiver);
                threadtab (receiver).handoffValid := True;
                --  Not counted on the readiness page: the receiver takes it
                --  in its own receive, never by a poll.
                if oneWay then
                    threadtab (me).callDeadlineActive := False;
                    Spinlocks.enterCriticalSection (lock);
                    Spinlocks.exitCriticalSection (mailtab(dest).lock);
                    lendUrgency (receiver);
                    readySync (receiver);
                    Spinlocks.exitCriticalSection (lock);
                    return (label => Unsigned_32 (Endpoint_ABI.Taken), length => 0,
                            protocol => 0, ipc => <>, reserved => 0);
                end if;
                threadtab (me).state := WAITINGFORREPLY;
                -- Process.lock before the endpoint's lock is released, so
                -- the receiver cannot be killed or migrate in between
                -- (lock order: mailbox, then Process.lock).
                Spinlocks.enterCriticalSection (lock);
                Spinlocks.exitCriticalSection (mailtab(dest).lock);
                lendUrgency (receiver);
                if threadtab (receiver).cpu = PerCPUData.getCPUNumber then
                    directSwitch (me, receiver);
                    Spinlocks.exitCriticalSection (lock);
                    -- Resumed: a reply delivered, or the deadline.
                    threadtab (me).callDeadlineActive := False;
                    return threadtab (me).replyMsg.tag;
                end if;
                ready (receiver);
                Spinlocks.exitCriticalSection (lock);
                yield;
                threadtab (me).callDeadlineActive := False;
                return threadtab (me).replyMsg.tag;
            end;
        end if;

        -- A deadline already here (Now, or past): the call looked once and
        -- no receiver took it, so it ends now, not at the next tick (S2
        -- review). Nothing was queued and nothing moved.
        if deadlineMs /= Unsigned_64'Last and then Time.msTicks >= deadlineMs then
            threadtab (me).callDeadlineActive := False;
            threadtab (me).replyMsg :=
              (tag => (label => IPC_Labels.REPLY_TIMEOUT, length => 0, protocol => 0,
                       ipc => <>, reserved => 0),
               authorityTag => 0, words => (others => 0));
            Spinlocks.exitCriticalSection (mailtab(dest).lock);
            return threadtab (me).replyMsg.tag;
        end if;

        -- Wait at the endpoint, behind this process's other waiting
        -- threads, served in turn with the other processes (Endpoints).
        threadtab (me).queueKey := dest;
        threadtab (me).callMark := markFor (dest, pid);
        declare
            joined : Boolean;
        begin
            -- The list-slot lock: another of this process's threads may be
            -- claiming a free list slot at another endpoint right now.
            Spinlocks.enterCriticalSection (proctab (pid).listSlotLock);
            Endpoints.Wait (Endpoints.Endpoint (dest), Endpoints.Process (pid),
                            Endpoints.Waiter (me), joined);
            Spinlocks.exitCriticalSection (proctab (pid).listSlotLock);
            -- A process has at most List_Slots threads, and each waits at
            -- one endpoint, so a free list slot is always there for this
            -- one (checked at compile time below). Unreachable.
            if not joined then
                raise ProcessException with "endpoint list slots exhausted";
            end if;
        end;
        noteQueued (dest, Readiness_Publication.Requests);
        threadtab (me).state := SENDING;
        -- One blocked receiver (which may take this call) and every
        -- activity waiter learn of it.
        wakeForUnsolicitedWork (dest, lend => True);
        Spinlocks.exitCriticalSection (mailtab(dest).lock);

        yield;

        -- A reply (or a Send taken), a refusal, or the deadline
        -- (REPLY_TIMEOUT).
        threadtab (me).callDeadlineActive := False;
        return threadtab (me).replyMsg.tag;
    end call;

    ---------------------------------------------------------------------------
    -- trySendEvent
    -- Publish an event for dest without blocking. Kept in publisher's
    -- event ring at dest, or refused (accepted False) when that ring is
    -- full: the publisher is told and keeps it.
    ---------------------------------------------------------------------------
    procedure trySendEvent (dest      : ProcessID;
                            msg       : Message;
                            publisher : ProcessID;
                            accepted  : out Boolean;
                            expectedGeneration : Capabilities.Generation := 0)
         is
    begin
        accepted := False;

        -- Validate destination
        if dest = NO_PROCESS then
            return;
        end if;

        if threadOf (dest).state = INVALID then
            return;
        end if;

        Spinlocks.enterCriticalSection (mailtab(dest).lock);

        if mailtab(dest).closed or else
           (expectedGeneration /= 0 and then
            expectedGeneration /= generationOf (dest))
        then
            Spinlocks.exitCriticalSection (mailtab(dest).lock);
            return;
        end if;

        enqueueRing (dest,
                     (msg       => msg,
                      sender    => NO_PROCESS,
                      kind      => RING_EVENT,
                      requestId => NO_REQUEST_ID,
                      senderThread => NO_THREAD,
                      publisher => publisher, callSequence => 0),
                     accepted);

        if not accepted then
            Readiness_Pages.Note_Drop (proctab(dest).readinessFrame);
        end if;

        --  receive() is the intentional mixed-lane wait primitive: it may
        --  consume events as well as requests. Wake both event-specific and
        --  mixed waiters whenever unsolicited work is published.
        -- An event publication is an input wake (Input_Wakes_Only).
        wakeForUnsolicitedWork (dest, lend => True, input => True);

        Spinlocks.exitCriticalSection (mailtab(dest).lock);
    end trySendEvent;

    ---------------------------------------------------------------------------
    -- notifyIRQ
    -- Publish a persistent, coalescing device-work doorbell. Drivers drain
    -- their authoritative controller/ring state after observing it, so one
    -- bit is sufficient regardless of how many interrupts arrived meanwhile.
    ---------------------------------------------------------------------------
    procedure notifyIRQ (dest : ProcessID)

    is
    begin
        if dest = NO_PROCESS or else threadOf (dest).state = INVALID then
            return;
        end if;

        Spinlocks.enterCriticalSection (mailtab(dest).lock);
        if mailtab(dest).closed then
            Spinlocks.exitCriticalSection (mailtab(dest).lock);
            return;
        end if;
        proctab(dest).irqNotificationPending := True;
        noteQueued (dest, Readiness_Publication.Events);

        wakeForUnsolicitedWork (dest);

        Spinlocks.exitCriticalSection (mailtab(dest).lock);
    end notifyIRQ;

    ---------------------------------------------------------------------------
    -- notifyDeviceVector
    -- notifyIRQ for a message-signaled vector: also mark which one, so a
    -- driver with several vectors (per-queue MSI-X) drains only those.
    ---------------------------------------------------------------------------
    procedure notifyDeviceVector (dest   : ProcessID;
                                  vector : Device_Vector_ABI.Device_Vector)
    is
        use Device_Vector_ABI;
    begin
        if dest = NO_PROCESS or else threadOf (dest).state = INVALID then
            return;
        end if;

        Spinlocks.enterCriticalSection (mailtab(dest).lock);
        if mailtab(dest).closed then
            Spinlocks.exitCriticalSection (mailtab(dest).lock);
            return;
        end if;
        proctab(dest).irqPendingVectors (Word_Of (vector)) :=
          proctab(dest).irqPendingVectors (Word_Of (vector)) or Mask_Of (vector);
        proctab(dest).irqNotificationPending := True;
        noteQueued (dest, Readiness_Publication.Events);

        wakeForUnsolicitedWork (dest);

        Spinlocks.exitCriticalSection (mailtab(dest).lock);
    end notifyDeviceVector;

    ---------------------------------------------------------------------------
    -- reply
    -- Dual-path reply:
    -- SYNC PATH: sender is in WAITINGFORREPLY (used send()), store reply
    --   in proctab and wake them directly.
    -- ASYNC PATH: sender used submit(), has a pending request. Look up
    --   the token, enqueue a CompletionEntry, wake sender if blocked in
    --   WAITINGFORCOMPLETION.
    ---------------------------------------------------------------------------
    -- Target mailbox remains locked from authority validation through result
    -- publication. Synchronous handoff transfers only Process.lock.
    function completeReplyLocked
      (replyTo : ProcessID; replyThread : ThreadID;
       requestId : Unsigned_64; callSeq : Unsigned_64; given : Message;
       kernelFlags : Capability_ABI.IPC_Flags := Capability_ABI.No_IPC_Flags)
      return Unsigned_64
    is
        -- The flags only the kernel sets never come from the server: a reply
        -- cannot claim a transfer it did not make.
        msg : constant Message := sanitizedReply (given, kernelFlags);
        me : constant ThreadID := PerCPUData.getCurrentThread;
        mypid : constant ProcessID := processOf (me);
        token : Unsigned_64;
        submitter : ThreadID;
        ok : Boolean;
    begin
        if requestId = NO_REQUEST_ID then
            -- Delivered only to the call it answers: a caller that timed
            -- out (or moved on to another call) refuses it.
            if replyThread = NO_THREAD or else
               processOf (replyThread) /= replyTo or else
               not Call_Sequences.Accepts
                     (threadtab (replyThread).state = WAITINGFORREPLY,
                      threadtab (replyThread).callSequence, callSeq)
            then
                Spinlocks.exitCriticalSection (mailtab(replyTo).lock);
                return 0;
            end if;
            -- A call with handles learns that it was answered, whatever
            -- the reply's label (review MC-3).
            Transfer_Bundles.Mark_Answered (threadtab (replyThread).callTransfer);
            threadtab (replyThread).callAnswered := True;
            Spinlocks.enterCriticalSection (lock);
            threadtab (replyThread).replyMsg := msg;
            lendUrgency (replyThread);
            if threadtab (replyThread).cpu = PerCPUData.getCPUNumber then
                ready (me);
                Spinlocks.exitCriticalSection (mailtab(replyTo).lock);
                directSwitch (me, replyThread);
                Spinlocks.exitCriticalSection (lock);
            else
                ready (replyThread);
                Spinlocks.exitCriticalSection (lock);
                Spinlocks.exitCriticalSection (mailtab(replyTo).lock);
            end if;
        else
            findAndRemovePending (replyTo, mypid, requestId, token, submitter, ok);
            if not ok then
                Spinlocks.exitCriticalSection (mailtab(replyTo).lock);
                return 0;
            end if;
            enqueueCompletion
              (owner => replyTo,
               item => (requestId => requestId, token => token, msg => msg,
                        from => Process_Identities.To_Word (identityOf (mypid)),
                        status => COMPLETION_OK, valid => True,
                        reserved => (others => 0)),
               thread => submitter,
               success => ok);
            if not ok then
                raise ProcessException with "Missing reserved completion slot";
            end if;
            wakeNotifyWaiters (replyTo, lend => True);
            wakeActivityWaiters (replyTo, lend => True);
            Spinlocks.exitCriticalSection (mailtab(replyTo).lock);
        end if;
        return 1;
    end completeReplyLocked;

    function reply (replyTo : ProcessID; msg : Message) return Unsigned_64 is
        mypid : constant ProcessID := PerCPUData.getCurrentPID;
        me    : constant ThreadID := PerCPUData.getCurrentThread;
        requestId : Unsigned_64;
        callSeq : Unsigned_64;
        replyThread : ThreadID;
        ok : Boolean;
    begin
        if replyTo = NO_PROCESS or else IPC_Labels.Is_Kernel_Reply (msg.tag.label)
          or else Capability_ABI.Claims_Kernel_Flags (msg.tag.ipc)
        then
            return 0;
        end if;
        lockMailboxes (mypid, replyTo);
        if mailtab(replyTo).closed then
            unlockMailboxes (mypid, replyTo);
            return 0;
        end if;
        consumeReplyAuthority (mypid, me, replyTo, replyThread, requestId, callSeq, ok);
        if not ok then
            unlockMailboxes (mypid, replyTo);
            return 0;
        end if;
        if mypid /= replyTo then
            Spinlocks.exitCriticalSection (mailtab(mypid).lock);
        end if;
        return completeReplyLocked (replyTo, replyThread, requestId, callSeq, msg);
    end reply;

    function replyCap
      (handle : Unsigned_64; msg : Message)
      return Unsigned_64
    is
        mypid : constant ProcessID := PerCPUData.getCurrentPID;
        cap : Capabilities.Capability := Capabilities.NULL_CAPABILITY;
        replyTo : ProcessID;
        lockedPID : ProcessID;
        replyThread : ThreadID;
        found : Process_Capabilities.Found;
        closed : Unsigned_64;
    begin
        if mypid = NO_PROCESS or else IPC_Labels.Is_Kernel_Reply (msg.tag.label)
          or else Capability_ABI.Claims_Kernel_Flags (msg.tag.ipc)
        then
            return 0;
        end if;
        -- A label only the kernel gives is refused above, before the reply
        -- is consumed. Otherwise consume the saved reply even when delivery
        -- will fail, or a departed caller would strand the server's handle.
        -- A handle naming anything but a reply is left alone. The owner's
        -- table lock serializes every edit of its table.
        Spinlocks.enterCriticalSection (tableLock (mypid));
        found := Process_Capabilities.Find_Any (proctab(mypid).caps, handle);
        if found.OK and then found.Cap.capType = Capabilities.CAP_REPLY then
            Process_Capabilities.Close (proctab(mypid).caps, handle, cap, closed);
        end if;
        Spinlocks.exitCriticalSection (tableLock (mypid));
        if cap.capType /= Capabilities.CAP_REPLY then return 0; end if;
        replyTargetOf (cap, lockedPID, replyThread);
        if lockedPID = NO_PROCESS then return 0; end if;
        Spinlocks.enterCriticalSection (mailtab(lockedPID).lock);
        -- Recheck under the target's mailbox lock: teardown closes it
        -- before either generation can advance.
        replyTargetOf (cap, replyTo, replyThread);
        if replyTo /= lockedPID or else mailtab(lockedPID).closed then
            Spinlocks.exitCriticalSection (mailtab(lockedPID).lock);
            return 0;
        end if;
        return completeReplyLocked
          (replyTo, replyThread, cap.object.param, cap.authorityTag, msg);
    end replyCap;

    -- requester still has the asynchronous request requestId outstanding
    -- (its pending entry, which completeReplyLocked takes). Caller holds
    -- the requester's mailbox lock, which every edit of the entries holds.
    function hasPending (requester : ProcessID; requestId : Unsigned_64) return Boolean is
    begin
        for i in 0 .. proctab(requester).numPending - 1 loop
            if proctab(requester).pendingRequests(i).requestId = requestId then
                return True;
            end if;
        end loop;
        return False;
    end hasPending;

    -- Whether a reply to requester with this authority would be delivered,
    -- and the call page of the synchronous call it answers (Null for an
    -- asynchronous request). current: the caller still waits for exactly
    -- that call, or the asynchronous request is still pending (review
    -- HC-1: decided here, before any handle moves). Caller holds the
    -- requester's mailbox lock and keeps it until completeReplyLocked, so
    -- the decision stands: completeReplyLocked checks the same thing.
    procedure callPageOf
      (reply     : Capabilities.Capability;
       requester : ProcessID;
       target    : ThreadID;
       page      : out System.Address;
       current   : out Boolean) is
    begin
        page := System.Null_Address;
        if reply.object.param = NO_REQUEST_ID then
            current := target /= NO_THREAD and then Call_Sequences.Accepts
              (threadtab (target).state = WAITINGFORREPLY,
               threadtab (target).callSequence, reply.authorityTag);
            if current then
                page := threadtab (target).callTransfer;
            end if;
        else
            current := hasPending (requester, reply.object.param);
        end if;
    end callPageOf;

    -- How many handles a reply may carry to a call with this page: its
    -- Reply_Capacity, else one (the authorityTag word).
    function replyCapacityOf (page : System.Address) return Capability_Transfer.Handle_Count is
    begin
        if page = System.Null_Address then
            return 1;
        end if;
        declare
            P : Transfer_Bundles.Call_Page with Import, Address => page;
        begin
            return P.Reply_Capacity;
        end;
    end replyCapacityOf;

    -- A reply's handles moved or copied into replyTo's table, the moves
    -- out of the replier's (both mailbox locks and both table locks held,
    -- the reply's delivery already decided), working in scratch (a Transfer_Bundles.Reply_Page):
    -- its Handles are the handles in replyTo's table, also recorded in the
    -- caller's call page.
    procedure transferReply
      (mypid, replyTo : ProcessID;
       target         : ThreadID;
       page           : System.Address;
       scratch        : System.Address;
       entries        : Capability_Transfer.Entry_Array;
       count          : Capability_Transfer.Handle_Count;
       moved          : out Process_Capabilities.Transfers.Direct_Result)
    is
        use type Process_Capabilities.Transfers.Direct_Status;
        S : Transfer_Bundles.Reply_Page with Import, Address => scratch;
        -- A call that declared a reply capacity (it has a call page) holds
        -- that many slots reserved (holdSlots): the reply goes into them.
        reserved : constant Boolean :=
          page /= System.Null_Address and then target /= NO_THREAD
          and then count <= threadtab (target).heldSlots;
    begin
        Process_Capabilities.Transfers.Transfer_Direct
          (proctab(mypid).caps, proctab(replyTo).caps, entries, count, S.Handles,
           S.Items, moved, Reserved => reserved);
        if reserved and then moved.Status = Process_Capabilities.Transfers.Transferred then
            threadtab (target).heldSlots := threadtab (target).heldSlots - count;
        end if;
        if moved.Status = Process_Capabilities.Transfers.Transferred
          and then page /= System.Null_Address
        then
            declare
                P : Transfer_Bundles.Call_Page with Import, Address => page;
            begin
                P.Handles := S.Handles;
                P.Reply_Count := count;
            end;
        end if;
    end transferReply;

    -- The flags and tag a reply carrying handles is delivered with.
    procedure stampReply
      (moved   : Process_Capabilities.Transfers.Direct_Result;
       first   : Unsigned_64;
       stamped : in out Message;
       flags   : out Capability_ABI.IPC_Flags)
    is
        use type Process_Capabilities.Transfers.Direct_Status;
    begin
        if moved.Status = Process_Capabilities.Transfers.Transferred then
            flags := (Capability_Transferred => True, others => False);
            stamped.authorityTag := first;
        else
            flags := (Capability_Refused => True, others => False);
            stamped.authorityTag := Capability_ABI.Refusal_Word
              (if moved.Status = Process_Capabilities.Transfers.Target_Refused
               then moved.Target_Why else Capability_ABI.Not_Permitted);
        end if;
    end stampReply;

    function replyWithHandlesIn
        (replyTo   : ProcessID;
         msg       : Message;
         entries   : Capability_Transfer.Entry_Array;
         count     : Capability_Transfer.Handle_Count;
         scratch   : System.Address;
         refusedAt : out Capability_Transfer.Handle_Count) return Unsigned_64
    is
        S : Transfer_Bundles.Reply_Page with Import, Address => scratch;
        use type Process_Capabilities.Transfers.Direct_Status;
        mypid : constant ProcessID := PerCPUData.getCurrentPID;
        me    : constant ThreadID := PerCPUData.getCurrentThread;
        targetPID   : ProcessID;
        targetTID   : ThreadID;
        admitted    : Capability_Install.Admission;
        page        : System.Address;
        current     : Boolean;
        moved       : Process_Capabilities.Transfers.Direct_Result;
        requestId   : Unsigned_64;
        callSeq     : Unsigned_64;
        replyThread : ThreadID;
        ok          : Boolean;
        delivered   : Unsigned_64;
        flags       : Capability_ABI.IPC_Flags;
        stamped     : Message := msg;
        authority   : Capabilities.Capability;
    begin
        refusedAt := 0;
        if replyTo = NO_PROCESS or else mypid = NO_PROCESS or else replyTo = mypid
          or else IPC_Labels.Is_Kernel_Reply (msg.tag.label)
          or else Capability_ABI.Claims_Kernel_Flags (msg.tag.ipc)
          or else count = 0
        then
            return Capability_ABI.Refusal_Word (Capability_ABI.Invalid_Argument);
        end if;
        lockMailboxes (mypid, replyTo);
        if mailtab(replyTo).closed then
            unlockMailboxes (mypid, replyTo);
            return Capability_ABI.Refusal_Word (Capability_ABI.Target_Gone);
        end if;
        -- The current reply authority must answer replyTo, must have been
        -- asked for handles, and its caller must take this many; otherwise
        -- nothing is consumed and the server can still reply without them.
        replyTargetOf (threadtab (me).replyCap, targetPID, targetTID);
        if targetPID /= replyTo then
            unlockMailboxes (mypid, replyTo);
            return Capability_ABI.Refusal_Word (Capability_ABI.Not_Permitted);
        end if;
        admitted := Capability_Install.Reply_Admits (threadtab (me).replyCap);
        if not admitted.Admitted then
            unlockMailboxes (mypid, replyTo);
            return Capability_ABI.Refusal_Word (admitted.Why);
        end if;
        -- Delivery decided before anything moves (review HC-1): the caller
        -- waits for this call, or the request is pending. Both locks stay
        -- held until the handles have moved, and replyTo's until the reply
        -- is published, so it stands.
        callPageOf (threadtab (me).replyCap, replyTo, targetTID, page, current);
        if not current then
            unlockMailboxes (mypid, replyTo);
            return Capability_ABI.Refusal_Word (Capability_ABI.Target_Gone);
        end if;
        if count > replyCapacityOf (page) then
            unlockMailboxes (mypid, replyTo);
            return Capability_ABI.Refusal_Word (Capability_ABI.Not_Accepted);
        end if;
        -- The authority is consumed first and put back if an entry is
        -- refused, so nothing after the move can fail.
        authority := threadtab (me).replyCap;
        consumeReplyAuthority (mypid, me, replyTo, replyThread, requestId, callSeq, ok);
        if not ok then
            unlockMailboxes (mypid, replyTo);
            return Capability_ABI.Refusal_Word (Capability_ABI.Not_Permitted);
        end if;
        lockTables (mypid, replyTo);
        transferReply (mypid, replyTo, targetTID, page, scratch, entries, count, moved);
        unlockTables (mypid, replyTo);
        if moved.Status = Process_Capabilities.Transfers.Entry_Refused then
            -- An entry may not be sent (or is bound to this process): the
            -- server keeps its reply authority and every handle.
            threadtab (me).replyCap := authority;
            refusedAt := moved.At_Entry;
            unlockMailboxes (mypid, replyTo);
            return Capability_ABI.Refusal_Word (moved.Why);
        end if;
        -- Transferred: the requester learns the handles; its table refused:
        -- the reply still arrives, saying why.
        stampReply (moved, Process_Capabilities.Tables.To_Word (S.Handles (1)), stamped, flags);
        if mypid /= replyTo then
            Spinlocks.exitCriticalSection (mailtab(mypid).lock);
        end if;
        delivered := completeReplyLocked
          (replyTo, replyThread, requestId, callSeq, stamped, flags);
        if delivered = 0 then
            -- Unreachable: completeReplyLocked checks what callPageOf
            -- decided, under the lock held since.
            raise ProcessException with "reply with handles not delivered after it was decided";
        end if;
        return stamped.authorityTag;
    end replyWithHandlesIn;

    function replySavedWithHandlesIn
        (handle    : Unsigned_64;
         msg       : Message;
         entries   : Capability_Transfer.Entry_Array;
         count     : Capability_Transfer.Handle_Count;
         scratch   : System.Address;
         refusedAt : out Capability_Transfer.Handle_Count) return Unsigned_64
    is
        S : Transfer_Bundles.Reply_Page with Import, Address => scratch;
        use type Capabilities.Capability;
        use type Process_Capabilities.Transfers.Direct_Status;
        mypid : constant ProcessID := PerCPUData.getCurrentPID;
        found       : Process_Capabilities.Found;
        admitted    : Capability_Install.Admission;
        reply       : Capabilities.Capability;
        replyTo     : ProcessID;
        lockedPID   : ProcessID;
        replyThread : ThreadID;
        page        : System.Address;
        current     : Boolean;
        moved       : Process_Capabilities.Transfers.Direct_Result;
        closed      : Unsigned_64;
        delivered   : Unsigned_64;
        flags       : Capability_ABI.IPC_Flags;
        stamped     : Message := msg;
        removed     : Capabilities.Capability;
    begin
        refusedAt := 0;
        if mypid = NO_PROCESS or else IPC_Labels.Is_Kernel_Reply (msg.tag.label)
          or else Capability_ABI.Claims_Kernel_Flags (msg.tag.ipc)
          or else count = 0
        then
            return Capability_ABI.Refusal_Word (Capability_ABI.Invalid_Argument);
        end if;
        -- The saved reply must accept handles; otherwise nothing is
        -- consumed (answer it normally).
        Spinlocks.enterCriticalSection (tableLock (mypid));
        found := Process_Capabilities.Find_Any (proctab(mypid).caps, handle);
        if not found.OK or else found.Cap.capType /= Capabilities.CAP_REPLY then
            Spinlocks.exitCriticalSection (tableLock (mypid));
            return Capability_ABI.Refusal_Word
              (if found.OK then Capability_ABI.Wrong_Kind else found.Why);
        end if;
        reply := found.Cap;
        admitted := Capability_Install.Reply_Admits (reply);
        Spinlocks.exitCriticalSection (tableLock (mypid));
        if not admitted.Admitted then
            return Capability_ABI.Refusal_Word (admitted.Why);
        end if;
        replyTargetOf (reply, lockedPID, replyThread);
        if lockedPID = NO_PROCESS or else lockedPID = mypid then
            return Capability_ABI.Refusal_Word (Capability_ABI.Target_Gone);
        end if;
        lockMailboxes (mypid, lockedPID);
        -- The saved reply (in this table) and both tables stay locked from
        -- the check to the move and the reply's consumption.
        lockTables (mypid, lockedPID);
        -- Both tables are stable now: the saved reply must still be there
        -- (a sibling may have answered or closed it) and answer lockedPID.
        found := Process_Capabilities.Find_Any (proctab(mypid).caps, handle);
        replyTargetOf (reply, replyTo, replyThread);
        if not found.OK or else found.Cap /= reply then
            unlockTables (mypid, lockedPID);
            unlockMailboxes (mypid, lockedPID);
            return Capability_ABI.Refusal_Word
              (if found.OK then Capability_ABI.Wrong_Kind else found.Why);
        end if;
        if replyTo /= lockedPID or else mailtab(lockedPID).closed then
            unlockTables (mypid, lockedPID);
            unlockMailboxes (mypid, lockedPID);
            return Capability_ABI.Refusal_Word (Capability_ABI.Target_Gone);
        end if;
        -- Delivery decided before anything moves (review HC-1), as above.
        callPageOf (reply, replyTo, replyThread, page, current);
        if not current then
            unlockTables (mypid, lockedPID);
            unlockMailboxes (mypid, lockedPID);
            return Capability_ABI.Refusal_Word (Capability_ABI.Target_Gone);
        end if;
        if count > replyCapacityOf (page) then
            unlockTables (mypid, lockedPID);
            unlockMailboxes (mypid, lockedPID);
            return Capability_ABI.Refusal_Word (Capability_ABI.Not_Accepted);
        end if;
        transferReply (mypid, replyTo, replyThread, page, scratch, entries, count, moved);
        if moved.Status = Process_Capabilities.Transfers.Entry_Refused then
            refusedAt := moved.At_Entry;
            unlockTables (mypid, lockedPID);
            unlockMailboxes (mypid, lockedPID);
            return Capability_ABI.Refusal_Word (moved.Why);
        end if;
        -- The saved reply is consumed with this answer.
        Process_Capabilities.Close (proctab(mypid).caps, handle, removed, closed);
        unlockTables (mypid, lockedPID);
        Spinlocks.exitCriticalSection (mailtab(mypid).lock);
        stampReply (moved, Process_Capabilities.Tables.To_Word (S.Handles (1)), stamped, flags);
        delivered := completeReplyLocked
          (replyTo, replyThread, reply.object.param, reply.authorityTag, stamped, flags);
        if delivered = 0 then
            -- Unreachable: decided by callPageOf under the lock held since.
            raise ProcessException with "saved reply with handles not delivered after it was decided";
        end if;
        return stamped.authorityTag;
    end replySavedWithHandlesIn;

    -- The public forms: the same, in a reply page charged to the caller.
    function replyWithHandles
        (replyTo   : ProcessID;
         msg       : Message;
         entries   : Capability_Transfer.Entry_Array;
         count     : Capability_Transfer.Handle_Count;
         refusedAt : out Capability_Transfer.Handle_Count) return Unsigned_64
    is
        mypid   : constant ProcessID := PerCPUData.getCurrentPID;
        scratch : System.Address;
        result  : Unsigned_64;
    begin
        refusedAt := 0;
        if mypid = NO_PROCESS then
            return Capability_ABI.Refusal_Word (Capability_ABI.Invalid_Argument);
        end if;
        Transfer_Bundles.Allocate (proctab(mypid).memoryAccount, scratch);
        if scratch = System.Null_Address then
            return Capability_ABI.Refusal_Word (Capability_ABI.Out_Of_Memory);
        end if;
        result := replyWithHandlesIn (replyTo, msg, entries, count, scratch, refusedAt);
        Transfer_Bundles.Release (scratch);
        return result;
    end replyWithHandles;

    function replySavedWithHandles
        (handle    : Unsigned_64;
         msg       : Message;
         entries   : Capability_Transfer.Entry_Array;
         count     : Capability_Transfer.Handle_Count;
         refusedAt : out Capability_Transfer.Handle_Count) return Unsigned_64
    is
        mypid   : constant ProcessID := PerCPUData.getCurrentPID;
        scratch : System.Address;
        result  : Unsigned_64;
    begin
        refusedAt := 0;
        if mypid = NO_PROCESS then
            return Capability_ABI.Refusal_Word (Capability_ABI.Invalid_Argument);
        end if;
        Transfer_Bundles.Allocate (proctab(mypid).memoryAccount, scratch);
        if scratch = System.Null_Address then
            return Capability_ABI.Refusal_Word (Capability_ABI.Out_Of_Memory);
        end if;
        result := replySavedWithHandlesIn (handle, msg, entries, count, scratch, refusedAt);
        Transfer_Bundles.Release (scratch);
        return result;
    end replySavedWithHandles;

    ---------------------------------------------------------------------------
    -- submit
    -- Non-blocking async send. Delivers message to dest's mailbox and
    -- returns immediately.  When token /= NO_COMPLETION_TOKEN, allocates a
    -- kernel request ID and records (dest, requestId, token) in caller's
    -- pending array so that a later reply() can enqueue a CompletionEntry.
    -- Fire-and-forget senders pass
    -- NO_COMPLETION_TOKEN to avoid leaking pending slots.
    ---------------------------------------------------------------------------
    -- Async publication updates two owners. Always acquire distinct mailboxes
    -- in ascending PID order, then Process.lock if a wakeup is needed.
    procedure lockMailboxes (A, B : ProcessID) is
    begin
        Spinlocks.enterCriticalSection (mailtab(ProcessID'Min (A, B)).lock);
        if A /= B then
            Spinlocks.enterCriticalSection (mailtab(ProcessID'Max (A, B)).lock);
        end if;
    end lockMailboxes;

    procedure unlockMailboxes (A, B : ProcessID) is
    begin
        if A /= B then
            Spinlocks.exitCriticalSection (mailtab(ProcessID'Max (A, B)).lock);
        end if;
        Spinlocks.exitCriticalSection (mailtab(ProcessID'Min (A, B)).lock);
    end unlockMailboxes;

    -- Two capability tables, ascending (after any mailbox lock, before
    -- Process.lock: process.ads, tableLock).
    procedure lockTables (A, B : ProcessID) is
    begin
        Spinlocks.enterCriticalSection (tableLock (ProcessID'Min (A, B)));
        if A /= B then
            Spinlocks.enterCriticalSection (tableLock (ProcessID'Max (A, B)));
        end if;
    end lockTables;

    procedure unlockTables (A, B : ProcessID) is
    begin
        if A /= B then
            Spinlocks.exitCriticalSection (tableLock (ProcessID'Max (A, B)));
        end if;
        Spinlocks.exitCriticalSection (tableLock (ProcessID'Min (A, B)));
    end unlockTables;

    --  Body-local: only capSubmit may enqueue a resolved endpoint request.
    function submitResolvedEndpoint (dest  : ProcessID;
                     msg   : Message;
                     token : Unsigned_64;
                     expectedGeneration : Capabilities.Generation) return Boolean

    is
        pid      : constant ProcessID := PerCPUData.getCurrentPID;
        ok       : Boolean;
        wantCompletion : constant Boolean :=
            (token /= NO_COMPLETION_TOKEN);
        entryKind : constant RingEntryKind :=
            (if token = NO_COMPLETION_TOKEN
             then RING_ONEWAY
             else RING_ASYNC_REQUEST);
        requestId : Unsigned_64 := NO_REQUEST_ID;
    begin
        -- Validate destination
        if dest = NO_PROCESS then
            return False;
        end if;

        if threadOf (dest).state = INVALID then
            return False;
        end if;

        lockMailboxes (pid, dest);
        if mailtab(pid).closed or else mailtab(dest).closed or else
           expectedGeneration /= generationOf (dest)
        then
            unlockMailboxes (pid, dest);
            return False;
        end if;

        -- Reserve a completion slot together with every pending request.
        -- This guarantees replies and target-death completions cannot overflow.
        -- Check we have room for another pending request
        if wantCompletion and then
           (proctab(pid).numPending >= MAX_PENDING_ASYNC or else
            proctab(pid).numPending + completionTab(pid).count >=
              COMPLETION_QUEUE_SIZE or else
            not ensureCompletionSlots (pid))
        then
            unlockMailboxes (pid, dest);
            return False;
        end if;

        if wantCompletion then
            declare
                allocation : constant IPC_Request_Ids.Allocation :=
                  IPC_Request_Ids.Next (proctab(pid).requestSequence);
            begin
                if not allocation.Available then
                    unlockMailboxes (pid, dest);
                    return False;
                end if;
                requestId := allocation.Id;
                -- Commit under the caller's mailbox lock, together with
                -- pending/completion reservation and publication. A failed
                -- enqueue may burn an ID but must never permit its reuse.
                proctab(pid).requestSequence :=
                  IPC_Request_Ids.Sequence (allocation.Id);
            end;
        end if;

        -- Enqueue in unified ring
        enqueueRing (dest,
                     (msg       => msg,
                      sender    => pid,
                      kind      => entryKind,
                      requestId => requestId,
                      senderThread => NO_THREAD, publisher => NO_PROCESS, callSequence => 0),
                     ok);

        if not ok then
            unlockMailboxes (pid, dest);
            return False;
        end if;

        -- Record pending request only when a completion is expected
        if wantCompletion then
            proctab(pid).pendingRequests(proctab(pid).numPending) :=
                (dest      => dest,
                 requestId => requestId,
                 token     => token,
                 thread    => PerCPUData.getCurrentThread);
            proctab(pid).numPending := proctab(pid).numPending + 1;
        end if;

        -- Wake a receiver if one is waiting: a thread that receives, not
        -- an activity waiter queued ahead of it (S2 review 6; this submit
        -- path took the queue's head, so the receiver could sleep on).
        if not Queues.isEmpty (mailtab(dest).recvQueue)
          or else not Queues.isEmpty (mailtab(dest).activityQueue)
        then
            wakeForUnsolicitedWork (dest);
        elsif threadOf (dest).state = SLEEPING then
            declare
                woken : Boolean;
            begin
                Queues.wakeFromSleep (mainThreadOf (dest), woken);
            end;
        end if;

        unlockMailboxes (pid, dest);

        -- Do NOT block — caller keeps running
        return True;
    end submitResolvedEndpoint;

    ---------------------------------------------------------------------------
    -- waitCompletion
    -- Block until at least minWait completions are available, then drain
    -- up to maxEntries.
    ---------------------------------------------------------------------------
    procedure waitCompletion (destination : in  Unsigned_64;
                              maxEntries  : in  Natural;
                              minWait     : in  Natural;
                              numReturned : out Natural;
                              ok          : out Boolean)
    is
        mypid    : constant ProcessID := PerCPUData.getCurrentPID;
        me       : constant ThreadID := PerCPUData.getCurrentThread;
        receiver : constant ProcessID := getReceiver (mypid);
        Entry_Bytes : constant Storage_Count :=
          CompletionEntry'Max_Size_In_Storage_Elements;
        drained  : Natural := 0;
        item     : aliased CompletionEntry;
        taken    : Boolean;
        copied   : Boolean;
        effectiveMax : Natural;
        effectiveMin : Natural;
        ignore       : ThreadID;
    begin
        numReturned := 0;
        ok := False;
        effectiveMax := Natural'Min (maxEntries, COMPLETION_QUEUE_SIZE);
        effectiveMin := Natural'Min (minWait, effectiveMax);
        if mypid = NO_PROCESS or else effectiveMax = 0 or else
           not User_Memory.Writable_Range
             (mypid, destination, Entry_Bytes * Storage_Count (effectiveMax))
        then
            return;
        end if;
        ok := True;

        loop
            Spinlocks.enterCriticalSection (mailtab(receiver).lock);

            if completionsFor (receiver, me) >= effectiveMin then
                -- Each entry through the checked copier; the range was
                -- writable when checked (a thread unmapping its own buffer
                -- meanwhile loses what it asked for).
                while drained < effectiveMax loop
                    dequeueCompletion (receiver, me, item, taken);
                    exit when not taken;
                    User_Memory.Copy_To_User
                      (mypid, destination + Unsigned_64 (Entry_Bytes) * Unsigned_64 (drained),
                       item'Address, Entry_Bytes, copied);
                    exit when not copied;
                    drained := drained + 1;
                end loop;

                Spinlocks.exitCriticalSection (mailtab(receiver).lock);
                numReturned := drained;
                return;
            end if;

            -- Not enough completions yet: block.
            threadtab (me).state := WAITINGFORCOMPLETION;
            Queues.enqueue (mailtab(receiver).notifyQueue, me, ignore);
            Spinlocks.exitCriticalSection (mailtab(receiver).lock);

            yield;

            -- Woken by reply() enqueuing a completion. Loop back to check.
        end loop;
    end waitCompletion;

    ---------------------------------------------------------------------------
    -- pollCompletion
    -- Non-blocking single completion check.
    ---------------------------------------------------------------------------
    procedure pollCompletion (result : out CompletionEntry;
                              found  : out Boolean)

    is
        mypid    : constant ProcessID := PerCPUData.getCurrentPID;
        receiver : constant ProcessID := getReceiver (mypid);
    begin
        result := NULL_COMPLETION;
        found  := False;

        if mypid = NO_PROCESS then
            return;
        end if;

        Spinlocks.enterCriticalSection (mailtab(receiver).lock);

        dequeueCompletion (receiver, PerCPUData.getCurrentThread, result, found);

        Spinlocks.exitCriticalSection (mailtab(receiver).lock);
    end pollCompletion;

    ---------------------------------------------------------------------------
    -- Shared Memory Grant Operations
    ---------------------------------------------------------------------------

    package Grant_Loans is new Memory_Grants.Loans;

    -- Kernel notices (docs/ipc-delivery.md, "Events are state on kernel
    -- objects"). A grant's end is kept on its record for each party until
    -- that party reads it; exit and fault reports are kept in
    -- Kernel_Reports. Nothing is queued, so nothing is dropped: the
    -- process is only told to look (kernelNoticePending).
    Grant_Event_Words : constant := 3;

    -- Per-process grant state is Process.Grant_State (grantsOf).
    -- Processes to ring once grantLock is free, linked through
    -- Grant_State.wakeNext (each at most once: wakeQueued). Under grantLock.
    noticeWakeHead      : ProcessID := NO_PROCESS;
    -- Whether that list has any member: most grant operations leave no
    -- notice, so ringGrantNotices skips grantLock when this is False.
    noticeWakesPending  : Boolean := False with Volatile;

    -- Grant lives whose shared-futex waiters are still to be woken as
    -- Revoked (IPC-010): queued under grantLock when a life ends
    -- (endLifeLocked), swept by ringGrantNotices once grantLock is free
    -- (the sweep takes a futex bucket lock, which is taken before
    -- grantLock, never under it). A full queue sweeps every bucket for
    -- dead lives instead (futexSweepAll), so no end is lost.
    Futex_End_Capacity : constant := 256;
    type Futex_End_Index is mod Futex_End_Capacity;
    type Futex_End is record
        slot       : Unsigned_32 := 0;
        generation : Unsigned_32 := 0;
    end record;
    futexEnds      : array (Futex_End_Index) of Futex_End;
    futexEndHead   : Futex_End_Index := 0;
    futexEndCount  : Natural range 0 .. Futex_End_Capacity := 0;
    futexSweepAll  : Boolean := False;
    futexEndsPending : Boolean := False with Volatile;

    procedure queueFutexEnd (slot : Memory_Grants.Global_Slot;
                             generation : Memory_Grants.Grant_Generation) is
    begin
        if futexEndCount = Futex_End_Capacity then
            futexSweepAll := True;
        else
            futexEnds (futexEndHead + Futex_End_Index (futexEndCount)) :=
              (slot => Unsigned_32 (slot), generation => Unsigned_32 (generation));
            futexEndCount := futexEndCount + 1;
        end if;
        futexEndsPending := True;
    end queueFutexEnd;

    -- Wake the waiters of every ended life queued so far. Caller holds no
    -- grantLock (nor a futex bucket lock).
    procedure sweepFutexEnds is
        item : Futex_End;
        found, all_lives : Boolean;
    begin
        if not futexEndsPending then
            return;
        end if;
        loop
            Spinlocks.enterCriticalSection (grantLock);
            found := futexEndCount > 0;
            if found then
                item := futexEnds (futexEndHead);
                futexEndHead := futexEndHead + 1;
                futexEndCount := futexEndCount - 1;
            end if;
            all_lives := not found and then futexSweepAll;
            if all_lives then
                futexSweepAll := False;
            end if;
            if not found then
                futexEndsPending := False;
            end if;
            Spinlocks.exitCriticalSection (grantLock);
            if found then
                Futex.endSharedLife (item.slot, item.generation);
            elsif all_lives then
                Futex.endDeadSharedLives;
            else
                exit;
            end if;
        end loop;
    end sweepFutexEnds;

    -- Every process's control messages (proctab(pid).controls). A leaf.
    controlLock : Spinlocks.spinlock;
    -- EVENT_CONTROL: the kind, the sender's identity.
    Control_Words : constant := 2;

    -- Tell dest to look for notices. Caller holds no grant or report lock
    -- (the mailbox lock is taken here) and not Process.lock. counted: the
    -- notice was already counted on dest's readiness page when it was
    -- posted (grant notices, one count each); otherwise this ring counts
    -- the one notice it announces (a report, a control).
    procedure ringNoticeDoorbell (dest : ProcessID; counted : Boolean := False) is
    begin
        if dest = NO_PROCESS then
            return;
        end if;
        Spinlocks.enterCriticalSection (mailtab(dest).lock);
        if not mailtab(dest).closed then
            proctab(dest).kernelNoticePending := True;
            if not counted then
                noteQueued (dest, Readiness_Publication.Events);
            end if;
            wakeForUnsolicitedWork (dest);
        end if;
        Spinlocks.exitCriticalSection (mailtab(dest).lock);
    end ringNoticeDoorbell;

    -- A grant notice was posted for pid (under grantLock): one count on its
    -- readiness page per notice, so every notice it can take is counted
    -- before it can be taken (the readiness page's events are then never
    -- fewer than the entries; KERN-013, IPC-010).
    procedure countGrantNotice (pid : ProcessID) is
    begin
        if pid /= NO_PROCESS then
            Readiness_Pages.Note (proctab(pid).readinessFrame, Readiness_Publication.Events);
        end if;
    end countGrantNotice;

    -- Put pid on the list to ring once grantLock is free. Caller holds
    -- grantLock. open/closeNotices leave a queued entry in place: a doorbell
    -- on a closed mailbox does nothing, and one on a new life makes it look
    -- and find nothing (takeKernelNotice).
    procedure queueNoticeWake (pid : ProcessID) is
    begin
        if not grantsOf (pid).wakeQueued then
            grantsOf (pid).wakeQueued := True;
            grantsOf (pid).wakeNext := noticeWakeHead;
            noticeWakeHead := pid;
        end if;
        noticeWakesPending := True;
    end queueNoticeWake;

    -- Ring every process grant work left a notice for. Caller does not
    -- hold grantLock.
    procedure ringGrantNotices is
        dest : ProcessID := NO_PROCESS;
    begin
        -- Ended lives first: their futex waiters learn of the end (Revoked)
        -- no later than the grant-end notice.
        sweepFutexEnds;
        -- Set under grantLock before it is released; this thread released
        -- it after its own grant work, so its notices are visible here.
        if not noticeWakesPending then
            return;
        end if;
        loop
            Spinlocks.enterCriticalSection (grantLock);
            dest := noticeWakeHead;
            if dest /= NO_PROCESS then
                noticeWakeHead := grantsOf (dest).wakeNext;
                grantsOf (dest).wakeNext := NO_PROCESS;
                grantsOf (dest).wakeQueued := False;
            end if;
            if noticeWakeHead = NO_PROCESS then
                noticeWakesPending := False;
            end if;
            Spinlocks.exitCriticalSection (grantLock);
            exit when dest = NO_PROCESS;
            ringNoticeDoorbell (dest, counted => True);
        end loop;
    end ringGrantNotices;

    use type Grant_Loans.Parent_Phase;
    use type Grant_Loans.Loan_Phase;
    use type Grant_Loans.Reservation_Result;
    -- Only grantLock accesses these tables. Keep scope state off kernel stacks
    -- and reset it only when the associated grant identity is invalidated.
    Empty_Forwarding_Scope : Grant_Loans.State; -- never mutated
    -- Allocate forwarding metadata only for admitted delegation. Page blocks
    -- remain at stable kernel addresses for the kernel lifetime; invalidation
    -- resets only the retired identity's scope, never a live neighbour.
    Scopes_Per_Block : constant Positive :=
      4096 / (Grant_Loans.State'Object_Size / System.Storage_Unit);
    function allocateGrantMetadataBlock
      (Bytes, Alignment : System.Storage_Elements.Storage_Count)
       return System.Address
    is
        address : System.Address;
    begin
        if Bytes > 4096 or else Alignment > 4096 then
            return System.Null_Address;
        end if;
        BuddyAllocator.alloc (0, address);
        return address;
    end allocateGrantMetadataBlock;

    -- As many records as fit the one page a block gets.
    Grants_Per_Block : constant Positive :=
      4096 / (Grant'Object_Size / System.Storage_Unit);
    package Grant_Storage is new Retained_Record_Blocks
      (Grant, Memory_Grants.Global_Slot'Last, Grants_Per_Block, allocateGrantMetadataBlock);
    subtype Grant_Pointer is Grant_Storage.Element_Access;
    use type Grant_Pointer;
    use type Memory_Grants.Global_Slot;

    -- One table of grants for the whole system (KERN-003 step 2,
    -- docs/process-objects.md), indexed by global slot; slot 0 names none.
    -- Records outlive process-table pages: a grant awaiting its final
    -- reader survives its owner's record. All under grantLock.
    Grants : Grant_Storage.Store;
    -- Free slots (retired, reusable), linked through ownerNext; slots
    -- never used yet start at Next_Fresh (No_Slot once all were used).
    Free_Head  : Memory_Grants.Global_Slot := Memory_Grants.No_Slot;
    Next_Fresh : Memory_Grants.Global_Slot := Memory_Grants.Grant_Slot'First;
    -- Each process's owned grants (live, or retired with an unread notice)
    -- and received grants (live), and how many.
    -- Take the windows of grantee's for a grant of pages pages about to be
    -- mapped there: one window, or a run of consecutive windows.
    procedure takeWindow (grantee : ProcessID; g : in out Grant;
                          pages : Memory_Grants.Page_Count; taken : out Boolean) is
        window : Grant_Windows.Window;
        count : constant Grant_Windows.Run_Length := Memory_Grants.Windows_For (pages);
    begin
        if count = 1 then
            Grant_Windows.Allocate (grantsOf (grantee).windows, window, taken);
        else
            Grant_Windows.Allocate_Run (grantsOf (grantee).windows, count, window, taken);
        end if;
        if taken then
            g.granteeWindow := window;
            g.windowCount := count;
            g.windowHeld := True;
            g.granteeAddr := To_Address (Integer_Address
              (Memory_Grants.Window_Address (window)));
        end if;
    end takeWindow;

    -- Give back g's windows. Only once its pages are unmapped and every CPU
    -- has flushed them (unmapGrantPages): the next grant mapped there must
    -- not be reachable through a stale translation.
    procedure releaseWindow (g : in out Grant) is
    begin
        if g.windowHeld then
            if not Grant_Windows.Fits (g.granteeWindow, g.windowCount) then
                raise ProcessException with "Grant window run out of range";
            end if;
            for window in g.granteeWindow .. g.granteeWindow + (g.windowCount - 1) loop
                if not Grant_Windows.Contains (grantsOf (g.granteePID).windows, window) then
                    raise ProcessException with "Grant window lost";
                end if;
            end loop;
            Grant_Windows.Release_Run
              (grantsOf (g.granteePID).windows, g.granteeWindow, g.windowCount);
            g.windowHeld := False;
        end if;
    end releaseWindow;

    function grantFor (slot : Memory_Grants.Global_Slot) return Grant_Pointer is
      (if slot = Memory_Grants.No_Slot then null else Grant_Storage.Find (Grants, slot));

    -- A free slot owner may fill, without taking it yet (a failed create
    -- leaves the table unchanged): null at the owner's quota or when the
    -- table is full.
    procedure reserveGrantRecord
      (owner : ProcessID; slot : out Memory_Grants.Global_Slot; value : out Grant_Pointer)
    is
        result : Grant_Storage.Allocation_Result;
    begin
        slot := Memory_Grants.No_Slot;
        value := null;
        if owner = NO_PROCESS or else grantsOf (owner).ownedCount >= OWNER_GRANT_QUOTA then
            return;
        end if;
        if Free_Head /= Memory_Grants.No_Slot then
            slot := Free_Head;
            value := grantFor (slot);
            return;
        end if;
        if Next_Fresh = Memory_Grants.No_Slot then
            return;
        end if;
        Grant_Storage.Ensure
          (Grants, Next_Fresh, (generation => Memory_Grants.Initial_Generation, others => <>),
           Grant_Storage.Maximum_Blocks, value, result);
        if value /= null then
            slot := Next_Fresh;
        end if;
    end reserveGrantRecord;

    -- Take the slot reserveGrantRecord gave, before its record is written.
    procedure takeReservedSlot (slot : Memory_Grants.Global_Slot) is
    begin
        if slot = Free_Head then
            Free_Head := grantFor (slot).ownerNext;
        elsif slot = Next_Fresh then
            Next_Fresh := (if Next_Fresh = Memory_Grants.Global_Slot'Last
                           then Memory_Grants.No_Slot else Next_Fresh + 1);
        else
            raise ProcessException with "Grant slot taken without a reservation";
        end if;
    end takeReservedSlot;

    -- One of a process's grant lists. A walk over it (Sweep_Grants) keeps
    -- its place in Sweeps: each unlink below passes the walks first.
    type Grant_List is record
        pid   : ProcessID;
        owned : Boolean;
    end record;
    package Sweeps is new Grant_Sweeps
      (Memory_Grants.Global_Slot, Memory_Grants.No_Slot, Grant_List);

    -- Link a just-written live grant into its owner's and grantee's lists.
    procedure linkGrant (slot : Memory_Grants.Global_Slot) is
        value : constant Grant_Pointer := grantFor (slot);
        owner : constant ProcessID := value.granterPID;
        grantee : constant ProcessID := value.granteePID;
    begin
        value.ownerPrev := Memory_Grants.No_Slot;
        value.ownerNext := grantsOf (owner).ownedHead;
        if grantsOf (owner).ownedHead /= Memory_Grants.No_Slot then
            grantFor (grantsOf (owner).ownedHead).ownerPrev := slot;
        end if;
        grantsOf (owner).ownedHead := slot;
        grantsOf (owner).ownedCount := grantsOf (owner).ownedCount + 1;
        value.granteePrev := Memory_Grants.No_Slot;
        value.granteeNext := grantsOf (grantee).receivedHead;
        if grantsOf (grantee).receivedHead /= Memory_Grants.No_Slot then
            grantFor (grantsOf (grantee).receivedHead).granteePrev := slot;
        end if;
        grantsOf (grantee).receivedHead := slot;
    end linkGrant;

    -- Nothing to do for a grant already off the list (its grantee died
    -- while its revocation was pending).
    procedure unlinkReceived (grantee : ProcessID; slot : Memory_Grants.Global_Slot) is
        value : constant Grant_Pointer := grantFor (slot);
    begin
        if grantee = NO_PROCESS or else
           (value.granteePrev = Memory_Grants.No_Slot and then grantsOf (grantee).receivedHead /= slot)
        then
            return;
        end if;
        Sweeps.Pass ((grantee, False), slot, value.granteeNext);
        if value.granteePrev /= Memory_Grants.No_Slot then
            grantFor (value.granteePrev).granteeNext := value.granteeNext;
        else
            grantsOf (grantee).receivedHead := value.granteeNext;
        end if;
        if value.granteeNext /= Memory_Grants.No_Slot then
            grantFor (value.granteeNext).granteePrev := value.granteePrev;
        end if;
        value.granteePrev := Memory_Grants.No_Slot;
        value.granteeNext := Memory_Grants.No_Slot;
    end unlinkReceived;

    -- A retired grant leaves its owner's list: its slot is free again, or
    -- retired for good at its last generation.
    procedure releaseOwnedSlot (owner : ProcessID; slot : Memory_Grants.Global_Slot) is
        value : constant Grant_Pointer := grantFor (slot);
    begin
        Sweeps.Pass ((owner, True), slot, value.ownerNext);
        if value.ownerPrev /= Memory_Grants.No_Slot then
            grantFor (value.ownerPrev).ownerNext := value.ownerNext;
        else
            grantsOf (owner).ownedHead := value.ownerNext;
        end if;
        if value.ownerNext /= Memory_Grants.No_Slot then
            grantFor (value.ownerNext).ownerPrev := value.ownerPrev;
        end if;
        grantsOf (owner).ownedCount := grantsOf (owner).ownedCount - 1;
        value.ownerPrev := Memory_Grants.No_Slot;
        value.ownerNext := Memory_Grants.No_Slot;
        if value.reusable then
            value.ownerNext := Free_Head;
            Free_Head := slot;
        end if;
    end releaseOwnedSlot;

    -- Visit every grant on one of pid's lists. Process teardown walks
    -- them, when memory may be exhausted (an out-of-memory kill), so the
    -- walk allocates nothing. Visit may unlink grants, others on the same
    -- list included, and walk again: Grant_Sweeps keeps each walk on its
    -- list. Visit checks each slot is still what it expects.
    generic
        with procedure Visit (slot : Memory_Grants.Global_Slot);
    procedure Sweep_Grants (pid : ProcessID; owned : Boolean);

    procedure Sweep_Grants (pid : ProcessID; owned : Boolean) is
        function first (list : Grant_List) return Memory_Grants.Global_Slot is
          (if list.owned then grantsOf (list.pid).ownedHead
           else grantsOf (list.pid).receivedHead);
        function next
          (list : Grant_List; slot : Memory_Grants.Global_Slot)
           return Memory_Grants.Global_Slot is
          (if list.owned then grantFor (slot).ownerNext
           else grantFor (slot).granteeNext);
        procedure walk is new Sweeps.Walk (first, next, Visit);
    begin
        walk ((pid => pid, owned => owned));
    end Sweep_Grants;

    ---------------------------------------------------------------------------
    -- Grant notices (docs/ipc-delivery.md). Callers hold grantLock.
    ---------------------------------------------------------------------------

    -- The grant on value just retired (its record was reset): keep the
    -- owner's notice on it, and its slot, until the owner reads it.
    procedure setOwnerNoticeLocked
      (owner : ProcessID; value : Grant_Pointer;
       ended : Memory_Grants.Grant_Generation; peer : Process_Identities.Identity) is
    begin
        if owner = NO_PROCESS or else not grantsOf (owner).noticesOpen or else
           value.ownerNotice
        then
            return;
        end if;
        value.ownerNotice := True;
        value.noticeGeneration := ended;
        value.noticePeer := peer;
        grantsOf (owner).ownerNotices := grantsOf (owner).ownerNotices + 1;
        countGrantNotice (owner);
        queueNoticeWake (owner);
    end setOwnerNoticeLocked;

    -- The owner revoked value's grant: its grantee, if it holds the grant,
    -- is told. A grantee holding nothing has nothing to give back; its
    -- acquire will fail.
    procedure setGranteeNoticeLocked (value : Grant_Pointer) is
        grantee : constant ProcessID := value.granteePID;
    begin
        if grantee = NO_PROCESS or else value.granteeNotice or else
           not grantsOf (grantee).noticesOpen or else
           Memory_Grants.Acquisition_Total (value.lifecycle) = 0
        then
            return;
        end if;
        value.granteeNotice := True;
        grantsOf (grantee).granteeNotices := grantsOf (grantee).granteeNotices + 1;
        countGrantNotice (grantee);
        queueNoticeWake (grantee);
    end setGranteeNoticeLocked;

    -- The grantee read the notice, or gave the grant back (the notice is
    -- answered), or the grant retired.
    procedure clearGranteeNoticeLocked (value : Grant_Pointer) is
    begin
        if value.granteeNotice then
            value.granteeNotice := False;
            if grantsOf (value.granteePID).granteeNotices > 0 then
                grantsOf (value.granteePID).granteeNotices :=
                  grantsOf (value.granteePID).granteeNotices - 1;
            end if;
        end if;
    end clearGranteeNoticeLocked;

    -- One of receiver's grant notices, as the event message it was before
    -- (CuBit.Control_Events decodes it): words are the global slot, the
    -- generation, the peer's identity. Owner notices are on its owned list
    -- (retired grants it has not read about), grantee notices on its
    -- received list.
    procedure takeGrantNoticeLocked
      (receiver : ProcessID; msg : out Message; found : out Boolean)
    is
        slot : Memory_Grants.Global_Slot;
        value : Grant_Pointer;
    begin
        msg := NULL_MESSAGE;
        found := False;
        if grantsOf (receiver).ownerNotices > 0 then
            slot := grantsOf (receiver).ownedHead;
            while slot /= Memory_Grants.No_Slot loop
                value := grantFor (slot);
                if value.ownerNotice then
                    msg.tag := (label => IPC_Labels.EVENT_GRANT_RETURNED,
                                length => Grant_Event_Words, protocol => 0, ipc => <>, reserved => 0);
                    msg.words (0) := Unsigned_64 (slot);
                    msg.words (1) := Unsigned_64 (value.noticeGeneration);
                    msg.words (2) := Process_Identities.To_Word (value.noticePeer);
                    value.ownerNotice := False;
                    grantsOf (receiver).ownerNotices := grantsOf (receiver).ownerNotices - 1;
                    -- Read: the retired grant leaves the owner's list.
                    releaseOwnedSlot (receiver, slot);
                    found := True;
                    return;
                end if;
                slot := value.ownerNext;
            end loop;
            raise ProcessException with "Owner notice count without a notice";
        end if;
        if grantsOf (receiver).granteeNotices > 0 then
            slot := grantsOf (receiver).receivedHead;
            while slot /= Memory_Grants.No_Slot loop
                value := grantFor (slot);
                if value.granteeNotice then
                    msg.tag := (label => IPC_Labels.EVENT_GRANT_REVOKED,
                                length => Grant_Event_Words, protocol => 0, ipc => <>, reserved => 0);
                    msg.words (0) := Unsigned_64 (slot);
                    msg.words (1) := Unsigned_64 (value.generation);
                    msg.words (2) := Process_Identities.To_Word (value.granterIdentity);
                    clearGranteeNoticeLocked (value);
                    found := True;
                    return;
                end if;
                slot := value.granteeNext;
            end loop;
            raise ProcessException with "Grantee notice count without a notice";
        end if;
    end takeGrantNoticeLocked;

    ---------------------------------------------------------------------------
    -- Grant lives ending (IPC-010). Caller holds grantLock.
    ---------------------------------------------------------------------------

    -- The grant on slot ends (revoked, given back, retired, or a party
    -- died): its shared-futex waiters wake as Revoked once grantLock is free,
    -- and no wait or wake through it is accepted. Idempotent.
    procedure endLifeLocked (slot : Memory_Grants.Global_Slot) is
        value : constant Grant_Pointer := grantFor (slot);
    begin
        if value = null or else value.lifeEnded then
            return;
        end if;
        value.lifeEnded := True;
        queueFutexEnd (slot, value.generation);
    end endLifeLocked;

    ---------------------------------------------------------------------------
    -- Wake words (IPC-010 option B, Channel_Wake_ABI)
    ---------------------------------------------------------------------------

    -- Set owner's wake (any: whatever its wake word, a peer's wake; else
    -- only if ownerAddress is its registered wake word).
    function raiseWake (owner : ProcessID; ownerAddress : Unsigned_64; sync, any : Boolean;
                        urgent : Boolean := False)
      return Boolean
    is
        matched : Boolean := False;
    begin
        if owner = NO_PROCESS or else (not any and then ownerAddress = 0) then
            return False;
        end if;
        Spinlocks.enterCriticalSection (mailtab(owner).lock);
        if not mailtab(owner).closed and then
           (any or else proctab(owner).wakeWord = ownerAddress)
        then
            matched := True;
            -- Coalesced: one notice stands for every wake until it is taken,
            -- and counts once on the readiness page.
            if not proctab(owner).wakeWordPending then
                proctab(owner).wakeWordPending := True;
                noteQueued (owner, Readiness_Publication.Events);
            end if;
            -- Raised by a thread's own system call (a futex or channel
            -- wake), so the waker may lend urgency.
            wakeForUnsolicitedWork (owner, sync, lend => True, input => urgent);
        end if;
        Spinlocks.exitCriticalSection (mailtab(owner).lock);
        return matched;
    end raiseWake;

    function noteWakeWord (owner : ProcessID; ownerAddress : Unsigned_64; sync : Boolean)
      return Boolean is
      (raiseWake (owner, ownerAddress, sync, any => False));

    function ringDoorbell (owner : ProcessID) return Boolean is
      (raiseWake (owner, 0, sync => False, any => True));

    function wakePeer (caller : ProcessID; reference : Unsigned_64; sync : Boolean;
                       urgent : Boolean := False)
      return Unsigned_64
    is
        slotPart : constant Unsigned_64 := reference and 16#FFFF_FFFF#;
        generationPart : constant Unsigned_64 := Shift_Right (reference, 32);
        ref : Memory_Grants.Reference;
        value : Grant_Pointer;
        target : ProcessID := NO_PROCESS;
    begin
        if caller = NO_PROCESS or else slotPart = 0
          or else slotPart > Unsigned_64 (Memory_Grants.Global_Slot'Last) or else generationPart = 0
        then
            return Futex_ABI.Wake_Refused;
        end if;
        ref := (slot => Memory_Grants.Global_Slot (slotPart),
                generation => Memory_Grants.Grant_Generation (generationPart));
        Spinlocks.enterCriticalSection (grantLock);
        value := grantFor (ref.slot);
        -- A party of this life of a live channel grant is the authority.
        if value /= null and then Memory_Grants.Is_Current (ref, value.generation)
          and then value.notify and then Memory_Grants.Is_Active (value.lifecycle)
          and then not Memory_Grants.Is_Revocation_Pending (value.lifecycle)
          and then not value.lifeEnded
        then
            if value.granterPID = caller and then value.granterIdentity = identityOf (caller) then
                target := value.granteePID;
            elsif value.granteePID = caller and then value.granteeIdentity = identityOf (caller) then
                target := value.granterPID;
            end if;
        end if;
        Spinlocks.exitCriticalSection (grantLock);
        if target = NO_PROCESS then
            return Futex_ABI.Wake_Refused;
        end if;
        -- A closed mailbox (the peer is ending) takes no wake: refused, as a
        -- wake through an ended grant is.
        return (if raiseWake (target, 0, sync, any => True, urgent => urgent) then 1
                else Futex_ABI.Wake_Refused);
    end wakePeer;

    ---------------------------------------------------------------------------
    -- Taking notices (docs/ipc-delivery.md); exit and fault reports are
    -- Process.Reports.
    ---------------------------------------------------------------------------

    procedure ringReport (recipient : ProcessID) is
    begin
        ringNoticeDoorbell (recipient);
    end ringReport;

    procedure sendControl
      (target : ProcessID; targetGeneration : Capabilities.Generation;
       sender : ProcessID; kind : IPC_Labels.Control_Kind;
       result : out Kernel_Controls.Send_Result)
    is
        use type Kernel_Controls.Send_Result;
    begin
        result := Kernel_Controls.Not_Open;
        if target = NO_PROCESS or else sender = NO_PROCESS then
            return;
        end if;
        Spinlocks.enterCriticalSection (controlLock);
        Kernel_Controls.Send
          (proctab(target).controls, Unsigned_64 (targetGeneration),
           Kernel_Controls.Sender_Id (sender), Unsigned_64 (generationOf (sender)),
           kind, result);
        Spinlocks.exitCriticalSection (controlLock);
        if result = Kernel_Controls.Accepted then
            ringNoticeDoorbell (target);
        end if;
    end sendControl;

    function noticeAvailableLocked (receiver : ProcessID) return Boolean is
        any : Boolean;
    begin
        Spinlocks.enterCriticalSection (grantLock);
        any := grantsOf (receiver).ownerNotices > 0 or else
               grantsOf (receiver).granteeNotices > 0;
        Spinlocks.exitCriticalSection (grantLock);
        if not any then
            any := Reports.anyUnread (receiver);
        end if;
        if not any then
            Spinlocks.enterCriticalSection (controlLock);
            any := Kernel_Controls.Any_Pending (proctab(receiver).controls);
            Spinlocks.exitCriticalSection (controlLock);
        end if;
        return any;
    end noticeAvailableLocked;

    procedure takeKernelNotice
      (receiver : ProcessID; item : out RingEntry; found : out Boolean)
    is
        msg : Message := NULL_MESSAGE;
    begin
        item := NULL_RING_ENTRY;
        found := False;
        -- Look whether or not the doorbell rang yet: a grant notice is
        -- counted on the readiness page when it is posted and rung after
        -- grantLock is free, so a process may come for it in between. Its
        -- count is consumed then; turned away, it would not come again,
        -- and the doorbell would leave every activity wait answering Work.
        Spinlocks.enterCriticalSection (grantLock);
        takeGrantNoticeLocked (receiver, msg, found);
        Spinlocks.exitCriticalSection (grantLock);
        if not found then
            Reports.takeReport (receiver, msg, found);
        end if;
        if not found then
            declare
                sender : Kernel_Controls.Sender_Id;
                senderGeneration : Unsigned_64;
                kind : IPC_Labels.Control_Kind;
            begin
                Spinlocks.enterCriticalSection (controlLock);
                Kernel_Controls.Take
                  (proctab(receiver).controls, sender, senderGeneration, kind, found);
                Spinlocks.exitCriticalSection (controlLock);
                if found then
                    -- Words: the kind, the sender's identity (its life when
                    -- it sent, kept with the message).
                    msg.tag := (label => IPC_Labels.EVENT_CONTROL,
                                length => Control_Words, protocol => 0, ipc => <>, reserved => 0);
                    msg.words (0) := IPC_Labels.Control_Kind'Enum_Rep (kind);
                    msg.words (1) := Process_Identities.To_Word (Process_Identities.Encode
                      (Process_Identities.Slot (sender),
                       Process_Identities.Generation (senderGeneration)));
                end if;
            end;
        end if;
        if not found and then proctab(receiver).kernelNoticePending then
            -- The doorbell outlived its notices; a new one rings it again.
            proctab(receiver).kernelNoticePending := False;
        end if;
        if not found and then proctab(receiver).wakeWordPending then
            -- Its wake word was woken (IPC-010): one notice for every wake
            -- since the last was taken. The word says nothing more: the
            -- process looks at its channels.
            proctab(receiver).wakeWordPending := False;
            msg.tag := (label => Channel_Wake_ABI.Wake_Label,
                        length => Channel_Wake_ABI.Notice_Words, protocol => 0, ipc => <>, reserved => 0);
            msg.words (0) := Channel_Wake_ABI.Wake_Word_Notice;
            found := True;
        end if;
        if found then
            item := (msg => msg, sender => NO_PROCESS, kind => RING_EVENT,
                     requestId => NO_REQUEST_ID, senderThread => NO_THREAD, publisher => NO_PROCESS, callSequence => 0);
        end if;
    end takeKernelNotice;

    procedure openNotices (pid : ProcessID) is
    begin
        Spinlocks.enterCriticalSection (grantLock);
        grantsOf (pid).noticesOpen := True;
        grantsOf (pid).ownerNotices := 0;
        grantsOf (pid).granteeNotices := 0;
        Spinlocks.exitCriticalSection (grantLock);
        Reports.openReports (pid);
        Spinlocks.enterCriticalSection (controlLock);
        Kernel_Controls.Open (proctab(pid).controls, Unsigned_64 (generationOf (pid)));
        Spinlocks.exitCriticalSection (controlLock);
    end openNotices;

    procedure closeNotices (pid : ProcessID) is
        slot, next : Memory_Grants.Global_Slot;
        value : Grant_Pointer;
    begin
        Spinlocks.enterCriticalSection (grantLock);
        grantsOf (pid).noticesOpen := False;
        -- Its own retired grants' notices: no one will read them, so those
        -- grants leave its list now.
        slot := grantsOf (pid).ownedHead;
        while slot /= Memory_Grants.No_Slot loop
            value := grantFor (slot);
            next := value.ownerNext;
            if value.ownerNotice then
                value.ownerNotice := False;
                releaseOwnedSlot (pid, slot);
            end if;
            slot := next;
        end loop;
        slot := grantsOf (pid).receivedHead;
        while slot /= Memory_Grants.No_Slot loop
            value := grantFor (slot);
            value.granteeNotice := False;
            slot := value.granteeNext;
        end loop;
        grantsOf (pid).ownerNotices := 0;
        grantsOf (pid).granteeNotices := 0;
        Spinlocks.exitCriticalSection (grantLock);
        Spinlocks.enterCriticalSection (controlLock);
        Kernel_Controls.Close (proctab(pid).controls);
        Spinlocks.exitCriticalSection (controlLock);
        Reports.closeReports (pid);
    end closeNotices;

    -- A new life of pid owns and receives nothing yet: every grant of an
    -- earlier life left both lists before its slot could be reused.
    function grantListsEmpty (pid : ProcessID) return Boolean is
        empty : Boolean;
    begin
        if pid = NO_PROCESS then return False; end if;
        Spinlocks.enterCriticalSection (grantLock);
        empty := grantsOf (pid).ownedHead = Memory_Grants.No_Slot and then
                 grantsOf (pid).receivedHead = Memory_Grants.No_Slot and then
                 Grant_Windows.Is_Empty (grantsOf (pid).windows);
        Spinlocks.exitCriticalSection (grantLock);
        return empty;
    end grantListsEmpty;

    function hasActiveGrants (owner : ProcessID) return Boolean is
        slot : Memory_Grants.Global_Slot := grantsOf (owner).ownedHead;
    begin
        while slot /= Memory_Grants.No_Slot loop
            if Memory_Grants.Is_Active (grantFor (slot).lifecycle) then
                return True;
            end if;
            slot := grantFor (slot).ownerNext;
        end loop;
        return False;
    end hasActiveGrants;

    package Scope_Storage is new Retained_Record_Blocks
      (Grant_Loans.State, Memory_Grants.Global_Slot'Last, Scopes_Per_Block,
       allocateGrantMetadataBlock);
    subtype Scope_Pointer is Scope_Storage.Element_Access;
    use type Scope_Pointer;
    Scopes : Scope_Storage.Store;

    -- All callers hold grantLock. A missing scope is normal for ordinary
    -- grants. A live parent link, conversely, always has a published scope.
    function scopeFor (slot : Memory_Grants.Global_Slot) return Scope_Pointer is
    begin
        return Scope_Storage.Find (Scopes, slot);
    end scopeFor;

    function ensureScope (slot : Memory_Grants.Global_Slot) return Scope_Pointer is
        value : Scope_Pointer;
        result : Scope_Storage.Allocation_Result;
    begin
        -- All failure results return null before the caller takes a parent
        -- hold or installs a child mapping. Existing scopes remain untouched.
        Scope_Storage.Ensure
          (Scopes, slot, Empty_Forwarding_Scope, Scope_Storage.Maximum_Blocks,
           value, result);
        return value;
    end ensureScope;
    type Parent_Link is record
        active : Boolean := False;
        parent : Memory_Grants.Reference := (0, Memory_Grants.Initial_Generation);
        loan : Grant_Loans.Loan_Reference := Grant_Loans.No_Loan;
    end record;
    Empty_Parent_Link : constant Parent_Link := (others => <>);
    Links_Per_Block : constant Positive :=
      4096 / (Parent_Link'Object_Size / System.Storage_Unit);
    package Link_Storage is new Retained_Record_Blocks
      (Parent_Link, Memory_Grants.Global_Slot'Last, Links_Per_Block,
       allocateGrantMetadataBlock);
    use type Link_Storage.Element_Access;
    Links : Link_Storage.Store;

    -- Like scopeFor, only called under grantLock. Missing storage denotes
    -- an ordinary grant, not an error and never an implicit allocation.
    function linkFor (slot : Memory_Grants.Global_Slot) return Parent_Link is
        value : constant Link_Storage.Element_Access :=
          Link_Storage.Find (Links, slot);
    begin
        if value = null then return Empty_Parent_Link; end if;
        return value.all;
    end linkFor;

    function ensureLink (slot : Memory_Grants.Global_Slot)
      return Link_Storage.Element_Access
    is
        value : Link_Storage.Element_Access;
        result : Link_Storage.Allocation_Result;
    begin
        Link_Storage.Ensure
          (Links, slot, Empty_Parent_Link, Link_Storage.Maximum_Blocks,
           value, result);
        return value;
    end ensureLink;

    function grantReference (value : Grant) return Memory_Grants.Reference is
      ((value.globalSlot, value.generation));

    procedure invalidateGrant (value : in out Grant)

    is
        nextGeneration : Memory_Grants.Live_Grant_Generation :=
          value.generation;
        mayReuse : Boolean;
        scope : constant Scope_Pointer := scopeFor (value.globalSlot);
    begin
        if linkFor(value.globalSlot).active or else
           (scope /= null and then Grant_Loans.Holds_Parent (scope.all))
        then
            raise ProcessException with "Grant invalidated before child retirement";
        end if;
        if scope /= null then scope.all := Empty_Forwarding_Scope; end if;
        -- The slot's next generation; at the last one the slot retires.
        Memory_Grants.Advance_Generation (nextGeneration, mayReuse);
        value :=
          (globalSlot  => 0,
           lifecycle   => Memory_Grants.Inactive_Lifecycle,
           reusable    => mayReuse,
           generation  => nextGeneration,
           granterPID  => NO_PROCESS,
           granteePID  => NO_PROCESS,
           granterAddr => System.Null_Address,
           granteeAddr => System.Null_Address,
           numPages    => 0,
           permission  => GRANT_READ,
           forwardable => False,
           notify      => False,
           others      => <>);
    end invalidateGrant;

    function overlapsGrantRegion (localAddr : System.Address;
                                  numPages  : Natural) return Boolean

    is
    begin
        if numPages = 0 or else numPages > MAX_GRANT_PAGES then
            return False;
        end if;

        return Memory_Grants.Overlaps_Received_Region
          (Unsigned_64 (To_Integer (localAddr)),
           Memory_Grants.Page_Count (numPages));
    end overlapsGrantRegion;

    ---------------------------------------------------------------------------
    -- createGrant
    -- Map pages from caller's address space into grantee's address space.
    ---------------------------------------------------------------------------
    -- Serialized by grantLock. Keep the retirement snapshot off the 4 KiB
    -- kernel stack. Retirement removes one window's pages at a time, flushes
    -- every CPU, then unpins them: these addresses survive removal of the
    -- mappings and are used only after shootdown completion.
    Retire_Batch_Pages : constant := Memory_Grants.Window_Pages;
    Retiring_Frames : array (0 .. Retire_Batch_Pages - 1) of Virtmem.PhysAddress;

    procedure unmapGrantPages (g : Grant);

    procedure createGrant (grantee   : in ProcessID;
                           localAddr : in System.Address;
                           numPages  : in Natural;
                           perm      : in GrantPermission;
                           id        : out Natural;
                           success   : out Boolean;
                           expectedGeneration : Capabilities.Generation := 0;
                           forwardable : Boolean := False;
                           notify : Boolean := False)
    is
        pid : constant ProcessID := PerCPUData.getCurrentPID;
        owner : constant ProcessID :=
          pid;
        receiver : ProcessID;
        flags : Unsigned_64;
        ok : Boolean;
        slot : Memory_Grants.Global_Slot := Memory_Grants.No_Slot;
        target : Grant_Pointer;
        staging : Grant;
        procedure mapPageInst is new Virtmem.mapPage (BuddyAllocator.allocFrame);

        procedure resolveAndPin
          (page : Natural; physical : out Virtmem.PhysAddress; success : out Boolean)
        is
        begin
            -- Lookup and ownership-checked pin share the source address-space
            -- lock. Release it before the receiver lock, including self-grants.
            lockAddressSpace (owner);
            physical := Virtmem.tableWalk
              (To_Integer (localAddr) +
                 Integer_Address (page) * Virtmem.PAGE_SIZE,
               addrtab(proctab(owner).pgTable), Allow_Big => True);
            -- Resolve a 4 KiB constituent of an owned 2 MiB leaf. The pin is
            -- still per frame, and installPage creates a 4 KiB recipient leaf.
            -- Retirement must never unmap the owner's large leaf.
            success := False;
            if physical /= 0 then
                BuddyAllocator.pinOwnedFrame
                  (physical, BuddyAllocator.Frame_Owner (owner), success);
            end if;
            unlockAddressSpace (owner);
        end resolveAndPin;

        procedure installPage
          (page : Natural; physical : Virtmem.PhysAddress; success : out Boolean)
        is
        begin
            lockAddressSpace (receiver);
            mapPageInst
              (physical,
               To_Integer (staging.granteeAddr) +
                 Integer_Address (page) * Virtmem.PAGE_SIZE,
               flags, addrtab(proctab(receiver).pgTable), success);
            unlockAddressSpace (receiver);
        end installPage;

        procedure releaseUnpublished (physical : Virtmem.PhysAddress) is
            released : Boolean;
        begin
            BuddyAllocator.unpinFrame (physical, released);
            if not released then
                raise ProcessException with "Unpublished grant pin lost";
            end if;
        end releaseUnpublished;

        procedure retirePrefix (pages : Positive) is
        begin
            staging.numPages := pages;
            unmapGrantPages (staging);
            staging.numPages := 0;
        end retirePrefix;

        procedure installPages is new Grant_Page_Installation
          (Virtmem.PhysAddress, resolveAndPin, installPage,
           releaseUnpublished, retirePrefix);
        installed : Natural;
    begin
        id := 0;
        success := False;
        if grantee = NO_PROCESS or else numPages = 0 or else
           numPages > MAX_GRANT_PAGES or else
           overlapsGrantRegion (localAddr, numPages) or else
           (To_Integer (localAddr) and 16#FFF#) /= 0
        then
            return;
        end if;

        Spinlocks.enterCriticalSection (grantLock);
        receiver := grantee;
        if not proctab(owner).admitted or else
           not proctab(grantee).admitted or else
           Process_Lifetime.Closing (threadOf (owner).lifetime) or else
           Process_Lifetime.Closing (threadOf (grantee).lifetime) or else
           (expectedGeneration /= 0 and then
            expectedGeneration /= generationOf (grantee))
        then
            Spinlocks.exitCriticalSection (grantLock);
            return;
        end if;

        reserveGrantRecord (owner, slot, target);
        if target = null then
            Spinlocks.exitCriticalSection (grantLock);
            return;
        end if;
        flags := (if perm = GRANT_READWRITE then Virtmem.PG_USERDATA
                  else Virtmem.PG_USERDATARO);
        staging := (globalSlot => slot,
                    granterPID => owner, granteePID => receiver,
                    granterIdentity => identityOf (owner),
                    granteeIdentity => identityOf (receiver),
                    granterAddr => localAddr,
                    permission => perm, forwardable => forwardable, notify => notify,
                    others => <>);
        takeWindow (receiver, staging, Memory_Grants.Page_Count (numPages), ok);
        if not ok then
            Spinlocks.exitCriticalSection (grantLock);
            return;
        end if;

        installPages (numPages, installed, ok);
        if not ok then
            -- Partial mappings are already removed and flushed.
            releaseWindow (staging);
            Spinlocks.exitCriticalSection (grantLock);
            return;
        end if;
        staging.numPages := installed;

        staging.lifecycle := Memory_Grants.Available_Lifecycle;
        staging.generation := target.generation;
        takeReservedSlot (slot);
        target.all := staging;
        linkGrant (slot);
        id := slot;
        success := True;
        Spinlocks.exitCriticalSection (grantLock);
    end createGrant;

    procedure deriveGrant
      (parent : Memory_Grants.Reference; grantee : ProcessID;
       expectedGeneration : Capabilities.Generation;
       pageOffset : Memory_Grants.Page_Offset;
       numPages : Memory_Grants.Page_Count; perm : GrantPermission;
       derived : out Memory_Grants.Reference; success : out Boolean)
    is
        caller : constant ProcessID := PerCPUData.getCurrentPID;
        -- The parent's owner (from its record, once found).
        rootOwner : ProcessID := NO_PROCESS;
        source : Grant_Pointer;
        scope : Scope_Pointer;
        requested : constant Grant_Loans.Terms :=
          (pageOffset, numPages, (if perm = GRANT_READWRITE then
           Memory_Grants.Borrowed_Read_Write else Memory_Grants.Borrowed_Read_Only));
        loan : Grant_Loans.Loan_Reference;
        reservation : Grant_Loans.Reservation_Result;
        applied, mapped : Boolean;
        target : Grant_Pointer;
        childSlot : Memory_Grants.Global_Slot;
        staging : Grant;
        childLink : Link_Storage.Element_Access;
        installed : Natural;
        window : Grant_Windows.Window;
        windows : Grant_Windows.Run_Length;
        flags : constant Unsigned_64 := (if perm = GRANT_READWRITE then
          Virtmem.PG_USERDATA else Virtmem.PG_USERDATARO);
        procedure mapPageInst is new Virtmem.mapPage (BuddyAllocator.allocFrame);

        procedure resolveAndPin
          (page : Natural; physical : out Virtmem.PhysAddress; success : out Boolean)
        is
        begin
            lockAddressSpace (caller);
            physical := Virtmem.tableWalk
              (To_Integer (source.granteeAddr) +
               Integer_Address (pageOffset + page) * Virtmem.PAGE_SIZE,
               addrtab(proctab(caller).pgTable));
            success := False;
            if physical /= 0 then
                -- New mapping owns a NEW pin, checked against the actual
                -- root owner, never re-labeling borrowed pages as caller-owned.
                BuddyAllocator.pinOwnedFrame
                  (physical, BuddyAllocator.Frame_Owner (rootOwner), success);
            end if;
            unlockAddressSpace (caller);
        end resolveAndPin;

        procedure installPage
          (page : Natural; physical : Virtmem.PhysAddress; success : out Boolean)
        is
        begin
            lockAddressSpace (grantee);
            mapPageInst (physical, To_Integer (staging.granteeAddr) +
              Integer_Address (page) * Virtmem.PAGE_SIZE, flags,
              addrtab(proctab(grantee).pgTable), success);
            unlockAddressSpace (grantee);
        end installPage;

        procedure releaseUnpublished (physical : Virtmem.PhysAddress) is
            released : Boolean;
        begin
            BuddyAllocator.unpinFrame (physical, released);
            if not released then
                raise ProcessException with "Unpublished child pin lost";
            end if;
        end releaseUnpublished;

        procedure retirePrefix (pages : Positive) is
        begin
            staging.numPages := pages;
            unmapGrantPages (staging);
            staging.numPages := 0;
        end retirePrefix;

        procedure installPages is new Grant_Page_Installation
          (Virtmem.PhysAddress, resolveAndPin, installPage,
           releaseUnpublished, retirePrefix);
    begin
        derived := (0, Memory_Grants.Initial_Generation);
        success := False;
        if grantee = NO_PROCESS or else expectedGeneration = 0 then
            return;
        end if;
        Spinlocks.enterCriticalSection (grantLock);
        source := grantFor (parent.slot);
        if source /= null then
            rootOwner := source.granterPID;
        end if;
        if source = null or else rootOwner = NO_PROCESS or else not proctab(caller).admitted or else not proctab(rootOwner).admitted or else
           not proctab(grantee).admitted or else
           Process_Lifetime.Closing (threadOf (caller).lifetime) or else
           Process_Lifetime.Closing (threadOf (rootOwner).lifetime) or else
           Process_Lifetime.Closing (threadOf (grantee).lifetime) or else
           expectedGeneration /= generationOf (grantee) or else
           not Memory_Grants.Is_Current (parent, source.generation) or else
           not Memory_Grants.Is_Available (source.lifecycle) or else
           Memory_Grants.Acquisition_Total (source.lifecycle) = 0 or else
           source.granteePID /= caller or else source.granterPID /= rootOwner or else
           not source.forwardable or else linkFor(parent.slot).active or else
           source.numPages = 0 or else
           not Memory_Grants.Range_Attenuates
             (Memory_Grants.Page_Count (source.numPages), pageOffset, numPages) or else
           (perm = GRANT_READWRITE and then source.permission /= GRANT_READWRITE)
        then
            Spinlocks.exitCriticalSection (grantLock);
            return;
        end if;
        reserveGrantRecord (caller, childSlot, target);
        if target = null then
            Spinlocks.exitCriticalSection (grantLock);
            return;
        end if;
        childLink := ensureLink (childSlot);
        if childLink = null then
            Spinlocks.exitCriticalSection (grantLock);
            return;
        end if;
        scope := ensureScope (parent.slot);
        if scope = null then
            Spinlocks.exitCriticalSection (grantLock);
            return;
        end if;
        if Grant_Loans.Phase (scope.all) = Grant_Loans.Unconfigured then
            Grant_Loans.Open_Forwarding (scope.all, source.lifecycle, parent,
              Memory_Grants.Page_Count (source.numPages),
              (if source.permission = GRANT_READWRITE then Memory_Grants.Borrowed_Read_Write
               else Memory_Grants.Borrowed_Read_Only), Grant_Loans.Forward_Once, applied);
            if not applied then
                Spinlocks.exitCriticalSection (grantLock);
                return;
            end if;
        end if;
        staging := (granteePID => grantee, others => <>);
        takeWindow (grantee, staging, numPages, mapped);
        if not mapped then
            Spinlocks.exitCriticalSection (grantLock);
            return;
        end if;
        window := staging.granteeWindow;
        windows := staging.windowCount;
        Grant_Loans.Reserve (scope.all, requested, loan, reservation);
        if reservation /= Grant_Loans.Reserved then
            releaseWindow (staging);
            Spinlocks.exitCriticalSection (grantLock);
            return;
        end if;
        staging := (globalSlot => childSlot, granterPID => caller,
          granteePID => grantee,
          granterIdentity => identityOf (caller), granteeIdentity => identityOf (grantee),
          permission => perm, forwardable => False,
          notify => source.notify,
          granterAddr => To_Address (To_Integer (source.granteeAddr) +
            Integer_Address (pageOffset) * Virtmem.PAGE_SIZE),
          granteeAddr => To_Address (Integer_Address (Memory_Grants.Window_Address (window))),
          granteeWindow => window, windowCount => windows, windowHeld => True,
          others => <>);
        installPages (numPages, installed, mapped);
        if not mapped then
            -- Transaction has already removed its partial mappings and waited
            -- for shootdown. Only now can the reserved loan and the window
            -- retire.
            releaseWindow (staging);
            Grant_Loans.Revoke (scope.all, loan, applied);
            if not applied then
                raise ProcessException with "Child rollback lost reservation";
            end if;
            Grant_Loans.Finish_Retirement (scope.all, loan, applied);
            if not applied then
                raise ProcessException with "Child rollback retirement failed";
            end if;
            Spinlocks.exitCriticalSection (grantLock);
            return;
        end if;
        staging.numPages := installed;
        staging.generation := target.generation;
        staging.lifecycle := Memory_Grants.Available_Lifecycle;
        Grant_Loans.Publish (scope.all, loan, applied);
        if not applied then
            raise ProcessException with "Child publication lost reservation";
        end if;
        childLink.all := (True, parent, loan);
        takeReservedSlot (childSlot);
        target.all := staging;
        linkGrant (childSlot);
        derived := grantReference (staging);
        success := True;
        Spinlocks.exitCriticalSection (grantLock);
    end deriveGrant;

    procedure unmapGrantPages (g : Grant) is
        physical : Virtmem.PhysAddress;
        virtual : Integer_Address;
        ok : Boolean;
        first : Natural := 0;
        count : Natural;
    begin
        if g.numPages = 0 then
            return;
        end if;
        -- INVALID does not mean other CPUs have stopped using this address
        -- space. Remove mappings while the page tables still exist, even on
        -- process teardown, and acknowledge every online CPU before release.
        if proctab(g.granteePID).pgTable = NO_PROCESS then
            raise ProcessException with "Grant page tables destroyed before retirement";
        end if;
        while first < g.numPages loop
            count := Natural'Min (Retire_Batch_Pages, g.numPages - first);
            lockAddressSpace (g.granteePID);
            for page in 0 .. count - 1 loop
                virtual := To_Integer (g.granteeAddr) +
                    Integer_Address (first + page) * Virtmem.PAGE_SIZE;
                physical := Virtmem.tableWalk
                  (virtual, addrtab(proctab(g.granteePID).pgTable));
                if physical = 0 then
                    raise ProcessException with "Grant mapping lost before retirement";
                end if;
                Retiring_Frames (page) := physical;
                Virtmem.unmapPage
                  (virtual, addrtab(proctab(g.granteePID).pgTable), ok);
                if not ok then
                    raise ProcessException with "Grant mapping could not be removed";
                end if;
            end loop;
            unlockAddressSpace (g.granteePID);
            TLB_Shootdown.Invalidate_All;
            -- No pin release (and hence no allocator reuse) before completion.
            for page in 0 .. count - 1 loop
                BuddyAllocator.unpinFrame (Retiring_Frames (page), ok);
                if not ok then
                    raise ProcessException with "Retired grant lost its lifetime pin";
                end if;
            end loop;
            first := first + count;
        end loop;
    end unmapGrantPages;

    procedure releaseForwardingIfReady (reference : Memory_Grants.Reference);

    procedure retireGrantLocked (slot : Memory_Grants.Global_Slot) is
        value : constant Grant_Pointer := grantFor (slot);
        link : constant Parent_Link := linkFor(slot);
        applied : Boolean;
        notified : Boolean;
        owner : ProcessID;
        grantee : Process_Identities.Identity;
        ended : Memory_Grants.Grant_Generation;
        ownerPrev, ownerNext : Memory_Grants.Global_Slot;
    begin
        if value = null or else value.granterPID = NO_PROCESS then return; end if;
        notified := value.notify;
        owner := value.granterPID;
        grantee := value.granteeIdentity;
        ended := value.generation;
        clearGranteeNoticeLocked (value);
        endLifeLocked (slot);
        unlinkReceived (value.granteePID, slot);
        ownerPrev := value.ownerPrev;
        ownerNext := value.ownerNext;
        unmapGrantPages (value.all);
        releaseWindow (value.all);
        if link.active then
            Grant_Loans.Finish_Retirement
              (scopeFor (link.parent.slot).all, link.loan, applied);
            if not applied then
                raise ProcessException with "Child retired in invalid loan phase";
            end if;
            Link_Storage.Find (Links, slot).all := Empty_Parent_Link;
        end if;
        invalidateGrant (value.all);
        -- Still on its owner's list until any notice is read.
        value.ownerPrev := ownerPrev;
        value.ownerNext := ownerNext;
        if notified then
            setOwnerNoticeLocked (owner, value, ended, grantee);
        end if;
        if not value.ownerNotice then
            releaseOwnedSlot (owner, slot);
        end if;
        if link.active then
            releaseForwardingIfReady (link.parent);
        end if;
        Teardown.completeOwnerPIDIfReady (owner);
    end retireGrantLocked;

    procedure releaseForwardingIfReady (reference : Memory_Grants.Reference) is
        value : constant Grant_Pointer := grantFor (reference.slot);
        scope : constant Scope_Pointer := scopeFor (reference.slot);
        applied : Boolean;
        result : Memory_Grants.Hold_Release_Result;
    begin
        if value = null or else scope = null or else value.generation /= reference.generation or else
           Grant_Loans.Phase (scope.all) /= Grant_Loans.Closing or else
           not Grant_Loans.Empty (scope.all)
        then
            return;
        end if;
        Grant_Loans.Release_Forwarding
          (scope.all, value.lifecycle, reference, applied, result);
        if not applied then
            raise ProcessException with "Forwarding scope lost its parent hold";
        end if;
        if result = Memory_Grants.Revocation_Completed_On_Hold_Release then
            retireGrantLocked (reference.slot);
        end if;
    end releaseForwardingIfReady;

    procedure revokeGrantLocked (slot : Memory_Grants.Global_Slot);

    procedure closeForwardingLocked (slot : Memory_Grants.Global_Slot) is
        value : constant Grant_Pointer := grantFor (slot);
        reference : Memory_Grants.Reference;
        receiver : ProcessID;
        applied : Boolean;
        scope : constant Scope_Pointer := scopeFor (slot);

        -- A child of this grant: revoke it.
        procedure revokeChild (childSlot : Memory_Grants.Global_Slot) is
        begin
            if linkFor (childSlot).active and then
               linkFor (childSlot).parent = reference
            then
                revokeGrantLocked (childSlot);
            end if;
        end revokeChild;
        procedure revokeChildren is new Sweep_Grants (revokeChild);
    begin
        if value = null or else scope = null or else Grant_Loans.Phase (scope.all) /= Grant_Loans.Accepting then
            return;
        end if;
        reference := grantReference (value.all);
        receiver := value.granteePID;
        Grant_Loans.Close_Forwarding (scope.all, reference, applied);
        if not applied then
            raise ProcessException with "Forwarding close rejected current identity";
        end if;
        -- Children are terminal and owned by the original receiver. Its PID
        -- cannot recycle while any owned grant still retains its backing.
        revokeChildren (receiver, owned => True);
        -- Last child retirement may already have released/inactivated parent.
        releaseForwardingIfReady (reference);
    end closeForwardingLocked;

    procedure revokeGrantLocked (slot : Memory_Grants.Global_Slot)

    is
        g : constant Grant_Pointer := grantFor (slot);
        result : Memory_Grants.Revocation_Result;
        applied : Boolean;
        link : constant Parent_Link := linkFor(slot);
    begin
        if g = null or else not Memory_Grants.Is_Active (g.lifecycle) then
            return;
        end if;
        if g.notify then
            setGranteeNoticeLocked (g);
        end if;
        endLifeLocked (slot);

        if link.active and then Grant_Loans.Phase_Of
          (scopeFor (link.parent.slot).all, link.loan) = Grant_Loans.Available
        then
            Grant_Loans.Revoke
              (scopeFor (link.parent.slot).all, link.loan, applied);
            if not applied then
                raise ProcessException with "Child revocation lost parent scope";
            end if;
        end if;
        Memory_Grants.Request_Revocation (g.lifecycle, result);
        if result = Memory_Grants.Revocation_Pending then
            closeForwardingLocked (slot);
            return;
        end if;

        retireGrantLocked (slot);
    end revokeGrantLocked;

    ---------------------------------------------------------------------------
    -- revokeGrant
    ---------------------------------------------------------------------------
    procedure revokeGrant (id : Memory_Grants.Global_Slot; success : out Boolean)

    is
        owner : constant ProcessID := PerCPUData.getCurrentPID;
        value : Grant_Pointer;
    begin
        success := False;
        Spinlocks.enterCriticalSection (grantLock);
        value := grantFor (id);
        if owner = NO_PROCESS or else value = null or else value.granterPID /= owner or else
          not Memory_Grants.Is_Active (value.lifecycle)
        then
            Spinlocks.exitCriticalSection (grantLock);
            return;
        end if;
        revokeGrantLocked (id);
        success := True;
        Spinlocks.exitCriticalSection (grantLock);
        ringGrantNotices;
        notifyDMAWork;
    end revokeGrant;

    ---------------------------------------------------------------------------
    -- revokeAllGrants
    -- Revoke all active grants owned by the specified process.
    -- Called during process kill().
    ---------------------------------------------------------------------------
    procedure revokeAllGrants (pid : ProcessID)

    is
        procedure revokeOwned (slot : Memory_Grants.Global_Slot) is
        begin
            if grantFor (slot).granterPID = pid then
                revokeGrantLocked (slot);
            end if;
        end revokeOwned;
        procedure revokeEach is new Sweep_Grants (revokeOwned);
    begin
        Spinlocks.enterCriticalSection (grantLock);
        revokeEach (pid, owned => True);
        Spinlocks.exitCriticalSection (grantLock);
        ringGrantNotices;
        notifyDMAWork;
    end revokeAllGrants;

    ---------------------------------------------------------------------------
    -- revokeAllGrantsTo
    -- Teardown must retire received mappings while the page tables exist.
    -- INVALID is a scheduler state, not proof of remote TLB quiescence.
    -- Receiver close stops its acquisitions. Retire its mappings while the
    -- page tables exist, but do not discard a kernel-owned forwarding hold.
    -- Every downstream mapping owns independent frame pins. A dead forwarding
    -- receiver closes its children before its own page tables can be destroyed.
    ---------------------------------------------------------------------------
    procedure revokeAllGrantsTo (pid : ProcessID)

    is
        -- One grant pid received, if still live: close it for the dead
        -- receiver, and retire it (or leave its revocation pending).
        procedure closeReceived (slot : Memory_Grants.Global_Slot) is
            owner : constant ProcessID := grantFor (slot).granterPID;
        begin
            if grantFor (slot).granteePID /= pid or else
               not Memory_Grants.Is_Active (grantFor (slot).lifecycle)
            then
                return;
            end if;
            declare
                hadAcquisitions : Boolean;
                value : constant Grant_Pointer := grantFor (slot);
                reference : constant Memory_Grants.Reference :=
                  grantReference (value.all);
                link : constant Parent_Link := linkFor(reference.slot);
                applied : Boolean;
            begin
                if link.active then
                    if Grant_Loans.Phase_Of
                      (scopeFor (link.parent.slot).all, link.loan) =
                        Grant_Loans.Available
                    then
                        Grant_Loans.Revoke
                          (scopeFor (link.parent.slot).all, link.loan, applied);
                        if not applied then
                            raise ProcessException with "Dead child revocation failed";
                        end if;
                    end if;
                    -- Kernel-confirmed receiver death ends its CPU
                    -- readers; this is never exposed as a user request.
                    for reader in 1 .. Grant_Loans.Readers
                      (scopeFor (link.parent.slot).all, link.loan)
                    loop
                        Grant_Loans.Return_Reader
                          (scopeFor (link.parent.slot).all, link.loan, applied);
                        if not applied then
                            raise ProcessException with "Dead child reader lost";
                        end if;
                    end loop;
                end if;
                Memory_Grants.Close_Receiver
                  (value.lifecycle, hadAcquisitions);
                closeForwardingLocked (reference.slot);
                -- Child closure may already have retired this parent.
                if value.generation = reference.generation and then
                   value.granterPID = owner and then
                   value.globalSlot = reference.slot
                then
                    if Memory_Grants.Is_Active (value.lifecycle) then
                        unmapGrantPages (value.all);
                        releaseWindow (value.all);
                        value.numPages := 0;
                        -- Its receiver is gone: off its list now, so the
                        -- slot's next life starts with an empty list.
                        unlinkReceived (pid, reference.slot);
                    else
                        retireGrantLocked (reference.slot);
                    end if;
                end if;
            end;
            Teardown.completeOwnerPIDIfReady (owner);
        end closeReceived;
        procedure closeEach is new Sweep_Grants (closeReceived);
    begin
        Spinlocks.enterCriticalSection (grantLock);
        closeEach (pid, owned => False);
        Spinlocks.exitCriticalSection (grantLock);
        ringGrantNotices;
        notifyDMAWork;
    end revokeAllGrantsTo;

    procedure getOwnedGrantGeneration
      (slot       : Memory_Grants.Grant_Slot;
       generation : out Memory_Grants.Grant_Generation)

    is
        pid : constant ProcessID := PerCPUData.getCurrentPID;
        owner : constant ProcessID :=
          pid;
        value : Grant_Pointer;
    begin
        generation := 0;

        Spinlocks.enterCriticalSection (grantLock);

        value := grantFor (slot);
        --  Zero unless the caller owns an active grant here. All
        --  invalidation paths retire mappings/TLBs before marking inactive.
        if value /= null and then Memory_Grants.Is_Active (value.lifecycle)
           and then value.granterPID = owner
        then
            generation := value.generation;
        end if;
        Spinlocks.exitCriticalSection (grantLock);
    end getOwnedGrantGeneration;

    procedure acquireGrant
      (reference     : Memory_Grants.Reference;
       expectedOwner : ProcessID;
       byteOffset    : Unsigned_64;
       byteLength    : Unsigned_64;
       requiredWrite : Boolean;
       mappedAddress : out System.Address;
       success       : out Boolean)

    is
        pid : constant ProcessID := PerCPUData.getCurrentPID;
        receiver : constant ProcessID :=
          pid;
        value : Grant_Pointer;
        mappedBytes : Unsigned_64;
        applied : Boolean;
        link : Parent_Link;
    begin
        mappedAddress := System.Null_Address;
        success := False;

        Spinlocks.enterCriticalSection (grantLock);
        link := linkFor (reference.slot);
        value := grantFor (reference.slot);

        if value = null or else expectedOwner = NO_PROCESS or else
           not Memory_Grants.Can_Acquire (value.lifecycle) or else
           not value.reusable or else
           value.granterPID /= expectedOwner or else
           value.granteePID /= receiver or else
           not Memory_Grants.Is_Current (reference, value.generation) or else
           byteLength = 0 or else
           (requiredWrite and then value.permission /= GRANT_READWRITE)
        then
            Spinlocks.exitCriticalSection (grantLock);
            return;
        end if;

        mappedBytes := Unsigned_64 (value.numPages) * Memory_Grants.Page_Size;
        if byteOffset >= mappedBytes or else
           byteLength > mappedBytes - byteOffset
        then
            Spinlocks.exitCriticalSection (grantLock);
            return;
        end if;

        -- Mapping-owned lifetime pins already exist. Acquisitions govern
        -- deferred revocation, not whether a visible mapping owns its pages.
        if link.active then
            Grant_Loans.Acquire
              (scopeFor (link.parent.slot).all, link.loan, applied);
            if not applied then
                Spinlocks.exitCriticalSection (grantLock);
                return;
            end if;
        end if;
        Memory_Grants.Record_Acquire (value.lifecycle);

        mappedAddress := To_Address
          (To_Integer (value.granteeAddr) + Integer_Address (byteOffset));
        success := True;
        Spinlocks.exitCriticalSection (grantLock);
    end acquireGrant;

    procedure returnGrant
      (reference : Memory_Grants.Reference;
       success   : out Boolean)

    is
        pid : constant ProcessID := PerCPUData.getCurrentPID;
        receiver : constant ProcessID :=
          pid;
        value : Grant_Pointer;
        result : Memory_Grants.Return_Result;
        revoked : Memory_Grants.Revocation_Result;
        applied : Boolean;
        link : Parent_Link;
    begin
        success := False;
        Spinlocks.enterCriticalSection (grantLock);

        link := linkFor (reference.slot);
        value := grantFor (reference.slot);
        if value = null or else not Memory_Grants.Is_Active (value.lifecycle) or else
           value.granteePID /= receiver or else
           not Memory_Grants.Is_Current (reference, value.generation) or else
           Memory_Grants.Acquisition_Total (value.lifecycle) = 0
        then
            Spinlocks.exitCriticalSection (grantLock);
            return;
        end if;

        if link.active then
            Grant_Loans.Return_Reader
              (scopeFor (link.parent.slot).all, link.loan, applied);
            if not applied then
                raise ProcessException with "Child return lost parent reader";
            end if;
        end if;
        Memory_Grants.Record_Return (value.lifecycle, result);
        if Memory_Grants.Acquisition_Total (value.lifecycle) = 0 then
            -- Giving the grant back answers a revoke notice.
            clearGranteeNoticeLocked (value);
            if result = Memory_Grants.Revocation_Completed_On_Return then
                retireGrantLocked (reference.slot);
            elsif value.notify and then not link.active and then
                  not Memory_Grants.Has_Forwarding_Hold (value.lifecycle)
            then
                -- A notified grant is one channel's: its grantee letting go
                -- ends it, and the owner hears so from the kernel. A close
                -- request a flooded mailbox refused cannot leave the owner
                -- holding a reader that is gone (docs/data-plane.md,
                -- "Security review").
                endLifeLocked (reference.slot);
                Memory_Grants.Request_Revocation (value.lifecycle, revoked);
                if revoked = Memory_Grants.Revocation_Completed then
                    retireGrantLocked (reference.slot);
                end if;
            end if;
        end if;

        success := True;
        Spinlocks.exitCriticalSection (grantLock);
        ringGrantNotices;
        notifyDMAWork;
    end returnGrant;

    procedure revokeGrantReference
      (reference : Memory_Grants.Reference;
       success   : out Boolean)

    is
        pid : constant ProcessID := PerCPUData.getCurrentPID;
        owner : constant ProcessID :=
          pid;
        value : Grant_Pointer;
    begin
        success := False;
        Spinlocks.enterCriticalSection (grantLock);
        value := grantFor (reference.slot);
        if value = null or else
           not Memory_Grants.Is_Active (value.lifecycle) or else
           value.granterPID /= owner or else
           not Memory_Grants.Is_Current (reference, value.generation)
        then
            Spinlocks.exitCriticalSection (grantLock);
            return;
        end if;

        revokeGrantLocked (reference.slot);
        success := True;
        Spinlocks.exitCriticalSection (grantLock);
        ringGrantNotices;
        notifyDMAWork;
    end revokeGrantReference;

    ---------------------------------------------------------------------------
    -- Capability-Aware IPC
    ---------------------------------------------------------------------------

    ---------------------------------------------------------------------------
    -- capSend
    ---------------------------------------------------------------------------
    -- Resolve an endpoint handle of the calling process under its table
    -- lock, which serializes every edit of the capability table: a sibling
    -- thread cannot close the entry between the checks and the generation
    -- the send then pins. A stale or revoked handle resolves to nothing.
    procedure resolveEndpointHandle
      (pid          : ProcessID;
       handle       : Unsigned_64;
       candidatePID : out ProcessID;
       authorityTag : out Capabilities.Authority_Tag;
       generation   : out Capabilities.Generation;
       ok           : out Boolean)
    is
        destPID : Unsigned_64;
        status  : Capabilities.Operations.OperationStatus;
        found   : Process_Capabilities.Found;
    begin
        candidatePID := NO_PROCESS;
        authorityTag := Capabilities.NO_AUTHORITY_TAG;
        generation := 0;
        ok := False;
        Spinlocks.enterCriticalSection (tableLock (pid));
        found := Process_Capabilities.Find_Any (proctab(pid).caps, handle);
        -- Validate the generic object reference before narrowing it to an
        -- index into proctab, whose first valid process entry is 1.
        if found.OK then
            destPID := found.Cap.object.ref;
            if destPID >= Unsigned_64(ProctabRange'First) and then
               destPID <= Unsigned_64(ProctabRange'Last)
            then
                candidatePID := ProcessID(destPID);
                Capabilities.Operations.resolveCurrentEndpoint
                  (cap               => found.Cap,
                   rights            => Capabilities.READ_WRITE,
                   currentGeneration => generationOf (candidatePID),
                   destPID           => destPID,
                   authorityTag      => authorityTag,
                   status            => status);
                ok := status = Capabilities.Operations.OP_OK;
                generation := found.Cap.gen;
            end if;
        end if;
        Spinlocks.exitCriticalSection (tableLock (pid));
    end resolveEndpointHandle;

    -- A request as it enters the kernel: the requester's protocol flags and
    -- Accepts_Capability, the kernel's own IPC flags for it, the authority
    -- tag stamped. (A request claiming the kernel's flags was refused.)
    function stampedRequest
      (msg : Message; authorityTag : Capabilities.Authority_Tag;
       kernelFlags : Capability_ABI.IPC_Flags := Capability_ABI.No_IPC_Flags)
      return Message is
      ((tag => (label    => msg.tag.label,
                length   => msg.tag.length,
                protocol => msg.tag.protocol,
                ipc      => (Accepts_Capability     => msg.tag.ipc.Accepts_Capability,
                             Capability_Transferred => kernelFlags.Capability_Transferred,
                             Capability_Refused     => kernelFlags.Capability_Refused,
                             Capability_Offered     => kernelFlags.Capability_Offered),
                reserved => msg.tag.reserved),
        authorityTag => authorityTag,
        words => msg.words));

    -- A call through the endpoint capability handle names: resolved in
    -- the caller's table, the message stamped with its authority tag (the
    -- badge), then the meeting at that process's default endpoint.
    function capCall (handle     : Unsigned_64;
                      msg        : Message;
                      deadlineMs : Unsigned_64;
                      oneWay     : Boolean := False) return MessageTag
    is
        candidatePID : ProcessID;
        authorityTag : Capabilities.Authority_Tag;
        generation   : Capabilities.Generation;
        ok           : Boolean;
    begin
        -- A request claiming the kernel's flags is refused, not corrected.
        threadtab (PerCPUData.getCurrentThread).callRefusal := 0;
        if Capability_ABI.Claims_Kernel_Flags (msg.tag.ipc) then
            return NULL_TAG;
        end if;
        resolveEndpointHandle (PerCPUData.getCurrentPID, handle, candidatePID,
                               authorityTag, generation, ok);
        if not ok then
            return NULL_TAG;
        end if;
        return call (dest => candidatePID,
                     msg => stampedRequest (msg, authorityTag),
                     expectedGeneration => generation, deadlineMs => deadlineMs,
                     oneWay => oneWay);
    end capCall;

    ---------------------------------------------------------------------------
    -- capCallWithHandles (CALL or SEND with a Transfer_List)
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
         refusedAt  : out Capability_Transfer.Handle_Count) return MessageTag
    is
        mypid : constant ProcessID := PerCPUData.getCurrentPID;
        me    : constant ThreadID := PerCPUData.getCurrentThread;
        page  : System.Address := System.Null_Address;
        tag   : MessageTag;
        asked : Message := msg;
    begin
        words := (others => 0);
        replyCount := 0;
        answered := False;
        met := False;
        refusal := 0;
        refusedAt := 0;
        if mypid = NO_PROCESS or else Capability_ABI.Claims_Kernel_Flags (msg.tag.ipc)
          or else (oneWay and then capacity > 0)
        then
            refusal := Capability_ABI.Refusal_Word (Capability_ABI.Invalid_Argument);
            return NULL_TAG;
        end if;
        -- An entry that may not be sent (not current, not Grant for a copy,
        -- bound to this process: review HC-2) refuses the call at that
        -- entry before any target is looked at; the meeting checks again,
        -- under both table locks, what is current then.
        if count > 0 then
            declare
                listed  : Capability_Transfer.Entry_Array
                  with Import, Address => entries;
                checked : Process_Capabilities.Transfers.Check_Result;
            begin
                Spinlocks.enterCriticalSection (tableLock (mypid));
                checked := Process_Capabilities.Transfers.Check_Batch
                  (proctab(mypid).caps, listed, count);
                Spinlocks.exitCriticalSection (tableLock (mypid));
                if not checked.OK then
                    refusal := Capability_ABI.Refusal_Word (checked.Why);
                    refusedAt := checked.At_Entry;
                    return NULL_TAG;
                end if;
            end;
        end if;
        if capacity > 0 then
            Transfer_Bundles.Allocate_Call (proctab(mypid).memoryAccount, capacity, page);
            if page = System.Null_Address then
                refusal := Capability_ABI.Refusal_Word (Capability_ABI.Out_Of_Memory);
                return NULL_TAG;
            end if;
        end if;
        -- The handles stay in this table, usable, until the meeting moves
        -- them (all or none, both tables locked): nothing is staged. The
        -- reply's handles go into slots reserved now (holdSlots).
        Spinlocks.enterCriticalSection (mailtab(mypid).lock);
        if capacity > 0 then
            declare
                held : Boolean;
                why  : Unsigned_64;
            begin
                setHeldLocked (me, capacity, held, why);
                if not held then
                    Spinlocks.exitCriticalSection (mailtab(mypid).lock);
                    Transfer_Bundles.Release (page);
                    refusal := why;
                    return NULL_TAG;
                end if;
            end;
        end if;
        threadtab (me).callEntries := entries;
        threadtab (me).callCount := count;
        threadtab (me).callMet := False;
        threadtab (me).callAnswered := False;
        threadtab (me).callTransfer := page;
        Spinlocks.exitCriticalSection (mailtab(mypid).lock);

        asked.tag.ipc.Accepts_Capability := capacity > 0;
        tag := capCall (handle, asked, deadlineMs, oneWay);

        Spinlocks.enterCriticalSection (mailtab(mypid).lock);
        threadtab (me).callEntries := System.Null_Address;
        threadtab (me).callCount := 0;
        threadtab (me).callTransfer := System.Null_Address;
        met := threadtab (me).callMet;
        refusal := threadtab (me).callRefusal;
        refusedAt := threadtab (me).callRefusedAt;
        if page /= System.Null_Address then
            declare
                P : Transfer_Bundles.Call_Page with Import, Address => page;
            begin
                -- Answered: a server's reply (whatever its label) or the
                -- kernel's (a deadline, the server gone); otherwise refused
                -- before delivery.
                answered := P.Answered or else tag /= NULL_TAG;
                if answered then
                    replyCount := P.Reply_Count;
                    for K in 1 .. replyCount loop
                        words (K) := Process_Capabilities.Tables.To_Word (P.Handles (K));
                    end loop;
                end if;
            end;
        else
            answered := threadtab (me).callAnswered or else tag /= NULL_TAG;
        end if;
        Spinlocks.exitCriticalSection (mailtab(mypid).lock);
        Transfer_Bundles.Release (page);
        return tag;
    end capCallWithHandles;

    ---------------------------------------------------------------------------
    -- capSubmit
    ---------------------------------------------------------------------------
    function capSubmit (handle  : Unsigned_64;
                        msg     : Message;
                        token   : Unsigned_64) return Boolean
    is
        candidatePID : ProcessID;
        authorityTag : Capabilities.Authority_Tag;
        generation   : Capabilities.Generation;
        ok           : Boolean;
    begin
        if Capability_ABI.Claims_Kernel_Flags (msg.tag.ipc) then
            return False;
        end if;
        resolveEndpointHandle (PerCPUData.getCurrentPID, handle, candidatePID,
                               authorityTag, generation, ok);
        if not ok then
            return False;
        end if;
        return submitResolvedEndpoint (dest  => candidatePID,
                       msg   => stampedRequest (msg, authorityTag),
                       token => token,
                       expectedGeneration => generation);
    end capSubmit;


    -- Caller holds Process.lock. A thread that ends with a call handed to
    -- it (IPC-003) and never taken fails that caller's wait, as a queued
    -- synchronous send does when its receiver dies.
    procedure failHandoff (tid : ThreadID) is
        s : ThreadID;
    begin
        if threadtab (tid).handoffValid then
            s := threadtab (tid).handoffItem.senderThread;
            if threadtab (tid).handoffItem.kind = RING_SYNC and then s /= NO_THREAD
               and then Call_Sequences.Accepts
                          (threadtab (s).state = WAITINGFORREPLY,
                           threadtab (s).callSequence,
                           threadtab (tid).handoffItem.callSequence)
            then
                threadtab (s).replyMsg := ENDED_REPLY;
                ready (s);
            end if;
            threadtab (tid).handoffValid := False;
            threadtab (tid).handoffItem := NULL_RING_ENTRY;
        end if;
    end failHandoff;

    -- Caller holds Process.lock. Wake the thread a synchronous reply
    -- capability answers, if it is still waiting: nobody will answer it
    -- (its server is dying, or dropped or displaced the reply). ended: a
    -- waiting caller was woken.
    procedure failReplyWaiter (cap : Capabilities.Capability; ended : out Boolean) is
        waiterPID : ProcessID;
        waiter    : ThreadID;
    begin
        ended := False;
        if cap.capType = Capabilities.CAP_REPLY and then
           cap.object.param = NO_REQUEST_ID
        then
            replyTargetOf (cap, waiterPID, waiter);
            -- Only the call this capability answers (the caller may have
            -- timed out and be waiting on another).
            if waiter /= NO_THREAD and then
               Call_Sequences.Accepts
                 (threadtab (waiter).state = WAITINGFORREPLY,
                  threadtab (waiter).callSequence, cap.authorityTag)
            then
                threadtab (waiter).replyMsg := ENDED_REPLY;
                ready (waiter);
                ended := True;
            end if;
        end if;
    end failReplyWaiter;

    procedure failReplyWaiter (cap : Capabilities.Capability) is
        ignored : Boolean;
    begin
        failReplyWaiter (cap, ignored);
    end failReplyWaiter;

    -- Name and PID, for the REPLY-ENDED serial line.
    function describe (pid : ProcessID) return String is
        name : constant ProcessName := proctab (pid).name;
        stop : Natural := name'First - 1;
    begin
        for i in name'Range loop
            exit when name (i) = ASCII.NUL;
            if name (i) /= ' ' then stop := i; end if;
        end loop;
        return name (name'First .. stop) & " pid" & Integer'Image (Integer (pid));
    end describe;

    procedure endReply (cap : Capabilities.Capability; replier : ProcessID;
                        reason : Reply_End)
    is
        ignore : Boolean;
    begin
        endReplyNoted (cap, replier, reason, ignore);
    end endReply;

    -- Caller holds mailtab(lockedPID).lock, the submitter's of the
    -- asynchronous request cap answers: its pending entry and reserved
    -- completion slot (rechecked here, as replyCap does: teardown closes
    -- it before the generation can advance). ended: it was cancelled now.
    procedure cancelAsyncLocked (cap : Capabilities.Capability; replier : ProcessID;
                                 lockedPID : ProcessID; ended : out Boolean)
    is
        waiterPID : ProcessID;
        waiter    : ThreadID;
        token     : Unsigned_64;
        submitter : ThreadID;
    begin
        ended := False;
        replyTargetOf (cap, waiterPID, waiter);
        if waiterPID = lockedPID and then not mailtab(lockedPID).closed then
            findAndRemovePending
              (waiterPID, replier, cap.object.param, token, submitter, ended);
            if ended then
                enqueueCompletion
                  (owner => waiterPID,
                   item => (requestId => cap.object.param, token => token,
                            msg => NULL_MESSAGE,
                            from => Process_Identities.To_Word (identityOf (replier)),
                            status => COMPLETION_CANCELLED, valid => True,
                            reserved => (others => 0)),
                   thread => submitter,
                   success => ended);
                if not ended then
                    raise ProcessException with "Missing reserved completion slot";
                end if;
                wakeNotifyWaiters (waiterPID);
                wakeActivityWaiters (waiterPID);
            end if;
        end if;
    end cancelAsyncLocked;

    procedure endReplyNoted (cap : Capabilities.Capability; replier : ProcessID;
                             reason : Reply_End; ended : out Boolean)
    is
        waiterPID : ProcessID;
        waiter    : ThreadID;
        lockedPID : ProcessID;
    begin
        ended := False;
        if cap.capType /= Capabilities.CAP_REPLY then
            return;
        end if;
        if cap.object.param = NO_REQUEST_ID then
            Spinlocks.enterCriticalSection (lock);
            failReplyWaiter (cap, ended);
            Spinlocks.exitCriticalSection (lock);
        else
            replyTargetOf (cap, lockedPID, waiter);
            if lockedPID = NO_PROCESS then
                return;
            end if;
            Spinlocks.enterCriticalSection (mailtab(lockedPID).lock);
            cancelAsyncLocked (cap, replier, lockedPID, ended);
            Spinlocks.exitCriticalSection (mailtab(lockedPID).lock);
        end if;
        -- Visible (IPC-000 rule 11): a server that receives again before
        -- answering, or whose thread exits owing a reply, is named.
        -- An undelivered request is said by endUndelivered, within its
        -- console bound.
        if ended and then reason /= Reply_Closed and then reason /= Reply_Undelivered then
            replyTargetOf (cap, waiterPID, waiter);
            TextIO.println
              ("REPLY-ENDED: " & describe (replier) & " -> " &
               (if waiterPID = NO_PROCESS then "?" else describe (waiterPID)) &
               (if reason = Reply_Displaced then " displaced by a receive"
                else " holder thread exited") &
               (if cap.object.param = NO_REQUEST_ID then " (call)" else " (async)"));
        end if;
    end endReplyNoted;

    procedure closeReplyHandle (holder : ProcessID; word : Unsigned_64; result : out Unsigned_64) is
        found     : Process_Capabilities.Found;
        cap       : Capabilities.Capability;
        removed   : Capabilities.Capability;
        lockedPID : ProcessID;
        waiter    : ThreadID;
        ended     : Boolean;

        -- Caller holds holder's table lock: drop the handle if it is still
        -- the one looked up (the same word names the same entry).
        procedure drop is
        begin
            Process_Capabilities.Close (proctab (holder).caps, word, removed, result);
        end drop;
    begin
        Spinlocks.enterCriticalSection (tableLock (holder));
        found := Process_Capabilities.Find_Any (proctab (holder).caps, word);
        Spinlocks.exitCriticalSection (tableLock (holder));
        if not found.OK then
            result := Capability_ABI.Refusal_Word (found.Why);
            return;
        end if;
        cap := found.Cap;
        if cap.object.param = NO_REQUEST_ID then
            -- The table (level 4), then Process.lock (6): the waiter is
            -- answered in the hold that drops the handle.
            Spinlocks.enterCriticalSection (tableLock (holder));
            drop;
            if result = 0 then
                Spinlocks.enterCriticalSection (lock);
                failReplyWaiter (cap, ended);
                Spinlocks.exitCriticalSection (lock);
            end if;
            Spinlocks.exitCriticalSection (tableLock (holder));
            return;
        end if;
        replyTargetOf (cap, lockedPID, waiter);
        if lockedPID = NO_PROCESS then
            -- Its submitter is gone: nobody to tell.
            Spinlocks.enterCriticalSection (tableLock (holder));
            drop;
            Spinlocks.exitCriticalSection (tableLock (holder));
            return;
        end if;
        -- The submitter's mailbox lock (level 3) is held from before the
        -- drop (under the table lock, 4) until the request is cancelled.
        Spinlocks.enterCriticalSection (mailtab(lockedPID).lock);
        Spinlocks.enterCriticalSection (tableLock (holder));
        drop;
        Spinlocks.exitCriticalSection (tableLock (holder));
        if result = 0 then
            cancelAsyncLocked (cap, holder, lockedPID, ended);
        end if;
        Spinlocks.exitCriticalSection (mailtab(lockedPID).lock);
    end closeReplyHandle;

    procedure endUndelivered (from : ProcessID; closed : Natural) is
        package Reports renames Undelivered_Reports;
        use type Reports.Outcome;
        me  : constant ThreadID := PerCPUData.getCurrentThread;
        pid : constant ProcessID := PerCPUData.getCurrentPID;
        now : constant Reports.Milliseconds := Time.msTicks;
        owed : Capabilities.Capability;
        lost : Unsigned_64;
        answered : Boolean;
        print : Boolean;
        carried : Reports.Loss_Count;
    begin
        -- The reply slot is the receive's, under the mailbox lock.
        Spinlocks.enterCriticalSection (mailtab(pid).lock);
        Capabilities.Operations.replaceReplyCap
          (slot => threadtab (me).replyCap, incoming => Capabilities.NULL_CAPABILITY,
           displaced => owed);
        Spinlocks.exitCriticalSection (mailtab(pid).lock);
        -- A caller waiting for the answer is answered Ended now.
        endReplyNoted (owed, pid, Reply_Undelivered, answered);
        -- Every loss is counted; its line is printed within the bound.
        Spinlocks.enterCriticalSection (mailtab(pid).lock);
        mailtab(pid).undelivered := mailtab(pid).undelivered + 1;
        lost := mailtab(pid).undelivered;
        Reports.Note (mailtab(pid).undeliveredLines, now, print, carried);
        Spinlocks.exitCriticalSection (mailtab(pid).lock);
        if not print then
            return;
        end if;
        declare
            owedReply : constant Boolean := owed.capType = Capabilities.CAP_REPLY;
            call : constant Boolean := owedReply and then owed.object.param = NO_REQUEST_ID;
            outcome : constant Reports.Outcome :=
              Reports.Classify (Reply_Owed => owedReply, Answered => answered);
        begin
            TextIO.println
              ("UNDELIVERED: " & describe (pid) & " could not be given " &
               (if call then "a call" elsif owedReply then "an asynchronous request"
                else "a one-way message") &
               " from " & (if from = NO_PROCESS then "the kernel" else describe (from)) &
               " (receive buffer unwritable): " &
               (if outcome = Reports.Caller_Answered then
                  (if call then "its caller was answered REPLY_ENDED"
                   else "its submitter was told COMPLETION_CANCELLED")
                elsif outcome = Reports.Caller_Gave_Up then
                  "its caller had already stopped waiting"
                else "nobody will hear of it") &
               (if closed > 0 then "; closed" & closed'Image & " handle(s) it brought" else "") &
               ";" & lost'Image & " so far" &
               (if carried > 0 then ";" & carried'Image & " earlier not printed" else ""));
        end;
    end endUndelivered;

    -- The process whose caller leaves E next (E not empty).
    function nextProcess (E : Endpoints.Endpoint) return ProcessID is
      (ProcessID (Endpoints.Next_Process (E)));

    procedure takeWaiter (E : Endpoints.Endpoint; T : out Endpoints.Waiter) is
        P : constant ProcessID := nextProcess (E);
    begin
        Spinlocks.enterCriticalSection (proctab (P).listSlotLock);
        Endpoints.Take (E, T);
        Spinlocks.exitCriticalSection (proctab (P).listSlotLock);
    end takeWaiter;

    procedure refuseStaleWaiter (E : Endpoints.Endpoint; T : out Endpoints.Waiter) is
        P : constant ProcessID := nextProcess (E);
    begin
        Spinlocks.enterCriticalSection (proctab (P).listSlotLock);
        Endpoints.Refuse_Stale (E, T);
        Spinlocks.exitCriticalSection (proctab (P).listSlotLock);
    end refuseStaleWaiter;

    procedure cancelWaiter (E : Endpoints.Endpoint; T : Endpoints.Waiter) is
        P : constant ProcessID := processOf (ThreadID (T));
    begin
        Spinlocks.enterCriticalSection (proctab (P).listSlotLock);
        Endpoints.Cancel (E, T);
        Spinlocks.exitCriticalSection (proctab (P).listSlotLock);
    end cancelWaiter;

    procedure endWaitingCaller (t : ThreadID) is
    begin
        threadtab (t).replyMsg := ENDED_REPLY;
        threadtab (t).callDeadlineActive := False;
        ready (t);
    end endWaitingCaller;

    procedure retireThread (tid : ThreadID) is
        pid : constant ProcessID := processOf (tid);
        owed : Capabilities.Capability;
        -- Closes of dropped replies' handles, finished once no lock is held.
        closes : Object_Closes.Followup := Object_Closes.Nothing;
    begin
        Spinlocks.enterCriticalSection (mailtab(pid).lock);
        Capabilities.Operations.replaceReplyCap
          (slot => threadtab (tid).replyCap,
           incoming => Capabilities.NULL_CAPABILITY,
           displaced => owed);
        -- Its receive page and reserved slots (it takes no more handles).
        Transfer_Bundles.Release (threadtab (tid).recvPage);
        threadtab (tid).recvPage := System.Null_Address;
        threadtab (tid).recvCapacity := 0;
        if threadtab (tid).heldSlots > 0 then
            declare
                held : Boolean;
                why  : Unsigned_64;
            begin
                setHeldLocked (tid, 0, held, why);
            end;
        end if;
        Spinlocks.enterCriticalSection (lock);
        failHandoff (tid);
        Spinlocks.exitCriticalSection (lock);
        -- Its outstanding requests are cancelled, never handed to a
        -- sibling: a later reply finds no pending request and fails.
        declare
            kept : Natural := 0;
            item : CompletionEntry;
            found : Boolean;
            removed : Capabilities.Capability;
            closed : Unsigned_64;
        begin
            for r in 0 .. proctab(pid).numPending - 1 loop
                if proctab(pid).pendingRequests(r).thread /= tid then
                    proctab(pid).pendingRequests(kept) := proctab(pid).pendingRequests(r);
                    kept := kept + 1;
                end if;
            end loop;
            for r in kept .. MAX_PENDING_ASYNC - 1 loop
                proctab(pid).pendingRequests(r) := NO_PENDING;
            end loop;
            proctab(pid).numPending := kept;
            loop
                dequeueCompletion (pid, tid, item, found, strict => True);
                exit when not found;
                -- A dropped reply that moved a handle here (review LC-3):
                -- no word of it reaches the program, so it is closed, not
                -- left counted and unreachable. Only the kernel sets the
                -- flag (sanitizedReply).
                if item.msg.tag.ipc.Capability_Transferred
                  and then Capability_ABI.Is_Handle_Word (item.msg.authorityTag)
                then
                    Spinlocks.enterCriticalSection (tableLock (pid));
                    Process_Capabilities.Close
                      (proctab(pid).caps, item.msg.authorityTag, removed, closed);
                    -- Its object is told in this hold (a memory object
                    -- counts it out); the frames of a release are freed
                    -- below, once the mailbox lock is released. A Wait
                    -- handle's or a reply's follow-up is not run here
                    -- (their locks come before the mailbox lock): S2b's
                    -- slice 3 gives them one-hold forms.
                    if closed = 0 then
                        Object_Closes.Closed_Locked (pid, removed, closes);
                    end if;
                    Spinlocks.exitCriticalSection (tableLock (pid));
                end if;
            end loop;
        end;
        Spinlocks.exitCriticalSection (mailtab(pid).lock);
        Object_Closes.Finish (closes);
        -- The reply this thread owed: its caller learns now. The main
        -- thread's exit ends the process, whose teardown answers every
        -- request it owed (TARGET_DIED for asynchronous ones).
        if tid /= mainThreadOf (pid) or else owed.object.param = NO_REQUEST_ID then
            endReply (owed, pid, Reply_Holder_Exited);
        end if;
    end retireThread;

    procedure retireMailboxes (pid : ProcessID) is
        -- Callers woken Ended per hold of the endpoint's lock.
        End_Chunk : constant := 16;
        t : ThreadID;
    begin
        for p in ProctabRange loop
            Spinlocks.enterCriticalSection (mailtab(p).lock);
            -- The dying table is walked below (its reply capabilities).
            if p = pid then
                Spinlocks.enterCriticalSection (tableLock (pid));
            end if;
            Spinlocks.enterCriticalSection (lock);
            if p = pid or else proctab(p).admitted then
                t := mainThreadOf (pid);
                while t /= NO_THREAD loop
                    -- A call it was waiting to make at p's endpoint goes.
                    if Endpoints.Waits_At (Endpoints.Waiter (t), Endpoints.Endpoint (p)) then
                        cancelWait (t);
                    end if;
                    Queues.detach (mailtab(p).recvQueue, t);
                    Queues.detach (mailtab(p).activityQueue, t);
                    t := threadtab (t).nextSibling;
                end loop;
                if p /= pid then
                    -- Remove old sender identities before the PID can be
                    -- reused and before a receiver can mint a reply cap:
                    -- the dead sender's rings at p go.
                    forgetSender (p, pid);
                end if;
            end if;
            if p = pid then
                --  Wake processes blocked on our mailbox (recvQueue); our
                --  endpoint ends (its waiters wake Ended below, in chunks).
                drainMailQueues : declare
                    stuck : ThreadID;
                begin
                    Endpoints.Close (Endpoints.Endpoint (pid));

                    --  Drain recvQueue: threads waiting to RECEIVE from dying process
                    loop
                        exit when Queues.isEmpty (mailtab(pid).recvQueue);
                        Queues.dequeue (mailtab(pid).recvQueue, stuck);
                        threadtab (stuck).replyMsg := NULL_MESSAGE;
                        ready (stuck);
                    end loop;
                    loop
                        exit when Queues.isEmpty (mailtab(pid).activityQueue);
                        Queues.dequeue (mailtab(pid).activityQueue, stuck);
                        ready (stuck);
                    end loop;

                    --  The dying process's own event/completion waiters.
                    loop
                        exit when Queues.isEmpty (mailtab(pid).notifyQueue);
                        Queues.dequeue (mailtab(pid).notifyQueue, stuck);
                    end loop;

                    --  Calls handed to its threads and never taken.
                    drainHandoffs : declare
                        t : ThreadID := mainThreadOf (pid);
                    begin
                        while t /= NO_THREAD loop
                            failHandoff (t);
                            t := threadtab (t).nextSibling;
                        end loop;
                    end drainHandoffs;
                end drainMailQueues;

                --  Wake threads waiting for a reply from the dying process:
                --  its threads' current and deferred reply capabilities.
                wakeWaiters : declare
                    w : ThreadID := mainThreadOf (pid);
                begin
                    for slot in 0 .. Process_Capabilities.Tables.High_Water
                                       (proctab(pid).caps) - 1
                    loop
                        if Process_Capabilities.Tables.Is_Live_At (proctab(pid).caps, slot) then
                            failReplyWaiter (Process_Capabilities.Tables.Item_At
                                               (proctab(pid).caps, slot));
                        end if;
                    end loop;
                    while w /= NO_THREAD loop
                        failReplyWaiter (threadtab (w).replyCap);
                        threadtab (w).replyCap := Capabilities.NULL_CAPABILITY;
                        w := threadtab (w).nextSibling;
                    end loop;
                end wakeWaiters;

                --  Clear stale mailbox state
                freeQueues (pid);
                mailtab(pid).nextReceiveLane := Queued_Messages;

                --  Clear completion queue and pending requests
                --  In place: a whole-queue aggregate is a 5.8 KiB temporary.
                declare
                    queue : CompletionQueue renames completionTab(pid).C.all;
                begin
                    if queue.slots /= null then
                        clearCompletionSlots (queue.slots.all);
                    end if;
                    queue.head := 0;
                    queue.tail := 0;
                    queue.count := 0;
                end;
                proctab(pid).pendingRequests :=
                    (others => NO_PENDING);
                proctab(pid).numPending := 0;
                proctab(pid).requestSequence := IPC_Request_Ids.Initial_Sequence;
                proctab(pid).irqNotificationPending := False;
                proctab(pid).irqPendingVectors := (others => 0);
                proctab(pid).kernelNoticePending := False;
                t := mainThreadOf (pid);
                while t /= NO_THREAD loop
                    threadtab (t).receiveDeadlineActive := False;
                    threadtab (t).waitsForIPCActivity := False;
                    threadtab (t).receiveDeadlineMs := 0;
                    threadtab (t).receiveDeadlineReceiver := NO_PROCESS;
                    t := threadtab (t).nextSibling;
                end loop;

            else
                if proctab(p).admitted and then threadOf (p).state /= INVALID and then p /= pid then
                    declare
                        writeIdx : Natural := 0;
                        cq       : CompletionQueue renames completionTab(p);
                    begin
                        for r in 0 .. proctab(p).numPending - 1 loop
                            if proctab(p).pendingRequests(r).dest /= pid then
                                if writeIdx /= r then
                                    proctab(p).pendingRequests(writeIdx) :=
                                        proctab(p).pendingRequests(r);
                                end if;
                                writeIdx := writeIdx + 1;
                            else
                                if cq.count >= COMPLETION_QUEUE_SIZE then
                                    raise ProcessException with "Missing reserved completion slot";
                                end if;
                                cq.slots.ring(cq.tail) :=
                                    (requestId =>
                                        proctab(p).pendingRequests(r)
                                            .requestId,
                                     token =>
                                        proctab(p).pendingRequests(r)
                                            .token,
                                     msg       => NULL_MESSAGE,
                                     from      => Process_Identities.To_Word (identityOf (pid)),
                                     status    => COMPLETION_TARGET_DIED,
                                     valid     => True,
                                     reserved  => (others => 0));
                                cq.slots.owners(cq.tail) :=
                                    proctab(p).pendingRequests(r).thread;
                                cq.tail := (cq.tail + 1) mod
                                    COMPLETION_QUEUE_SIZE;
                                cq.count := cq.count + 1;
                                noteQueued (p, Readiness_Publication.Completions);
                                wakeActivityWaitersLocked (p);
                                wakeNotifyWaitersLocked (p);
                            end if;
                        end loop;
                        proctab(p).numPending := writeIdx;
                        for r in writeIdx .. MAX_PENDING_ASYNC - 1 loop
                            proctab(p).pendingRequests(r) :=
                                NO_PENDING;
                        end loop;
                    end;
                end if;
            end if;
            Spinlocks.exitCriticalSection (lock);
            if p = pid then
                Spinlocks.exitCriticalSection (tableLock (pid));
            end if;
            Spinlocks.exitCriticalSection (mailtab(p).lock);
        end loop;
        -- The endpoint ended (no caller can wait at it any more): every
        -- caller still waiting wakes Ended, a chunk per hold of its lock.
        loop
            Spinlocks.enterCriticalSection (mailtab(pid).lock);
            Spinlocks.enterCriticalSection (lock);
            for k in 1 .. End_Chunk loop
                exit when Endpoints.Is_Empty (Endpoints.Endpoint (pid));
                declare
                    stuck : Endpoints.Waiter;
                begin
                    takeWaiter (Endpoints.Endpoint (pid), stuck);
                    threadtab (ThreadID (stuck)).replyMsg := ENDED_REPLY;
                    threadtab (ThreadID (stuck)).callDeadlineActive := False;
                    ready (ThreadID (stuck));
                end;
            end loop;
            declare
                done : constant Boolean := Endpoints.Is_Empty (Endpoints.Endpoint (pid));
            begin
                Spinlocks.exitCriticalSection (lock);
                Spinlocks.exitCriticalSection (mailtab(pid).lock);
                exit when done;
            end;
        end loop;
        -- Calls its threads were making with handles (IPC-013 H1): the
        -- handles still in flight go with the table, and the call and list
        -- pages are returned (review MC-2: the list page too, or a thread
        -- that never returns from its call would keep it charged). The
        -- threads are off CPU and never resume, so no call ends them.
        Spinlocks.enterCriticalSection (mailtab(pid).lock);
        t := mainThreadOf (pid);
        while t /= NO_THREAD loop
            Transfer_Bundles.Release (threadtab (t).callTransfer);
            threadtab (t).callTransfer := System.Null_Address;
            Transfer_Bundles.Release (threadtab (t).callList);
            threadtab (t).callList := System.Null_Address;
            threadtab (t).callEntries := System.Null_Address;
            threadtab (t).callCount := 0;
            Transfer_Bundles.Release (threadtab (t).recvPage);
            threadtab (t).recvPage := System.Null_Address;
            threadtab (t).recvCapacity := 0;
            -- Its reservations went with the table (Release_All).
            threadtab (t).heldSlots := 0;
            t := threadtab (t).nextSibling;
        end loop;
        Spinlocks.exitCriticalSection (mailtab(pid).lock);
    end retireMailboxes;


    ---------------------------------------------------------------------------
    -- Shared futexes (IPC-010)
    ---------------------------------------------------------------------------

    procedure resolveSharedWord
      (pid        : ProcessID;
       slot       : Unsigned_64;
       offset     : Unsigned_64;
       generation : out Unsigned_32;
       address    : out Unsigned_64;
       owner      : out ProcessID;
       ownerAddress : out Unsigned_64;
       ok         : out Boolean)
    is
        value : Grant_Pointer;
        base : System.Address := System.Null_Address;
        bytes : Unsigned_64;
        use type System.Address;
    begin
        generation := 0;
        address := 0;
        owner := NO_PROCESS;
        ownerAddress := 0;
        ok := False;
        if pid = NO_PROCESS or else slot = 0
          or else slot > Unsigned_64 (Memory_Grants.Global_Slot'Last)
          or else offset mod 4 /= 0
        then
            return;
        end if;
        Spinlocks.enterCriticalSection (grantLock);
        value := grantFor (Memory_Grants.Global_Slot (slot));
        if value /= null and then Memory_Grants.Is_Active (value.lifecycle)
          and then not Memory_Grants.Is_Revocation_Pending (value.lifecycle)
          and then not value.lifeEnded and then value.numPages > 0
        then
            -- Either party of this life of the grant, through its own
            -- mapping of it.
            if value.granterPID = pid and then value.granterIdentity = identityOf (pid) then
                base := value.granterAddr;
            elsif value.granteePID = pid and then value.granteeIdentity = identityOf (pid) then
                base := value.granteeAddr;
            end if;
            bytes := Unsigned_64 (value.numPages) * Memory_Grants.Page_Size;
            if base /= System.Null_Address and then offset < bytes then
                generation := Unsigned_32 (value.generation);
                address := Unsigned_64 (System.Storage_Elements.To_Integer (base)) + offset;
                owner := value.granterPID;
                ownerAddress := Unsigned_64 (System.Storage_Elements.To_Integer (value.granterAddr))
                  + offset;
                ok := True;
            end if;
        end if;
        Spinlocks.exitCriticalSection (grantLock);
    end resolveSharedWord;

    function sharedLifeLive (slot, generation : Unsigned_32) return Boolean is
        value : Grant_Pointer;
        live : Boolean := False;
    begin
        if slot = 0 or else Unsigned_64 (slot) > Unsigned_64 (Memory_Grants.Global_Slot'Last) then
            return False;
        end if;
        Spinlocks.enterCriticalSection (grantLock);
        value := grantFor (Memory_Grants.Global_Slot (slot));
        live := value /= null and then Unsigned_32 (value.generation) = generation
          and then Memory_Grants.Is_Active (value.lifecycle)
          and then not Memory_Grants.Is_Revocation_Pending (value.lifecycle)
          and then not value.lifeEnded;
        Spinlocks.exitCriticalSection (grantLock);
        return live;
    end sharedLifeLive;

end Process.IPC;
