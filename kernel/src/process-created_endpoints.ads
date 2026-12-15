-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary Created endpoints and single-guard rendezvous IPC (IPC revision 2,
-- E7b; PLAN-V2): every endpoint in the system lives in this Object_Table
-- (Reserved_Last => 0, ids 1 .. Endpoint_ABI.Max_Endpoint_Id). There are no
-- default mailboxes or kernel message queues.
--
-- @description
-- Lock order (strictly ascending, never reversed):
--   1. Wait_Timers.heapLocks (cpu)
--   2. Process.Notifications E.Lock
--   3. Process.Created_Endpoints E.Lock (one endpoint at a time)
--   3b. Process.ipcLocks (tid) (one thread at a time; static, never zeroed)
--   3c. Process.admissionLock (pid, ascending)
--   4. Process.tableLock (pid, ascending)
--   5. Charges / Memory_Objects / grantLock / reportLock (leaves)
--   6. Process.lock
--   7. proctab(pid).listSlotLock / ready queue locks
--
-- Receive rights (CAP_ENDPOINT_RECV) carry RIGHT_READ only (never RIGHT_GRANT;
-- receive rights do not move yet, so E.Payer is always the creator).
-------------------------------------------------------------------------------
pragma Ada_2022;
with System;
with Capabilities;
with Capability_Transfer;
with Clock_Publication;
with Trust_Domains;
with Process.Charges;

package Process.Created_Endpoints is

    -- Once, at boot (Process.setup), before any other operation.
    procedure Setup;

    -- Quiescent point and page reclamation (Object_Table).
    procedure Quiescent (cpu : Natural);
    procedure Reclaim;

    -- Create pid's own endpoint during Process.create (before publish):
    -- charges 1 endpoint unit to pid, places CAP_ENDPOINT_RECV in
    -- proctab(pid).selfRecvHandle and CAP_ENDPOINT in proctab(pid).selfHandle,
    -- and records ownEndpointId / ownEndpointLife on proctab(pid).
    procedure Create_Own_Endpoint (pid : ProcessID; ok : out Boolean);

    -- Kernel_Object_Calls: Create (Endpoint_ABI.Create_Label) on the
    -- caller's own CAP_PROCESS handle.
    procedure Create_Call (caller : ProcessID; cap : Capabilities.Capability;
                           request : Message; reply : out Message);

    -- Kernel_Object_Calls: Mint_Send / Revoke on CAP_ENDPOINT_RECV.
    procedure Object_Call (caller : ProcessID; cap : Capabilities.Capability;
                           request : Message; reply : out Message);

    -- CLOSE_HANDLE of a CAP_ENDPOINT_RECV right: drop + end in one E.Lock hold.
    procedure Close_Handle (holder : ProcessID; word : Unsigned_64; result : out Unsigned_64);

    -- CLOSE_HANDLE of a saved CAP_REPLY handle: lock C.ipcLock(3b) -> tableLock(4),
    -- re-verify, drop handle, wake waiting caller with REPLY_ENDED (E1 HIGH-6).
    procedure Close_Saved_Reply (holder : ProcessID; word : Unsigned_64; result : out Unsigned_64);

    -- Process teardown: end every endpoint whose CAP_ENDPOINT_RECV pid holds.
    procedure Release_Held (pid : ProcessID);

    -- Interim grant & diagnostics interop (deleted in Series M):
    -- resolve a live created endpoint (id, gen) to its creator's PID and
    -- process generation under E.Lock (level 3).
    procedure Resolve_Creator
      (id   : Unsigned_64;
       gen  : Unsigned_32;
       pid  : out ProcessID;
       life : out Capabilities.Generation;
       ok   : out Boolean);

    -- Resolve a CAP_REPLY capability to the waiting caller thread and process.
    procedure Reply_Target_Of (cap : Capabilities.Capability;
                               pid : out ProcessID;
                               tid : out ThreadID);

    -- Reserve capacity handle slots in the calling thread's capability table.
    procedure Hold_Slots (capacity : Capability_Transfer.Handle_Count;
                          held     : out Boolean;
                          why      : out Unsigned_64);

    -- Plain Call / Send (no Transfer_List — IPC fast path).
    function Call_Plain (handle     : Unsigned_64;
                         msg        : Message;
                         deadlineUs : Clock_Publication.Microseconds;
                         oneWay     : Boolean := False) return MessageTag;

    -- Fastpath plain Forever Call (no Transfer_List, no timer, no dummyWords):
    -- returns the full reply message directly.
    procedure Call_Plain_Fast (handle : in  Unsigned_64;
                               msg    : in  Message;
                               reply  : out Message);

    -- Call / Send carrying a Transfer_List.
    function Call_Listed
        (handle     : Unsigned_64;
         msg        : Message;
         deadlineUs : Clock_Publication.Microseconds;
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

    -- Receive on a CAP_ENDPOINT_RECV handle (ReplyRecv 155 receive phase).
    -- When directWakee /= NO_THREAD (from Prepare_Reply_Current), hands this
    -- CPU straight to directWakee via handoffDirectLocked without touching the
    -- runqueue if this thread blocks, or readies it otherwise.
    procedure Receive_On_Endpoint
        (recvHandle     : in  Unsigned_64;
         deadlineUs     : in  Clock_Publication.Microseconds;
         capacity       : in  Capability_Transfer.Handle_Count;
         page           : in  System.Address;
         from           : out ProcessID;
         msg            : out Message;
         count          : out Capability_Transfer.Handle_Count;
         outcome        : out Recv_Outcome;
         directWakee    : in  ThreadID := NO_THREAD;
         directWakeeGen : in  Capabilities.Generation := 0);

    -- Save current un-saved CAP_REPLY into the calling process's table.
    procedure Save_Current (callerPID : ProcessID; retval : out Unsigned_64);

    -- Write the reply into the caller's thread slot and advance its sequence
    -- without acquiring Process.lock or enqueueing it on a runqueue; returns
    -- (wakee, wakeeGen) to be handed off directly in Receive_On_Endpoint.
    procedure Prepare_Reply_Current (callerPID : ProcessID;
                                     msg       : Message;
                                     wakee     : out ThreadID;
                                     wakeeGen  : out Capabilities.Generation;
                                     retval    : out Unsigned_64);

    -- Reply to the calling thread's current CAP_REPLY (plain or with handles).
    procedure Reply_Current (callerPID : ProcessID;
                             msg       : Message;
                             sync      : Boolean;
                             retval    : out Unsigned_64);

    procedure Reply_Current_With_Handles
        (callerPID : ProcessID;
         msg       : Message;
         entries   : in out Capability_Transfer.Entry_Array;
         count     : Capability_Transfer.Handle_Count;
         sync      : Boolean;
         refusedAt : out Capability_Transfer.Handle_Count;
         retval    : out Unsigned_64);

    -- Reply using a saved CAP_REPLY handle (plain or with handles).
    procedure Reply_Saved (callerPID : ProcessID;
                           handle    : Unsigned_64;
                           msg       : Message;
                           sync      : Boolean;
                           retval    : out Unsigned_64);

    procedure Reply_Saved_With_Handles
        (callerPID : ProcessID;
         handle    : Unsigned_64;
         msg       : Message;
         entries   : in out Capability_Transfer.Entry_Array;
         count     : Capability_Transfer.Handle_Count;
         sync      : Boolean;
         refusedAt : out Capability_Transfer.Handle_Count;
         retval    : out Unsigned_64);

    -- Request taken could not be written to receiver buffer: answer caller Ended.
    procedure End_Undelivered (from : ProcessID; closed : Natural);

    -- Bound notification signal wakeup (takes Process.lock (6) only).
    procedure Wake_Bound_Thread
      (t : ThreadID; Badge : Unsigned_64 := 0;
       fromIRQ : Boolean := False; urgent : Boolean := False);

    -- Process-level event wakeup (Process.Reports / grant notices; takes Process.lock (6) only).
    procedure Wake_Process_Event
      (pid : ProcessID; fromIRQ : Boolean := False; urgent : Boolean := False);

    -- Endpoint_Activity Wait_One (Notification_ABI) results and handler.
    Activity_Deadline : constant Unsigned_64 := 0;
    Activity_Work     : constant Unsigned_64 := 1;
    Activity_Event    : constant Unsigned_64 := 2;
    Activity_Closed   : constant Unsigned_64 := Unsigned_64'Last;

    procedure Wait_Activity
      (deadlineUs : Clock_Publication.Microseconds; takeEvent : Boolean;
       event : out Message; result : out Unsigned_64);

    -- Process.Wait_Timers callbacks (heapLocks (1) held).
    procedure Time_Out_Call (t : ThreadID);
    procedure Time_Out_Recv (t : ThreadID);

    -- Idempotent thread IPC cleanup (exitThread and Retire_Process).
    procedure Clean_Thread (t : ThreadID);

    -- Process teardown IPC cleanup: cancel timers, clean all threads, close
    -- saved CAP_REPLY handles (before Release_Held ends the process's endpoints).
    procedure Retire_Process (pid : ProcessID);

    -- Teardown charge-leak diagnostic.
    procedure Report_Orphans (who : Charges.Payer);

    -- Trust Domain hooks (CTX-001, called by Process.Domains):
    -- Re-homes an unstarted child's own endpoint to its bound Trust Domain.
    procedure Rehome_Own_Endpoint
      (pid     : ProcessID;
       domSlot : Trust_Domains.Domain_Slot;
       epoch   : Trust_Domains.Domain_Epoch);

    type Policy_Update_Result is
      (Policy_Updated,
       Policy_Invalid_Endpoint,
       Policy_Conflict);

    -- Sets Broker_Endpoint or Bridge_Endpoint policy on an existing endpoint
    -- under Trust_Domains.Can_Set_Endpoint_Policy (write-once / monotonic).
    procedure Set_Domain_Policy
      (Ep_Id             : Unsigned_64;
       Ep_Gen            : Unsigned_32;
       Kind              : Trust_Domains.Endpoint_Kind;
       Bridge_Peer       : Trust_Domains.Domain_Slot_Or_None;
       Result            : out Policy_Update_Result;
       Bridge_Peer_Epoch : Trust_Domains.Domain_Epoch := 1);

    -- Advances send generation & wakes all blocked callers with Revoked on
    -- every live endpoint owned by any domain in affected.
    procedure Revoke_Domain_Endpoints (affected : Trust_Domains.Subtree_Mask);

    -- Hot-swap state snapshot (SEC_ENDPOINTS): preserves Object_Table,
    -- Endpoint_Lists, and Endpoints arrays, and re-binds all per-endpoint locks.
    procedure Unlink_Receiver_If_Linked (me : ThreadID);

    function Hot_Swap_State_Bytes return Unsigned_64;
    procedure Export_Hot_Swap_State
      (Dest      : System.Address;
       Max_Bytes : Unsigned_64;
       Written   : out Unsigned_64);
    procedure Adopt_Hot_Swap_State
      (Src   : System.Address;
       Bytes : Unsigned_64;
       OK    : out Boolean);

end Process.Created_Endpoints;
