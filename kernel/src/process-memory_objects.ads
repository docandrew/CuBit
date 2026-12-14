-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary Memory objects (IPC revision 2, S3a): the kernel's table of
-- memory objects, their frames, and the Calls on them (Memory_Object_ABI).
--
-- @description
-- Each object's rules are Memory_Objects (proved, tests/memory-objects);
-- this unit holds them in an Object_Table, one spinlock each, and names them
-- by (slot, generation) in CAP_MEMORY handles. The object's generation is
-- the slot ledger's plus one: every advance of it (an End, later Revoke) is
-- mirrored by Object_Table.Invalidate under the object's lock, so a reused
-- slot's first generation is newer than every handle of the old object.
--
-- Teardown races (S3A-DESIGN.md revision c, window model W9). A system
-- call runs with interrupts off (the FMASK MSR); its thread leaves the CPU,
-- and becomes reapable once its process stops, only where it blocks or at
-- an Interrupt_Windows point. Every piece of frame work in flight is held
-- by the object's record, which is on a list of a process whose teardown
-- finishes it:
--   Building  Create's record, on the creator's Running list: the frames
--             it recorded (each allocated, bound to the creator's charge and
--             recorded in one stretch with no window), and the reservation's
--             unbound part;
--   Active    a published object, on its creator's Created list (none once
--             the creator has exited);
--   Freeing   a released object, on its releaser's Pending list (unclaimed)
--             or Running list (a thread of it frees the frames, each free
--             and the cursor's step in one stretch).
-- The record outlives its frames: once released, no current capability and
-- no attached mapping can reach them (MO-1), and the record is the state the
-- teardown resumes from; only then is it released (Object_Table.Release).
--
-- Who pays. The frames and index pages are charged to the creator's memory
-- account (one reservation at Create, each frame bound to it, refunded as it
-- is freed). Create's zeroing is the creating thread's time, Close's freeing
-- the closing thread's, and an exit's the retirement worker's reaper, a
-- chunk of Reap_Chunk's budget per turn between the processes it reclaims;
-- all of it runs with no lock held and an interrupt window at most every
-- Interrupt_Windows.Interval_Us. ownersLock is one global leaf lock, held
-- O(1) (review F4: watch it in the A/B benchmark gate).
--
-- Lock order (PLAN-V2 1.3, S3A-DESIGN.md 7): a table lock (4), then one
-- object lock (5a), then the owner lists' lock or Object_Table's (5b); the
-- account ledger and the buddy allocator only with no lock of this unit
-- held.
-------------------------------------------------------------------------------
pragma Ada_2022;
with Capabilities;
with Trust_Domains;

package Process.Memory_Objects is

    -- Once, at boot (Process.setup), before any other operation.
    procedure Setup;

    -- Quiescent point and page reclamation (Object_Table).
    procedure Quiescent (cpu : Natural);
    procedure Reclaim;

    -- Kernel_Object_Calls: Create on the caller's own CAP_PROCESS handle.
    procedure Create_Call (caller : ProcessID; cap : Capabilities.Capability;
                           request : Message; reply : out Message);

    -- Kernel_Object_Calls: a Call on a CAP_MEMORY handle (handle is the
    -- caller's handle word, so Map/Unmap/Adopt/Unadopt/Revoke can rewrite it
    -- in place through Memory_Objects.In_Place).
    procedure Call (caller : ProcessID; handle : Unsigned_64; cap : Capabilities.Capability;
                    request : Message; reply : out Message);

    -- cap, a CAP_MEMORY capability (at handle word handle), was just removed
    -- from pid's table, in this hold of tableLock (pid) (Process.Object_Closes):
    -- count it out now, detach any mapping, and queue any adoption refund.
    -- If its object's frames are to be released, the record goes to pid's
    -- Pending list in the same hold; Drain (pid) finishes them.
    procedure Closed_Locked (pid : ProcessID; handle : Unsigned_64;
                             cap : Capabilities.Capability);

    -- A CAP_MEMORY copy just entered a table (deriveCap, or Transfer_Direct
    -- Copy), under the table lock(s): count it in the object (MO.Copy_Counted).
    procedure Copy_Counted_Locked (cap : Capabilities.Capability);

    -- A CAP_MEMORY handle just moved from fromPid (oldHandle) to toPid
    -- (newHandle) in Transfer_Direct, under lockTables (fromPid, toPid):
    -- re-attach any adoption record to (toPid, newHandle).
    procedure Moved_Locked (fromPid, toPid : ProcessID;
                            oldHandle, newHandle : Unsigned_64;
                            cap : Capabilities.Capability);

    -- Finish detached mappings, swap any marked mappings of ended objects,
    -- refund pending adoption charges, and free released objects on pid's
    -- Pending list, with no lock held (a thread of pid, after its close).
    procedure Drain (pid : ProcessID);

    -- Process teardown (the retirement worker), every thread of pid
    -- stopped, before its table is released and its account closes: (1)
    -- every record on pid's Running and Pending lists to the reaper, which
    -- frees it from where it stopped; (2) close every memory handle in pid's
    -- table; (3) the creator's exit for every object on pid's Created list.
    -- Its releases go to the reaper: no frame is freed here, so no exit's
    -- reclamation waits behind another's frames (review F1). Deferred: some
    -- of them are charged to pid's account, which they refund when the
    -- reaper frees them. No lock held.
    -- Known false alarm (review LOW): when another process holds a moved
    -- root and is mid-Close (its Running list) as the creator exits, the
    -- creator's charge is still bound to those frames, and reclaimProcess's
    -- "account still charged" line prints for it, though the closer (or its
    -- own exit) refunds it.
    procedure Release_Held (pid : ProcessID; deferred : out Boolean);

    -- The retirement worker: work queued for the reaper, and one chunk of
    -- it (at most Reap_Budget_Frames frames, no lock held, windows as
    -- ever). Only the worker queues and reaps, so it reads Reap_Pending
    -- under Process.lock before it sleeps with no lost wakeup.
    function Reap_Pending return Boolean;
    procedure Reap_Chunk;

    -- True while any pinned (DMA-wrapping) memory object created by pid has
    -- not yet finished unpinning its frames. Process.Teardown checks this
    -- before retiring pid's DMA allocations so a peer closing a shared handle
    -- concurrently with pid's exit cannot race BuddyAllocator.free.
    function Pinned_Active (pid : ProcessID) return Boolean;

    -- Trust Domain membrane & teardown hooks (CTX-001, TD-4 & TD-5):
    -- Membrane_Info reads the object's Owner_Domain, Owner_Epoch, and Sealed
    -- state under E.Lock (order 5a; safe under tableLock order 4).
    procedure Membrane_Info
      (cap              : Capabilities.Capability;
       live             : out Boolean;
       owner_domain     : out Trust_Domains.Domain_Slot;
       owner_epoch      : out Trust_Domains.Domain_Epoch;
       sealed_export_ro : out Boolean);

    -- Forcibly ends every Active memory object whose Owner_Domain is in
    -- affected (overriding broker adoption via MO.End_For_Domain_Teardown),
    -- marks all attached mappings, and swaps/TLB-shoots them synchronously.
    procedure End_Domain_Objects
      (caller   : ProcessID;
       affected : Trust_Domains.Subtree_Mask);

    -- Copy Bytes from a caller's readable Active CAP_MEMORY handle into a
    -- contiguous kernel buffer Dest (used by Kernel_Upgrade Stage).
    procedure Copy_Out
      (Caller : ProcessID;
       Handle : Unsigned_64;
       Dest   : System.Address;
       Bytes  : Unsigned_64;
       OK     : out Boolean);

    -- Hot-swap state snapshot (SEC_MEMORY_OBJECTS): preserves Object_Table,
    -- Map_Table, Adopt_Table, zeroFrame, owner/holder lists, and window sets.
    function Hot_Swap_State_Bytes return Unsigned_64;
    procedure Export_Hot_Swap_State
      (Dest      : System.Address;
       Max_Bytes : Unsigned_64;
       Written   : out Unsigned_64);
    procedure Adopt_Hot_Swap_State
      (Src   : System.Address;
       Bytes : Unsigned_64;
       OK    : out Boolean);

end Process.Memory_Objects;
