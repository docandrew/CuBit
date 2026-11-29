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
-- the closing thread's, and the exit release the retirement worker's; all of
-- it runs with no lock held and an interrupt window at most every
-- Interrupt_Windows.Interval_Us.
--
-- Lock order (PLAN-V2 1.3, S3A-DESIGN.md 7): a table lock (4), then one
-- object lock (5a), then the owner lists' lock or Object_Table's (5b); the
-- account ledger and the buddy allocator only with no lock of this unit
-- held.
-------------------------------------------------------------------------------
pragma Ada_2022;
with Capabilities;

package Process.Memory_Objects is

    -- Once, at boot (Process.setup), before any other operation.
    procedure Setup;

    -- Quiescent point and page reclamation (Object_Table).
    procedure Quiescent (cpu : Natural);
    procedure Reclaim;

    -- Kernel_Object_Calls: Create on the caller's own CAP_PROCESS handle.
    procedure Create_Call (caller : ProcessID; cap : Capabilities.Capability;
                           request : Message; reply : out Message);

    -- Kernel_Object_Calls: a Call on a CAP_MEMORY handle.
    procedure Call (caller : ProcessID; cap : Capabilities.Capability;
                    request : Message; reply : out Message);

    -- cap, a CAP_MEMORY capability, was just removed from pid's table, in
    -- this hold of tableLock (pid) (Process.Object_Closes): count it out
    -- now. If its object's frames are to be released, the record goes to
    -- pid's Pending list in the same hold; Drain (pid) frees them.
    procedure Closed_Locked (pid : ProcessID; cap : Capabilities.Capability);

    -- Free the frames of every released object on pid's Pending list, with
    -- no lock held (a thread of pid, after its close).
    procedure Drain (pid : ProcessID);

    -- Process teardown (the retirement worker), every thread of pid
    -- stopped, before its table is released and its account closes: (1)
    -- finish every record on pid's Running and Pending lists, from where it
    -- stopped; (2) close every memory handle in pid's table; (3) the
    -- creator's exit for every object on pid's Created list. No lock held.
    procedure Release_Held (pid : ProcessID);

end Process.Memory_Objects;
