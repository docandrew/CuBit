-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary Created endpoints (IPC revision 2, S2b slice 1; PLAN-V2 12.3,
-- 12.6): the kernel's table of endpoints made by Create, and their receive
-- rights' life and end.
--
-- @description
-- Each endpoint's rules are Endpoint_Objects (proved); this unit holds the
-- records in an Object_Table whose ids start above the default endpoints'
-- (1 .. Endpoint_ABI.Default_Endpoints, a process's own endpoint, id =
-- PID), one spinlock each (the endpoint lock, PLAN-V2 1.3 level 3). A
-- receive right (CAP_ENDPOINT_RECV) names (id, Life).
--
-- Charge. Create charges the caller one endpoint unit (Process.Charges),
-- at most Endpoint_ABI.Per_Process_Endpoints, and the record names the
-- payer as (PID, process generation). The charge follows the receive
-- right: until slice 3 lets the right move, the holder is its creator, and
-- the unit comes back to that payer when the endpoint is released, after
-- its end; a late refund never lands on a later process at the PID.
--
-- The end. Closing the receive right, or its holder's exit, ends the
-- endpoint (Endpoint_Objects.End_Endpoint) and releases its id once
-- nobody waits there. In this slice nothing can wait at a created
-- endpoint (no send capability is minted and no receive takes it yet), so
-- the release follows the end at once; slice 2 adds the drain.
--
-- Lock order: the charge lock (Process.Charges) is a leaf (level 5) and is
-- taken alone; an endpoint lock is taken alone, or before its holder's
-- table lock for the exit's re-check (E, then the table: levels 3, 4).
-------------------------------------------------------------------------------
pragma Ada_2022;
with Capabilities;
with Process.Charges;

package Process.Created_Endpoints is

    -- Once, at boot (Process.setup), before any other operation.
    procedure Setup;

    -- Quiescent point and page reclamation (Object_Table).
    procedure Quiescent (cpu : Natural);
    procedure Reclaim;

    -- Kernel_Object_Calls: Create (Endpoint_ABI.Create_Label) on the
    -- caller's own CAP_PROCESS handle.
    procedure Create_Call (caller : ProcessID; cap : Capabilities.Capability;
                           request : Message; reply : out Message);

    -- CLOSE_HANDLE of a receive right (word, in holder's table): the right
    -- is dropped and its endpoint ended in one endpoint-lock hold, so the
    -- endpoint is never left without its right (a kill or preemption
    -- between the two would orphan it). result: 0, or the refusal word.
    -- No lock held.
    procedure Close_Handle (holder : ProcessID; word : Unsigned_64; result : out Unsigned_64);

    -- Process teardown, before its table is released and after its
    -- threads' queued calls and receives were cancelled: end every
    -- endpoint whose receive right it holds. No lock held.
    procedure Release_Held (pid : ProcessID);

    -- Teardown found a charge left on who (TEARDOWN-CHARGE-LEAK): name each
    -- live endpoint still charged to it, one console line each. Only on
    -- that failure: a walk of every created id, one endpoint lock at a time.
    procedure Report_Orphans (who : Charges.Payer);

end Process.Created_Endpoints;
