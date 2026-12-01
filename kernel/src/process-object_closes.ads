-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary The kernel's one answer to "a capability left its table":
-- whatever its object must do about it, by kind (IPC revision 2).
--
-- @description
-- CLOSE_HANDLE is Close_Handle. Every other site that removes a capability
-- from a table for good while it holds that table's lock (a dropped
-- reply's moved handle) calls Closed_Locked in the same hold, then Finish
-- once it holds no lock. A move is not a close: the capability lives on in
-- another table.
--
-- The contract, for every arm of Close_Handle (DESIGN-CHECKLIST class M: a thread may be
-- stopped and reaped wherever it leaves the CPU): the drop and the end
-- happen in one hold; or the drop records the pending end, in that hold, in
-- a record the closer's teardown sees, the closer completes it, and the
-- teardown's Release_Held completes whatever is left. An end is then
-- finished exactly once: never twice, never not at all (window models W9
-- for memory, W10 for the recorded form). Each arm, and its record:
--   CAP_ENDPOINT_RECV        Created_Endpoints.Close_Handle: the drop under
--                            the endpoint's lock, the end in that hold.
--   CAP_NOTIFICATION_OBJECT  Notifications.Close_Handle: the drop under the
--                            object's lock, the end in that hold.
--   CAP_REPLY                IPC.closeReplyHandle: the drop, then the
--                            caller's answer, in one held lock.
--   CAP_MEMORY               the drop under the table lock, counted out under
--                            the object's lock inside it (4 -> 5a); a release
--                            is recorded in that hold on the object's own
--                            record: Freeing, on the closer's Pending owner
--                            list. The closer frees the frames after the
--                            locks (Memory_Objects.Drain); its teardown's
--                            Memory_Objects.Release_Held hands them to the
--                            reaper, which resumes them.
--   any other kind           a plain close.
-- Closed_Locked (a site already holding the table lock) has only the memory
-- arm: the other arms' locks come before the table lock. So the contract
-- above does NOT hold yet for the other kinds at such a site: today the one
-- site is Process.IPC.retireThread's dropped reply handle (process-ipc.adb,
-- the moved handle of a reply nobody takes), where a moved CAP_ENDPOINT_RECV
-- or notification Wait handle is closed with no end, as before S3a path 1.
-- Their one-hold forms there are S2b's slice 3 (review F2, tracked by the
-- coordinator).
-------------------------------------------------------------------------------
pragma Ada_2022;
with Capabilities;

package Process.Object_Closes is

    -- CLOSE_HANDLE: word in holder's table. result: 0, or a refusal word.
    procedure Close_Handle (holder : ProcessID; word : Unsigned_64; result : out Unsigned_64);

    -- What a Closed_Locked close leaves to do once no lock is held.
    type Followup is private;
    Nothing : constant Followup;

    -- cap (at word) was just removed from pid's table, in this hold of tableLock (pid).
    procedure Closed_Locked (pid : ProcessID; word : Unsigned_64;
                             cap : Capabilities.Capability;
                             F : in out Followup);

    -- No lock held.
    procedure Finish (F : Followup);

private
    type Followup is record
        Pid   : ProcessID := NO_PROCESS;
        Drain : Boolean := False;
    end record;
    Nothing : constant Followup := (others => <>);
end Process.Object_Closes;
