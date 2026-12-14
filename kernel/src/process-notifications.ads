-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary Notifications (IPC revision 2, S1): the kernel's table of
-- notification objects, the Wait and Wake system calls on them, and the
-- Calls that create, mint, bind and unbind them (Notification_ABI).
--
-- @description
-- Each object's rules are Notification_Objects (proved, with the two-level
-- fan-in model in tests/notifications); this unit holds them in an
-- Object_Table, one spinlock each, and names them by (slot, generation) in
-- CAP_NOTIFICATION_OBJECT handles.
--
-- Life and charge. Create makes an object charged to its creator, at most
-- Notification_ABI.Per_Process_Limit per process, and one Wait handle for
-- it (RIGHT_READ and RIGHT_REVOKE, no RIGHT_GRANT, so it is never copied;
-- no RIGHT_WRITE: Wake handles carry a badge and come from Mint_Wake).
-- The object lives while that handle does: closing it, or the holder's
-- exit, ends the object, its waiter returns Ended, and every Wake handle of
-- it answers Ended (its generation is gone). A binding is only as good as
-- the Wake handle that made it: a leaf's link names that handle's
-- generation, so after the root's Revoke or end the leaf's next Wake
-- unbinds it (the badge stays in the leaf) and answers Revoked or Ended.
-- Revoke keeps the bits, the charge and the owner's thread binding (which
-- names the object's life, kept by Revoke). So nothing is ever charged to a
-- dead process and there is no orphan. (The move of a Wait
-- right, with the charge, is S2's meeting.)
--
-- Wake takes the object's lock and, for a leaf, then its root's lock, one
-- after the other (never both), with no allocation: it is safe from
-- interrupt context. A binding racing a wake loses nothing: bits pending
-- in a leaf when it is bound are signalled to the root at the binding.
--
-- Lock order: a deadline heap lock (Process.Wait_Timers), then one
-- notification lock (two, in ascending slot order, only for Bind_Leaf),
-- then Process.lock or a mailbox lock. Handles are looked up under the
-- table lock before any object lock is taken.
-------------------------------------------------------------------------------
pragma Ada_2022;
with Capabilities;
with Clock_Publication;
with Trust_Domains;
with Process.Charges;

package Process.Notifications is

    -- Once, at boot (Process.setup), before any other operation.
    procedure Setup;

    -- Quiescent point and page reclamation (Object_Table).
    procedure Quiescent (cpu : Natural);
    procedure Reclaim;

    -- The system calls (Notification_ABI results).
    function wait
      (handle     : Unsigned_64;
       deadlineUs : Clock_Publication.Microseconds) return Unsigned_64;
    function wake (handle : Unsigned_64; urgent : Boolean := False) return Unsigned_64;

    -- Kernel_Object_Calls: a Call on a CAP_NOTIFICATION_OBJECT handle.
    procedure Call (caller : ProcessID; handle : Unsigned_64; cap : Capabilities.Capability;
                    request : Message; reply : out Message);

    -- Kernel_Object_Calls: Create on the caller's own CAP_PROCESS handle.
    procedure Create_Call (caller : ProcessID; cap : Capabilities.Capability;
                           request : Message; reply : out Message);

    -- CLOSE_HANDLE of word in holder's table. A Wait handle is dropped and
    -- its object ended in one hold of the object's lock, so no departure
    -- from the CPU (a preemption, a kill of the holder) falls between them
    -- and orphans the object (S1 follow-up, from S2b's slice 1 review); any
    -- other handle is a plain close. result: 0, or the refusal word. No
    -- lock held.
    procedure Close_Handle (holder : ProcessID; word : Unsigned_64; result : out Unsigned_64);

    -- Process teardown, before its table is released: end every object it
    -- holds the Wait right of. No lock held.
    procedure Release_Held (pid : ProcessID);

    -- Teardown found a charge left on who (TEARDOWN-CHARGE-LEAK): name each
    -- live object still charged to it, one console line each. Only on that
    -- failure: a walk of every object id, one object lock at a time.
    procedure Report_Orphans (who : Charges.Payer);

    -- Process.Wait_Timers: t's deadline came (its heap lock held).
    procedure Time_Out (t : ThreadID);

    -- Process.Wait_Timers.Cancel: t will not run again.
    procedure Cancel (t : ThreadID);

    -- SEC-027.6 (H6): revoke all notification objects owned by any domain in
    -- affected so cross-domain wakers stop immediately on domain teardown.
    procedure Revoke_Domain_Notifications (affected : Trust_Domains.Subtree_Mask);

    -- t exits or is reaped: its bound notification, if any, is unbound.
    procedure Unbind_Thread_Of (t : ThreadID);

    -- Kernel-internal target resolved from a CAP_NOTIFICATION_OBJECT Wake
    -- handle (IPC revision 2, E2): checked against the notification slot's
    -- live generation at signal time, safe to invoke from IRQ context with
    -- no lock held.
    type Target is record
        Bound : Boolean     := False;
        Id    : Unsigned_32 := 0;
        Gen   : Unsigned_32 := 0;
        Badge : Unsigned_64 := 0;
    end record;
    Unbound_Target : constant Target := (others => <>);

    -- Resolve a Wake handle (RIGHT_WRITE) in pid's table. Returns
    -- Unbound_Target when the handle is absent, wrong kind, or lacks
    -- RIGHT_WRITE / a non-zero badge.
    function Resolve_Wake (pid : ProcessID; handle : Unsigned_64) return Target;

    -- Signal T from kernel or IRQ context (non-blocking, no allocation).
    -- No-op when T is unbound or its notification has been revoked or ended.
    procedure Signal_Kernel (T : Target; From_IRQ : Boolean := False);

    -- Hot-swap state snapshot (SEC_NOTIFICATIONS).
    function Hot_Swap_State_Bytes return Unsigned_64;
    procedure Export_Hot_Swap_State
      (Dest      : System.Address;
       Max_Bytes : Unsigned_64;
       Written   : out Unsigned_64);
    procedure Adopt_Hot_Swap_State
      (Src   : System.Address;
       Bytes : Unsigned_64;
       OK    : out Boolean);

end Process.Notifications;
