-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- A model of the bound-notification window (IPC revision 2, S2b; PLAN-V2
-- 1.3): a ReplyRecv on an endpoint by a thread with a bound notification,
-- racing a Wake of that notification and a Call to that endpoint.
--
-- @description
-- The receive looks at the notification's bits under the notification
-- lock and finds them empty; it releases that lock, then takes the
-- endpoint lock and, in the same hold (with Process.lock inside it), either
-- meets a queued caller, or sees the bound-ring flag and looks again, or
-- becomes blocked. The notification lock is never held with the endpoint
-- lock (the lock order puts notification before endpoint, and the receive
-- needs them one after the other).
--
-- A Wake sets the bits under the notification lock and, after releasing
-- it, rings the bound thread under Process.lock only (the flag and the
-- blocked state are both under Process.lock, and the receive's Block
-- step holds it): a blocked thread is woken to look again; any other gets
-- the flag.
--
-- A Call takes the endpoint lock: it meets the thread if it is blocked
-- there, and otherwise queues.
--
-- Each procedure below is one critical section, so any interleaving of the
-- three parties is a sequence of these steps. Invariant holds initially
-- and every step keeps it (proved, level 2), so it holds in every
-- interleaving, both orders of the Wake against the receive's two steps
-- included, and the Call meeting the thread while the ring is on its way.
-- Lemma_Settled proves what that means once no step is left:
--   * nothing lost: the receiver is never left blocked while the
--     notification has bits, or while a caller is queued;
--   * nothing twice: the one Wake is delivered at most once, and if it is
--     not delivered by this receive its bits are still in the object, where
--     the next receive's first step finds them (they are never cleared but
--     by delivery);
--   * one item: the receive returns with the notification or the call,
--     not both.
--
-- One Wake and one Call is enough: more Wakes coalesce into the same bits,
-- and further callers only queue.
--
-- Revoke (stored authority): the binding records the generation of the
-- Wait right that made it, and both the receive's look and the Wake's
-- ring check it. A Revoke of the notification, at any point, cuts the
-- binding: from then on nothing is delivered through it and it rings
-- nobody (Late stays 0). The bits stay in the object for a holder of a
-- current right. Before a Revoke, everything above holds.
-------------------------------------------------------------------------------
package Bound_Window with SPARK_Mode is

    type Receiver_Step is
      (Looking,          -- about to look at the bits (first, or again)
       Looked_Empty,     -- found them empty, the notification lock released
       Blocked,          -- blocked receiving at the endpoint
       Woken,            -- woken by the ring: will look again
       Got_Notification, -- returned with the notification's bits
       Got_Call);        -- returned with the call
    type Waker_Step is (Not_Yet, Bits_Set, Rung);
    type Caller_Step is (Not_Yet, Queued, Met);
    subtype Count is Natural range 0 .. 1;

    type State is record
        R     : Receiver_Step := Looking;
        W     : Waker_Step := Not_Yet;
        C     : Caller_Step := Not_Yet;
        -- The notification has bits (under its lock).
        Bits  : Boolean := False;
        -- The thread's bound-ring flag (under Process.lock).
        Flag  : Boolean := False;
        -- What the receive returned with.
        Notifications : Count := 0;
        Calls         : Count := 0;
        -- The notification was revoked: the binding's generation is stale.
        Revoked : Boolean := False;
        -- Deliveries or rings through the binding after the Revoke.
        Late    : Count := 0;
    end record;

    Initial : constant State := (others => <>);

    function Invariant (S : State) return Boolean is
      (-- Nothing reaches the thread through a revoked binding.
       S.Late = 0
       -- The one Wake is delivered, or its bits are still there: never both,
       -- never lost.
       and then S.Notifications + (if S.Bits then 1 else 0) = (if S.W = Not_Yet then 0 else 1)
       and then (S.Notifications = 1) = (S.R = Got_Notification)
       and then (S.Calls = 1) = (S.C = Met)
       and then (S.C = Met) = (S.R = Got_Call)
       -- Only a ring sets the flag.
       and then (if S.Flag then S.W = Rung)
       -- A blocked receiver has no call to take.
       and then (if S.R = Blocked then S.C /= Queued)
       -- Before a Revoke: a blocked receiver has nothing to take (the bits,
       -- if any, have a ring still coming, and the flag is clear).
       and then (if S.R = Blocked and then not S.Revoked then
                   (not S.Bits or else S.W = Bits_Set) and then not S.Flag)
       -- Rung bits not yet delivered: the receiver will look again, or has
       -- the flag that makes it look again, or returned with the call
       -- holding the flag (the bits wait for its next receive, which looks
       -- first).
       and then (if S.W = Rung and then S.Bits and then not S.Revoked then
                   S.R in Looking | Woken
                   or else (S.R in Looked_Empty | Got_Call and then S.Flag)));

    -- The receiver: one look at the bits (notification lock).
    function Can_Look (S : State) return Boolean is (S.R in Looking | Woken);
    procedure Look (S : in out State)
      with Pre  => Invariant (S) and then Can_Look (S),
           Post => Invariant (S);

    -- The receiver: meet, look again, or block, in one endpoint-lock hold
    -- (Process.lock inside it for the flag).
    function Can_Block (S : State) return Boolean is (S.R = Looked_Empty);
    procedure Block (S : in out State)
      with Pre  => Invariant (S) and then Can_Block (S),
           Post => Invariant (S);

    -- The Wake: the bits (notification lock).
    function Can_Signal (S : State) return Boolean is (S.W = Not_Yet);
    procedure Signal (S : in out State)
      with Pre  => Invariant (S) and then Can_Signal (S),
           Post => Invariant (S);

    -- The Wake: the ring (Process.lock only).
    function Can_Ring (S : State) return Boolean is (S.W = Bits_Set);
    procedure Ring (S : in out State)
      with Pre  => Invariant (S) and then Can_Ring (S),
           Post => Invariant (S);

    -- The Call (endpoint lock).
    function Can_Call (S : State) return Boolean is (S.C = Not_Yet);
    procedure Call (S : in out State)
      with Pre  => Invariant (S) and then Can_Call (S),
           Post => Invariant (S);

    -- The notification's Revoke (its own lock): may come at any point.
    function Can_Revoke (S : State) return Boolean is (not S.Revoked);
    procedure Revoke (S : in out State)
      with Pre  => Invariant (S) and then Can_Revoke (S),
           Post => Invariant (S) and then S.Revoked;

    -- Settled: every party but a Revoke that may never come is done.
    function Settled (S : State) return Boolean is
      (not Can_Look (S) and then not Can_Block (S) and then not Can_Signal (S)
       and then not Can_Ring (S) and then not Can_Call (S));

    -- Once every party has done all it does. The receiver is never left
    -- blocked, and nothing came through a revoked binding (Late = 0);
    -- with a Revoke the receiver may have had only the call. Without a
    -- Revoke, exactly one item, as above.
    procedure Lemma_Settled (S : State)
      with Ghost,
           Pre  => Invariant (S) and then Settled (S),
           Post => S.Late = 0
                   and then S.R /= Blocked
                   and then (if not S.Revoked then
                   S.R in Got_Notification | Got_Call
                   and then S.Notifications + S.Calls = 1
                   and then (if S.R = Got_Notification then S.C = Queued)
                   and then (if S.R = Got_Call then S.Bits and then S.Flag));

end Bound_Window;
