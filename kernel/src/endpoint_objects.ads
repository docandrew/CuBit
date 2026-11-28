-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Endpoint objects (IPC revision 2, S2b): the per-endpoint state that says
-- what a capability to an endpoint may do, and how Revoke and the end of
-- the receive right change it. The records live in an Object_Table
-- instance (S1's, after the rebase), each with its own lock: the endpoint
-- lock (PLAN-V2 1.3, level 3).
--
-- @description
-- A send capability names (endpoint, generation). A use is authorised only
-- while the endpoint is open and the generation is current:
-- * Revoke advances the generation (stale: every other send capability to
--   the endpoint at once; the revoker's own is re-stamped), and changes
--   nothing else. Callers already taken keep their replies (PLAN-V2 12).
--   At the generation limit the endpoint cannot be revoked again
--   (Limit_Reached); it still works.
-- * The receive right is one, move-only (Capability_Derivation); closing
--   it, or its holder's end, ends the endpoint for good: no capability is
--   authorised afterwards, whatever its generation.
--
-- Stored authority (the S1 revoke-bypass lesson): whatever the kernel
-- keeps because a capability allowed it carries that capability's
-- generation, and the generation is checked again when it is used:
-- * a queued caller keeps its send capability's generation; the meeting
--   checks it (May_Meet), so a caller queued before a Revoke is never
--   taken, even before the eager wake reaches it;
-- * a copy (Mint_Send, any derivation) has its source's generation
--   (Capability_Derivation.Is_Derivation), and a kernel-minted grant
--   (sysmgr, Service_Registry, introductions of a default endpoint) is
--   stamped with the current one (Stamp); either is checked at each use;
-- * the waiting slots (Waiting_Slots) name an endpoint only while a
--   caller waits there; the endpoint's id is released only after its
--   waiters have left (Release's precondition), so a later endpoint in
--   that slot never inherits them.
-- Replies to calls already taken are the one deliberate exception
-- (PLAN-V2 12).
--
-- Proved (level 2, tests/endpoint-objects): a stale or ended capability
-- never authorises a call or a meeting; Revoke changes only the
-- generation and leaves the endpoint open; the endpoint is Ended exactly
-- when its receive right has closed; generations never go back; an id is
-- released only when ended and nobody waits.
-------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package Endpoint_Objects with SPARK_Mode is

    -- Object_Table's generation (S1: Unsigned_32, with a limit).
    subtype Generation is Unsigned_32;
    Generation_Limit : constant Generation := Generation'Last;

    Max_Waiters : constant := 2 ** 16;
    subtype Waiter_Count is Natural range 0 .. Max_Waiters;

    type Endpoint is record
        Gen          : Generation := 0;
        -- The receive right is still held (not closed, its holder alive).
        Receive_Live : Boolean := True;
        -- Callers queued here (each with its Waiting_Slots entry).
        Waiters      : Waiter_Count := 0;
    end record;

    function Ended (E : Endpoint) return Boolean is (not E.Receive_Live);

    -- What a send capability stamped Cap_Gen may do at E now.
    type Use_Result is (Authorised, Revoked, Ended_Endpoint);

    function Check (E : Endpoint; Cap_Gen : Generation) return Use_Result is
      (if Ended (E) then Ended_Endpoint
       elsif Cap_Gen /= E.Gen then Revoked
       else Authorised)
    with Post => (Check'Result = Authorised) = (not Ended (E) and then Cap_Gen = E.Gen);

    -- A queued caller stamped Caller_Gen may be taken (met) now: checked
    -- at the meeting, not only by Revoke's eager wake.
    function May_Meet (E : Endpoint; Caller_Gen : Generation) return Boolean is
      (Check (E, Caller_Gen) = Authorised);

    -- The generation a kernel-minted grant of E is stamped with.
    function Stamp (E : Endpoint) return Generation is (E.Gen)
    with Post => (if not Ended (E) then Check (E, Stamp'Result) = Authorised);

    type Revoke_Result is (Done, Stale, Is_Ended, Limit_Reached);

    -- Revoke through a send capability stamped Cap_Gen that holds
    -- RIGHT_REVOKE (the caller checked the right). Done: New_Gen is the
    -- revoker's re-stamped generation.
    procedure Revoke (E : in out Endpoint; Cap_Gen : Generation;
                      Result : out Revoke_Result; New_Gen : out Generation)
      with Post =>
             (case Result is
                when Done =>
                   Check (E'Old, Cap_Gen) = Authorised
                   and then E.Gen = E'Old.Gen + 1
                   and then E.Receive_Live = E'Old.Receive_Live
                   and then New_Gen = E.Gen
                   -- the old generation is stale now, the new one works
                   and then Check (E, Cap_Gen) = Revoked
                   and then Check (E, New_Gen) = Authorised
                   -- every caller queued, every copy and every grant made
                   -- before it is stale: not met, not authorised
                   and then (for all G in Generation =>
                               (if G /= New_Gen then not May_Meet (E, G)))
                   and then E.Waiters = E'Old.Waiters,
                when Stale =>
                   Check (E'Old, Cap_Gen) = Revoked and then E = E'Old,
                when Is_Ended =>
                   Ended (E'Old) and then E = E'Old,
                when Limit_Reached =>
                   Check (E'Old, Cap_Gen) = Authorised
                   and then E'Old.Gen = Generation_Limit and then E = E'Old)
             and then E.Gen >= E'Old.Gen;

    -- A caller stamped Caller_Gen joins E's queue (its Waiting_Slots entry
    -- is set in the same hold), or leaves it.
    procedure Join (E : in out Endpoint; Caller_Gen : Generation; Admitted : out Boolean)
      with Pre  => E.Waiters < Max_Waiters,
           Post => Admitted = May_Meet (E'Old, Caller_Gen)
                   and then E.Gen = E'Old.Gen and then E.Receive_Live = E'Old.Receive_Live
                   and then E.Waiters = E'Old.Waiters + (if Admitted then 1 else 0);
    procedure Leave (E : in out Endpoint)
      with Pre  => E.Waiters > 0,
           Post => E.Waiters = E'Old.Waiters - 1
                   and then E.Gen = E'Old.Gen and then E.Receive_Live = E'Old.Receive_Live;

    -- E's object id may be released (Object_Table.Release) only once it
    -- has ended and every waiter has left (been woken with Ended).
    function Releasable (E : Endpoint) return Boolean is
      (Ended (E) and then E.Waiters = 0);

    -- The receive right closed (or its holder ended): the endpoint ends.
    -- Its queued callers are woken with Ended by the caller (Endpoints'
    -- drain); its generation is left alone.
    procedure Close_Receive (E : in out Endpoint)
      with Post => Ended (E) and then E.Gen = E'Old.Gen and then E.Waiters = E'Old.Waiters
                   and then (for all G in Generation => Check (E, G) = Ended_Endpoint);

end Endpoint_Objects;
