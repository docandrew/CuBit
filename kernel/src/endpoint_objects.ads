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
-- Proved (level 2, tests/endpoint-objects): a stale or ended capability
-- never authorises a call; Revoke changes only the generation and leaves
-- the endpoint open; the endpoint is Ended exactly when its receive right
-- has closed; generations never go back.
-------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package Endpoint_Objects with SPARK_Mode is

    -- Object_Table's generation (S1: Unsigned_32, with a limit).
    subtype Generation is Unsigned_32;
    Generation_Limit : constant Generation := Generation'Last;

    type Endpoint is record
        Gen          : Generation := 0;
        -- The receive right is still held (not closed, its holder alive).
        Receive_Live : Boolean := True;
    end record;

    function Ended (E : Endpoint) return Boolean is (not E.Receive_Live);

    -- What a send capability stamped Cap_Gen may do at E now.
    type Use_Result is (Authorised, Revoked, Ended_Endpoint);

    function Check (E : Endpoint; Cap_Gen : Generation) return Use_Result is
      (if Ended (E) then Ended_Endpoint
       elsif Cap_Gen /= E.Gen then Revoked
       else Authorised)
    with Post => (Check'Result = Authorised) = (not Ended (E) and then Cap_Gen = E.Gen);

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
                   and then Check (E, New_Gen) = Authorised,
                when Stale =>
                   Check (E'Old, Cap_Gen) = Revoked and then E = E'Old,
                when Is_Ended =>
                   Ended (E'Old) and then E = E'Old,
                when Limit_Reached =>
                   Check (E'Old, Cap_Gen) = Authorised
                   and then E'Old.Gen = Generation_Limit and then E = E'Old)
             and then E.Gen >= E'Old.Gen;

    -- The receive right closed (or its holder ended): the endpoint ends.
    -- Its queued callers are woken with Ended by the caller (Endpoints'
    -- drain); its generation is left alone.
    procedure Close_Receive (E : in out Endpoint)
      with Post => Ended (E) and then E.Gen = E'Old.Gen
                   and then (for all G in Generation => Check (E, G) = Ended_Endpoint);

end Endpoint_Objects;
