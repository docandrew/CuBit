-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Endpoint objects (IPC revision 2, S2b; PLAN-V2 12.3, 12.6): what a
-- capability to a created endpoint may do, and how Revoke and the end of
-- its receive right change that. The records live in an Object_Table
-- instance (Process.Created_Endpoints), each under its own lock, the
-- endpoint lock (PLAN-V2 1.3, level 3).
--
-- @description
-- A created endpoint has a Life, the generation it was created with, and
-- a Gen, the generation of its current send capabilities:
-- * Create: Gen = Life = the slot's ledger generation + 1, so every life
--   of a slot starts above every generation an earlier life had, and no
--   capability carries generation 0 (S2's "do not check").
-- * The receive right (CAP_ENDPOINT_RECV) names the Life. Revoke never
--   changes it, so a Revoke never cuts the server off; only the end does.
-- * A send capability (CAP_ENDPOINT) names the Gen at its minting
--   (Stamp). Revoke sets Gen to the next ledger generation (New_Gen =
--   Gen + 1, after the caller's Object_Table.Invalidate): every send
--   capability of the old generation is stale at once, O(1).
-- * The end (the receive right closed, or its holder gone): Ended. No
--   capability of any generation is authorised again.
--
-- Check answers, in this order: Ended (the endpoint ended, or the
-- capability is from an earlier life of the slot: an earlier life is never
-- answered Revoked); Revoked (this life, an older generation); Authorised.
--
-- Default endpoints (a process's own, id = PID) are not these records:
-- they keep the process generation and are never revoked (PLAN-V2 12.3).
--
-- Proved (level 2, tests/endpoint-objects):
-- * a stale, earlier-life or ended capability is never authorised;
-- * an earlier life's capability is Ended, never Revoked;
-- * Revoke changes only Gen, and to exactly New_Gen; the receive right
--   stays authorised; every send capability minted before is Revoked;
-- * End changes only Ended, and then nothing is authorised;
-- * generations never go back; Life <= Gen always (Valid).
-------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package Endpoint_Objects with SPARK_Mode is

    -- Object_Table's generation, plus one (the kernel's handles never
    -- carry 0).
    subtype Generation is Unsigned_32;
    No_Generation : constant Generation := 0;

    type Endpoint is record
        Life  : Generation := No_Generation;
        Gen   : Generation := No_Generation;
        Ended : Boolean := True;
    end record;

    -- A record that has been created: a life, and Gen not below it.
    function Valid (E : Endpoint) return Boolean is
      (E.Life /= No_Generation and then E.Life <= E.Gen);

    type Use_Result is (Authorised, Revoked, Ended_Endpoint);

    -- What a send capability stamped Cap_Gen may do at E now.
    function Check (E : Endpoint; Cap_Gen : Generation) return Use_Result is
      (if E.Ended or else Cap_Gen < E.Life then Ended_Endpoint
       elsif Cap_Gen /= E.Gen then Revoked
       else Authorised)
    with Post => (Check'Result = Authorised) = (not E.Ended and then Cap_Gen = E.Gen
                                                and then Cap_Gen >= E.Life);

    -- What a receive right of life Right_Life may do at E now (Revoke,
    -- Mint_Send, ReplyRecv): only the end, or another life, stops it.
    function Check_Receive (E : Endpoint; Right_Life : Generation) return Use_Result is
      (if E.Ended or else Right_Life /= E.Life then Ended_Endpoint else Authorised);

    -- A queued caller stamped Caller_Gen may be met now (checked at every
    -- Take, not only by Revoke's walk).
    function May_Meet (E : Endpoint; Caller_Gen : Generation) return Boolean is
      (Check (E, Caller_Gen) = Authorised);

    -- The generation a send capability minted now is stamped with.
    function Stamp (E : Endpoint) return Generation is (E.Gen)
    with Pre  => Valid (E),
         Post => (if not E.Ended then Check (E, Stamp'Result) = Authorised);

    -- A new life: Gen = Life.
    procedure Create (E : out Endpoint; Life : Generation)
      with Pre  => Life /= No_Generation,
           Post => E = (Life => Life, Gen => Life, Ended => False)
                   and then Valid (E)
                   and then Check (E, Life) = Authorised
                   and then (for all G in Generation =>
                               (if G < Life then Check (E, G) = Ended_Endpoint));

    -- Revoke through the receive right (the caller checked Check_Receive
    -- and advanced the ledger, which gave New_Gen).
    procedure Revoke (E : in out Endpoint; New_Gen : Generation)
      with Pre  => Valid (E) and then not E.Ended
                   and then E.Gen < Generation'Last and then New_Gen = E.Gen + 1,
           Post => E = (E'Old with delta Gen => New_Gen)
                   and then Valid (E)
                   and then Check_Receive (E, E.Life) = Authorised
                   and then Check (E, New_Gen) = Authorised
                   -- every send capability minted before is stale, and an
                   -- earlier life's still Ended
                   and then (for all G in Generation =>
                               (if G /= New_Gen then not May_Meet (E, G)))
                   and then (for all G in Generation =>
                               (if G >= E.Life and then G < New_Gen
                                then Check (E, G) = Revoked))
                   and then E.Gen > E'Old.Gen;

    -- The receive right closed, or its holder ended: the endpoint ends for
    -- good. Its waiters are drained by the caller (Endpoints, in chunks).
    procedure End_Endpoint (E : in out Endpoint)
      with Pre  => Valid (E),
           Post => E = (E'Old with delta Ended => True)
                   and then (for all G in Generation =>
                               Check (E, G) = Ended_Endpoint
                               and then Check_Receive (E, G) = Ended_Endpoint);

    -- E's id may be released (Object_Table.Release) once it has ended and
    -- nobody waits at it (Empty: Endpoints.Is_Empty, its rings and its
    -- receiver queue).
    function Releasable (E : Endpoint; Empty : Boolean) return Boolean is
      (E.Ended and then Empty);

end Endpoint_Objects;
