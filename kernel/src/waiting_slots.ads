-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Waiting slots (IPC revision 2, S2b): for each process, which endpoint
-- each of its threads waits at as a caller, and which of them represents
-- the process there. They replace the (endpoint x process) table of queue
-- heads, which grows as E x P, with one word per thread slot.
--
-- @description
-- A process has Slots words, one per thread slot
-- (Readiness_Publication.Maximum_Threads). Slot K holds the endpoint
-- thread K waits at (No_Endpoint when it waits at none) and whether K is
-- the process's representative there: its oldest waiting thread, the one
-- in that endpoint's ring (Endpoints). The order of the others stays in
-- Endpoint_Lists' intrusive queue behind the representative.
--
-- Locking: an entry naming E changes only under E's lock. A thread's own
-- slot is set when it joins E, and cleared when it leaves E. A successor's
-- Rep mark is set when its representative leaves E. So under E's lock
-- every entry naming E is stable, and no entry for another endpoint can
-- start or stop naming E: Find_Rep needs no per-process lock.
--
-- Stored authority: an entry is not an authority (the caller's send
-- capability generation is kept with the caller and checked at the
-- meeting, Endpoint_Objects.May_Meet). It names an endpoint only while the
-- thread waits there, and the endpoint's id is released only when no
-- caller waits (Endpoint_Objects.Releasable), so an entry never names a
-- later endpoint in the same slot.
--
-- Cost: Find_Rep scans the joining caller's own process's Slots words, a
-- bounded loop with no pointers and no hashing. Another process waits for
-- at most that scan, one join by a full process.
--
-- Proved (level 2, tests/waiting-slots): Valid is kept. At most one
-- representative per endpoint per process, and every waiting thread's
-- endpoint has one. Find_Rep finds it, or proves no thread of the
-- process waits there; Join and Leave change only the slots they name.
-------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package Waiting_Slots with SPARK_Mode is

    Slots : constant := 128;
    subtype Slot is Natural range 0 .. Slots - 1;
    subtype Slot_Or_None is Integer range -1 .. Slots - 1;
    None : constant Slot_Or_None := -1;

    -- An endpoint object id (Endpoint_Objects); 0 is none.
    type Endpoint_Ref is new Unsigned_32;
    No_Endpoint : constant Endpoint_Ref := 0;

    type Waiting is record
        Endpoint : Endpoint_Ref := No_Endpoint;
        Rep      : Boolean := False;
    end record;
    Idle : constant Waiting := (Endpoint => No_Endpoint, Rep => False);

    type Slot_Array is array (Slot) of Waiting;

    function Waits_At (A : Slot_Array; K : Slot; E : Endpoint_Ref) return Boolean is
      (E /= No_Endpoint and then A (K).Endpoint = E);

    function Is_Rep (A : Slot_Array; K : Slot; E : Endpoint_Ref) return Boolean is
      (Waits_At (A, K, E) and then A (K).Rep);

    function Has_Rep (A : Slot_Array; E : Endpoint_Ref) return Boolean is
      (for some K in Slot => Is_Rep (A, K, E));

    function Valid (A : Slot_Array) return Boolean is
      ((for all K in Slot => (if A (K).Rep then A (K).Endpoint /= No_Endpoint))
       -- one representative per endpoint
       and then (for all J in Slot =>
                   (for all K in Slot =>
                      (if J /= K and then A (J).Rep and then A (K).Rep
                       then A (J).Endpoint /= A (K).Endpoint)))
       -- every endpoint a thread waits at has one
       and then (for all K in Slot =>
                   (if A (K).Endpoint /= No_Endpoint then Has_Rep (A, A (K).Endpoint))));

    -- The representative of this process at E, or None: then no thread of
    -- the process waits at E.
    function Find_Rep (A : Slot_Array; E : Endpoint_Ref) return Slot_Or_None
      with Pre  => Valid (A) and then E /= No_Endpoint,
           Post => (if Find_Rep'Result = None then
                      (for all K in Slot => not Waits_At (A, K, E))
                    else Is_Rep (A, Find_Rep'Result, E));

    -- Thread K joins E: as the representative when none of its process
    -- waits there (Find_Rep was None), else behind it.
    procedure Join (A : in out Slot_Array; K : Slot; E : Endpoint_Ref)
      with Pre  => Valid (A) and then E /= No_Endpoint and then A (K) = Idle,
           Post => Valid (A)
                   and then A (K) = (Endpoint => E, Rep => not Has_Rep (A'Old, E))
                   and then (for all J in Slot => (if J /= K then A (J) = A'Old (J)));

    -- Thread K leaves the endpoint it waits at (taken, timed out, ended).
    -- A representative hands over to Successor, its process's next waiting
    -- thread there (from Endpoint_Lists' queue), or None when it was the
    -- only one.
    procedure Leave (A : in out Slot_Array; K : Slot; Successor : Slot_Or_None)
      with Pre  => Valid (A) and then A (K).Endpoint /= No_Endpoint
                   and then (if not A (K).Rep then Successor = None)
                   and then (if A (K).Rep and then Successor = None then
                               (for all J in Slot =>
                                  (if J /= K then A (J).Endpoint /= A (K).Endpoint)))
                   and then (if Successor /= None then
                               Successor /= K
                               and then A (Successor).Endpoint = A (K).Endpoint),
           Post => Valid (A)
                   and then A (K) = Idle
                   and then (if Successor /= None then
                               A (Successor) = (Endpoint => A'Old (K).Endpoint, Rep => True))
                   and then (for all J in Slot =>
                               (if J /= K and then J /= Successor then A (J) = A'Old (J)));

end Waiting_Slots;
