-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- Waiting slots (IPC revision 2, S2b).
-------------------------------------------------------------------------------
pragma Ada_2022;

package body Waiting_Slots with SPARK_Mode is

    function Find_Rep (A : Slot_Array; E : Endpoint_Ref) return Slot_Or_None is
    begin
        for K in Slot loop
            if Is_Rep (A, K, E) then
                return K;
            end if;
            pragma Loop_Invariant (for all J in Slot'First .. K => not Is_Rep (A, J, E));
        end loop;
        -- No representative, so (Valid) no thread waits at E.
        pragma Assert (not Has_Rep (A, E));
        return None;
    end Find_Rep;

    -- X's representative in Old is still one in A when A changed only
    -- slots that were not it (K, and S when S is a slot).
    procedure Lemma_Rep_Kept (Old, A : Slot_Array; X : Endpoint_Ref; K : Slot; S : Slot_Or_None)
      with Ghost,
           Pre  => Has_Rep (Old, X)
                   and then not Is_Rep (Old, K, X)
                   and then (if S /= None then not Is_Rep (Old, S, X))
                   and then (for all J in Slot => (if J /= K and then J /= S then A (J) = Old (J))),
           Post => Has_Rep (A, X)
    is
    begin
        for J in Slot loop
            if Is_Rep (Old, J, X) then
                pragma Assert (Is_Rep (A, J, X));
                return;
            end if;
            pragma Loop_Invariant (for all I in Slot'First .. J => not Is_Rep (Old, I, X));
        end loop;
        pragma Assert (not Has_Rep (Old, X));
    end Lemma_Rep_Kept;

    -- Every other endpoint a thread waits at in A keeps its representative.
    procedure Lemma_Others_Kept (Old, A : Slot_Array; E : Endpoint_Ref; K : Slot; S : Slot_Or_None)
      with Ghost,
           Pre  => Valid (Old) and then E /= No_Endpoint
                   and then (Old (K).Endpoint = No_Endpoint or else Old (K).Endpoint = E)
                   and then (if S /= None then Old (S).Endpoint = E)
                   and then (for all J in Slot => (if J /= K and then J /= S then A (J) = Old (J)))
                   and then (A (K).Endpoint = No_Endpoint or else A (K).Endpoint = E)
                   and then (if S /= None then A (S).Endpoint = E),
           Post => (for all J in Slot =>
                      (if A (J).Endpoint /= No_Endpoint and then A (J).Endpoint /= E then
                          Has_Rep (A, A (J).Endpoint)))
    is
    begin
        for J in Slot loop
            if A (J).Endpoint /= No_Endpoint and then A (J).Endpoint /= E then
                pragma Assert (A (J) = Old (J));
                pragma Assert (Has_Rep (Old, A (J).Endpoint));
                Lemma_Rep_Kept (Old, A, A (J).Endpoint, K, S);
            end if;
            pragma Loop_Invariant
              (for all I in Slot'First .. J =>
                 (if A (I).Endpoint /= No_Endpoint and then A (I).Endpoint /= E then
                     Has_Rep (A, A (I).Endpoint)));
        end loop;
    end Lemma_Others_Kept;

    procedure Join (A : in out Slot_Array; K : Slot; E : Endpoint_Ref) is
        Old : constant Slot_Array := A with Ghost;
        R : constant Slot_Or_None := Find_Rep (A, E);
    begin
        pragma Assert ((R = None) = not Has_Rep (A, E));
        A (K) := (Endpoint => E, Rep => R = None);
        pragma Assert (for all J in Slot => (if J /= K then A (J) = Old (J)));
        if R /= None then
            pragma Assert (R /= K and then Is_Rep (A, R, E));
        else
            pragma Assert (Is_Rep (A, K, E));
        end if;
        pragma Assert (Has_Rep (A, E));
        Lemma_Others_Kept (Old, A, E, K, None);
    end Join;

    procedure Leave (A : in out Slot_Array; K : Slot; Successor : Slot_Or_None) is
        Old : constant Slot_Array := A with Ghost;
        E : constant Endpoint_Ref := A (K).Endpoint;
        Was_Rep : constant Boolean := A (K).Rep;
    begin
        A (K) := Idle;
        if Successor /= None then
            A (Successor) := (Endpoint => E, Rep => True);
            pragma Assert (Is_Rep (A, Successor, E));
        end if;
        pragma Assert (for all J in Slot =>
                         (if J /= K and then J /= Successor then A (J) = Old (J)));
        Lemma_Others_Kept (Old, A, E, K, Successor);
        if Successor /= None then
            pragma Assert (Has_Rep (A, E));
        elsif Was_Rep then
            pragma Assert (for all J in Slot => A (J).Endpoint /= E);
        else
            -- A follower leaves: its representative stays.
            pragma Assert (Has_Rep (Old, E));
            Lemma_Rep_Kept (Old, A, E, K, None);
        end if;
    end Leave;

end Waiting_Slots;
