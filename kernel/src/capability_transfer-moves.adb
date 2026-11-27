-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- Capability_Transfer.Moves - implementation.
-------------------------------------------------------------------------------
pragma Ada_2022;
pragma Unevaluated_Use_Of_Old (Allow);

package body Capability_Transfer.Moves with SPARK_Mode is
    use type Tables.Insert_Status;

    -- A handle word that names nothing (unused entries of a result).
    function No_Handle_Value return Tables.Handle is (Tables.From_Word (ABI.No_Handle));

    function Insert_Refusal (Status : Tables.Insert_Status) return ABI.Refusal is
        (case Status is
            when Tables.Opened        => ABI.Not_Permitted,
            when Tables.Limit_Reached => ABI.Limit_Reached,
            when Tables.Table_Full    => ABI.Table_Full,
            when Tables.Out_Of_Memory => ABI.Out_Of_Memory);

    -- Some handle among the first N names slot S.
    function In_Prefix
      (Handles : Handle_Array; N : Handle_Count; S : Tables.Slot_Index) return Boolean
    is
        (for some K in 1 .. N =>
            Tables.Names_Slot (Handles (K)) and then Tables.Slot_Of (Handles (K)) = S)
    with Ghost;

    function Is_Alone (Entries : Entry_Array; N : Handle_Count; K : Handle_Index)
       return Boolean
    with
        Pre  => Tables.Names_Slot (Handle_Of (Entries (K))),
        Post => Is_Alone'Result = Alone (Entries, N, K)
    is
    begin
        for J in 1 .. N loop
            pragma Loop_Invariant
              (for all I in 1 .. J - 1 =>
                 (if I /= K and then Tables.Names_Slot (Handle_Of (Entries (I)))
                  then Slot_Of (Entries (I)) /= Slot_Of (Entries (K))));
            if J /= K and then Tables.Names_Slot (Handle_Of (Entries (J)))
              and then Slot_Of (Entries (J)) = Slot_Of (Entries (K))
            then
                return False;
            end if;
        end loop;
        return True;
    end Is_Alone;

    function Check_Batch
      (T : Tables.Table; Entries : Entry_Array; N : Handle_Count) return Check_Result
    is
        Check    : Tables.Handle_Check;
        Decision : Outcome;
    begin
        for K in 1 .. N loop
            pragma Loop_Invariant
              (for all J in 1 .. K - 1 => Names_Current (T, Entries (J)));
            pragma Loop_Invariant
              (for all J in 1 .. K - 1 =>
                 Allowed (Source_Of (T, Entries (J)), Entries (J)));
            pragma Loop_Invariant
              (for all J in 1 .. K - 1 =>
                 (if Entries (J).Mode = Move then Alone (Entries, N, J)));
            pragma Loop_Invariant
              (for all J in 1 .. K - 1 =>
                 (if Entries (J).Mode = Move then not Bound_Source (T, Entries (J))));
            Check := Tables.Check (T, Handle_Of (Entries (K)));
            if Check /= Tables.Current then
                return (OK => False, At_Entry => K, Why => Refusal_Of (Check));
            end if;
            Decision := Decide (Source_Of (T, Entries (K)), Entries (K));
            if not Decision.Accepted then
                return (OK => False, At_Entry => K, Why => Decision.Why);
            end if;
            if Entries (K).Mode = Move and then not Is_Alone (Entries, N, K) then
                return (OK => False, At_Entry => K, Why => ABI.Named_Twice);
            end if;
            -- Its use is bound to this holder (review HC-2): checked here,
            -- in the critical section that stages the move.
            if Entries (K).Mode = Move and then Bound_Source (T, Entries (K)) then
                return (OK => False, At_Entry => K, Why => ABI.Bound_To_Holder);
            end if;
        end loop;
        return (OK => True);
    end Check_Batch;

    procedure Collect
      (T : Tables.Table; Entries : Entry_Array; N : Handle_Count; Items : out Bundle) is
    begin
        Items := Empty_Bundle;
        for K in 1 .. N loop
            pragma Loop_Invariant (Items.Count = K - 1);
            pragma Loop_Invariant
              (for all J in 1 .. K - 1 =>
                 Items.Items (J) = Sent_As (Source_Of (T, Entries (J)), Entries (J))
                 and then CI.Is_Derivation (Items.Items (J), Source_Of (T, Entries (J))));
            Lemma_Sent_Derives (Source_Of (T, Entries (K)), Entries (K));
            Items.Items (K) := Sent_As (Source_Of (T, Entries (K)), Entries (K));
            Items.Count := K;
        end loop;
    end Collect;

    procedure Reserve_Moves
      (T : in out Tables.Table; Entries : Entry_Array; N : Handle_Count)
    is
        Old_Model : constant Tables.Model_Array := Tables.Model (T) with Ghost;
        Old_Live  : constant Tables.Slot_Count := Tables.Live_Count (T) with Ghost;
        Old_High  : constant Tables.Slot_Count := Tables.High_Water (T) with Ghost;
        OK        : Boolean;
    begin
        -- What admissibility says about the entries alone, whatever the table.
        pragma Assert
          (for all K in 1 .. N =>
             Tables.Names_Slot (Handle_Of (Entries (K)))
             and then (if Entries (K).Mode = Move then Alone (Entries, N, K)));
        for K in 1 .. N loop
            pragma Loop_Invariant (Tables.Valid (T));
            pragma Loop_Invariant (Tables.High_Water (T) = Old_High);
            pragma Loop_Invariant (Tables.Live_Count (T) = Old_Live);
            pragma Loop_Invariant
              (for all J in K .. N =>
                 Names_Current (T, Entries (J))
                 and then Tables.Model (T) (Slot_Of (Entries (J))) =
                          Old_Model (Slot_Of (Entries (J))));
            pragma Loop_Invariant
              (for all J in 1 .. K - 1 =>
                 (if Entries (J).Mode = Move
                  then Tables.Check (T, Handle_Of (Entries (J))) = Tables.Travelling
                       and then Tables.Model (T) (Slot_Of (Entries (J))) =
                                (Old_Model (Slot_Of (Entries (J)))
                                   with delta State => Tables.In_Flight)
                  else Names_Current (T, Entries (J))));
            pragma Loop_Invariant
              (for all S in Tables.Slot_Index =>
                 (if not Moved_Slot (Entries, K - 1, S)
                  then Tables.Model (T) (S) = Old_Model (S)));
            if Entries (K).Mode = Move then
                Tables.Reserve (T, Handle_Of (Entries (K)), OK);
                pragma Assert (OK);
            end if;
        end loop;
    end Reserve_Moves;

    procedure Settle_Moves
      (T : in out Tables.Table; Entries : Entry_Array; N : Handle_Count)
    is
        Old_Model : constant Tables.Model_Array := Tables.Model (T) with Ghost;
        Old_Live  : constant Tables.Slot_Count := Tables.Live_Count (T) with Ghost;
        Old_High  : constant Tables.Slot_Count := Tables.High_Water (T) with Ghost;
        OK        : Boolean;
    begin
        -- What In_Flight_Moves says about the entries alone, whatever the table.
        pragma Assert
          (for all K in 1 .. N =>
             (if Entries (K).Mode = Move
              then Tables.Names_Slot (Handle_Of (Entries (K)))
                   and then Alone (Entries, N, K)));
        for K in 1 .. N loop
            pragma Loop_Invariant (Tables.Valid (T));
            pragma Loop_Invariant (Tables.High_Water (T) = Old_High);
            pragma Loop_Invariant
              (Natural (Tables.Live_Count (T)) =
               Natural (Old_Live) - Moves_In (Entries, K - 1));
            pragma Loop_Invariant
              (for all J in K .. N =>
                 (if Entries (J).Mode = Move
                  then Tables.Check (T, Handle_Of (Entries (J))) = Tables.Travelling));
            pragma Loop_Invariant
              (for all J in 1 .. K - 1 =>
                 (if Entries (J).Mode = Move
                  then Tables.Check (T, Handle_Of (Entries (J))) = Tables.Stale
                       and then not Tables.Occupied (Tables.Model (T) (Slot_Of (Entries (J))))));
            pragma Loop_Invariant
              (for all S in Tables.Slot_Index =>
                 (if not Moved_Slot (Entries, K - 1, S)
                  then Tables.Same_But_Link (Tables.Model (T) (S), Old_Model (S))));
            if Entries (K).Mode = Move then
                pragma Assert
                  (for all J in 1 .. N =>
                     (if J /= K and then Entries (J).Mode = Move
                      then Slot_Of (Entries (J)) /= Slot_Of (Entries (K))));
                declare
                    Before : constant Tables.Model_Array := Tables.Model (T) with Ghost;
                begin
                    Tables.Settle (T, Handle_Of (Entries (K)), OK);
                    pragma Assert (OK);
                    -- Only K's slot was vacated: every other slot is as
                    -- before but for its link, so as it was at the start.
                    pragma Assert
                      (for all S in Tables.Slot_Index =>
                         (if S /= Slot_Of (Entries (K))
                          then Tables.Same_But_Link (Tables.Model (T) (S), Before (S))));
                    pragma Assert
                      (for all S in Tables.Slot_Index =>
                         (if not Moved_Slot (Entries, K, S)
                          then Tables.Same_But_Link (Tables.Model (T) (S), Old_Model (S))));
                end;
            end if;
        end loop;
    end Settle_Moves;

    procedure Restore_Moves
      (T : in out Tables.Table; Entries : Entry_Array; N : Handle_Count)
    is
        Old_Model : constant Tables.Model_Array := Tables.Model (T) with Ghost;
        Old_Live  : constant Tables.Slot_Count := Tables.Live_Count (T) with Ghost;
        Old_High  : constant Tables.Slot_Count := Tables.High_Water (T) with Ghost;
        OK        : Boolean;
    begin
        -- What In_Flight_Moves says about the entries alone, whatever the table.
        pragma Assert
          (for all K in 1 .. N =>
             (if Entries (K).Mode = Move
              then Tables.Names_Slot (Handle_Of (Entries (K)))
                   and then Alone (Entries, N, K)));
        for K in 1 .. N loop
            pragma Loop_Invariant (Tables.Valid (T));
            pragma Loop_Invariant (Tables.High_Water (T) = Old_High);
            pragma Loop_Invariant (Tables.Live_Count (T) = Old_Live);
            pragma Loop_Invariant
              (for all J in K .. N =>
                 (if Entries (J).Mode = Move
                  then Tables.Check (T, Handle_Of (Entries (J))) = Tables.Travelling
                       and then Tables.Model (T) (Slot_Of (Entries (J))) =
                                Old_Model (Slot_Of (Entries (J)))));
            pragma Loop_Invariant
              (for all J in 1 .. K - 1 =>
                 (if Entries (J).Mode = Move
                  then Tables.Check (T, Handle_Of (Entries (J))) = Tables.Current
                       and then Tables.Model (T) (Slot_Of (Entries (J))) =
                                (Old_Model (Slot_Of (Entries (J)))
                                   with delta State => Tables.Live)));
            pragma Loop_Invariant
              (for all S in Tables.Slot_Index =>
                 (if not Moved_Slot (Entries, K - 1, S)
                  then Tables.Model (T) (S) = Old_Model (S)));
            if Entries (K).Mode = Move then
                pragma Assert
                  (for all J in 1 .. N =>
                     (if J /= K and then Entries (J).Mode = Move
                      then Slot_Of (Entries (J)) /= Slot_Of (Entries (K))));
                declare
                    Before : constant Tables.Model_Array := Tables.Model (T) with Ghost;
                begin
                    pragma Assert
                      (for all J in 1 .. K - 1 =>
                         (if Entries (J).Mode = Move
                          then Before (Slot_Of (Entries (J))) =
                               (Old_Model (Slot_Of (Entries (J)))
                                  with delta State => Tables.Live)));
                    pragma Assert (Before (Slot_Of (Entries (K))) = Old_Model (Slot_Of (Entries (K))));
                    Tables.Restore (T, Handle_Of (Entries (K)), OK);
                    pragma Assert (OK);
                    pragma Assert
                      (for all S in Tables.Slot_Index =>
                         (if S /= Slot_Of (Entries (K))
                          then Tables.Model (T) (S) = Before (S)));
                    pragma Assert
                      (for all J in 1 .. K - 1 =>
                         (if Entries (J).Mode = Move
                          then Tables.Model (T) (Slot_Of (Entries (J))) =
                               Before (Slot_Of (Entries (J)))));
                    pragma Assert
                      (Tables.Model (T) (Slot_Of (Entries (K))) =
                       (Old_Model (Slot_Of (Entries (K))) with delta State => Tables.Live));
                end;
            end if;
            pragma Assert
              (for all S in Tables.Slot_Index =>
                 (if not Moved_Slot (Entries, K, S)
                  then Tables.Model (T) (S) = Old_Model (S)));
        end loop;
    end Restore_Moves;

    -- Closes handles 1 .. N (current, distinct): an install undone.
    procedure Roll_Back
      (T : in out Tables.Table; Handles : Handle_Array; N : Handle_Count)
    with
        Pre  => Tables.Valid (T)
                and then Distinct (Handles, N)
                and then (for all K in 1 .. N =>
                            Tables.Check (T, Handles (K)) = Tables.Current),
        Post => Tables.Valid (T)
                and then Natural (Tables.Live_Count (T)) =
                         Natural (Tables.Live_Count (T)'Old) - N
                and then (for all S in Tables.Slot_Index =>
                            (if not In_Prefix (Handles, N, S)
                             then Tables.Same_But_Link
                                    (Tables.Model (T) (S), Tables.Model (T)'Old (S))))
    is
        Old_Model : constant Tables.Model_Array := Tables.Model (T) with Ghost;
        Old_Live  : constant Tables.Slot_Count := Tables.Live_Count (T) with Ghost;
        Removed   : Tables.Remove_Result;
    begin
        for K in 1 .. N loop
            pragma Loop_Invariant (Tables.Valid (T));
            pragma Loop_Invariant
              (Natural (Tables.Live_Count (T)) = Natural (Old_Live) - (K - 1));
            pragma Loop_Invariant
              (for all J in K .. N => Tables.Check (T, Handles (J)) = Tables.Current);
            pragma Loop_Invariant
              (for all S in Tables.Slot_Index =>
                 (if not In_Prefix (Handles, K - 1, S)
                  then Tables.Same_But_Link (Tables.Model (T) (S), Old_Model (S))));
            Tables.Close (T, Handles (K), Removed);
            pragma Assert (Removed.Check = Tables.Current);
        end loop;
    end Roll_Back;

    procedure Install_All
      (T       : in out Tables.Table;
       Items   : Bundle;
       Handles : out Handle_Array;
       Result  : out Install_Result)
    is
        Old_Model : constant Tables.Model_Array := Tables.Model (T) with Ghost;
        Old_Live  : constant Tables.Slot_Count := Tables.Live_Count (T) with Ghost;
        Inserted  : Tables.Insert_Result;
    begin
        Handles := [others => No_Handle_Value];
        Result := (Status => Installed);
        for K in 1 .. Items.Count loop
            pragma Loop_Invariant (Tables.Valid (T));
            pragma Loop_Invariant (Result.Status = Installed);
            pragma Loop_Invariant (Live_Kept (Old_Model, Tables.Model (T)));
            pragma Loop_Invariant
              (Natural (Tables.Live_Count (T)) = Natural (Old_Live) + (K - 1));
            pragma Loop_Invariant (Holds (T, Items.Items, Handles, K - 1));
            pragma Loop_Invariant (Distinct (Handles, K - 1));
            pragma Loop_Invariant
              (for all J in 1 .. K - 1 =>
                 not Tables.Occupied (Old_Model (Tables.Slot_Of (Handles (J)))));
            declare
                Before : constant Tables.Model_Array := Tables.Model (T) with Ghost;
            begin
                pragma Assert
                  (for all J in 1 .. K - 1 =>
                     Before (Tables.Slot_Of (Handles (J))) =
                     Tables.Entry_Of (T, Tables.Slot_Of (Handles (J)))
                     and then Before (Tables.Slot_Of (Handles (J))).Item = Items.Items (J));
                Tables.Insert (T, Items.Items (K), Inserted);
                if Inserted.Status = Tables.Opened then
                    pragma Assert
                      (for all J in 1 .. K - 1 =>
                         Tables.Slot_Of (Handles (J)) /= Tables.Slot_Of (Inserted.Opened_Handle)
                         and then Tables.Model (T) (Tables.Slot_Of (Handles (J))) =
                                  Before (Tables.Slot_Of (Handles (J))));
                    pragma Assert
                      (for all J in 1 .. K - 1 =>
                         Tables.Entry_Of (T, Tables.Slot_Of (Handles (J))) =
                         Before (Tables.Slot_Of (Handles (J))));
                    pragma Assert
                      (for all J in 1 .. K - 1 =>
                         Tables.Item_At (T, Tables.Slot_Of (Handles (J))) = Items.Items (J)
                         and then Tables.Check (T, Handles (J)) = Tables.Current);
                else
                    pragma Assert (Tables.Unchanged (Before, Tables.Model (T)));
                    pragma Assert (Live_Kept (Old_Model, Tables.Model (T)));
                end if;
            end;
            if Inserted.Status /= Tables.Opened then
                pragma Assert
                  (for all S in Tables.Slot_Index =>
                     (if Tables.Occupied (Old_Model (S))
                      then not In_Prefix (Handles, K - 1, S)));
                declare
                    Before_Roll : constant Tables.Model_Array := Tables.Model (T) with Ghost;
                begin
                    pragma Assert (Live_Kept (Old_Model, Before_Roll));
                    Roll_Back (T, Handles, K - 1);
                    pragma Assert
                      (for all S in Tables.Slot_Index =>
                         (if Tables.Occupied (Old_Model (S))
                          then Tables.Same_But_Link (Tables.Model (T) (S), Before_Roll (S))
                               and then Tables.Same_But_Link (Before_Roll (S), Old_Model (S))));
                end;
                pragma Assert (Live_Kept (Old_Model, Tables.Model (T)));
                Result := (Status => Refused, Why => Insert_Refusal (Inserted.Status));
                return;
            end if;
            Handles (K) := Inserted.Opened_Handle;
            pragma Assert
              (Tables.Entry_Of (T, Tables.Slot_Of (Handles (K))) =
               Tables.Model (T) (Tables.Slot_Of (Handles (K))));
            pragma Assert
              (Tables.Item_At (T, Tables.Slot_Of (Handles (K))) = Items.Items (K));
            pragma Assert (Tables.Check (T, Handles (K)) = Tables.Current);
            pragma Assert
              (for all J in 1 .. K =>
                 Tables.Check (T, Handles (J)) = Tables.Current
                 and then Tables.Item_At (T, Tables.Slot_Of (Handles (J))) = Items.Items (J));
            pragma Assert (Live_Kept (Old_Model, Tables.Model (T)));
        end loop;
    end Install_All;

    procedure Stage
      (From    : in out Tables.Table;
       Entries : Entry_Array;
       N       : Handle_Count;
       Items   : out Bundle;
       Result  : out Check_Result)
    is
        Checked   : constant Check_Result := Check_Batch (From, Entries, N);
        Old_Model : constant Tables.Model_Array := Tables.Model (From) with Ghost;
    begin
        if not Checked.OK then
            Items := Empty_Bundle;
            Result := Checked;
            return;
        end if;
        Collect (From, Entries, N, Items);
        pragma Assert
          (for all K in 1 .. N =>
             Old_Model (Slot_Of (Entries (K))).State = Tables.Live);
        Reserve_Moves (From, Entries, N);
        Result := (OK => True);
    end Stage;

    procedure Transfer_Direct
      (From, To : in out Tables.Table;
       Entries  : Entry_Array;
       N        : Handle_Count;
       Handles  : out Handle_Array;
       Items    : out Bundle;
       Result   : out Direct_Result)
    is
        Checked   : constant Check_Result := Check_Batch (From, Entries, N);
        Installed : Install_Result;
    begin
        if not Checked.OK then
            Handles := [others => No_Handle_Value];
            Items := Empty_Bundle;
            Result := (Status => Entry_Refused, At_Entry => Checked.At_Entry,
                       Why => Checked.Why);
            return;
        end if;
        Collect (From, Entries, N, Items);
        Install_All (To, Items, Handles, Installed);
        if Installed.Status = Refused then
            Result := (Status => Target_Refused, Target_Why => Installed.Why);
            return;
        end if;
        Reserve_Moves (From, Entries, N);
        Settle_Moves (From, Entries, N);
        Result := (Status => Transferred);
    end Transfer_Direct;

    procedure Take
      (From, To : in out Tables.Table;
       Entries  : Entry_Array;
       N        : Handle_Count;
       Items    : Bundle;
       Handles  : out Handle_Array;
       Result   : out Install_Result)
    is
    begin
        Install_All (To, Items, Handles, Result);
        if Result.Status = Installed then
            Settle_Moves (From, Entries, N);
        end if;
    end Take;

end Capability_Transfer.Moves;
