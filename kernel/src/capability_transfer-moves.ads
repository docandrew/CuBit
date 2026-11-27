-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Handles in messages (IPC-013 H1), on handle tables: checking a whole
-- handle list, taking it out of the sender's table, installing it in the
-- receiver's, all or nothing.
--
-- @description
-- A message's handles go through these steps:
--
-- * Stage (a request: CALL_WITH_HANDLES): the list is checked against the
--   sender's table (Check_Batch); if every entry is admissible, the bundle
--   is collected (moves as they are, copies derived) and the moved entries
--   go In_Flight in the sender's table (Reserve_Moves): same slot, same
--   handle word, still counted, unusable.
-- * Take (the receiver takes them): Install_All puts the bundle's
--   capabilities in the receiver's table, all of them or (its limit,
--   capacity or memory) none, and only then Settle_Moves takes the moved
--   entries out of the sender's table.
-- * Restore_Moves (the message ended without a take, for any reason: a
--   refusal, a deadline, an answer without a take, the server's death):
--   the moved entries are Live again under the same words. Nothing is
--   allocated, so it cannot fail.
-- * Transfer_Direct (a reply): check, install in the requester's table and
--   take the moves out of the replier's, in one step. The kernel decides
--   the reply's delivery first, under the same lock hold (review HC-1), so
--   a reply that moved handles is always delivered and nothing is undone.
--
-- A move never takes a handle bound to its holder (Tables.Is_Bound: it
-- mapped device memory with it, a line is routed to it, it holds a
-- reservation or registration made with it): Check_Batch refuses it with
-- Bound_To_Holder, under the lock that binds (review HC-2).
--
-- So a moved capability is always in exactly one place: Live in the
-- sender, In_Flight in the sender, or Live in the receiver (tests/
-- capability-transfer/message_path.ads proves it over the whole path,
-- replies and other threads' operations between the steps included).
--
-- Proved (gnatprove level 2, tests/capability-transfer/README.md):
-- * a refused Stage or Transfer_Direct changes no table;
-- * a staged move stays in its slot In_Flight under the same handle (no
--   other entry names its slot); a copied entry's source stays as it was;
--   no other entry of the table changes; the count does not change;
-- * a bound entry is never moved (it may still be copied with Grant);
-- * a settled move's handle is Stale and the count falls by the number of
--   moves; a restored move is Current again, as it was;
-- * everything sent is Capability_Derivation.Is_Derivation of its source:
--   rights, ranges, shares and tags never widen;
-- * Install_All installs every capability of the bundle, each in its own
--   slot, current, in order, or none; it never touches a live entry; the
--   live count rises by exactly the bundle's count or not at all.
-------------------------------------------------------------------------------
pragma Ada_2022;
pragma Unevaluated_Use_Of_Old (Allow);

with Capability_Tables;

generic
    with package Tables is new Capability_Tables
      (Element       => Capabilities.Capability,
       Empty_Element => Capabilities.NULL_CAPABILITY,
       others        => <>);
package Capability_Transfer.Moves with SPARK_Mode is
    use type Tables.Handle_Check;
    use type Tables.Slot_Base;
    use type Tables.Slot_State;
    use type Tables.Slot_Entry;

    ---------------------------------------------------------------------------
    -- Entries against a table
    ---------------------------------------------------------------------------
    function Handle_Of (Item : Entry_Request) return Tables.Handle is
        (Tables.From_Word (Item.Source));

    -- Item's source names a live entry of T.
    function Names_Current (T : Tables.Table; Item : Entry_Request) return Boolean is
        (Tables.Check (T, Handle_Of (Item)) = Tables.Current);

    function Slot_Of (Item : Entry_Request) return Tables.Slot_Index is
        (Tables.Slot_Of (Handle_Of (Item)))
    with Pre => Tables.Names_Slot (Handle_Of (Item));

    function Source_Of (T : Tables.Table; Item : Entry_Request) return Capability is
        (Tables.Item_At (T, Slot_Of (Item)))
    with Pre => Names_Current (T, Item);

    -- No entry of the first N but K names K's slot.
    function Alone (Entries : Entry_Array; N : Handle_Count; K : Handle_Index)
       return Boolean
    is
        (for all J in 1 .. N =>
            (if J /= K and then Tables.Names_Slot (Handle_Of (Entries (J)))
             then Slot_Of (Entries (J)) /= Slot_Of (Entries (K))))
    with Pre => Tables.Names_Slot (Handle_Of (Entries (K)));

    -- Item's source is bound to T's holder (it never moves).
    function Bound_Source (T : Tables.Table; Item : Entry_Request) return Boolean is
        (Tables.Is_Bound (T, Slot_Of (Item)))
    with Pre => Names_Current (T, Item);

    -- Entry K of the first N may be sent from T.
    function Admissible
      (T : Tables.Table; Entries : Entry_Array; N : Handle_Count; K : Handle_Index)
       return Boolean
    is
        (Names_Current (T, Entries (K))
         and then Allowed (Source_Of (T, Entries (K)), Entries (K))
         and then (if Entries (K).Mode = Move
                   then Alone (Entries, N, K)
                        and then not Bound_Source (T, Entries (K))));

    -- Admissible for every entry, stated part by part (one quantifier per
    -- part keeps it usable to the provers).
    function Batch_Admissible
      (T : Tables.Table; Entries : Entry_Array; N : Handle_Count) return Boolean
    is
        ((for all K in 1 .. N => Names_Current (T, Entries (K)))
         and then (for all K in 1 .. N =>
                     Allowed (Source_Of (T, Entries (K)), Entries (K)))
         and then (for all K in 1 .. N =>
                     (if Entries (K).Mode = Move then Alone (Entries, N, K)))
         and then (for all K in 1 .. N =>
                     (if Entries (K).Mode = Move
                      then not Bound_Source (T, Entries (K)))));

    -- Some move among the first N names slot S.
    function Moved_Slot
      (Entries : Entry_Array; N : Handle_Count; S : Tables.Slot_Index) return Boolean
    is
        (for some K in 1 .. N =>
            Entries (K).Mode = Move
            and then Tables.Names_Slot (Handle_Of (Entries (K)))
            and then Slot_Of (Entries (K)) = S)
    with Ghost;

    -- How many of the first N entries move.
    function Moves_In (Entries : Entry_Array; N : Handle_Count) return Handle_Count
    is
        (if N = 0 then 0
         else Moves_In (Entries, N - 1) + (if Entries (N).Mode = Move then 1 else 0))
    with
        Ghost,
        Subprogram_Variant => (Decreases => N),
        Post => Moves_In'Result <= N;

    ---------------------------------------------------------------------------
    -- Checking
    ---------------------------------------------------------------------------
    type Check_Result (OK : Boolean := False) is record
        case OK is
            when True  => null;
            when False =>
                At_Entry : Handle_Index := Handle_Index'First;
                Why      : ABI.Refusal := ABI.Invalid_Handle;
        end case;
    end record;

    function Refusal_Of (Check : Tables.Handle_Check) return ABI.Refusal is
        (case Check is
            when Tables.Current => ABI.Not_Permitted,
            when Tables.Invalid => ABI.Invalid_Handle,
            when Tables.Stale   => ABI.Stale_Handle,
            when Tables.Revoked => ABI.Revoked_Handle,
            when Tables.Travelling => ABI.In_Flight);

    -- Every entry admissible, or the first that is not and why.
    -- (Proved: an entry named is not admissible.)
    function Check_Batch
      (T : Tables.Table; Entries : Entry_Array; N : Handle_Count) return Check_Result
    with Post =>
        Check_Batch'Result.OK = Batch_Admissible (T, Entries, N)
        and then (if not Check_Batch'Result.OK then
                     Check_Batch'Result.At_Entry <= N
                     and then not Admissible (T, Entries, N, Check_Batch'Result.At_Entry));

    -- What the first N entries send (admissible).
    procedure Collect
      (T : Tables.Table; Entries : Entry_Array; N : Handle_Count; Items : out Bundle)
    with
        Pre  => Batch_Admissible (T, Entries, N),
        Post => Items.Count = N
                and then (for all K in 1 .. N =>
                            Items.Items (K) = Sent_As (Source_Of (T, Entries (K)), Entries (K))
                            and then CI.Is_Derivation (Items.Items (K), Source_Of (T, Entries (K))));

    -- What each of the first N entries names in T (null where it names
    -- nothing current): the sources of a message, for contracts.
    function Sources_Of
      (T : Tables.Table; Entries : Entry_Array; N : Handle_Count) return Item_Array
    is
        ([for K in Handle_Index =>
            (if K <= N and then Names_Current (T, Entries (K))
             then Source_Of (T, Entries (K)) else Capabilities.NULL_CAPABILITY)])
    with Ghost;

    ---------------------------------------------------------------------------
    -- Taking moves out of the sender's table
    ---------------------------------------------------------------------------
    -- After Stage: every move's slot is In_Flight with its handle, item and
    -- generation unchanged; every slot no move names is as it was; copies'
    -- sources are live.
    function Moves_Reserved
      (T         : Tables.Table;
       Entries   : Entry_Array;
       N         : Handle_Count;
       Old_Model : Tables.Model_Array) return Boolean
    is
        ((for all K in 1 .. N =>
            (if Entries (K).Mode = Move
             then Tables.Names_Slot (Handle_Of (Entries (K)))
                  and then Tables.Check (T, Handle_Of (Entries (K))) = Tables.Travelling
                  and then Tables.Model (T) (Slot_Of (Entries (K))) =
                           (Old_Model (Slot_Of (Entries (K))) with delta State => Tables.In_Flight)
             else Names_Current (T, Entries (K))))
         and then
         (for all S in Tables.Slot_Index =>
            (if not Moved_Slot (Entries, N, S)
             then Tables.Model (T) (S) = Old_Model (S))))
    with Ghost, Pre => N <= Max_Message_Handles;

    -- Every move among the first N is in flight in T, each in its own slot:
    -- what Settle_Moves and Restore_Moves need.
    function In_Flight_Moves
      (T : Tables.Table; Entries : Entry_Array; N : Handle_Count) return Boolean
    is
        ((for all K in 1 .. N =>
            (if Entries (K).Mode = Move
             then Tables.Names_Slot (Handle_Of (Entries (K)))
                  and then Tables.Check (T, Handle_Of (Entries (K))) = Tables.Travelling))
         and then
         (for all K in 1 .. N =>
            (if Entries (K).Mode = Move then Alone (Entries, N, K))));

    procedure Reserve_Moves
      (T : in out Tables.Table; Entries : Entry_Array; N : Handle_Count)
    with
        Pre  => Tables.Valid (T) and then Batch_Admissible (T, Entries, N),
        Post => Moves_Reserved (T, Entries, N, Tables.Model (T)'Old)
                and then Tables.Valid (T)
                and then In_Flight_Moves (T, Entries, N)
                and then Tables.Live_Count (T) = Tables.Live_Count (T)'Old
                and then Tables.High_Water (T) = Tables.High_Water (T)'Old;

    -- The moves arrived: they leave T (Stale), as a Close each.
    procedure Settle_Moves
      (T : in out Tables.Table; Entries : Entry_Array; N : Handle_Count)
    with
        Pre  => Tables.Valid (T) and then In_Flight_Moves (T, Entries, N),
        Post => Tables.Valid (T)
                and then (for all K in 1 .. N =>
                            (if Entries (K).Mode = Move
                             then Tables.Check (T, Handle_Of (Entries (K))) = Tables.Stale
                                  and then not Tables.Occupied
                                                 (Tables.Model (T) (Slot_Of (Entries (K))))))
                and then (for all S in Tables.Slot_Index =>
                            (if not Moved_Slot (Entries, N, S)
                             then Tables.Same_But_Link
                                    (Tables.Model (T) (S), Tables.Model (T)'Old (S))))
                and then Natural (Tables.Live_Count (T)) =
                         Natural (Tables.Live_Count (T)'Old) - Moves_In (Entries, N)
                and then Tables.High_Water (T) = Tables.High_Water (T)'Old;

    -- The moves did not arrive: Live again under the same handles, as they
    -- were before they went in flight. Nothing else changes.
    procedure Restore_Moves
      (T : in out Tables.Table; Entries : Entry_Array; N : Handle_Count)
    with
        Pre  => Tables.Valid (T) and then In_Flight_Moves (T, Entries, N),
        Post => Tables.Valid (T)
                and then (for all K in 1 .. N =>
                            (if Entries (K).Mode = Move
                             then Tables.Check (T, Handle_Of (Entries (K))) = Tables.Current
                                  and then Tables.Model (T) (Slot_Of (Entries (K))) =
                                           (Tables.Model (T)'Old (Slot_Of (Entries (K)))
                                              with delta State => Tables.Live)))
                and then (for all S in Tables.Slot_Index =>
                            (if not Moved_Slot (Entries, N, S)
                             then Tables.Model (T) (S) = Tables.Model (T)'Old (S)))
                and then Tables.Live_Count (T) = Tables.Live_Count (T)'Old
                and then Tables.High_Water (T) = Tables.High_Water (T)'Old;

    ---------------------------------------------------------------------------
    -- Installing a bundle
    ---------------------------------------------------------------------------
    type Handle_Array is array (Handle_Index) of Tables.Handle;

    -- Every occupied slot of Before (Live or In_Flight) is as it was in
    -- After, with its item.
    function Live_Kept (Before, After : Tables.Model_Array) return Boolean is
        (for all S in Tables.Slot_Index =>
            (if Tables.Occupied (Before (S))
             then Tables.Same_But_Link (After (S), Before (S))))
    with Ghost;

    -- Handles 1 .. N name distinct slots.
    function Distinct (Handles : Handle_Array; N : Handle_Count) return Boolean is
        (for all J in 1 .. N =>
            Tables.Names_Slot (Handles (J))
            and then (for all K in 1 .. N =>
                        (if J /= K and then Tables.Names_Slot (Handles (K))
                         then Tables.Slot_Of (Handles (J)) /= Tables.Slot_Of (Handles (K)))))
    with Ghost;

    -- Handles 1 .. N are current in T, holding Items 1 .. N.
    function Holds
      (T : Tables.Table; Items : Item_Array; Handles : Handle_Array; N : Handle_Count)
       return Boolean
    is
        (for all K in 1 .. N =>
            Tables.Check (T, Handles (K)) = Tables.Current
            and then Tables.Item_At (T, Tables.Slot_Of (Handles (K))) = Items (K))
    with Ghost;

    type Install_Status is (Installed, Refused);
    type Install_Result (Status : Install_Status := Refused) is record
        case Status is
            when Installed => null;
            when Refused   => Why : ABI.Refusal := ABI.Table_Full;
        end case;
    end record;

    function Table_Refusal (Why : ABI.Refusal) return Boolean is
        (Why in ABI.Limit_Reached | ABI.Table_Full | ABI.Out_Of_Memory);

    procedure Install_All
      (T       : in out Tables.Table;
       Items   : Bundle;
       Handles : out Handle_Array;
       Result  : out Install_Result)
    with
        Pre  => Tables.Valid (T) and then not Result'Constrained,
        Post => Tables.Valid (T)
                and then Live_Kept (Tables.Model (T)'Old, Tables.Model (T))
                and then
                (case Result.Status is
                   when Installed =>
                     Holds (T, Items.Items, Handles, Items.Count)
                     and then Distinct (Handles, Items.Count)
                     and then Natural (Tables.Live_Count (T)) =
                              Natural (Tables.Live_Count (T)'Old) + Items.Count,
                   when Refused =>
                     Tables.Live_Count (T) = Tables.Live_Count (T)'Old
                     and then Table_Refusal (Result.Why));

    ---------------------------------------------------------------------------
    -- Composed
    ---------------------------------------------------------------------------
    -- A request's handles go in flight: checked, collected, moves reserved.
    -- What is sent for each entry is Sent_As its source (what the entry
    -- named in From when the call began), a derivation of it.
    procedure Stage
      (From    : in out Tables.Table;
       Entries : Entry_Array;
       N       : Handle_Count;
       Items   : out Bundle;
       Result  : out Check_Result)
    with
        Pre  => Tables.Valid (From) and then not Result'Constrained,
        Post => Tables.Valid (From)
                and then Tables.High_Water (From) = Tables.High_Water (From)'Old
                and then
                (if Result.OK then
                    Batch_Admissible (From, Entries, N)'Old
                    and then Items.Count = N
                    and then (for all K in 1 .. N =>
                                Items.Items (K) =
                                  Sent_As (Sources_Of (From, Entries, N)'Old (K), Entries (K))
                                and then CI.Is_Derivation
                                  (Items.Items (K), Sources_Of (From, Entries, N)'Old (K)))
                    and then Moves_Reserved (From, Entries, N, Tables.Model (From)'Old)
                    and then In_Flight_Moves (From, Entries, N)
                    and then Tables.Live_Count (From) = Tables.Live_Count (From)'Old
                 else
                    Items.Count = 0
                    and then Result.At_Entry <= N
                    and then Tables.Unchanged (Tables.Model (From)'Old, Tables.Model (From))
                    and then Tables.Live_Count (From) = Tables.Live_Count (From)'Old);

    type Direct_Status is (Transferred, Entry_Refused, Target_Refused);
    type Direct_Result (Status : Direct_Status := Entry_Refused) is record
        case Status is
            when Transferred    => null;
            when Entry_Refused  =>
                At_Entry : Handle_Index := Handle_Index'First;
                Why      : ABI.Refusal := ABI.Invalid_Handle;
            when Target_Refused =>
                Target_Why : ABI.Refusal := ABI.Table_Full;
        end case;
    end record;

    -- A reply's handles, from the replier's table straight into the
    -- requester's: both change, or neither (but for the target's spare
    -- pages and free-list order). The moves leave the replier in the same
    -- step (Stale there), so no state between "in the requester" and "out
    -- of the replier" is ever visible: the caller decides delivery before
    -- (review HC-1). Items: what was sent, and now is in To.
    procedure Transfer_Direct
      (From, To : in out Tables.Table;
       Entries  : Entry_Array;
       N        : Handle_Count;
       Handles  : out Handle_Array;
       Items    : out Bundle;
       Result   : out Direct_Result)
    with
        Pre  => Tables.Valid (From) and then Tables.Valid (To)
                and then not Result'Constrained,
        Post => Tables.Valid (From) and then Tables.Valid (To)
                and then Live_Kept (Tables.Model (To)'Old, Tables.Model (To))
                and then
                (case Result.Status is
                   when Transferred =>
                     Batch_Admissible (From, Entries, N)'Old
                     and then Items.Count = N
                     and then Holds (To, Items.Items, Handles, N)
                     and then (for all K in 1 .. N =>
                                 Items.Items (K) =
                                   Sent_As (Sources_Of (From, Entries, N)'Old (K), Entries (K))
                                 and then CI.Is_Derivation
                                   (Items.Items (K), Sources_Of (From, Entries, N)'Old (K)))
                     and then Distinct (Handles, N)
                     and then Natural (Tables.Live_Count (To)) =
                              Natural (Tables.Live_Count (To)'Old) + N
                     and then (for all K in 1 .. N =>
                                 (if Entries (K).Mode = Move
                                  then Tables.Check (From, Handle_Of (Entries (K))) = Tables.Stale))
                     and then (for all S in Tables.Slot_Index =>
                                 (if not Moved_Slot (Entries, N, S)
                                  then Tables.Same_But_Link
                                         (Tables.Model (From) (S), Tables.Model (From)'Old (S))))
                     and then Natural (Tables.Live_Count (From)) =
                              Natural (Tables.Live_Count (From)'Old) - Moves_In (Entries, N),
                   when Entry_Refused =>
                     Result.At_Entry <= N
                     and then Tables.Unchanged (Tables.Model (From)'Old, Tables.Model (From))
                     and then Tables.Live_Count (From) = Tables.Live_Count (From)'Old
                     and then Tables.Unchanged (Tables.Model (To)'Old, Tables.Model (To))
                     and then Tables.Live_Count (To) = Tables.Live_Count (To)'Old,
                   when Target_Refused =>
                     Table_Refusal (Result.Target_Why)
                     and then Tables.Unchanged (Tables.Model (From)'Old, Tables.Model (From))
                     and then Tables.Live_Count (From) = Tables.Live_Count (From)'Old
                     and then Tables.Live_Count (To) = Tables.Live_Count (To)'Old);

    -- The receiver takes a staged message's handles: all of them enter To
    -- and only then do the moves leave From; or (To's limit, capacity or
    -- memory) none do, and From still has them in flight.
    procedure Take
      (From, To : in out Tables.Table;
       Entries  : Entry_Array;
       N        : Handle_Count;
       Items    : Bundle;
       Handles  : out Handle_Array;
       Result   : out Install_Result)
    with
        Pre  => Tables.Valid (From) and then Tables.Valid (To)
                and then In_Flight_Moves (From, Entries, N)
                and then Items.Count = N
                and then not Result'Constrained,
        Post => Tables.Valid (From) and then Tables.Valid (To)
                and then Live_Kept (Tables.Model (To)'Old, Tables.Model (To))
                and then
                (case Result.Status is
                   when Installed =>
                     Holds (To, Items.Items, Handles, N)
                     and then Distinct (Handles, N)
                     and then Natural (Tables.Live_Count (To)) =
                              Natural (Tables.Live_Count (To)'Old) + N
                     and then (for all K in 1 .. N =>
                                 (if Entries (K).Mode = Move
                                  then Tables.Check (From, Handle_Of (Entries (K))) = Tables.Stale))
                     and then (for all S in Tables.Slot_Index =>
                                 (if not Moved_Slot (Entries, N, S)
                                  then Tables.Same_But_Link
                                         (Tables.Model (From) (S), Tables.Model (From)'Old (S))))
                     and then Natural (Tables.Live_Count (From)) =
                              Natural (Tables.Live_Count (From)'Old) - Moves_In (Entries, N),
                   when Refused =>
                     Table_Refusal (Result.Why)
                     and then Tables.Live_Count (To) = Tables.Live_Count (To)'Old
                     and then Tables.Unchanged (Tables.Model (From)'Old, Tables.Model (From))
                     and then Tables.Live_Count (From) = Tables.Live_Count (From)'Old
                     and then In_Flight_Moves (From, Entries, N));

end Capability_Transfer.Moves;
