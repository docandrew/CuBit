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
-- A message's handles move at its meeting (IPC revision 2, S2): the
-- sender and the receiver are both there, both tables locked, so a moved
-- capability goes from one live holder to the other in one step and is
-- never anywhere else.
--
-- * Check_Batch: every entry of the list may be sent from the sender's
--   table (its source current, the kind allowed to travel, a move not
--   named twice and not bound to its holder), or the first that may not.
-- * Install_All: the bundle's capabilities enter the receiver's table, all
--   of them or (its limit, capacity or memory) none.
-- * Transfer_Direct (every meeting: a call or Send and its receiver, a
--   reply and its caller): check, install in the receiver's table and take
--   the moves out of the sender's, in one step. The kernel decides the
--   message's delivery first, under the same lock hold (review HC-1), so a
--   message that moved handles is always delivered and nothing is undone.
--
-- A move never takes a handle bound to its holder (Tables.Is_Bound: it
-- mapped device memory with it, a line is routed to it, it holds a
-- reservation or registration made with it): Check_Batch refuses it with
-- Bound_To_Holder, under the lock that binds (review HC-2).
--
-- Proved (gnatprove level 2, tests/capability-transfer/README.md):
-- * a refused Transfer_Direct changes no table;
-- * a bound entry is never moved (it may still be copied with Grant);
-- * a transferred move's handle is Stale in the sender and the sender's
--   count falls by the number of moves; a copied entry's source stays as it
--   was; no other entry of the sender's table changes;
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
            when Tables.Revoked => ABI.Revoked_Handle);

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
    type Handle_Array is array (Handle_Index) of Tables.Handle;

    -- Every occupied (Live) slot of Before is as it was in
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

    -- Reserved: into slots T set aside for them (Tables.Reserve, a
    -- receive's declared capacity), which always succeeds; else into free
    -- room, never a reserved slot.
    procedure Install_All
      (T        : in out Tables.Table;
       Items    : Bundle;
       Handles  : out Handle_Array;
       Result   : out Install_Result;
       Reserved : Boolean := False)
    with
        Pre  => Tables.Valid (T) and then not Result'Constrained
                and then (if Reserved then Natural (Tables.Reserved (T)) >= Items.Count),
        Post => Tables.Valid (T)
                and Live_Kept (Tables.Model (T)'Old, Tables.Model (T))
                and Natural (Tables.Reserved (T)) =
                    Natural (Tables.Reserved (T)'Old)
                    - (if Reserved and then Result.Status = Installed then Items.Count else 0)
                and (if Reserved then Result.Status = Installed)
                and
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

    -- A meeting's handles, from the sender's table straight into the
    -- receiver's: both change, or neither (but for the target's spare
    -- pages and free-list order). The moves leave the sender in the same
    -- step (Stale there), so no state between "in the receiver" and "out
    -- of the sender" is ever visible: the caller decides delivery before
    -- (review HC-1). Items: what was sent, and now is in To. Reserved: the
    -- handles go into slots To's receive reserved (at least N), so the
    -- target never refuses and the reservation falls by N exactly when
    -- they are transferred.
    procedure Transfer_Direct
      (From, To : in out Tables.Table;
       Entries  : Entry_Array;
       N        : Handle_Count;
       Handles  : out Handle_Array;
       Items    : out Bundle;
       Result   : out Direct_Result;
       Reserved : Boolean := False)
    with
        Pre  => Tables.Valid (From) and then Tables.Valid (To)
                and then not Result'Constrained
                and then (if Reserved then Natural (Tables.Reserved (To)) >= N),
        Post => Tables.Valid (From) and Tables.Valid (To)
                and Live_Kept (Tables.Model (To)'Old, Tables.Model (To))
                and Natural (Tables.Reserved (To)) =
                    Natural (Tables.Reserved (To)'Old)
                    - (if Reserved and then Result.Status = Transferred then N else 0)
                and (if Reserved then Result.Status /= Target_Refused)
                and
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


end Capability_Transfer.Moves;
