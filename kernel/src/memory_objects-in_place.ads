-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Memory objects (IPC revision 2, S3a): every in-place rewrite of a memory
-- capability the kernel makes, in SPARK.
--
-- @description
-- Adopt, Unadopt, Map, Unmap and Revoke's re-stamp rewrite the caller's
-- capability in place (Capability_Tables.Replace: the same slot,
-- generation and handle word). Replace's precondition is the element's
-- rule, Capability_Derivation.Replaceable (design review 1 #9). The glue
-- (Process.Memory_Objects) never builds the item it writes: it calls these,
-- which build it from the live item with Memory_Objects' constructors, so
-- each write is proved Replaceable for the item it replaces.
--
-- Proved (gnatprove level 2, tests/memory-objects): every call's Replace
-- precondition; the item written is exactly the constructor's (kind,
-- object, tag and generation kept, rights unchanged); nothing else in the
-- table changes. Revoke re-stamps only the capability its object's Revoke
-- found current (with that capability's own generation, never one the
-- caller passes) and the capability comes out current.
-------------------------------------------------------------------------------
pragma Ada_2022;
-- Item (T, H)'Old in the postconditions: H is current on entry (the
-- precondition), so the item exists when 'Old is taken. An instance's
-- unit needs the same pragma.
pragma Unevaluated_Use_Of_Old (Allow);
with Capabilities; use Capabilities;
with Capability_Derivation;
with Capability_Tables;

generic
    with package Tables is new Capability_Tables
      (Element     => Capability,
       May_Replace => Capability_Derivation.Replaceable,
       others      => <>);
package Memory_Objects.In_Place with SPARK_Mode is

    use type Tables.Handle_Check;
    use type Tables.Slot_Base;
    use type Tables.Model_Array;

    -- The live capability H names.
    function Item (T : Tables.Table; H : Tables.Handle) return Capability is
      (Tables.Item_At (T, Tables.Slot_Of (H)))
    with Pre => Tables.Check (T, H) = Tables.Current;

    -- H's entry is now New_Item, bound as Bound; nothing else changed.
    function Rewritten
      (Before, After : Tables.Model_Array; T : Tables.Table; H : Tables.Handle;
       New_Item : Capability; Bound : Boolean) return Boolean
    is
      (Tables.Valid (T) and then Tables.Check (T, H) = Tables.Current
       and then Item (T, H) = New_Item
       and then Tables.Is_Bound (T, Tables.Slot_Of (H)) = Bound
       and then Tables.Replaced (Before, After, Tables.Slot_Of (H), New_Item, Bound))
    with Ghost;

    -- Adopt: the adopted pages written into the capability.
    procedure Adopt (T : in out Tables.Table; H : Tables.Handle; Pages : Page_Count)
    with Pre  => Tables.Valid (T) and then Tables.Check (T, H) = Tables.Current,
         Post => Rewritten (Tables.Model (T)'Old, Tables.Model (T), T, H,
                            Adopted_Capability (Item (T, H)'Old, Pages),
                            Tables.Is_Bound (T, Tables.Slot_Of (H))'Old)
                 and then Tables.Live_Count (T) = Tables.Live_Count (T)'Old;

    -- Unadopt: no adopted pages.
    procedure Unadopt (T : in out Tables.Table; H : Tables.Handle)
    with Pre  => Tables.Valid (T) and then Tables.Check (T, H) = Tables.Current,
         Post => Rewritten (Tables.Model (T)'Old, Tables.Model (T), T, H,
                            Unadopted_Capability (Item (T, H)'Old),
                            Tables.Is_Bound (T, Tables.Slot_Of (H))'Old)
                 and then Tables.Live_Count (T) = Tables.Live_Count (T)'Old;

    -- Map: the mapping record's slot written in, and the entry bound to its
    -- holder (a mapped capability never moves: Bound_To_Holder).
    procedure Map (T : in out Tables.Table; H : Tables.Handle; Slot : Mapping_Slot)
    with Pre  => Tables.Valid (T) and then Tables.Check (T, H) = Tables.Current,
         Post => Rewritten (Tables.Model (T)'Old, Tables.Model (T), T, H,
                            Mapped_Capability (Item (T, H)'Old, Slot), True)
                 and then Tables.Live_Count (T) = Tables.Live_Count (T)'Old;

    -- Unmap: no mapping, and the entry unbound.
    procedure Unmap (T : in out Tables.Table; H : Tables.Handle)
    with Pre  => Tables.Valid (T) and then Tables.Check (T, H) = Tables.Current,
         Post => Rewritten (Tables.Model (T)'Old, Tables.Model (T), T, H,
                            Mapped_Capability (Item (T, H)'Old, No_Mapping_Slot), False)
                 and then Tables.Live_Count (T) = Tables.Live_Count (T)'Old;

    -- What the object's Revoke answers the capability C (Memory_Objects.
    -- Revoke with C's own generation and rights).
    function Revoke_Answer (O : Object; C : Capability) return Revoke_Result is
      (if not (O.State = Live and then C.gen = O.Gen) then Stale
       elsif not C.rights (RIGHT_REVOKE) then Rights_Refused
       elsif O.Gen >= Generation_Limit - 1 then Epoch_Exhausted
       else Revoked)
    with Ghost;

    -- Revoke by the capability H names, under the holder's table lock and
    -- the object's lock (O is the object's record, read under it): the
    -- object's Revoke with that capability's own generation, rights and
    -- adoption; then, only when it answered Revoked and the object lives
    -- on, the capability's re-stamp onto the object's new generation. The
    -- caller supplies no generation, so a stale capability (an ended
    -- object's, its slot since reused by another object, whatever that
    -- object's generation) answers Stale and is never re-stamped; and the
    -- re-stamped capability is current (slice 1 re-review B).
    procedure Revoke (O : in out Object; T : in out Tables.Table; H : Tables.Handle;
                      Result : out Revoke_Result; Began_Ending : out Boolean)
    with Pre  => Valid (O) and then not O.Released
                 and then Tables.Valid (T) and then Tables.Check (T, H) = Tables.Current,
         Post => Valid (O) and then Kept (O'Old, O) and then not O.Released
                 and then Result = Revoke_Answer (O'Old, Item (T, H)'Old)
                 and then (if Result /= Revoked then O = O'Old and then not Began_Ending)
                 and then (if Result = Revoked then O.Gen = O'Old.Gen + 1)
                 and then (if Result = Revoked and then not Began_Ending then
                             Rewritten (Tables.Model (T)'Old, Tables.Model (T), T, H,
                                        Restamped_Capability (Item (T, H)'Old, O.Gen),
                                        Tables.Is_Bound (T, Tables.Slot_Of (H))'Old)
                             and then Current (O, Item (T, H).gen)
                           else Tables.Valid (T)
                                and then Tables.Model (T) = Tables.Model (T)'Old
                                and then Tables.High_Water (T) = Tables.High_Water (T)'Old)
                 and then Tables.Live_Count (T) = Tables.Live_Count (T)'Old;

end Memory_Objects.In_Place;
