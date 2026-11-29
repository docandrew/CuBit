-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Memory objects (IPC revision 2, S3a): every in-place rewrite of a memory
-- capability the kernel makes, in SPARK.
--
-- @description
-- Adopt, Unadopt, Map, Unmap and a revoker's re-stamp rewrite the caller's
-- capability in place (Capability_Tables.Replace: the same slot,
-- generation and handle word). Replace's precondition is the element's
-- rule, Capability_Derivation.Replaceable (design review 1 #9). The glue
-- (Process.Memory_Objects) never builds the item it writes: it calls these,
-- which build it from the live item with Memory_Objects' constructors, so
-- each write is proved Replaceable for the item it replaces.
--
-- Proved (gnatprove level 2, tests/memory-objects): every call's Replace
-- precondition; the item written is exactly the constructor's (kind,
-- object, tag and generation kept, rights unchanged; a re-stamp only from
-- the object's generation before the Revoke, one on); nothing else in the
-- table changes.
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

    -- A revoker's re-stamp: Current is the object's generation after Revoke
    -- answered Revoked, read under the object lock (Restamped_Capability).
    procedure Restamp (T : in out Tables.Table; H : Tables.Handle; Current : Generation)
    with Pre  => Tables.Valid (T) and then Tables.Check (T, H) = Tables.Current
                 and then Item (T, H).rights (RIGHT_REVOKE)
                 and then Item (T, H).gen < Generation_Limit
                 and then Current = Item (T, H).gen + 1,
         Post => Rewritten (Tables.Model (T)'Old, Tables.Model (T), T, H,
                            Restamped_Capability (Item (T, H)'Old, Current),
                            Tables.Is_Bound (T, Tables.Slot_Of (H))'Old)
                 and then Item (T, H).gen = Current
                 and then Tables.Live_Count (T) = Tables.Live_Count (T)'Old;

end Memory_Objects.In_Place;
