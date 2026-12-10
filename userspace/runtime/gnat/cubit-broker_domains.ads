-------------------------------------------------------------------------------
--  CuBit Runtime Library
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Proved generic Trust Domain lifecycle & ceiling table for broker services
--  (CTX-001): centralizes fail-closed enforcement, Freeze-before-Set safety,
--  System_Domain immunity, and atomic Revoke across filesystem, netstack,
--  secrets, and config brokers.
--
--  @description
--  Pure SPARK, proved at gnatprove level 2 with 0 pragma Assume
--  (tests/domain-partitions). Replaces duplicated per-broker Frozen/Locked
--  state machines with a single verified contract:
--    * System_Domain and No_Domain can never be inserted or frozen;
--    * Every non-System domain fails closed (Is_Permitted = False) unless
--      explicitly Configured via Set_Ceiling AND not Frozen;
--    * Freeze on an unconfigured domain installs a Frozen tombstone so a
--      later Set_Ceiling stays Frozen until explicitly Unfrozen;
--    * Set_Ceiling preserves Frozen state on existing entries (updating claims
--      or ceilings can never silently unfreeze a Frozen domain);
--    * Revoke removes the target domain atomically, returns its prior Ceiling
--      for broker-local resource teardown, and preserves all other domains.
-------------------------------------------------------------------------------
pragma Ada_2022;
pragma Unevaluated_Use_Of_Old (Allow);
with Domain_Identities; use Domain_Identities;

generic
   type Ceiling is private;
   Empty_Ceiling  : Ceiling;
   Max_Partitions : Positive;
package CuBit.Broker_Domains with
   SPARK_Mode => On
is
   subtype Slot_Index is Positive range 1 .. Max_Partitions;

   type Entry_Record is record
      Used       : Boolean := False;
      Domain     : Domain_Identity := No_Domain;
      Configured : Boolean := False;
      Frozen     : Boolean := False;
      Data       : Ceiling := Empty_Ceiling;
   end record;

   type Entry_Array is array (Slot_Index) of Entry_Record;

   type Table is record
      Entries      : Entry_Array := [others => (others => <>)];
      Active_Count : Natural := 0;
   end record;

   --  Strictly System_Domain (never No_Domain!). No_Domain always fails closed
   --  so uninitialized or unstamped structs can never escalate to System_Domain.
   function Is_System_Domain (Domain : Domain_Identity) return Boolean is
     (Domain = System_Domain);

   --  Domains that may never be inserted, configured, or frozen in the table.
   function Is_Reserved_Domain (Domain : Domain_Identity) return Boolean is
     (Domain = No_Domain or else Domain = System_Domain);

   --  Strong-typed admission witness: callers cannot fabricate an admitted
   --  Vetted_Caller without passing through Admit (T, Domain, Vetted).
   type Vetted_Caller is private;

   function Is_Admitted (V : Vetted_Caller) return Boolean;
   function Domain_Of (V : Vetted_Caller) return Domain_Identity
   with
      Pre  => Is_Admitted (V),
      Post => Domain_Of'Result /= No_Domain;
   function Is_System (V : Vetted_Caller) return Boolean
   with
      Pre => Is_Admitted (V);
   function Ceiling_Of (V : Vetted_Caller) return Ceiling
   with
      Pre => Is_Admitted (V) and then not Is_System (V);

   function Count_Used (E : Entry_Array; Upto : Natural) return Natural is
     (if Upto = 0 then 0
      else Count_Used (E, Upto - 1) + (if E (Upto).Used then 1 else 0))
   with
      Pre                => Upto <= Max_Partitions,
      Subprogram_Variant => (Decreases => Upto),
      Post               => Count_Used'Result <= Upto;

   function Valid (T : Table) return Boolean is
     (T.Active_Count <= Max_Partitions
      and then T.Active_Count = Count_Used (T.Entries, Max_Partitions)
      and then (for all I in Slot_Index =>
                  (if T.Entries (I).Used then
                      not Is_Reserved_Domain (T.Entries (I).Domain)
                   else
                      T.Entries (I).Domain = No_Domain
                      and then not T.Entries (I).Configured
                      and then not T.Entries (I).Frozen))
      and then (for all I in Slot_Index =>
                  (for all J in Slot_Index =>
                     (if I /= J and then T.Entries (I).Used and then T.Entries (J).Used then
                         T.Entries (I).Domain /= T.Entries (J).Domain))));

   function Contains (T : Table; Domain : Domain_Identity) return Boolean is
     (not Is_Reserved_Domain (Domain)
      and then (for some I in Slot_Index =>
                  T.Entries (I).Used and then T.Entries (I).Domain = Domain));

   function Is_Configured (T : Table; Domain : Domain_Identity) return Boolean is
     (not Is_Reserved_Domain (Domain)
      and then (for some I in Slot_Index =>
                  T.Entries (I).Used
                  and then T.Entries (I).Domain = Domain
                  and then T.Entries (I).Configured));

   function Is_Frozen (T : Table; Domain : Domain_Identity) return Boolean is
     (not Is_Reserved_Domain (Domain)
      and then (for some I in Slot_Index =>
                  T.Entries (I).Used
                  and then T.Entries (I).Domain = Domain
                  and then T.Entries (I).Frozen));

   --  Canonical broker admission predicate: System_Domain always passes;
   --  No_Domain ALWAYS fails closed; any non-System domain passes iff
   --  explicitly Configured and not Frozen.
   function Is_Permitted (T : Table; Domain : Domain_Identity) return Boolean is
     (Domain = System_Domain
      or else (Domain /= No_Domain
               and then (for some I in Slot_Index =>
                           T.Entries (I).Used
                           and then T.Entries (I).Domain = Domain
                           and then T.Entries (I).Configured
                           and then not T.Entries (I).Frozen)));

   procedure Clear (T : out Table)
   with
      Global => null,
      Post   => Valid (T)
                and then T.Active_Count = 0
                and then (for all I in Slot_Index => not T.Entries (I).Used);

   --  Strong-typed admission gate returning a private Vetted_Caller witness.
   procedure Admit
     (T      : Table;
      Domain : Domain_Identity;
      Vetted : out Vetted_Caller)
   with
      Global => null,
      Pre    => Valid (T),
      Post   => Is_Admitted (Vetted) = Is_Permitted (T, Domain)
                and then (if Domain = No_Domain then not Is_Admitted (Vetted))
                and then (if Is_Admitted (Vetted) then
                             Domain_Of (Vetted) = Domain
                             and then Is_System (Vetted) = Is_System_Domain (Domain));

   --  Fast-path access check: resolves System_Domain bypass, fail-closed
   --  No_Domain/unconfigured/frozen checks, and active ceiling payload in one call.
   procedure Lookup_Active
     (T         : Table;
      Domain    : Domain_Identity;
      Permitted : out Boolean;
      Is_System : out Boolean;
      Data      : out Ceiling)
   with
      Global => null,
      Pre    => Valid (T),
      Post   => Is_System = Is_System_Domain (Domain)
                and then Permitted = Is_Permitted (T, Domain)
                and then (if Domain = No_Domain then not Permitted and then not Is_System)
                and then (if Permitted and then not Is_System then
                             (for some I in Slot_Index =>
                                T.Entries (I).Used
                                and then T.Entries (I).Domain = Domain
                                and then T.Entries (I).Configured
                                and then not T.Entries (I).Frozen
                                and then T.Entries (I).Data = Data)
                          else
                             Data = Empty_Ceiling);

   --  Administrative lookup (returns stored ceiling even when Frozen or
   --  unconfigured, e.g. to preserve broker slot indices across updates).
   procedure Lookup_Stored
     (T          : Table;
      Domain     : Domain_Identity;
      Found      : out Boolean;
      Configured : out Boolean;
      Frozen     : out Boolean;
      Data       : out Ceiling)
   with
      Global => null,
      Pre    => Valid (T),
      Post   => Found = Contains (T, Domain)
                and then (if Found then
                             (for some I in Slot_Index =>
                                T.Entries (I).Used
                                and then T.Entries (I).Domain = Domain
                                and then T.Entries (I).Configured = Configured
                                and then T.Entries (I).Frozen = Frozen
                                and then T.Entries (I).Data = Data)
                          else
                             not Configured and then not Frozen and then Data = Empty_Ceiling);

   type Update_Result is (Inserted, Updated, Table_Full, Invalid_Domain);

   --  Install or replace Domain's ceiling. Preserves Frozen if Domain was
   --  already present (including Freeze-before-Set tombstones).
   procedure Set_Ceiling
     (T      : in out Table;
      Domain : Domain_Identity;
      Data   : Ceiling;
      Result : out Update_Result)
   with
      Global => null,
      Pre    => Valid (T),
      Post   => Valid (T)
                and then (if Is_Reserved_Domain (Domain) then
                             Result = Invalid_Domain and then T = T'Old
                          elsif Result in Inserted | Updated then
                             Contains (T, Domain)
                             and then Is_Configured (T, Domain)
                             and then Is_Frozen (T, Domain) = Is_Frozen (T'Old, Domain)
                             and then Is_Permitted (T, Domain) = not Is_Frozen (T'Old, Domain)
                             and then (for all I in Slot_Index =>
                                         (if T'Old.Entries (I).Used
                                             and then T'Old.Entries (I).Domain /= Domain
                                          then T.Entries (I) = T'Old.Entries (I)))
                             and then (for some I in Slot_Index =>
                                         T.Entries (I).Used
                                         and then T.Entries (I).Domain = Domain
                                         and then T.Entries (I).Configured
                                         and then T.Entries (I).Data = Data)
                          else
                             Result = Table_Full
                             and then not Contains (T'Old, Domain)
                             and then T = T'Old);

   --  Freeze Domain (inserting an unconfigured Frozen tombstone if not yet
   --  configured so a later Set_Ceiling cannot bypass the freeze).
   procedure Freeze
     (T      : in out Table;
      Domain : Domain_Identity;
      Result : out Update_Result)
   with
      Global => null,
      Pre    => Valid (T),
      Post   => Valid (T)
                and then (if Is_Reserved_Domain (Domain) then
                             Result = Invalid_Domain and then T = T'Old
                          elsif Result in Inserted | Updated then
                             Contains (T, Domain)
                             and then Is_Frozen (T, Domain)
                             and then not Is_Permitted (T, Domain)
                             and then Is_Configured (T, Domain) = Is_Configured (T'Old, Domain)
                             and then (for all I in Slot_Index =>
                                         (if T'Old.Entries (I).Used
                                             and then T'Old.Entries (I).Domain /= Domain
                                          then T.Entries (I) = T'Old.Entries (I)))
                          else
                             Result = Table_Full
                             and then not Contains (T'Old, Domain)
                             and then T = T'Old);

   --  Unfreeze Domain if present. Leaves unconfigured tombstones fail-closed.
   procedure Unfreeze
     (T      : in out Table;
      Domain : Domain_Identity;
      Found  : out Boolean)
   with
      Global => null,
      Pre    => Valid (T),
      Post   => Valid (T)
                and then Found = Contains (T'Old, Domain)
                and then not Is_Frozen (T, Domain)
                and then Is_Configured (T, Domain) = Is_Configured (T'Old, Domain)
                and then Is_Permitted (T, Domain) =
                           (Is_System_Domain (Domain) or else Is_Configured (T'Old, Domain))
                and then (for all I in Slot_Index =>
                            (if T'Old.Entries (I).Used
                                and then T'Old.Entries (I).Domain /= Domain
                             then T.Entries (I) = T'Old.Entries (I)));

   --  Revoke Domain atomically, returning its prior Ceiling for cleanup.
   procedure Revoke
     (T        : in out Table;
      Domain   : Domain_Identity;
      Removed  : out Boolean;
      Old_Data : out Ceiling)
   with
      Global => null,
      Pre    => Valid (T),
      Post   => Valid (T)
                and then Removed = Contains (T'Old, Domain)
                and then not Contains (T, Domain)
                and then not Is_Frozen (T, Domain)
                and then not Is_Configured (T, Domain)
                and then (if not Is_System_Domain (Domain) then not Is_Permitted (T, Domain))
                and then (if not Removed then Old_Data = Empty_Ceiling)
                and then (for all I in Slot_Index =>
                            (if T'Old.Entries (I).Used
                                and then T'Old.Entries (I).Domain /= Domain
                             then T.Entries (I) = T'Old.Entries (I)));

private

   type Vetted_Caller is record
      Admitted  : Boolean := False;
      Domain    : Domain_Identity := No_Domain;
      System_Ok : Boolean := False;
      Data      : Ceiling := Empty_Ceiling;
   end record;

   function Is_Admitted (V : Vetted_Caller) return Boolean is
     (V.Admitted and then V.Domain /= No_Domain);

   function Domain_Of (V : Vetted_Caller) return Domain_Identity is
     (V.Domain);

   function Is_System (V : Vetted_Caller) return Boolean is
     (V.System_Ok);

   function Ceiling_Of (V : Vetted_Caller) return Ceiling is
     (V.Data);

end CuBit.Broker_Domains;
