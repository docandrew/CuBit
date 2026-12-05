-------------------------------------------------------------------------------
--  CuBit Runtime Library
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Generic Trust Domain partition table (CTX-001, PRT-1): reusable, zero-
--  ceremony state partitioning keyed by 64-bit Domain_Identity for
--  broker_partitioned and broker_ceiling services.
--
--  @description
--  Pure SPARK, proved at gnatprove level 2 with 0 pragma Assume
--  (tests/domain-partitions). Guarantees:
--  * No duplicate Domain_Identity keys and no No_Domain entries;
--  * Exact Active_Count matching the number of occupied slots;
--  * Revoke_Domain removes the target domain completely (Contains = False,
--    Lookup = Found => False) while preserving every other domain's entry.
-------------------------------------------------------------------------------
pragma Ada_2022;
pragma Unevaluated_Use_Of_Old (Allow);
with Domain_Identities; use Domain_Identities;

generic
   type Element is private;
   Empty_Element  : Element;
   Max_Partitions : Positive;
package CuBit.Domain_Partitions with
   SPARK_Mode => On
is
   subtype Slot_Index is Positive range 1 .. Max_Partitions;

   type Entry_Record is record
      Used   : Boolean := False;
      Domain : Domain_Identity := No_Domain;
      Value  : Element := Empty_Element;
   end record;

   type Entry_Array is array (Slot_Index) of Entry_Record;

   type Table is record
      Entries      : Entry_Array := [others => (others => <>)];
      Active_Count : Natural := 0;
   end record;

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
                      T.Entries (I).Domain /= No_Domain
                   else
                      T.Entries (I).Domain = No_Domain))
      and then (for all I in Slot_Index =>
                  (for all J in Slot_Index =>
                     (if I /= J and then T.Entries (I).Used and then T.Entries (J).Used then
                         T.Entries (I).Domain /= T.Entries (J).Domain))));

   function Contains (T : Table; Domain : Domain_Identity) return Boolean is
     (Domain /= No_Domain
      and then (for some I in Slot_Index =>
                  T.Entries (I).Used and then T.Entries (I).Domain = Domain));

   procedure Clear (T : out Table)
   with
      Global => null,
      Post   => Valid (T)
                and then T.Active_Count = 0
                and then (for all I in Slot_Index => not T.Entries (I).Used);

   procedure Lookup
     (T      : Table;
      Domain : Domain_Identity;
      Found  : out Boolean;
      Value  : out Element)
   with
      Global => null,
      Pre    => Valid (T),
      Post   => Found = Contains (T, Domain)
                and then (if Found then
                             (for some I in Slot_Index =>
                                T.Entries (I).Used
                                and then T.Entries (I).Domain = Domain
                                and then T.Entries (I).Value = Value)
                          else
                             Value = Empty_Element);

   type Upsert_Result is (Inserted, Updated, Table_Full, Invalid_Domain);

   procedure Upsert
     (T      : in out Table;
      Domain : Domain_Identity;
      Value  : Element;
      Result : out Upsert_Result)
   with
      Global => null,
      Pre    => Valid (T),
      Post   => Valid (T)
                and then (if Domain = No_Domain then
                             Result = Invalid_Domain and then T = T'Old
                          elsif Result in Inserted | Updated then
                             Contains (T, Domain)
                             and then (for all I in Slot_Index =>
                                         (if T'Old.Entries (I).Used
                                             and then T'Old.Entries (I).Domain /= Domain
                                          then T.Entries (I) = T'Old.Entries (I)))
                             and then (for some I in Slot_Index =>
                                         T.Entries (I).Used
                                         and then T.Entries (I).Domain = Domain
                                         and then T.Entries (I).Value = Value)
                          else
                             Result = Table_Full
                             and then not Contains (T'Old, Domain)
                             and then T = T'Old);

   procedure Revoke_Domain
     (T       : in out Table;
      Domain  : Domain_Identity;
      Removed : out Boolean)
   with
      Global => null,
      Pre    => Valid (T),
      Post   => Valid (T)
                and then Removed = Contains (T'Old, Domain)
                and then not Contains (T, Domain)
                and then (for all I in Slot_Index =>
                            (if T'Old.Entries (I).Used
                                and then T'Old.Entries (I).Domain /= Domain
                             then T.Entries (I) = T'Old.Entries (I)));

end CuBit.Domain_Partitions;
