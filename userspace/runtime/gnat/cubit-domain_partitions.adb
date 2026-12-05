-------------------------------------------------------------------------------
--  CuBit Runtime Library
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Generic Trust Domain partition table implementation (CTX-001).
-------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.Domain_Partitions with
   SPARK_Mode => On
is
   procedure Lemma_Count_Update
     (Before, After : Entry_Array;
      Changed       : Slot_Index;
      Upto          : Natural)
   with
      Ghost,
      Pre  => Upto <= Max_Partitions
              and then (for all I in Slot_Index =>
                          (if I /= Changed then After (I).Used = Before (I).Used)),
      Post => Count_Used (After, Upto) =
                (if Changed > Upto then
                    Count_Used (Before, Upto)
                 elsif After (Changed).Used = Before (Changed).Used then
                    Count_Used (Before, Upto)
                 elsif After (Changed).Used then
                    Count_Used (Before, Upto) + 1
                 else
                    Count_Used (Before, Upto) - 1),
      Subprogram_Variant => (Decreases => Upto);

   procedure Lemma_Count_Zero (E : Entry_Array; Upto : Natural)
   with
      Ghost,
      Pre  => Upto <= Max_Partitions
              and then (for all I in Slot_Index => not E (I).Used),
      Post => Count_Used (E, Upto) = 0,
      Subprogram_Variant => (Decreases => Upto);

   procedure Lemma_Count_Less_Than_Max (E : Entry_Array; Free : Slot_Index; Upto : Natural)
   with
      Ghost,
      Pre  => Upto <= Max_Partitions and then not E (Free).Used,
      Post => (if Free <= Upto then Count_Used (E, Upto) < Upto else Count_Used (E, Upto) <= Upto),
      Subprogram_Variant => (Decreases => Upto);

   procedure Lemma_Count_Positive (E : Entry_Array; Used_At : Slot_Index; Upto : Natural)
   with
      Ghost,
      Pre  => Upto <= Max_Partitions and then E (Used_At).Used,
      Post => (if Used_At <= Upto then Count_Used (E, Upto) >= 1 else True),
      Subprogram_Variant => (Decreases => Upto);

   procedure Lemma_Count_Update
     (Before, After : Entry_Array;
      Changed       : Slot_Index;
      Upto          : Natural)
   is
   begin
      if Upto > 0 then
         Lemma_Count_Update (Before, After, Changed, Upto - 1);
      end if;
   end Lemma_Count_Update;

   procedure Lemma_Count_Zero (E : Entry_Array; Upto : Natural) is
   begin
      if Upto > 0 then
         Lemma_Count_Zero (E, Upto - 1);
      end if;
   end Lemma_Count_Zero;

   procedure Lemma_Count_Less_Than_Max (E : Entry_Array; Free : Slot_Index; Upto : Natural) is
   begin
      if Upto > 0 then
         Lemma_Count_Less_Than_Max (E, Free, Upto - 1);
      end if;
   end Lemma_Count_Less_Than_Max;

   procedure Lemma_Count_Positive (E : Entry_Array; Used_At : Slot_Index; Upto : Natural) is
   begin
      if Upto > 0 then
         Lemma_Count_Positive (E, Used_At, Upto - 1);
      end if;
   end Lemma_Count_Positive;

   procedure Clear (T : out Table) is
   begin
      T := (Entries => [others => (Used => False, Domain => No_Domain, Value => Empty_Element)],
            Active_Count => 0);
      Lemma_Count_Zero (T.Entries, Max_Partitions);
   end Clear;

   procedure Lookup
     (T      : Table;
      Domain : Domain_Identity;
      Found  : out Boolean;
      Value  : out Element)
   is
   begin
      Found := False;
      Value := Empty_Element;

      if Domain = No_Domain then
         return;
      end if;

      for I in Slot_Index loop
         if T.Entries (I).Used and then T.Entries (I).Domain = Domain then
            Found := True;
            Value := T.Entries (I).Value;
            return;
         end if;

         pragma Loop_Invariant
           (for all K in Slot_Index'First .. I =>
              not (T.Entries (K).Used and then T.Entries (K).Domain = Domain));
      end loop;
   end Lookup;

   procedure Upsert
     (T      : in out Table;
      Domain : Domain_Identity;
      Value  : Element;
      Result : out Upsert_Result)
   is
      Before     : constant Entry_Array := T.Entries;
      Free_Found : Boolean := False;
      Free_Slot  : Slot_Index := Slot_Index'First;
   begin
      if Domain = No_Domain then
         Result := Invalid_Domain;
         return;
      end if;

      for I in Slot_Index loop
         if T.Entries (I).Used then
            if T.Entries (I).Domain = Domain then
               T.Entries (I).Value := Value;
               Lemma_Count_Update (Before, T.Entries, I, Max_Partitions);
               Result := Updated;
               return;
            end if;
         elsif not Free_Found then
            Free_Found := True;
            Free_Slot := I;
         end if;

         pragma Loop_Invariant
           (for all K in Slot_Index'First .. I =>
              not (T.Entries (K).Used and then T.Entries (K).Domain = Domain));
         pragma Loop_Invariant
           (if Free_Found then not T.Entries (Free_Slot).Used);
      end loop;

      if not Free_Found then
         Result := Table_Full;
         return;
      end if;

      Lemma_Count_Less_Than_Max (Before, Free_Slot, Max_Partitions);
      T.Entries (Free_Slot) :=
        (Used => True, Domain => Domain, Value => Value);
      T.Active_Count := T.Active_Count + 1;
      Lemma_Count_Update (Before, T.Entries, Free_Slot, Max_Partitions);
      Result := Inserted;
   end Upsert;

   procedure Revoke_Domain
     (T       : in out Table;
      Domain  : Domain_Identity;
      Removed : out Boolean)
   is
      Before : constant Entry_Array := T.Entries;
   begin
      Removed := False;

      if Domain = No_Domain then
         return;
      end if;

      for I in Slot_Index loop
         if T.Entries (I).Used and then T.Entries (I).Domain = Domain then
            Lemma_Count_Positive (Before, I, Max_Partitions);
            T.Entries (I) :=
              (Used => False, Domain => No_Domain, Value => Empty_Element);
            T.Active_Count := T.Active_Count - 1;
            Lemma_Count_Update (Before, T.Entries, I, Max_Partitions);
            Removed := True;
            return;
         end if;

         pragma Loop_Invariant
           (for all K in Slot_Index'First .. I =>
              not (T.Entries (K).Used and then T.Entries (K).Domain = Domain));
      end loop;
   end Revoke_Domain;

end CuBit.Domain_Partitions;
