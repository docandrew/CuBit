-------------------------------------------------------------------------------
--  CuBit Runtime Library
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Proved generic Trust Domain lifecycle & ceiling table implementation.
-------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.Broker_Domains with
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
      T :=
        (Entries      => [others => (Used => False, Domain => No_Domain,
                                     Configured => False, Frozen => False,
                                     Data => Empty_Ceiling)],
         Active_Count => 0);
      Lemma_Count_Zero (T.Entries, Max_Partitions);
   end Clear;

   procedure Admit
     (T      : Table;
      Domain : Domain_Identity;
      Vetted : out Vetted_Caller)
   is
      Perm   : Boolean;
      Is_Sys : Boolean;
      Data   : Ceiling;
   begin
      Lookup_Active (T, Domain, Perm, Is_Sys, Data);
      if Perm then
         Vetted :=
           (Admitted  => True,
            Domain    => Domain,
            System_Ok => Is_Sys,
            Data      => Data);
      else
         Vetted :=
           (Admitted  => False,
            Domain    => No_Domain,
            System_Ok => False,
            Data      => Empty_Ceiling);
      end if;
   end Admit;

   procedure Lookup_Active
     (T         : Table;
      Domain    : Domain_Identity;
      Permitted : out Boolean;
      Is_System : out Boolean;
      Data      : out Ceiling)
   is
   begin
      Is_System := Is_System_Domain (Domain);
      Data := Empty_Ceiling;
      if Domain = No_Domain then
         Permitted := False;
         return;
      elsif Is_System then
         Permitted := True;
         return;
      end if;

      Permitted := False;
      for I in Slot_Index loop
         if T.Entries (I).Used and then T.Entries (I).Domain = Domain then
            if T.Entries (I).Configured and then not T.Entries (I).Frozen then
               Permitted := True;
               Data := T.Entries (I).Data;
            end if;
            return;
         end if;

         pragma Loop_Invariant
           (for all K in Slot_Index'First .. I =>
              not (T.Entries (K).Used and then T.Entries (K).Domain = Domain));
      end loop;
   end Lookup_Active;

   procedure Lookup_Stored
     (T          : Table;
      Domain     : Domain_Identity;
      Found      : out Boolean;
      Configured : out Boolean;
      Frozen     : out Boolean;
      Data       : out Ceiling)
   is
   begin
      Found := False;
      Configured := False;
      Frozen := False;
      Data := Empty_Ceiling;

      if Is_Reserved_Domain (Domain) then
         return;
      end if;

      for I in Slot_Index loop
         if T.Entries (I).Used and then T.Entries (I).Domain = Domain then
            Found := True;
            Configured := T.Entries (I).Configured;
            Frozen := T.Entries (I).Frozen;
            Data := T.Entries (I).Data;
            return;
         end if;

         pragma Loop_Invariant
           (for all K in Slot_Index'First .. I =>
              not (T.Entries (K).Used and then T.Entries (K).Domain = Domain));
      end loop;
   end Lookup_Stored;

   procedure Set_Ceiling
     (T      : in out Table;
      Domain : Domain_Identity;
      Data   : Ceiling;
      Result : out Update_Result)
   is
      Before     : constant Entry_Array := T.Entries;
      Free_Found : Boolean := False;
      Free_Slot  : Slot_Index := Slot_Index'First;
   begin
      if Is_Reserved_Domain (Domain) then
         Result := Invalid_Domain;
         return;
      end if;

      for I in Slot_Index loop
         if T.Entries (I).Used then
            if T.Entries (I).Domain = Domain then
               T.Entries (I).Configured := True;
               T.Entries (I).Data := Data;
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
        (Used       => True,
         Domain     => Domain,
         Configured => True,
         Frozen     => False,
         Data       => Data);
      T.Active_Count := T.Active_Count + 1;
      Lemma_Count_Update (Before, T.Entries, Free_Slot, Max_Partitions);
      Result := Inserted;
   end Set_Ceiling;

   procedure Freeze
     (T      : in out Table;
      Domain : Domain_Identity;
      Result : out Update_Result)
   is
      Before     : constant Entry_Array := T.Entries;
      Free_Found : Boolean := False;
      Free_Slot  : Slot_Index := Slot_Index'First;
   begin
      if Is_Reserved_Domain (Domain) then
         Result := Invalid_Domain;
         return;
      end if;

      for I in Slot_Index loop
         if T.Entries (I).Used then
            if T.Entries (I).Domain = Domain then
               T.Entries (I).Frozen := True;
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
        (Used       => True,
         Domain     => Domain,
         Configured => False,
         Frozen     => True,
         Data       => Empty_Ceiling);
      T.Active_Count := T.Active_Count + 1;
      Lemma_Count_Update (Before, T.Entries, Free_Slot, Max_Partitions);
      Result := Inserted;
   end Freeze;

   procedure Unfreeze
     (T      : in out Table;
      Domain : Domain_Identity;
      Found  : out Boolean)
   is
      Before : constant Entry_Array := T.Entries;
   begin
      Found := False;
      if Is_Reserved_Domain (Domain) then
         return;
      end if;

      for I in Slot_Index loop
         if T.Entries (I).Used and then T.Entries (I).Domain = Domain then
            T.Entries (I).Frozen := False;
            Lemma_Count_Update (Before, T.Entries, I, Max_Partitions);
            Found := True;
            return;
         end if;

         pragma Loop_Invariant
           (for all K in Slot_Index'First .. I =>
              not (T.Entries (K).Used and then T.Entries (K).Domain = Domain));
      end loop;
   end Unfreeze;

   procedure Revoke
     (T        : in out Table;
      Domain   : Domain_Identity;
      Removed  : out Boolean;
      Old_Data : out Ceiling)
   is
      Before : constant Entry_Array := T.Entries;
   begin
      Removed := False;
      Old_Data := Empty_Ceiling;

      if Is_Reserved_Domain (Domain) then
         return;
      end if;

      for I in Slot_Index loop
         if T.Entries (I).Used and then T.Entries (I).Domain = Domain then
            Lemma_Count_Positive (Before, I, Max_Partitions);
            Old_Data := T.Entries (I).Data;
            T.Entries (I) :=
              (Used       => False,
               Domain     => No_Domain,
               Configured => False,
               Frozen     => False,
               Data       => Empty_Ceiling);
            T.Active_Count := T.Active_Count - 1;
            Lemma_Count_Update (Before, T.Entries, I, Max_Partitions);
            Removed := True;
            return;
         end if;

         pragma Loop_Invariant
           (for all K in Slot_Index'First .. I =>
              not (T.Entries (K).Used and then T.Entries (K).Domain = Domain));
      end loop;
   end Revoke;

end CuBit.Broker_Domains;
