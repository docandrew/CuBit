------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body Activation_Table with SPARK_Mode is

   procedure Lemma_RAM_Sum_Change
     (Before, After : Slot_Array;
      Changed       : Slot_Index)
   with Ghost,
        Pre  => (for all I in Slot_Index =>
                   Before (I).RAM_Ceiling_MB <= ID.Maximum_RAM_Ceiling_MB
                   and then After (I).RAM_Ceiling_MB <= ID.Maximum_RAM_Ceiling_MB)
                and then (for all I in Slot_Index =>
                            (if I /= Changed then Before (I) = After (I))),
        Post => RAM_Sum_Up_To (After, Max_Slots) +
                  (if Before (Changed).State /= Dormant
                   then Before (Changed).RAM_Ceiling_MB else 0)
                = RAM_Sum_Up_To (Before, Max_Slots) +
                  (if After (Changed).State /= Dormant
                   then After (Changed).RAM_Ceiling_MB else 0);

   procedure Lemma_RAM_Sum_Change
     (Before, After : Slot_Array;
      Changed       : Slot_Index)
   is
   begin
      for K in 1 .. Max_Slots loop
         pragma Loop_Invariant
           (if K < Changed then
              RAM_Sum_Up_To (After, K) = RAM_Sum_Up_To (Before, K)
            else
              RAM_Sum_Up_To (After, K) +
                (if Before (Changed).State /= Dormant
                 then Before (Changed).RAM_Ceiling_MB else 0)
              = RAM_Sum_Up_To (Before, K) +
                (if After (Changed).State /= Dormant
                 then After (Changed).RAM_Ceiling_MB else 0));
      end loop;
   end Lemma_RAM_Sum_Change;

   procedure Lemma_Domain_Count_Change
     (Before, After : Slot_Array;
      Changed       : Slot_Index;
      Domain        : IC.Domain_Word;
      Kind          : ID.Activation_Kind)
   with Ghost,
        Pre  => (for all I in Slot_Index =>
                   (if I /= Changed then Before (I) = After (I))),
        Post => Domain_Kind_Count (After, Max_Slots, Domain, Kind) +
                  (if Before (Changed).State /= Dormant
                     and then Before (Changed).Domain = Domain
                     and then Before (Changed).Activation = Kind
                   then 1 else 0)
                = Domain_Kind_Count (Before, Max_Slots, Domain, Kind) +
                  (if After (Changed).State /= Dormant
                     and then After (Changed).Domain = Domain
                     and then After (Changed).Activation = Kind
                   then 1 else 0);

   procedure Lemma_Domain_Count_Change
     (Before, After : Slot_Array;
      Changed       : Slot_Index;
      Domain        : IC.Domain_Word;
      Kind          : ID.Activation_Kind)
   is
   begin
      for K in 1 .. Max_Slots loop
         pragma Loop_Invariant
           (if K < Changed then
              Domain_Kind_Count (After, K, Domain, Kind) =
                Domain_Kind_Count (Before, K, Domain, Kind)
            else
              Domain_Kind_Count (After, K, Domain, Kind) +
                (if Before (Changed).State /= Dormant
                   and then Before (Changed).Domain = Domain
                   and then Before (Changed).Activation = Kind
                 then 1 else 0)
              = Domain_Kind_Count (Before, K, Domain, Kind) +
                (if After (Changed).State /= Dormant
                   and then After (Changed).Domain = Domain
                   and then After (Changed).Activation = Kind
                 then 1 else 0));
      end loop;
   end Lemma_Domain_Count_Change;

   procedure Lemma_Uniqueness_Preserved
     (Before, After : Slot_Array;
      Changed       : Slot_Index)
   with Ghost,
        Pre  => (for all I in Slot_Index =>
                   (if I /= Changed then After (I) = Before (I)))
                and then (for all A in Slot_Index =>
                            (for all B in Slot_Index =>
                               (if A /= B
                                  and then Active (Before (A))
                                  and then Active (Before (B))
                                  and then Before (A).Activation /= ID.Per_Caller
                                  and then Before (B).Activation /= ID.Per_Caller
                                then Before (A).Domain /= Before (B).Domain
                                     or else Before (A).Contract /= Before (B).Contract)))
                and then Active (Before (Changed))
                and then Active (After (Changed))
                and then After (Changed).Domain = Before (Changed).Domain
                and then After (Changed).Contract = Before (Changed).Contract
                and then After (Changed).Activation = Before (Changed).Activation,
        Post => (for all A in Slot_Index =>
                   (for all B in Slot_Index =>
                      (if A /= B
                         and then Active (After (A))
                         and then Active (After (B))
                         and then After (A).Activation /= ID.Per_Caller
                         and then After (B).Activation /= ID.Per_Caller
                       then After (A).Domain /= After (B).Domain
                            or else After (A).Contract /= After (B).Contract)));

   procedure Lemma_Uniqueness_Preserved
     (Before, After : Slot_Array;
      Changed       : Slot_Index)
   is
      pragma Unreferenced (Before, After, Changed);
   begin
      null;
   end Lemma_Uniqueness_Preserved;

   procedure Lemma_All_Domain_Counts_Preserved
     (Before, After : Slot_Array;
      Changed       : Slot_Index)
   with Ghost,
        Pre  => (for all I in Slot_Index =>
                   (if I /= Changed then Before (I) = After (I)))
                and then Before (Changed).State /= Dormant
                and then After (Changed).State /= Dormant
                and then Before (Changed).Domain = After (Changed).Domain
                and then Before (Changed).Activation = After (Changed).Activation,
        Post => (for all I in Slot_Index =>
                   Domain_Kind_Count (After, Max_Slots, After (I).Domain, ID.On_Demand) =
                     Domain_Kind_Count (Before, Max_Slots, After (I).Domain, ID.On_Demand)
                   and then Domain_Kind_Count (After, Max_Slots, After (I).Domain, ID.Per_Caller) =
                     Domain_Kind_Count (Before, Max_Slots, After (I).Domain, ID.Per_Caller));

   procedure Lemma_All_Domain_Counts_Preserved
     (Before, After : Slot_Array;
      Changed       : Slot_Index)
   is
   begin
      for I in Slot_Index loop
         pragma Loop_Invariant
           (for all K in 1 .. I - 1 =>
              Domain_Kind_Count (After, Max_Slots, After (K).Domain, ID.On_Demand) =
                Domain_Kind_Count (Before, Max_Slots, After (K).Domain, ID.On_Demand)
              and then Domain_Kind_Count (After, Max_Slots, After (K).Domain, ID.Per_Caller) =
                Domain_Kind_Count (Before, Max_Slots, After (K).Domain, ID.Per_Caller));
         Lemma_Domain_Count_Change (Before, After, Changed, After (I).Domain, ID.On_Demand);
         Lemma_Domain_Count_Change (Before, After, Changed, After (I).Domain, ID.Per_Caller);
      end loop;
   end Lemma_All_Domain_Counts_Preserved;

   procedure Lemma_All_Domain_Counts_Nonincreasing
     (Before, After : Slot_Array;
      Changed       : Slot_Index)
   with Ghost,
        Pre  => (for all I in Slot_Index =>
                   (if I /= Changed then Before (I) = After (I)))
                and then After (Changed).State = Dormant,
        Post => (for all I in Slot_Index =>
                   Domain_Kind_Count (After, Max_Slots, After (I).Domain, ID.On_Demand) <=
                     Domain_Kind_Count (Before, Max_Slots, After (I).Domain, ID.On_Demand)
                   and then Domain_Kind_Count (After, Max_Slots, After (I).Domain, ID.Per_Caller) <=
                     Domain_Kind_Count (Before, Max_Slots, After (I).Domain, ID.Per_Caller));

   procedure Lemma_All_Domain_Counts_Nonincreasing
     (Before, After : Slot_Array;
      Changed       : Slot_Index)
   is
   begin
      for I in Slot_Index loop
         pragma Loop_Invariant
           (for all K in 1 .. I - 1 =>
              Domain_Kind_Count (After, Max_Slots, After (K).Domain, ID.On_Demand) <=
                Domain_Kind_Count (Before, Max_Slots, After (K).Domain, ID.On_Demand)
              and then Domain_Kind_Count (After, Max_Slots, After (K).Domain, ID.Per_Caller) <=
                Domain_Kind_Count (Before, Max_Slots, After (K).Domain, ID.Per_Caller));
         Lemma_Domain_Count_Change (Before, After, Changed, After (I).Domain, ID.On_Demand);
         Lemma_Domain_Count_Change (Before, After, Changed, After (I).Domain, ID.Per_Caller);
      end loop;
   end Lemma_All_Domain_Counts_Nonincreasing;

   procedure Lemma_Domain_Count_On_Activate
     (Before, After : Slot_Array;
      Changed       : Slot_Index)
   with Ghost,
        Pre  => (for all I in Slot_Index =>
                   (if I /= Changed then Before (I) = After (I)))
                and then Before (Changed).State = Dormant
                and then After (Changed).State /= Dormant,
        Post => (for all I in Slot_Index =>
                   (if After (I).Domain /= After (Changed).Domain then
                      Domain_Kind_Count (After, Max_Slots, After (I).Domain, ID.On_Demand) =
                        Domain_Kind_Count (Before, Max_Slots, After (I).Domain, ID.On_Demand)
                      and then Domain_Kind_Count (After, Max_Slots, After (I).Domain, ID.Per_Caller) =
                        Domain_Kind_Count (Before, Max_Slots, After (I).Domain, ID.Per_Caller)));

   procedure Lemma_Domain_Count_On_Activate
     (Before, After : Slot_Array;
      Changed       : Slot_Index)
   is
   begin
      for I in Slot_Index loop
         pragma Loop_Invariant
           (for all K in 1 .. I - 1 =>
              (if After (K).Domain /= After (Changed).Domain then
                 Domain_Kind_Count (After, Max_Slots, After (K).Domain, ID.On_Demand) =
                   Domain_Kind_Count (Before, Max_Slots, After (K).Domain, ID.On_Demand)
                 and then Domain_Kind_Count (After, Max_Slots, After (K).Domain, ID.Per_Caller) =
                   Domain_Kind_Count (Before, Max_Slots, After (K).Domain, ID.Per_Caller)));
         if After (I).Domain /= After (Changed).Domain then
            Lemma_Domain_Count_Change (Before, After, Changed, After (I).Domain, ID.On_Demand);
            Lemma_Domain_Count_Change (Before, After, Changed, After (I).Domain, ID.Per_Caller);
         end if;
      end loop;
   end Lemma_Domain_Count_On_Activate;

   function Count_Domain_Kind
     (P      : Pool;
      Domain : IC.Domain_Word;
      Kind   : ID.Activation_Kind) return Natural
   with Post => Count_Domain_Kind'Result =
                  Domain_Kind_Count (P.Slots, Max_Slots, Domain, Kind);

   function Count_Domain_Kind
     (P      : Pool;
      Domain : IC.Domain_Word;
      Kind   : ID.Activation_Kind) return Natural
   is
      Total : Natural := 0;
   begin
      for I in Slot_Index loop
         pragma Loop_Invariant (Total = Domain_Kind_Count (P.Slots, I - 1, Domain, Kind));
         pragma Loop_Invariant (Total <= I - 1);
         if P.Slots (I).State /= Dormant
           and then P.Slots (I).Domain = Domain
           and then P.Slots (I).Activation = Kind
         then
            Total := Total + 1;
         end if;
      end loop;
      return Total;
   end Count_Domain_Kind;

   function Saturating_Add (A, B : Unsigned_64) return Unsigned_64 is
     (if B > Unsigned_64'Last - A then Unsigned_64'Last else A + B);

   function Has_Client (S : Slot; PID : Process_Word) return Boolean is
     (for some I in 1 .. S.Num_Clients => S.Clients (I) = PID);

   procedure Add_Client
     (S          : in out Slot;
      Caller_PID : Process_Word;
      Added      : out Boolean)
   with Pre  => Slot_Valid (S) and then S.State /= Dormant and then Caller_PID /= No_Process,
        Post => Slot_Valid (S)
                and then S.State = S'Old.State
                and then S.Domain = S'Old.Domain
                and then S.Contract = S'Old.Contract
                and then S.Activation = S'Old.Activation
                and then S.RAM_Ceiling_MB = S'Old.RAM_Ceiling_MB;

   procedure Add_Client
     (S          : in out Slot;
      Caller_PID : Process_Word;
      Added      : out Boolean)
   is
   begin
      for I in 1 .. S.Num_Clients loop
         pragma Loop_Invariant (for all K in 1 .. I - 1 => S.Clients (K) /= Caller_PID);
         if S.Clients (I) = Caller_PID then
            Added := True;
            return;
         end if;
      end loop;
      if S.Num_Clients >= S.Max_Clients then
         Added := False;
         return;
      end if;
      S.Num_Clients := S.Num_Clients + 1;
      S.Clients (S.Num_Clients) := Caller_PID;
      Added := True;
   end Add_Client;

   procedure Remove_Client
     (S          : in out Slot;
      Caller_PID : Process_Word;
      Removed    : out Boolean)
   with Pre  => Slot_Valid (S) and then S.State /= Dormant and then Caller_PID /= No_Process,
        Post => Slot_Valid (S)
                and then S.State = S'Old.State
                and then S.Domain = S'Old.Domain
                and then S.Contract = S'Old.Contract
                and then S.Activation = S'Old.Activation
                and then S.RAM_Ceiling_MB = S'Old.RAM_Ceiling_MB
                and then S.Provider_PID = S'Old.Provider_PID;

   procedure Remove_Client
     (S          : in out Slot;
      Caller_PID : Process_Word;
      Removed    : out Boolean)
   is
      Pos : Natural := 0;
   begin
      Removed := False;
      for I in 1 .. S.Num_Clients loop
         if S.Clients (I) = Caller_PID then
            Pos := I;
            exit;
         end if;
      end loop;
      if Pos = 0 then
         return;
      end if;
      for I in Pos .. S.Num_Clients - 1 loop
         pragma Loop_Invariant (S.Num_Clients in 1 .. S.Max_Clients);
         pragma Loop_Invariant (Pos in 1 .. S.Num_Clients);
         pragma Loop_Invariant
           (for all K in 1 .. I - 1 => S.Clients (K) /= No_Process);
         pragma Loop_Invariant
           (for all K in I .. S.Num_Clients => S.Clients (K) /= No_Process);
         pragma Loop_Invariant
           (for all A in 1 .. I - 1 =>
              (for all B in 1 .. I - 1 => (if A /= B then S.Clients (A) /= S.Clients (B))));
         pragma Loop_Invariant
           (for all A in I + 1 .. S.Num_Clients =>
              (for all B in I + 1 .. S.Num_Clients => (if A /= B then S.Clients (A) /= S.Clients (B))));
         pragma Loop_Invariant
           (for all A in 1 .. I - 1 =>
              (for all B in I + 1 .. S.Num_Clients => S.Clients (A) /= S.Clients (B)));
         S.Clients (I) := S.Clients (I + 1);
      end loop;
      S.Clients (S.Num_Clients) := No_Process;
      S.Num_Clients := S.Num_Clients - 1;
      Removed := True;
   end Remove_Client;

   procedure Init (P : out Pool; RAM_Budget_MB : Positive) is
   begin
      P := (RAM_Budget_MB   => RAM_Budget_MB,
            Reserved_RAM_MB => 0,
            Slots           => [others => (others => <>)]);
      for K in 1 .. Max_Slots loop
         pragma Loop_Invariant (RAM_Sum_Up_To (P.Slots, K) = 0);
      end loop;
   end Init;

   procedure Find_LRU_Evictable
     (P        : Pool;
      Evict    : out Natural)
   with Pre  => Well_Formed (P),
        Post => (if Evict /= 0 then
                   Evict in Slot_Index
                   and then P.Slots (Evict).State = Ready_Headless
                   and then P.Slots (Evict).Activation = ID.On_Demand
                   and then P.Slots (Evict).Num_Clients = 0);

   procedure Find_LRU_Evictable
     (P     : Pool;
      Evict : out Natural)
   is
      Best_Time : Unsigned_64 := Unsigned_64'Last;
   begin
      Evict := 0;
      for I in Slot_Index loop
         pragma Loop_Invariant
           (if Evict /= 0 then
              Evict in Slot_Index
              and then P.Slots (Evict).State = Ready_Headless
              and then P.Slots (Evict).Activation = ID.On_Demand
              and then P.Slots (Evict).Num_Clients = 0);
         if P.Slots (I).State = Ready_Headless
           and then P.Slots (I).Activation = ID.On_Demand
           and then P.Slots (I).Num_Clients = 0
           and then (Evict = 0 or else P.Slots (I).Last_Used_Ms < Best_Time)
         then
            Evict     := I;
            Best_Time := P.Slots (I).Last_Used_Ms;
         end if;
      end loop;
   end Find_LRU_Evictable;

   procedure Request_Bind
     (P             : in out Pool;
      Domain        : IC.Domain_Word;
      Provider_Comp : IC.Component_Index;
      Offer         : ID.Offer;
      Caller_PID    : Process_Word;
      Depth         : Natural;
      Strip_Network : Boolean;
      Now_Ms        : Unsigned_64;
      Action        : out Bind_Action;
      Slot_Idx      : out Natural;
      Evict_Slot    : out Natural;
      Evict_PID     : out Process_Word)
   is
      Before   : constant Slot_Array := P.Slots with Ghost;
      Eff_Max  : constant Client_Count :=
        (if Offer.Activation = ID.Per_Caller then 1
         elsif Offer.Max_Clients > Max_Clients_Per_Slot then Max_Clients_Per_Slot
         else Offer.Max_Clients);
      Existing : Natural := 0;
      Free_Idx : Natural := 0;
      Added    : Boolean;
   begin
      Slot_Idx   := 0;
      Evict_Slot := 0;
      Evict_PID  := No_Process;

      if Depth > IC.Max_Activation_Depth then
         Action := Refused_Depth_Limit;
         return;
      end if;
      if Caller_PID = No_Process then
         Action := Refused_Invalid;
         return;
      end if;

      --  1. For Eager / On_Demand, look for an existing (Domain, Contract) slot.
      if Offer.Activation /= ID.Per_Caller then
         for I in Slot_Index loop
            pragma Loop_Invariant
              (for all K in 1 .. I - 1 =>
                 not (Active (P.Slots (K))
                      and then P.Slots (K).Activation /= ID.Per_Caller
                      and then P.Slots (K).Domain = Domain
                      and then P.Slots (K).Contract = Offer.Contract));
            if Active (P.Slots (I))
              and then P.Slots (I).Activation /= ID.Per_Caller
              and then P.Slots (I).Domain = Domain
              and then P.Slots (I).Contract = Offer.Contract
            then
               Existing := I;
               exit;
            end if;
         end loop;

         if Existing /= 0 then
            if P.Slots (Existing).State = Faulted then
               Action := Refused_Slot_Full;
               return;
            end if;
            Add_Client (P.Slots (Existing), Caller_PID, Added);
            pragma Assert
              (for all A in Slot_Index =>
                 (for all B in Slot_Index =>
                    (if A /= B
                       and then Active (P.Slots (A))
                       and then Active (P.Slots (B))
                       and then P.Slots (A).Activation /= ID.Per_Caller
                       and then P.Slots (B).Activation /= ID.Per_Caller
                     then P.Slots (A).Domain /= P.Slots (B).Domain
                          or else P.Slots (A).Contract /= P.Slots (B).Contract)));
            if not Added then
               Lemma_RAM_Sum_Change (Before, P.Slots, Existing);
               Lemma_All_Domain_Counts_Preserved (Before, P.Slots, Existing);
               Action := Refused_Max_Clients;
               return;
            end if;
            P.Slots (Existing).Last_Used_Ms := Now_Ms;
            if P.Slots (Existing).State = Draining then
               P.Slots (Existing).State         := Ready_Headless;
               P.Slots (Existing).Idle_Since_Ms := 0;
               P.Slots (Existing).Deadline_Ms   := 0;
               Action := Bind_Existing_Ready;
            elsif P.Slots (Existing).State in Ready_Headless | Ready_GUI then
               P.Slots (Existing).Idle_Since_Ms := 0;
               P.Slots (Existing).Deadline_Ms   := 0;
               Action := Bind_Existing_Ready;
            else
               Action := Coalesce_Spawning;
            end if;
            Slot_Idx := Existing;
            Lemma_RAM_Sum_Change (Before, P.Slots, Existing);
            Lemma_All_Domain_Counts_Preserved (Before, P.Slots, Existing);
            Lemma_Uniqueness_Preserved (Before, P.Slots, Existing);
            return;
         end if;
      end if;

      --  2. Check per-domain slot cap for On_Demand and Per_Caller.
      declare
         OD_Count : constant Natural := Count_Domain_Kind (P, Domain, ID.On_Demand);
         PC_Count : constant Natural := Count_Domain_Kind (P, Domain, ID.Per_Caller);
      begin
         if OD_Count > Max_On_Demand_Per_Domain
           or else (Offer.Activation = ID.On_Demand and then OD_Count = Max_On_Demand_Per_Domain)
         then
            Action := Refused_Domain_Cap;
            return;
         end if;
         if PC_Count > Max_Per_Caller_Per_Domain
           or else (Offer.Activation = ID.Per_Caller and then PC_Count = Max_Per_Caller_Per_Domain)
         then
            Action := Refused_Domain_Cap;
            return;
         end if;

         --  3. Check global RAM budget; if tight, LRU-evict an idle headless On_Demand slot.
         if Offer.RAM_Ceiling_MB > P.RAM_Budget_MB - P.Reserved_RAM_MB then
            Find_LRU_Evictable (P, Evict_Slot);
            if Evict_Slot /= 0 then
               P.Slots (Evict_Slot).State       := Draining;
               P.Slots (Evict_Slot).Deadline_Ms := Saturating_Add (Now_Ms, Default_Drain_Grace_Ms);
               Evict_PID := P.Slots (Evict_Slot).Provider_PID;
               Action    := Evict_Idle_First;
               Lemma_RAM_Sum_Change (Before, P.Slots, Evict_Slot);
               Lemma_All_Domain_Counts_Preserved (Before, P.Slots, Evict_Slot);
               Lemma_Uniqueness_Preserved (Before, P.Slots, Evict_Slot);
            else
               Action := Refused_RAM_Budget;
            end if;
            return;
         end if;

         --  4. Find a free Dormant slot; if none, try LRU eviction.
         for I in Slot_Index loop
            if P.Slots (I).State = Dormant then
               Free_Idx := I;
               exit;
            end if;
         end loop;
         if Free_Idx = 0 then
            Find_LRU_Evictable (P, Evict_Slot);
            if Evict_Slot /= 0 then
               P.Slots (Evict_Slot).State       := Draining;
               P.Slots (Evict_Slot).Deadline_Ms := Saturating_Add (Now_Ms, Default_Drain_Grace_Ms);
               Evict_PID := P.Slots (Evict_Slot).Provider_PID;
               Action    := Evict_Idle_First;
               Lemma_RAM_Sum_Change (Before, P.Slots, Evict_Slot);
               Lemma_All_Domain_Counts_Preserved (Before, P.Slots, Evict_Slot);
               Lemma_Uniqueness_Preserved (Before, P.Slots, Evict_Slot);
            else
               Action := Refused_Slot_Full;
            end if;
            return;
         end if;

         --  5. Allocate slot in Spawning state with Caller_PID bound.
         pragma Assert
           (if Offer.Activation /= ID.Per_Caller then
              (for all K in Slot_Index =>
                 not (Active (Before (K))
                      and then Before (K).Activation /= ID.Per_Caller
                      and then Before (K).Domain = Domain
                      and then Before (K).Contract = Offer.Contract)));
         P.Slots (Free_Idx) :=
           (State          => Spawning,
            Domain         => Domain,
            Contract       => Offer.Contract,
            Provider_Comp  => Provider_Comp,
            Provider_PID   => No_Process,
            Activation     => Offer.Activation,
            Purity         => Offer.Purity,
            Idle_Seconds   => Offer.Idle_Seconds,
            RAM_Ceiling_MB => Offer.RAM_Ceiling_MB,
            Max_Clients    => Eff_Max,
            Depth          => Depth,
            Strip_Network  => Strip_Network,
            Owner_Caller   => (if Offer.Activation = ID.Per_Caller then Caller_PID else No_Process),
            Clients        => [1 => Caller_PID, others => No_Process],
            Num_Clients    => 1,
            Last_Used_Ms   => Now_Ms,
            Idle_Since_Ms  => 0,
            Deadline_Ms    => Saturating_Add (Now_Ms, Default_Activation_Timeout_Ms));
         P.Reserved_RAM_MB := P.Reserved_RAM_MB + Offer.RAM_Ceiling_MB;
         Slot_Idx          := Free_Idx;
         Action            := Spawn_New;

         Lemma_RAM_Sum_Change (Before, P.Slots, Free_Idx);
         Lemma_Domain_Count_Change (Before, P.Slots, Free_Idx, Domain, ID.On_Demand);
         Lemma_Domain_Count_Change (Before, P.Slots, Free_Idx, Domain, ID.Per_Caller);
         Lemma_Domain_Count_On_Activate (Before, P.Slots, Free_Idx);
      end;
   end Request_Bind;

   procedure Mark_Spawned
     (P            : in out Pool;
      Slot_Idx     : Slot_Index;
      Provider_PID : Process_Word)
   is
      Before : constant Slot_Array := P.Slots with Ghost;
   begin
      P.Slots (Slot_Idx).Provider_PID := Provider_PID;
      Lemma_RAM_Sum_Change (Before, P.Slots, Slot_Idx);
      Lemma_All_Domain_Counts_Preserved (Before, P.Slots, Slot_Idx);
   end Mark_Spawned;

   procedure Mark_Ready
     (P            : in out Pool;
      Provider_PID : Process_Word;
      As_GUI       : Boolean;
      Now_Ms       : Unsigned_64;
      Found        : out Boolean;
      Slot_Idx     : out Natural)
   is
      Before : constant Slot_Array := P.Slots with Ghost;
   begin
      Found    := False;
      Slot_Idx := 0;
      for I in Slot_Index loop
         if P.Slots (I).State = Spawning and then P.Slots (I).Provider_PID = Provider_PID then
            if As_GUI and then P.Slots (I).Activation /= ID.Per_Caller then
               P.Slots (I).State := Ready_GUI;
            else
               P.Slots (I).State := Ready_Headless;
            end if;
            P.Slots (I).Last_Used_Ms := Now_Ms;
            P.Slots (I).Deadline_Ms  := 0;
            if P.Slots (I).State = Ready_Headless
              and then P.Slots (I).Activation = ID.On_Demand
              and then P.Slots (I).Num_Clients = 0
            then
               P.Slots (I).Idle_Since_Ms := Now_Ms;
               P.Slots (I).Deadline_Ms   :=
                 Saturating_Add (Now_Ms, Unsigned_64 (P.Slots (I).Idle_Seconds) * 1_000);
            end if;
            Found    := True;
            Slot_Idx := I;
            Lemma_RAM_Sum_Change (Before, P.Slots, I);
            Lemma_All_Domain_Counts_Preserved (Before, P.Slots, I);
            return;
         end if;
      end loop;
   end Mark_Ready;

   procedure Promote_To_GUI
     (P            : in out Pool;
      Domain       : IC.Domain_Word;
      Contract     : ID.Interface_Name;
      Found        : out Boolean;
      Slot_Idx     : out Natural;
      Provider_PID : out Process_Word)
   is
      Before : constant Slot_Array := P.Slots with Ghost;
   begin
      Found        := False;
      Slot_Idx     := 0;
      Provider_PID := No_Process;
      for I in Slot_Index loop
         if P.Slots (I).State in Ready_Headless | Ready_GUI | Draining
           and then P.Slots (I).Activation /= ID.Per_Caller
           and then P.Slots (I).Domain = Domain
           and then P.Slots (I).Contract = Contract
         then
            P.Slots (I).State         := Ready_GUI;
            P.Slots (I).Idle_Since_Ms := 0;
            P.Slots (I).Deadline_Ms   := 0;
            Found                     := True;
            Slot_Idx                  := I;
            Provider_PID              := P.Slots (I).Provider_PID;
            Lemma_RAM_Sum_Change (Before, P.Slots, I);
            Lemma_All_Domain_Counts_Preserved (Before, P.Slots, I);
            return;
         end if;
      end loop;
   end Promote_To_GUI;

   procedure Demote_From_GUI
     (P            : in out Pool;
      Provider_PID : Process_Word;
      Now_Ms       : Unsigned_64;
      Found        : out Boolean;
      Should_Drain : out Boolean;
      Slot_Idx     : out Natural)
   is
      Before : constant Slot_Array := P.Slots with Ghost;
   begin
      Found        := False;
      Should_Drain := False;
      Slot_Idx     := 0;
      for I in Slot_Index loop
         if P.Slots (I).State = Ready_GUI and then P.Slots (I).Provider_PID = Provider_PID then
            Found    := True;
            Slot_Idx := I;
            if P.Slots (I).Num_Clients = 0 and then P.Slots (I).Activation = ID.On_Demand then
               P.Slots (I).State       := Draining;
               P.Slots (I).Deadline_Ms := Saturating_Add (Now_Ms, Default_Drain_Grace_Ms);
               Should_Drain            := True;
            else
               P.Slots (I).State         := Ready_Headless;
               P.Slots (I).Last_Used_Ms  := Now_Ms;
               P.Slots (I).Idle_Since_Ms := 0;
               P.Slots (I).Deadline_Ms   := 0;
            end if;
            Lemma_RAM_Sum_Change (Before, P.Slots, I);
            Lemma_All_Domain_Counts_Preserved (Before, P.Slots, I);
            pragma Assert
              (for all A in Slot_Index =>
                 (for all B in Slot_Index =>
                    (if A /= B
                       and then Active (P.Slots (A))
                       and then Active (P.Slots (B))
                       and then P.Slots (A).Activation /= ID.Per_Caller
                       and then P.Slots (B).Activation /= ID.Per_Caller
                     then P.Slots (A).Domain /= P.Slots (B).Domain
                          or else P.Slots (A).Contract /= P.Slots (B).Contract)));
            return;
         end if;
      end loop;
   end Demote_From_GUI;

   procedure Disconnect_Client
     (P          : in out Pool;
      Caller_PID : Process_Word;
      Now_Ms     : Unsigned_64;
      Reap_PIDs  : out PID_List;
      Reap_Count : out Slot_Count)
   is
   begin
      Reap_PIDs  := [others => No_Process];
      Reap_Count := 0;
      for I in Slot_Index loop
         pragma Loop_Invariant (Well_Formed (P));
         pragma Loop_Invariant (Reap_Count < I);
         if Active (P.Slots (I)) then
            declare
               Before  : constant Slot_Array := P.Slots with Ghost;
               Removed : Boolean;
            begin
               if P.Slots (I).Activation = ID.Per_Caller
                 and then P.Slots (I).Owner_Caller = Caller_PID
               then
                  Remove_Client (P.Slots (I), Caller_PID, Removed);
                  if Removed or else P.Slots (I).State not in Draining | Faulted then
                     if P.Slots (I).State not in Draining | Faulted then
                        P.Slots (I).State       := Draining;
                        P.Slots (I).Deadline_Ms := Saturating_Add (Now_Ms, Default_Drain_Grace_Ms);
                        if P.Slots (I).Provider_PID /= No_Process then
                           Reap_Count := Reap_Count + 1;
                           Reap_PIDs (Reap_Count) := P.Slots (I).Provider_PID;
                        end if;
                     end if;
                  end if;
                  Lemma_RAM_Sum_Change (Before, P.Slots, I);
                  Lemma_All_Domain_Counts_Preserved (Before, P.Slots, I);
                  pragma Assert
                    (for all A in Slot_Index =>
                       (for all B in Slot_Index =>
                          (if A /= B
                             and then Active (P.Slots (A))
                             and then Active (P.Slots (B))
                             and then P.Slots (A).Activation /= ID.Per_Caller
                             and then P.Slots (B).Activation /= ID.Per_Caller
                           then P.Slots (A).Domain /= P.Slots (B).Domain
                                or else P.Slots (A).Contract /= P.Slots (B).Contract)));
               elsif Has_Client (P.Slots (I), Caller_PID) then
                  Remove_Client (P.Slots (I), Caller_PID, Removed);
                  if Removed
                    and then P.Slots (I).Num_Clients = 0
                    and then P.Slots (I).State = Ready_Headless
                    and then P.Slots (I).Activation = ID.On_Demand
                  then
                     P.Slots (I).Idle_Since_Ms := Now_Ms;
                     P.Slots (I).Deadline_Ms   :=
                       Saturating_Add (Now_Ms, Unsigned_64 (P.Slots (I).Idle_Seconds) * 1_000);
                  end if;
                  Lemma_RAM_Sum_Change (Before, P.Slots, I);
                  Lemma_All_Domain_Counts_Preserved (Before, P.Slots, I);
                  pragma Assert
                    (for all A in Slot_Index =>
                       (for all B in Slot_Index =>
                          (if A /= B
                             and then Active (P.Slots (A))
                             and then Active (P.Slots (B))
                             and then P.Slots (A).Activation /= ID.Per_Caller
                             and then P.Slots (B).Activation /= ID.Per_Caller
                           then P.Slots (A).Domain /= P.Slots (B).Domain
                                or else P.Slots (A).Contract /= P.Slots (B).Contract)));
               end if;
            end;
         end if;
      end loop;
   end Disconnect_Client;

   procedure Note_Provider_Exit
     (P            : in out Pool;
      Provider_PID : Process_Word;
      Was_Tracked  : out Boolean;
      Had_Waiters  : out Boolean;
      Waiters      : out Client_Array;
      Waiter_Count : out Client_Count)
   is
   begin
      Was_Tracked  := False;
      Had_Waiters  := False;
      Waiters      := [others => No_Process];
      Waiter_Count := 0;

      for I in Slot_Index loop
         pragma Loop_Invariant (Well_Formed (P));
         if Active (P.Slots (I)) and then P.Slots (I).Provider_PID = Provider_PID then
            declare
               Before : constant Slot_Array := P.Slots with Ghost;
               Freed  : constant Natural := P.Slots (I).RAM_Ceiling_MB;
            begin
               if P.Slots (I).State = Spawning and then P.Slots (I).Num_Clients > 0 then
                  Had_Waiters  := True;
                  Waiters      := P.Slots (I).Clients;
                  Waiter_Count := P.Slots (I).Num_Clients;
               end if;
               P.Slots (I) := (others => <>);
               Lemma_RAM_Sum_Change (Before, P.Slots, I);
               P.Reserved_RAM_MB := P.Reserved_RAM_MB - Freed;
               Lemma_All_Domain_Counts_Nonincreasing (Before, P.Slots, I);
               Was_Tracked := True;
               return;
            end;
         end if;
      end loop;
   end Note_Provider_Exit;

   procedure Tick
     (P            : in out Pool;
      Now_Ms       : Unsigned_64;
      Action       : out Tick_Action;
      Slot_Idx     : out Natural;
      Provider_PID : out Process_Word)
   is
   begin
      Action       := Tick_None;
      Slot_Idx     := 0;
      Provider_PID := No_Process;

      for I in Slot_Index loop
         pragma Loop_Invariant (Well_Formed (P));
         if P.Slots (I).State = Spawning
           and then P.Slots (I).Deadline_Ms /= 0
           and then Now_Ms >= P.Slots (I).Deadline_Ms
         then
            declare
               Before : constant Slot_Array := P.Slots with Ghost;
            begin
               P.Slots (I).State       := Faulted;
               P.Slots (I).Deadline_Ms := 0;
               Action                  := Tick_Spawn_Timeout;
               Slot_Idx                := I;
               Provider_PID            := P.Slots (I).Provider_PID;
               Lemma_RAM_Sum_Change (Before, P.Slots, I);
               Lemma_All_Domain_Counts_Preserved (Before, P.Slots, I);
               return;
            end;
         elsif P.Slots (I).State = Ready_Headless
           and then P.Slots (I).Activation = ID.On_Demand
           and then P.Slots (I).Num_Clients = 0
           and then P.Slots (I).Deadline_Ms /= 0
           and then Now_Ms >= P.Slots (I).Deadline_Ms
         then
            declare
               Before : constant Slot_Array := P.Slots with Ghost;
            begin
               P.Slots (I).State       := Draining;
               P.Slots (I).Deadline_Ms := Saturating_Add (Now_Ms, Default_Drain_Grace_Ms);
               Action                  := Tick_Idle_Shutdown;
               Slot_Idx                := I;
               Provider_PID            := P.Slots (I).Provider_PID;
               Lemma_RAM_Sum_Change (Before, P.Slots, I);
               Lemma_All_Domain_Counts_Preserved (Before, P.Slots, I);
               return;
            end;
         elsif P.Slots (I).State = Draining
           and then P.Slots (I).Deadline_Ms /= 0
           and then Now_Ms >= P.Slots (I).Deadline_Ms
         then
            declare
               Before : constant Slot_Array := P.Slots with Ghost;
            begin
               P.Slots (I).State       := Faulted;
               P.Slots (I).Deadline_Ms := 0;
               Action                  := Tick_Force_Reap;
               Slot_Idx                := I;
               Provider_PID            := P.Slots (I).Provider_PID;
               Lemma_RAM_Sum_Change (Before, P.Slots, I);
               Lemma_All_Domain_Counts_Preserved (Before, P.Slots, I);
               return;
            end;
         end if;
      end loop;
   end Tick;

   function Next_Deadline (P : Pool) return Unsigned_64 is
      Best : Unsigned_64 := 0;
   begin
      for I in Slot_Index loop
         if P.Slots (I).State in Spawning | Ready_Headless | Draining
           and then P.Slots (I).Deadline_Ms /= 0
         then
            if Best = 0 or else P.Slots (I).Deadline_Ms < Best then
               Best := P.Slots (I).Deadline_Ms;
            end if;
         end if;
      end loop;
      return Best;
   end Next_Deadline;

end Activation_Table;
