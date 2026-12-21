------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body Interface_Catalog with SPARK_Mode is

   procedure Register_Component
     (C      : in out Catalog;
      Comp   : Component_Entry;
      Status : out Register_Status)
   is
   begin
      if not ID.Valid_Interface_Name (Comp.Identity)
        or else not ID.Valid_Table (Comp.Decls)
      then
         Status := Invalid_Component;
         return;
      end if;
      for I in 1 .. C.Count loop
         pragma Loop_Invariant
           (for all K in 1 .. I - 1 => C.Items (K).Identity /= Comp.Identity);
         if C.Items (I).Identity = Comp.Identity then
            Status := Duplicate_Identity;
            return;
         end if;
      end loop;
      if C.Count = Max_Components then
         Status := Catalog_Full;
         return;
      end if;
      C.Count := C.Count + 1;
      C.Items (C.Count) := Comp;
      Status := Registered;
   end Register_Component;

   procedure Set_Default_Provider
     (C        : in out Catalog;
      Domain   : Domain_Word;
      Contract : ID.Interface_Name;
      Provider : Component_Index;
      Status   : out Default_Status)
   is
   begin
      if not ID.Valid_Interface_Name (Contract) then
         Status := Invalid_Contract;
         return;
      end if;
      if Provider > C.Count then
         Status := Unknown_Provider;
         return;
      end if;
      if not Offers_Contract (C.Items (Provider), Contract) then
         Status := Provider_Does_Not_Offer;
         return;
      end if;
      for D in 1 .. C.Default_Count loop
         pragma Loop_Invariant
           (for all K in 1 .. D - 1 =>
              C.Defaults (K).Domain /= Domain or else C.Defaults (K).Contract /= Contract);
         if C.Defaults (D).Domain = Domain
           and then C.Defaults (D).Contract = Contract
         then
            C.Defaults (D).Provider := Provider;
            Status := Set_OK;
            return;
         end if;
      end loop;
      if C.Default_Count = Max_Defaults then
         Status := Defaults_Full;
         return;
      end if;
      C.Default_Count := C.Default_Count + 1;
      C.Defaults (C.Default_Count) :=
        (Domain => Domain, Contract => Contract, Provider => Provider);
      Status := Set_OK;
   end Set_Default_Provider;

   function Find_Offer_Index
     (Comp : Component_Entry; Contract : ID.Interface_Name) return Natural
   with Post => (if Find_Offer_Index'Result = 0
                 then not Offers_Contract (Comp, Contract)
                 else Find_Offer_Index'Result in 1 .. Comp.Decls.Offer_Total
                      and then Comp.Decls.Offers (Find_Offer_Index'Result).Contract = Contract);

   function Find_Offer_Index
     (Comp : Component_Entry; Contract : ID.Interface_Name) return Natural
   is
   begin
      for I in 1 .. Comp.Decls.Offer_Total loop
         pragma Loop_Invariant
           (for all K in 1 .. I - 1 => Comp.Decls.Offers (K).Contract /= Contract);
         if Comp.Decls.Offers (I).Contract = Contract then
            return I;
         end if;
      end loop;
      return 0;
   end Find_Offer_Index;

   procedure Resolve_Provider
     (C         : Catalog;
      Domain    : Domain_Word;
      Contract  : ID.Interface_Name;
      Status    : out Resolve_Status;
      Provider  : out Natural;
      Offer_Idx : out Natural)
   is
      Matches     : Natural := 0;
      Last_Comp   : Natural := 0;
      Last_Offer  : Natural := 0;
   begin
      Provider  := 0;
      Offer_Idx := 0;

      --  1. Explicit per-Domain override takes priority.
      for D in 1 .. C.Default_Count loop
         if C.Defaults (D).Domain = Domain
           and then C.Defaults (D).Contract = Contract
         then
            declare
               P   : constant Component_Index := C.Defaults (D).Provider;
               Idx : constant Natural := Find_Offer_Index (C.Items (P), Contract);
            begin
               if Idx > 0 then
                  Status    := Resolved;
                  Provider  := P;
                  Offer_Idx := Idx;
                  return;
               end if;
            end;
         end if;
      end loop;

      --  2. Fallback to Default_Domain override if Domain /= Default_Domain.
      if Domain /= Default_Domain then
         for D in 1 .. C.Default_Count loop
            if C.Defaults (D).Domain = Default_Domain
              and then C.Defaults (D).Contract = Contract
            then
               declare
                  P   : constant Component_Index := C.Defaults (D).Provider;
                  Idx : constant Natural := Find_Offer_Index (C.Items (P), Contract);
               begin
                  if Idx > 0 then
                     Status    := Resolved;
                     Provider  := P;
                     Offer_Idx := Idx;
                     return;
                  end if;
               end;
            end if;
         end loop;
      end if;

      --  3. Deterministic sole-provider fallback; never silently choose among 2+.
      for I in 1 .. C.Count loop
         pragma Loop_Invariant (Matches <= 1);
         pragma Loop_Invariant
           (if Matches = 1 then
              Last_Comp in 1 .. I - 1
              and then Last_Offer in 1 .. C.Items (Last_Comp).Decls.Offer_Total
              and then C.Items (Last_Comp).Decls.Offers (Last_Offer).Contract = Contract);
         declare
            Idx : constant Natural := Find_Offer_Index (C.Items (I), Contract);
         begin
            if Idx > 0 then
               Matches := Matches + 1;
               if Matches = 1 then
                  Last_Comp  := I;
                  Last_Offer := Idx;
               else
                  Status := Ambiguous;
                  return;
               end if;
            end if;
         end;
      end loop;

      if Matches = 1 then
         Status    := Resolved;
         Provider  := Last_Comp;
         Offer_Idx := Last_Offer;
      else
         Status := Not_Available;
      end if;
   end Resolve_Provider;

   function Evaluate_Bind
     (Caller                  : Component_Entry;
      Provider                : Component_Entry;
      Offer_Idx               : ID.Offer_Index;
      Zone_Offline            : Boolean;
      Explicit_Proxy_Approved : Boolean) return Bind_Decision
   is
      Pur : constant ID.Purity_Class := Provider.Decls.Offers (Offer_Idx).Purity;
   begin
      case Pur is
         when ID.Pure_Worker | ID.Domain_Local =>
            return (Outcome            => Allowed,
                    Strip_Network      => False,
                    Authority_Expanded => False);
         when ID.Read_Only_Feed =>
            if Zone_Offline then
               return (Outcome            => Allowed,
                       Strip_Network      => True,
                       Authority_Expanded => False);
            else
               return (Outcome            => Allowed,
                       Strip_Network      => False,
                       Authority_Expanded => not Caller.Has_Network and then Provider.Has_Network);
            end if;
         when ID.Login_Helper =>
            if Zone_Offline then
               return (Outcome            => Denied_Offline_Zone,
                       Strip_Network      => False,
                       Authority_Expanded => False);
            elsif not Caller.Has_Network then
               return (Outcome            => Denied_Authority_Amplification,
                       Strip_Network      => False,
                       Authority_Expanded => True);
            else
               return (Outcome            => Allowed,
                       Strip_Network      => False,
                       Authority_Expanded => False);
            end if;
         when ID.Parameterized_Proxy =>
            if Zone_Offline then
               return (Outcome            => Denied_Offline_Zone,
                       Strip_Network      => False,
                       Authority_Expanded => False);
            elsif not Caller.Has_Network
              and then Provider.Has_Network
              and then not Explicit_Proxy_Approved
            then
               return (Outcome            => Denied_Authority_Amplification,
                       Strip_Network      => False,
                       Authority_Expanded => True);
            else
               return (Outcome            => Allowed,
                       Strip_Network      => False,
                       Authority_Expanded => not Caller.Has_Network and then Provider.Has_Network);
            end if;
      end case;
   end Evaluate_Bind;

   function Has_Edge
     (C      : Catalog;
      Domain : Domain_Word;
      U, V   : Component_Index) return Boolean
   is
      St    : Resolve_Status;
      Prov  : Natural;
      O_Idx : Natural;
   begin
      for N in 1 .. C.Items (U).Decls.Need_Total loop
         Resolve_Provider (C, Domain, C.Items (U).Decls.Needs (N).Contract, St, Prov, O_Idx);
         if St = Resolved and then O_Idx > 0 and then Prov = V then
            return True;
         end if;
      end loop;
      return False;
   end Has_Edge;

   function Max_Offer_RAM (Comp : Component_Entry) return Natural is
      Best : Natural := 0;
   begin
      for I in 1 .. Comp.Decls.Offer_Total loop
         if Comp.Decls.Offers (I).RAM_Ceiling_MB > Best then
            Best := Comp.Decls.Offers (I).RAM_Ceiling_MB;
         end if;
      end loop;
      return Best;
   end Max_Offer_RAM;

   procedure Validate_Graph
     (C             : Catalog;
      Domain        : Domain_Word;
      RAM_Budget_MB : Positive;
      Report        : out Graph_Report)
   is
      type Edge_Matrix is array (Component_Index, Component_Index) of Boolean;
      type Nat_Array   is array (Component_Index) of Natural;

      Adj      : Edge_Matrix := [others => [others => False]];
      Depth    : Nat_Array   := [others => 0];
      Chain_MB : Nat_Array   := [others => 0];
      Eager_MB : Natural     := 0;
      Changed  : Boolean;
   begin
      Report := (others => <>);

      --  Step 1: Verify provider resolution for every declared interface need,
      --  build adjacency matrix, and sum Eager RAM ceilings.
      for U in 1 .. C.Count loop
         pragma Loop_Invariant (Eager_MB <= RAM_Budget_MB);
         pragma Loop_Invariant
           (for all A in 1 .. U - 1 =>
              (for all B in 1 .. C.Count =>
                 Adj (A, B) = Has_Edge (C, Domain, A, B)));
         for Off in 1 .. C.Items (U).Decls.Offer_Total loop
            pragma Loop_Invariant (Eager_MB <= RAM_Budget_MB);
            if C.Items (U).Decls.Offers (Off).Activation = ID.Eager then
               declare
                  Add : constant Natural := C.Items (U).Decls.Offers (Off).RAM_Ceiling_MB;
               begin
                  if Add > RAM_Budget_MB - Eager_MB then
                     Report.Status         := RAM_Budget_Exceeded;
                     Report.Eager_RAM_MB   := RAM_Budget_MB + 1;
                     Report.Offending_Node := U;
                     return;
                  end if;
                  Eager_MB := Eager_MB + Add;
               end;
            end if;
         end loop;

         for N in 1 .. C.Items (U).Decls.Need_Total loop
            declare
               St    : Resolve_Status;
               Prov  : Natural;
               O_Idx : Natural;
            begin
               Resolve_Provider
                 (C, Domain, C.Items (U).Decls.Needs (N).Contract, St, Prov, O_Idx);
               if St = Ambiguous then
                  Report.Status         := Ambiguous_Provider;
                  Report.Offending_Node := U;
                  return;
               elsif St = Not_Available and then not C.Items (U).Decls.Needs (N).Optional then
                  Report.Status         := Missing_Required_Provider;
                  Report.Offending_Node := U;
                  return;
               elsif St = Resolved and then O_Idx > 0 then
                  Adj (U, Prov) := True;
               end if;
            end;
         end loop;

         for V in 1 .. C.Count loop
            pragma Loop_Invariant
              (for all K in 1 .. V - 1 => Adj (U, K) = Has_Edge (C, Domain, U, K));
            Adj (U, V) := Has_Edge (C, Domain, U, V);
         end loop;
      end loop;

      Report.Eager_RAM_MB := Eager_MB;

      --  Step 2: Iterative longest-path relaxation. If any rank exceeds
      --  Max_Activation_Depth (or still changes after Max_Activation_Depth + 1
      --  passes), either a cycle or an over-deep chain exists.
      for Pass in 1 .. Max_Activation_Depth + 1 loop
         Changed := False;
         for U in 1 .. C.Count loop
            for V in 1 .. C.Count loop
               if Adj (U, V) then
                  if U = V then
                     Report.Status         := Cycle_Detected;
                     Report.Offending_Node := U;
                     return;
                  end if;
                  if Depth (V) < Max_Activation_Depth + 2
                    and then Depth (U) <= Depth (V)
                  then
                     Depth (U) := Depth (V) + 1;
                     Changed := True;
                  end if;
               end if;
            end loop;
         end loop;
         exit when not Changed;
      end loop;

      --  Step 3: Check whether a cycle remains (any edge U -> V with Depth(U) <= Depth(V))
      --  or whether any depth exceeded Max_Activation_Depth.
      for U in 1 .. C.Count loop
         pragma Loop_Invariant
           (for all A in 1 .. U - 1 =>
              (for all B in 1 .. C.Count =>
                 (if Adj (A, B) then Depth (A) > Depth (B))));
         for V in 1 .. C.Count loop
            pragma Loop_Invariant
              (for all B in 1 .. V - 1 =>
                 (if Adj (U, B) then Depth (U) > Depth (B)));
            if Adj (U, V) and then Depth (U) <= Depth (V) then
               Report.Status         := Cycle_Detected;
               Report.Offending_Node := U;
               return;
            end if;
         end loop;
      end loop;

      --  Distinguish a cycle of length > Max_Activation_Depth from a genuine
      --  acyclic chain of depth > Max_Activation_Depth by running up to
      --  Max_Components relaxation steps before reporting Depth_Exceeded vs Cycle_Detected.
      for U in 1 .. C.Count loop
         pragma Loop_Invariant (for all A in 1 .. U - 1 => Depth (A) <= Max_Activation_Depth);
         if Depth (U) > Max_Activation_Depth then
            declare
               Check_Depth : Nat_Array := Depth;
               Still_Moved : Boolean;
            begin
               for Extra in 1 .. Max_Components loop
                  Still_Moved := False;
                  for A in 1 .. C.Count loop
                     for B in 1 .. C.Count loop
                        if Adj (A, B)
                          and then Check_Depth (B) <= Max_Components + Max_Activation_Depth + 2
                          and then Check_Depth (A) <= Check_Depth (B)
                        then
                           Check_Depth (A) := Check_Depth (B) + 1;
                           Still_Moved := True;
                        end if;
                     end loop;
                  end loop;
                  exit when not Still_Moved;
               end loop;
               if Still_Moved then
                  Report.Status := Cycle_Detected;
               else
                  Report.Status := Depth_Exceeded;
               end if;
               Report.Offending_Node := U;
               return;
            end;
         end if;
      end loop;

      --  All nodes now have Depth (U) in 0 .. Max_Activation_Depth and
      --  for every edge (U, V), Depth (U) > Depth (V).
      for U in 1 .. C.Count loop
         pragma Loop_Invariant (Report.Max_Depth <= Max_Activation_Depth);
         pragma Loop_Invariant (for all A in 1 .. U - 1 => Report.Ranks (A) = Depth (A));
         Report.Ranks (U) := Depth (U);
         if Depth (U) > Report.Max_Depth then
            Report.Max_Depth := Depth (U);
         end if;
      end loop;

      --  Step 4: Compute worst-case cumulative RAM along any activation chain
      --  (by ascending rank, guaranteed DAG).
      for U in 1 .. C.Count loop
         Chain_MB (U) := Max_Offer_RAM (C.Items (U));
      end loop;

      for Pass in 1 .. Max_Activation_Depth loop
         for U in 1 .. C.Count loop
            for V in 1 .. C.Count loop
               if Adj (U, V) then
                  declare
                     Self_MB : constant Natural := Max_Offer_RAM (C.Items (U));
                     Sub_MB  : constant Natural := Chain_MB (V);
                  begin
                     if Sub_MB > Max_RAM_Budget_MB
                       or else Self_MB > Max_RAM_Budget_MB - Sub_MB
                     then
                        Report.Status             := RAM_Budget_Exceeded;
                        Report.Worst_Chain_RAM_MB := RAM_Budget_MB + 1;
                        Report.Offending_Node     := U;
                        return;
                     end if;
                     if Self_MB + Sub_MB > Chain_MB (U) then
                        Chain_MB (U) := Self_MB + Sub_MB;
                     end if;
                  end;
               end if;
            end loop;
         end loop;
      end loop;

      for U in 1 .. C.Count loop
         pragma Loop_Invariant (Report.Worst_Chain_RAM_MB <= RAM_Budget_MB);
         if Chain_MB (U) > RAM_Budget_MB then
            Report.Status             := RAM_Budget_Exceeded;
            Report.Worst_Chain_RAM_MB := Chain_MB (U);
            Report.Offending_Node     := U;
            return;
         end if;
         if Chain_MB (U) > Report.Worst_Chain_RAM_MB then
            Report.Worst_Chain_RAM_MB := Chain_MB (U);
         end if;
      end loop;

      Report.Status := Graph_Valid;
   end Validate_Graph;

end Interface_Catalog;
