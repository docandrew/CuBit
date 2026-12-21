------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  SPARK-proved static interface catalog, per-Trust-Domain default provider
--  resolver, acyclic activation DAG & RAM-budget validator, and 4-tier
--  transitive-authority policy (COMP-001.1, docs/on-demand-components.md).
--
--  @description
--  Pure policy core (no I/O, no heap allocation, fixed bounded tables):
--    * Every registered component has a Valid_Table of interface offers and
--      interface needs and a Has_Network summary bit.
--    * Default provider bindings map (Domain, Contract) -> Component_Index,
--      with deterministic resolution (explicit per-domain default, else sole
--      provider, else Ambiguous or Not_Available).
--    * Validate_Graph checks a domain's induced activation graph for:
--        1. Missing required providers (optional needs degrade gracefully).
--        2. Ambiguous multi-provider interfaces with no explicit default.
--        3. Cycles (proved acyclic via strict topological rank decrease:
--           every resolved edge u -> v has Ranks (u) > Ranks (v)).
--        4. Maximum transitive activation depth <= Max_Activation_Depth (4).
--        5. Cumulative RAM budget <= RAM_Budget_MB.
--    * Evaluate_Bind proves that no non-networked caller can silently bind a
--      networked Parameterized_Proxy without explicit approval, that
--      Read_Only_Feed runs with Strip_Network = True in Offline/Vault zones,
--      and that Pure_Worker / Domain_Local never expand external authority.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Interface_Declarations;

package Interface_Catalog with Pure, SPARK_Mode is
   package ID renames CuBit.Interface_Declarations;
   use type ID.Interface_Name;
   use type ID.Activation_Kind;
   use type ID.Purity_Class;

   subtype Domain_Word is Unsigned_64;
   Default_Domain : constant Domain_Word := 0;

   Max_Components       : constant := 64;
   Max_Defaults         : constant := 64;
   Max_Activation_Depth : constant := 4;
   Max_RAM_Budget_MB    : constant := 65_536;

   subtype Component_Count is Natural range 0 .. Max_Components;
   subtype Component_Index is Positive range 1 .. Max_Components;

   subtype Default_Count_Type is Natural range 0 .. Max_Defaults;
   subtype Default_Index      is Positive range 1 .. Max_Defaults;

   type Component_Entry is record
      Identity    : ID.Interface_Name;
      Has_Network : Boolean := False;
      Decls       : ID.Table;
   end record;

   type Component_Array is array (Component_Index) of Component_Entry;

   type Default_Binding is record
      Domain   : Domain_Word := Default_Domain;
      Contract : ID.Interface_Name;
      Provider : Component_Index := 1;
   end record;

   type Default_Array is array (Default_Index) of Default_Binding;

   type Catalog is record
      Count         : Component_Count    := 0;
      Items         : Component_Array    := [others => (others => <>)];
      Default_Count : Default_Count_Type := 0;
      Defaults      : Default_Array      := [others => (others => <>)];
   end record;

   function Offers_Contract
     (Comp : Component_Entry; Contract : ID.Interface_Name) return Boolean
   is
     (for some I in 1 .. Comp.Decls.Offer_Total =>
        Comp.Decls.Offers (I).Contract = Contract);

   function Well_Formed (C : Catalog) return Boolean is
     ((for all I in 1 .. C.Count =>
         ID.Valid_Interface_Name (C.Items (I).Identity)
         and then ID.Valid_Table (C.Items (I).Decls))
      and then (for all I in 1 .. C.Count =>
                  (for all J in 1 .. C.Count =>
                     (if I /= J then C.Items (I).Identity /= C.Items (J).Identity)))
      and then (for all D in 1 .. C.Default_Count =>
                  ID.Valid_Interface_Name (C.Defaults (D).Contract)
                  and then C.Defaults (D).Provider <= C.Count
                  and then Offers_Contract
                    (C.Items (C.Defaults (D).Provider), C.Defaults (D).Contract))
      and then (for all I in 1 .. C.Default_Count =>
                  (for all J in 1 .. C.Default_Count =>
                     (if I /= J then
                        C.Defaults (I).Domain /= C.Defaults (J).Domain
                        or else C.Defaults (I).Contract /= C.Defaults (J).Contract))));

   type Register_Status is
     (Registered, Catalog_Full, Invalid_Component, Duplicate_Identity);

   procedure Register_Component
     (C      : in out Catalog;
      Comp   : Component_Entry;
      Status : out Register_Status)
   with Pre  => Well_Formed (C),
        Post => Well_Formed (C)
                and then (if Status = Registered then C.Count = C'Old.Count + 1
                          else C.Count = C'Old.Count);

   type Default_Status is
     (Set_OK, Defaults_Full, Unknown_Provider, Provider_Does_Not_Offer, Invalid_Contract);

   procedure Set_Default_Provider
     (C        : in out Catalog;
      Domain   : Domain_Word;
      Contract : ID.Interface_Name;
      Provider : Component_Index;
      Status   : out Default_Status)
   with Pre  => Well_Formed (C),
        Post => Well_Formed (C);

   type Resolve_Status is (Resolved, Not_Available, Ambiguous);

   procedure Resolve_Provider
     (C         : Catalog;
      Domain    : Domain_Word;
      Contract  : ID.Interface_Name;
      Status    : out Resolve_Status;
      Provider  : out Natural;
      Offer_Idx : out Natural)
   with Pre  => Well_Formed (C) and then ID.Valid_Interface_Name (Contract),
        Post => (if Status = Resolved then
                   Provider in 1 .. C.Count
                   and then Offer_Idx in 1 .. C.Items (Provider).Decls.Offer_Total
                   and then C.Items (Provider).Decls.Offers (Offer_Idx).Contract = Contract
                 else Provider = 0 and then Offer_Idx = 0);

   type Bind_Outcome is
     (Allowed,
      Denied_Offline_Zone,
      Denied_Authority_Amplification);

   type Bind_Decision is record
      Outcome            : Bind_Outcome := Denied_Authority_Amplification;
      Strip_Network      : Boolean      := False;
      Authority_Expanded : Boolean      := False;
   end record;

   function Evaluate_Bind
     (Caller                  : Component_Entry;
      Provider                : Component_Entry;
      Offer_Idx               : ID.Offer_Index;
      Zone_Offline            : Boolean;
      Explicit_Proxy_Approved : Boolean) return Bind_Decision
   with Pre  => Offer_Idx <= Provider.Decls.Offer_Total,
        Post =>
          (declare
             Pur : constant ID.Purity_Class := Provider.Decls.Offers (Offer_Idx).Purity;
             D   : constant Bind_Decision   := Evaluate_Bind'Result;
           begin
             (if Pur in ID.Pure_Worker | ID.Domain_Local then
                D.Outcome = Allowed and then not D.Authority_Expanded and then not D.Strip_Network)
             and then
             (if Pur = ID.Read_Only_Feed and then Zone_Offline then
                D.Outcome = Allowed and then D.Strip_Network and then not D.Authority_Expanded)
             and then
             (if Pur = ID.Parameterized_Proxy and then Zone_Offline then
                D.Outcome = Denied_Offline_Zone)
             and then
             (if Pur = ID.Login_Helper and then Zone_Offline then
                D.Outcome = Denied_Offline_Zone)
             and then
             (if Pur = ID.Login_Helper and then not Zone_Offline and then not Caller.Has_Network then
                D.Outcome = Denied_Authority_Amplification)
             and then
             (if Pur = ID.Login_Helper and then not Zone_Offline and then Caller.Has_Network then
                D.Outcome = Allowed and then not D.Authority_Expanded and then not D.Strip_Network)
             and then
             (if Pur = ID.Parameterized_Proxy
                and then not Caller.Has_Network
                and then Provider.Has_Network
                and then not Explicit_Proxy_Approved
              then D.Outcome /= Allowed));

   type Graph_Status is
     (Graph_Valid,
      Missing_Required_Provider,
      Ambiguous_Provider,
      Cycle_Detected,
      Depth_Exceeded,
      RAM_Budget_Exceeded);

   subtype Rank_Value is Natural range 0 .. Max_Activation_Depth;
   type Rank_Array is array (Component_Index) of Rank_Value;

   type Graph_Report is record
      Status             : Graph_Status := Graph_Valid;
      Max_Depth          : Natural      := 0;
      Eager_RAM_MB       : Natural      := 0;
      Worst_Chain_RAM_MB : Natural      := 0;
      Offending_Node     : Natural      := 0;
      Ranks              : Rank_Array   := [others => 0];
   end record;

   --  Returns True iff every resolved edge (U -> V) in Domain satisfies
   --  Ranks (U) > Ranks (V), which mathematically implies the activation
   --  graph is a strict DAG with longest path <= Max_Activation_Depth.
   function Has_Edge
     (C      : Catalog;
      Domain : Domain_Word;
      U, V   : Component_Index) return Boolean
   with Pre => Well_Formed (C) and then U <= C.Count and then V <= C.Count;

   procedure Validate_Graph
     (C             : Catalog;
      Domain        : Domain_Word;
      RAM_Budget_MB : Positive;
      Report        : out Graph_Report)
   with Pre  => Well_Formed (C) and then RAM_Budget_MB <= Max_RAM_Budget_MB,
        Post => (if Report.Status = Graph_Valid then
                   Report.Max_Depth <= Max_Activation_Depth
                   and then Report.Eager_RAM_MB <= RAM_Budget_MB
                   and then Report.Worst_Chain_RAM_MB <= RAM_Budget_MB
                   and then (for all U in 1 .. C.Count =>
                               (for all V in 1 .. C.Count =>
                                  (if Has_Edge (C, Domain, U, V)
                                   then Report.Ranks (U) > Report.Ranks (V)))));

end Interface_Catalog;
