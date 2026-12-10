------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  O(|V_dirty| + |E_dirty|) reverse-adjacency DAG propagation scheduler.
--
--  @description
--  Generic, zero-heap-allocation incremental dependency scheduler designed to
--  scale cleanly to 10,000+ expression nodes:
--    - Explicit forward-edge pools (upstream -> downstream) built in O(1)/edge;
--    - Generation-stamped reachability & in-degree arrays (O(1) reset between
--      propagations — never scans inactive nodes);
--    - 2-phase reachable-cone BFS + Kahn topological worklist queue so diamond
--      DAGs (A -> B, A -> C, B+C -> D) always evaluate D once after both B and
--      C complete, in strictly O(|V_dirty| + |E_dirty|) time.
------------------------------------------------------------------------------
pragma Ada_2022;

generic
   Maximum_Nodes : Positive;
   Maximum_Edges : Positive;
package CCL.DAG_Scheduler with SPARK_Mode is
   subtype Node_Count is Natural range 0 .. Maximum_Nodes;
   subtype Node_Index is Positive range 1 .. Maximum_Nodes;
   subtype Edge_Count is Natural range 0 .. Maximum_Edges;
   subtype Edge_Index is Positive range 1 .. Maximum_Edges;

   type Node_List is array (Positive range <>) of Node_Index;

   type Graph is limited private;

   procedure Clear (G : in out Graph);

   --  Register a directed dependency edge: Downstream depends on Upstream.
   --  Returns False only if the edge pool is full.
   procedure Add_Dependency
     (G          : in out Graph;
      Upstream   : Node_Index;
      Downstream : Node_Index;
      Added      : out Boolean);

   --  Plan topological propagation from Roots (1 .. Root_Count) strictly over
   --  the reachable downstream cone. Roots themselves are NOT included in
   --  Order (callers evaluate roots first, then iterate Order (1 .. Count)).
   --  Guaranteed diamond-safe: every upstream node in the dirty cone appears
   --  before any downstream node that depends on it.
   procedure Plan_Downstream
     (G          : in out Graph;
      Roots      : Node_List;
      Root_Count : Node_Count;
      Order      : out Node_List;
      Count      : out Node_Count)
   with Pre => Roots'First = 1 and then Order'First = 1
     and then Root_Count <= Roots'Length
     and then Order'Length >= Maximum_Nodes;

   --  Query direct downstream dependents of Upstream in O(out-degree).
   procedure Direct_Dependents
     (G        : Graph;
      Upstream : Node_Index;
      Targets  : out Node_List;
      Count    : out Node_Count)
   with Pre => Targets'First = 1;

private
   type Head_Array is array (Node_Index) of Edge_Count;
   type Edge_Node_Array is array (Edge_Index) of Node_Index;
   type Edge_Next_Array is array (Edge_Index) of Edge_Count;
   type Stamp_Array is array (Node_Index) of Natural;
   type Degree_Array is array (Node_Index) of Natural;
   type Queue_Array is array (Node_Index) of Node_Index;

   type Graph is limited record
      Out_Head   : Head_Array := [others => 0];
      Out_Target : Edge_Node_Array := [others => 1];
      Out_Next   : Edge_Next_Array := [others => 0];
      Used_Edges : Edge_Count := 0;
      --  O(1)-resettable generation stamps for BFS & Kahn worklist.
      Gen        : Natural := 0;
      Reach_Gen  : Stamp_Array := [others => 0];
      Root_Gen   : Stamp_Array := [others => 0];
      In_Deg     : Degree_Array := [others => 0];
      Queue      : Queue_Array := [others => 1];
   end record;
end CCL.DAG_Scheduler;
