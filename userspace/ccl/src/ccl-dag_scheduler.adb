------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  CCL.DAG_Scheduler - O(|V_dirty| + |E_dirty|) topological worklist
------------------------------------------------------------------------------
pragma Ada_2022;

package body CCL.DAG_Scheduler with SPARK_Mode is

   procedure Clear (G : in out Graph) is
   begin
      G.Out_Head := [others => 0];
      G.Used_Edges := 0;
   end Clear;

   procedure Add_Dependency
     (G          : in out Graph;
      Upstream   : Node_Index;
      Downstream : Node_Index;
      Added      : out Boolean)
   is
      E : Edge_Count;
   begin
      Added := False;
      if Upstream = Downstream or else G.Used_Edges >= Maximum_Edges then
         return;
      end if;
      --  Avoid duplicate parallel edges for the same (Upstream, Downstream) pair.
      E := G.Out_Head (Upstream);
      while E /= 0 loop
         if G.Out_Target (E) = Downstream then
            Added := True;
            return;
         end if;
         E := G.Out_Next (E);
      end loop;
      G.Used_Edges := G.Used_Edges + 1;
      G.Out_Target (G.Used_Edges) := Downstream;
      G.Out_Next (G.Used_Edges) := G.Out_Head (Upstream);
      G.Out_Head (Upstream) := G.Used_Edges;
      Added := True;
   end Add_Dependency;

   procedure Direct_Dependents
     (G        : Graph;
      Upstream : Node_Index;
      Targets  : out Node_List;
      Count    : out Node_Count)
   is
      E : Edge_Count := G.Out_Head (Upstream);
   begin
      Targets := [others => 1];
      Count := 0;
      while E /= 0 and then Count < Targets'Length loop
         Count := Count + 1;
         Targets (Count) := G.Out_Target (E);
         E := G.Out_Next (E);
      end loop;
   end Direct_Dependents;

   procedure Plan_Downstream
     (G          : in out Graph;
      Roots      : Node_List;
      Root_Count : Node_Count;
      Order      : out Node_List;
      Count      : out Node_Count)
   is
      Q_Head : Natural := 1;
      Q_Tail : Natural := 0;
      Cur_Gen : Natural;
   begin
      Order := [others => 1];
      Count := 0;
      if Root_Count = 0 then
         return;
      end if;

      --  Advance generation stamp in O(1) (only clear arrays on Natural wrap).
      if G.Gen = Natural'Last then
         G.Reach_Gen := [others => 0];
         G.Root_Gen := [others => 0];
         G.Gen := 1;
      else
         G.Gen := G.Gen + 1;
      end if;
      Cur_Gen := G.Gen;

      --  Seed BFS queue with unique dirty roots.
      for R in 1 .. Root_Count loop
         declare
            N : constant Node_Index := Roots (R);
         begin
            if G.Root_Gen (N) /= Cur_Gen then
               G.Root_Gen (N) := Cur_Gen;
               G.Reach_Gen (N) := Cur_Gen;
               G.In_Deg (N) := 0;
               if Q_Tail < Maximum_Nodes then
                  Q_Tail := Q_Tail + 1;
                  G.Queue (Q_Tail) := N;
               end if;
            end if;
         end;
      end loop;

      --  Phase 1: BFS strictly across the reachable dirty cone, counting
      --  in-degrees within the cone (ignoring edges from untouched nodes!).
      while Q_Head <= Q_Tail loop
         declare
            U : constant Node_Index := G.Queue (Q_Head);
            E : Edge_Count := G.Out_Head (U);
         begin
            Q_Head := Q_Head + 1;
            while E /= 0 loop
               declare
                  V : constant Node_Index := G.Out_Target (E);
               begin
                  if G.Reach_Gen (V) /= Cur_Gen then
                     G.Reach_Gen (V) := Cur_Gen;
                     G.In_Deg (V) := 1;
                     if Q_Tail < Maximum_Nodes then
                        Q_Tail := Q_Tail + 1;
                        G.Queue (Q_Tail) := V;
                     end if;
                  else
                     G.In_Deg (V) := G.In_Deg (V) + 1;
                  end if;
               end;
               E := G.Out_Next (E);
            end loop;
         end;
      end loop;

      --  Phase 2: Kahn topological queue seeded with all roots whose cone
      --  in-degree is 0 (if root B also depends on root A, B waits for A!).
      Q_Head := 1;
      Q_Tail := 0;
      for R in 1 .. Root_Count loop
         declare
            N : constant Node_Index := Roots (R);
         begin
            if G.In_Deg (N) = 0 and then Q_Tail < Maximum_Nodes then
               --  Prevent double-enqueue if Roots had duplicates.
               G.In_Deg (N) := Natural'Last;
               Q_Tail := Q_Tail + 1;
               G.Queue (Q_Tail) := N;
            end if;
         end;
      end loop;

      while Q_Head <= Q_Tail loop
         declare
            U : constant Node_Index := G.Queue (Q_Head);
            E : Edge_Count := G.Out_Head (U);
         begin
            Q_Head := Q_Head + 1;
            if G.Root_Gen (U) /= Cur_Gen and then Count < Order'Length then
               Count := Count + 1;
               Order (Count) := U;
            end if;
            while E /= 0 loop
               declare
                  V : constant Node_Index := G.Out_Target (E);
               begin
                  if G.Reach_Gen (V) = Cur_Gen and then G.In_Deg (V) > 0
                    and then G.In_Deg (V) /= Natural'Last
                  then
                     G.In_Deg (V) := G.In_Deg (V) - 1;
                     if G.In_Deg (V) = 0 and then Q_Tail < Maximum_Nodes then
                        G.In_Deg (V) := Natural'Last;
                        Q_Tail := Q_Tail + 1;
                        G.Queue (Q_Tail) := V;
                     end if;
                  end if;
               end;
               E := G.Out_Next (E);
            end loop;
         end;
      end loop;
   end Plan_Downstream;

end CCL.DAG_Scheduler;
