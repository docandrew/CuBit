------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  CuBit.UI.Node_Graphs.Spatial - 2D uniform hash grid implementation
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package body CuBit.UI.Node_Graphs.Spatial is

   function Cell_Coord (World : Integer) return Integer is
      S : constant Integer := Integer (Cell_Size);
   begin
      return (if World >= 0 then World / S else -((-World + S - 1) / S));
   end Cell_Coord;

   function Hash_Cell (CX, CY : Integer) return Bucket_Index is
      UX : constant Unsigned_32 := Unsigned_32'Mod (CX);
      UY : constant Unsigned_32 := Unsigned_32'Mod (CY);
      H  : constant Unsigned_32 := (UX * 73_856_093) xor (UY * 19_349_663);
   begin
      return Bucket_Index (H mod Unsigned_32 (Bucket_Count));
   end Hash_Cell;

   procedure Alloc_Link (G : in out Grid; L : out Link_Count) is
   begin
      if G.Free_Head /= 0 then
         L := G.Free_Head;
         G.Free_Head := G.Link_Next (L);
      elsif G.Used < Maximum_Links then
         G.Used := G.Used + 1;
         L := G.Used;
      else
         L := 0;
      end if;
   end Alloc_Link;

   procedure Free_Link (G : in out Grid; L : Link_Index) is
   begin
      G.Link_Next (L) := G.Free_Head;
      G.Free_Head := L;
   end Free_Link;

   procedure Unlink_From_Bucket (G : in out Grid; B : Bucket_Index; Node : Node_Index) is
      Prev : Link_Count := 0;
      Cur  : Link_Count := G.Buckets (B);
   begin
      while Cur /= 0 loop
         if G.Link_Node (Cur) = Node then
            declare
               Next_L : constant Link_Count := G.Link_Next (Cur);
            begin
               if Prev = 0 then
                  G.Buckets (B) := Next_L;
               else
                  G.Link_Next (Prev) := Next_L;
               end if;
               Free_Link (G, Cur);
               return;
            end;
         end if;
         Prev := Cur;
         Cur := G.Link_Next (Cur);
      end loop;
   end Unlink_From_Bucket;

   procedure Clear (G : in out Grid) is
   begin
      G.Nodes := [others => <>];
      G.Buckets := [others => 0];
      G.Used := 0;
      G.Free_Head := 0;
   end Clear;

   procedure Remove (G : in out Grid; Node : Node_Index) is
      B : Box renames G.Nodes (Node);
   begin
      if not B.Active then
         return;
      end if;
      for CY in B.CY0 .. B.CY1 loop
         for CX in B.CX0 .. B.CX1 loop
            Unlink_From_Bucket (G, Hash_Cell (CX, CY), Node);
         end loop;
      end loop;
      B.Active := False;
   end Remove;

   procedure Upsert
     (G                    : in out Grid;
      Node                 : Node_Index;
      Min_X, Min_Y         : Integer;
      Max_X, Max_Y         : Integer)
   is
      NX0 : constant Integer := Cell_Coord (Min_X);
      NY0 : constant Integer := Cell_Coord (Min_Y);
      NX1 : constant Integer := Integer'Min (NX0 + 16, Cell_Coord (Max_X));
      NY1 : constant Integer := Integer'Min (NY0 + 16, Cell_Coord (Max_Y));
      B   : Box renames G.Nodes (Node);
   begin
      if B.Active and then B.CX0 = NX0 and then B.CY0 = NY0
        and then B.CX1 = NX1 and then B.CY1 = NY1
      then
         --  Fast path: node stayed inside the same grid cells, just update AABB!
         B.Min_X := Min_X;
         B.Min_Y := Min_Y;
         B.Max_X := Max_X;
         B.Max_Y := Max_Y;
         return;
      end if;
      if B.Active then
         Remove (G, Node);
      end if;
      B := (Active => True,
            Min_X  => Min_X, Min_Y => Min_Y,
            Max_X  => Max_X, Max_Y => Max_Y,
            CX0    => NX0,   CY0   => NY0,
            CX1    => NX1,   CY1   => NY1);
      for CY in NY0 .. NY1 loop
         for CX in NX0 .. NX1 loop
            declare
               L : Link_Count;
               BI : constant Bucket_Index := Hash_Cell (CX, CY);
            begin
               Alloc_Link (G, L);
               if L /= 0 then
                  G.Link_Node (L) := Node;
                  G.Link_Next (L) := G.Buckets (BI);
                  G.Buckets (BI) := L;
               end if;
            end;
         end loop;
      end loop;
   end Upsert;

   procedure Query_Rect
     (G            : in out Grid;
      Min_X, Min_Y : Integer;
      Max_X, Max_Y : Integer;
      Hits         : out Node_List;
      Count        : out Node_Count)
   is
      CX0 : constant Integer := Cell_Coord (Min_X);
      CY0 : constant Integer := Cell_Coord (Min_Y);
      CX1 : constant Integer := Cell_Coord (Max_X);
      CY1 : constant Integer := Cell_Coord (Max_Y);
      Gen : Natural;
   begin
      Hits := [others => 1];
      Count := 0;
      if Min_X > Max_X or else Min_Y > Max_Y then
         return;
      end if;
      if G.Query_Gen = Natural'Last then
         G.Seen_Gen := [others => 0];
         G.Query_Gen := 1;
      else
         G.Query_Gen := G.Query_Gen + 1;
      end if;
      Gen := G.Query_Gen;

      for CY in CY0 .. CY1 loop
         for CX in CX0 .. CX1 loop
            declare
               Cur : Link_Count := G.Buckets (Hash_Cell (CX, CY));
            begin
               while Cur /= 0 loop
                  declare
                     N : constant Node_Index := G.Link_Node (Cur);
                  begin
                     if G.Seen_Gen (N) /= Gen then
                        G.Seen_Gen (N) := Gen;
                        if G.Nodes (N).Active
                          and then G.Nodes (N).Max_X >= Min_X
                          and then G.Nodes (N).Min_X <= Max_X
                          and then G.Nodes (N).Max_Y >= Min_Y
                          and then G.Nodes (N).Min_Y <= Max_Y
                        then
                           if Count < Hits'Length then
                              Count := Count + 1;
                              Hits (Count) := N;
                           end if;
                        end if;
                     end if;
                  end;
                  Cur := G.Link_Next (Cur);
               end loop;
            end;
         end loop;
      end loop;
   end Query_Rect;

end CuBit.UI.Node_Graphs.Spatial;
