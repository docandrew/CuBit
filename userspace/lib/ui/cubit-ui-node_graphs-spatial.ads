------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  O(1 + k_visible) 2D uniform spatial hash grid for large CuBit Node Graphs.
--
--  @description
--  Zero-heap-allocation spatial index supporting 10,000+ nodes:
--    - Maps world-space node AABBs onto 256x256 world-unit hash buckets;
--    - O(1) incremental Insert / Move / Remove via recycled pool entries;
--    - Generation-stamped Query_Rect returns only nodes overlapping a
--      viewport or damage rectangle in O(cells_covered + k_visible) time.
------------------------------------------------------------------------------
pragma Ada_2022;

generic
   Maximum_Nodes : Positive;
   Bucket_Count  : Positive := 1024;
   Cell_Size     : Positive := 256;
   Maximum_Links : Positive := Maximum_Nodes * 6;
package CuBit.UI.Node_Graphs.Spatial is
   subtype Node_Count is Natural range 0 .. Maximum_Nodes;
   subtype Node_Index is Positive range 1 .. Maximum_Nodes;
   type Node_List is array (Positive range <>) of Node_Index;

   type Grid is limited private;

   procedure Clear (G : in out Grid);

   --  Insert or move Node to world AABB [Min_X .. Max_X] x [Min_Y .. Max_Y].
   procedure Upsert
     (G                    : in out Grid;
      Node                 : Node_Index;
      Min_X, Min_Y         : Integer;
      Max_X, Max_Y         : Integer);

   procedure Remove (G : in out Grid; Node : Node_Index);

   --  Return all unique nodes whose AABB intersects [Min_X .. Max_X] x [Min_Y .. Max_Y].
   procedure Query_Rect
     (G            : in out Grid;
      Min_X, Min_Y : Integer;
      Max_X, Max_Y : Integer;
      Hits         : out Node_List;
      Count        : out Node_Count)
   with Pre => Hits'First = 1;

private
   subtype Bucket_Index is Natural range 0 .. Bucket_Count - 1;
   subtype Link_Count is Natural range 0 .. Maximum_Links;
   subtype Link_Index is Positive range 1 .. Maximum_Links;

   type Box is record
      Active       : Boolean := False;
      Min_X, Min_Y : Integer := 0;
      Max_X, Max_Y : Integer := 0;
      CX0, CY0     : Integer := 0;
      CX1, CY1     : Integer := 0;
   end record;

   type Box_Array is array (Node_Index) of Box;
   type Bucket_Array is array (Bucket_Index) of Link_Count;
   type Link_Node_Array is array (Link_Index) of Node_Index;
   type Link_Next_Array is array (Link_Index) of Link_Count;
   type Stamp_Array is array (Node_Index) of Natural;

   type Grid is limited record
      Nodes     : Box_Array;
      Buckets   : Bucket_Array := [others => 0];
      Link_Node : Link_Node_Array := [others => 1];
      Link_Next : Link_Next_Array := [others => 0];
      Used      : Link_Count := 0;
      Free_Head : Link_Count := 0;
      Query_Gen : Natural := 0;
      Seen_Gen  : Stamp_Array := [others => 0];
   end record;
end CuBit.UI.Node_Graphs.Spatial;
