------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure SPARK-proved saturating Natural coordinate and rectangle geometry
--  (UI-066.4). Every operation is total over all Natural values and proved
--  free of overflow/underflow at GNATprove level 2 so degenerate (0,0,0,0),
--  1x1, and arbitrarily narrow/short layout boxes can never raise
--  CONSTRAINT_ERROR.
------------------------------------------------------------------------------
pragma Ada_2022;

package UI_Rect_Geometry with Pure, SPARK_Mode is
   type Box is record
      X : Natural := 0;
      Y : Natural := 0;
      W : Natural := 0;
      H : Natural := 0;
   end record;

   Empty_Box : constant Box := (X => 0, Y => 0, W => 0, H => 0);

   function Is_Empty (B : Box) return Boolean is
     (B.W = 0 or else B.H = 0);

   function Saturating_Sub (A, B : Natural) return Natural is
     (if A > B then A - B else 0)
   with Inline,
        Post => Saturating_Sub'Result <= A
                and then (if A > B then Saturating_Sub'Result = A - B
                          else Saturating_Sub'Result = 0);

   function Saturating_Add (A, B : Natural) return Natural is
     (if B <= Natural'Last - A then A + B else Natural'Last)
   with Inline,
        Post => Saturating_Add'Result >= A
                and then Saturating_Add'Result >= B;

   function Right_Edge (B : Box) return Natural is
     (Saturating_Add (B.X, B.W))
   with Inline;

   function Bottom_Edge (B : Box) return Natural is
     (Saturating_Add (B.Y, B.H))
   with Inline;

   function Inset (B : Box; Left, Top, Right, Bottom : Natural) return Box
   with Post => Inset'Result.W <= B.W
                and then Inset'Result.H <= B.H
                and then (if Is_Empty (B) then Is_Empty (Inset'Result))
                and then (if not Is_Empty (Inset'Result) then
                            Inset'Result.X >= B.X
                            and then Inset'Result.Y >= B.Y
                            and then Right_Edge (Inset'Result) <= Right_Edge (B)
                            and then Bottom_Edge (Inset'Result) <= Bottom_Edge (B));

   function Inset (B : Box; All_Sides : Natural) return Box is
     (Inset (B, All_Sides, All_Sides, All_Sides, All_Sides))
   with Inline;

   function Shrink (B : Box; DW, DH : Natural) return Box
   with Post => Shrink'Result.X = B.X
                and then Shrink'Result.Y = B.Y
                and then Shrink'Result.W = Saturating_Sub (B.W, DW)
                and then Shrink'Result.H = Saturating_Sub (B.H, DH);

   --  Carve a horizontal strip from the top of B, shrinking B by Slice.H + Gap
   --  (saturating cleanly to an empty box).
   procedure Take_Top
     (B      : in out Box;
      Height : Natural;
      Slice  : out Box;
      Gap    : Natural := 0)
   with Post => Slice.W <= B'Old.W
                and then Slice.H <= B'Old.H
                and then B.W <= B'Old.W
                and then B.H <= B'Old.H
                and then (if Is_Empty (B'Old) then Is_Empty (Slice) and then Is_Empty (B));

   --  Carve a horizontal strip from the bottom of B.
   procedure Take_Bottom
     (B      : in out Box;
      Height : Natural;
      Slice  : out Box;
      Gap    : Natural := 0)
   with Post => Slice.W <= B'Old.W
                and then Slice.H <= B'Old.H
                and then B.W <= B'Old.W
                and then B.H <= B'Old.H
                and then (if Is_Empty (B'Old) then Is_Empty (Slice) and then Is_Empty (B));

   --  Carve a vertical strip from the left of B.
   procedure Take_Left
     (B     : in out Box;
      Width : Natural;
      Slice : out Box;
      Gap   : Natural := 0)
   with Post => Slice.W <= B'Old.W
                and then Slice.H <= B'Old.H
                and then B.W <= B'Old.W
                and then B.H <= B'Old.H
                and then (if Is_Empty (B'Old) then Is_Empty (Slice) and then Is_Empty (B));

   --  Carve a vertical strip from the right of B.
   procedure Take_Right
     (B     : in out Box;
      Width : Natural;
      Slice : out Box;
      Gap   : Natural := 0)
   with Post => Slice.W <= B'Old.W
                and then Slice.H <= B'Old.H
                and then B.W <= B'Old.W
                and then B.H <= B'Old.H
                and then (if Is_Empty (B'Old) then Is_Empty (Slice) and then Is_Empty (B));

   function Intersect (A, B : Box) return Box
   with Post => Intersect'Result.W <= A.W
                and then Intersect'Result.H <= A.H
                and then Intersect'Result.W <= B.W
                and then Intersect'Result.H <= B.H
                and then (if Is_Empty (A) or else Is_Empty (B) then Is_Empty (Intersect'Result))
                and then (if not Is_Empty (Intersect'Result) then
                            Intersect'Result.X >= A.X
                            and then Intersect'Result.X >= B.X
                            and then Intersect'Result.Y >= A.Y
                            and then Intersect'Result.Y >= B.Y
                            and then Right_Edge (Intersect'Result) <= Right_Edge (A)
                            and then Right_Edge (Intersect'Result) <= Right_Edge (B)
                            and then Bottom_Edge (Intersect'Result) <= Bottom_Edge (A)
                            and then Bottom_Edge (Intersect'Result) <= Bottom_Edge (B));

   --  Clamp Target into Bounds (alias of Intersect with explicit Bounds role).
   function Clamp_Rect (Target, Bounds : Box) return Box is
     (Intersect (Target, Bounds))
   with Inline;
end UI_Rect_Geometry;
