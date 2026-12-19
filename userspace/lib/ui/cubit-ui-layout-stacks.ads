------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Pure SPARK declarative layout primitives (UI-064.2): VStack, HStack,
--  Form_Row, Button_Bar, and overflow-safe auto-sizing Modal_Bounds.
------------------------------------------------------------------------------
pragma Ada_2022;

package CuBit.UI.Layout.Stacks with
   SPARK_Mode => On
is
   --  Bounded coordinate ceiling keeping every sum overflow-free in Natural.
   Max_Coord : constant Natural := 1_000_000;
   subtype Layout_Coord is Natural range 0 .. Max_Coord;

   type Box is record
      X : Layout_Coord := 0;
      Y : Layout_Coord := 0;
      W : Layout_Coord := 0;
      H : Layout_Coord := 0;
   end record;

   function To_Box (R : Rect) return Box is
     ((X => Natural'Min (R.x, Max_Coord),
       Y => Natural'Min (R.y, Max_Coord),
       W => Natural'Min (R.w, Max_Coord),
       H => Natural'Min (R.h, Max_Coord)));

   function To_Rect (B : Box) return Rect is
     ((x => B.X, y => B.Y, w => B.W, h => B.H));

   function Inset (B : Box; Pad_X, Pad_Y : Layout_Coord) return Box
   with
      Pre  => B.X <= Max_Coord - B.W and then B.Y <= Max_Coord - B.H,
      Post => Inset'Result.X >= B.X
              and then Inset'Result.Y >= B.Y
              and then Inset'Result.W <= B.W
              and then Inset'Result.H <= B.H
              and then Inset'Result.X + Inset'Result.W <= B.X + B.W
              and then Inset'Result.Y + Inset'Result.H <= B.Y + B.H;

   --  Vertical stack cursor: allocates rows top-to-bottom with automatic gap.
   type VStack is record
      Origin_X : Layout_Coord := 0;
      Cursor_Y : Layout_Coord := 0;
      Width    : Layout_Coord := 0;
      Bottom_Y : Layout_Coord := 0;
      Gap      : Layout_Coord := 0;
      Count    : Natural      := 0;
   end record;

   function Valid_VStack (S : VStack) return Boolean is
     (S.Cursor_Y <= S.Bottom_Y
      and then S.Origin_X <= Max_Coord - S.Width);

   function Make_VStack (Bounds : Box; Gap : Layout_Coord := 6) return VStack
   with
      Pre  => Bounds.X <= Max_Coord - Bounds.W
              and then Bounds.Y <= Max_Coord - Bounds.H,
      Post => Valid_VStack (Make_VStack'Result);

   procedure Take_Top
     (S      : in out VStack;
      Height : Layout_Coord;
      Item   : out Box)
   with
      Pre  => Valid_VStack (S),
      Post => Valid_VStack (S)
              and then Item.X = S.Origin_X
              and then Item.W = S.Width
              and then Item.Y + Item.H <= S.Bottom_Y;

   procedure Skip_V (S : in out VStack; Delta_Y : Layout_Coord)
   with
      Pre  => Valid_VStack (S),
      Post => Valid_VStack (S);

   function Remaining_V (S : VStack) return Box
   with
      Pre  => Valid_VStack (S),
      Post => Remaining_V'Result.Y = S.Cursor_Y
              and then Remaining_V'Result.Y + Remaining_V'Result.H = S.Bottom_Y;

   --  Remaining vertical strip with the stack's gap applied when one or more
   --  items were already taken (prevents flush/cluttered edges).
   function Fill_V (S : VStack) return Box
   with
      Pre  => Valid_VStack (S),
      Post => Fill_V'Result.X = S.Origin_X
              and then Fill_V'Result.W = S.Width
              and then Fill_V'Result.Y >= S.Cursor_Y
              and then Fill_V'Result.Y + Fill_V'Result.H = S.Bottom_Y;

   --  Horizontal stack cursor: allocates slots left-to-right or right-to-left.
   type HStack is record
      Left_X   : Layout_Coord := 0;
      Right_X  : Layout_Coord := 0;
      Origin_Y : Layout_Coord := 0;
      Height   : Layout_Coord := 0;
      Gap      : Layout_Coord := 0;
      Has_Left  : Boolean := False;
      Has_Right : Boolean := False;
   end record;

   function Valid_HStack (S : HStack) return Boolean is
     (S.Left_X <= S.Right_X
      and then S.Origin_Y <= Max_Coord - S.Height);

   function Make_HStack (Bounds : Box; Gap : Layout_Coord := 6) return HStack
   with
      Pre  => Bounds.X <= Max_Coord - Bounds.W
              and then Bounds.Y <= Max_Coord - Bounds.H,
      Post => Valid_HStack (Make_HStack'Result);

   procedure Take_Left
     (S     : in out HStack;
      Width : Layout_Coord;
      Item  : out Box)
   with
      Pre  => Valid_HStack (S),
      Post => Valid_HStack (S)
              and then Item.Y = S.Origin_Y
              and then Item.H = S.Height
              and then Item.X + Item.W <= S.Right_X;

   procedure Take_Right
     (S     : in out HStack;
      Width : Layout_Coord;
      Item  : out Box)
   with
      Pre  => Valid_HStack (S),
      Post => Valid_HStack (S)
              and then Item.Y = S.Origin_Y
              and then Item.H = S.Height
              and then Item.X >= S.Left_X;

   function Remaining_H (S : HStack) return Box
   with
      Pre  => Valid_HStack (S),
      Post => Remaining_H'Result.X = S.Left_X
              and then Remaining_H'Result.X + Remaining_H'Result.W = S.Right_X;

   --  Remaining horizontal strip with symmetric gaps applied on any side that
   --  already had items taken via Take_Left / Take_Right.
   function Fill_H (S : HStack) return Box
   with
      Pre  => Valid_HStack (S),
      Post => Fill_H'Result.Y = S.Origin_Y
              and then Fill_H'Result.H = S.Height
              and then Fill_H'Result.X >= S.Left_X
              and then Fill_H'Result.X + Fill_H'Result.W <= S.Right_X;

   --  Split a horizontal row into aligned label + control boxes.
   procedure Split_Form_Row
     (Row          : Box;
      Label_Width  : Layout_Coord;
      Gap          : Layout_Coord;
      Label_Box    : out Box;
      Control_Box  : out Box)
   with
      Pre  => Row.X <= Max_Coord - Row.W and then Row.Y <= Max_Coord - Row.H,
      Post => Label_Box.X + Label_Box.W <= Row.X + Row.W
              and then Control_Box.X + Control_Box.W <= Row.X + Row.W;

   --  Compute centered modal bounds from measured content size, clamped cleanly
   --  within the parent window with outer Margin on every side.
   function Modal_Bounds
     (Parent    : Box;
      Content_W : Layout_Coord;
      Content_H : Layout_Coord;
      Pad_X     : Layout_Coord := 16;
      Pad_Y     : Layout_Coord := 16;
      Margin    : Layout_Coord := 12) return Box
   with
      Pre  => Parent.X <= Max_Coord - Parent.W
              and then Parent.Y <= Max_Coord - Parent.H,
      Post => Modal_Bounds'Result.X >= Parent.X
              and then Modal_Bounds'Result.Y >= Parent.Y
              and then Modal_Bounds'Result.X + Modal_Bounds'Result.W <= Parent.X + Parent.W
              and then Modal_Bounds'Result.Y + Modal_Bounds'Result.H <= Parent.Y + Parent.H;

end CuBit.UI.Layout.Stacks;
