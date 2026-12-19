------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Pure SPARK declarative layout primitives (UI-064.2).
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.UI.Layout.Stacks with
   SPARK_Mode => On
is
   function Sat_Add (A, B : Layout_Coord) return Layout_Coord is
     (if A <= Max_Coord - B then A + B else Max_Coord);

   function Inset (B : Box; Pad_X, Pad_Y : Layout_Coord) return Box is
      PX : constant Layout_Coord := Natural'Min (Pad_X, B.W / 2);
      PY : constant Layout_Coord := Natural'Min (Pad_Y, B.H / 2);
      NX : constant Layout_Coord := B.X + PX;
      NY : constant Layout_Coord := B.Y + PY;
      NW : constant Layout_Coord := B.W - 2 * PX;
      NH : constant Layout_Coord := B.H - 2 * PY;
   begin
      return (X => NX, Y => NY, W => NW, H => NH);
   end Inset;

   function Make_VStack (Bounds : Box; Gap : Layout_Coord := 6) return VStack is
     ((Origin_X => Bounds.X,
       Cursor_Y => Bounds.Y,
       Width    => Bounds.W,
       Bottom_Y => Bounds.Y + Bounds.H,
       Gap      => Gap,
       Count    => 0));

   procedure Take_Top
     (S      : in out VStack;
      Height : Layout_Coord;
      Item   : out Box)
   is
      Avail   : Layout_Coord;
      Gap_Use : Layout_Coord;
      Start_Y : Layout_Coord;
      H_Use   : Layout_Coord;
   begin
      Avail := S.Bottom_Y - S.Cursor_Y;
      Gap_Use := (if S.Count > 0 then Natural'Min (S.Gap, Avail) else 0);
      Start_Y := S.Cursor_Y + Gap_Use;
      Avail := S.Bottom_Y - Start_Y;
      H_Use := Natural'Min (Height, Avail);
      Item := (X => S.Origin_X, Y => Start_Y, W => S.Width, H => H_Use);
      S.Cursor_Y := Start_Y + H_Use;
      if S.Count < Natural'Last then
         S.Count := S.Count + 1;
      end if;
   end Take_Top;

   procedure Skip_V (S : in out VStack; Delta_Y : Layout_Coord) is
      Avail : constant Layout_Coord := S.Bottom_Y - S.Cursor_Y;
   begin
      S.Cursor_Y := S.Cursor_Y + Natural'Min (Delta_Y, Avail);
   end Skip_V;

   function Remaining_V (S : VStack) return Box is
     ((X => S.Origin_X, Y => S.Cursor_Y, W => S.Width, H => S.Bottom_Y - S.Cursor_Y));

   function Fill_V (S : VStack) return Box is
      Avail   : constant Layout_Coord := S.Bottom_Y - S.Cursor_Y;
      Gap_Use : constant Layout_Coord := (if S.Count > 0 then Natural'Min (S.Gap, Avail) else 0);
      Start_Y : constant Layout_Coord := S.Cursor_Y + Gap_Use;
   begin
      return (X => S.Origin_X, Y => Start_Y, W => S.Width, H => S.Bottom_Y - Start_Y);
   end Fill_V;

   function Make_HStack (Bounds : Box; Gap : Layout_Coord := 6) return HStack is
     ((Left_X    => Bounds.X,
       Right_X   => Bounds.X + Bounds.W,
       Origin_Y  => Bounds.Y,
       Height    => Bounds.H,
       Gap       => Gap,
       Has_Left  => False,
       Has_Right => False));

   procedure Take_Left
     (S     : in out HStack;
      Width : Layout_Coord;
      Item  : out Box)
   is
      Avail   : Layout_Coord := S.Right_X - S.Left_X;
      Gap_Use : constant Layout_Coord := (if S.Has_Left then Natural'Min (S.Gap, Avail) else 0);
      Start_X : constant Layout_Coord := S.Left_X + Gap_Use;
      W_Use   : Layout_Coord;
   begin
      Avail := S.Right_X - Start_X;
      W_Use := Natural'Min (Width, Avail);
      Item := (X => Start_X, Y => S.Origin_Y, W => W_Use, H => S.Height);
      S.Left_X := Start_X + W_Use;
      S.Has_Left := True;
   end Take_Left;

   procedure Take_Right
     (S     : in out HStack;
      Width : Layout_Coord;
      Item  : out Box)
   is
      Avail   : Layout_Coord := S.Right_X - S.Left_X;
      Gap_Use : constant Layout_Coord := (if S.Has_Right then Natural'Min (S.Gap, Avail) else 0);
      End_X   : constant Layout_Coord := S.Right_X - Gap_Use;
      W_Use   : Layout_Coord;
   begin
      Avail := End_X - S.Left_X;
      W_Use := Natural'Min (Width, Avail);
      Item := (X => End_X - W_Use, Y => S.Origin_Y, W => W_Use, H => S.Height);
      S.Right_X := End_X - W_Use;
      S.Has_Right := True;
   end Take_Right;

   function Remaining_H (S : HStack) return Box is
     ((X => S.Left_X, Y => S.Origin_Y, W => S.Right_X - S.Left_X, H => S.Height));

   function Fill_H (S : HStack) return Box is
      Avail_L : constant Layout_Coord := S.Right_X - S.Left_X;
      Gap_L   : constant Layout_Coord := (if S.Has_Left then Natural'Min (S.Gap, Avail_L) else 0);
      Start_X : constant Layout_Coord := S.Left_X + Gap_L;
      Avail_R : constant Layout_Coord := S.Right_X - Start_X;
      Gap_R   : constant Layout_Coord := (if S.Has_Right then Natural'Min (S.Gap, Avail_R) else 0);
   begin
      return (X => Start_X, Y => S.Origin_Y, W => Avail_R - Gap_R, H => S.Height);
   end Fill_H;

   procedure Split_Form_Row
     (Row         : Box;
      Label_Width : Layout_Coord;
      Gap         : Layout_Coord;
      Label_Box   : out Box;
      Control_Box : out Box)
   is
      LW   : constant Layout_Coord := Natural'Min (Label_Width, Row.W);
      Rem1 : constant Layout_Coord := Row.W - LW;
      G    : constant Layout_Coord := Natural'Min (Gap, Rem1);
      CW   : constant Layout_Coord := Rem1 - G;
   begin
      Label_Box := (X => Row.X, Y => Row.Y, W => LW, H => Row.H);
      Control_Box := (X => Row.X + LW + G, Y => Row.Y, W => CW, H => Row.H);
   end Split_Form_Row;

   function Modal_Bounds
     (Parent    : Box;
      Content_W : Layout_Coord;
      Content_H : Layout_Coord;
      Pad_X     : Layout_Coord := 16;
      Pad_Y     : Layout_Coord := 16;
      Margin    : Layout_Coord := 12) return Box
   is
      Inner  : constant Box := Inset (Parent, Margin, Margin);
      Need_W : constant Layout_Coord := Sat_Add (Content_W, Sat_Add (Pad_X, Pad_X));
      Need_H : constant Layout_Coord := Sat_Add (Content_H, Sat_Add (Pad_Y, Pad_Y));
      W      : constant Layout_Coord := Natural'Min (Need_W, Inner.W);
      H      : constant Layout_Coord := Natural'Min (Need_H, Inner.H);
      X      : constant Layout_Coord := Inner.X + (Inner.W - W) / 2;
      Y      : constant Layout_Coord := Inner.Y + (Inner.H - H) / 2;
   begin
      return (X => X, Y => Y, W => W, H => H);
   end Modal_Bounds;

end CuBit.UI.Layout.Stacks;
