------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body UI_Rect_Geometry with SPARK_Mode is

   function Inset (B : Box; Left, Top, Right, Bottom : Natural) return Box is
      Trim_W : constant Natural := Saturating_Add (Left, Right);
      Trim_H : constant Natural := Saturating_Add (Top, Bottom);
      New_W  : constant Natural := Saturating_Sub (B.W, Trim_W);
      New_H  : constant Natural := Saturating_Sub (B.H, Trim_H);
      New_X  : Natural;
      New_Y  : Natural;
   begin
      if Is_Empty (B) or else New_W = 0 or else New_H = 0 then
         return Empty_Box;
      end if;
      New_X := Saturating_Add (B.X, Left);
      New_Y := Saturating_Add (B.Y, Top);
      --  If X+Left or Y+Top saturated at Natural'Last, shrink width/height so
      --  Right_Edge / Bottom_Edge never exceed B's saturated edges.
      declare
         Max_W : constant Natural := Saturating_Sub (Right_Edge (B), New_X);
         Max_H : constant Natural := Saturating_Sub (Bottom_Edge (B), New_Y);
         Fit_W : constant Natural := Natural'Min (New_W, Max_W);
         Fit_H : constant Natural := Natural'Min (New_H, Max_H);
      begin
         if Fit_W = 0 or else Fit_H = 0 then
            return Empty_Box;
         end if;
         return (X => New_X, Y => New_Y, W => Fit_W, H => Fit_H);
      end;
   end Inset;

   function Shrink (B : Box; DW, DH : Natural) return Box is
   begin
      return
        (X => B.X,
         Y => B.Y,
         W => Saturating_Sub (B.W, DW),
         H => Saturating_Sub (B.H, DH));
   end Shrink;

   procedure Take_Top
     (B      : in out Box;
      Height : Natural;
      Slice  : out Box;
      Gap    : Natural := 0)
   is
      Taken   : constant Natural := Natural'Min (Height, B.H);
      Advance : constant Natural := Natural'Min (Saturating_Add (Taken, Gap), B.H);
   begin
      if Is_Empty (B) or else Taken = 0 then
         Slice := Empty_Box;
         if Is_Empty (B) then
            B := Empty_Box;
         end if;
         return;
      end if;
      Slice := (X => B.X, Y => B.Y, W => B.W, H => Taken);
      declare
         Rem_H : constant Natural := B.H - Advance;
      begin
         if Rem_H = 0 then
            B := Empty_Box;
         else
            B := (X => B.X, Y => Saturating_Add (B.Y, Advance), W => B.W, H => Rem_H);
         end if;
      end;
   end Take_Top;

   procedure Take_Bottom
     (B      : in out Box;
      Height : Natural;
      Slice  : out Box;
      Gap    : Natural := 0)
   is
      Taken   : constant Natural := Natural'Min (Height, B.H);
      Advance : constant Natural := Natural'Min (Saturating_Add (Taken, Gap), B.H);
   begin
      if Is_Empty (B) or else Taken = 0 then
         Slice := Empty_Box;
         if Is_Empty (B) then
            B := Empty_Box;
         end if;
         return;
      end if;
      Slice :=
        (X => B.X,
         Y => Saturating_Add (B.Y, B.H - Taken),
         W => B.W,
         H => Taken);
      declare
         Rem_H : constant Natural := B.H - Advance;
      begin
         if Rem_H = 0 then
            B := Empty_Box;
         else
            B := (X => B.X, Y => B.Y, W => B.W, H => Rem_H);
         end if;
      end;
   end Take_Bottom;

   procedure Take_Left
     (B     : in out Box;
      Width : Natural;
      Slice : out Box;
      Gap   : Natural := 0)
   is
      Taken   : constant Natural := Natural'Min (Width, B.W);
      Advance : constant Natural := Natural'Min (Saturating_Add (Taken, Gap), B.W);
   begin
      if Is_Empty (B) or else Taken = 0 then
         Slice := Empty_Box;
         if Is_Empty (B) then
            B := Empty_Box;
         end if;
         return;
      end if;
      Slice := (X => B.X, Y => B.Y, W => Taken, H => B.H);
      declare
         Rem_W : constant Natural := B.W - Advance;
      begin
         if Rem_W = 0 then
            B := Empty_Box;
         else
            B := (X => Saturating_Add (B.X, Advance), Y => B.Y, W => Rem_W, H => B.H);
         end if;
      end;
   end Take_Left;

   procedure Take_Right
     (B     : in out Box;
      Width : Natural;
      Slice : out Box;
      Gap   : Natural := 0)
   is
      Taken   : constant Natural := Natural'Min (Width, B.W);
      Advance : constant Natural := Natural'Min (Saturating_Add (Taken, Gap), B.W);
   begin
      if Is_Empty (B) or else Taken = 0 then
         Slice := Empty_Box;
         if Is_Empty (B) then
            B := Empty_Box;
         end if;
         return;
      end if;
      Slice :=
        (X => Saturating_Add (B.X, B.W - Taken),
         Y => B.Y,
         W => Taken,
         H => B.H);
      declare
         Rem_W : constant Natural := B.W - Advance;
      begin
         if Rem_W = 0 then
            B := Empty_Box;
         else
            B := (X => B.X, Y => B.Y, W => Rem_W, H => B.H);
         end if;
      end;
   end Take_Right;

   function Intersect (A, B : Box) return Box is
      X0 : constant Natural := Natural'Max (A.X, B.X);
      Y0 : constant Natural := Natural'Max (A.Y, B.Y);
      X1 : constant Natural := Natural'Min (Right_Edge (A), Right_Edge (B));
      Y1 : constant Natural := Natural'Min (Bottom_Edge (A), Bottom_Edge (B));
   begin
      if Is_Empty (A) or else Is_Empty (B) or else X1 <= X0 or else Y1 <= Y0 then
         return Empty_Box;
      end if;
      return (X => X0, Y => Y0, W => X1 - X0, H => Y1 - Y0);
   end Intersect;

end UI_Rect_Geometry;
