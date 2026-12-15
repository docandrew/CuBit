------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body Compositor_Layer_Stack with SPARK_Mode is

   function Subtract_Exclusive_Edge
     (Area      : Rect;
      Edge      : Exclusive_Edge;
      Thickness : Exclusive_Thickness) return Rect
   is
      Max_Cut : Natural;
      Cut     : Natural;
   begin
      if Is_Empty (Area) or else Edge = Edge_None or else Thickness = 0 then
         return Area;
      end if;
      case Edge is
         when Edge_None =>
            return Area;
         when Edge_Top =>
            Max_Cut := (if Area.H > Minimum_Work_Area then Area.H - Minimum_Work_Area else 0);
            Cut := Natural'Min (Thickness, Max_Cut);
            return (X => Area.X, Y => Area.Y + Cut, W => Area.W, H => Area.H - Cut);
         when Edge_Bottom =>
            Max_Cut := (if Area.H > Minimum_Work_Area then Area.H - Minimum_Work_Area else 0);
            Cut := Natural'Min (Thickness, Max_Cut);
            return (X => Area.X, Y => Area.Y, W => Area.W, H => Area.H - Cut);
         when Edge_Left =>
            Max_Cut := (if Area.W > Minimum_Work_Area then Area.W - Minimum_Work_Area else 0);
            Cut := Natural'Min (Thickness, Max_Cut);
            return (X => Area.X + Cut, Y => Area.Y, W => Area.W - Cut, H => Area.H);
         when Edge_Right =>
            Max_Cut := (if Area.W > Minimum_Work_Area then Area.W - Minimum_Work_Area else 0);
            Cut := Natural'Min (Thickness, Max_Cut);
            return (X => Area.X, Y => Area.Y, W => Area.W - Cut, H => Area.H);
      end case;
   end Subtract_Exclusive_Edge;

   function Place_Layer
     (Bounds       : Rect;
      Attached     : Rect;
      Has_Attached : Boolean;
      Anchor       : Anchor_Kind;
      Margin       : Margins;
      Req_W, Req_H : Extent) return Rect
   is
      W, H : Extent;
      X, Y : Natural;
      Right_Limit  : constant Natural := Natural (Bounds.X) + Natural (Bounds.W);
      Bottom_Limit : constant Natural := Natural (Bounds.Y) + Natural (Bounds.H);
      Avail_W, Avail_H : Natural;
   begin
      if Is_Empty (Bounds) or else Req_W = 0 or else Req_H = 0 then
         return Empty_Rect;
      end if;

      --  Clamp requested dimensions to Bounds so layers can never exceed output.
      W := Extent'Min (Req_W, Bounds.W);
      H := Extent'Min (Req_H, Bounds.H);

      --  Horizontal placement
      case Anchor is
         when Anchor_Top_Left | Anchor_Left | Anchor_Bottom_Left =>
            X := Natural (Bounds.X) + Natural (Margin.Left);
         when Anchor_Top_Right | Anchor_Right | Anchor_Bottom_Right =>
            Avail_W := (if Natural (Bounds.W) > Natural (W) + Natural (Margin.Right)
                        then Natural (Bounds.W) - Natural (W) - Natural (Margin.Right)
                        else 0);
            X := Natural (Bounds.X) + Avail_W;
         when Anchor_Top | Anchor_Center | Anchor_Bottom | Anchor_Free =>
            X := Natural (Bounds.X) + (Natural (Bounds.W) - Natural (W)) / 2;
         when Anchor_Attach_Window =>
            if Has_Attached and then not Is_Empty (Attached) then
               X := Natural (Attached.X) + Natural (Margin.Left);
            else
               X := Natural (Bounds.X) + Natural (Margin.Left);
            end if;
      end case;

      --  Vertical placement
      case Anchor is
         when Anchor_Top_Left | Anchor_Top | Anchor_Top_Right =>
            Y := Natural (Bounds.Y) + Natural (Margin.Top);
         when Anchor_Bottom_Left | Anchor_Bottom | Anchor_Bottom_Right =>
            Avail_H := (if Natural (Bounds.H) > Natural (H) + Natural (Margin.Bottom)
                        then Natural (Bounds.H) - Natural (H) - Natural (Margin.Bottom)
                        else 0);
            Y := Natural (Bounds.Y) + Avail_H;
         when Anchor_Left | Anchor_Center | Anchor_Right | Anchor_Free =>
            Y := Natural (Bounds.Y) + (Natural (Bounds.H) - Natural (H)) / 2;
         when Anchor_Attach_Window =>
            if Has_Attached and then not Is_Empty (Attached) then
               Y := Natural (Attached.Y) + Natural (Margin.Top);
            else
               Y := Natural (Bounds.Y) + Natural (Margin.Top);
            end if;
      end case;

      --  Final clamp strictly inside Bounds.
      if X < Natural (Bounds.X) then
         X := Natural (Bounds.X);
      elsif X > Right_Limit - Natural (W) then
         X := Right_Limit - Natural (W);
      end if;

      if Y < Natural (Bounds.Y) then
         Y := Natural (Bounds.Y);
      elsif Y > Bottom_Limit - Natural (H) then
         Y := Bottom_Limit - Natural (H);
      end if;

      return (X => Coordinate (X), Y => Coordinate (Y), W => W, H => H);
   end Place_Layer;

   function Point_Hits_Layer
     (Bounds       : Rect;
      Mode         : Input_Mode;
      Regions      : Input_Region_Array;
      Count        : Region_Count;
      PX, PY       : Coordinate) return Boolean
   is
      LX, LY : Natural;
   begin
      if Is_Empty (Bounds) or else Mode = Input_Pass_Through then
         return False;
      end if;
      if PX < Bounds.X or else PY < Bounds.Y then
         return False;
      end if;
      LX := Natural (PX) - Natural (Bounds.X);
      LY := Natural (PY) - Natural (Bounds.Y);
      if LX >= Natural (Bounds.W) or else LY >= Natural (Bounds.H) then
         return False;
      end if;
      if Mode = Input_Interactive then
         return True;
      end if;
      for I in 1 .. Count loop
         declare
            R : constant Rect := Regions (I);
         begin
            if not Is_Empty (R)
              and then LX >= Natural (R.X)
              and then LY >= Natural (R.Y)
              and then LX - Natural (R.X) < Natural (R.W)
              and then LY - Natural (R.Y) < Natural (R.H)
            then
               return True;
            end if;
         end;
      end loop;
      return False;
   end Point_Hits_Layer;

end Compositor_Layer_Stack;
