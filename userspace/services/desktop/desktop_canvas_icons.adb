------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with System.Storage_Elements; use System.Storage_Elements;
with Client_Canvas_Geometry;
with Desktop_Icon_Pixels;
with Icon_Edge_Choice;

package body Desktop_Canvas_Icons is
   package G renames Client_Canvas_Geometry;
   use type System.Address;

   Exported_Edges : constant Icon_Edge_Choice.Edge_List :=
     [for I in 1 .. Desktop_Icons.Edges'Length => Desktop_Icons.Edges (Desktop_Icons.Edge_Index (I))];

   Icons_Loaded : Boolean := False;

   procedure Set_Loaded (Ready : Boolean) is
   begin
      Icons_Loaded := Ready;
   end Set_Loaded;

   procedure Draw (C : CuBit.UI.Canvas; Id : Desktop_Icons.Icon_ID; X, Y : Natural; Bg : CuBit.UI.Color) is
      Design : constant Natural := Desktop_Icons.ICON_SIZE;
      Num : constant G.Component := C.densityNumerator;
      Den : constant G.Component := C.densityDenominator;
      Edge : constant Desktop_Icons.Edge_Index :=
        Desktop_Icons.Edge_Index
          (Icon_Edge_Choice.Nearest
             (Exported_Edges, Icon_Edge_Choice.Edge (Design),
              Icon_Edge_Choice.Scale_Part (Num), Icon_Edge_Choice.Scale_Part (Den)));
      Item : constant Desktop_Icon_Pixels.Asset := (Desktop_Icon_Pixels.Application, Id, Edge);
      Size : constant Positive := Desktop_Icons.Edges (Edge);
      Clip_Logical : constant CuBit.UI.Rect := CuBit.UI.Clamp_Rect (C, (0, 0, C.width, C.height));
      Clip_L, Clip_T, Clip_R, Clip_B : Natural;
      Box_L, Box_T, Box_R, Box_B : Natural;
      Left, Top : Integer;
      Pitch_Px : Natural;
   begin
      if not Icons_Loaded then
         return;
      end if;
      if C.addr = System.Null_Address or else C.pitch = 0 or else C.pitch mod 4 /= 0
        or else CuBit.UI.Is_Empty (Clip_Logical)
        or else C.width > G.Logical_Edge'Last - C.originX
        or else C.height > G.Logical_Edge'Last - C.originY
        or else X + Design > G.Logical_Edge'Last - C.originX
        or else Y + Design > G.Logical_Edge'Last - C.originY
      then
         return;
      end if;

      Pitch_Px := C.pitch / 4;
      Clip_L := G.Relative (C.originX, Clip_Logical.x, Num, Den);
      Clip_R := G.Relative (C.originX, Clip_Logical.x + Clip_Logical.w, Num, Den);
      Clip_T := G.Relative (C.originY, Clip_Logical.y, Num, Den);
      Clip_B := G.Relative (C.originY, Clip_Logical.y + Clip_Logical.h, Num, Den);
      if Clip_R > Pitch_Px then
         Clip_R := Pitch_Px;
      end if;
      if Clip_L >= Clip_R or else Clip_T >= Clip_B then
         return;
      end if;

      Box_L := G.Relative (C.originX, X, Num, Den);
      Box_R := G.Relative (C.originX, X + Design, Num, Den);
      Box_T := G.Relative (C.originY, Y, Num, Den);
      Box_B := G.Relative (C.originY, Y + Design, Num, Den);
      Left := Icon_Edge_Choice.Centered (Box_L, Box_R, Size);
      Top := Icon_Edge_Choice.Centered (Box_T, Box_B, Size);

      for YY in 0 .. Size - 1 loop
         declare
            PY : constant Integer := Top + YY;
         begin
            if PY >= Integer (Clip_T) and then PY < Integer (Clip_B) then
               for XX in 0 .. Size - 1 loop
                  declare
                     PX : constant Integer := Left + XX;
                     P  : constant Unsigned_32 := Desktop_Icon_Pixels.Pixel (Item, XX, YY);
                     A  : constant Unsigned_32 := Shift_Right (P, 24);
                  begin
                     if A /= 0 and then PX >= Integer (Clip_L) and then PX < Integer (Clip_R) then
                        declare
                           Pixel : Unsigned_32
                             with Import, Address => C.addr + Storage_Offset (PY * C.pitch + PX * 4);
                           function Mix (Shift : Natural) return Unsigned_32 is
                             ((((Shift_Right (P, Shift) and 16#FF#) * A
                                + (Shift_Right (Bg, Shift) and 16#FF#) * (255 - A) + 127) / 255) and 16#FF#);
                        begin
                           if A = 255 then
                              Pixel := 16#FF00_0000# or (P and 16#00FF_FFFF#);
                           else
                              Pixel := 16#FF00_0000# or Shift_Left (Mix (16), 16) or Shift_Left (Mix (8), 8) or Mix (0);
                           end if;
                        end;
                     end if;
                  end;
               end loop;
            end if;
         end;
      end loop;
   end Draw;
end Desktop_Canvas_Icons;
