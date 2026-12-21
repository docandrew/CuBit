------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with System.Storage_Elements; use System.Storage_Elements;

package body CuBit.UI.Test_Audit is
   use type System.Address;

   function Pixel_At (Base : System.Address; Pitch, X, Y : Natural) return Unsigned_32 is
      P : Unsigned_32 with Import, Address => Base + Storage_Offset (Y * Pitch + X * 4);
   begin
      return P and 16#00FF_FFFF#;
   end Pixel_At;

   function Region_Distinct_Colors
     (Base   : System.Address;
      Pitch  : Natural;
      Img_W  : Natural;
      Img_H  : Natural;
      Area   : Rect;
      Cap    : Positive := 32) return Natural
   is
      Limit  : constant Positive := Positive'Min (Cap, 64);
      Seen   : array (1 .. 64) of Unsigned_32 := [others => 0];
      Count  : Natural := 0;
      X0     : constant Natural := Natural'Min (Area.x, Img_W);
      Y0     : constant Natural := Natural'Min (Area.y, Img_H);
      X1     : constant Natural := Natural'Min (Area.x + Area.w, Img_W);
      Y1     : constant Natural := Natural'Min (Area.y + Area.h, Img_H);
   begin
      if Base = System.Null_Address or else Pitch < Img_W * 4
        or else X0 >= X1 or else Y0 >= Y1
      then
         return 0;
      end if;

      for Y in Y0 .. Y1 - 1 loop
         for X in X0 .. X1 - 1 loop
            declare
               C     : constant Unsigned_32 := Pixel_At (Base, Pitch, X, Y);
               Found : Boolean := False;
            begin
               for I in 1 .. Count loop
                  if Seen (I) = C then
                     Found := True;
                     exit;
                  end if;
               end loop;
               if not Found then
                  Count := Count + 1;
                  Seen (Count) := C;
                  if Count >= Limit then
                     return Count;
                  end if;
               end if;
            end;
         end loop;
      end loop;
      return Count;
   end Region_Distinct_Colors;

   function Region_Changed_Pixels
     (Before : System.Address;
      After  : System.Address;
      Pitch  : Natural;
      Img_W  : Natural;
      Img_H  : Natural;
      Area   : Rect) return Natural
   is
      Changed : Natural := 0;
      X0      : constant Natural := Natural'Min (Area.x, Img_W);
      Y0      : constant Natural := Natural'Min (Area.y, Img_H);
      X1      : constant Natural := Natural'Min (Area.x + Area.w, Img_W);
      Y1      : constant Natural := Natural'Min (Area.y + Area.h, Img_H);
   begin
      if Before = System.Null_Address or else After = System.Null_Address
        or else Pitch < Img_W * 4 or else X0 >= X1 or else Y0 >= Y1
      then
         return 0;
      end if;

      for Y in Y0 .. Y1 - 1 loop
         for X in X0 .. X1 - 1 loop
            if Pixel_At (Before, Pitch, X, Y) /= Pixel_At (After, Pitch, X, Y) then
               Changed := Changed + 1;
            end if;
         end loop;
      end loop;
      return Changed;
   end Region_Changed_Pixels;

   function Truncation_Summary return String is
      N   : constant Natural := Truncation_Count;
      Buf : String (1 .. 360) := [others => ' '];
      Len : Natural := 0;

      procedure Append (S : String) is
         K : constant Natural := Natural'Min (S'Length, Buf'Length - Len);
      begin
         if K > 0 then
            Buf (Len + 1 .. Len + K) := S (S'First .. S'First + K - 1);
            Len := Len + K;
         end if;
      end Append;
   begin
      if N = 0 then
         return "none";
      end if;
      for I in 1 .. Natural'Min (N, 4) loop
         if I > 1 then
            Append ("; ");
         end if;
         Append ("[" & Truncation_Sample (I) & "]");
      end loop;
      return Buf (1 .. Len);
   end Truncation_Summary;

   function Rects_Overlap (A, B : Rect) return Boolean is
     (not Is_Empty (A) and then not Is_Empty (B)
      and then A.x < B.x + B.w and then B.x < A.x + A.w
      and then A.y < B.y + B.h and then B.y < A.y + A.h);

   function Strictly_Contains (Outer, Inner : Rect) return Boolean is
     (Outer.x <= Inner.x
      and then Outer.y <= Inner.y
      and then Outer.x + Outer.w >= Inner.x + Inner.w
      and then Outer.y + Outer.h >= Inner.y + Inner.h
      and then (Outer.w > Inner.w or else Outer.h > Inner.h));

   function Is_Interactive_Role (Role : CuBit.UI.Accessibility.Role_Kind) return Boolean is
      use CuBit.UI.Accessibility;
   begin
      return Role in Role_Button | Role_Toggle | Role_Checkbox | Role_Radio
                   | Role_Tab | Role_Slider | Role_Text_Field | Role_Password_Field
                   | Role_List_Item | Role_Tree_Item | Role_Menu_Item;
   end Is_Interactive_Role;

   function Audit_Controls_And_A11y
     (Map               : CuBit.UI.Controls.Control_Map;
      A11y              : CuBit.UI.Accessibility.Snapshot;
      Check_Truncations : Boolean := True;
      Allow_Containment : Boolean := True) return Layout_Audit_Result
   is
      R : Layout_Audit_Result;
   begin
      R.Controls_OK := Controls_Healthy (Map);
      if Check_Truncations then
         R.Truncation_Total := Truncation_Count;
      end if;

      --  Pairwise overlap check across registered live controls.
      if Map.entryCount >= 2 then
         for I in 1 .. Map.entryCount - 1 loop
            declare
               A : constant Rect := Map.entries (I).bounds;
            begin
               if not Is_Empty (A) then
                  for J in I + 1 .. Map.entryCount loop
                     declare
                        B : constant Rect := Map.entries (J).bounds;
                     begin
                        if Rects_Overlap (A, B)
                          and then not (Allow_Containment
                                        and then (Strictly_Contains (A, B)
                                                  or else Strictly_Contains (B, A)))
                        then
                           if R.Overlap_Count = 0 then
                              R.First_Overlap_A := Map.entries (I).id;
                              R.First_Overlap_B := Map.entries (J).id;
                           end if;
                           R.Overlap_Count := R.Overlap_Count + 1;
                        end if;
                     end;
                  end loop;
               end if;
            end;
         end loop;
      end if;

      --  Check that every interactive Accessibility node carries a non-empty name.
      for I in 1 .. A11y.Count loop
         if Is_Interactive_Role (A11y.Nodes (I).Role)
           and then A11y.Nodes (I).Name_Length = 0
         then
            if R.Unnamed_A11y_Count = 0 then
               R.First_Unnamed_ID := CuBit.UI.Controls.Control_ID (A11y.Nodes (I).ID);
            end if;
            R.Unnamed_A11y_Count := R.Unnamed_A11y_Count + 1;
         end if;
      end loop;

      return R;
   end Audit_Controls_And_A11y;

   function Audit_Layout
     (T                 : CuBit.UI.Boxes.Tree;
      Map               : CuBit.UI.Controls.Control_Map;
      A11y              : CuBit.UI.Accessibility.Snapshot;
      Check_Truncations : Boolean := True;
      Allow_Containment : Boolean := True) return Layout_Audit_Result
   is
      R : Layout_Audit_Result :=
        Audit_Controls_And_A11y (Map, A11y, Check_Truncations, Allow_Containment);
   begin
      R.Tree_Overflowed := CuBit.UI.Boxes.Overflowed (T);
      R.Tree_Fits := CuBit.UI.Boxes.Fits (T);
      return R;
   end Audit_Layout;

   function Layout_Audit_Summary (R : Layout_Audit_Result) return String is
      Buf : String (1 .. 360) := [others => ' '];
      Len : Natural := 0;

      procedure Append (S : String) is
         K : constant Natural := Natural'Min (S'Length, Buf'Length - Len);
      begin
         if K > 0 then
            Buf (Len + 1 .. Len + K) := S (S'First .. S'First + K - 1);
            Len := Len + K;
         end if;
      end Append;

      procedure Append_Sep (S : String) is
      begin
         if Len > 0 then
            Append (", ");
         end if;
         Append (S);
      end Append_Sep;
   begin
      if Healthy (R) then
         return "ok";
      end if;
      if R.Tree_Overflowed then
         Append_Sep ("tree_overflowed");
      end if;
      if not R.Tree_Fits then
         Append_Sep ("tree_does_not_fit");
      end if;
      if not R.Controls_OK then
         Append_Sep ("controls_unhealthy");
      end if;
      if R.Overlap_Count > 0 then
         Append_Sep
           ("overlaps=" & Natural'Image (R.Overlap_Count)
            & " (ids" & CuBit.UI.Controls.Control_ID'Image (R.First_Overlap_A)
            & " &" & CuBit.UI.Controls.Control_ID'Image (R.First_Overlap_B) & ")");
      end if;
      if R.Truncation_Total > 0 then
         Append_Sep
           ("truncations=" & Natural'Image (R.Truncation_Total)
            & " (" & Truncation_Summary & ")");
      end if;
      if R.Unnamed_A11y_Count > 0 then
         Append_Sep
           ("unnamed_a11y=" & Natural'Image (R.Unnamed_A11y_Count)
            & " (first id" & CuBit.UI.Controls.Control_ID'Image (R.First_Unnamed_ID) & ")");
      end if;
      return Buf (1 .. Len);
   end Layout_Audit_Summary;
end CuBit.UI.Test_Audit;
