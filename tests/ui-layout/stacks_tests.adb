pragma Ada_2022;
with Ada.Text_IO; use Ada.Text_IO;
with CuBit.UI;
with CuBit.UI.Layout.Stacks; use CuBit.UI.Layout.Stacks;
with CuBit.UI_Metrics;

procedure Stacks_Tests is
   package UM renames CuBit.UI_Metrics;
   Parent : constant Box := (0, 0, 800, 600);
   Modal  : constant Box := Modal_Bounds (Parent, 420, 260, Pad_X => 16, Pad_Y => 16, Margin => 12);
   Inner  : constant Box := Inset (Modal, 16, 16);
   VS     : VStack := Make_VStack (Inner, Gap => 8);
   Row1, Row2, Row3, RemV : Box;
   Lbl, Ctrl : Box;
   HS     : HStack;
   Btn_OK, Btn_Cancel, RemH : Box;
   Tiny_Parent : constant Box := (10, 10, 100, 80);
   Clamped_Modal : constant Box := Modal_Bounds (Tiny_Parent, 500, 400);
begin
   --  Verify UI_Metrics canonical defaults do not clip descenders or bevels (UI-064.1).
   pragma Assert (UM.Default_Button_Height >= 28);
   pragma Assert (UM.Default_Input_Height >= 28);
   pragma Assert (UM.Default_Row_Height >= 26);
   pragma Assert (UM.Default_Badge_Height >= 24);
   pragma Assert (UM.Default_Checkbox_Size >= 18);
   pragma Assert (UM.Default_Label_Height >= UM.Line_Height + 2);

   --  Modal auto-sizing and centering (UI-064.2).
   pragma Assert (Modal.W = 452 and then Modal.H = 292);
   pragma Assert (Modal.X = (800 - 452) / 2 and then Modal.Y = (600 - 292) / 2);

   --  Clamping inside tiny parent bounds.
   pragma Assert (Clamped_Modal.X >= Tiny_Parent.X and then Clamped_Modal.Y >= Tiny_Parent.Y);
   pragma Assert (Clamped_Modal.X + Clamped_Modal.W <= Tiny_Parent.X + Tiny_Parent.W);
   pragma Assert (Clamped_Modal.Y + Clamped_Modal.H <= Tiny_Parent.Y + Tiny_Parent.H);

   --  VStack top-down allocation with automatic gaps.
   Take_Top (VS, UM.Default_Input_Height, Row1);
   Take_Top (VS, UM.Default_Row_Height, Row2);
   Skip_V (VS, 10);
   Take_Top (VS, UM.Default_Button_Height, Row3);
   RemV := Remaining_V (VS);
   pragma Assert (Row1.Y = Inner.Y and then Row1.H = UM.Default_Input_Height);
   pragma Assert (Row2.Y = Row1.Y + Row1.H + 8);
   pragma Assert (Row3.Y = Row2.Y + Row2.H + 10 + 8);
   pragma Assert (RemV.Y = Row3.Y + Row3.H);

   --  Form row alignment.
   Split_Form_Row (Row1, Label_Width => 120, Gap => 8, Label_Box => Lbl, Control_Box => Ctrl);
   pragma Assert (Lbl.W = 120 and then Ctrl.X = Lbl.X + 128 and then Lbl.W + 8 + Ctrl.W = Row1.W);

   --  HStack right-aligned button bar.
   HS := Make_HStack (Row3, Gap => 8);
   Take_Right (HS, 90, Btn_OK);
   Take_Right (HS, 80, Btn_Cancel);
   RemH := Remaining_H (HS);
   pragma Assert (Btn_OK.X + Btn_OK.W = Row3.X + Row3.W);
   pragma Assert (Btn_Cancel.X + Btn_Cancel.W + 8 = Btn_OK.X);
   pragma Assert (RemH.X + RemH.W = Btn_Cancel.X);

   --  Gap-aware Fill_V / Fill_H (symmetric gaps without underflow).
   declare
      FV : constant Box := Fill_V (VS);
      FH : constant Box := Fill_H (HS);
      HS2 : HStack := Make_HStack (Row3, Gap => 8);
      L1, R1, FH2 : Box;
      Tiny_HS : HStack := Make_HStack ((0, 0, 10, 20), Gap => 8);
      Tiny_L, Tiny_R, Tiny_F : Box;
   begin
      pragma Assert (FV.Y = Row3.Y + Row3.H + 8 and then FV.Y + FV.H = VS.Bottom_Y);
      pragma Assert (FH.X = HS.Left_X and then FH.X + FH.W + 8 = Btn_Cancel.X);
      Take_Left (HS2, 60, L1);
      Take_Right (HS2, 60, R1);
      FH2 := Fill_H (HS2);
      pragma Assert (FH2.X = L1.X + L1.W + 8 and then FH2.X + FH2.W + 8 = R1.X);
      Take_Left (Tiny_HS, 6, Tiny_L);
      Take_Right (Tiny_HS, 6, Tiny_R);
      Tiny_F := Fill_H (Tiny_HS);
      pragma Assert (Tiny_F.W = 0);
   end;

   --  Repair_Region round-trip check.
   declare
      RR : constant CuBit.UI.Repair_Region := (10, 20, 30, 40);
   begin
      pragma Assert (RR.w = 30 and then RR.h = 40);
   end;

   Put_Line ("PASS ui-layout-stacks: UI_Metrics defaults, VStack, HStack, Split_Form_Row, Modal_Bounds");
end Stacks_Tests;
