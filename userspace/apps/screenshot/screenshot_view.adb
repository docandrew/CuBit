------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  CuBit.UI Alloy View implementation for screenshot.app (APP-010.5).
--  Strictly composed from CuBit.UI widgets (Toolbar, Segmented_Control,
--  Combo_Boxes, Button with Keycaps, Split_Pane, Group_Box, Key_Value,
--  Tables, Status_Lines) with zero per-frame allocations.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with System.Storage_Elements;
with CuBit.UI.Icons;
with CuBit.UI.Widgets;
with CuBit.UI.Layout.Stacks;
with CuBit.UI.Status_Lines;
with CuBit.UI_Metrics;

package body Screenshot_View is
   package UI      renames CuBit.UI;
   package Ctrls   renames CuBit.UI.Controls;
   package Widgets renames CuBit.UI.Widgets;
   package Stacks  renames CuBit.UI.Layout.Stacks;
   package Combo   renames CuBit.UI.Combo_Boxes;
   package Menus   renames CuBit.UI.Menus;
   package Tables  renames CuBit.UI.Tables;
   package SL      renames CuBit.UI.Status_Lines;
   package Metrics renames CuBit.UI_Metrics;
   package Keys    renames CuBit.Keys;
   package SM      renames Screenshot_Model;

   use type Keys.Key;
   use type System.Address;
   use type System.Storage_Elements.Storage_Offset;
   use type SM.Markup_Tool, SM.Zoom_Mode, SM.Annotation_Kind, SM.Ink_Color;

   --  Control IDs (non-overlapping ranges; Combo_Boxes reserves Base .. Base+66)
   ID_MODE_BASE    : constant Ctrls.Control_ID := 10;  --  10..12
   ID_BTN_CAPTURE  : constant Ctrls.Control_ID := 21;
   ID_BTN_COPY     : constant Ctrls.Control_ID := 22;
   ID_BTN_SAVE     : constant Ctrls.Control_ID := 23;

   ID_TOOL_BASE    : constant Ctrls.Control_ID := 30;  --  30..35
   ID_BTN_UNDO     : constant Ctrls.Control_ID := 42;
   ID_BTN_CLEAR    : constant Ctrls.Control_ID := 43;
   ID_BTN_INK      : constant Ctrls.Control_ID := 44;
   ID_ZOOM_BASE    : constant Ctrls.Control_ID := 50;  --  50..52

   ID_SPLIT_MAIN   : constant Ctrls.Control_ID := 60;
   ID_CANVAS_SURF  : constant Ctrls.Control_ID := 61;
   ID_INS_AUTO_BG  : constant Ctrls.Control_ID := 62;
   ID_INS_CROP     : constant Ctrls.Control_ID := 63;

   ID_HIST_COL     : constant Ctrls.Control_ID := 100; --  100..115
   ID_HIST_SURF    : constant Ctrls.Control_ID := 75;

   ID_DELAY_COMBO  : constant Combo.ID_Base := 200;    --  200..266
   ID_INK_COMBO    : constant Combo.ID_Base := 300;    --  300..366
   ID_MENU_BASE    : constant Menus.ID_Base := 500;    --  500..572

   MENU_HEIGHT     : constant Positive := 24;
   CMD_CAPTURE     : constant Natural := 1;
   CMD_COPY        : constant Natural := 2;
   CMD_SAVE        : constant Natural := 3;
   CMD_CLOSE       : constant Natural := 4;
   CMD_UNDO        : constant Natural := 10;
   CMD_CLEAR       : constant Natural := 11;
   CMD_CUTOUT      : constant Natural := 12;
   CMD_CROP        : constant Natural := 13;
   CMD_Z_FIT       : constant Natural := 20;
   CMD_Z_100       : constant Natural := 21;
   CMD_Z_200       : constant Natural := 22;

   M_FILE_TXT      : aliased constant String := "File";
   M_EDIT_TXT      : aliased constant String := "Edit";
   M_VIEW_TXT      : aliased constant String := "View";
   MI_CAP_TXT      : aliased constant String := "Capture";
   MI_COPY_TXT     : aliased constant String := "Copy to Clipboard";
   MI_SAVE_TXT     : aliased constant String := "Save Image...";
   MI_CLOSE_TXT    : aliased constant String := "Close";
   MI_UNDO_TXT     : aliased constant String := "Undo Annotation";
   MI_CLEAR_TXT    : aliased constant String := "Clear Annotations";
   MI_CUT_TXT      : aliased constant String := "Auto Cutout / Restore Background";
   MI_CROP_TXT     : aliased constant String := "Apply Crop";
   MI_FIT_TXT      : aliased constant String := "Zoom to Fit";
   MI_100_TXT      : aliased constant String := "Actual Size (100%)";
   MI_200_TXT      : aliased constant String := "Zoom 200%";
   CHORD_CLOSE     : constant Keys.Chord := Keys."+" (Keys.Ctrl, Keys.Q);

   function Build_Menu_Model (V : View_State) return Menus.Model is
      Mdl : Menus.Model;
   begin
      Mdl.Menu_Count := 3;
      Mdl.Menus (1) := (Caption => M_FILE_TXT'Access, Mnemonic => 'F');
      Mdl.Menus (2) := (Caption => M_EDIT_TXT'Access, Mnemonic => 'E');
      Mdl.Menus (3) := (Caption => M_VIEW_TXT'Access, Mnemonic => 'V');
      Mdl.Item_Count := 11;
      Mdl.Items (1) := (Parent => 1, Caption => MI_CAP_TXT'Access, Hint => Keys."+" (Keys.Space), Mnemonic => 'C', Command => CMD_CAPTURE, others => <>);
      Mdl.Items (2) := (Parent => 1, Caption => MI_COPY_TXT'Access, Hint => Keys."+" (Keys.Ctrl, Keys.C), Mnemonic => 'o', Command => CMD_COPY, others => <>);
      Mdl.Items (3) := (Parent => 1, Caption => MI_SAVE_TXT'Access, Hint => Keys."+" (Keys.Ctrl, Keys.S), Mnemonic => 'S', Command => CMD_SAVE, Separator => True, others => <>);
      Mdl.Items (4) := (Parent => 1, Caption => MI_CLOSE_TXT'Access, Hint => CHORD_CLOSE, Mnemonic => 'Q', Command => CMD_CLOSE, others => <>);
      Mdl.Items (5) := (Parent => 2, Caption => MI_UNDO_TXT'Access, Hint => Keys."+" (Keys.Ctrl, Keys.Z), Mnemonic => 'U', Command => CMD_UNDO, others => <>);
      Mdl.Items (6) := (Parent => 2, Caption => MI_CLEAR_TXT'Access, Mnemonic => 'l', Command => CMD_CLEAR, Separator => True, others => <>);
      Mdl.Items (7) := (Parent => 2, Caption => MI_CUT_TXT'Access, Hint => Keys."+" (Keys.B), Mnemonic => 'B', Command => CMD_CUTOUT, others => <>);
      Mdl.Items (8) := (Parent => 2, Caption => MI_CROP_TXT'Access, Mnemonic => 'A', Command => CMD_CROP, Enabled => V.Model.Has_Crop, others => <>);
      Mdl.Items (9) := (Parent => 3, Caption => MI_FIT_TXT'Access, Mnemonic => 'F', Command => CMD_Z_FIT, Checked => V.Model.Zoom = SM.Zoom_Fit, others => <>);
      Mdl.Items (10) := (Parent => 3, Caption => MI_100_TXT'Access, Mnemonic => '1', Command => CMD_Z_100, Checked => V.Model.Zoom = SM.Zoom_100, others => <>);
      Mdl.Items (11) := (Parent => 3, Caption => MI_200_TXT'Access, Mnemonic => '2', Command => CMD_Z_200, Checked => V.Model.Zoom = SM.Zoom_200, others => <>);
      return Mdl;
   end Build_Menu_Model;

   M_Reg : aliased constant String := "Region";
   M_Win : aliased constant String := "Window";
   M_Ful : aliased constant String := "Full";
   Mode_Labels : constant Widgets.Tab_Title_List (1 .. 3) :=
     [M_Reg'Access, M_Win'Access, M_Ful'Access];

   T_Crp : aliased constant String := "Crop";
   T_Arr : aliased constant String := "Arrow";
   T_Box : aliased constant String := "Box";
   T_Hlt : aliased constant String := "Highlight";
   T_Red : aliased constant String := "Redact";
   T_Cut : aliased constant String := "Cutout BG";
   Tool_Labels : constant Widgets.Tab_Title_List (1 .. 6) :=
     [T_Crp'Access, T_Arr'Access, T_Box'Access, T_Hlt'Access, T_Red'Access, T_Cut'Access];

   Z_Fit : aliased constant String := "Fit";
   Z_100 : aliased constant String := "100%";
   Z_200 : aliased constant String := "200%";
   Zoom_Labels : constant Widgets.Tab_Title_List (1 .. 3) :=
     [Z_Fit'Access, Z_100'Access, Z_200'Access];

   --  Standalone aliased combo captions (nominal unconstrained String)
   D_0  : aliased constant String := "No Delay";
   D_3  : aliased constant String := "3s Delay";
   D_5  : aliased constant String := "5s Delay";
   D_10 : aliased constant String := "10s Delay";

   K_Red     : aliased constant String := "   Red";
   K_Amber   : aliased constant String := "   Amber";
   K_Cobalt  : aliased constant String := "   Cobalt";
   K_Emerald : aliased constant String := "   Emerald";
   K_Black   : aliased constant String := "   Black";

   function Delay_Model return Combo.Model is
      Def : Combo.Model;
   begin
      Def.Count := 4;
      Def.Choices (1) := (Caption => D_0'Access, Enabled => True);
      Def.Choices (2) := (Caption => D_3'Access, Enabled => True);
      Def.Choices (3) := (Caption => D_5'Access, Enabled => True);
      Def.Choices (4) := (Caption => D_10'Access, Enabled => True);
      return Def;
   end Delay_Model;

   function Ink_Model return Combo.Model is
      Def : Combo.Model;
   begin
      Def.Count := 5;
      Def.Choices (1) := (Caption => K_Red'Access, Enabled => True);
      Def.Choices (2) := (Caption => K_Amber'Access, Enabled => True);
      Def.Choices (3) := (Caption => K_Cobalt'Access, Enabled => True);
      Def.Choices (4) := (Caption => K_Emerald'Access, Enabled => True);
      Def.Choices (5) := (Caption => K_Black'Access, Enabled => True);
      return Def;
   end Ink_Model;

   --  Key chords for raised 3D Keycaps on buttons & status line
   Chord_Space  : constant Keys.Chord := (Modifiers => Keys.No_Modifiers, Pressed => Keys.Space);
   Chord_Ctrl_C : constant Keys.Chord :=
     (Modifiers => [Keys.Ctrl => True, others => False], Pressed => Keys.C);
   Chord_Ctrl_S : constant Keys.Chord :=
     (Modifiers => [Keys.Ctrl => True, others => False], Pressed => Keys.S);
   Chord_Ctrl_Z : constant Keys.Chord :=
     (Modifiers => [Keys.Ctrl => True, others => False], Pressed => Keys.Z);

   function Trim_Nat (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      return S (S'First + 1 .. S'Last);
   end Trim_Nat;

   function Delay_Index (Sec : Natural) return Positive is
     (case Sec is
         when 3  => 2,
         when 5  => 3,
         when 10 => 4,
         when others => 1);

   function Index_Delay (Idx : Positive) return Natural is
     (case Idx is
         when 2 => 3,
         when 3 => 5,
         when 4 => 10,
         when others => 0);

   procedure Set_Status (V : in out View_State; Msg : String) is
      L : constant Natural := Natural'Min (Msg'Length, V.Status_Text'Length);
   begin
      V.Status_Text := [others => ' '];
      if L > 0 then
         V.Status_Text (1 .. L) := Msg (Msg'First .. Msg'First + L - 1);
      end if;
      V.Status_Len := L;
   end Set_Status;

   procedure Initialize (V : out View_State; Seed_Demo : Boolean := True) is
      D_Def : constant Combo.Model := Delay_Model;
      I_Def : constant Combo.Model := Ink_Model;
   begin
      SM.Initialize (V.Model, Seed_Demo => Seed_Demo);
      V.Split_Pos := 0;
      V.Split_Sized := False;
      Combo.Set_Selection (V.Delay_State, D_Def, Delay_Index (V.Model.Delay_Sec));
      Combo.Set_Selection (V.Ink_State, I_Def, SM.Ink_Color'Pos (V.Model.Ink) + 1);
      V.Hovered_Row := 0;
      V.Dragging := False;
      V.Hist_Cols := (others => <>);
      V.Hist_Cols.Count := 3;
      V.Hist_Cols.Flexible := 3;
      V.Hist_Cols.Cell_Padding := 6;
      V.Hist_Cols.Width (1) := 56;
      V.Hist_Cols.Width (2) := 72;
      V.Hist_Cols.Width (3) := 92;
      V.Hist_Cols.Minimum (1) := 46;
      V.Hist_Cols.Minimum (2) := 58;
      V.Hist_Cols.Minimum (3) := 72;
      Set_Status (V, "Global: PrtSc / Super+Shift+4 / Super+Shift+S");
   end Initialize;

   ----------------------------------------------------------------------------
   --  Low-level fast pixel blitting & vector markup overlay helpers
   ----------------------------------------------------------------------------

   function Blend_Over (Bg, Fg : Unsigned_32) return Unsigned_32 is
      A : constant Unsigned_32 := Shift_Right (Fg, 24) and 16#FF#;
   begin
      if A = 255 then
         return Fg or 16#FF00_0000#;
      elsif A = 0 then
         return Bg;
      else
         declare
            Inv : constant Unsigned_32 := 255 - A;
            BR  : constant Unsigned_32 := Shift_Right (Bg, 16) and 16#FF#;
            BGc : constant Unsigned_32 := Shift_Right (Bg, 8) and 16#FF#;
            BB  : constant Unsigned_32 := Bg and 16#FF#;
            FR  : constant Unsigned_32 := Shift_Right (Fg, 16) and 16#FF#;
            FGc : constant Unsigned_32 := Shift_Right (Fg, 8) and 16#FF#;
            FB  : constant Unsigned_32 := Fg and 16#FF#;
            R   : constant Unsigned_32 := (FR * A + BR * Inv) / 255;
            G   : constant Unsigned_32 := (FGc * A + BGc * Inv) / 255;
            B   : constant Unsigned_32 := (FB * A + BB * Inv) / 255;
         begin
            return 16#FF00_0000# or Shift_Left (R, 16) or Shift_Left (G, 8) or B;
         end;
      end if;
   end Blend_Over;

   procedure Draw_Blended_Rect
     (C     : UI.Canvas;
      Rect  : UI.Rect;
      Color : Unsigned_32;
      Alpha : Unsigned_8)
   is
      X0 : constant Natural := Rect.x;
      Y0 : constant Natural := Rect.y;
      X1 : constant Natural := Natural'Min (C.width, Rect.x + Rect.w);
      Y1 : constant Natural := Natural'Min (C.height, Rect.y + Rect.h);
      Fill : constant UI.Color := UI.Color (Color);
   begin
      if Alpha = 0 or else X0 >= X1 or else Y0 >= Y1 then
         return;
      elsif Alpha = 255 then
         UI.Fill_Rect (C, Rect, Fill);
         return;
      end if;
      for Y in Y0 .. Y1 - 1 loop
         for X in X0 .. X1 - 1 loop
            UI.Blend_Pixel (C, X, Y, Fill, Alpha);
         end loop;
      end loop;
   end Draw_Blended_Rect;

   procedure Draw_Thick_Line
     (C      : UI.Canvas;
      X0, Y0 : Integer;
      X1, Y1 : Integer;
      Thick  : Positive;
      Col    : UI.Color)
   is
      DX    : constant Integer := abs (X1 - X0);
      DY    : constant Integer := abs (Y1 - Y0);
      Steps : constant Natural := Natural'Max (1, Natural'Max (DX, DY));
      Half  : constant Integer := Thick / 2;
   begin
      for S in 0 .. Steps loop
         declare
            PX : constant Integer := X0 + ((X1 - X0) * Integer (S)) / Integer (Steps);
            PY : constant Integer := Y0 + ((Y1 - Y0) * Integer (S)) / Integer (Steps);
         begin
            if PX - Half >= 0 and then PY - Half >= 0 then
               UI.Fill_Rect
                 (C,
                  (Natural (PX - Half), Natural (PY - Half), Thick, Thick),
                  Col);
            end if;
         end;
      end loop;
   end Draw_Thick_Line;

   procedure Draw_Arrow_Vector
     (C      : UI.Canvas;
      X0, Y0 : Integer;
      X1, Y1 : Integer;
      Col    : UI.Color)
   is
      DX   : constant Integer := X1 - X0;
      DY   : constant Integer := Y1 - Y0;
      Dist : constant Integer := Integer'Max (1, abs (DX) + abs (DY));
      UX   : constant Integer := (DX * 100) / Dist;
      UY   : constant Integer := (DY * 100) / Dist;
      PX   : constant Integer := -UY;
      PY   : constant Integer := UX;
      Head_Len : constant Integer := 18;
      Head_W   : constant Integer := 10;
      Base_X   : constant Integer := X1 - (UX * Head_Len) / 100;
      Base_Y   : constant Integer := Y1 - (UY * Head_Len) / 100;
      L_X      : constant Integer := Base_X + (PX * Head_W) / 100;
      L_Y      : constant Integer := Base_Y + (PY * Head_W) / 100;
      R_X      : constant Integer := Base_X - (PX * Head_W) / 100;
      R_Y      : constant Integer := Base_Y - (PY * Head_W) / 100;
   begin
      Draw_Thick_Line (C, X0, Y0, Base_X + (UX * 4) / 100, Base_Y + (UY * 4) / 100, 4, Col);
      for T in 0 .. 12 loop
         declare
            BX : constant Integer := L_X + ((R_X - L_X) * T) / 12;
            BY : constant Integer := L_Y + ((R_Y - L_Y) * T) / 12;
         begin
            Draw_Thick_Line (C, X1, Y1, BX, BY, 2, Col);
         end;
      end loop;
   end Draw_Arrow_Vector;

   procedure Draw_Dashed_Rect
     (C    : UI.Canvas;
      R    : UI.Rect;
      Col  : UI.Color)
   is
      Dash : constant Natural := 6;
      Gap  : constant Natural := 5;
      Step : constant Natural := Dash + Gap;
      X    : Natural := R.x;
      Y    : Natural := R.y;
   begin
      if R.w < 4 or else R.h < 4 then
         return;
      end if;
      while X < R.x + R.w loop
         declare
            W : constant Natural := Natural'Min (Dash, R.x + R.w - X);
         begin
            UI.Fill_Rect (C, (X, R.y, W, 1), Col);
            UI.Fill_Rect (C, (X, R.y + R.h - 1, W, 1), Col);
         end;
         X := X + Step;
      end loop;
      while Y < R.y + R.h loop
         declare
            H : constant Natural := Natural'Min (Dash, R.y + R.h - Y);
         begin
            UI.Fill_Rect (C, (R.x, Y, 1, H), Col);
            UI.Fill_Rect (C, (R.x + R.w - 1, Y, 1, H), Col);
         end;
         Y := Y + Step;
      end loop;
      --  4 crisp corner handles (7x7 white square with dark rim)
      declare
         HS   : constant Natural := 7;
         Half : constant Natural := 3;
         Corners : constant array (1 .. 4, 1 .. 2) of Natural :=
           [[R.x, R.y],
            [R.x + R.w - 1, R.y],
            [R.x, R.y + R.h - 1],
            [R.x + R.w - 1, R.y + R.h - 1]];
      begin
         for I in 1 .. 4 loop
            declare
               HX : constant Natural := (if Corners (I, 1) > Half then Corners (I, 1) - Half else 0);
               HY : constant Natural := (if Corners (I, 2) > Half then Corners (I, 2) - Half else 0);
            begin
               UI.Fill_Rect (C, (HX, HY, HS, HS), UI.Color (16#FF1E_252D#));
               UI.Fill_Rect (C, (HX + 1, HY + 1, HS - 2, HS - 2), UI.Color (16#FFFF_FFFF#));
            end;
         end loop;
      end;
   end Draw_Dashed_Rect;

   function Img_To_Scr_X (Img_R : UI.Rect; Img_W, IX : Natural) return Natural is
     (if Img_W = 0 then Img_R.x
      else Img_R.x + (IX * Img_R.w) / Img_W);

   function Img_To_Scr_Y (Img_R : UI.Rect; Img_H, IY : Natural) return Natural is
     (if Img_H = 0 then Img_R.y
      else Img_R.y + (IY * Img_R.h) / Img_H);

   function Scr_To_Img_X (Img_R : UI.Rect; Img_W, SX : Natural) return Natural is
   begin
      if Img_W = 0 or else Img_R.w = 0 or else SX <= Img_R.x then
         return 0;
      elsif SX >= Img_R.x + Img_R.w then
         return Img_W - 1;
      else
         return Natural'Min (Img_W - 1, ((SX - Img_R.x) * Img_W) / Img_R.w);
      end if;
   end Scr_To_Img_X;

   function Scr_To_Img_Y (Img_R : UI.Rect; Img_H, SY : Natural) return Natural is
   begin
      if Img_H = 0 or else Img_R.h = 0 or else SY <= Img_R.y then
         return 0;
      elsif SY >= Img_R.y + Img_R.h then
         return Img_H - 1;
      else
         return Natural'Min (Img_H - 1, ((SY - Img_R.y) * Img_H) / Img_R.h);
      end if;
   end Scr_To_Img_Y;

   procedure Draw_Annotation_Overlay
     (C     : UI.Canvas;
      Img_R : UI.Rect;
      Img_W : Natural;
      Img_H : Natural;
      Kind  : SM.Annotation_Kind;
      Ink   : SM.Ink_Color;
      X0, Y0, X1, Y1 : Natural)
   is
      SX0 : constant Natural := Img_To_Scr_X (Img_R, Img_W, X0);
      SY0 : constant Natural := Img_To_Scr_Y (Img_R, Img_H, Y0);
      SX1 : constant Natural := Img_To_Scr_X (Img_R, Img_W, X1);
      SY1 : constant Natural := Img_To_Scr_Y (Img_R, Img_H, Y1);
      LX  : constant Natural := Natural'Min (SX0, SX1);
      LY  : constant Natural := Natural'Min (SY0, SY1);
      RW  : constant Natural := Natural'Max (SX0, SX1) - LX;
      RH  : constant Natural := Natural'Max (SY0, SY1) - LY;
   begin
      case Kind is
         when SM.Ann_Highlight =>
            Draw_Blended_Rect (C, (LX, LY, Natural'Max (2, RW), Natural'Max (2, RH)),
                               16#FFFF_E44D#, 120);
         when SM.Ann_Box =>
            declare
               Col : constant UI.Color := UI.Color (SM.Ink_RGB (Ink));
               W   : constant Natural := Natural'Max (4, RW);
               H   : constant Natural := Natural'Max (4, RH);
            begin
               UI.Fill_Rect (C, (LX, LY, W, 2), Col);
               UI.Fill_Rect (C, (LX, LY + H - 2, W, 2), Col);
               UI.Fill_Rect (C, (LX, LY, 2, H), Col);
               UI.Fill_Rect (C, (LX + W - 2, LY, 2, H), Col);
            end;
         when SM.Ann_Redact =>
            declare
               W   : constant Natural := Natural'Max (8, RW);
               H   : constant Natural := Natural'Max (8, RH);
               Lbl : constant String := "REDACTED";
               LW  : constant Natural := UI.UI_Text_Width (Lbl);
            begin
               UI.Fill_Rect (C, (LX, LY, W, H), UI.Color (16#FF0C_0E12#));
               if W >= LW + 8 and then H >= UI.UI_Text_Height then
                  UI.Draw_UI_Text_Transparent
                    (C, LX + (W - LW) / 2, LY + (H - UI.UI_Text_Height) / 2,
                     Lbl, UI.Color (16#FFF4_F7FA#));
               end if;
            end;
         when SM.Ann_Arrow =>
            Draw_Arrow_Vector
              (C, Integer (SX0), Integer (SY0), Integer (SX1), Integer (SY1),
               UI.Color (SM.Ink_RGB (Ink)));
      end case;
   end Draw_Annotation_Overlay;

   ----------------------------------------------------------------------------
   --  Main Render
   ----------------------------------------------------------------------------

   procedure Render
     (V      : in out View_State;
      C      : CuBit.UI.Canvas;
      UI_St  : in out CuBit.UI.State.UI_State;
      Map    : in out CuBit.UI.Controls.Control_Map;
      Full   : CuBit.UI.Rect;
      Damage : CuBit.UI.Rect;
      Colors : CuBit.UI.Theme;
      Action : out View_Action)
   is
      Pad        : constant Natural := Metrics.Space_M;
      Bar_H      : constant Natural := 38;
      Status_H   : constant Natural := 24;
      Status_R   : constant UI.Rect :=
        (Full.x,
         (if Full.h > Status_H then Full.y + Full.h - Status_H else Full.y),
         Full.w,
         Natural'Min (Status_H, Full.h));
      Menu_Rect  : constant UI.Rect := (Full.x, Full.y, Full.w, Natural'Min (MENU_HEIGHT, Full.h));
      Work_H     : constant Natural :=
        (if Full.h > Status_H + Menu_Rect.h then Full.h - Status_H - Menu_Rect.h else 0);
      Root_V     : Stacks.VStack :=
        Stacks.Make_VStack ((X => Stacks.Layout_Coord (Full.x),
                             Y => Stacks.Layout_Coord (Full.y + Menu_Rect.h),
                             W => Stacks.Layout_Coord (Full.w),
                             H => Stacks.Layout_Coord (Work_H)),
                            Gap => 0);
      Menu_Def   : constant Menus.Model := Build_Menu_Model (V);

      Top_Bar_Box   : Stacks.Box;
      Body_Box      : Stacks.Box;
      Delay_Rect    : UI.Rect := (0, 0, 0, 0);
      Hover_Hint    : String (1 .. 96) := [others => ' '];
      Hover_Len     : Natural := 0;

      D_Def         : constant Combo.Model := Delay_Model;
      Popup_Open    : constant Boolean :=
        Combo.Is_Open (V.Delay_State) or else Menus.Is_Open (V.Menu_State);

      Left_Pane, Right_Pane : UI.Rect;
      Btn_R         : UI.Widget_Result;
      Active_Dam    : constant UI.Rect := Damage;

      procedure Note_Hint (Msg : String) is
         N : constant Natural := Natural'Min (Msg'Length, Hover_Hint'Length);
      begin
         Hover_Hint := [others => ' '];
         if N > 0 then
            Hover_Hint (1 .. N) := Msg (Msg'First .. Msg'First + N - 1);
         end if;
         Hover_Len := N;
      end Note_Hint;

      procedure Draw_Camera_Glyph (R : UI.Rect; Ink : UI.Color) is
         CX : constant Natural := R.x + (if R.w > 16 then (R.w - 16) / 2 else 0);
         CY : constant Natural := R.y + (if R.h > 12 then (R.h - 12) / 2 else 0);
      begin
         UI.Fill_Rect (C, (CX + 5, CY, 6, 2), Ink);
         UI.Stroke_Rect (C, (CX + 1, CY + 2, 14, 10), Ink, Ink);
         UI.Stroke_Rect (C, (CX + 5, CY + 4, 6, 6), Ink, Ink);
         UI.Fill_Rect (C, (CX + 7, CY + 6, 2, 2), Ink);
      end Draw_Camera_Glyph;

      procedure Draw_Save_Glyph (R : UI.Rect; Ink : UI.Color) is
         CX : constant Natural := R.x + (if R.w > 14 then (R.w - 14) / 2 else 0);
         CY : constant Natural := R.y + (if R.h > 14 then (R.h - 14) / 2 else 0);
      begin
         UI.Stroke_Rect (C, (CX, CY, 14, 14), Ink, Ink);
         UI.Fill_Rect (C, (CX + 3, CY + 1, 7, 5), Ink);
         UI.Stroke_Rect (C, (CX + 3, CY + 8, 8, 5), Ink, Ink);
      end Draw_Save_Glyph;

      procedure Draw_Tool_Glyph (Tool : SM.Markup_Tool; R : UI.Rect; Ink : UI.Color) is
         CX : constant Natural := R.x + (if R.w > 16 then (R.w - 16) / 2 else 0);
         CY : constant Natural := R.y + (if R.h > 16 then (R.h - 16) / 2 else 0);
      begin
         case Tool is
            when SM.Tool_Crop =>
               UI.Fill_Rect (C, (CX + 4, CY + 1, 2, 11), Ink);
               UI.Fill_Rect (C, (CX + 1, CY + 4, 11, 2), Ink);
               UI.Fill_Rect (C, (CX + 10, CY + 4, 2, 11), Ink);
               UI.Fill_Rect (C, (CX + 4, CY + 10, 11, 2), Ink);
            when SM.Tool_Arrow =>
               Draw_Thick_Line (C, Integer (CX + 2), Integer (CY + 13),
                                Integer (CX + 13), Integer (CY + 2), 2, Ink);
               UI.Fill_Rect (C, (CX + 7, CY + 2, 7, 2), Ink);
               UI.Fill_Rect (C, (CX + 12, CY + 2, 2, 7), Ink);
            when SM.Tool_Box =>
               UI.Stroke_Rect (C, (CX + 1, CY + 3, 14, 10), Ink, Ink);
               UI.Stroke_Rect (C, (CX + 2, CY + 4, 12, 8), Ink, Ink);
            when SM.Tool_Highlight =>
               UI.Fill_Rect (C, (CX + 1, CY + 4, 14, 8), UI.Color (16#FFF5_9E0B#));
               UI.Stroke_Rect (C, (CX + 1, CY + 4, 14, 8), Ink, Ink);
            when SM.Tool_Redact =>
               UI.Fill_Rect (C, (CX + 1, CY + 3, 14, 10), UI.Color (16#FF14_181F#));
               UI.Fill_Rect (C, (CX + 3, CY + 7, 10, 2), UI.Color (16#FFE2_E8F0#));
            when SM.Tool_Cutout_BG =>
               UI.Fill_Rect (C, (CX + 2, CY + 2, 6, 6), Ink);
               UI.Fill_Rect (C, (CX + 8, CY + 8, 6, 6), Ink);
               UI.Stroke_Rect (C, (CX + 2, CY + 2, 12, 12), Ink, Ink);
         end case;
      end Draw_Tool_Glyph;

      procedure Icon_Button
        (ID       : Ctrls.Control_ID;
         Rect     : UI.Rect;
         Selected : Boolean;
         Hint     : String;
         Clicked  : out Boolean)
      is
         Hot : constant Boolean :=
           not Popup_Open and then UI_St.pointer.enabled
           and then UI.Point_In_Rect (UI_St.pointer.x, UI_St.pointer.y, Rect);
         Act : Boolean := False;
         St  : UI.Button_Style;
      begin
         Ctrls.Add_Button (Map, ID, Rect, Active_Dam);
         Act := Ctrls.Is_Active (Map, ID);
         Clicked := not Popup_Open and then Ctrls.Take_Activated (Map, ID);
         if Hot then
            Note_Hint (Hint);
         end if;
         St := (if Act or else Selected then UI.Button_Pressed
                elsif Hot then UI.Button_Hot
                else UI.Button_Normal);
         UI.Draw_Button_Frame (C, Rect, Colors, St);
         if Selected and then Rect.h > 6 then
            UI.Fill_Rect (C, (Rect.x + 2, Rect.y + 3, 3, Rect.h - 6), Colors.accent);
         end if;
      end Icon_Button;
   begin
      Action := Action_None;
      UI.Fill_Rect (C, Full, Colors.face);

      -------------------------------------------------------------------------
      --  1. Single Clean Top Toolbar (Capture, Mode, Delay | Zoom, Copy, Save)
      -------------------------------------------------------------------------
      Stacks.Take_Top (Root_V, Stacks.Layout_Coord (Bar_H), Top_Bar_Box);
      declare
         Bar_R   : constant UI.Rect := Stacks.To_Rect (Top_Bar_Box);
         Inner   : constant UI.Rect :=
           (Bar_R.x + Pad, Bar_R.y + 5,
            (if Bar_R.w > 2 * Pad then Bar_R.w - 2 * Pad else 0), 28);
         Row_H   : Stacks.HStack := Stacks.Make_HStack (Stacks.To_Box (Inner), Gap => Metrics.Space_S);
         Slot    : Stacks.Box;
         Mode_I  : Natural := SM.Capture_Mode'Pos (V.Model.Mode);
         Mode_C  : Boolean := False;
         Zoom_I  : Natural := SM.Zoom_Mode'Pos (V.Model.Zoom);
         Zoom_C  : Boolean := False;
         Delay_W : constant Natural := Combo.Preferred_Width (D_Def, Min_Width => 88);
         Cap_W   : constant Natural := Widgets.Button_Width ("     Capture", Chord_Space) + 4;
         Icon_W  : constant Natural := 34;
         Hit_Btn : Boolean := False;
      begin
         Widgets.Toolbar (C, Bar_R, Colors);

         --  Primary Capture action with camera glyph
         Stacks.Take_Left (Row_H, Stacks.Layout_Coord (Cap_W), Slot);
         declare
            CR : constant UI.Rect := Stacks.To_Rect (Slot);
         begin
            Widgets.Button
              (C, UI_St, Map, ID_BTN_CAPTURE, CR, Active_Dam, Colors,
               "     Capture", Btn_R, hint => Chord_Space);
            Draw_Camera_Glyph ((CR.x + 6, CR.y, 16, CR.h), Colors.accent);
            if Btn_R.activated then
               Action := Action_Capture;
            end if;
         end;

         Stacks.Take_Left (Row_H, 210, Slot);
         Widgets.Segmented_Control
           (C, UI_St, Map, ID_MODE_BASE, Stacks.To_Rect (Slot), Active_Dam, Colors,
            Mode_Labels, Mode_I, Mode_C);
         if Mode_C and then Mode_I <= 2 then
            V.Model.Mode := SM.Capture_Mode'Val (Mode_I);
            Set_Status (V, "Capture mode: " & SM.Mode_Label (V.Model.Mode));
         end if;

         Stacks.Take_Left (Row_H, Stacks.Layout_Coord (Delay_W), Slot);
         Delay_Rect := Stacks.To_Rect (Slot);

         --  Right actions: crisp 3D icon buttons for Save & Copy + Zoom
         Stacks.Take_Right (Row_H, Stacks.Layout_Coord (Icon_W), Slot);
         declare
            SR : constant UI.Rect := Stacks.To_Rect (Slot);
         begin
            Icon_Button (ID_BTN_SAVE, SR, False, "Save QOI image [Ctrl+S]", Hit_Btn);
            Draw_Save_Glyph (SR, Colors.text);
            if Hit_Btn then
               Action := Action_Save_QOI;
            end if;
         end;

         Stacks.Take_Right (Row_H, Stacks.Layout_Coord (Icon_W), Slot);
         declare
            CR : constant UI.Rect := Stacks.To_Rect (Slot);
         begin
            Icon_Button (ID_BTN_COPY, CR, False, "Copy flattened frame to clipboard [Ctrl+C]", Hit_Btn);
            CuBit.UI.Icons.Draw
              (C, CR.x + (if CR.w > 16 then (CR.w - 16) / 2 else 0),
               CR.y + (if CR.h > 16 then (CR.h - 16) / 2 else 0),
               CuBit.UI.Icons.Copy);
            if Hit_Btn then
               Action := Action_Copy_Clipboard;
            end if;
         end;

         Stacks.Take_Right (Row_H, 168, Slot);
         Widgets.Segmented_Control
           (C, UI_St, Map, ID_ZOOM_BASE, Stacks.To_Rect (Slot), Active_Dam, Colors,
            Zoom_Labels, Zoom_I, Zoom_C);
         if Zoom_C and then Zoom_I <= 2 then
            V.Model.Zoom := SM.Zoom_Mode'Val (Zoom_I);
         end if;
      end;

      -------------------------------------------------------------------------
      --  2. Main Workspace: Compact Left Icon Tool Strip + Preview & Inspector
      -------------------------------------------------------------------------
      Body_Box := Stacks.Remaining_V (Root_V);
      declare
         Body_R     : constant UI.Rect := Stacks.To_Rect (Body_Box);
         Work_H_Box : Stacks.HStack :=
           Stacks.Make_HStack
             ((X => Stacks.Layout_Coord (Body_R.x + Pad),
               Y => Stacks.Layout_Coord (Body_R.y + Metrics.Space_S),
               W => Stacks.Layout_Coord (if Body_R.w > 2 * Pad then Body_R.w - 2 * Pad else 0),
               H => Stacks.Layout_Coord (if Body_R.h > 2 * Metrics.Space_S then Body_R.h - 2 * Metrics.Space_S else 0)),
              Gap => Metrics.Space_S);
         Rail_Box   : Stacks.Box;
         Main_Box   : Stacks.Box;
         Main_R     : UI.Rect;
      begin
         Stacks.Take_Left (Work_H_Box, 44, Rail_Box);
         declare
            Rail_R  : constant UI.Rect := Stacks.To_Rect (Rail_Box);
            Rail_In : UI.Rect;
            Rail_V  : Stacks.VStack;
            Btn_B   : Stacks.Box;
            Hit_B   : Boolean := False;
            type Tool_Hint_List is array (SM.Markup_Tool) of access constant String;
            H_Crop : aliased constant String := "Crop [1] — drag to select area, Enter to apply";
            H_Arr  : aliased constant String := "Arrow [2] — drag on canvas to point";
            H_Box  : aliased constant String := "Box [3] — drag to outline a region";
            H_Hlt  : aliased constant String := "Highlight [4] — drag translucent amber highlight";
            H_Red  : aliased constant String := "Redact [5] — drag permanent black redaction block";
            H_Cut  : aliased constant String := "Cutout BG [6] — click canvas background to make transparent";
            Hints  : constant Tool_Hint_List :=
              [SM.Tool_Crop      => H_Crop'Access,
               SM.Tool_Arrow     => H_Arr'Access,
               SM.Tool_Box       => H_Box'Access,
               SM.Tool_Highlight => H_Hlt'Access,
               SM.Tool_Redact    => H_Red'Access,
               SM.Tool_Cutout_BG => H_Cut'Access];
         begin
            Widgets.Panel (C, Rail_R, Colors, Rail_In, padding => 4);
            Rail_V := Stacks.Make_VStack (Stacks.To_Box (Rail_In), Gap => 5);

            for T in SM.Markup_Tool loop
               Stacks.Take_Top (Rail_V, 30, Btn_B);
               declare
                  BR : constant UI.Rect := Stacks.To_Rect (Btn_B);
                  ID : constant Ctrls.Control_ID := ID_TOOL_BASE + Ctrls.Control_ID (SM.Markup_Tool'Pos (T));
               begin
                  Icon_Button (ID, BR, V.Model.Tool = T, Hints (T).all, Hit_B);
                  Draw_Tool_Glyph (T, BR, (if V.Model.Tool = T then Colors.accent else Colors.text));
                  if Hit_B then
                     V.Model.Tool := T;
                     Set_Status (V, Hints (T).all);
                  end if;
               end;
            end loop;

            --  Separator before Ink Swatch / Undo / Clear
            Stacks.Take_Top (Rail_V, 6, Btn_B);
            declare
               Sep_R : constant UI.Rect := Stacks.To_Rect (Btn_B);
            begin
               UI.Fill_Rect (C, (Sep_R.x + 2, Sep_R.y + 3, (if Sep_R.w > 4 then Sep_R.w - 4 else 0), 1), Colors.shadow);
            end;

            --  Ink color swatch cycler button
            Stacks.Take_Top (Rail_V, 28, Btn_B);
            declare
               BR : constant UI.Rect := Stacks.To_Rect (Btn_B);
               SW : constant UI.Rect :=
                 (BR.x + 7, BR.y + 6,
                  (if BR.w > 14 then BR.w - 14 else 4),
                  (if BR.h > 12 then BR.h - 12 else 4));
            begin
               Icon_Button
                 (ID_BTN_INK, BR, False,
                  "Markup ink: " & SM.Ink_Label (V.Model.Ink) & " (click to cycle color)", Hit_B);
               UI.Fill_Rect (C, SW, UI.Color (SM.Ink_RGB (V.Model.Ink)));
               UI.Stroke_Rect (C, SW, Colors.darkShadow, Colors.highlight);
               if Hit_B then
                  V.Model.Ink :=
                    (if V.Model.Ink = SM.Ink_Color'Last then SM.Ink_Color'First
                     else SM.Ink_Color'Succ (V.Model.Ink));
                  Set_Status (V, "Markup ink: " & SM.Ink_Label (V.Model.Ink));
               end if;
            end;

            --  Undo icon button
            Stacks.Take_Top (Rail_V, 28, Btn_B);
            declare
               BR : constant UI.Rect := Stacks.To_Rect (Btn_B);
            begin
               Icon_Button (ID_BTN_UNDO, BR, False, "Undo last annotation [Ctrl+Z]", Hit_B);
               CuBit.UI.Icons.Draw
                 (C, BR.x + (if BR.w > 16 then (BR.w - 16) / 2 else 0),
                  BR.y + (if BR.h > 16 then (BR.h - 16) / 2 else 0),
                  CuBit.UI.Icons.Go_Back);
               if Hit_B then
                  declare
                     Undone : Boolean := False;
                  begin
                     SM.Undo_Annotation (V.Model, Undone);
                     Set_Status (V, (if Undone then "Undid last annotation" else "Nothing to undo"));
                  end;
               end if;
            end;

            --  Clear all annotations icon button
            Stacks.Take_Top (Rail_V, 28, Btn_B);
            declare
               BR : constant UI.Rect := Stacks.To_Rect (Btn_B);
            begin
               Icon_Button (ID_BTN_CLEAR, BR, False, "Clear all annotations", Hit_B);
               CuBit.UI.Icons.Draw
                 (C, BR.x + (if BR.w > 16 then (BR.w - 16) / 2 else 0),
                  BR.y + (if BR.h > 16 then (BR.h - 16) / 2 else 0),
                  CuBit.UI.Icons.Trash);
               if Hit_B then
                  SM.Clear_Annotations (V.Model);
                  Set_Status (V, "Cleared all annotations");
               end if;
            end;
         end;

         Main_Box := Stacks.Remaining_H (Work_H_Box);
         Main_R := Stacks.To_Rect (Main_Box);
         if not V.Split_Sized and then Main_R.w > 400 then
            V.Split_Pos := (Main_R.w * 72) / 100;
            V.Split_Sized := True;
         end if;
         Widgets.Split_Pane
           (C, UI_St, Map, ID_SPLIT_MAIN, Main_R, Active_Dam, Colors,
            vertical => True, position => V.Split_Pos,
            first => Left_Pane, second => Right_Pane, minFirst => 420, minSecond => 240);
      end;

      -------------------------------------------------------------------------
      --  3A. Left Pane: Dark-Slate Preview & Markup Canvas
      -------------------------------------------------------------------------
      declare
         Well_R : constant UI.Rect := Left_Pane;
         Inner  : constant UI.Rect :=
           (Well_R.x + 2, Well_R.y + 2,
            (if Well_R.w > 4 then Well_R.w - 4 else 0),
            (if Well_R.h > 4 then Well_R.h - 4 else 0));
         Surf_Hover : Boolean := False;
      begin
         V.Canvas_Rect := Inner;
         UI.Fill_Rect (C, Well_R, UI.Color (16#FF2A_323C#));
         UI.Stroke_Rect (C, Well_R, Colors.edge, Colors.highlight);
         if Inner.w > 4 and then Inner.h > 4 then
            UI.Stroke_Rect (C, (Well_R.x + 1, Well_R.y + 1, Well_R.w - 2, Well_R.h - 2),
                            UI.Color (16#FF1C_222A#), UI.Color (16#FF43_4E5C#));
         end if;

         if V.Model.Has_Image and then V.Model.Img_W > 0 and then V.Model.Img_H > 0
           and then Inner.w > 24 and then Inner.h > 24
         then
            declare
               Pad_C  : constant Natural := 18;
               AvailW : constant Natural := Inner.w - 2 * Pad_C;
               AvailH : constant Natural := Inner.h - 2 * Pad_C;
               Draw_W : Natural := V.Model.Img_W;
               Draw_H : Natural := V.Model.Img_H;
               DX, DY : Natural;
               Img_R  : UI.Rect;
            begin
               case V.Model.Zoom is
                  when SM.Zoom_Fit =>
                     if Draw_W * AvailH > AvailW * Draw_H then
                        Draw_W := AvailW;
                        Draw_H := Natural'Max (1, (V.Model.Img_H * AvailW) / V.Model.Img_W);
                     else
                        Draw_H := AvailH;
                        Draw_W := Natural'Max (1, (V.Model.Img_W * AvailH) / V.Model.Img_H);
                     end if;
                  when SM.Zoom_100 =>
                     Draw_W := Natural'Min (AvailW, V.Model.Img_W);
                     Draw_H := Natural'Min (AvailH, V.Model.Img_H);
                  when SM.Zoom_200 =>
                     Draw_W := Natural'Min (AvailW, V.Model.Img_W * 2);
                     Draw_H := Natural'Min (AvailH, V.Model.Img_H * 2);
               end case;
               DX := Inner.x + (Inner.w - Draw_W) / 2;
               DY := Inner.y + (Inner.h - Draw_H) / 2;
               Img_R := (DX, DY, Draw_W, Draw_H);
               V.Img_Draw_Rect := Img_R;

               UI.Fill_Rect
                 (C, (DX - 2, DY - 2, Draw_W + 4, Draw_H + 4),
                  UI.Color (16#FF1A_2028#));

               --  Ultra-fast scanline blit with fixed-point scaling & checkerboard alpha
               declare
                  Fast_Direct : constant Boolean :=
                    C.addr /= System.Null_Address
                    and then C.densityNumerator = 1
                    and then C.densityDenominator = 1
                    and then C.originX = 0
                    and then C.originY = 0
                    and then DX + Draw_W <= C.width
                    and then DY + Draw_H <= C.height
                    and then not C.clipEnabled;
                  Step_X : constant Unsigned_32 :=
                    Shift_Left (Unsigned_32 (V.Model.Img_W), 16) / Unsigned_32 (Draw_W);
                  Step_Y : constant Unsigned_32 :=
                    Shift_Left (Unsigned_32 (V.Model.Img_H), 16) / Unsigned_32 (Draw_H);
                  Src_Y_FP : Unsigned_32 := 0;
               begin
                  if Fast_Direct then
                     for SY in 0 .. Draw_H - 1 loop
                        declare
                           IY      : constant Natural :=
                             Natural'Min (V.Model.Img_H - 1, Natural (Shift_Right (Src_Y_FP, 16)));
                           Row_Off : constant Natural := IY * V.Model.Img_W;
                           Chk_Y   : constant Natural := (SY / 8) mod 2;
                           Row_Addr : constant System.Address :=
                             C.addr + System.Storage_Elements.Storage_Offset ((DY + SY) * C.pitch + DX * 4);
                           type Scanline is array (0 .. Draw_W - 1) of Unsigned_32;
                           Dst : Scanline with Import, Address => Row_Addr;
                           Src_X_FP : Unsigned_32 := 0;
                        begin
                           if not V.Model.BG_Cutout_Done then
                              for SX in 0 .. Draw_W - 1 loop
                                 Dst (SX) := V.Model.Pixels (Row_Off + Natural (Shift_Right (Src_X_FP, 16)));
                                 Src_X_FP := Src_X_FP + Step_X;
                              end loop;
                           else
                              for SX in 0 .. Draw_W - 1 loop
                                 declare
                                    Pix : constant Unsigned_32 :=
                                      V.Model.Pixels (Row_Off + Natural (Shift_Right (Src_X_FP, 16)));
                                    A   : constant Unsigned_32 := Shift_Right (Pix, 24) and 16#FF#;
                                 begin
                                    if A = 255 then
                                       Dst (SX) := Pix;
                                    else
                                       declare
                                          Chk : constant Unsigned_32 :=
                                            (if ((SX / 8) + Chk_Y) mod 2 = 0
                                             then 16#FFD8_DFE7# else 16#FFBC_C6D2#);
                                       begin
                                          Dst (SX) := (if A = 0 then Chk else Blend_Over (Chk, Pix));
                                       end;
                                    end if;
                                 end;
                                 Src_X_FP := Src_X_FP + Step_X;
                              end loop;
                           end if;
                        end;
                        Src_Y_FP := Src_Y_FP + Step_Y;
                     end loop;
                  else
                     for SY in 0 .. Draw_H - 1 loop
                        declare
                           IY      : constant Natural :=
                             Natural'Min (V.Model.Img_H - 1, (SY * V.Model.Img_H) / Draw_H);
                           Row_Off : constant Natural := IY * V.Model.Img_W;
                           Chk_Y   : constant Natural := (SY / 8) mod 2;
                           Scr_Y   : constant Natural := DY + SY;
                        begin
                           for SX in 0 .. Draw_W - 1 loop
                              declare
                                 IX      : constant Natural :=
                                   Natural'Min (V.Model.Img_W - 1, (SX * V.Model.Img_W) / Draw_W);
                                 Pix     : constant Unsigned_32 := V.Model.Pixels (Row_Off + IX);
                                 A       : constant Unsigned_32 := Shift_Right (Pix, 24) and 16#FF#;
                                 Out_Pix : Unsigned_32;
                              begin
                                 if A = 255 then
                                    Out_Pix := Pix;
                                 else
                                    declare
                                       Chk : constant Unsigned_32 :=
                                         (if ((SX / 8) + Chk_Y) mod 2 = 0
                                          then 16#FFD8_DFE7# else 16#FFBC_C6D2#);
                                    begin
                                       Out_Pix := (if A = 0 then Chk else Blend_Over (Chk, Pix));
                                    end;
                                 end if;
                                 UI.Set_Pixel (C, DX + SX, Scr_Y, UI.Color (Out_Pix));
                              end;
                           end loop;
                        end;
                     end loop;
                  end if;
               end;

               --  Non-destructive annotations overlay
               for I in 1 .. V.Model.Ann_Count loop
                  declare
                     A : SM.Annotation renames V.Model.Annotations (I);
                  begin
                     if A.Active then
                        Draw_Annotation_Overlay
                          (C, Img_R, V.Model.Img_W, V.Model.Img_H,
                           A.Kind, A.Ink, A.X0, A.Y0, A.X1, A.Y1);
                     end if;
                  end;
               end loop;

               --  Live drag rubber-band preview
               if V.Dragging then
                  case V.Model.Tool is
                     when SM.Tool_Arrow =>
                        Draw_Annotation_Overlay
                          (C, Img_R, V.Model.Img_W, V.Model.Img_H,
                           SM.Ann_Arrow, V.Model.Ink,
                           V.Drag_Start_X, V.Drag_Start_Y, V.Drag_Cur_X, V.Drag_Cur_Y);
                     when SM.Tool_Box =>
                        Draw_Annotation_Overlay
                          (C, Img_R, V.Model.Img_W, V.Model.Img_H,
                           SM.Ann_Box, V.Model.Ink,
                           V.Drag_Start_X, V.Drag_Start_Y, V.Drag_Cur_X, V.Drag_Cur_Y);
                     when SM.Tool_Highlight =>
                        Draw_Annotation_Overlay
                          (C, Img_R, V.Model.Img_W, V.Model.Img_H,
                           SM.Ann_Highlight, V.Model.Ink,
                           V.Drag_Start_X, V.Drag_Start_Y, V.Drag_Cur_X, V.Drag_Cur_Y);
                     when SM.Tool_Redact =>
                        Draw_Annotation_Overlay
                          (C, Img_R, V.Model.Img_W, V.Model.Img_H,
                           SM.Ann_Redact, V.Model.Ink,
                           V.Drag_Start_X, V.Drag_Start_Y, V.Drag_Cur_X, V.Drag_Cur_Y);
                     when SM.Tool_Crop | SM.Tool_Cutout_BG =>
                        null;
                  end case;
               end if;

               --  Active dashed crop selection frame + dimension pill badge
               if V.Model.Has_Crop and then V.Model.Crop.W >= 8 and then V.Model.Crop.H >= 8 then
                  declare
                     CX0 : constant Natural := Img_To_Scr_X (Img_R, V.Model.Img_W, V.Model.Crop.X);
                     CY0 : constant Natural := Img_To_Scr_Y (Img_R, V.Model.Img_H, V.Model.Crop.Y);
                     CX1 : constant Natural :=
                       Img_To_Scr_X (Img_R, V.Model.Img_W, V.Model.Crop.X + V.Model.Crop.W);
                     CY1 : constant Natural :=
                       Img_To_Scr_Y (Img_R, V.Model.Img_H, V.Model.Crop.Y + V.Model.Crop.H);
                     CR  : constant UI.Rect :=
                       (CX0, CY0, Natural'Max (4, CX1 - CX0), Natural'Max (4, CY1 - CY0));
                     Dim_Str : constant String :=
                       Trim_Nat (V.Model.Crop.W) & " x " & Trim_Nat (V.Model.Crop.H) & " px";
                     Pill_W  : constant Natural := UI.UI_Text_Width (Dim_Str) + 14;
                     Pill_H  : constant Natural := UI.UI_Text_Height + 6;
                     Pill_Y  : constant Natural :=
                       (if CY0 > Inner.y + Pill_H + 8 then CY0 - Pill_H - 8 else CY0 + 6);
                  begin
                     Draw_Dashed_Rect (C, CR, UI.Color (16#FFF2_F6FA#));
                     UI.Fill_Rect (C, (CX0, Pill_Y, Pill_W, Pill_H), UI.Color (16#FFF4_F7FA#));
                     UI.Stroke_Rect (C, (CX0, Pill_Y, Pill_W, Pill_H),
                                     UI.Color (16#FF94_A3B8#), UI.Color (16#FF47_5569#));
                     UI.Draw_UI_Text_Transparent
                       (C, CX0 + 7, Pill_Y + 3, Dim_Str, UI.Color (16#FF1E_293B#));
                  end;
               end if;

               --  Interactive pointer surface for drawing / magic wand
               Ctrls.Add_Surface (Map, ID_CANVAS_SURF, Img_R);
               Surf_Hover := UI.Point_In_Rect (UI_St.pointer.x, UI_St.pointer.y, Img_R);
               if not Popup_Open then
                  declare
                     IX : constant Natural := Scr_To_Img_X (Img_R, V.Model.Img_W, UI_St.pointer.x);
                     IY : constant Natural := Scr_To_Img_Y (Img_R, V.Model.Img_H, UI_St.pointer.y);
                  begin
                     if Surf_Hover and then UI_St.pointer.pressed then
                        if V.Model.Tool = SM.Tool_Cutout_BG then
                           declare
                              Pct : Natural := 0;
                           begin
                              SM.Magic_Wand_Remove_At (V.Model, IX, IY, Pct);
                              Set_Status (V, "Magic wand cutout: " & Trim_Nat (Pct) & "% transparent");
                              Action := Action_Publish_Outlet;
                           end;
                        else
                           V.Dragging := True;
                           V.Drag_Start_X := IX;
                           V.Drag_Start_Y := IY;
                           V.Drag_Cur_X := IX;
                           V.Drag_Cur_Y := IY;
                        end if;
                     elsif V.Dragging and then UI_St.pointer.down then
                        V.Drag_Cur_X := IX;
                        V.Drag_Cur_Y := IY;
                        if V.Model.Tool = SM.Tool_Crop then
                           declare
                              X0 : constant Natural := Natural'Min (V.Drag_Start_X, V.Drag_Cur_X);
                              Y0 : constant Natural := Natural'Min (V.Drag_Start_Y, V.Drag_Cur_Y);
                              W  : constant Natural := Natural'Max (V.Drag_Start_X, V.Drag_Cur_X) - X0;
                              H  : constant Natural := Natural'Max (V.Drag_Start_Y, V.Drag_Cur_Y) - Y0;
                           begin
                              if W >= 16 and then H >= 16 then
                                 SM.Set_Crop (V.Model, (X0, Y0, W, H));
                              end if;
                           end;
                        end if;
                     elsif V.Dragging and then UI_St.pointer.released then
                        V.Dragging := False;
                        case V.Model.Tool is
                           when SM.Tool_Arrow =>
                              SM.Add_Annotation (V.Model, SM.Ann_Arrow, V.Model.Ink,
                                                 V.Drag_Start_X, V.Drag_Start_Y, IX, IY);
                           when SM.Tool_Box =>
                              SM.Add_Annotation (V.Model, SM.Ann_Box, V.Model.Ink,
                                                 V.Drag_Start_X, V.Drag_Start_Y, IX, IY);
                           when SM.Tool_Highlight =>
                              SM.Add_Annotation (V.Model, SM.Ann_Highlight, V.Model.Ink,
                                                 V.Drag_Start_X, V.Drag_Start_Y, IX, IY);
                           when SM.Tool_Redact =>
                              SM.Add_Annotation (V.Model, SM.Ann_Redact, V.Model.Ink,
                                                 V.Drag_Start_X, V.Drag_Start_Y, IX, IY);
                           when SM.Tool_Crop | SM.Tool_Cutout_BG =>
                              null;
                        end case;
                     end if;
                  end;
               end if;
            end;
         end if;
      end;

      -------------------------------------------------------------------------
      --  3B. Right Pane: Capture Details + Recent Captures Inspector
      -------------------------------------------------------------------------
      declare
         Side_V   : Stacks.VStack :=
           Stacks.Make_VStack (Stacks.To_Box (Right_Pane), Gap => Metrics.Space_M);
         Det_Box  : Stacks.Box;
         Hist_Box : Stacks.Box;
         Det_In   : UI.Rect;
         Hist_In  : UI.Rect;
      begin
         Stacks.Take_Top (Side_V, 214, Det_Box);
         Widgets.Group_Box
           (C, Stacks.To_Rect (Det_Box), Colors, "Capture Details", Det_In, padding => 10);
         declare
            DV     : Stacks.VStack :=
              Stacks.Make_VStack (Stacks.To_Box (Det_In), Gap => 6);
            Row    : Stacks.Box;
            Row_H  : constant Natural := 20;
            Dim_S  : constant String :=
              Trim_Nat (V.Model.Img_W) & " x " & Trim_Nat (V.Model.Img_H) & " px";
            Ann_S  : constant String :=
              (if V.Model.Ann_Count = 0 then "None"
               else Trim_Nat (V.Model.Ann_Count) & " active (vector)");
            BG_S   : constant String :=
              (if V.Model.BG_Cutout_Done
               then "Cutout (" & Trim_Nat (V.Model.Transparent_Pct) & "%)"
               else "Opaque");
            Pol_S  : constant String :=
              (if V.Model.Shielded_Policy then "Redacted" else "Standard");
         begin
            Stacks.Take_Top (DV, Stacks.Layout_Coord (Row_H), Row);
            Widgets.Key_Value (C, Stacks.To_Rect (Row), Colors, "Dimensions:", Dim_S);

            Stacks.Take_Top (DV, Stacks.Layout_Coord (Row_H), Row);
            Widgets.Key_Value (C, Stacks.To_Rect (Row), Colors, "Mode:",
                               SM.Mode_Label (V.Model.Mode) & " Capture");

            Stacks.Take_Top (DV, Stacks.Layout_Coord (Row_H), Row);
            Widgets.Key_Value (C, Stacks.To_Rect (Row), Colors, "Annotations:", Ann_S);

            Stacks.Take_Top (DV, Stacks.Layout_Coord (Row_H), Row);
            Widgets.Key_Value (C, Stacks.To_Rect (Row), Colors, "Background:", BG_S);

            Stacks.Take_Top (DV, Stacks.Layout_Coord (Row_H), Row);
            Widgets.Key_Value (C, Stacks.To_Rect (Row), Colors, "Trust Policy:", Pol_S);

            Stacks.Take_Top (DV, 6, Row);
            Stacks.Take_Top (DV, 30, Row);
            declare
               BR   : constant UI.Rect := Stacks.To_Rect (Row);
               Half : constant Natural := (if BR.w > 8 then (BR.w - 8) / 2 else BR.w);
               B1   : constant UI.Rect := (BR.x, BR.y, Half, BR.h);
               B2   : constant UI.Rect := (BR.x + Half + 8, BR.y, BR.w - Half - 8, BR.h);
               BG_L : constant String :=
                 (if V.Model.BG_Cutout_Done then "Restore BG" else "Auto Cutout BG");
            begin
               Widgets.Button (C, UI_St, Map, ID_INS_AUTO_BG, B1, Active_Dam, Colors, BG_L, Btn_R);
               if Btn_R.activated then
                  if V.Model.BG_Cutout_Done then
                     SM.Restore_Background (V.Model);
                     Set_Status (V, "Restored original opaque background");
                  else
                     declare
                        Pct : Natural := 0;
                     begin
                        SM.Auto_Remove_Background (V.Model, Pct);
                        Set_Status (V, "Smart background cutout: " & Trim_Nat (Pct) & "% transparent alpha");
                     end;
                  end if;
                  Action := Action_Publish_Outlet;
               end if;

               if V.Model.Has_Crop then
                  Widgets.Button (C, UI_St, Map, ID_INS_CROP, B2, Active_Dam, Colors, "Apply Crop", Btn_R);
                  if Btn_R.activated then
                     declare
                        OK : Boolean := False;
                     begin
                        SM.Apply_Crop (V.Model, OK);
                        if OK then
                           Set_Status (V, "Cropped to " & Trim_Nat (V.Model.Img_W) & " x "
                                       & Trim_Nat (V.Model.Img_H) & " px");
                           Action := Action_Publish_Outlet;
                        end if;
                     end;
                  end if;
               else
                  Widgets.Disabled_Button (C, B2, Colors, "Apply Crop");
               end if;
            end;
         end;

         --  Bottom Group_Box: Recent Captures (CuBit.UI.Tables)
         Hist_Box := Stacks.Remaining_V (Side_V);
         Widgets.Group_Box
           (C, Stacks.To_Rect (Hist_Box), Colors, "Recent Captures", Hist_In, padding => 8);
         declare
            Header_H : constant Natural := 24;
            Row_H    : constant Natural := 26;
            H_Rect   : constant UI.Rect :=
              (Hist_In.x, Hist_In.y, Hist_In.w, Natural'Min (Header_H, Hist_In.h));
            R_Area   : constant UI.Rect :=
              (Hist_In.x, Hist_In.y + H_Rect.h, Hist_In.w,
               (if Hist_In.h > H_Rect.h then Hist_In.h - H_Rect.h else 0));
            Right_F  : constant Tables.Column_Flags := [3 => True, others => False];
            Hover_S  : Boolean := False;

            function Col_Title (Col : Tables.Column_Index) return String is
              (case Col is when 1 => "Time", when 2 => "Mode", when others => "Size");
            procedure Draw_Hdr is new Tables.Columns_Header (Col_Title);
         begin
            UI.Fill_Rect (C, Hist_In, Colors.field);
            UI.Stroke_Rect (C, Hist_In, Colors.edge, Colors.highlight);

            Draw_Hdr (C, UI_St, Map, ID_HIST_COL, H_Rect, Active_Dam, Colors,
                      V.Hist_Cols, Right_Aligned => Right_F);

            Ctrls.Add_Surface (Map, ID_HIST_SURF, R_Area);
            Hover_S := UI.Point_In_Rect (UI_St.pointer.x, UI_St.pointer.y, R_Area);
            V.Hovered_Row := 0;
            if Hover_S and then R_Area.h > 0 and then UI_St.pointer.y >= R_Area.y then
               declare
                  Idx : constant Natural := ((UI_St.pointer.y - R_Area.y) / Row_H) + 1;
               begin
                  if Idx >= 1 and then Idx <= V.Model.History_Count then
                     V.Hovered_Row := Idx;
                     if UI_St.pointer.pressed and then not Popup_Open then
                        V.Model.Selected_Hist := Idx;
                        V.Model.Mode := V.Model.History (Idx).Mode;
                        Set_Status
                          (V,
                           "Selected history #" & Trim_Nat (V.Model.History (Idx).Id)
                           & " (" & SM.Mode_Label (V.Model.History (Idx).Mode) & ")");
                     end if;
                  end if;
               end;
            end if;

            for I in 1 .. V.Model.History_Count loop
               exit when (I - 1) * Row_H + Row_H > R_Area.h;
               declare
                  H    : SM.History_Entry renames V.Model.History (I);
                  RBox : constant UI.Rect := (R_Area.x, R_Area.y + (I - 1) * Row_H, R_Area.w, Row_H);
                  Sel  : constant Boolean := (I = V.Model.Selected_Hist);
                  function Cell (Col : Tables.Column_Index) return String is
                    (case Col is
                        when 1 => H.Time_Str (1 .. H.Time_Len),
                        when 2 => (if H.BG_Removed then "Cutout" else SM.Mode_Label (H.Mode)),
                        when others => Trim_Nat (H.Width) & "x" & Trim_Nat (H.Height));
                  function Ink (Col : Tables.Column_Index; Default : UI.Color) return UI.Color is
                    (if Sel then Default
                     elsif Col = 1 then Colors.muted
                     else Default);
                  procedure Draw_Row is new Tables.Draw_Columns_Row (Cell, Ink);
               begin
                  Draw_Row (C, RBox, Colors, V.Hist_Cols, Sel, I = V.Hovered_Row, Right_Aligned => Right_F);
               end;
            end loop;
         end;
      end;

      -------------------------------------------------------------------------
      --  4. Bottom Status Line (CuBit.UI.Status_Lines with raised keycaps)
      -------------------------------------------------------------------------
      declare
         Line : SL.Line;
         Lead : constant String :=
           (if Hover_Len > 0 then Hover_Hint (1 .. Hover_Len)
            else V.Status_Text (1 .. V.Status_Len));
      begin
         SL.Clear (Line);
         SL.Add_Hint (Line, Chord_Space, "capture");
         SL.Add_Hint (Line, Chord_Ctrl_C, "copy");
         SL.Add_Hint (Line, Chord_Ctrl_S, "save");
         SL.Add_Hint (Line, Chord_Ctrl_Z, "undo");
         SL.Draw (C, Status_R, Colors, Lead, Line,
                  Trim_Nat (V.Model.Img_W) & " x " & Trim_Nat (V.Model.Img_H) & " px");
      end;

      -------------------------------------------------------------------------
      --  5. Overlays (drawn last so Combo_Boxes & Menu popups float cleanly above)
      -------------------------------------------------------------------------
      Combo.Draw
        (C, Map, V.Delay_State, D_Def, ID_DELAY_COMBO, Delay_Rect, Colors,
         Focused => False, Enabled => True);

      Menus.Draw
        (C, Map, V.Menu_State, Menu_Def, ID_MENU_BASE, Menu_Rect, Colors,
         Popup_Width => Menus.Required_Width (Menu_Def));
   end Render;

   procedure Handle_Pointer
     (V       : in out View_State;
      Map     : in out CuBit.UI.Controls.Control_Map;
      Target  : CuBit.UI.Controls.Control_ID;
      PAction : CuBit.UI.Controls.Pointer_Action;
      Handled : out Boolean;
      Action  : out View_Action)
   is
      D_Def : constant Combo.Model := Delay_Model;
      I_Def : constant Combo.Model := Ink_Model;
      Chg   : Boolean := False;
      Hnd   : Boolean := False;
   begin
      Handled := False;
      Action := Action_None;

      if Menus.Is_Open (V.Menu_State) or else Menus.Is_Menu_Control (ID_MENU_BASE, Target) then
         declare
            M_Def  : constant Menus.Model := Build_Menu_Model (V);
            Cmd    : Natural := 0;
            M_Hand : Boolean := False;
            Undone : Boolean := False;
            OK     : Boolean := False;
            Pct    : Natural := 0;
         begin
            Menus.Handle_Pointer (V.Menu_State, M_Def, Map, ID_MENU_BASE, Target, PAction, Cmd, M_Hand);
            if M_Hand then
               case Cmd is
                  when CMD_CAPTURE => Action := Action_Capture;
                  when CMD_COPY    => Action := Action_Copy_Clipboard;
                  when CMD_SAVE    => Action := Action_Save_QOI;
                  when CMD_CLOSE   => Action := Action_Close;
                  when CMD_UNDO    => SM.Undo_Annotation (V.Model, Undone);
                  when CMD_CLEAR   => SM.Clear_Annotations (V.Model); Set_Status (V, "Cleared annotations");
                  when CMD_CUTOUT  =>
                     if V.Model.BG_Cutout_Done then SM.Restore_Background (V.Model);
                     else SM.Auto_Remove_Background (V.Model, Pct); end if;
                     Action := Action_Publish_Outlet;
                  when CMD_CROP    => SM.Apply_Crop (V.Model, OK);
                  when CMD_Z_FIT   => V.Model.Zoom := SM.Zoom_Fit;
                  when CMD_Z_100   => V.Model.Zoom := SM.Zoom_100;
                  when CMD_Z_200   => V.Model.Zoom := SM.Zoom_200;
                  when others      => null;
               end case;
               Handled := True;
               return;
            end if;
         end;
      end if;

      if Combo.Is_Open (V.Delay_State) or else Combo.Is_Combo_Control (ID_DELAY_COMBO, Target) then
         Combo.Handle_Pointer (V.Delay_State, D_Def, Map, ID_DELAY_COMBO, Target, PAction, Chg, Hnd);
         if Chg then
            declare
               Sel : constant Natural := Combo.Selection (V.Delay_State);
            begin
               if Sel >= 1 and then Sel <= 4 then
                  V.Model.Delay_Sec := Index_Delay (Sel);
                  Set_Status (V, "Capture timer: " & D_Def.Choices (Sel).Caption.all);
               end if;
            end;
         end if;
         if Hnd then
            Handled := True;
            return;
         end if;
      end if;

      if Combo.Is_Open (V.Ink_State) or else Combo.Is_Combo_Control (ID_INK_COMBO, Target) then
         Combo.Handle_Pointer (V.Ink_State, I_Def, Map, ID_INK_COMBO, Target, PAction, Chg, Hnd);
         if Chg then
            declare
               Sel : constant Natural := Combo.Selection (V.Ink_State);
            begin
               if Sel >= 1 and then Sel <= 5 then
                  V.Model.Ink := SM.Ink_Color'Val (Sel - 1);
                  Set_Status (V, "Markup ink: " & SM.Ink_Label (V.Model.Ink));
               end if;
            end;
         end if;
         if Hnd then
            Handled := True;
            return;
         end if;
      end if;
   end Handle_Pointer;

   procedure Handle_Key
     (V       : in out View_State;
      Key     : CuBit.Keys.Key;
      Mods    : CuBit.Keys.Modifier_Set;
      Handled : out Boolean;
      Action  : out View_Action)
   is
      Ctrl : constant Boolean := Mods (Keys.Ctrl);
   begin
      Handled := False;
      Action := Action_None;

      if Ctrl and then not Mods (Keys.Alt) and then not Mods (Keys.Shift) and then Key = Keys.Q then
         Action := Action_Close;
         Handled := True;
         return;
      end if;

      declare
         M_Def  : constant Menus.Model := Build_Menu_Model (V);
         Cmd    : Natural := 0;
         M_Hand : Boolean := False;
         Undone : Boolean := False;
         OK     : Boolean := False;
         Pct    : Natural := 0;
      begin
         Menus.Handle_Chord (V.Menu_State, M_Def, (Pressed => Key, Modifiers => Mods), Cmd, M_Hand);
         if M_Hand then
            case Cmd is
               when CMD_CAPTURE => Action := Action_Capture;
               when CMD_COPY    => Action := Action_Copy_Clipboard;
               when CMD_SAVE    => Action := Action_Save_QOI;
               when CMD_CLOSE   => Action := Action_Close;
               when CMD_UNDO    => SM.Undo_Annotation (V.Model, Undone);
               when CMD_CLEAR   => SM.Clear_Annotations (V.Model);
               when CMD_CUTOUT  =>
                  if V.Model.BG_Cutout_Done then SM.Restore_Background (V.Model);
                  else SM.Auto_Remove_Background (V.Model, Pct); end if;
                  Action := Action_Publish_Outlet;
               when CMD_CROP    => SM.Apply_Crop (V.Model, OK);
               when CMD_Z_FIT   => V.Model.Zoom := SM.Zoom_Fit;
               when CMD_Z_100   => V.Model.Zoom := SM.Zoom_100;
               when CMD_Z_200   => V.Model.Zoom := SM.Zoom_200;
               when others      => null;
            end case;
            Handled := True;
            return;
         end if;
      end;

      if Key = Keys.Space and then not Ctrl then
         Action := Action_Capture;
         Handled := True;
      elsif Ctrl and then Key = Keys.C then
         Action := Action_Copy_Clipboard;
         Handled := True;
      elsif Ctrl and then Key = Keys.S then
         Action := Action_Save_QOI;
         Handled := True;
      elsif Ctrl and then Key = Keys.Z then
         declare
            Undone : Boolean := False;
         begin
            SM.Undo_Annotation (V.Model, Undone);
            Set_Status (V, (if Undone then "Undid last annotation" else "Nothing to undo"));
         end;
         Handled := True;
      elsif Key = Keys.B and then not Ctrl then
         if V.Model.BG_Cutout_Done then
            SM.Restore_Background (V.Model);
            Set_Status (V, "Restored original opaque background");
         else
            declare
               Pct : Natural := 0;
            begin
               SM.Auto_Remove_Background (V.Model, Pct);
               Set_Status (V, "Smart background cutout: " & Trim_Nat (Pct) & "% transparent alpha");
            end;
         end if;
         Action := Action_Publish_Outlet;
         Handled := True;
      elsif Key = Keys.Enter and then V.Model.Has_Crop then
         declare
            OK : Boolean := False;
         begin
            SM.Apply_Crop (V.Model, OK);
            if OK then
               Set_Status (V, "Cropped to " & Trim_Nat (V.Model.Img_W) & " x "
                           & Trim_Nat (V.Model.Img_H) & " px");
               Action := Action_Publish_Outlet;
            end if;
         end;
         Handled := True;
      elsif Key = Keys.Digit_1 and then not Ctrl then
         V.Model.Tool := SM.Tool_Crop; Handled := True;
      elsif Key = Keys.Digit_2 and then not Ctrl then
         V.Model.Tool := SM.Tool_Arrow; Handled := True;
      elsif Key = Keys.Digit_3 and then not Ctrl then
         V.Model.Tool := SM.Tool_Box; Handled := True;
      elsif Key = Keys.Digit_4 and then not Ctrl then
         V.Model.Tool := SM.Tool_Highlight; Handled := True;
      elsif Key = Keys.Digit_5 and then not Ctrl then
         V.Model.Tool := SM.Tool_Redact; Handled := True;
      elsif Key = Keys.Digit_6 and then not Ctrl then
         V.Model.Tool := SM.Tool_Cutout_BG; Handled := True;
      end if;
   end Handle_Key;
end Screenshot_View;
