------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  CuBit.UI.Boxes Machined Alloy HIG-compliant View implementation for
--  screenshot.app (APP-010.5): declarative Boxes layout, cached CuBit
--  Isometric CVIF icons, Precision Form options, contextual help bubbles,
--  exception-only badges, non-destructive vector markup, Tier-A smart
--  background cutout, and quiet status bar with raised shortcut keycaps.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with System.Storage_Elements;
with CuBit.CVIF.Codec;
with CuBit.UI.Accessibility;
with CuBit.UI.Boxes.Render;
with CuBit.UI.Icon_Catalogs;
with CuBit.UI.Status_Lines;
with CuBit.UI.Stock_Icons;
with CuBit.UI.Widgets;
with CuBit.UI_Metrics;

package body Screenshot_View is
   package A11y    renames CuBit.UI.Accessibility;
   package B       renames CuBit.UI.Boxes;
   package BR      renames CuBit.UI.Boxes.Render;
   package Catalog renames CuBit.UI.Icon_Catalogs;
   package Codec   renames CuBit.CVIF.Codec;
   package Ctrls   renames CuBit.UI.Controls;
   package Icons   renames CuBit.UI.Icons;
   package Keys    renames CuBit.Keys;
   package MD      renames CuBit.UI.Message_Dialogs;
   package Menus   renames CuBit.UI.Menus;
   package Metrics renames CuBit.UI_Metrics;
   package SL      renames CuBit.UI.Status_Lines;
   package SM      renames Screenshot_Model;
   package Stock   renames CuBit.UI.Stock_Icons;
   package Tables  renames CuBit.UI.Tables;
   package TT      renames CuBit.UI.Tooltips;
   package UI      renames CuBit.UI;
   package Widgets renames CuBit.UI.Widgets;

   Stock_Art : Catalog.Context (1);

   use type Codec.Decode_Status, Keys.Key, System.Address,
            System.Storage_Elements.Storage_Offset,
            SM.Markup_Tool, SM.Zoom_Mode, SM.Annotation_Kind, SM.Ink_Color,
            Widgets.Spinner_Step;

   --  Non-overlapping Control & Widget ID ranges
   ID_BTN_CAPTURE      : constant Ctrls.Control_ID := 10;
   ID_BTN_COPY         : constant Ctrls.Control_ID := 11;
   ID_BTN_SAVE         : constant Ctrls.Control_ID := 12;
   ID_HELP_CAPTURE     : constant Ctrls.Control_ID := 13;

   ID_MODE_BASE        : constant Ctrls.Control_ID := 20;  --  20..22
   ID_ZOOM_BASE        : constant Ctrls.Control_ID := 25;  --  25..27
   ID_TOOL_BASE        : constant Ctrls.Control_ID := 30;  --  30..35
   ID_BTN_UNDO         : constant Ctrls.Control_ID := 40;
   ID_BTN_CLEAR        : constant Ctrls.Control_ID := 41;

   ID_SPLIT_MAIN       : constant Ctrls.Control_ID := 50;
   ID_CANVAS_AREA      : constant B.Widget_Id      := 51;
   ID_CANVAS_SURF      : constant Ctrls.Control_ID := 52;
   ID_INSPECTOR_SCROLL : constant Ctrls.Control_ID := 55;

   ID_DELAY_SPIN       : constant Ctrls.Control_ID := 60;  --  60..61 (down/up)
   ID_HELP_DELAY       : constant Ctrls.Control_ID := 62;
   ID_HELP_POLICY      : constant Ctrls.Control_ID := 63;

   ID_INK_BASE         : constant Ctrls.Control_ID := 70;  --  70..74
   ID_INS_AUTO_BG      : constant Ctrls.Control_ID := 80;
   ID_INS_CROP         : constant Ctrls.Control_ID := 81;

   ID_HIST_AREA        : constant B.Widget_Id      := 85;
   ID_HIST_SURF        : constant Ctrls.Control_ID := 86;
   ID_STATUS_BAR       : constant B.Widget_Id      := 90;

   ID_HIST_COL         : constant Ctrls.Control_ID := 100; --  100..115
   ID_MENU_BASE        : constant Menus.ID_Base    := 500; --  500..572

   MENU_HEIGHT : constant Positive := 24;

   --  Menu command IDs
   CMD_CAPTURE : constant Natural := 1;
   CMD_COPY    : constant Natural := 2;
   CMD_SAVE    : constant Natural := 3;
   CMD_CLOSE   : constant Natural := 4;
   CMD_UNDO    : constant Natural := 10;
   CMD_CLEAR   : constant Natural := 11;
   CMD_CUTOUT  : constant Natural := 12;
   CMD_CROP    : constant Natural := 13;
   CMD_Z_FIT   : constant Natural := 20;
   CMD_Z_100   : constant Natural := 21;
   CMD_Z_200   : constant Natural := 22;

   M_FILE_TXT   : aliased constant String := "File";
   M_EDIT_TXT   : aliased constant String := "Edit";
   M_VIEW_TXT   : aliased constant String := "View";
   MI_CAP_TXT   : aliased constant String := "Capture";
   MI_COPY_TXT  : aliased constant String := "Copy to Clipboard";
   MI_SAVE_TXT  : aliased constant String := "Save Image...";
   MI_CLOSE_TXT : aliased constant String := "Close";
   MI_UNDO_TXT  : aliased constant String := "Undo Annotation";
   MI_CLEAR_TXT : aliased constant String := "Clear Annotations";
   MI_CUT_TXT   : aliased constant String := "Auto Cutout / Restore Background";
   MI_CROP_TXT  : aliased constant String := "Apply Crop";
   MI_FIT_TXT   : aliased constant String := "Zoom to Fit";
   MI_100_TXT   : aliased constant String := "Actual Size (100%)";
   MI_200_TXT   : aliased constant String := "Zoom 200%";

   Chord_Space  : constant Keys.Chord := Keys."+" (Keys.Space);
   Chord_Ctrl_C : constant Keys.Chord := Keys."+" (Keys.Ctrl, Keys.C);
   Chord_Ctrl_S : constant Keys.Chord := Keys."+" (Keys.Ctrl, Keys.S);
   Chord_Ctrl_Z : constant Keys.Chord := Keys."+" (Keys.Ctrl, Keys.Z);
   Chord_Close  : constant Keys.Chord := Keys."+" (Keys.Ctrl, Keys.Q);

   --  Icon slot lookup for CuBit.UI.Boxes.Render
   Slot_Toolbar_Base : constant Natural := 1;
   Slot_Hero_Base    : constant Natural := 20;

   function Toolbar_Slot (Kind : Toolbar_Icon_Kind) return Natural is
     (Slot_Toolbar_Base + Toolbar_Icon_Kind'Pos (Kind));

   function Hero_Slot (Kind : Hero_Icon_Kind) return Natural is
     (Slot_Hero_Base + Hero_Icon_Kind'Pos (Kind));

   type View_Access is access all View_State;
   Current_View : View_Access := null;

   function Lookup_Icon (Slot : Natural) return BR.Icon_Object_Access is
   begin
      if Current_View = null then
         return null;
      end if;
      if Slot >= Slot_Toolbar_Base
        and then Slot <= Slot_Toolbar_Base + Toolbar_Icon_Kind'Pos (Toolbar_Icon_Kind'Last)
      then
         declare
            K : constant Toolbar_Icon_Kind :=
              Toolbar_Icon_Kind'Val (Slot - Slot_Toolbar_Base);
         begin
            return Current_View.Toolbar_Icons (K)'Unchecked_Access;
         end;
      elsif Slot >= Slot_Hero_Base
        and then Slot <= Slot_Hero_Base + Hero_Icon_Kind'Pos (Hero_Icon_Kind'Last)
      then
         declare
            K : constant Hero_Icon_Kind :=
              Hero_Icon_Kind'Val (Slot - Slot_Hero_Base);
         begin
            return Current_View.Hero_Icons (K)'Unchecked_Access;
         end;
      end if;
      return null;
   end Lookup_Icon;

   function Trim_Nat (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      return S (S'First + 1 .. S'Last);
   end Trim_Nat;

   function Delay_Label (Sec : Natural) return String is
     (case Sec is
         when 3      => "3 s",
         when 5      => "5 s",
         when 10     => "10 s",
         when others => "Off");

   function Step_Delay (Sec : Natural; Dir : Widgets.Spinner_Step) return Natural is
   begin
      case Dir is
         when Widgets.Step_Up =>
            return (case Sec is
                       when 0      => 3,
                       when 3      => 5,
                       when 5      => 10,
                       when others => 10);
         when Widgets.Step_Down =>
            return (case Sec is
                       when 10     => 5,
                       when 5      => 3,
                       when others => 0);
         when Widgets.Step_None =>
            return Sec;
      end case;
   end Step_Delay;

   function Intersect_Rect (A, B_R : UI.Rect) return UI.Rect is
      X0 : constant Natural := Natural'Max (A.x, B_R.x);
      Y0 : constant Natural := Natural'Max (A.y, B_R.y);
      X1 : constant Natural := Natural'Min (A.x + A.w, B_R.x + B_R.w);
      Y1 : constant Natural := Natural'Min (A.y + A.h, B_R.y + B_R.h);
   begin
      if X1 <= X0 or else Y1 <= Y0 then
         return (0, 0, 0, 0);
      end if;
      return (X0, Y0, X1 - X0, Y1 - Y0);
   end Intersect_Rect;

   function Build_Menu_Model (V : View_State) return Menus.Model is
      Mdl : Menus.Model;
   begin
      Mdl.Menu_Count := 3;
      Mdl.Menus (1) := (Caption => M_FILE_TXT'Access, Mnemonic => 'F');
      Mdl.Menus (2) := (Caption => M_EDIT_TXT'Access, Mnemonic => 'E');
      Mdl.Menus (3) := (Caption => M_VIEW_TXT'Access, Mnemonic => 'V');
      Mdl.Item_Count := 11;
      Mdl.Items (1) := (Parent => 1, Caption => MI_CAP_TXT'Access, Hint => Chord_Space, Mnemonic => 'C', Command => CMD_CAPTURE, others => <>);
      Mdl.Items (2) := (Parent => 1, Caption => MI_COPY_TXT'Access, Hint => Chord_Ctrl_C, Mnemonic => 'o', Command => CMD_COPY, others => <>);
      Mdl.Items (3) := (Parent => 1, Caption => MI_SAVE_TXT'Access, Hint => Chord_Ctrl_S, Mnemonic => 'S', Command => CMD_SAVE, Separator => True, others => <>);
      Mdl.Items (4) := (Parent => 1, Caption => MI_CLOSE_TXT'Access, Hint => Chord_Close, Mnemonic => 'Q', Command => CMD_CLOSE, others => <>);
      Mdl.Items (5) := (Parent => 2, Caption => MI_UNDO_TXT'Access, Hint => Chord_Ctrl_Z, Mnemonic => 'U', Command => CMD_UNDO, Enabled => V.Model.Ann_Count > 0, others => <>);
      Mdl.Items (6) := (Parent => 2, Caption => MI_CLEAR_TXT'Access, Mnemonic => 'l', Command => CMD_CLEAR, Enabled => V.Model.Ann_Count > 0, Separator => True, others => <>);
      Mdl.Items (7) := (Parent => 2, Caption => MI_CUT_TXT'Access, Hint => Keys."+" (Keys.B), Mnemonic => 'B', Command => CMD_CUTOUT, others => <>);
      Mdl.Items (8) := (Parent => 2, Caption => MI_CROP_TXT'Access, Mnemonic => 'A', Command => CMD_CROP, Enabled => V.Model.Has_Crop, others => <>);
      Mdl.Items (9) := (Parent => 3, Caption => MI_FIT_TXT'Access, Mnemonic => 'F', Command => CMD_Z_FIT, Checked => V.Model.Zoom = SM.Zoom_Fit, others => <>);
      Mdl.Items (10) := (Parent => 3, Caption => MI_100_TXT'Access, Mnemonic => '1', Command => CMD_Z_100, Checked => V.Model.Zoom = SM.Zoom_100, others => <>);
      Mdl.Items (11) := (Parent => 3, Caption => MI_200_TXT'Access, Mnemonic => '2', Command => CMD_Z_200, Checked => V.Model.Zoom = SM.Zoom_200, others => <>);
      return Mdl;
   end Build_Menu_Model;

   procedure Load_Icons (V : in out View_State) is
      procedure Load_TB (Slot : Toolbar_Icon_Kind; Ref : Catalog.Icon_Ref) is
         St : Codec.Decode_Status;
      begin
         Catalog.Load (Stock_Art, Ref, V.Toolbar_Icons (Slot), St);
         if St /= Codec.OK then
            Icons.Clear (V.Toolbar_Icons (Slot));
         end if;
      end Load_TB;

      procedure Load_Hero (Slot : Hero_Icon_Kind; Ref : Catalog.Icon_Ref) is
         St : Codec.Decode_Status;
      begin
         Catalog.Load (Stock_Art, Ref, V.Hero_Icons (Slot), St);
         if St /= Codec.OK then
            Icons.Clear (V.Hero_Icons (Slot));
         end if;
      end Load_Hero;
   begin
      if V.Icons_Loaded then
         return;
      end if;
      Load_TB   (Icon_Capture,      Stock.Screenshot);
      Load_TB   (Icon_Copy,         Stock.Clipboard);
      Load_TB   (Icon_Save,         Stock.Save);
      Load_TB   (Icon_Undo,         Stock.Rollback);
      Load_TB   (Icon_Cutout,       Stock.Clip_Mask);
      Load_TB   (Icon_Timer,        Stock.Timer);
      Load_TB   (Icon_Crop,         Stock.Crop);
      Load_TB   (Icon_Annot_Arrow,  Stock.Annot_Arrow);
      Load_TB   (Icon_Redact,       Stock.Redact);
      Load_TB   (Icon_Trash,        Stock.Trash);
      Load_Hero (Icon_Hero_Photo,   Stock.Photos);
      Load_Hero (Icon_Hero_Capture, Stock.Screenshot);
      Load_Hero (Icon_Hero_Shield,  Stock.Lock);
      Load_Hero (Icon_Hero_Warning, Stock.Warning);
      V.Icons_Loaded := True;
   end Load_Icons;

   function All_Icons_Loaded (V : View_State) return Boolean is
   begin
      for K in Toolbar_Icon_Kind loop
         if not Icons.Is_Loaded (V.Toolbar_Icons (K)) then
            return False;
         end if;
      end loop;
      for K in Hero_Icon_Kind loop
         if not Icons.Is_Loaded (V.Hero_Icons (K)) then
            return False;
         end if;
      end loop;
      return True;
   end All_Icons_Loaded;

   procedure Set_Status (V : in out View_State; Msg : String) is
      L : constant Natural := Natural'Min (Msg'Length, V.Status_Text'Length);
   begin
      V.Status_Text := [others => ' '];
      if L > 0 then
         V.Status_Text (1 .. L) := Msg (Msg'First .. Msg'First + L - 1);
      end if;
      V.Status_Len := L;
   end Set_Status;

   procedure Clear_Status (V : in out View_State) is
   begin
      V.Status_Len := 0;
   end Clear_Status;

   procedure Initialize (V : in out View_State; Seed_Demo : Boolean := True) is
   begin
      SM.Initialize (V.Model, Seed_Demo => Seed_Demo);
      Menus.Dismiss (V.Menu_State);
      V.Split_Pos := 0;
      V.Split_Sized := False;
      V.Inspector_Scroll := 0;
      V.Hovered_Row := 0;
      V.Canvas_Rect := (0, 0, 0, 0);
      V.Img_Draw_Rect := (0, 0, 0, 0);
      V.Dragging := False;
      V.Delay_Armed := False;
      V.Capture_Denied := False;
      V.Capture_Error := False;
      V.Activate_Help_ID := Ctrls.NO_CONTROL;
      TT.Clear (V.Tips);
      MD.Close (V.Help_Dialog);

      V.Hist_Cols := (others => <>);
      V.Hist_Cols.Count := 3;
      V.Hist_Cols.Flexible := 3;
      V.Hist_Cols.Cell_Padding := 6;
      V.Hist_Cols.Width (1) := 62;
      V.Hist_Cols.Width (2) := 72;
      V.Hist_Cols.Width (3) := 88;
      V.Hist_Cols.Minimum (1) := 58;
      V.Hist_Cols.Minimum (2) := 64;
      V.Hist_Cols.Minimum (3) := 74;

      --  Quiet status bar at rest (HIG §3).
      Clear_Status (V);
      Load_Icons (V);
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
            B_C : constant Unsigned_32 := (FB * A + BB * Inv) / 255;
         begin
            return 16#FF00_0000# or Shift_Left (R, 16) or Shift_Left (G, 8) or B_C;
         end;
      end if;
   end Blend_Over;

   procedure Draw_Blended_Rect
     (C     : UI.Canvas;
      Rect  : UI.Rect;
      Color : Unsigned_32;
      Alpha : Unsigned_8)
   is
      X0   : constant Natural := Rect.x;
      Y0   : constant Natural := Rect.y;
      X1   : constant Natural := Natural'Min (C.width, Rect.x + Rect.w);
      Y1   : constant Natural := Natural'Min (C.height, Rect.y + Rect.h);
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
      DX       : constant Integer := X1 - X0;
      DY       : constant Integer := Y1 - Y0;
      Dist     : constant Integer := Integer'Max (1, abs (DX) + abs (DY));
      UX       : constant Integer := (DX * 100) / Dist;
      UY       : constant Integer := (DY * 100) / Dist;
      PX       : constant Integer := -UY;
      PY       : constant Integer := UX;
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
     (C   : UI.Canvas;
      R   : UI.Rect;
      Col : UI.Color)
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
      declare
         HS      : constant Natural := 7;
         Half    : constant Natural := 3;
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

   procedure Draw_Tool_Glyph
     (C    : UI.Canvas;
      V    : in out View_State;
      Tool : SM.Markup_Tool;
      R    : UI.Rect;
      Ink  : UI.Color)
   is
      CX : constant Natural := R.x + (if R.w > 16 then (R.w - 16) / 2 else 0);
      CY : constant Natural := R.y + (if R.h > 16 then (R.h - 16) / 2 else 0);
   begin
      case Tool is
         when SM.Tool_Crop =>
            Icons.Draw_Icon (C, (CX, CY, 16, 16), V.Toolbar_Icons (Icon_Crop));
         when SM.Tool_Arrow =>
            Icons.Draw_Icon (C, (CX, CY, 16, 16), V.Toolbar_Icons (Icon_Annot_Arrow));
         when SM.Tool_Box =>
            UI.Stroke_Rect (C, (CX + 1, CY + 3, 14, 10), Ink, Ink);
            UI.Stroke_Rect (C, (CX + 2, CY + 4, 12, 8), Ink, Ink);
         when SM.Tool_Highlight =>
            UI.Fill_Rect (C, (CX + 1, CY + 4, 14, 8), UI.Color (16#FFF5_9E0B#));
            UI.Stroke_Rect (C, (CX + 1, CY + 4, 14, 8), Ink, Ink);
         when SM.Tool_Redact =>
            Icons.Draw_Icon (C, (CX, CY, 16, 16), V.Toolbar_Icons (Icon_Redact));
         when SM.Tool_Cutout_BG =>
            Icons.Draw_Icon (C, (CX, CY, 16, 16), V.Toolbar_Icons (Icon_Cutout));
      end case;
   end Draw_Tool_Glyph;

   function Tool_Name (T : SM.Markup_Tool) return String is
     (case T is
         when SM.Tool_Crop      => "Crop tool",
         when SM.Tool_Arrow     => "Arrow tool",
         when SM.Tool_Box       => "Box outline tool",
         when SM.Tool_Highlight => "Highlight tool",
         when SM.Tool_Redact    => "Redact tool",
         when SM.Tool_Cutout_BG => "Background cutout tool");

   function Tool_Tip (T : SM.Markup_Tool) return String is
     (case T is
         when SM.Tool_Crop      => "Crop [1] — drag area, Enter to apply",
         when SM.Tool_Arrow     => "Arrow [2] — drag on canvas to point",
         when SM.Tool_Box       => "Box [3] — drag to outline a region",
         when SM.Tool_Highlight => "Highlight [4] — drag amber highlight",
         when SM.Tool_Redact    => "Redact [5] — permanent black redaction",
         when SM.Tool_Cutout_BG => "Cutout BG [6] — click background to cut");

   function Has_Redaction_Markup (V : View_State) return Boolean is
   begin
      for I in 1 .. V.Model.Ann_Count loop
         if V.Model.Annotations (I).Active
           and then V.Model.Annotations (I).Kind = SM.Ann_Redact
         then
            return True;
         end if;
      end loop;
      return False;
   end Has_Redaction_Markup;

   ----------------------------------------------------------------------------
   --  Custom Block Renderers: Tool Rail, Preview Canvas, Recent Captures Table
   ----------------------------------------------------------------------------

   procedure Draw_Tool_Rail_Buttons
     (V          : in out View_State;
      C          : UI.Canvas;
      UI_St      : UI.State.UI_State;
      Map        : in out Ctrls.Control_Map;
      Colors     : UI.Theme;
      Popup_Open : Boolean)
   is
      procedure Draw_Rail_Btn
        (ID       : Ctrls.Control_ID;
         Selected : Boolean;
         Enabled  : Boolean;
         Name     : String;
         Tip      : String;
         R        : out UI.Rect)
      is
         Hot : Boolean := False;
         Act : Boolean := False;
         St  : UI.Button_Style;
      begin
         R := B.Bounds (V.Layout, B.Widget_Id (ID));
         if UI.Is_Empty (R) then
            return;
         end if;
         if Enabled then
            Ctrls.Add_Button (Map, ID, R, R);
            Ctrls.Record_Semantic
              (Map, ID, A11y.Role_Button, R, Name,
               state => (Selected => Selected, others => False));
            TT.Set (V.Tips, ID, Tip);
            Hot := not Popup_Open and then UI_St.pointer.enabled
                   and then UI.Point_In_Rect (UI_St.pointer.x, UI_St.pointer.y, R);
            Act := Ctrls.Is_Active (Map, ID);
            St := (if Act or else Selected then UI.Button_Pressed
                   elsif Hot then UI.Button_Hot
                   else UI.Button_Normal);
         else
            St := UI.Button_Disabled;
         end if;
         UI.Draw_Button_Frame (C, R, Colors, St);
         if Selected and then Enabled and then R.h > 6 then
            UI.Fill_Rect (C, (R.x + 2, R.y + 3, 3, R.h - 6), Colors.accent);
         end if;
      end Draw_Rail_Btn;

      R : UI.Rect;
   begin
      for T in SM.Markup_Tool loop
         declare
            ID : constant Ctrls.Control_ID := ID_TOOL_BASE + Ctrls.Control_ID (SM.Markup_Tool'Pos (T));
         begin
            Draw_Rail_Btn (ID, V.Model.Tool = T, True, Tool_Name (T), Tool_Tip (T), R);
            if not UI.Is_Empty (R) then
               Draw_Tool_Glyph
                 (C, V, T, R, (if V.Model.Tool = T then Colors.accent else Colors.text));
            end if;
         end;
      end loop;

      --  Undo last annotation (cached CuBit Isometric "rollback")
      Draw_Rail_Btn
        (ID_BTN_UNDO, False, V.Model.Ann_Count > 0,
         "Undo annotation", "Undo last annotation [Ctrl+Z]", R);
      if not UI.Is_Empty (R) then
         declare
            IX : constant Natural := R.x + (if R.w > 16 then (R.w - 16) / 2 else 0);
            IY : constant Natural := R.y + (if R.h > 16 then (R.h - 16) / 2 else 0);
         begin
            Icons.Draw_Icon
              (C, (IX, IY, 16, 16), V.Toolbar_Icons (Icon_Undo),
               Enabled => V.Model.Ann_Count > 0);
         end;
      end if;

      --  Clear all annotations (cached CuBit Isometric "trash")
      Draw_Rail_Btn
        (ID_BTN_CLEAR, False, V.Model.Ann_Count > 0,
         "Clear annotations", "Clear all annotations", R);
      if not UI.Is_Empty (R) then
         declare
            IX : constant Natural := R.x + (if R.w > 16 then (R.w - 16) / 2 else 0);
            IY : constant Natural := R.y + (if R.h > 16 then (R.h - 16) / 2 else 0);
         begin
            Icons.Draw_Icon
              (C, (IX, IY, 16, 16), V.Toolbar_Icons (Icon_Trash),
               Enabled => V.Model.Ann_Count > 0);
         end;
      end if;
   end Draw_Tool_Rail_Buttons;

   procedure Draw_Preview_Canvas
     (V          : in out View_State;
      C          : UI.Canvas;
      UI_St      : UI.State.UI_State;
      Map        : in out Ctrls.Control_Map;
      Colors     : UI.Theme;
      Popup_Open : Boolean;
      Action     : in out View_Action)
   is
      Well_R : constant UI.Rect := B.Bounds (V.Layout, ID_CANVAS_AREA);
      Inner  : constant UI.Rect :=
        (Well_R.x + 2, Well_R.y + 2,
         (if Well_R.w > 4 then Well_R.w - 4 else 0),
         (if Well_R.h > 4 then Well_R.h - 4 else 0));
      Dark       : constant Boolean := UI.Is_Dark_Theme (Colors);
      Stage_Bg   : constant UI.Color :=
        (if Dark then UI.Color (16#FF16_1B22#) else UI.Color (16#FF2A_323C#));
      Stage_Edge : constant UI.Color :=
        (if Dark then UI.Color (16#FF0D_1117#) else UI.Color (16#FF1C_222A#));
      Stage_Hi   : constant UI.Color :=
        (if Dark then UI.Color (16#FF2D_3642#) else UI.Color (16#FF43_4E5C#));
      Surf_Hover : Boolean := False;
   begin
      V.Canvas_Rect := Inner;
      V.Img_Draw_Rect := (0, 0, 0, 0);
      if UI.Is_Empty (Well_R) then
         return;
      end if;

      UI.Fill_Rect (C, Well_R, Stage_Bg);
      UI.Stroke_Rect (C, Well_R, Colors.edge, Colors.highlight);
      if Inner.w > 4 and then Inner.h > 4 then
         UI.Stroke_Rect
           (C, (Well_R.x + 1, Well_R.y + 1, Well_R.w - 2, Well_R.h - 2),
            Stage_Edge, Stage_Hi);
      end if;

      if not V.Model.Has_Image or else V.Model.Img_W = 0 or else V.Model.Img_H = 0 then
         --  Calm empty state with 48px CuBit Isometric screenshot icon (HIG §6).
         if Inner.w > 80 and then Inner.h > 80 then
            declare
               Icon_Edge : constant Natural := 48;
               Msg       : constant String := "Press Space or click Capture";
               Msg_W     : constant Natural := UI.UI_Text_Width (Msg);
               Total_H   : constant Natural := Icon_Edge + Metrics.Space_M + UI.UI_Text_Height;
               Top_Y     : constant Natural :=
                 Inner.y + (if Inner.h > Total_H then (Inner.h - Total_H) / 2 else 0);
               Icon_X    : constant Natural :=
                 Inner.x + (if Inner.w > Icon_Edge then (Inner.w - Icon_Edge) / 2 else 0);
               Text_X    : constant Natural :=
                 Inner.x + (if Inner.w > Msg_W then (Inner.w - Msg_W) / 2 else 0);
            begin
               if Icons.Is_Loaded (V.Hero_Icons (Icon_Hero_Capture)) then
                  Icons.Draw_Icon
                    (C, (Icon_X, Top_Y, Icon_Edge, Icon_Edge),
                     V.Hero_Icons (Icon_Hero_Capture));
               end if;
               UI.Draw_UI_Text_Transparent
                 (UI.With_Clip (C, Inner), Text_X, Top_Y + Icon_Edge + Metrics.Space_M,
                  Msg, UI.Color (16#FFB8_C4D4#));
            end;
         end if;
         return;
      end if;

      if Inner.w <= 24 or else Inner.h <= 24 then
         return;
      end if;

      declare
         Pad_C  : constant Natural := 16;
         AvailW : constant Natural := Inner.w - 2 * Pad_C;
         AvailH : constant Natural := Inner.h - 2 * Pad_C;
         Draw_W : Natural := V.Model.Img_W;
         Draw_H : Natural := V.Model.Img_H;
         DX, DY : Natural;
         Img_R  : UI.Rect;
         Clip_C : constant UI.Canvas := UI.With_Clip (C, Inner);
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
            UI.Color (16#FF12_171E#));

         --  Fast scanline blit with fixed-point scaling & checkerboard alpha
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
                     IY       : constant Natural :=
                       Natural'Min (V.Model.Img_H - 1, Natural (Shift_Right (Src_Y_FP, 16)));
                     Row_Off  : constant Natural := IY * V.Model.Img_W;
                     Chk_Y    : constant Natural := (SY / 8) mod 2;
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
                    (Clip_C, Img_R, V.Model.Img_W, V.Model.Img_H,
                     A.Kind, A.Ink, A.X0, A.Y0, A.X1, A.Y1);
               end if;
            end;
         end loop;

         --  Live drag rubber-band preview
         if V.Dragging then
            case V.Model.Tool is
               when SM.Tool_Arrow =>
                  Draw_Annotation_Overlay
                    (Clip_C, Img_R, V.Model.Img_W, V.Model.Img_H,
                     SM.Ann_Arrow, V.Model.Ink,
                     V.Drag_Start_X, V.Drag_Start_Y, V.Drag_Cur_X, V.Drag_Cur_Y);
               when SM.Tool_Box =>
                  Draw_Annotation_Overlay
                    (Clip_C, Img_R, V.Model.Img_W, V.Model.Img_H,
                     SM.Ann_Box, V.Model.Ink,
                     V.Drag_Start_X, V.Drag_Start_Y, V.Drag_Cur_X, V.Drag_Cur_Y);
               when SM.Tool_Highlight =>
                  Draw_Annotation_Overlay
                    (Clip_C, Img_R, V.Model.Img_W, V.Model.Img_H,
                     SM.Ann_Highlight, V.Model.Ink,
                     V.Drag_Start_X, V.Drag_Start_Y, V.Drag_Cur_X, V.Drag_Cur_Y);
               when SM.Tool_Redact =>
                  Draw_Annotation_Overlay
                    (Clip_C, Img_R, V.Model.Img_W, V.Model.Img_H,
                     SM.Ann_Redact, V.Model.Ink,
                     V.Drag_Start_X, V.Drag_Start_Y, V.Drag_Cur_X, V.Drag_Cur_Y);
               when SM.Tool_Crop | SM.Tool_Cutout_BG =>
                  null;
            end case;
         end if;

         --  Active dashed crop selection frame + dimension readout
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
               Draw_Dashed_Rect (Clip_C, CR, UI.Color (16#FFF2_F6FA#));
               UI.Fill_Rect (Clip_C, (CX0, Pill_Y, Pill_W, Pill_H), UI.Color (16#FFF4_F7FA#));
               UI.Stroke_Rect (Clip_C, (CX0, Pill_Y, Pill_W, Pill_H),
                               UI.Color (16#FF94_A3B8#), UI.Color (16#FF47_5569#));
               UI.Draw_UI_Text_Transparent
                 (Clip_C, CX0 + 7, Pill_Y + 3, Dim_Str, UI.Color (16#FF1E_293B#));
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
   end Draw_Preview_Canvas;

   procedure Draw_History_Table
     (V          : aliased in out View_State;
      C          : UI.Canvas;
      UI_St      : in out UI.State.UI_State;
      Map        : in out Ctrls.Control_Map;
      Colors     : UI.Theme;
      Popup_Open : Boolean)
   is
      Hist_R    : constant UI.Rect := B.Bounds (V.Layout, ID_HIST_AREA);
      Scroll_Vp : UI.Rect;
      Scroll_SB : UI.Rect;
      C_H, M_S, Cl_S : Natural;
      Needs_B   : Boolean;
      Vis_R     : UI.Rect;
      Clip_C    : UI.Canvas;
      Header_H  : constant Natural := 24;
      Row_H     : constant Natural := 26;
      H_Rect    : UI.Rect;
      R_Area    : UI.Rect;
      Vis_H     : UI.Rect;
      Vis_Rows  : UI.Rect;
      Right_F   : constant Tables.Column_Flags := [3 => True, others => False];

      function Col_Title (Col : Tables.Column_Index) return String is
        (case Col is when 1 => "Time", when 2 => "Mode", when others => "Size");
      procedure Draw_Hdr is new Tables.Columns_Header (Col_Title);
   begin
      V.Hovered_Row := 0;
      if UI.Is_Empty (Hist_R) then
         return;
      end if;
      B.Scroll_Info (V.Layout, ID_INSPECTOR_SCROLL, Scroll_Vp, Scroll_SB, C_H, M_S, Cl_S, Needs_B);
      Vis_R := Intersect_Rect (Hist_R, Scroll_Vp);
      if UI.Is_Empty (Vis_R) then
         return;
      end if;

      Clip_C := BR.Clipped_Canvas (C, V.Layout, ID_HIST_AREA);
      UI.Fill_Rect (Clip_C, Hist_R, Colors.field);
      UI.Stroke_Rect (Clip_C, Hist_R, Colors.edge, Colors.highlight);

      H_Rect := (Hist_R.x, Hist_R.y, Hist_R.w, Natural'Min (Header_H, Hist_R.h));
      R_Area := (Hist_R.x, Hist_R.y + H_Rect.h, Hist_R.w,
                 (if Hist_R.h > H_Rect.h then Hist_R.h - H_Rect.h else 0));
      Vis_H := Intersect_Rect (H_Rect, Scroll_Vp);
      Vis_Rows := Intersect_Rect (R_Area, Scroll_Vp);

      if not UI.Is_Empty (Vis_H) and then Vis_H.h >= Header_H / 2 then
         Draw_Hdr (Clip_C, UI_St, Map, ID_HIST_COL, H_Rect, Vis_H, Colors,
                   V.Hist_Cols, Right_Aligned => Right_F);
      end if;

      if V.Model.History_Count = 0 then
         if not UI.Is_Empty (Vis_Rows) and then R_Area.w > 16 then
            UI.Draw_UI_Text_Transparent
              (Clip_C, R_Area.x + 8, R_Area.y + 8,
               "No captures yet.", Colors.muted);
         end if;
         return;
      end if;

      if not UI.Is_Empty (Vis_Rows) then
         Ctrls.Add_Surface (Map, ID_HIST_SURF, Vis_Rows);
         if UI.Point_In_Rect (UI_St.pointer.x, UI_St.pointer.y, Vis_Rows)
           and then UI_St.pointer.y >= R_Area.y
         then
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
                        "Capture #" & Trim_Nat (V.Model.History (Idx).Id)
                        & " (" & SM.Mode_Label (V.Model.History (Idx).Mode) & ")");
                  end if;
               end if;
            end;
         end if;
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
            Draw_Row
              (Clip_C, RBox, Colors, V.Hist_Cols, Sel, I = V.Hovered_Row,
               Right_Aligned => Right_F, Tips => V.Tips'Unchecked_Access);
         end;
      end loop;
   end Draw_History_Table;

   ----------------------------------------------------------------------------
   --  Main Declarative Boxes Render
   ----------------------------------------------------------------------------

   procedure Render
     (V      : aliased in out View_State;
      C      : CuBit.UI.Canvas;
      UI_St  : in out CuBit.UI.State.UI_State;
      Map    : in out CuBit.UI.Controls.Control_Map;
      Full   : CuBit.UI.Rect;
      Damage : CuBit.UI.Rect;
      Colors : CuBit.UI.Theme;
      Action : out View_Action)
   is
      Menu_Rect   : constant UI.Rect :=
        (Full.x, Full.y, Full.w, Natural'Min (MENU_HEIGHT, Full.h));
      Body_Bounds : constant UI.Rect :=
        (Full.x, Full.y + Menu_Rect.h, Full.w,
         (if Full.h > Menu_Rect.h then Full.h - Menu_Rect.h else 0));
      Menu_Def    : constant Menus.Model := Build_Menu_Model (V);
      Popup_Open  : constant Boolean :=
        Menus.Is_Open (V.Menu_State) or else MD.Is_Open (V.Help_Dialog);
      Split_Avail : constant Natural :=
        (if Body_Bounds.w > 2 * Metrics.Space_M then Body_Bounds.w - 2 * Metrics.Space_M else 0);
      Min_Left    : constant Natural := 360;
      Min_Right   : constant Natural := 260;
      Split_Pos   : Natural;
      Ignored_B   : Boolean;
   begin
      Action := Action_None;
      V.Pointer_X := UI_St.pointer.x;
      V.Pointer_Y := UI_St.pointer.y;

      if not V.Icons_Loaded then
         Load_Icons (V);
      end if;

      --  1. Pull retained interactions from previous frame BEFORE clearing Map.
      if BR.Pull_Value (Map, ID_SPLIT_MAIN, V.Split_Pos) then
         V.Split_Sized := True;
      end if;
      Ignored_B := BR.Pull_Value (Map, ID_INSPECTOR_SCROLL, V.Inspector_Scroll);
      pragma Unreferenced (Ignored_B);

      if not Popup_Open then
         for T in SM.Markup_Tool loop
            if BR.Was_Clicked (Map, ID_TOOL_BASE + Ctrls.Control_ID (SM.Markup_Tool'Pos (T))) then
               V.Model.Tool := T;
               Set_Status (V, Tool_Tip (T));
            end if;
         end loop;

         if BR.Was_Clicked (Map, ID_BTN_UNDO) then
            declare
               Undone : Boolean := False;
            begin
               SM.Undo_Annotation (V.Model, Undone);
               Set_Status (V, (if Undone then "Undid last annotation" else "Nothing to undo"));
            end;
         end if;

         if BR.Was_Clicked (Map, ID_BTN_CLEAR) then
            SM.Clear_Annotations (V.Model);
            Set_Status (V, "Cleared all annotations");
         end if;

         for Ink in SM.Ink_Color loop
            if BR.Was_Clicked (Map, ID_INK_BASE + Ctrls.Control_ID (SM.Ink_Color'Pos (Ink))) then
               V.Model.Ink := Ink;
               Set_Status (V, "Markup ink: " & SM.Ink_Label (Ink));
            end if;
         end loop;

         if BR.Was_Clicked (Map, ID_INS_CROP) and then V.Model.Has_Crop then
            declare
               OK : Boolean := False;
            begin
               SM.Apply_Crop (V.Model, OK);
               if OK then
                  Set_Status
                    (V,
                     "Cropped to " & Trim_Nat (V.Model.Img_W) & " x "
                     & Trim_Nat (V.Model.Img_H) & " px");
                  Action := Action_Publish_Outlet;
               end if;
            end;
         end if;
      end if;

      Ctrls.Clear (Map);
      TT.Clear (V.Tips);
      UI.Fill_Rect (C, Full, Colors.face);

      if Full.w < 480 or else Full.h < 300 then
         return;
      end if;

      --  Compute balanced split position for current window width.
      if not V.Split_Sized then
         Split_Pos := (Split_Avail * 66) / 100;
      else
         Split_Pos := V.Split_Pos;
      end if;
      if Split_Avail > Min_Right + 7 then
         Split_Pos := Natural'Max (Min_Left, Natural'Min (Split_Pos, Split_Avail - Min_Right - 7));
      end if;

      -------------------------------------------------------------------------
      --  2. Declarative CuBit.UI.Boxes Layout Tree
      -------------------------------------------------------------------------
      declare
         Hero_Kind : constant Hero_Icon_Kind :=
           (if V.Capture_Denied or else V.Capture_Error then Icon_Hero_Warning
            elsif not V.Model.Has_Image then Icon_Hero_Capture
            else Icon_Hero_Photo);
         Hero_Title : constant String :=
           (if V.Model.Has_Image
            then Trim_Nat (V.Model.Img_W) & " x " & Trim_Nat (V.Model.Img_H) & " px"
            else "No capture");
         Hero_Sub : constant String :=
           (if not V.Model.Has_Image then "Waiting for frame"
            elsif V.Model.BG_Cutout_Done
            then "Cutout (" & Trim_Nat (V.Model.Transparent_Pct) & "% alpha)"
            else "Opaque RGBA");
         --  HIG Badges-for-Exceptions rule: reserve Add_Badge strictly for
         --  alert / restricted / fault states (never normal static nouns).
         Has_Ex_Badge : constant Boolean :=
           V.Capture_Denied
           or else V.Capture_Error
           or else V.Delay_Armed
           or else (V.Model.Has_Image and then (V.Model.Shielded_Policy or else Has_Redaction_Markup (V)));
         Ex_Badge_Text : constant String :=
           (if V.Capture_Denied then "Denied"
            elsif V.Capture_Error then "Error"
            elsif V.Delay_Armed then "Delay Active"
            else "Redacted");
         BG_Btn_Lbl : constant String :=
           (if V.Model.BG_Cutout_Done then "Restore BG" else "Auto Cutout");
         Hist_Rows_H : constant Natural :=
           24 + Natural'Max (2, Natural'Min (V.Model.History_Count, 6)) * 26 + 4;
      begin
         B.Clear (V.Layout);
         B.Begin_App_Shell (V.Layout, Margin => Metrics.Space_M, Spacing => Metrics.Space_S);

            --  Top Responsive Toolbar (single row at default width, wraps cleanly at narrow width)
            B.Begin_Toolbar
              (V.Layout, Spacing => Metrics.Space_S,
               Pad_X => Metrics.Space_S, Pad_Y => Metrics.Space_XS + 1);
               B.Begin_Flow_Row
                 (V.Layout, Spacing => Metrics.Space_S, Row_Spacing => Metrics.Space_XS,
                  Align => B.Align_Center, Width_Growth => B.Fill);
                  BR.Add_Icon_Button
                    (V.Layout, "Capture", B.Widget_Id (ID_BTN_CAPTURE),
                     Icon_Slot => Toolbar_Slot (Icon_Capture),
                     Icon_Size => 16,
                     Tone      => B.Button_Accent,
                     Shortcut  => Chord_Space);
                  B.Add_Segmented
                    (V.Layout, "Region|Window|Full",
                     SM.Capture_Mode'Pos (V.Model.Mode),
                     B.Widget_Id (ID_MODE_BASE));
                  B.Add_Segmented
                    (V.Layout, "Fit|100%|200%",
                     SM.Zoom_Mode'Pos (V.Model.Zoom),
                     B.Widget_Id (ID_ZOOM_BASE));
                  BR.Add_Icon_Button
                    (V.Layout, "Copy", B.Widget_Id (ID_BTN_COPY),
                     Icon_Slot       => Toolbar_Slot (Icon_Copy),
                     Icon_Size       => 16,
                     Enabled         => V.Model.Has_Image,
                     Accessible_Name => "Copy flattened image to clipboard");
                  BR.Add_Icon_Button
                    (V.Layout, "Save", B.Widget_Id (ID_BTN_SAVE),
                     Icon_Slot       => Toolbar_Slot (Icon_Save),
                     Icon_Size       => 16,
                     Enabled         => V.Model.Has_Image,
                     Accessible_Name => "Save lossless QOI image");
                  B.Add_Context_Help
                    (V.Layout, B.Widget_Id (ID_HELP_CAPTURE),
                     Title => "Screen Capture & Privacy",
                     Text  => "How CuBit captures and protects your screen." & ASCII.LF
                              & "Captures request explicit compositor consent under Desktop Capture Policy. "
                              & "Protected surfaces (such as Vault secrets) are automatically redacted "
                              & "before frames reach this app. Copy and Save bake Redact blocks into "
                              & "lossless RGBA QOI output. Global shortcuts: PrtSc, Super+Shift+4, Super+Shift+S.");
               B.End_Box (V.Layout);
            B.End_Box (V.Layout);

            --  Main Resizable Split: [Markup Rail + Preview Canvas] | [Scrollable Inspector]
            B.Begin_Split
              (V.Layout, B.Widget_Id (ID_SPLIT_MAIN),
               Position     => Split_Pos,
               Vertical     => True,
               Min_First    => Min_Left,
               Min_Second   => Min_Right,
               Divider_Size => 7);

               --  Left Pane: Compact Markup Tool Rail + Dark-Slate Preview Canvas
               B.Begin_Row
                 (V.Layout, Spacing => Metrics.Space_XS, Align => B.Align_Start,
                  Width_Growth => B.Fill, Height_Growth => B.Fill);
                  B.Begin_Panel
                    (V.Layout, Padding => 4, Spacing => 3,
                     Width_Growth => B.Shrink_Wrap, Height_Growth => B.Fill);
                     for T in SM.Markup_Tool loop
                        B.Add_Block
                          (V.Layout,
                           B.Widget_Id (ID_TOOL_BASE + Ctrls.Control_ID (SM.Markup_Tool'Pos (T))),
                           B.Fixed_Hint (30), B.Fixed_Hint (28));
                     end loop;
                     B.Add_Separator (V.Layout);
                     B.Add_Block
                       (V.Layout, B.Widget_Id (ID_BTN_UNDO),
                        B.Fixed_Hint (30), B.Fixed_Hint (28));
                     B.Add_Block
                       (V.Layout, B.Widget_Id (ID_BTN_CLEAR),
                        B.Fixed_Hint (30), B.Fixed_Hint (28));
                  B.End_Box (V.Layout);

                  B.Add_Block
                    (V.Layout, ID_CANVAS_AREA,
                     B.Expand_Hint (Minimum => 260),
                     B.Expand_Hint (Minimum => 180));
               B.End_Box (V.Layout);

               --  Right Pane: Scrollable Precision Form Inspector + Recent Captures
               B.Begin_Scroll
                 (V.Layout, B.Widget_Id (ID_INSPECTOR_SCROLL),
                  Scroll_Y      => V.Inspector_Scroll,
                  Min_Height    => 160,
                  Padding       => Metrics.Space_XS,
                  Spacing       => Metrics.Space_S,
                  Width_Growth  => B.Fill,
                  Height_Growth => B.Fill);

                  B.Begin_Section
                    (V.Layout, "Capture",
                     Padding => Metrics.Space_S, Spacing => Metrics.Space_S);
                     --  Hero Header with 32px CuBit Isometric icon + exception badge only
                     B.Begin_Row
                       (V.Layout, Spacing => Metrics.Space_S, Align => B.Align_Center,
                        Width_Growth => B.Fill);
                        B.Add_Icon (V.Layout, Hero_Slot (Hero_Kind), Edge => 32);
                        B.Begin_Column (V.Layout, Spacing => 4, Width_Growth => B.Fill);
                           B.Add_Label (V.Layout, Hero_Title, B.Heading_Text);
                           B.Add_Label (V.Layout, Hero_Sub, B.Muted_Text);
                           if Has_Ex_Badge then
                              B.Add_Badge (V.Layout, Ex_Badge_Text, B.Badge_Danger);
                           end if;
                        B.End_Box (V.Layout);
                     B.End_Box (V.Layout);

                     B.Add_Separator (V.Layout);

                     --  Aligned Precision Form (shared label spine, concise labels)
                     B.Begin_Form (V.Layout, Row_Spacing => Metrics.Space_S, Label_Gap => Metrics.Space_M);
                        B.Begin_Form_Row (V.Layout, "Delay");
                           B.Add_Spinner
                             (V.Layout, Delay_Label (V.Model.Delay_Sec),
                              B.Widget_Id (ID_DELAY_SPIN),
                              Can_Down        => V.Model.Delay_Sec > 0,
                              Can_Up          => V.Model.Delay_Sec < 10,
                              Width           => 96,
                              Accessible_Name => "Capture delay");
                           B.Add_Context_Help
                             (V.Layout, B.Widget_Id (ID_HELP_DELAY),
                              Title => "Capture Delay",
                              Text  => "Wait before capturing the screen." & ASCII.LF
                                       & "Choose 3, 5, or 10 seconds to open menus, hover tooltips, "
                                       & "or switch windows before the frame is grabbed.");
                        B.End_Box (V.Layout);

                        B.Begin_Form_Row (V.Layout, "Ink");
                           B.Begin_Flow_Row
                             (V.Layout, Spacing => Metrics.Space_S, Row_Spacing => Metrics.Space_XS,
                              Align => B.Align_Center, Width_Growth => B.Fill);
                              for Ink in SM.Ink_Color loop
                                 B.Add_Radio
                                   (V.Layout, SM.Ink_Label (Ink),
                                    Selected => V.Model.Ink = Ink,
                                    Id       => B.Widget_Id
                                      (ID_INK_BASE + Ctrls.Control_ID (SM.Ink_Color'Pos (Ink))));
                              end loop;
                           B.End_Box (V.Layout);
                        B.End_Box (V.Layout);

                        B.Begin_Form_Row (V.Layout, "Policy");
                           B.Add_Label
                             (V.Layout,
                              (if V.Model.Shielded_Policy then "Shielded" else "Standard"),
                              B.Body_Text);
                           B.Add_Context_Help
                             (V.Layout, B.Widget_Id (ID_HELP_POLICY),
                              Title => "Desktop Capture Policy",
                              Text  => "Protected windows are redacted by the compositor." & ASCII.LF
                                       & "Shielded surfaces such as Secrets Vault and credential dialogs "
                                       & "are blanked before frames reach screenshot.app. Manual Redact "
                                       & "blocks are baked into solid black pixels on Copy or Save.");
                        B.End_Box (V.Layout);
                     B.End_Box (V.Layout);

                     --  Direct frame actions (responsive Action Bar)
                     B.Begin_Action_Bar
                       (V.Layout, Spacing => Metrics.Space_S,
                        Row_Spacing => Metrics.Space_XS, Trailing => False);
                        BR.Add_Icon_Button
                          (V.Layout, BG_Btn_Lbl, B.Widget_Id (ID_INS_AUTO_BG),
                           Icon_Slot => Toolbar_Slot (Icon_Cutout),
                           Icon_Size => 16,
                           Enabled   => V.Model.Has_Image);
                        B.Add_Button
                          (V.Layout, "Apply Crop", B.Widget_Id (ID_INS_CROP),
                           Tone    => (if V.Model.Has_Crop then B.Button_Accent else B.Button_Normal),
                           Enabled => V.Model.Has_Crop);
                     B.End_Box (V.Layout);
                  B.End_Box (V.Layout);

                  B.Begin_Section
                    (V.Layout, "Recent Captures",
                     Padding => Metrics.Space_S, Spacing => Metrics.Space_XS);
                     B.Add_Block
                       (V.Layout, ID_HIST_AREA,
                        B.Expand_Hint (Minimum => 180),
                        B.Fixed_Hint (Hist_Rows_H));
                  B.End_Box (V.Layout);

               B.End_Box (V.Layout);
            B.End_Box (V.Layout);

            --  Quiet Status Bar with Raised Shortcut Keycaps
            B.Add_Status_Bar (V.Layout, ID_STATUS_BAR);
         B.End_Box (V.Layout);
      end;

      B.Arrange (V.Layout, Body_Bounds);
      BR.Clamp_Scroll (V.Layout, B.Widget_Id (ID_INSPECTOR_SCROLL), V.Inspector_Scroll);

      -------------------------------------------------------------------------
      --  3. Draw Declarative Tree + Handle Immediate-Mode Widget Activations
      -------------------------------------------------------------------------
      declare
         Extras : constant BR.Render_Extras :=
           (Icons            => Lookup_Icon'Access,
            Badges           => null,
            Tips             => V.Tips'Unchecked_Access,
            Dialog           => V.Help_Dialog'Unchecked_Access,
            Help_Art         => V.Help_Art'Unchecked_Access,
            Full_Bounds      => Full,
            Activate_Help_ID => V.Activate_Help_ID,
            others => <>);
         Idle_St : UI.State.UI_State;
      begin
         Current_View := V'Unchecked_Access;
         if Popup_Open then
            BR.Draw (C, Idle_St, Map, V.Layout, Colors, Full, Retained_Input => True, Extras => Extras);
         else
            BR.Draw (C, UI_St, Map, V.Layout, Colors, Full, Retained_Input => True, Extras => Extras);
         end if;
         Current_View := null;
         V.Activate_Help_ID := Ctrls.NO_CONTROL;
      end;

      if not Popup_Open then
         if BR.Activated (V.Layout, B.Widget_Id (ID_BTN_CAPTURE)) then
            Action := Action_Capture;
         elsif BR.Activated (V.Layout, B.Widget_Id (ID_BTN_COPY)) then
            Action := Action_Copy_Clipboard;
         elsif BR.Activated (V.Layout, B.Widget_Id (ID_BTN_SAVE)) then
            Action := Action_Save_QOI;
         end if;

         if BR.Activated (V.Layout, B.Widget_Id (ID_MODE_BASE)) then
            declare
               Val : constant Natural := BR.Value_Of (V.Layout, B.Widget_Id (ID_MODE_BASE));
            begin
               if Val <= SM.Capture_Mode'Pos (SM.Capture_Mode'Last) then
                  V.Model.Mode := SM.Capture_Mode'Val (Val);
                  Set_Status (V, "Capture mode: " & SM.Mode_Label (V.Model.Mode));
               end if;
            end;
         end if;

         if BR.Activated (V.Layout, B.Widget_Id (ID_ZOOM_BASE)) then
            declare
               Val : constant Natural := BR.Value_Of (V.Layout, B.Widget_Id (ID_ZOOM_BASE));
            begin
               if Val <= SM.Zoom_Mode'Pos (SM.Zoom_Mode'Last) then
                  V.Model.Zoom := SM.Zoom_Mode'Val (Val);
               end if;
            end;
         end if;

         if BR.Activated (V.Layout, B.Widget_Id (ID_DELAY_SPIN)) then
            V.Model.Delay_Sec :=
              Step_Delay (V.Model.Delay_Sec, BR.Spinner_Step_Of (V.Layout, B.Widget_Id (ID_DELAY_SPIN)));
            Set_Status (V, "Capture delay: " & Delay_Label (V.Model.Delay_Sec));
         end if;

         if BR.Activated (V.Layout, B.Widget_Id (ID_INS_AUTO_BG)) then
            if V.Model.BG_Cutout_Done then
               SM.Restore_Background (V.Model);
               Set_Status (V, "Restored original opaque background");
            else
               declare
                  Pct : Natural := 0;
               begin
                  SM.Auto_Remove_Background (V.Model, Pct);
                  Set_Status (V, "Smart background cutout: " & Trim_Nat (Pct) & "% transparent");
               end;
            end if;
            Action := Action_Publish_Outlet;
         end if;
      end if;

      -------------------------------------------------------------------------
      --  4. Draw Custom Blocks (Tool Rail, Preview Canvas, History Table)
      -------------------------------------------------------------------------
      Draw_Tool_Rail_Buttons (V, C, UI_St, Map, Colors, Popup_Open);
      Draw_Preview_Canvas (V, C, UI_St, Map, Colors, Popup_Open, Action);
      Draw_History_Table (V, C, UI_St, Map, Colors, Popup_Open);

      -------------------------------------------------------------------------
      --  5. Quiet Status Bar with Raised Keycaps (no duplicated dimensions)
      -------------------------------------------------------------------------
      declare
         Line      : SL.Line;
         Lead_Txt  : constant String :=
           (if V.Status_Len > 0 then V.Status_Text (1 .. V.Status_Len) else "");
         Right_Txt : constant String :=
           SM.Tool_Label (V.Model.Tool)
           & (if V.Model.Ann_Count > 0
              then " · " & Trim_Nat (V.Model.Ann_Count)
                   & (if V.Model.Ann_Count = 1 then " markup" else " markups")
              else "");
      begin
         SL.Clear (Line);
         SL.Add_Hint (Line, Chord_Space, "Capture");
         SL.Add_Hint (Line, Chord_Ctrl_C, "Copy");
         SL.Add_Hint (Line, Chord_Ctrl_S, "Save");
         SL.Add_Hint (Line, Chord_Ctrl_Z, "Undo");
         SL.Draw (C, B.Bounds (V.Layout, ID_STATUS_BAR), Colors, Lead_Txt, Line, Right_Txt);
      end;

      -------------------------------------------------------------------------
      --  6. Overlays (Menu bar, then modal dialog with Map cleared, else tooltip)
      -------------------------------------------------------------------------
      Menus.Draw
        (C, Map, V.Menu_State, Menu_Def, ID_MENU_BASE, Menu_Rect, Colors,
         Popup_Width => Menus.Required_Width (Menu_Def));

      if MD.Is_Open (V.Help_Dialog) then
         Ctrls.Clear (Map);
         MD.Draw (C, V.Help_Dialog, Full, Colors, V.Pointer_X, V.Pointer_Y);
      else
         TT.Draw (C, V.Tip, V.Tips, Full, Colors);
      end if;

      pragma Unreferenced (Damage);
   end Render;

   procedure Execute_Menu_Command
     (V      : in out View_State;
      Cmd    : Natural;
      Action : out View_Action)
   is
      Undone : Boolean := False;
      OK     : Boolean := False;
      Pct    : Natural := 0;
   begin
      Action := Action_None;
      case Cmd is
         when CMD_CAPTURE =>
            Action := Action_Capture;
         when CMD_COPY =>
            Action := Action_Copy_Clipboard;
         when CMD_SAVE =>
            Action := Action_Save_QOI;
         when CMD_CLOSE =>
            Action := Action_Close;
         when CMD_UNDO =>
            SM.Undo_Annotation (V.Model, Undone);
            Set_Status (V, (if Undone then "Undid last annotation" else "Nothing to undo"));
         when CMD_CLEAR =>
            SM.Clear_Annotations (V.Model);
            Set_Status (V, "Cleared all annotations");
         when CMD_CUTOUT =>
            if V.Model.BG_Cutout_Done then
               SM.Restore_Background (V.Model);
               Set_Status (V, "Restored original opaque background");
            else
               SM.Auto_Remove_Background (V.Model, Pct);
               Set_Status (V, "Smart background cutout: " & Trim_Nat (Pct) & "% transparent");
            end if;
            Action := Action_Publish_Outlet;
         when CMD_CROP =>
            SM.Apply_Crop (V.Model, OK);
            if OK then
               Set_Status
                 (V,
                  "Cropped to " & Trim_Nat (V.Model.Img_W) & " x "
                  & Trim_Nat (V.Model.Img_H) & " px");
               Action := Action_Publish_Outlet;
            end if;
         when CMD_Z_FIT =>
            V.Model.Zoom := SM.Zoom_Fit;
         when CMD_Z_100 =>
            V.Model.Zoom := SM.Zoom_100;
         when CMD_Z_200 =>
            V.Model.Zoom := SM.Zoom_200;
         when others =>
            null;
      end case;
   end Execute_Menu_Command;

   procedure Handle_Pointer
     (V       : in out View_State;
      Map     : in out CuBit.UI.Controls.Control_Map;
      Target  : CuBit.UI.Controls.Control_ID;
      PAction : CuBit.UI.Controls.Pointer_Action;
      Handled : out Boolean;
      Action  : out View_Action)
   is
   begin
      Handled := False;
      Action := Action_None;

      if MD.Is_Open (V.Help_Dialog) then
         declare
            Ans : MD.Answer;
         begin
            MD.Handle_Pointer (V.Help_Dialog, PAction, V.Pointer_X, V.Pointer_Y, Ans);
            pragma Unreferenced (Ans);
            Handled := True;
            return;
         end;
      end if;

      if Menus.Is_Open (V.Menu_State) or else Menus.Is_Menu_Control (ID_MENU_BASE, Target) then
         declare
            M_Def  : constant Menus.Model := Build_Menu_Model (V);
            Cmd    : Natural := 0;
            M_Hand : Boolean := False;
         begin
            Menus.Handle_Pointer (V.Menu_State, M_Def, Map, ID_MENU_BASE, Target, PAction, Cmd, M_Hand);
            if M_Hand then
               Execute_Menu_Command (V, Cmd, Action);
               Handled := True;
               return;
            end if;
         end;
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

      if MD.Is_Open (V.Help_Dialog) then
         declare
            Ans : MD.Answer;
         begin
            MD.Handle_Key (V.Help_Dialog, (Pressed => Key, Modifiers => Mods), Ans);
            pragma Unreferenced (Ans);
            Handled := True;
            return;
         end;
      end if;

      if Ctrl and then not Mods (Keys.Alt) and then not Mods (Keys.Shift) and then Key = Keys.Q then
         Action := Action_Close;
         Handled := True;
         return;
      end if;

      declare
         M_Def  : constant Menus.Model := Build_Menu_Model (V);
         Cmd    : Natural := 0;
         M_Hand : Boolean := False;
      begin
         Menus.Handle_Chord (V.Menu_State, M_Def, (Pressed => Key, Modifiers => Mods), Cmd, M_Hand);
         if M_Hand then
            Execute_Menu_Command (V, Cmd, Action);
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
               Set_Status (V, "Smart background cutout: " & Trim_Nat (Pct) & "% transparent");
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
               Set_Status
                 (V,
                  "Cropped to " & Trim_Nat (V.Model.Img_W) & " x "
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

   procedure Handle_Wheel
     (V       : in out View_State;
      X, Y    : Natural;
      Delta_Y : Integer;
      Handled : out Boolean)
   is
      Target    : constant B.Widget_Id := B.Scroll_Target (V.Layout, X, Y);
      Vp, Sb    : UI.Rect;
      C_H, MaxS, Clamped : Natural;
      Needs_Bar : Boolean;
      Step      : constant Natural := 3 * Metrics.Default_Row_Height;
   begin
      Handled := False;
      if Target = B.Widget_Id (ID_INSPECTOR_SCROLL) then
         B.Scroll_Info (V.Layout, Target, Vp, Sb, C_H, MaxS, Clamped, Needs_Bar);
         if Needs_Bar and then MaxS > 0 then
            if Delta_Y > 0 then
               V.Inspector_Scroll :=
                 (if V.Inspector_Scroll > Step then V.Inspector_Scroll - Step else 0);
            elsif Delta_Y < 0 then
               V.Inspector_Scroll := Natural'Min (MaxS, V.Inspector_Scroll + Step);
            end if;
            Handled := True;
         end if;
      end if;
   end Handle_Wheel;

   function Next_Tooltip_Deadline (V : View_State) return Unsigned_64 is
     (TT.Next_Deadline (V.Tip));

   procedure Tick_Tooltip
     (V      : in out View_State;
      Now_Ms : Unsigned_64;
      Damage : out UI.Rect)
   is
   begin
      TT.Tick (V.Tip, V.Tips, Now_Ms, Damage);
   end Tick_Tooltip;

   procedure Dismiss_Tooltip
     (V      : in out View_State;
      Damage : out UI.Rect)
   is
   begin
      TT.Dismiss (V.Tip, Damage);
   end Dismiss_Tooltip;

   procedure Pointer_Move_Tooltip
     (V      : in out View_State;
      Map    : Ctrls.Control_Map;
      X, Y   : Natural;
      Now_Ms : Unsigned_64;
      Damage : out UI.Rect)
   is
   begin
      V.Pointer_X := X;
      V.Pointer_Y := Y;
      TT.Pointer_At (V.Tip, V.Tips, Map, X, Y, Now_Ms, Damage);
   end Pointer_Move_Tooltip;
end Screenshot_View;
