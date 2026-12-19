------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  CuBit.UI Alloy View implementation for photos.app (APP-010.7).
--  Strictly composed from 3D-beveled CuBit.UI widgets with zero per-frame
--  heap allocations and direct fixed-point scanline image blitting.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with System.Storage_Elements;
with CuBit.Image;
with CuBit.UI.Icons;
with CuBit.UI.Widgets;
with CuBit.UI.Layout.Stacks;
with CuBit.UI.Status_Lines;
with CuBit.UI_Metrics;

package body Photos_View is
   package UI      renames CuBit.UI;
   package State   renames CuBit.UI.State;
   package Ctrls   renames CuBit.UI.Controls;
   package Combo   renames CuBit.UI.Combo_Boxes;
   package Menus   renames CuBit.UI.Menus;
   package Widgets renames CuBit.UI.Widgets;
   package Stacks  renames CuBit.UI.Layout.Stacks;
   package SL      renames CuBit.UI.Status_Lines;
   package Metrics renames CuBit.UI_Metrics;
   package Keys    renames CuBit.Keys;
   package PM      renames Photos_Model;
   package Img     renames CuBit.Image;

   use type Keys.Key;
   use type System.Address;
   use type System.Storage_Elements.Storage_Offset;
   use type PM.View_Mode, PM.Zoom_Mode, PM.Media_Kind, PM.Pix_Buf_Access, PM.Thumb_Buf_Access;
   use type State.Widget_ID;

   --  Control IDs
   ID_BTN_PREV     : constant Ctrls.Control_ID := 10;
   ID_BTN_NEXT     : constant Ctrls.Control_ID := 11;
   ID_MODE_BASE    : constant Ctrls.Control_ID := 12; -- 12..13
   ID_BTN_SLIDE    : constant Ctrls.Control_ID := 14;
   ID_ZOOM_BASE    : constant Ctrls.Control_ID := 15; -- 15..17
   ID_BTN_ROT_L    : constant Ctrls.Control_ID := 18;
   ID_BTN_ROT_R    : constant Ctrls.Control_ID := 19;
   ID_SEARCH_FIELD : constant Ctrls.Control_ID := 20;
   ID_BTN_INSPECT  : constant Ctrls.Control_ID := 21;

   ID_SPLIT_MAIN   : constant Ctrls.Control_ID := 30;
   ID_STAGE_SURF   : constant Ctrls.Control_ID := 31;
   ID_STRIP_SURF   : constant Ctrls.Control_ID := 32;
   ID_GRID_SURF    : constant Ctrls.Control_ID := 33;

   ID_BTN_WALL     : constant Ctrls.Control_ID := 40;
   ID_BTN_EXPORT   : constant Ctrls.Control_ID := 41;
   ID_SORT_COMBO   : constant Combo.ID_Base    := 200; -- 200..266
   ID_MENU_BASE    : constant Menus.ID_Base    := 500; -- 500..572

   MENU_HEIGHT     : constant Positive := 24;
   CMD_WALLPAPER   : constant Natural := 1;
   CMD_EXPORT      : constant Natural := 2;
   CMD_CLOSE       : constant Natural := 3;
   CMD_VIEW_PHOTO  : constant Natural := 10;
   CMD_VIEW_GRID   : constant Natural := 11;
   CMD_SLIDE       : constant Natural := 12;
   CMD_INSPECT     : constant Natural := 13;
   CMD_ZOOM_FIT    : constant Natural := 14;
   CMD_ZOOM_100    : constant Natural := 15;
   CMD_ZOOM_200    : constant Natural := 16;
   CMD_ROT_L       : constant Natural := 20;
   CMD_ROT_R       : constant Natural := 21;

   M_FILE_TXT      : aliased constant String := "File";
   M_VIEW_TXT      : aliased constant String := "View";
   M_IMAGE_TXT     : aliased constant String := "Image";
   MI_WALL_TXT     : aliased constant String := "Set as Wallpaper";
   MI_EXP_TXT      : aliased constant String := "Export PNG...";
   MI_CLOSE_TXT    : aliased constant String := "Close";
   MI_PHOTO_TXT    : aliased constant String := "Photo View";
   MI_GRID_TXT     : aliased constant String := "Grid View";
   MI_SLIDE_TXT    : aliased constant String := "Slideshow";
   MI_INSP_TXT     : aliased constant String := "Photo Inspector";
   MI_FIT_TXT      : aliased constant String := "Zoom to Fit";
   MI_100_TXT      : aliased constant String := "Actual Size (100%)";
   MI_200_TXT      : aliased constant String := "Zoom 200%";
   MI_ROTL_TXT     : aliased constant String := "Rotate Left";
   MI_ROTR_TXT     : aliased constant String := "Rotate Right";
   CHORD_CLOSE     : constant Keys.Chord := Keys."+" (Keys.Ctrl, Keys.Q);

   function Build_Menu_Model (V : View_State) return Menus.Model is
      Mdl : Menus.Model;
   begin
      Mdl.Menu_Count := 3;
      Mdl.Menus (1) := (Caption => M_FILE_TXT'Access, Mnemonic => 'F');
      Mdl.Menus (2) := (Caption => M_VIEW_TXT'Access, Mnemonic => 'V');
      Mdl.Menus (3) := (Caption => M_IMAGE_TXT'Access, Mnemonic => 'I');
      Mdl.Item_Count := 12;
      Mdl.Items (1) := (Parent => 1, Caption => MI_WALL_TXT'Access, Mnemonic => 'W', Command => CMD_WALLPAPER, others => <>);
      Mdl.Items (2) := (Parent => 1, Caption => MI_EXP_TXT'Access, Mnemonic => 'E', Command => CMD_EXPORT, Separator => True, others => <>);
      Mdl.Items (3) := (Parent => 1, Caption => MI_CLOSE_TXT'Access, Hint => CHORD_CLOSE, Mnemonic => 'Q', Command => CMD_CLOSE, others => <>);
      Mdl.Items (4) := (Parent => 2, Caption => MI_PHOTO_TXT'Access, Mnemonic => 'P', Command => CMD_VIEW_PHOTO, Checked => V.Model.Mode = PM.Mode_Photo, others => <>);
      Mdl.Items (5) := (Parent => 2, Caption => MI_GRID_TXT'Access, Hint => Keys."+" (Keys.G), Mnemonic => 'G', Command => CMD_VIEW_GRID, Checked => V.Model.Mode = PM.Mode_Grid, others => <>);
      Mdl.Items (6) := (Parent => 2, Caption => MI_SLIDE_TXT'Access, Hint => Keys."+" (Keys.S), Mnemonic => 'S', Command => CMD_SLIDE, Checked => V.Model.Slideshow_On, others => <>);
      Mdl.Items (7) := (Parent => 2, Caption => MI_INSP_TXT'Access, Hint => Keys."+" (Keys.I), Mnemonic => 'I', Command => CMD_INSPECT, Checked => V.Model.Show_Inspector, Separator => True, others => <>);
      Mdl.Items (8) := (Parent => 2, Caption => MI_FIT_TXT'Access, Hint => Keys."+" (Keys.F), Mnemonic => 'F', Command => CMD_ZOOM_FIT, Checked => V.Model.Zoom = PM.Zoom_Fit, others => <>);
      Mdl.Items (9) := (Parent => 2, Caption => MI_100_TXT'Access, Hint => Keys."+" (Keys.Digit_1), Mnemonic => '1', Command => CMD_ZOOM_100, Checked => V.Model.Zoom = PM.Zoom_100, others => <>);
      Mdl.Items (10) := (Parent => 2, Caption => MI_200_TXT'Access, Hint => Keys."+" (Keys.Digit_2), Mnemonic => '2', Command => CMD_ZOOM_200, Checked => V.Model.Zoom = PM.Zoom_200, others => <>);
      Mdl.Items (11) := (Parent => 3, Caption => MI_ROTL_TXT'Access, Mnemonic => 'L', Command => CMD_ROT_L, others => <>);
      Mdl.Items (12) := (Parent => 3, Caption => MI_ROTR_TXT'Access, Hint => Keys."+" (Keys.R), Mnemonic => 'R', Command => CMD_ROT_R, others => <>);
      return Mdl;
   end Build_Menu_Model;

   S_New  : aliased constant String := "Newest";
   S_Old  : aliased constant String := "Oldest";
   S_Name : aliased constant String := "Name A-Z";
   S_Size : aliased constant String := "Largest";

   function Sort_Model return Combo.Model is
      Def : Combo.Model;
   begin
      Def.Count := 4;
      Def.Choices (1) := (Caption => S_New'Access,  Enabled => True);
      Def.Choices (2) := (Caption => S_Old'Access,  Enabled => True);
      Def.Choices (3) := (Caption => S_Name'Access, Enabled => True);
      Def.Choices (4) := (Caption => S_Size'Access, Enabled => True);
      return Def;
   end Sort_Model;

   --  Static segment captions
   M_Photo : aliased constant String := "Photo";
   M_Grid  : aliased constant String := "Grid";
   Mode_Labels : constant Widgets.Tab_Title_List (1 .. 2) :=
     [M_Photo'Access, M_Grid'Access];

   Z_Fit : aliased constant String := "Fit";
   Z_100 : aliased constant String := "100%";
   Z_200 : aliased constant String := "200%";
   Zoom_Labels : constant Widgets.Tab_Title_List (1 .. 3) :=
     [Z_Fit'Access, Z_100'Access, Z_200'Access];

   --  Raised 3D keycap chords
   Chord_Left  : constant Keys.Chord := (Modifiers => Keys.No_Modifiers, Pressed => Keys.Left);
   Chord_Right : constant Keys.Chord := (Modifiers => Keys.No_Modifiers, Pressed => Keys.Right);
   Chord_S     : constant Keys.Chord := (Modifiers => Keys.No_Modifiers, Pressed => Keys.S);
   Chord_G     : constant Keys.Chord := (Modifiers => Keys.No_Modifiers, Pressed => Keys.G);
   Chord_R     : constant Keys.Chord := (Modifiers => Keys.No_Modifiers, Pressed => Keys.R);
   Chord_I     : constant Keys.Chord := (Modifiers => Keys.No_Modifiers, Pressed => Keys.I);

   function Trim_Nat (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      return S (S'First + 1 .. S'Last);
   end Trim_Nat;

   procedure Set_Status (V : in out View_State; Msg : String) is
      L : constant Natural := Natural'Min (Msg'Length, V.Status_Text'Length);
   begin
      V.Status_Text := [others => ' '];
      if L > 0 then
         V.Status_Text (1 .. L) := Msg (Msg'First .. Msg'First + L - 1);
      end if;
      V.Status_Len := L;
   end Set_Status;

   procedure Refresh_Default_Status (V : in out View_State) is
      Q : constant String := Img.Image (V.Model.Search_Query);
   begin
      if Q'Length > 0 then
         Set_Status
           (V,
            "Filter '" & Q & "'  |  " & Trim_Nat (V.Model.Visible_Count) & " of "
            & Trim_Nat (V.Model.Total_Count) & " items");
      else
         declare
            Raw_P : constant String := Img.Image (V.Model.Folder_Path);
            Show_P : constant String :=
              (if Raw_P'Length > 6 and then Raw_P (Raw_P'First .. Raw_P'First + 5) = "@home/"
               then Raw_P (Raw_P'First + 6 .. Raw_P'Last) else Raw_P);
         begin
            Set_Status
              (V,
               Show_P & "  |  "
               & Trim_Nat (V.Model.Selected_Pos) & " of " & Trim_Nat (V.Model.Visible_Count));
         end;
      end if;
   end Refresh_Default_Status;

   procedure Initialize (V : out View_State; Seed_Demo : Boolean := True) is
      Acc : Boolean := False;
   begin
      PM.Initialize (V.Model, Seed_Demo => Seed_Demo);
      V.Split_Pos := 0;
      V.Split_Sized := False;
      Combo.Set_Selection (V.Sort_Combo, Sort_Model, PM.Sort_Mode'Pos (V.Model.Sort) + 1);
      Search_Edits.Initialize (V.Search_Edit, "", Acc);
      pragma Unreferenced (Acc);
      V.Search_Focus := False;
      V.Panning := False;
      Refresh_Default_Status (V);
   end Initialize;

   ----------------------------------------------------------------------------
   --  Ultra-fast direct scanline image blitter (with HiDPI fallback)
   ----------------------------------------------------------------------------
   procedure Blit_Buffer
     (C       : UI.Canvas;
      Src     : Img.Pixel_Buffer;
      Src_W   : Positive;
      Src_H   : Positive;
      Dst_R   : UI.Rect;
      Crop_X  : Natural := 0;
      Crop_Y  : Natural := 0;
      Crop_W  : Natural := 0;
      Crop_H  : Natural := 0)
   is
      CW : constant Positive := (if Crop_W > 0 and then Crop_W <= Src_W then Crop_W else Src_W);
      CH : constant Positive := (if Crop_H > 0 and then Crop_H <= Src_H then Crop_H else Src_H);
      CX : constant Natural  := Natural'Min (Src_W - CW, Crop_X);
      CY : constant Natural  := Natural'Min (Src_H - CH, Crop_Y);
      Fast_Direct : constant Boolean :=
        C.addr /= System.Null_Address
        and then C.densityNumerator = 1
        and then C.densityDenominator = 1
        and then C.originX = 0
        and then C.originY = 0
        and then Dst_R.w > 0
        and then Dst_R.h > 0
        and then Dst_R.x + Dst_R.w <= C.width
        and then Dst_R.y + Dst_R.h <= C.height
        and then not C.clipEnabled;
   begin
      if Dst_R.w = 0 or else Dst_R.h = 0 then
         return;
      end if;
      declare
         Step_X   : constant Unsigned_32 :=
           Shift_Left (Unsigned_32 (CW), 16) / Unsigned_32 (Dst_R.w);
         Step_Y   : constant Unsigned_32 :=
           Shift_Left (Unsigned_32 (CH), 16) / Unsigned_32 (Dst_R.h);
         Src_Y_FP : Unsigned_32 := 0;
      begin
         if Fast_Direct then
            for SY in 0 .. Dst_R.h - 1 loop
               declare
                  IY       : constant Natural :=
                    CY + Natural'Min (CH - 1, Natural (Shift_Right (Src_Y_FP, 16)));
                  Row_Off  : constant Natural := Src'First + IY * Src_W + CX;
                  Row_Addr : constant System.Address :=
                    C.addr + System.Storage_Elements.Storage_Offset
                      ((Dst_R.y + SY) * C.pitch + Dst_R.x * 4);
                  type Scanline is array (0 .. Dst_R.w - 1) of Unsigned_32;
                  Dst      : Scanline with Import, Address => Row_Addr;
                  Src_X_FP : Unsigned_32 := 0;
               begin
                  for SX in 0 .. Dst_R.w - 1 loop
                     Dst (SX) := Src (Row_Off + Natural (Shift_Right (Src_X_FP, 16)));
                     Src_X_FP := Src_X_FP + Step_X;
                  end loop;
               end;
               Src_Y_FP := Src_Y_FP + Step_Y;
            end loop;
         else
            for SY in 0 .. Dst_R.h - 1 loop
               declare
                  IY      : constant Natural := CY + Natural'Min (CH - 1, (SY * CH) / Dst_R.h);
                  Row_Off : constant Natural := Src'First + IY * Src_W + CX;
               begin
                  for SX in 0 .. Dst_R.w - 1 loop
                     declare
                        IX : constant Natural := Natural'Min (CW - 1, (SX * CW) / Dst_R.w);
                     begin
                        UI.Set_Pixel (C, Dst_R.x + SX, Dst_R.y + SY, UI.Color (Src (Row_Off + IX)));
                     end;
                  end loop;
               end;
            end loop;
         end if;
      end;
   end Blit_Buffer;

   procedure Draw_Video_Badge
     (C     : UI.Canvas;
      Box   : UI.Rect;
      Dur_S : Natural)
   is
      M : constant Natural := Dur_S / 60;
      S : constant Natural := Dur_S mod 60;
      Lbl : constant String :=
        "VIDEO " & Trim_Nat (M) & ":" & (if S < 10 then "0" else "") & Trim_Nat (S);
      BW : constant Natural := UI.UI_Text_Width (Lbl) + 12;
      BH : constant Natural := UI.UI_Text_Height + 4;
   begin
      if Box.w > BW + 12 and then Box.h > BH + 12 then
         declare
            BR : constant UI.Rect := (Box.x + Box.w - BW - 6, Box.y + Box.h - BH - 6, BW, BH);
         begin
            UI.Fill_Rect (C, BR, UI.Color (16#FF11_1827#));
            UI.Stroke_Rect (C, BR, UI.Color (16#FF64_748B#), UI.Color (16#FF33_4155#));
            UI.Draw_UI_Text_Transparent (C, BR.x + 6, BR.y + 2, Lbl, UI.Color (16#FFF8_FAFC#));
         end;
      end if;
   end Draw_Video_Badge;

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
      Action : out Host_Action)
   is
      Pad      : constant Natural := Metrics.Space_M;
      Bar_H    : constant Natural := 38;
      Status_H : constant Natural := 24;
      Status_R : constant UI.Rect :=
        (Full.x,
         (if Full.h > Status_H then Full.y + Full.h - Status_H else Full.y),
         Full.w,
         Natural'Min (Status_H, Full.h));
      Menu_Rect : constant UI.Rect := (Full.x, Full.y, Full.w, Natural'Min (MENU_HEIGHT, Full.h));
      Work_H   : constant Natural :=
        (if Full.h > Status_H + Menu_Rect.h then Full.h - Status_H - Menu_Rect.h else 0);
      Root_V   : Stacks.VStack :=
        Stacks.Make_VStack ((X => Stacks.Layout_Coord (Full.x),
                             Y => Stacks.Layout_Coord (Full.y + Menu_Rect.h),
                             W => Stacks.Layout_Coord (Full.w),
                             H => Stacks.Layout_Coord (Work_H)),
                            Gap => 0);
      Menu_Def : constant Menus.Model := Build_Menu_Model (V);
      Top_Box  : Stacks.Box;
      Body_Box : Stacks.Box;
      Sort_R   : UI.Rect := (0, 0, 0, 0);
      S_Def    : constant Combo.Model := Sort_Model;
      Sort_Open : constant Boolean :=
        Combo.Is_Open (V.Sort_Combo) or else Menus.Is_Open (V.Menu_State);
      Left_Pane, Right_Pane : UI.Rect;
      Btn_R    : UI.Widget_Result;
      Search_Str : constant String := Search_Edits.Content (V.Search_Edit);
   begin
      Action := Action_None;
      UI.Fill_Rect (C, Full, Colors.face);

      -------------------------------------------------------------------------
      --  1. Single Clean Alloy Toolbar (Nav, Photo|Grid, Search, Zoom, Rotate, Info)
      -------------------------------------------------------------------------
      Stacks.Take_Top (Root_V, Stacks.Layout_Coord (Bar_H), Top_Box);
      declare
         Bar_R   : constant UI.Rect := Stacks.To_Rect (Top_Box);
         Inner   : constant UI.Rect :=
           (Bar_R.x + Pad, Bar_R.y + 5,
            (if Bar_R.w > 2 * Pad then Bar_R.w - 2 * Pad else 0), 28);
         Row_H   : Stacks.HStack := Stacks.Make_HStack (Stacks.To_Box (Inner), Gap => Metrics.Space_S);
         Slot    : Stacks.Box;
         Mode_I  : Natural := PM.View_Mode'Pos (V.Model.Mode);
         Mode_C  : Boolean := False;
         Zoom_I  : Natural := PM.Zoom_Mode'Pos (V.Model.Zoom);
         Zoom_C  : Boolean := False;
         Prev_W  : constant Natural := 30;
         Next_W  : constant Natural := 30;
         Slide_L : constant String := (if V.Model.Slideshow_On then "Stop" else "Slide");
         Slide_W : constant Natural := Widgets.Button_Width (Slide_L, Chord_S);
         RotL_W  : constant Natural := Widgets.Button_Width ("Rot L");
         RotR_W  : constant Natural := Widgets.Button_Width ("Rot R");
         Info_W  : constant Natural := Widgets.Button_Width ("Inspector", Chord_I);
      begin
         Widgets.Toolbar (C, Bar_R, Colors);

         Stacks.Take_Left (Row_H, Stacks.Layout_Coord (Prev_W), Slot);
         declare
            PR : constant UI.Rect := Stacks.To_Rect (Slot);
         begin
            Widgets.Button (C, UI_St, Map, ID_BTN_PREV, PR, Damage, Colors, "", Btn_R);
            CuBit.UI.Icons.Draw
              (C, PR.x + (if PR.w > 16 then (PR.w - 16) / 2 else 0),
               PR.y + (if PR.h > 16 then (PR.h - 16) / 2 else 0), CuBit.UI.Icons.Go_Back);
         end;
         if Btn_R.activated then
            PM.Step_Prev (V.Model);
            Refresh_Default_Status (V);
            Action := Action_Selection_Changed;
         end if;

         Stacks.Take_Left (Row_H, Stacks.Layout_Coord (Next_W), Slot);
         declare
            NR : constant UI.Rect := Stacks.To_Rect (Slot);
         begin
            Widgets.Button (C, UI_St, Map, ID_BTN_NEXT, NR, Damage, Colors, "", Btn_R);
            CuBit.UI.Icons.Draw
              (C, NR.x + (if NR.w > 16 then (NR.w - 16) / 2 else 0),
               NR.y + (if NR.h > 16 then (NR.h - 16) / 2 else 0), CuBit.UI.Icons.Go_Forward);
         end;
         if Btn_R.activated then
            PM.Step_Next (V.Model);
            Refresh_Default_Status (V);
            Action := Action_Selection_Changed;
         end if;

         Stacks.Take_Left (Row_H, 124, Slot);
         Widgets.Segmented_Control
           (C, UI_St, Map, ID_MODE_BASE, Stacks.To_Rect (Slot), Damage, Colors,
            Mode_Labels, Mode_I, Mode_C);
         if Mode_C and then Mode_I <= 1 then
            V.Model.Mode := PM.View_Mode'Val (Mode_I);
            Refresh_Default_Status (V);
         end if;

         Stacks.Take_Left (Row_H, Stacks.Layout_Coord (Slide_W), Slot);
         Widgets.Button
           (C, UI_St, Map, ID_BTN_SLIDE, Stacks.To_Rect (Slot), Damage, Colors,
            Slide_L, Btn_R, hint => Chord_S);
         if Btn_R.activated then
            V.Model.Slideshow_On := not V.Model.Slideshow_On;
            if V.Model.Slideshow_On then
               V.Model.Mode := PM.Mode_Photo;
               Set_Status (V, "Slideshow playing (3s interval) — press S to stop");
            else
               Refresh_Default_Status (V);
            end if;
         end if;

         --  Right group: Inspector [I], Rot R, Rot L, Fit|100%|200%, Sort combo
         Stacks.Take_Right (Row_H, Stacks.Layout_Coord (Info_W), Slot);
         Widgets.Button
           (C, UI_St, Map, ID_BTN_INSPECT, Stacks.To_Rect (Slot), Damage, Colors,
            "Inspector", Btn_R, hint => Chord_I);
         if Btn_R.activated then
            V.Model.Show_Inspector := not V.Model.Show_Inspector;
         end if;

         Stacks.Take_Right (Row_H, Stacks.Layout_Coord (RotR_W), Slot);
         Widgets.Button (C, UI_St, Map, ID_BTN_ROT_R, Stacks.To_Rect (Slot), Damage, Colors, "Rot R", Btn_R);
         if Btn_R.activated then
            PM.Rotate_Active (V.Model, Clockwise => True);
            Set_Status (V, "Rotated 90 deg clockwise");
            Action := Action_Selection_Changed;
         end if;

         Stacks.Take_Right (Row_H, Stacks.Layout_Coord (RotL_W), Slot);
         Widgets.Button (C, UI_St, Map, ID_BTN_ROT_L, Stacks.To_Rect (Slot), Damage, Colors, "Rot L", Btn_R);
         if Btn_R.activated then
            PM.Rotate_Active (V.Model, Clockwise => False);
            Set_Status (V, "Rotated 90 deg counter-clockwise");
            Action := Action_Selection_Changed;
         end if;

         Stacks.Take_Right (Row_H, 152, Slot);
         Widgets.Segmented_Control
           (C, UI_St, Map, ID_ZOOM_BASE, Stacks.To_Rect (Slot), Damage, Colors,
            Zoom_Labels, Zoom_I, Zoom_C);
         if Zoom_C and then Zoom_I <= 2 then
            V.Model.Zoom := PM.Zoom_Mode'Val (Zoom_I);
            V.Model.Pan_X := 0;
            V.Model.Pan_Y := 0;
         end if;

         Stacks.Take_Right (Row_H, Stacks.Layout_Coord (Combo.Preferred_Width (S_Def, Min_Width => 92)), Slot);
         Sort_R := Stacks.To_Rect (Slot);

         --  Center flexible Search box (filename, EXIF date/camera, or object tags)
         Slot := Stacks.Remaining_H (Row_H);
         declare
            SR      : constant UI.Rect := Stacks.To_Rect (Slot);
            Display : constant String :=
              (if Search_Str'Length > 0 or else V.Search_Focus
               then Search_Str else "Search name, EXIF date (2026-10), tags... [/]");
         begin
            if V.Search_Focus then
               UI_St.keyboardItem := State.Widget_ID (ID_SEARCH_FIELD);
               UI_St.textCursor := Search_Edits.Cursor (V.Search_Edit) - 1;
               UI_St.textSelectionStart := Search_Edits.Selection_First (V.Search_Edit) - 1;
               UI_St.textSelectionEnd := Search_Edits.Selection_Last (V.Search_Edit) - 1;
            elsif UI_St.keyboardItem = State.Widget_ID (ID_SEARCH_FIELD) then
               UI_St.keyboardItem := State.NO_ITEM;
            end if;
            Widgets.Text_Field (C, UI_St, Map, ID_SEARCH_FIELD, SR, Damage, Colors, Display, Btn_R);
            if Btn_R.activated or else (UI_St.pointer.pressed and then UI.Point_In_Rect (UI_St.pointer.x, UI_St.pointer.y, SR)) then
               V.Search_Focus := True;
            elsif UI_St.pointer.pressed and then not UI.Point_In_Rect (UI_St.pointer.x, UI_St.pointer.y, SR) then
               V.Search_Focus := False;
            end if;
         end;
      end;

      -------------------------------------------------------------------------
      --  2. Main Workspace (Split_Pane with Collapsible Inspector)
      -------------------------------------------------------------------------
      Body_Box := Stacks.Remaining_V (Root_V);
      declare
         Body_R : constant UI.Rect := Stacks.To_Rect (Body_Box);
         Main_R : constant UI.Rect :=
           (Body_R.x + Pad, Body_R.y + Metrics.Space_S,
            (if Body_R.w > 2 * Pad then Body_R.w - 2 * Pad else 0),
            (if Body_R.h > 2 * Metrics.Space_S then Body_R.h - 2 * Metrics.Space_S else 0));
      begin
         if V.Model.Show_Inspector then
            if not V.Split_Sized and then Main_R.w > 420 then
               V.Split_Pos := (Main_R.w * 69) / 100;
               V.Split_Sized := True;
            end if;
            Widgets.Split_Pane
              (C, UI_St, Map, ID_SPLIT_MAIN, Main_R, Damage, Colors,
               vertical => True, position => V.Split_Pos,
               first => Left_Pane, second => Right_Pane, minFirst => 480, minSecond => 328);
         else
            Left_Pane := Main_R;
            Right_Pane := (0, 0, 0, 0);
         end if;
      end;

      -------------------------------------------------------------------------
      --  2A. Left Pane: Photo Stage + Filmstrip OR Scannable Grid Preview
      -------------------------------------------------------------------------
      if V.Model.Mode = PM.Mode_Photo then
         declare
            Strip_H : constant Natural := 114;
            Gap     : constant Natural := Metrics.Space_S;
            Stage_H : constant Natural :=
              (if Left_Pane.h > Strip_H + Gap then Left_Pane.h - Strip_H - Gap else Left_Pane.h);
            Stage_R : constant UI.Rect := (Left_Pane.x, Left_Pane.y, Left_Pane.w, Stage_H);
            Strip_R : constant UI.Rect :=
              (Left_Pane.x, Left_Pane.y + Stage_H + Gap, Left_Pane.w,
               (if Left_Pane.h > Stage_H + Gap then Left_Pane.h - Stage_H - Gap else 0));
            Stage_In : constant UI.Rect :=
              (Stage_R.x + 2, Stage_R.y + 2,
               (if Stage_R.w > 4 then Stage_R.w - 4 else 0),
               (if Stage_R.h > 4 then Stage_R.h - 4 else 0));
         begin
            --  Deep sunken dark-slate photo stage (#222830)
            UI.Fill_Rect (C, Stage_R, UI.Color (16#FF22_2830#));
            UI.Stroke_Rect (C, Stage_R, Colors.edge, Colors.highlight);
            if Stage_In.w > 4 and then Stage_In.h > 4 then
               UI.Stroke_Rect (C, (Stage_R.x + 1, Stage_R.y + 1, Stage_R.w - 2, Stage_R.h - 2),
                               UI.Color (16#FF16_1B22#), UI.Color (16#FF3B_4552#));
            end if;

            if PM.Has_Selection (V.Model)
              and then V.Model.Cache (2).Pixels /= null
              and then V.Model.Cache (2).W > 0
              and then V.Model.Cache (2).H > 0
              and then Stage_In.w > 32
              and then Stage_In.h > 32
            then
               declare
                  Pad_S  : constant Natural := 18;
                  AvailW : constant Natural := Stage_In.w - 2 * Pad_S;
                  AvailH : constant Natural := Stage_In.h - 2 * Pad_S;
                  SW     : constant Positive := V.Model.Cache (2).W;
                  SH     : constant Positive := V.Model.Cache (2).H;
                  DW, DH : Natural;
                  DX, DY : Natural;
                  Crop_X, Crop_Y : Natural := 0;
                  Crop_W : Natural := SW;
                  Crop_H : Natural := SH;
                  Cur_P  : PM.Photo_Entry renames V.Model.Photos (PM.Active_Index (V.Model));
               begin
                  case V.Model.Zoom is
                     when PM.Zoom_Fit =>
                        if SW * AvailH > AvailW * SH then
                           DW := AvailW;
                           DH := Natural'Max (1, (SH * AvailW) / SW);
                        else
                           DH := AvailH;
                           DW := Natural'Max (1, (SW * AvailH) / SH);
                        end if;
                     when PM.Zoom_100 =>
                        DW := Natural'Min (AvailW, SW);
                        DH := Natural'Min (AvailH, SH);
                        if SW > DW then
                           Crop_W := DW;
                           Crop_X := Natural (Integer'Max (0, Integer'Min (SW - DW, (SW - DW) / 2 - V.Model.Pan_X)));
                        end if;
                        if SH > DH then
                           Crop_H := DH;
                           Crop_Y := Natural (Integer'Max (0, Integer'Min (SH - DH, (SH - DH) / 2 - V.Model.Pan_Y)));
                        end if;
                     when PM.Zoom_200 =>
                        DW := Natural'Min (AvailW, SW * 2);
                        DH := Natural'Min (AvailH, SH * 2);
                        Crop_W := Natural'Min (SW, Natural'Max (1, DW / 2));
                        Crop_H := Natural'Min (SH, Natural'Max (1, DH / 2));
                        Crop_X := Natural (Integer'Max (0, Integer'Min (SW - Crop_W, (SW - Crop_W) / 2 - V.Model.Pan_X / 2)));
                        Crop_Y := Natural (Integer'Max (0, Integer'Min (SH - Crop_H, (SH - Crop_H) / 2 - V.Model.Pan_Y / 2)));
                  end case;

                  DX := Stage_In.x + (Stage_In.w - DW) / 2;
                  DY := Stage_In.y + (Stage_In.h - DH) / 2;
                  UI.Fill_Rect (C, (DX - 1, DY - 1, DW + 2, DH + 2), UI.Color (16#FF12_161C#));
                  Blit_Buffer (C, V.Model.Cache (2).Pixels.all, SW, SH, (DX, DY, DW, DH),
                               Crop_X, Crop_Y, Crop_W, Crop_H);
                  if Cur_P.Kind = PM.Kind_Video then
                     Draw_Video_Badge (C, (DX, DY, DW, DH), Cur_P.Duration_S);
                  end if;

                  --  Click-drag pan when zoomed in
                  Ctrls.Add_Surface (Map, ID_STAGE_SURF, Stage_In);
                  if V.Model.Zoom /= PM.Zoom_Fit then
                     if UI.Point_In_Rect (UI_St.pointer.x, UI_St.pointer.y, Stage_In)
                       and then UI_St.pointer.pressed
                     then
                        V.Panning := True;
                        V.Pan_Origin_X := UI_St.pointer.x;
                        V.Pan_Origin_Y := UI_St.pointer.y;
                        V.Pan_Start_X := V.Model.Pan_X;
                        V.Pan_Start_Y := V.Model.Pan_Y;
                     elsif V.Panning and then UI_St.pointer.down then
                        V.Model.Pan_X := V.Pan_Start_X + Integer (UI_St.pointer.x) - Integer (V.Pan_Origin_X);
                        V.Model.Pan_Y := V.Pan_Start_Y + Integer (UI_St.pointer.y) - Integer (V.Pan_Origin_Y);
                     elsif V.Panning and then UI_St.pointer.released then
                        V.Panning := False;
                     end if;
                  end if;
               end;
            else
               declare
                  Msg : constant String := "No matching photos in folder";
                  MW  : constant Natural := UI.UI_Text_Width (Msg);
               begin
                  UI.Draw_UI_Text_Transparent
                    (C, Stage_In.x + (if Stage_In.w > MW then (Stage_In.w - MW) / 2 else 0),
                     Stage_In.y + Stage_In.h / 2 - UI.UI_Text_Height / 2,
                     Msg, UI.Color (16#FF94_A3B8#));
               end;
            end if;

            --  Bottom Sunken Beveled Filmstrip Tray
            if Strip_R.h >= 72 then
               UI.Fill_Rect (C, Strip_R, UI.Color (16#FFD0_D8E2#));
               UI.Stroke_Rect (C, Strip_R, Colors.edge, Colors.highlight);
               Ctrls.Add_Surface (Map, ID_STRIP_SURF, Strip_R);

               declare
                  Tile_W   : constant Natural := 104;
                  Tile_H   : constant Natural := 66;
                  Tile_Gap : constant Natural := 10;
                  Step_X   : constant Natural := Tile_W + Tile_Gap;
                  Start_X  : constant Natural := Strip_R.x + 12;
                  Tile_Y   : constant Natural := Strip_R.y + 12;
                  Max_Vis  : constant Natural :=
                    (if Strip_R.w > 24 then (Strip_R.w - 24 + Tile_Gap) / Step_X else 1);
                  First_V  : Positive := 1;
               begin
                  if V.Model.Selected_Pos > Max_Vis and then V.Model.Visible_Count > Max_Vis then
                     First_V := Natural'Min (V.Model.Visible_Count - Max_Vis + 1, V.Model.Selected_Pos - Max_Vis / 2);
                  end if;
                  for Slot_I in 0 .. Max_Vis - 1 loop
                     declare
                        V_Pos : constant Natural := First_V + Slot_I;
                     begin
                        exit when V_Pos > V.Model.Visible_Count;
                        declare
                           P      : PM.Photo_Entry renames V.Model.Photos (V.Model.Visible (V_Pos));
                           TX     : constant Natural := Start_X + Slot_I * Step_X;
                           FrameR : constant UI.Rect := (TX, Tile_Y, Tile_W, Tile_H);
                           ImgR   : constant UI.Rect := (TX + 3, Tile_Y + 3, Tile_W - 6, Tile_H - 6);
                           Sel    : constant Boolean := (V_Pos = V.Model.Selected_Pos);
                        begin
                           exit when TX + Tile_W > Strip_R.x + Strip_R.w - 8;
                           if Sel then
                              UI.Fill_Rect (C, (TX - 2, Tile_Y - 2, Tile_W + 4, Tile_H + 4), Colors.accent);
                              UI.Fill_Rect (C, FrameR, UI.Color (16#FFF8_FAFC#));
                           else
                              UI.Fill_Rect (C, FrameR, Colors.face);
                              UI.Stroke_Rect (C, FrameR, Colors.highlight, Colors.edge);
                           end if;

                           if P.Thumb_Ready and then P.Thumb /= null then
                              declare
                                 T_Buf : Img.Pixel_Buffer (0 .. PM.Thumb_Px - 1)
                                   with Import, Address => P.Thumb.all (0)'Address;
                              begin
                                 Blit_Buffer (C, T_Buf, PM.Thumb_W, PM.Thumb_H, ImgR);
                              end;
                           end if;
                           if P.Kind = PM.Kind_Video then
                              Draw_Video_Badge (C, ImgR, P.Duration_S);
                           end if;

                           if Sel then
                              declare
                                 Max_CW : constant Natural :=
                                   Natural'Min (Tile_W + 96, (if Strip_R.w > 16 then Strip_R.w - 16 else Tile_W));
                                 Cap : constant String := UI.Fit_UI_Text (Img.Image (P.Filename), Max_CW);
                                 CW  : constant Natural := UI.Emphasis_Text_Width (Cap);
                                 CX  : constant Natural :=
                                   Natural'Max (Strip_R.x + 8,
                                                Natural'Min (Strip_R.x + Strip_R.w - CW - 8,
                                                             (if TX + Tile_W / 2 > CW / 2 then TX + Tile_W / 2 - CW / 2 else Strip_R.x + 8)));
                              begin
                                 UI.Draw_Emphasis_Text_Transparent
                                   (C, CX, Tile_Y + Tile_H + 6, Cap, Colors.text);
                              end;
                           end if;

                           if not Sort_Open and then UI_St.pointer.pressed
                             and then UI.Point_In_Rect (UI_St.pointer.x, UI_St.pointer.y, FrameR)
                           then
                              PM.Select_Visible (V.Model, V_Pos);
                              Refresh_Default_Status (V);
                              Action := Action_Selection_Changed;
                              State.Request_Followup_Render (UI_St);
                           end if;
                        end;
                     end;
                  end loop;
               end;
            end if;
         end;

      else
         ----------------------------------------------------------------------
         --  Mode_Grid: Clean Scannable Multi-Column Folder Thumbnail Grid
         ----------------------------------------------------------------------
         declare
            Grid_R : constant UI.Rect := Left_Pane;
         begin
            UI.Fill_Rect (C, Grid_R, UI.Color (16#FFD0_D8E2#));
            UI.Stroke_Rect (C, Grid_R, Colors.edge, Colors.highlight);
            Ctrls.Add_Surface (Map, ID_GRID_SURF, Grid_R);

            if V.Model.Visible_Count = 0 then
               declare
                  Msg : constant String := "No matching photos in folder";
                  MW  : constant Natural := UI.UI_Text_Width (Msg);
               begin
                  UI.Draw_UI_Text_Transparent
                    (C, Grid_R.x + (if Grid_R.w > MW then (Grid_R.w - MW) / 2 else 0),
                     Grid_R.y + Grid_R.h / 2 - UI.UI_Text_Height / 2, Msg, Colors.muted);
               end;
            else
               declare
                  Pad_G  : constant Natural := 12;
                  Gap_G  : constant Natural := 12;
                  Cols   : constant Positive :=
                    (if Grid_R.w >= 720 then 4 elsif Grid_R.w >= 520 then 3 else 2);
                  Card_W : constant Natural :=
                    (if Grid_R.w > 2 * Pad_G + (Cols - 1) * Gap_G
                     then (Grid_R.w - 2 * Pad_G - (Cols - 1) * Gap_G) / Cols
                     else 160);
                  Pic_H  : constant Natural := (Card_W * 60) / 100;
                  Card_H : constant Natural := Pic_H + 50;
               begin
                  for V_Pos in 1 .. V.Model.Visible_Count loop
                     declare
                        Col  : constant Natural := (V_Pos - 1) mod Cols;
                        Row  : constant Natural := (V_Pos - 1) / Cols;
                        CX   : constant Natural := Grid_R.x + Pad_G + Col * (Card_W + Gap_G);
                        CY   : constant Natural := Grid_R.y + Pad_G + Row * (Card_H + Gap_G);
                        Card : constant UI.Rect := (CX, CY, Card_W, Card_H);
                        PicR : constant UI.Rect := (CX + 6, CY + 6, Card_W - 12, Pic_H);
                        P    : PM.Photo_Entry renames V.Model.Photos (V.Model.Visible (V_Pos));
                        Sel  : constant Boolean := (V_Pos = V.Model.Selected_Pos);
                     begin
                        exit when CY + Card_H > Grid_R.y + Grid_R.h - 6;

                        if Sel then
                           UI.Fill_Rect (C, (CX - 2, CY - 2, Card_W + 4, Card_H + 4), Colors.accent);
                           UI.Fill_Rect (C, Card, UI.Color (16#FFF4_F8FB#));
                        else
                           UI.Draw_Raised_Box (C, Card, Colors);
                        end if;

                        if P.Thumb_Ready and then P.Thumb /= null then
                           declare
                              T_Buf : Img.Pixel_Buffer (0 .. PM.Thumb_Px - 1)
                                with Import, Address => P.Thumb.all (0)'Address;
                           begin
                              Blit_Buffer (C, T_Buf, PM.Thumb_W, PM.Thumb_H, PicR);
                           end;
                        end if;
                        UI.Stroke_Rect (C, PicR, Colors.edge, Colors.edge);
                        if P.Kind = PM.Kind_Video then
                           Draw_Video_Badge (C, PicR, P.Duration_S);
                        end if;

                        declare
                           Name  : constant String := UI.Fit_UI_Text (Img.Image (P.Filename), Card_W - 14);
                           DateS : constant String :=
                             (if P.EXIF.Date_Taken.Len >= 10
                              then P.EXIF.Date_Taken.Data (1 .. 10) & " - " else "");
                           Sub   : constant String := UI.Fit_UI_Text (DateS & Img.Image (P.Tags), Card_W - 14);
                        begin
                           if Sel then
                              UI.Draw_Emphasis_Text_Transparent (C, CX + 7, CY + Pic_H + 12, Name, Colors.text);
                           else
                              UI.Draw_UI_Text_Transparent (C, CX + 7, CY + Pic_H + 12, Name, Colors.text);
                           end if;
                           UI.Draw_UI_Text_Transparent (C, CX + 7, CY + Pic_H + 29, Sub, Colors.muted);
                        end;

                        if not Sort_Open and then UI_St.pointer.pressed
                          and then UI.Point_In_Rect (UI_St.pointer.x, UI_St.pointer.y, Card)
                        then
                           if Sel then
                              V.Model.Mode := PM.Mode_Photo;
                           else
                              PM.Select_Visible (V.Model, V_Pos);
                           end if;
                           Refresh_Default_Status (V);
                           Action := Action_Selection_Changed;
                           State.Request_Followup_Render (UI_St);
                        end if;
                     end;
                  end loop;
               end;
            end if;
         end;
      end if;

      -------------------------------------------------------------------------
      --  2B. Right Pane: Collapsible Photo Info + Camera & EXIF Inspector
      -------------------------------------------------------------------------
      if V.Model.Show_Inspector and then Right_Pane.w >= 240 then
         declare
            Side_V   : Stacks.VStack :=
              Stacks.Make_VStack (Stacks.To_Box (Right_Pane), Gap => Metrics.Space_M);
            Info_Box : Stacks.Box;
            Exif_Box : Stacks.Box;
            Info_In  : UI.Rect;
            Exif_In  : UI.Rect;
         begin
            Stacks.Take_Top (Side_V, 186, Info_Box);
            Widgets.Group_Box
              (C, Stacks.To_Rect (Info_Box), Colors, "Photo Info", Info_In, padding => 10);

            if PM.Has_Selection (V.Model) then
               declare
                  P   : PM.Photo_Entry renames V.Model.Photos (PM.Active_Index (V.Model));
                  IV  : Stacks.VStack := Stacks.Make_VStack (Stacks.To_Box (Info_In), Gap => 6);
                  Row : Stacks.Box;
                  RH  : constant Natural := 20;
               begin
                  Stacks.Take_Top (IV, Stacks.Layout_Coord (RH), Row);
                  Widgets.Key_Value (C, Stacks.To_Rect (Row), Colors, "File:", Img.Image (P.Filename));

                  Stacks.Take_Top (IV, Stacks.Layout_Coord (RH), Row);
                  Widgets.Key_Value (C, Stacks.To_Rect (Row), Colors, "Format:",
                                     (if P.Kind = PM.Kind_Video then "Video (Preview)"
                                      else Img.Format_Name (P.Format)));

                  Stacks.Take_Top (IV, Stacks.Layout_Coord (RH), Row);
                  Widgets.Key_Value (C, Stacks.To_Rect (Row), Colors, "Dimensions:",
                                     Trim_Nat (P.Orig_W) & " x " & Trim_Nat (P.Orig_H) & " px");

                  Stacks.Take_Top (IV, Stacks.Layout_Coord (RH), Row);
                  Widgets.Key_Value (C, Stacks.To_Rect (Row), Colors, "File Size:",
                                     PM.Format_Size (P.File_Bytes));

                  Stacks.Take_Top (IV, Stacks.Layout_Coord (RH), Row);
                  Widgets.Key_Value (C, Stacks.To_Rect (Row), Colors, "Tags:",
                                     UI.Fit_UI_Text (Img.Image (P.Tags),
                                                     (if Info_In.w > 96 then Info_In.w - 96 else 80)));
               end;
            end if;

            --  Bottom Group_Box: Camera & EXIF + Set Wallpaper / Export PNG
            Exif_Box := Stacks.Remaining_V (Side_V);
            Widgets.Group_Box
              (C, Stacks.To_Rect (Exif_Box), Colors, "Camera & EXIF", Exif_In, padding => 10);

            if PM.Has_Selection (V.Model) then
               declare
                  P   : PM.Photo_Entry renames V.Model.Photos (PM.Active_Index (V.Model));
                  EV  : Stacks.VStack := Stacks.Make_VStack (Stacks.To_Box (Exif_In), Gap => 6);
                  Row : Stacks.Box;
                  RH  : constant Natural := 20;
                  Exp : constant String :=
                    Img.Image (P.EXIF.Exposure) & " " & Img.Image (P.EXIF.Aperture)
                    & " ISO " & Trim_Nat (P.EXIF.ISO_Speed);
               begin
                  Stacks.Take_Top (EV, Stacks.Layout_Coord (RH), Row);
                  Widgets.Key_Value (C, Stacks.To_Rect (Row), Colors, "Camera:",
                                     (if P.EXIF.Camera_Model.Len > 0 then Img.Image (P.EXIF.Camera_Model) else "-"));

                  Stacks.Take_Top (EV, Stacks.Layout_Coord (RH), Row);
                  Widgets.Key_Value (C, Stacks.To_Rect (Row), Colors, "Lens:",
                                     (if P.EXIF.Lens_Model.Len > 0 then Img.Image (P.EXIF.Lens_Model) else "-"));

                  Stacks.Take_Top (EV, Stacks.Layout_Coord (RH), Row);
                  Widgets.Key_Value (C, Stacks.To_Rect (Row), Colors, "Exposure:",
                                     (if P.EXIF.Has_EXIF then Exp else "-"));

                  Stacks.Take_Top (EV, Stacks.Layout_Coord (RH), Row);
                  Widgets.Key_Value (C, Stacks.To_Rect (Row), Colors, "Focal Length:",
                                     (if P.EXIF.Focal_MM > 0 then Trim_Nat (P.EXIF.Focal_MM) & " mm" else "-"));

                  Stacks.Take_Top (EV, Stacks.Layout_Coord (RH), Row);
                  Widgets.Key_Value (C, Stacks.To_Rect (Row), Colors, "Taken:",
                                     (if P.EXIF.Date_Taken.Len > 0 then Img.Image (P.EXIF.Date_Taken) else "-"));

                  Stacks.Take_Top (EV, 10, Row);
                  Stacks.Take_Top (EV, 30, Row);
                  declare
                     BR   : constant UI.Rect := Stacks.To_Rect (Row);
                     Half : constant Natural := (if BR.w > 8 then (BR.w - 8) / 2 else BR.w);
                     B1   : constant UI.Rect := (BR.x, BR.y, Half, BR.h);
                     B2   : constant UI.Rect := (BR.x + Half + 8, BR.y, BR.w - Half - 8, BR.h);
                  begin
                     Widgets.Button (C, UI_St, Map, ID_BTN_WALL, B1, Damage, Colors, "Set Wallpaper", Btn_R);
                     if Btn_R.activated then
                        V.Model.Wallpaper_Set := P.Filename;
                        Set_Status (V, "Desktop wallpaper set to " & Img.Image (P.Filename));
                        Action := Action_Set_Wallpaper;
                     end if;

                     Widgets.Button (C, UI_St, Map, ID_BTN_EXPORT, B2, Damage, Colors, "Export PNG", Btn_R);
                     if Btn_R.activated then
                        Action := Action_Export_PNG;
                     end if;
                  end;
               end;
            end if;
         end;
      end if;

      -------------------------------------------------------------------------
      --  3. Bottom Status Line (CuBit.UI.Status_Lines with raised keycaps)
      -------------------------------------------------------------------------
      declare
         Line : SL.Line;
         Lead : constant String := V.Status_Text (1 .. V.Status_Len);
         Right_S : constant String :=
           (if PM.Has_Selection (V.Model)
            then Trim_Nat (V.Model.Photos (PM.Active_Index (V.Model)).Orig_W) & " x "
                 & Trim_Nat (V.Model.Photos (PM.Active_Index (V.Model)).Orig_H)
            else "Ready");
      begin
         SL.Clear (Line);
         SL.Add_Hint (Line, Chord_Left, "prev");
         SL.Add_Hint (Line, Chord_Right, "next");
         SL.Add_Hint (Line, Chord_G, "grid");
         SL.Add_Hint (Line, Chord_R, "rotate");
         SL.Add_Hint (Line, Chord_I, "info");
         SL.Draw (C, Status_R, Colors, Lead, Line, Right_S);
      end;

      -------------------------------------------------------------------------
      --  4. Top-Layer Sort Combo & Menu Bar Overlays
      -------------------------------------------------------------------------
      Combo.Draw (C, Map, V.Sort_Combo, S_Def, ID_SORT_COMBO, Sort_R, Colors,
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
      Action  : out Host_Action)
   is
      S_Def : constant Combo.Model := Sort_Model;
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
         begin
            Menus.Handle_Pointer (V.Menu_State, M_Def, Map, ID_MENU_BASE, Target, PAction, Cmd, M_Hand);
            if M_Hand then
               case Cmd is
                  when CMD_WALLPAPER  =>
                     if PM.Has_Selection (V.Model) then
                        V.Model.Wallpaper_Set := V.Model.Photos (PM.Active_Index (V.Model)).Filename;
                        Action := Action_Set_Wallpaper;
                     end if;
                  when CMD_EXPORT     => Action := Action_Export_PNG;
                  when CMD_CLOSE      => Action := Action_Close;
                  when CMD_VIEW_PHOTO => V.Model.Mode := PM.Mode_Photo; Refresh_Default_Status (V);
                  when CMD_VIEW_GRID  => V.Model.Mode := PM.Mode_Grid; Refresh_Default_Status (V);
                  when CMD_SLIDE      =>
                     if V.Model.Visible_Count > 0 then
                        V.Model.Slideshow_On := not V.Model.Slideshow_On;
                     end if;
                  when CMD_INSPECT    => V.Model.Show_Inspector := not V.Model.Show_Inspector;
                  when CMD_ZOOM_FIT   => V.Model.Zoom := PM.Zoom_Fit; V.Model.Pan_X := 0; V.Model.Pan_Y := 0;
                  when CMD_ZOOM_100   => V.Model.Zoom := PM.Zoom_100; V.Model.Pan_X := 0; V.Model.Pan_Y := 0;
                  when CMD_ZOOM_200   => V.Model.Zoom := PM.Zoom_200; V.Model.Pan_X := 0; V.Model.Pan_Y := 0;
                  when CMD_ROT_L      => PM.Rotate_Active (V.Model, Clockwise => False); Action := Action_Selection_Changed;
                  when CMD_ROT_R      => PM.Rotate_Active (V.Model, Clockwise => True); Action := Action_Selection_Changed;
                  when others         => null;
               end case;
               Handled := True;
               return;
            end if;
         end;
      end if;

      if Combo.Is_Open (V.Sort_Combo) or else Combo.Is_Combo_Control (ID_SORT_COMBO, Target) then
         Combo.Handle_Pointer (V.Sort_Combo, S_Def, Map, ID_SORT_COMBO, Target, PAction, Chg, Hnd);
         if Chg then
            declare
               Sel : constant Natural := Combo.Selection (V.Sort_Combo);
            begin
               if Sel >= 1 and then Sel <= 4 then
                  PM.Set_Sort (V.Model, PM.Sort_Mode'Val (Sel - 1));
                  Set_Status (V, "Sorted by EXIF/file: " & S_Def.Choices (Sel).Caption.all);
                  Action := Action_Selection_Changed;
               end if;
            end;
         end if;
         if Hnd then
            Handled := True;
         end if;
      end if;
   end Handle_Pointer;

   procedure Handle_Key
     (V       : in out View_State;
      Key     : CuBit.Keys.Key;
      Mods    : CuBit.Keys.Modifier_Set;
      Handled : out Boolean;
      Action  : out Host_Action)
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

      if V.Search_Focus then
         if Key = Keys.Escape then
            declare
               Acc : Boolean := False;
            begin
               V.Search_Focus := False;
               Search_Edits.Initialize (V.Search_Edit, "", Acc);
               pragma Unreferenced (Acc);
            end;
            PM.Set_Search (V.Model, "");
            Refresh_Default_Status (V);
            Handled := True;
            Action := Action_Selection_Changed;
            return;
         elsif Key = Keys.Enter then
            V.Search_Focus := False;
            Handled := True;
            return;
         elsif Key = Keys.Backspace then
            declare
               Mod_E : Boolean := False;
            begin
               Search_Edits.Backspace (V.Search_Edit, Mod_E);
               if Mod_E then
                  PM.Set_Search (V.Model, Search_Edits.Content (V.Search_Edit));
                  Refresh_Default_Status (V);
                  Action := Action_Selection_Changed;
               end if;
            end;
            Handled := True;
            return;
         elsif Key = Keys.Delete then
            declare
               Mod_E : Boolean := False;
            begin
               Search_Edits.Delete_Forward (V.Search_Edit, Mod_E);
               if Mod_E then
                  PM.Set_Search (V.Model, Search_Edits.Content (V.Search_Edit));
                  Refresh_Default_Status (V);
                  Action := Action_Selection_Changed;
               end if;
            end;
            Handled := True;
            return;
         else
            Handled := True;
            return;
         end if;
      end if;

      if not V.Search_Focus then
         declare
            M_Def  : constant Menus.Model := Build_Menu_Model (V);
            Cmd    : Natural := 0;
            M_Hand : Boolean := False;
         begin
            Menus.Handle_Chord (V.Menu_State, M_Def, (Pressed => Key, Modifiers => Mods), Cmd, M_Hand);
            if M_Hand then
               case Cmd is
                  when CMD_WALLPAPER  =>
                     if PM.Has_Selection (V.Model) then
                        V.Model.Wallpaper_Set := V.Model.Photos (PM.Active_Index (V.Model)).Filename;
                        Action := Action_Set_Wallpaper;
                     end if;
                  when CMD_EXPORT     => Action := Action_Export_PNG;
                  when CMD_CLOSE      => Action := Action_Close;
                  when CMD_VIEW_PHOTO => V.Model.Mode := PM.Mode_Photo; Refresh_Default_Status (V);
                  when CMD_VIEW_GRID  => V.Model.Mode := PM.Mode_Grid; Refresh_Default_Status (V);
                  when CMD_SLIDE      =>
                     if V.Model.Visible_Count > 0 then
                        V.Model.Slideshow_On := not V.Model.Slideshow_On;
                     end if;
                  when CMD_INSPECT    => V.Model.Show_Inspector := not V.Model.Show_Inspector;
                  when CMD_ZOOM_FIT   => V.Model.Zoom := PM.Zoom_Fit; V.Model.Pan_X := 0; V.Model.Pan_Y := 0;
                  when CMD_ZOOM_100   => V.Model.Zoom := PM.Zoom_100; V.Model.Pan_X := 0; V.Model.Pan_Y := 0;
                  when CMD_ZOOM_200   => V.Model.Zoom := PM.Zoom_200; V.Model.Pan_X := 0; V.Model.Pan_Y := 0;
                  when CMD_ROT_L      => PM.Rotate_Active (V.Model, Clockwise => False); Action := Action_Selection_Changed;
                  when CMD_ROT_R      => PM.Rotate_Active (V.Model, Clockwise => True); Action := Action_Selection_Changed;
                  when others         => null;
               end case;
               Handled := True;
               return;
            end if;
         end;
      end if;

      if Key = Keys.Slash and then not Ctrl then
         V.Search_Focus := True;
         Handled := True;
      elsif Key = Keys.Right then
         PM.Step_Next (V.Model);
         Refresh_Default_Status (V);
         Handled := True;
         Action := Action_Selection_Changed;
      elsif Key = Keys.Left then
         PM.Step_Prev (V.Model);
         Refresh_Default_Status (V);
         Handled := True;
         Action := Action_Selection_Changed;
      elsif Key = Keys.Enter and then V.Model.Mode = PM.Mode_Grid and then PM.Has_Selection (V.Model) then
         V.Model.Mode := PM.Mode_Photo;
         Refresh_Default_Status (V);
         Handled := True;
      elsif Key = Keys.G and then not Ctrl then
         V.Model.Mode := (if V.Model.Mode = PM.Mode_Grid then PM.Mode_Photo else PM.Mode_Grid);
         Refresh_Default_Status (V);
         Handled := True;
      elsif Key = Keys.F and then not Ctrl then
         V.Model.Zoom := PM.Zoom_Fit;
         V.Model.Pan_X := 0; V.Model.Pan_Y := 0;
         Handled := True;
      elsif Key = Keys.Digit_1 and then not Ctrl then
         V.Model.Zoom := PM.Zoom_100;
         V.Model.Pan_X := 0; V.Model.Pan_Y := 0;
         Handled := True;
      elsif Key = Keys.Digit_2 and then not Ctrl then
         V.Model.Zoom := PM.Zoom_200;
         V.Model.Pan_X := 0; V.Model.Pan_Y := 0;
         Handled := True;
      elsif Key = Keys.R and then not Ctrl then
         PM.Rotate_Active (V.Model, Clockwise => not Mods (Keys.Shift));
         Set_Status (V, (if Mods (Keys.Shift) then "Rotated 90 deg CCW" else "Rotated 90 deg CW"));
         Handled := True;
         Action := Action_Selection_Changed;
      elsif Key = Keys.I and then not Ctrl then
         V.Model.Show_Inspector := not V.Model.Show_Inspector;
         Handled := True;
      elsif Key = Keys.S and then not Ctrl then
         V.Model.Slideshow_On := not V.Model.Slideshow_On;
         if V.Model.Slideshow_On then
            V.Model.Mode := PM.Mode_Photo;
            Set_Status (V, "Slideshow playing (3s interval) — press S to stop");
         else
            Refresh_Default_Status (V);
         end if;
         Handled := True;
      elsif Key = Keys.Escape and then V.Model.Slideshow_On then
         V.Model.Slideshow_On := False;
         Refresh_Default_Status (V);
         Handled := True;
      end if;
   end Handle_Key;

   procedure Handle_Text
     (V       : in out View_State;
      Text    : String;
      Handled : out Boolean;
      Action  : out Host_Action)
   is
      Mod_E : Boolean := False;
   begin
      Handled := False;
      Action := Action_None;
      if V.Search_Focus and then Text'Length > 0 then
         Search_Edits.Insert (V.Search_Edit, Text, Mod_E);
         if Mod_E then
            PM.Set_Search (V.Model, Search_Edits.Content (V.Search_Edit));
            Refresh_Default_Status (V);
            Action := Action_Selection_Changed;
         end if;
         Handled := True;
      end if;
   end Handle_Text;
end Photos_View;
