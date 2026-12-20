------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Appearance;
with CuBit.Locale;
with CuBit.Location;
with CuBit.UI.Keycaps;
with CuBit.UI.Status_Lines;
with CuBit.UI.Widgets;
with CuBit.UI_Metrics;
with Time_Zones;

package body Settings_View is
   package M  renames Settings_Model;
   package W  renames CuBit.UI.Widgets;
   package SL renames CuBit.UI.Status_Lines;
   package K  renames CuBit.Keys;
   package UM renames CuBit.UI_Metrics;
   package A  renames CuBit.Appearance;
   use type K.Key, M.Page_Kind,
            A.Color_Scheme, A.Backdrop_Kind, A.Solid_Color,
            CuBit.Locale.Locale_ID, CuBit.Locale.Keyboard_Layout;

   --  Strictly disjoint Control_ID ranges.
   ID_SIDEBAR_FIRST    : constant CuBit.UI.Controls.Control_ID := 10;  -- 10..15
   ID_BTN_APPLY        : constant CuBit.UI.Controls.Control_ID := 20;
   ID_BTN_REVERT       : constant CuBit.UI.Controls.Control_ID := 21;

   --  Appearance controls
   ID_SCHEME_FIRST     : constant CuBit.UI.Controls.Control_ID := 30;  -- 30..31
   ID_BACKDROP_FIRST   : constant CuBit.UI.Controls.Control_ID := 35;  -- 35..37
   ID_PLACEMENT_FIRST  : constant CuBit.UI.Controls.Control_ID := 40;  -- 40..42
   ID_WP_SCROLL        : constant CuBit.UI.Controls.Control_ID := 45;
   ID_WP_ITEM_FIRST    : constant CuBit.UI.Controls.Control_ID := 50;  -- 50..69

   --  Display Scale controls
   ID_SCALE_FIRST      : constant CuBit.UI.Controls.Control_ID := 80;  -- 80..85

   --  Input controls
   ID_MOUSE_MINUS      : constant CuBit.UI.Controls.Control_ID := 100;
   ID_MOUSE_PLUS       : constant CuBit.UI.Controls.Control_ID := 101;
   ID_PAD_MINUS        : constant CuBit.UI.Controls.Control_ID := 102;
   ID_PAD_PLUS         : constant CuBit.UI.Controls.Control_ID := 103;
   ID_CHK_INVERT       : constant CuBit.UI.Controls.Control_ID := 104;
   ID_CHK_TWOFINGER    : constant CuBit.UI.Controls.Control_ID := 105;
   ID_CHK_REPEAT       : constant CuBit.UI.Controls.Control_ID := 106;
   ID_DELAY_MINUS      : constant CuBit.UI.Controls.Control_ID := 107;
   ID_DELAY_PLUS       : constant CuBit.UI.Controls.Control_ID := 108;
   ID_RATE_MINUS       : constant CuBit.UI.Controls.Control_ID := 109;
   ID_RATE_PLUS        : constant CuBit.UI.Controls.Control_ID := 110;

   --  Region & Time controls
   ID_LOC_FIELD        : constant CuBit.UI.Controls.Control_ID := 130;
   ID_LOC_SET          : constant CuBit.UI.Controls.Control_ID := 131;
   ID_LOC_GEOIP        : constant CuBit.UI.Controls.Control_ID := 132;
   ID_CHK_AUTOTZ       : constant CuBit.UI.Controls.Control_ID := 133;
   ID_ZONE_FILTER      : constant CuBit.UI.Controls.Control_ID := 134;
   ID_ZONE_CLEAR       : constant CuBit.UI.Controls.Control_ID := 135;
   ID_ZONE_SCROLL      : constant CuBit.UI.Controls.Control_ID := 136;
   ID_LOCALE_PREV      : constant CuBit.UI.Controls.Control_ID := 137;
   ID_LOCALE_NEXT      : constant CuBit.UI.Controls.Control_ID := 138;
   ID_KB_PREV          : constant CuBit.UI.Controls.Control_ID := 139;
   ID_KB_NEXT          : constant CuBit.UI.Controls.Control_ID := 140;
   ID_ZONE_ITEM_FIRST  : constant CuBit.UI.Controls.Control_ID := 150; -- 150..189

   --  Power controls
   ID_POWER_PROF_FIRST : constant CuBit.UI.Controls.Control_ID := 200; -- 200..202
   ID_POWER_REFRESH    : constant CuBit.UI.Controls.Control_ID := 205;

   --  System & Snapshots controls
   ID_SNAP_REFRESH     : constant CuBit.UI.Controls.Control_ID := 220;
   ID_SNAP_RECORD      : constant CuBit.UI.Controls.Control_ID := 221;
   ID_SNAP_STAR        : constant CuBit.UI.Controls.Control_ID := 222;
   ID_SNAP_GC          : constant CuBit.UI.Controls.Control_ID := 223;
   ID_BUILDER_INIT     : constant CuBit.UI.Controls.Control_ID := 224;
   ID_SNAP_SCROLL      : constant CuBit.UI.Controls.Control_ID := 225;
   ID_SNAP_ITEM_FIRST  : constant CuBit.UI.Controls.Control_ID := 230; -- 230..259

   --  Interfaces & On-Demand Providers controls (COMP-001.4)
   ID_IF_REFRESH       : constant CuBit.UI.Controls.Control_ID := 270;
   ID_IF_RESCAN        : constant CuBit.UI.Controls.Control_ID := 271;
   ID_IF_SET_DEFAULT   : constant CuBit.UI.Controls.Control_ID := 272;
   ID_IF_SCROLL        : constant CuBit.UI.Controls.Control_ID := 273;
   ID_IF_ITEM_FIRST    : constant CuBit.UI.Controls.Control_ID := 280; -- 280..311

   --  Saved Display Scenes controls (desktop.display.scene.*)
   ID_SCENE_REFRESH    : constant CuBit.UI.Controls.Control_ID := 320;
   ID_SCENE_TOGGLE     : constant CuBit.UI.Controls.Control_ID := 321;
   ID_SCENE_FORGET     : constant CuBit.UI.Controls.Control_ID := 322;
   ID_SCENE_SCROLL     : constant CuBit.UI.Controls.Control_ID := 323;
   ID_SCENE_ITEM_FIRST : constant CuBit.UI.Controls.Control_ID := 330; -- 330..345

   --  Static labels for Segmented_Control.
   LBL_LIGHT    : aliased constant String := "Alloy Light";
   LBL_DARK     : aliased constant String := "Alloy Dark";
   SCHEME_TABS  : constant W.Tab_Title_List (1 .. 2) := [LBL_LIGHT'Access, LBL_DARK'Access];

   LBL_WP       : aliased constant String := "Wallpaper";
   LBL_SLATE    : aliased constant String := "Solid Slate";
   LBL_OCEAN    : aliased constant String := "Solid Ocean";
   BACKDROP_TABS : constant W.Tab_Title_List (1 .. 3) :=
     [LBL_WP'Access, LBL_SLATE'Access, LBL_OCEAN'Access];

   LBL_FILL     : aliased constant String := "Fill";
   LBL_FIT      : aliased constant String := "Fit";
   LBL_CENTER   : aliased constant String := "Center";
   PLACE_TABS   : constant W.Tab_Title_List (1 .. 3) :=
     [LBL_FILL'Access, LBL_FIT'Access, LBL_CENTER'Access];

   LBL_SC_AUTO  : aliased constant String := "Auto";
   LBL_SC_100   : aliased constant String := "100%";
   LBL_SC_125   : aliased constant String := "125%";
   LBL_SC_150   : aliased constant String := "150%";
   LBL_SC_175   : aliased constant String := "175%";
   LBL_SC_200   : aliased constant String := "200%";
   SCALE_TABS   : constant W.Tab_Title_List (1 .. 6) :=
     [LBL_SC_AUTO'Access, LBL_SC_100'Access, LBL_SC_125'Access,
      LBL_SC_150'Access, LBL_SC_175'Access, LBL_SC_200'Access];

   LBL_EFF      : aliased constant String := "Efficiency";
   LBL_BAL      : aliased constant String := "Balanced";
   LBL_PERF     : aliased constant String := "Performance";
   POWER_TABS   : constant W.Tab_Title_List (1 .. 3) :=
     [LBL_EFF'Access, LBL_BAL'Access, LBL_PERF'Access];

   CHORD_APPLY  : constant K.Chord := K."+" (K.Ctrl, K.S);
   CHORD_CLOSE  : constant K.Chord := K."+" (K.Ctrl, K.Q);

   function Img (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      return S (S'First + 1 .. S'Last);
   end Img;

   procedure Initialize (V : in out View_State) is
   begin
      M.Init (V.Model);
      V.Text_Focus := Focus_None;
   end Initialize;

   procedure Draw_Appearance_Preview
     (C      : CuBit.UI.Canvas;
      Bounds : CuBit.UI.Rect;
      Prefs  : A.Preferences;
      Colors : CuBit.UI.Theme)
   is
      Inner     : CuBit.UI.Rect;
      Top_Col   : CuBit.UI.Color;
      Bot_Col   : CuBit.UI.Color;
      Win_R     : CuBit.UI.Rect;
      Title_R   : CuBit.UI.Rect;
      Body_R    : CuBit.UI.Rect;
      Bar_R     : CuBit.UI.Rect;
      Is_Dark   : constant Boolean := Prefs.Scheme = A.Alloy_Dark;
      Win_Bg    : constant CuBit.UI.Color := (if Is_Dark then 16#2B3038# else 16#F0F2F5#);
      Win_Title : constant CuBit.UI.Color := (if Is_Dark then 16#2E5485# else 16#3B73B9#);
      Win_Text  : constant CuBit.UI.Color := (if Is_Dark then 16#E6ECF5# else 16#20252C#);
      Bar_Bg    : constant CuBit.UI.Color := (if Is_Dark then 16#22272F# else 16#DCE2EA#);
   begin
      W.Group_Box (C, Bounds, Colors, "Live Preview", Inner, Padding => 8);
      if Inner.w < 60 or else Inner.h < 60 then
         return;
      end if;

      if Prefs.Kind = A.Solid then
         if Prefs.Color = A.Ocean then
            Top_Col := 16#1F4E75#;
            Bot_Col := 16#143452#;
         else
            Top_Col := 16#3B434F#;
            Bot_Col := 16#272D36#;
         end if;
      else
         if Is_Dark then
            Top_Col := 16#1D2C44#;
            Bot_Col := 16#111A2B#;
         else
            Top_Col := 16#446D9E#;
            Bot_Col := 16#2B4D76#;
         end if;
      end if;

      CuBit.UI.Fill_Vertical_Gradient (C, Inner, Top_Col, Bot_Col);
      CuBit.UI.Stroke_Rect (C, Inner, Colors.shadow, Colors.highlight);

      --  Miniature sample window
      Win_R :=
        (x => Inner.x + 18,
         y => Inner.y + 14,
         w => Natural'Max (40, Inner.w - 36),
         h => Natural'Max (30, Inner.h - 42));
      Title_R := (Win_R.x, Win_R.y, Win_R.w, 16);
      Body_R := (Win_R.x, Win_R.y + 16, Win_R.w, Natural'Max (10, Win_R.h - 16));
      CuBit.UI.Fill_Rect (C, Title_R, Win_Title);
      CuBit.UI.Fill_Rect (C, Body_R, Win_Bg);
      CuBit.UI.Stroke_Rect (C, Win_R, Colors.highlight, Colors.shadow);
      CuBit.UI.Draw_Text (C, Title_R.x + 6, Title_R.y + 2,
                          (if Is_Dark then "Alloy Dark" else "Alloy Light"),
                          16#FFFFFF#, Win_Title);
      CuBit.UI.Draw_Text (C, Body_R.x + 8, Body_R.y + 8,
                          (if Prefs.Kind = A.Solid then
                              (if Prefs.Color = A.Ocean then "Solid Ocean" else "Solid Slate")
                           else A.Name (Prefs.Image)),
                          Win_Text, Win_Bg);

      --  Miniature deskbar
      Bar_R := (Inner.x + 1, Inner.y + Inner.h - 18, Natural'Max (1, Inner.w - 2), 17);
      CuBit.UI.Fill_Rect (C, Bar_R, Bar_Bg);
      CuBit.UI.Draw_Text (C, Bar_R.x + 6, Bar_R.y + 2, "Apps", Win_Text, Bar_Bg);
   end Draw_Appearance_Preview;

   procedure Render_Appearance
     (V      : in out View_State;
      C      : CuBit.UI.Canvas;
      UI_St  : in out CuBit.UI.State.UI_State;
      Map    : in out CuBit.UI.Controls.Control_Map;
      Area   : CuBit.UI.Rect;
      Damage : CuBit.UI.Rect;
      Colors : CuBit.UI.Theme)
   is
      Top_H     : constant Natural := 124;
      Top_R     : constant CuBit.UI.Rect := (Area.x, Area.y, Area.w, Natural'Min (Top_H, Area.h));
      Bot_Y     : constant Natural := Top_R.y + Top_R.h + 8;
      Bot_H     : constant Natural := (if Area.y + Area.h > Bot_Y then Area.y + Area.h - Bot_Y else 0);
      Left_W    : constant Natural := (Area.w * 54) / 100;
      List_Box  : constant CuBit.UI.Rect := (Area.x, Bot_Y, Left_W, Bot_H);
      Prev_Box  : constant CuBit.UI.Rect :=
        (Area.x + Left_W + 8, Bot_Y,
         (if Area.w > Left_W + 8 then Area.w - Left_W - 8 else 0), Bot_H);
      Inner     : CuBit.UI.Rect;
      Scheme_Ix : Natural := (if V.Model.Pending_Appearance.Scheme = A.Alloy_Dark then 1 else 0);
      Bd_Ix     : Natural :=
        (if V.Model.Pending_Appearance.Kind = A.Image then 0
         elsif V.Model.Pending_Appearance.Color = A.Slate then 1
         else 2);
      Pl_Ix     : Natural := A.Placement'Pos (V.Model.Pending_Appearance.Position);
      Changed   : Boolean := False;
      Res       : CuBit.UI.Widget_Result;
   begin
      W.Group_Box (C, Top_R, Colors, "Color Scheme & Backdrop", Inner, Padding => 8);
      if Inner.w > 120 and then Inner.h >= 84 then
         W.Label (C, (Inner.x, Inner.y + 4, 110, 22), Colors, "Color scheme:", Muted => True);
         W.Segmented_Control
           (C, UI_St, Map, ID_SCHEME_FIRST,
            (Inner.x + 114, Inner.y, Natural'Min (260, Inner.w - 114), 26),
            Damage, Colors, SCHEME_TABS, Scheme_Ix, Changed);
         if Changed then
            V.Model.Pending_Appearance.Scheme :=
              (if Scheme_Ix = 1 then A.Alloy_Dark else A.Alloy_Light);
         end if;

         W.Label (C, (Inner.x, Inner.y + 36, 110, 22), Colors, "Backdrop mode:", Muted => True);
         W.Segmented_Control
           (C, UI_St, Map, ID_BACKDROP_FIRST,
            (Inner.x + 114, Inner.y + 32, Natural'Min (340, Inner.w - 114), 26),
            Damage, Colors, BACKDROP_TABS, Bd_Ix, Changed);
         if Changed then
            if Bd_Ix = 0 then
               V.Model.Pending_Appearance.Kind := A.Image;
               if A.Name (V.Model.Pending_Appearance.Image)'Length = 0 then
                  M.Select_Wallpaper (V.Model, 1);
               end if;
            elsif Bd_Ix = 1 then
               M.Select_Solid (V.Model, A.Slate);
            else
               M.Select_Solid (V.Model, A.Ocean);
            end if;
         end if;

         W.Label (C, (Inner.x, Inner.y + 68, 110, 22), Colors, "Image fit:", Muted => True);
         W.Segmented_Control
           (C, UI_St, Map, ID_PLACEMENT_FIRST,
            (Inner.x + 114, Inner.y + 64, Natural'Min (260, Inner.w - 114), 26),
            Damage, Colors, PLACE_TABS, Pl_Ix, Changed,
            Enabled => V.Model.Pending_Appearance.Kind = A.Image);
         if Changed then
            V.Model.Pending_Appearance.Position := A.Placement'Val (Pl_Ix);
         end if;
      end if;

      if Bot_H >= 80 then
         declare
            L_Inner  : CuBit.UI.Rect;
            Row_H    : constant Positive := 24;
            SB_W     : constant Positive := 16;
            Vis_Rows : Positive;
            Max_Top  : Natural;
            Sel_Idx  : Natural := M.Selected_Wallpaper_Index (V.Model);
         begin
            W.Group_Box (C, List_Box, Colors, "Wallpaper Catalog", L_Inner, Padding => 6);
            if L_Inner.w > SB_W + 20 and then L_Inner.h >= Row_H then
               Vis_Rows := Positive'Max (1, L_Inner.h / Row_H);
               Max_Top := (if M.Wallpaper_Count > Vis_Rows then M.Wallpaper_Count - Vis_Rows else 0);
               if V.Model.Wallpaper_Scroll > Max_Top then
                  V.Model.Wallpaper_Scroll := Max_Top;
               end if;

               for Line in 0 .. Vis_Rows - 1 loop
                  declare
                     Idx : constant Natural := V.Model.Wallpaper_Scroll + Line + 1;
                     Row_R : constant CuBit.UI.Rect :=
                       (L_Inner.x, L_Inner.y + Line * Row_H, L_Inner.w - SB_W - 2, Row_H);
                     Cur_Sel : Natural := (if Sel_Idx > 0 then Sel_Idx - 1 else Natural'Last);
                  begin
                     exit when Idx > M.Wallpaper_Count;
                     W.List_Item
                       (C, UI_St, Map,
                        CuBit.UI.Controls.Control_ID (Natural (ID_WP_ITEM_FIRST) + Line),
                        Row_R, Damage, Colors,
                        M.Wallpaper_Label (Idx),
                        ItemIndex => Idx - 1,
                        SelectedIndex => Cur_Sel,
                        Result => Res);
                     if Res.activated then
                        M.Select_Wallpaper (V.Model, Idx);
                        Sel_Idx := Idx;
                     end if;
                  end;
               end loop;

               W.Vertical_Scrollbar
                 (C, UI_St, Map, ID_WP_SCROLL,
                  (L_Inner.x + L_Inner.w - SB_W, L_Inner.y, SB_W, L_Inner.h),
                  Damage, Colors, 0, Max_Top, V.Model.Wallpaper_Scroll, Res,
                  PageSize => Vis_Rows, WheelArea => L_Inner, WheelStep => 2);
            end if;
         end;

         Draw_Appearance_Preview (C, Prev_Box, V.Model.Pending_Appearance, Colors);
      end if;
   end Render_Appearance;

   procedure Render_Display
     (V      : in out View_State;
      C      : CuBit.UI.Canvas;
      UI_St  : in out CuBit.UI.State.UI_State;
      Map    : in out CuBit.UI.Controls.Control_Map;
      Area   : CuBit.UI.Rect;
      Damage : CuBit.UI.Rect;
      Colors : CuBit.UI.Theme;
      Action : in out Host_Action)
   is
      Box1    : constant CuBit.UI.Rect := (Area.x, Area.y, Area.w, 128);
      Box2    : constant CuBit.UI.Rect :=
        (Area.x, Area.y + 136, Area.w, (if Area.h > 140 then Area.h - 136 else 0));
      Inner   : CuBit.UI.Rect;
      Sc_Ix   : Natural := M.Scale_Preset'Pos (V.Model.Pending_Scale);
      Changed : Boolean := False;
      Res     : CuBit.UI.Widget_Result;
   begin
      W.Group_Box (C, Box1, Colors, "Interface Scale", Inner, Padding => 10);
      if Inner.w > 120 and then Inner.h >= 64 then
         W.Label (C, (Inner.x, Inner.y, Inner.w, 20), Colors,
                  "Choose Auto to follow each output's physical DPI, or pick a fixed scale:",
                  Muted => True);
         W.Segmented_Control
           (C, UI_St, Map, ID_SCALE_FIRST,
            (Inner.x, Inner.y + 28, Natural'Min (480, Inner.w), 28),
            Damage, Colors, SCALE_TABS, Sc_Ix, Changed);
         if Changed then
            V.Model.Pending_Scale := M.Scale_Preset'Val (Sc_Ix);
         end if;
         W.Key_Value (C, (Inner.x, Inner.y + 68, Inner.w, 20), Colors,
                      "Saved scale:", M.Scale_Label (V.Model.Applied_Scale));
      end if;

      if Box2.h >= 120 then
         W.Group_Box (C, Box2, Colors, "Saved Display Scenes (desktop.display.scene.*)", Inner, Padding => 10);
         if Inner.w > 140 and then Inner.h >= 84 then
            declare
               Btn_Row_H : constant Natural := 30;
               Note_H    : constant Natural := 20;
               List_H    : constant Natural :=
                 (if Inner.h > Btn_Row_H + Note_H + 12 then Inner.h - Btn_Row_H - Note_H - 12 else 28);
               Row_H     : constant Natural := 24;
               Vis_Rows  : constant Natural := Natural'Max (1, List_H / Row_H);
               Max_Top   : constant Natural :=
                 (if V.Model.Scene_Total > Vis_Rows then V.Model.Scene_Total - Vis_Rows else 0);
               Has_Sel   : constant Boolean :=
                 V.Model.Scene_Selected in 1 .. V.Model.Scene_Total;
               Need_SB   : constant Boolean := V.Model.Scene_Total > Vis_Rows;
               SB_W      : constant Natural := (if Need_SB then 16 else 0);
               List_W    : constant Natural := (if Inner.w > SB_W + 4 then Inner.w - SB_W - 2 else Inner.w);
               List_R    : constant CuBit.UI.Rect := (Inner.x, Inner.y, List_W, List_H);
               Btn_Y     : constant Natural := Inner.y + List_H + 6;
               Note_Y    : constant Natural := Btn_Y + Btn_Row_H + 2;
               BX        : Natural := Inner.x;
               BW        : Natural;
            begin
               if V.Model.Scene_Scroll > Max_Top then
                  V.Model.Scene_Scroll := Max_Top;
               end if;
               if V.Model.Scene_Total = 0 then
                  W.Label (C, (Inner.x, Inner.y + 4, Inner.w, 22), Colors,
                           "No saved multi-monitor scenes yet. Arrange or Mirror displays in Desktop Settings to save one.",
                           Muted => True);
               else
                  for Row in 0 .. Vis_Rows - 1 loop
                     declare
                        Idx     : constant Natural := V.Model.Scene_Scroll + Row + 1;
                        RY      : constant Natural := Inner.y + Row * Row_H;
                        Cur_Sel : Natural :=
                          (if V.Model.Scene_Selected > 0 then V.Model.Scene_Selected - 1 else Natural'Last);
                     begin
                        exit when Idx > V.Model.Scene_Total or else RY + Row_H > Inner.y + List_H;
                        W.List_Item
                          (C, UI_St, Map,
                           CuBit.UI.Controls.Control_ID (Natural (ID_SCENE_ITEM_FIRST) + Row),
                           (Inner.x, RY, List_W, Row_H - 2), Damage, Colors,
                           M.Scene_Row_Label (V.Model.Scene_Rows (Idx)),
                           ItemIndex => Idx - 1,
                           SelectedIndex => Cur_Sel,
                           Result => Res);
                        if Res.activated then
                           V.Model.Scene_Selected := Idx;
                        end if;
                     end;
                  end loop;
                  if Need_SB then
                     W.Vertical_Scrollbar
                       (C, UI_St, Map, ID_SCENE_SCROLL,
                        (Inner.x + List_W + 2, Inner.y, SB_W - 2, List_H),
                        Damage, Colors, 0, Max_Top, V.Model.Scene_Scroll, Res,
                        PageSize => Vis_Rows, WheelArea => List_R, WheelStep => 1);
                  end if;
               end if;

               BW := W.Button_Width ("Toggle Extend / Mirror");
               if Has_Sel then
                  W.Button (C, UI_St, Map, ID_SCENE_TOGGLE, (BX, Btn_Y, BW, 26),
                            Damage, Colors, "Toggle Extend / Mirror", Res);
                  if Res.activated then
                     Action := Action_Toggle_Scene_Topology;
                  end if;
               else
                  W.Disabled_Button (C, (BX, Btn_Y, BW, 26), Colors, "Toggle Extend / Mirror");
               end if;
               BX := BX + BW + UM.Space_S;

               BW := W.Button_Width ("Forget Scene");
               if Has_Sel then
                  W.Button (C, UI_St, Map, ID_SCENE_FORGET, (BX, Btn_Y, BW, 26),
                            Damage, Colors, "Forget Scene", Res);
                  if Res.activated then
                     Action := Action_Forget_Scene;
                  end if;
               else
                  W.Disabled_Button (C, (BX, Btn_Y, BW, 26), Colors, "Forget Scene");
               end if;
               BX := BX + BW + UM.Space_S;

               BW := W.Button_Width ("Refresh");
               W.Button (C, UI_St, Map, ID_SCENE_REFRESH, (BX, Btn_Y, BW, 26),
                         Damage, Colors, "Refresh", Res);
               if Res.activated then
                  Action := Action_Refresh_Scenes;
               end if;

               W.Label (C, (Inner.x, Note_Y, Inner.w, 18), Colors,
                        "Live modesets and scanout loans stay isolated in display.svc; Desktop recalls saved scenes automatically.",
                        Muted => True);
            end;
         end if;
      end if;
   end Render_Display;

   procedure Render_Input
     (V      : in out View_State;
      C      : CuBit.UI.Canvas;
      UI_St  : in out CuBit.UI.State.UI_State;
      Map    : in out CuBit.UI.Controls.Control_Map;
      Area   : CuBit.UI.Rect;
      Damage : CuBit.UI.Rect;
      Colors : CuBit.UI.Theme)
   is
      Ptr_Box : constant CuBit.UI.Rect := (Area.x, Area.y, Area.w, 168);
      Kbd_Box : constant CuBit.UI.Rect :=
        (Area.x, Area.y + 176, Area.w, (if Area.h > 180 then Area.h - 176 else 0));
      Inner   : CuBit.UI.Rect;
      Res     : CuBit.UI.Widget_Result;
      Y       : Natural;
   begin
      W.Group_Box (C, Ptr_Box, Colors, "Pointer & Touchpad", Inner, Padding => 10);
      if Inner.w > 220 and then Inner.h >= 120 then
         Y := Inner.y;
         W.Label (C, (Inner.x, Y + 4, 175, 22), Colors, "Mouse sensitivity:");
         W.Button (C, UI_St, Map, ID_MOUSE_MINUS, (Inner.x + 180, Y, 32, 24), Damage, Colors, "-", Res);
         if Res.activated and then V.Model.Pending_Input.Mouse_Sensitivity >= M.Sensitivity_Min + M.Sensitivity_Step then
            V.Model.Pending_Input.Mouse_Sensitivity :=
              V.Model.Pending_Input.Mouse_Sensitivity - M.Sensitivity_Step;
         end if;
         W.Label (C, (Inner.x + 220, Y + 4, 58, 22), Colors,
                  Img (V.Model.Pending_Input.Mouse_Sensitivity) & "%");
         W.Button (C, UI_St, Map, ID_MOUSE_PLUS, (Inner.x + 282, Y, 32, 24), Damage, Colors, "+", Res);
         if Res.activated and then V.Model.Pending_Input.Mouse_Sensitivity <= M.Sensitivity_Max - M.Sensitivity_Step then
            V.Model.Pending_Input.Mouse_Sensitivity :=
              V.Model.Pending_Input.Mouse_Sensitivity + M.Sensitivity_Step;
         end if;

         Y := Y + 32;
         W.Label (C, (Inner.x, Y + 4, 175, 22), Colors, "Touchpad sensitivity:");
         W.Button (C, UI_St, Map, ID_PAD_MINUS, (Inner.x + 180, Y, 32, 24), Damage, Colors, "-", Res);
         if Res.activated and then V.Model.Pending_Input.Touchpad_Sensitivity >= M.Sensitivity_Min + M.Sensitivity_Step then
            V.Model.Pending_Input.Touchpad_Sensitivity :=
              V.Model.Pending_Input.Touchpad_Sensitivity - M.Sensitivity_Step;
         end if;
         W.Label (C, (Inner.x + 220, Y + 4, 58, 22), Colors,
                  Img (V.Model.Pending_Input.Touchpad_Sensitivity) & "%");
         W.Button (C, UI_St, Map, ID_PAD_PLUS, (Inner.x + 282, Y, 32, 24), Damage, Colors, "+", Res);
         if Res.activated and then V.Model.Pending_Input.Touchpad_Sensitivity <= M.Sensitivity_Max - M.Sensitivity_Step then
            V.Model.Pending_Input.Touchpad_Sensitivity :=
              V.Model.Pending_Input.Touchpad_Sensitivity + M.Sensitivity_Step;
         end if;

         Y := Y + 36;
         W.Checkbox (C, UI_St, Map, ID_CHK_INVERT, (Inner.x, Y, 280, 22), Damage, Colors,
                     V.Model.Pending_Input.Invert_Scroll, Res,
                     Label => "Natural (inverted) scroll direction");
         Y := Y + 28;
         W.Checkbox (C, UI_St, Map, ID_CHK_TWOFINGER, (Inner.x, Y, 280, 22), Damage, Colors,
                     V.Model.Pending_Input.Two_Finger_Scroll, Res,
                     Label => "Two-finger touchpad scrolling");
      end if;

      if Kbd_Box.h >= 120 then
         W.Group_Box (C, Kbd_Box, Colors, "Keyboard Auto-Repeat", Inner, Padding => 10);
         if Inner.w > 220 and then Inner.h >= 90 then
            Y := Inner.y;
            W.Checkbox (C, UI_St, Map, ID_CHK_REPEAT, (Inner.x, Y, 260, 22), Damage, Colors,
                        V.Model.Pending_Input.Key_Repeat_Enabled, Res,
                        Label => "Repeat keys while held down");

            Y := Y + 32;
            W.Label (C, (Inner.x, Y + 4, 175, 22), Colors, "Repeat delay:");
            W.Button (C, UI_St, Map, ID_DELAY_MINUS, (Inner.x + 180, Y, 32, 24), Damage, Colors, "-", Res);
            if Res.activated and then V.Model.Pending_Input.Key_Repeat_Delay_Ms >= M.Repeat_Delay_Min + M.Repeat_Delay_Step then
               V.Model.Pending_Input.Key_Repeat_Delay_Ms :=
                 V.Model.Pending_Input.Key_Repeat_Delay_Ms - M.Repeat_Delay_Step;
            end if;
            W.Label (C, (Inner.x + 220, Y + 4, 68, 22), Colors,
                     Img (V.Model.Pending_Input.Key_Repeat_Delay_Ms) & " ms");
            W.Button (C, UI_St, Map, ID_DELAY_PLUS, (Inner.x + 292, Y, 32, 24), Damage, Colors, "+", Res);
            if Res.activated and then V.Model.Pending_Input.Key_Repeat_Delay_Ms <= M.Repeat_Delay_Max - M.Repeat_Delay_Step then
               V.Model.Pending_Input.Key_Repeat_Delay_Ms :=
                 V.Model.Pending_Input.Key_Repeat_Delay_Ms + M.Repeat_Delay_Step;
            end if;

            Y := Y + 32;
            W.Label (C, (Inner.x, Y + 4, 175, 22), Colors, "Repeat rate:");
            W.Button (C, UI_St, Map, ID_RATE_MINUS, (Inner.x + 180, Y, 32, 24), Damage, Colors, "-", Res);
            if Res.activated and then V.Model.Pending_Input.Key_Repeat_Rate_Hz >= M.Repeat_Rate_Min + M.Repeat_Rate_Step then
               V.Model.Pending_Input.Key_Repeat_Rate_Hz :=
                 V.Model.Pending_Input.Key_Repeat_Rate_Hz - M.Repeat_Rate_Step;
            end if;
            W.Label (C, (Inner.x + 220, Y + 4, 68, 22), Colors,
                     Img (V.Model.Pending_Input.Key_Repeat_Rate_Hz) & " Hz");
            W.Button (C, UI_St, Map, ID_RATE_PLUS, (Inner.x + 292, Y, 32, 24), Damage, Colors, "+", Res);
            if Res.activated and then V.Model.Pending_Input.Key_Repeat_Rate_Hz <= M.Repeat_Rate_Max - M.Repeat_Rate_Step then
               V.Model.Pending_Input.Key_Repeat_Rate_Hz :=
                 V.Model.Pending_Input.Key_Repeat_Rate_Hz + M.Repeat_Rate_Step;
            end if;
         end if;
      end if;
   end Render_Input;

   procedure Render_Region
     (V      : in out View_State;
      C      : CuBit.UI.Canvas;
      UI_St  : in out CuBit.UI.State.UI_State;
      Map    : in out CuBit.UI.Controls.Control_Map;
      Area   : CuBit.UI.Rect;
      Damage : CuBit.UI.Rect;
      Colors : CuBit.UI.Theme;
      Action : in out Host_Action)
   is
      Loc_H   : constant Natural := 118;
      Loc_Box : constant CuBit.UI.Rect := (Area.x, Area.y, Area.w, Natural'Min (Loc_H, Area.h));
      Bot_H   : constant Natural := 92;
      TZ_Y    : constant Natural := Loc_Box.y + Loc_Box.h + 8;
      TZ_H    : constant Natural :=
        (if Area.y + Area.h > TZ_Y + Bot_H + 8 then Area.y + Area.h - TZ_Y - Bot_H - 8 else 0);
      TZ_Box  : constant CuBit.UI.Rect := (Area.x, TZ_Y, Area.w, TZ_H);
      Lcl_Box : constant CuBit.UI.Rect := (Area.x, TZ_Y + TZ_H + 8, Area.w, Bot_H);
      Inner   : CuBit.UI.Rect;
      Res     : CuBit.UI.Widget_Result;
      Auto_TZ : Boolean := V.Model.Pending_Auto_TZ;
   begin
      --  1. Location & Geo-IP
      W.Group_Box (C, Loc_Box, Colors, "Current Location (Weather & Travel Time Zone)", Inner, Padding => 8);
      if Inner.w > 260 and then Inner.h >= 78 then
         declare
            Field_W : constant Natural := Natural'Min (220, Natural'Max (100, Inner.w - 310));
            Set_X   : constant Natural := Inner.x + 84 + Field_W + 6;
            Geo_X   : constant Natural := Set_X + 66;
            Q_Text  : constant String :=
              V.Model.Location_Query (1 .. V.Model.Location_Q_Len)
              & (if V.Text_Focus = Focus_Location_Query then "_" else "");
         begin
            W.Label (C, (Inner.x, Inner.y + 4, 80, 22), Colors, "ZIP / City:");
            W.Text_Field (C, UI_St, Map, ID_LOC_FIELD, (Inner.x + 84, Inner.y, Field_W, 24),
                          Damage, Colors, Q_Text, Res);
            if Res.activated then
               V.Text_Focus := Focus_Location_Query;
            end if;

            W.Button (C, UI_St, Map, ID_LOC_SET, (Set_X, Inner.y, 60, 24), Damage, Colors, "Set", Res);
            if Res.activated then
               declare
                  OK : Boolean;
               begin
                  M.Resolve_Location_Query (V.Model, OK);
                  pragma Unreferenced (OK);
               end;
            end if;

            if V.Model.GeoIP_Busy then
               W.Disabled_Button (C, (Geo_X, Inner.y, 148, 24), Colors, "Detecting...");
            else
               W.Button (C, UI_St, Map, ID_LOC_GEOIP, (Geo_X, Inner.y, 148, 24), Damage, Colors,
                         "Detect via Geo-IP", Res);
               if Res.activated then
                  V.Model.GeoIP_Busy := True;
                  V.Model.Location_Status := M.Make_Line ("Querying get.geojs.io over tls.svc...");
                  Action := Action_Detect_GeoIP;
               end if;
            end if;

            W.Checkbox (C, UI_St, Map, ID_CHK_AUTOTZ, (Inner.x, Inner.y + 32, 340, 22),
                        Damage, Colors, Auto_TZ, Res,
                        Label => "Automatically update time zone when location changes");
            if Res.activated then
               M.Set_Auto_TZ (V.Model, Auto_TZ);
            end if;

            if V.Model.Location_Status.Len > 0 then
               W.Label (C, (Inner.x, Inner.y + 58, Inner.w, 20), Colors,
                        M.Line_Text (V.Model.Location_Status), Muted => True);
            else
               W.Label (C, (Inner.x, Inner.y + 58, Inner.w, 20), Colors,
                        "Active: " & CuBit.Location.Summary (V.Model.Pending_Location), Muted => True);
            end if;
         end;
      end if;

      --  2. Time Zone Picker
      if TZ_Box.h >= 96 then
         W.Group_Box
           (C, TZ_Box, Colors,
            "Time Zone (Selected: " & Time_Zones.Name (V.Model.Pending_Zone) & ")",
            Inner, Padding => 8);
         if Inner.w > 180 and then Inner.h >= 64 then
            declare
               Filt_W   : constant Natural := Natural'Min (260, Inner.w - 130);
               Filt_Txt : constant String :=
                 V.Model.Zone_Filter (1 .. V.Model.Zone_Filter_Len)
                 & (if V.Text_Focus = Focus_Zone_Filter then "_" else "");
               List_Y   : constant Natural := Inner.y + 30;
               List_H   : constant Natural := (if Inner.y + Inner.h > List_Y then Inner.y + Inner.h - List_Y else 0);
               Row_H    : constant Positive := 22;
               SB_W     : constant Positive := 16;
               Total    : constant Natural := M.Filtered_Zone_Count (V.Model);
               Vis_Rows : Positive;
               Max_Top  : Natural;
               Sel_Pos  : constant Natural := M.Filtered_Zone_Position (V.Model, V.Model.Pending_Zone);
            begin
               W.Label (C, (Inner.x, Inner.y + 4, 52, 22), Colors, "Filter:");
               W.Text_Field (C, UI_St, Map, ID_ZONE_FILTER, (Inner.x + 56, Inner.y, Filt_W, 24),
                             Damage, Colors, Filt_Txt, Res);
               if Res.activated then
                  V.Text_Focus := Focus_Zone_Filter;
               end if;
               W.Button (C, UI_St, Map, ID_ZONE_CLEAR, (Inner.x + 62 + Filt_W, Inner.y, 60, 24),
                         Damage, Colors, "Clear", Res);
               if Res.activated then
                  V.Model.Zone_Filter := [others => ' '];
                  V.Model.Zone_Filter_Len := 0;
                  V.Model.Zone_Scroll := 0;
               end if;

               if List_H >= Row_H then
                  Vis_Rows := Positive'Max (1, List_H / Row_H);
                  Max_Top := (if Total > Vis_Rows then Total - Vis_Rows else 0);
                  if V.Model.Zone_Scroll > Max_Top then
                     V.Model.Zone_Scroll := Max_Top;
                  end if;

                  if Total = 0 then
                     W.Label (C, (Inner.x + 6, List_Y + 4, Inner.w - 12, 22), Colors,
                              "No matching IANA time zones", Muted => True);
                  else
                     for Line in 0 .. Vis_Rows - 1 loop
                        declare
                           Pos_Idx : constant Natural := V.Model.Zone_Scroll + Line + 1;
                           Row_R   : constant CuBit.UI.Rect :=
                             (Inner.x, List_Y + Line * Row_H, Inner.w - SB_W - 2, Row_H);
                           Cur_Sel : Natural := (if Sel_Pos > 0 then Sel_Pos - 1 else Natural'Last);
                           Zone    : Time_Zones.Time_Zone;
                        begin
                           exit when Pos_Idx > Total or else Line >= 32;
                           Zone := M.Filtered_Zone_At (V.Model, Pos_Idx);
                           W.List_Item
                             (C, UI_St, Map,
                              CuBit.UI.Controls.Control_ID (Natural (ID_ZONE_ITEM_FIRST) + Line),
                              Row_R, Damage, Colors,
                              Time_Zones.Name (Zone),
                              ItemIndex => Pos_Idx - 1,
                              SelectedIndex => Cur_Sel,
                              Result => Res);
                           if Res.activated then
                              V.Model.Pending_Zone := Zone;
                           end if;
                        end;
                     end loop;

                     W.Vertical_Scrollbar
                       (C, UI_St, Map, ID_ZONE_SCROLL,
                        (Inner.x + Inner.w - SB_W, List_Y, SB_W, List_H),
                        Damage, Colors, 0, Max_Top, V.Model.Zone_Scroll, Res,
                        PageSize => Vis_Rows,
                        WheelArea => (Inner.x, List_Y, Inner.w, List_H),
                        WheelStep => 3);
                  end if;
               end if;
            end;
         end if;
      end if;

      --  3. Home Locale & Keyboard Layout
      if Lcl_Box.y + Lcl_Box.h <= Area.y + Area.h then
         W.Group_Box (C, Lcl_Box, Colors, "Home Locale (Holidays & Units) & Keyboard", Inner, Padding => 8);
         if Inner.w > 260 and then Inner.h >= 54 then
            W.Label (C, (Inner.x, Inner.y + 4, 120, 22), Colors, "Home locale:");
            W.Button (C, UI_St, Map, ID_LOCALE_PREV, (Inner.x + 124, Inner.y, 28, 24), Damage, Colors, "<", Res);
            if Res.activated then
               if V.Model.Pending_Locale = CuBit.Locale.Locale_ID'First then
                  V.Model.Pending_Locale := CuBit.Locale.Locale_ID'Last;
               else
                  V.Model.Pending_Locale := CuBit.Locale.Locale_ID'Pred (V.Model.Pending_Locale);
               end if;
            end if;
            W.Label (C, (Inner.x + 158, Inner.y + 4, 210, 22), Colors,
                     CuBit.Locale.Tag (V.Model.Pending_Locale) & " - "
                     & CuBit.Locale.Display_Name (V.Model.Pending_Locale));
            W.Button (C, UI_St, Map, ID_LOCALE_NEXT, (Inner.x + 372, Inner.y, 28, 24), Damage, Colors, ">", Res);
            if Res.activated then
               if V.Model.Pending_Locale = CuBit.Locale.Locale_ID'Last then
                  V.Model.Pending_Locale := CuBit.Locale.Locale_ID'First;
               else
                  V.Model.Pending_Locale := CuBit.Locale.Locale_ID'Succ (V.Model.Pending_Locale);
               end if;
            end if;

            W.Label (C, (Inner.x, Inner.y + 34, 120, 22), Colors, "Keyboard layout:");
            W.Button (C, UI_St, Map, ID_KB_PREV, (Inner.x + 124, Inner.y + 30, 28, 24), Damage, Colors, "<", Res);
            if Res.activated then
               if V.Model.Pending_Keyboard = CuBit.Locale.Keyboard_Layout'First then
                  V.Model.Pending_Keyboard := CuBit.Locale.Keyboard_Layout'Last;
               else
                  V.Model.Pending_Keyboard := CuBit.Locale.Keyboard_Layout'Pred (V.Model.Pending_Keyboard);
               end if;
            end if;
            W.Label (C, (Inner.x + 158, Inner.y + 34, 210, 22), Colors,
                     CuBit.Locale.Keyboard_Tag (V.Model.Pending_Keyboard));
            W.Button (C, UI_St, Map, ID_KB_NEXT, (Inner.x + 372, Inner.y + 30, 28, 24), Damage, Colors, ">", Res);
            if Res.activated then
               if V.Model.Pending_Keyboard = CuBit.Locale.Keyboard_Layout'Last then
                  V.Model.Pending_Keyboard := CuBit.Locale.Keyboard_Layout'First;
               else
                  V.Model.Pending_Keyboard := CuBit.Locale.Keyboard_Layout'Succ (V.Model.Pending_Keyboard);
               end if;
            end if;
         end if;
      end if;
   end Render_Region;

   procedure Render_Power
     (V      : in out View_State;
      C      : CuBit.UI.Canvas;
      UI_St  : in out CuBit.UI.State.UI_State;
      Map    : in out CuBit.UI.Controls.Control_Map;
      Area   : CuBit.UI.Rect;
      Damage : CuBit.UI.Rect;
      Colors : CuBit.UI.Theme;
      Action : in out Host_Action)
   is
      Prof_Box : constant CuBit.UI.Rect := (Area.x, Area.y, Area.w, 114);
      Info_Box : constant CuBit.UI.Rect :=
        (Area.x, Area.y + 122, Area.w, (if Area.h > 126 then Area.h - 122 else 0));
      Inner    : CuBit.UI.Rect;
      P_Ix     : Natural := M.Power_Profile'Pos (V.Model.Pending_Profile);
      Changed  : Boolean := False;
      Res      : CuBit.UI.Widget_Result;
   begin
      W.Group_Box (C, Prof_Box, Colors, "CPU Performance Profile", Inner, Padding => 10);
      if Inner.w > 220 and then Inner.h >= 68 then
         W.Segmented_Control
           (C, UI_St, Map, ID_POWER_PROF_FIRST,
            (Inner.x, Inner.y, Natural'Min (360, Inner.w), 28),
            Damage, Colors, POWER_TABS, P_Ix, Changed);
         if Changed then
            V.Model.Pending_Profile := M.Power_Profile'Val (P_Ix);
         end if;
         W.Key_Value (C, (Inner.x, Inner.y + 38, Inner.w, 22), Colors,
                      "Active profile:", M.Profile_Label (V.Model.Applied_Profile));
      end if;

      if Info_Box.h >= 120 then
         W.Group_Box (C, Info_Box, Colors, "Hardware Telemetry (power.svc)", Inner, Padding => 10);
         if Inner.w > 200 and then Inner.h >= 90 then
            if V.Model.Power_Info.Available then
               W.Key_Value (C, (Inner.x, Inner.y, Inner.w, 22), Colors,
                            "Online CPUs:", Img (V.Model.Power_Info.Online_CPUs));
               W.Key_Value (C, (Inner.x, Inner.y + 24, Inner.w, 22), Colors,
                            "Frequency:",
                            Img (V.Model.Power_Info.Effective_MHz) & " MHz (base "
                            & Img (V.Model.Power_Info.Base_MHz) & ", max "
                            & Img (V.Model.Power_Info.Max_MHz) & " MHz)");
               W.Key_Value (C, (Inner.x, Inner.y + 48, Inner.w, 22), Colors,
                            "HWP / Turbo:",
                            (if V.Model.Power_Info.HWP_Active then "HWP Active" else "HWP Inactive")
                            & " / "
                            & (if V.Model.Power_Info.Turbo_Enabled then "Turbo On" else "Turbo Off"));
               if V.Model.Power_Info.Source_Summary.Len > 0 then
                  W.Key_Value (C, (Inner.x, Inner.y + 72, Inner.w, 22), Colors,
                               "Power sources:", M.Line_Text (V.Model.Power_Info.Source_Summary));
               end if;
            else
               W.Label (C, (Inner.x, Inner.y, Inner.w, 22), Colors,
                        "power.svc telemetry unavailable on this platform.", Muted => True);
            end if;

            if Inner.h >= 130 then
               if V.Model.Power_Busy then
                  W.Disabled_Button (C, (Inner.x, Inner.y + 102, 120, 26), Colors, "Refreshing...");
               else
                  W.Button (C, UI_St, Map, ID_POWER_REFRESH, (Inner.x, Inner.y + 102, 120, 26),
                            Damage, Colors, "Refresh", Res);
                  if Res.activated then
                     V.Model.Power_Busy := True;
                     Action := Action_Refresh_Power;
                  end if;
               end if;
            end if;
         end if;
      end if;
   end Render_Power;

   procedure Render_System
     (V      : in out View_State;
      C      : CuBit.UI.Canvas;
      UI_St  : in out CuBit.UI.State.UI_State;
      Map    : in out CuBit.UI.Controls.Control_Map;
      Area   : CuBit.UI.Rect;
      Damage : CuBit.UI.Rect;
      Colors : CuBit.UI.Theme;
      Action : in out Host_Action)
   is
      Sec_H    : constant Natural := 112;
      Sec_Box  : constant CuBit.UI.Rect := (Area.x, Area.y, Area.w, Natural'Min (Sec_H, Area.h));
      Snap_Y   : constant Natural := Sec_Box.y + Sec_Box.h + 8;
      Snap_Box : constant CuBit.UI.Rect :=
        (Area.x, Snap_Y, Area.w, (if Area.y + Area.h > Snap_Y then Area.y + Area.h - Snap_Y else 0));
      Inner    : CuBit.UI.Rect;
      Res      : CuBit.UI.Widget_Result;
   begin
      W.Group_Box (C, Sec_Box, Colors, "Security & Isolation", Inner, Padding => 8);
      if Inner.w > 220 and then Inner.h >= 66 then
         W.Key_Value (C, (Inner.x, Inner.y, Inner.w, 22), Colors,
                      "Capability boundary:",
                      "Geo-IP TLS (get.geojs.io:443) isolated here; compositor has zero TLS");
         W.Key_Value (C, (Inner.x, Inner.y + 24, Natural'Max (100, Inner.w - 170), 22), Colors,
                      "Builder key:", M.Line_Text (V.Model.Builder_Status));
         if V.Model.Builder_Available and then not V.Model.Builder_Ready then
            W.Button (C, UI_St, Map, ID_BUILDER_INIT,
                      (Inner.x + Inner.w - 160, Inner.y + 22, 160, 24),
                      Damage, Colors, "Init Builder Key", Res);
            if Res.activated then
               Action := Action_Init_Builder_Key;
            end if;
         end if;
      end if;

      if Snap_Box.h >= 120 then
         W.Group_Box (C, Snap_Box, Colors, "System Snapshots (snapshots.svc)", Inner, Padding => 8);
         if Inner.w > 220 and then Inner.h >= 84 then
            declare
               Btn_Y    : constant Natural := Inner.y;
               List_Y   : constant Natural := Inner.y + 32;
               List_H   : constant Natural :=
                 (if Inner.y + Inner.h > List_Y then Inner.y + Inner.h - List_Y else 0);
               Row_H    : constant Positive := 24;
               SB_W     : constant Positive := 16;
               Vis_Rows : Positive;
               Max_Top  : Natural;
            begin
               W.Button (C, UI_St, Map, ID_SNAP_REFRESH, (Inner.x, Btn_Y, 84, 24), Damage, Colors, "Refresh", Res);
               if Res.activated then
                  V.Model.Snap_Busy := True;
                  Action := Action_Refresh_Snapshots;
               end if;
               if V.Model.Snap_Control then
                  W.Button (C, UI_St, Map, ID_SNAP_RECORD, (Inner.x + 92, Btn_Y, 102, 24),
                            Damage, Colors, "Record Now", Res);
                  if Res.activated then
                     V.Model.Snap_Busy := True;
                     Action := Action_Snapshot_Record;
                  end if;
                  W.Button (C, UI_St, Map, ID_SNAP_STAR, (Inner.x + 202, Btn_Y, 72, 24),
                            Damage, Colors, "Star", Res);
                  if Res.activated and then M.Selected_Snapshot_Number (V.Model) > 0 then
                     V.Model.Snap_Busy := True;
                     Action := Action_Snapshot_Star;
                  end if;
                  W.Button (C, UI_St, Map, ID_SNAP_GC, (Inner.x + 282, Btn_Y, 96, 24),
                            Damage, Colors, "Prune Old", Res);
                  if Res.activated then
                     V.Model.Snap_Busy := True;
                     Action := Action_Snapshot_GC;
                  end if;
               end if;

               if List_H >= Row_H then
                  if not V.Model.Snap_Available then
                     W.Label (C, (Inner.x + 4, List_Y + 4, Inner.w - 8, 22), Colors,
                              "snapshots.svc not active on this boot profile.", Muted => True);
                  elsif V.Model.Snap_Total = 0 then
                     W.Label (C, (Inner.x + 4, List_Y + 4, Inner.w - 8, 22), Colors,
                              "No system snapshots recorded yet.", Muted => True);
                  else
                     Vis_Rows := Positive'Max (1, List_H / Row_H);
                     Max_Top :=
                       (if V.Model.Snap_Total > Vis_Rows then V.Model.Snap_Total - Vis_Rows else 0);
                     if V.Model.Snap_Scroll > Max_Top then
                        V.Model.Snap_Scroll := Max_Top;
                     end if;

                     for Line in 0 .. Vis_Rows - 1 loop
                        declare
                           Idx     : constant Natural := V.Model.Snap_Scroll + Line + 1;
                           Row_R   : constant CuBit.UI.Rect :=
                             (Inner.x, List_Y + Line * Row_H, Inner.w - SB_W - 2, Row_H);
                           Cur_Sel : Natural :=
                             (if V.Model.Snap_Selected > 0 then V.Model.Snap_Selected - 1 else Natural'Last);
                        begin
                           exit when Idx > V.Model.Snap_Total or else Line >= 24;
                           W.List_Item
                             (C, UI_St, Map,
                              CuBit.UI.Controls.Control_ID (Natural (ID_SNAP_ITEM_FIRST) + Line),
                              Row_R, Damage, Colors,
                              M.Line_Text (V.Model.Snap_Rows (Idx).Label),
                              ItemIndex => Idx - 1,
                              SelectedIndex => Cur_Sel,
                              Result => Res);
                           if Res.activated then
                              V.Model.Snap_Selected := Idx;
                           end if;
                        end;
                     end loop;

                     W.Vertical_Scrollbar
                       (C, UI_St, Map, ID_SNAP_SCROLL,
                        (Inner.x + Inner.w - SB_W, List_Y, SB_W, List_H),
                        Damage, Colors, 0, Max_Top, V.Model.Snap_Scroll, Res,
                        PageSize => Vis_Rows,
                        WheelArea => (Inner.x, List_Y, Inner.w, List_H),
                        WheelStep => 3);
                  end if;
               end if;
            end;
         end if;
      end if;
   end Render_System;

   procedure Render_Interfaces
     (V      : in out View_State;
      C      : CuBit.UI.Canvas;
      UI_St  : in out CuBit.UI.State.UI_State;
      Map    : in out CuBit.UI.Controls.Control_Map;
      Area   : CuBit.UI.Rect;
      Damage : CuBit.UI.Rect;
      Colors : CuBit.UI.Theme;
      Action : in out Host_Action)
   is
      Pool_H   : constant Natural := 126;
      Pool_Box : constant CuBit.UI.Rect := (Area.x, Area.y, Area.w, Natural'Min (Pool_H, Area.h));
      List_Y   : constant Natural := Pool_Box.y + Pool_Box.h + 8;
      Det_H    : constant Natural := 184;
      List_H   : constant Natural :=
        (if Area.y + Area.h > List_Y + Det_H + 8
         then Area.y + Area.h - List_Y - Det_H - 8
         else 0);
      List_Box : constant CuBit.UI.Rect := (Area.x, List_Y, Area.w, List_H);
      Det_Y    : constant Natural := List_Box.y + List_Box.h + 8;
      Det_Box  : constant CuBit.UI.Rect :=
        (Area.x, Det_Y, Area.w,
         (if Area.y + Area.h > Det_Y then Area.y + Area.h - Det_Y else 0));
      Inner    : CuBit.UI.Rect;
      Res      : CuBit.UI.Widget_Result;
      Met      : M.Interface_Metrics renames V.Model.If_Metrics;
   begin
      --  1. On-Demand Component Pool & Telemetry
      W.Group_Box (C, Pool_Box, Colors, "On-Demand Component Pool & Telemetry", Inner, Padding => 8);
      if Inner.w > 240 and then Inner.h >= 84 then
         declare
            Rescan_W  : constant Natural := W.Button_Width ("Rescan Catalog");
            Refresh_W : constant Natural := W.Button_Width ("Refresh");
            Rescan_X  : constant Natural := Inner.x + Inner.w - Rescan_W;
            Refresh_X : constant Natural := (if Rescan_X > Refresh_W + 6 then Rescan_X - Refresh_W - 6 else Inner.x);
            Left_W    : constant Natural := (if Refresh_X > Inner.x + 8 then Refresh_X - Inner.x - 8 else Inner.w);
         begin
            W.Key_Value
              (C, (Inner.x, Inner.y + 2, Left_W, 20), Colors,
               "Active pool:",
               Img (Met.Pool_Active) & " active | " &
               Img (Met.Pool_Reserved_MB) & " / " & Img (Met.Pool_Budget_MB) & " MiB reserved");
            W.Button
              (C, UI_St, Map, ID_IF_REFRESH, (Refresh_X, Inner.y, Refresh_W, 24),
               Damage, Colors, "Refresh", Res);
            if Res.activated then
               Action := Action_Refresh_Interfaces;
            end if;
            W.Button
              (C, UI_St, Map, ID_IF_RESCAN, (Rescan_X, Inner.y, Rescan_W, 24),
               Damage, Colors, "Rescan Catalog", Res);
            if Res.activated then
               Action := Action_Rescan_Interfaces;
            end if;

            W.Key_Value
              (C, (Inner.x, Inner.y + 28, Inner.w, 20), Colors,
               "Catalog:",
               Img (Met.Catalog_Count) & " providers (" & Img (V.Model.If_Total) & " interface offers)");
            W.Key_Value
              (C, (Inner.x, Inner.y + 52, Inner.w, 20), Colors,
               "Lifecycle:",
               "Spawns " & Img (Met.Spawns) &
               " | Promotions " & Img (Met.Promotions) &
               " | Demotions " & Img (Met.Demotions) &
               " | Idle Reaps " & Img (Met.Idle_Reaps));
            W.Key_Value
              (C, (Inner.x, Inner.y + 76, Inner.w, 20), Colors,
               "Containment:",
               "Force Reaps " & Img (Met.Force_Reaps) &
               " | Evictions " & Img (Met.Evictions) &
               " | Faults " & Img (Met.Faults));
         end;
      end if;

      --  2. Installed CCL Interface Providers List
      if List_Box.h >= 72 then
         W.Group_Box (C, List_Box, Colors, "Installed CCL Interface Providers", Inner, Padding => 6);
         if Inner.w > 120 and then Inner.h >= 24 then
            if not V.Model.If_Available then
               W.Label (C, (Inner.x + 4, Inner.y + 4, Inner.w - 8, 22), Colors,
                        "procmgr interface catalog handle not granted to this session.", Muted => True);
            elsif V.Model.If_Total = 0 then
               W.Label (C, (Inner.x + 4, Inner.y + 4, Inner.w - 8, 22), Colors,
                        "No CCL interface providers indexed yet. Click Rescan Catalog.", Muted => True);
            else
               declare
                  Row_H    : constant Positive := 24;
                  SB_W     : constant Positive := 16;
                  Vis_Rows : constant Positive := Positive'Max (1, Inner.h / Row_H);
                  Max_Top  : constant Natural :=
                    (if V.Model.If_Total > Vis_Rows then V.Model.If_Total - Vis_Rows else 0);
               begin
                  if V.Model.If_Scroll > Max_Top then
                     V.Model.If_Scroll := Max_Top;
                  end if;
                  for Line in 0 .. Vis_Rows - 1 loop
                     declare
                        Idx     : constant Natural := V.Model.If_Scroll + Line + 1;
                        Row_R   : constant CuBit.UI.Rect :=
                          (Inner.x, Inner.y + Line * Row_H, Inner.w - SB_W - 2, Row_H);
                        Cur_Sel : Natural :=
                          (if V.Model.If_Selected > 0 then V.Model.If_Selected - 1 else Natural'Last);
                     begin
                        exit when Idx > V.Model.If_Total or else Line >= 32;
                        declare
                           R     : M.Interface_Offer_Row renames V.Model.If_Rows (Idx);
                           Tag_S : constant String := (if R.Is_Default then "[Default] " else "          ");
                           Act_S : constant String := (if R.Is_Active then "  (Active)" else "  (Dormant)");
                           Row_T : constant String :=
                             Tag_S & M.Line_Text (R.Contract) & "  ->  " & M.Line_Text (R.Program) & Act_S;
                        begin
                           W.List_Item
                             (C, UI_St, Map,
                              CuBit.UI.Controls.Control_ID (Natural (ID_IF_ITEM_FIRST) + Line),
                              Row_R, Damage, Colors,
                              Row_T,
                              ItemIndex => Idx - 1,
                              SelectedIndex => Cur_Sel,
                              Result => Res);
                           if Res.activated then
                              V.Model.If_Selected := Idx;
                           end if;
                        end;
                     end;
                  end loop;

                  W.Vertical_Scrollbar
                    (C, UI_St, Map, ID_IF_SCROLL,
                     (Inner.x + Inner.w - SB_W, Inner.y, SB_W, Inner.h),
                     Damage, Colors, 0, Max_Top, V.Model.If_Scroll, Res,
                     PageSize => Vis_Rows,
                     WheelArea => Inner,
                     WheelStep => 2);
               end;
            end if;
         end if;
      end if;

      --  3. Selected Provider & Transitive Authority Policy
      if Det_Box.h >= 120 then
         W.Group_Box
           (C, Det_Box, Colors, "Selected Provider & Transitive Authority Policy", Inner, Padding => 8);
         if Inner.w > 220 and then Inner.h >= 84 then
            if V.Model.If_Selected not in 1 .. V.Model.If_Total then
               W.Label (C, (Inner.x, Inner.y + 4, Inner.w, 22), Colors,
                        "Select an interface provider above to inspect purity policy and switch defaults.",
                        Muted => True);
            else
               declare
                  R        : M.Interface_Offer_Row renames V.Model.If_Rows (V.Model.If_Selected);
                  Def_Lbl  : constant String := (if R.Is_Default then "Default Provider" else "Alternate");
                  Act_Lbl  : constant String := (if R.Is_Active then "Active" else "Dormant");
                  Def_BW   : constant Natural := W.Metadata_Width (Def_Lbl);
                  Act_BW   : constant Natural := W.Metadata_Width (Act_Lbl, with_dot => True);
                  Act_BX   : constant Natural := Inner.x + Inner.w - Act_BW;
                  Def_BX   : constant Natural := (if Act_BX > Def_BW + 10 then Act_BX - Def_BW - 10 else Inner.x);
                  Title_W  : constant Natural := (if Def_BX > Inner.x + 8 then Def_BX - Inner.x - 8 else Inner.w);
                  Btn_Lbl  : constant String :=
                    (if R.Is_Default then "Current Default Provider" else "Set as Default Provider");
                  Btn_W    : constant Natural := W.Button_Width (Btn_Lbl);
               begin
                  W.Label (C, (Inner.x, Inner.y + 2, Title_W, 20), Colors,
                           M.Line_Text (R.Program) & "  (" & M.Line_Text (R.Identity) & ")");
                  W.Metadata_Item (C, (Def_BX, Inner.y + 2, Def_BW, 20), Colors, Def_Lbl,
                                   muted => not R.Is_Default);
                  W.Metadata_Item (C, (Act_BX, Inner.y + 2, Act_BW, 20), Colors, Act_Lbl,
                                   dot_color => (if R.Is_Active then Colors.good else Colors.muted),
                                   with_dot => True, muted => not R.Is_Active);

                  W.Key_Value (C, (Inner.x, Inner.y + 26, Inner.w, 20), Colors,
                               "Contract:", M.Line_Text (R.Contract));
                  W.Key_Value
                    (C, (Inner.x, Inner.y + 48, Inner.w, 20), Colors,
                     "Activation:",
                     M.Activation_Label (R.Activation, R.Idle_Seconds) &
                     " | Max " & Img (R.Max_Clients) & " clients | " &
                     Img (R.RAM_Ceiling_MB) & " MiB ceiling");
                  W.Key_Value
                    (C, (Inner.x, Inner.y + 70, Inner.w, 20), Colors,
                     "Purity tier:",
                     M.Purity_Label (R.Purity, R.Has_Network, R.Zone_Offline));
                  W.Key_Value
                    (C, (Inner.x, Inner.y + 92, Inner.w, 20), Colors,
                     "Authority diff:",
                     M.Authority_Diff_Summary (R.Purity, R.Has_Network, R.Zone_Offline));

                  if Inner.h >= 144 then
                     if R.Is_Default then
                        W.Disabled_Button
                          (C, (Inner.x, Inner.y + 118, Btn_W, 26), Colors, Btn_Lbl);
                     else
                        W.Button
                          (C, UI_St, Map, ID_IF_SET_DEFAULT,
                           (Inner.x, Inner.y + 118, Btn_W, 26), Damage, Colors, Btn_Lbl, Res);
                        if Res.activated then
                           Action := Action_Set_Default_Provider;
                        end if;
                     end if;
                  end if;
               end;
            end if;
         end if;
      end if;
   end Render_Interfaces;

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
      Status_H  : constant Positive := 24;
      Footer_H  : constant Positive := 40;
      Side_W    : constant Positive := 176;
      Body_H    : constant Natural := (if Full.h > Status_H then Full.h - Status_H else 0);
      Side_R    : constant CuBit.UI.Rect := (Full.x, Full.y, Natural'Min (Side_W, Full.w), Body_H);
      Main_X    : constant Natural := Side_R.x + Side_R.w;
      Main_W    : constant Natural := (if Full.w > Side_R.w then Full.w - Side_R.w else 0);
      Header_H  : constant Positive := 36;
      Work_H    : constant Natural :=
        (if Body_H > Header_H + Footer_H + 16 then Body_H - Header_H - Footer_H - 16 else 0);
      Work_R    : constant CuBit.UI.Rect :=
        (Main_X + 12, Full.y + Header_H + 6, (if Main_W > 24 then Main_W - 24 else 0), Work_H);
      Footer_R  : constant CuBit.UI.Rect :=
        (Main_X + 12, Full.y + Body_H - Footer_H, (if Main_W > 24 then Main_W - 24 else 0), Footer_H);
      Status_R  : constant CuBit.UI.Rect := (Full.x, Full.y + Body_H, Full.w, Status_H);
      Side_In   : CuBit.UI.Rect;
      Res       : CuBit.UI.Widget_Result;
      Dirty     : constant Boolean := M.Page_Dirty (V.Model, V.Model.Active_Page);
      Hints     : SL.Line;
   begin
      Action := Action_None;
      CuBit.UI.Fill_Rect (C, Full, Colors.panel);

      --  1. Left Navigation Sidebar
      W.Panel (C, Side_R, Colors, Side_In, Padding => 8);
      if Side_In.w > 40 and then Side_In.h > 40 then
         W.Label (C, (Side_In.x + 4, Side_In.y + 2, Side_In.w - 8, 22), Colors,
                  "System Settings", Muted => False);
         CuBit.UI.Fill_Rect (C, (Side_In.x, Side_In.y + 26, Side_In.w, 1), Colors.shadow);

         for P in M.Page_Kind loop
            declare
               Idx       : constant Natural := M.Page_Kind'Pos (P);
               Tab_R     : constant CuBit.UI.Rect :=
                 (Side_In.x, Side_In.y + 34 + Idx * 34, Side_In.w, 28);
               Tab_In    : CuBit.UI.Canvas;
               Tab_Theme : CuBit.UI.Theme;
               Is_Sel    : constant Boolean := V.Model.Active_Page = P;
               Label_Txt : constant String :=
                 M.Page_Title (P) & (if M.Page_Dirty (V.Model, P) then " *" else "");
            begin
               W.Tab
                 (C, UI_St, Map,
                  CuBit.UI.Controls.Control_ID (Natural (ID_SIDEBAR_FIRST) + Idx),
                  Tab_R, Damage, Colors,
                  Selected => Is_Sel,
                  Content => Tab_In,
                  ContentColors => Tab_Theme,
                  Result => Res,
                  Orientation => CuBit.UI.Vertical,
                  Padding => 4);
               CuBit.UI.Draw_Text
                 (Tab_In, Tab_R.x + 10, Tab_R.y + 6, Label_Txt,
                  (if Is_Sel then Tab_Theme.text else Tab_Theme.muted),
                  Tab_Theme.panel);
               if Res.activated then
                  V.Model.Active_Page := P;
                  V.Text_Focus := Focus_None;
                  if P = M.Page_Interfaces then
                     Action := Action_Refresh_Interfaces;
                  end if;
               end if;
            end;
         end loop;
      end if;

      --  2. Page Header
      if Main_W > 80 then
         CuBit.UI.Draw_Text
           (C, Main_X + 14, Full.y + 10, M.Page_Title (V.Model.Active_Page),
            Colors.text, Colors.panel);
         declare
            Meta_Txt : constant String :=
              (if V.Model.Active_Page = M.Page_Interfaces then "Synced with procmgr"
               elsif Dirty then "Unsaved changes"
               else "Synced with Config");
            Meta_W   : constant Natural := W.Metadata_Width (Meta_Txt, With_Dot => True);
            Dot_Col  : constant CuBit.UI.Color :=
              (if Dirty then 16#D97706# else 16#16A34A#);
         begin
            if Main_W > Meta_W + 180 then
               W.Metadata_Item
                 (C, (Main_X + Main_W - Meta_W - 14, Full.y + 10, Meta_W, 20),
                  Colors, Meta_Txt, Dot_Color => Dot_Col, With_Dot => True, Muted => True);
            end if;
         end;
         CuBit.UI.Fill_Rect (C, (Main_X + 12, Full.y + Header_H, Main_W - 24, 1), Colors.shadow);
      end if;

      --  3. Active Page Content
      if Work_R.w > 80 and then Work_R.h > 80 then
         case V.Model.Active_Page is
            when M.Page_Appearance =>
               Render_Appearance (V, C, UI_St, Map, Work_R, Damage, Colors);
            when M.Page_Display =>
               Render_Display (V, C, UI_St, Map, Work_R, Damage, Colors, Action);
            when M.Page_Input =>
               Render_Input (V, C, UI_St, Map, Work_R, Damage, Colors);
            when M.Page_Region =>
               Render_Region (V, C, UI_St, Map, Work_R, Damage, Colors, Action);
            when M.Page_Power =>
               Render_Power (V, C, UI_St, Map, Work_R, Damage, Colors, Action);
            when M.Page_System =>
               Render_System (V, C, UI_St, Map, Work_R, Damage, Colors, Action);
            when M.Page_Interfaces =>
               Render_Interfaces (V, C, UI_St, Map, Work_R, Damage, Colors, Action);
         end case;
      end if;

      --  4. Action Footer (Apply / Revert)
      if Footer_R.w > 180
        and then V.Model.Active_Page /= M.Page_System
        and then V.Model.Active_Page /= M.Page_Interfaces
      then
         declare
            Apply_W  : constant Natural := W.Button_Width ("Apply", Hint => CHORD_APPLY);
            Revert_W : constant Natural := W.Button_Width ("Revert");
            Apply_X  : constant Natural := Footer_R.x + Footer_R.w - Apply_W;
            Revert_X : constant Natural := Apply_X - Revert_W - UM.Space_S;
            Btn_Y    : constant Natural := Footer_R.y + 6;
         begin
            CuBit.UI.Fill_Rect (C, (Footer_R.x, Footer_R.y, Footer_R.w, 1), Colors.shadow);
            if Dirty then
               W.Button (C, UI_St, Map, ID_BTN_REVERT, (Revert_X, Btn_Y, Revert_W, 26),
                         Damage, Colors, "Revert", Res);
               if Res.activated then
                  M.Revert_Page (V.Model, V.Model.Active_Page);
               end if;
               W.Button (C, UI_St, Map, ID_BTN_APPLY, (Apply_X, Btn_Y, Apply_W, 26),
                         Damage, Colors, "Apply", Res,
                         Hint => CHORD_APPLY, Shade => CuBit.UI.Keycaps.Neutral);
               if Res.activated then
                  Action := Action_Apply_Page;
               end if;
            else
               W.Disabled_Button (C, (Revert_X, Btn_Y, Revert_W, 26), Colors, "Revert");
               W.Button (C, UI_St, Map, ID_BTN_APPLY, (Apply_X, Btn_Y, Apply_W, 26),
                         Damage, Colors, "Apply", Res,
                         Hint => CHORD_APPLY, Shade => CuBit.UI.Keycaps.Neutral);
               if Res.activated then
                  Action := Action_Apply_Page;
               end if;
            end if;
         end;
      end if;

      --  5. Status Line with Raised Keycaps
      SL.Clear (Hints);
      SL.Add_Hint (Hints, CHORD_APPLY, "Apply");
      SL.Add_Hint (Hints, CHORD_CLOSE, "Close");
      SL.Draw (C, Status_R, Colors, M.Line_Text (V.Model.Status_Message), Hints,
               "settings.app");
   end Render;

   procedure Handle_Key
     (V       : in out View_State;
      Key     : K.Key;
      Mods    : K.Modifier_Set;
      Handled : out Boolean;
      Action  : out Host_Action)
   is
      Ctrl : constant Boolean := Mods (K.Ctrl);
   begin
      Handled := False;
      Action := Action_None;

      if Ctrl then
         if Key = K.Q then
            Action := Action_Close;
            Handled := True;
            return;
         elsif Key = K.S then
            Action := Action_Apply_Page;
            Handled := True;
            return;
         elsif Key in K.Digit_1 .. K.Digit_7 then
            declare
               Idx : constant Natural := K.Key'Pos (Key) - K.Key'Pos (K.Digit_1);
            begin
               V.Model.Active_Page := M.Page_Kind'Val (Idx);
               V.Text_Focus := Focus_None;
               if V.Model.Active_Page = M.Page_Interfaces then
                  Action := Action_Refresh_Interfaces;
               end if;
               Handled := True;
               return;
            end;
         end if;
      end if;

      if Key = K.Escape and then V.Text_Focus /= Focus_None then
         V.Text_Focus := Focus_None;
         Handled := True;
         return;
      end if;

      if V.Text_Focus = Focus_Location_Query then
         if Key = K.Backspace then
            if V.Model.Location_Q_Len > 0 then
               V.Model.Location_Query (V.Model.Location_Q_Len) := ' ';
               V.Model.Location_Q_Len := V.Model.Location_Q_Len - 1;
            end if;
            Handled := True;
         elsif Key = K.Enter then
            declare
               OK : Boolean;
            begin
               M.Resolve_Location_Query (V.Model, OK);
               pragma Unreferenced (OK);
            end;
            Handled := True;
         end if;
         return;
      elsif V.Text_Focus = Focus_Zone_Filter then
         if Key = K.Backspace then
            if V.Model.Zone_Filter_Len > 0 then
               V.Model.Zone_Filter (V.Model.Zone_Filter_Len) := ' ';
               V.Model.Zone_Filter_Len := V.Model.Zone_Filter_Len - 1;
               V.Model.Zone_Scroll := 0;
            end if;
            Handled := True;
         end if;
         return;
      end if;

      if Key = K.Tab then
         if Mods (K.Shift) then
            if V.Model.Active_Page = M.Page_Kind'First then
               V.Model.Active_Page := M.Page_Kind'Last;
            else
               V.Model.Active_Page := M.Page_Kind'Pred (V.Model.Active_Page);
            end if;
         else
            if V.Model.Active_Page = M.Page_Kind'Last then
               V.Model.Active_Page := M.Page_Kind'First;
            else
               V.Model.Active_Page := M.Page_Kind'Succ (V.Model.Active_Page);
            end if;
         end if;
         Handled := True;
      end if;
   end Handle_Key;

   procedure Handle_Text
     (V       : in out View_State;
      Ch      : Character;
      Handled : out Boolean)
   is
   begin
      Handled := False;
      if Character'Pos (Ch) < 32 or else Character'Pos (Ch) > 126 then
         return;
      end if;

      if V.Text_Focus = Focus_Location_Query then
         if V.Model.Location_Q_Len < M.Max_Query_Len then
            V.Model.Location_Q_Len := V.Model.Location_Q_Len + 1;
            V.Model.Location_Query (V.Model.Location_Q_Len) := Ch;
         end if;
         Handled := True;
      elsif V.Text_Focus = Focus_Zone_Filter then
         if V.Model.Zone_Filter_Len < M.Max_Query_Len then
            V.Model.Zone_Filter_Len := V.Model.Zone_Filter_Len + 1;
            V.Model.Zone_Filter (V.Model.Zone_Filter_Len) := Ch;
            V.Model.Zone_Scroll := 0;
         end if;
         Handled := True;
      end if;
   end Handle_Text;
end Settings_View;
