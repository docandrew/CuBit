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
with CuBit.Appearance;
with CuBit.Display_Geometry;
with CuBit.Procedural_Wallpapers;
with CuBit.Screen_Power;
with CuBit.Locale;
with CuBit.Location;
with CuBit.UI.Keycaps;
with CuBit.UI.Status_Lines;
with CuBit.UI.Widgets;
with CuBit.UI.Window_Chrome;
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
   ID_SOLID_SLATE      : constant CuBit.UI.Controls.Control_ID := 35;
   ID_SOLID_OCEAN      : constant CuBit.UI.Controls.Control_ID := 36;
   ID_PLACEMENT_FIRST  : constant CuBit.UI.Controls.Control_ID := 40;  -- 40..42
   ID_WP_SCROLL        : constant CuBit.UI.Controls.Control_ID := 45;
   ID_WP_ITEM_FIRST    : constant CuBit.UI.Controls.Control_ID := 50;  -- 50..69

   --  Display Arrangement & Scale controls (Spinner reserves baseID and baseID + 1)
   ID_SCALE_SPIN       : constant CuBit.UI.Controls.Control_ID := 80; -- 80..81
   ID_ARRANGEMENT_STAGE : constant CuBit.UI.Controls.Control_ID := 82;
   ID_DISP_MODE_EXTEND : constant CuBit.UI.Controls.Control_ID := 83;
   ID_DISP_MODE_MIRROR : constant CuBit.UI.Controls.Control_ID := 84;
   ID_DISP_MAKE_PRIM   : constant CuBit.UI.Controls.Control_ID := 85;

   --  Input controls (Spinners reserve baseID and baseID + 1)
   ID_MOUSE_SPIN       : constant CuBit.UI.Controls.Control_ID := 100; -- 100..101
   ID_PAD_SPIN         : constant CuBit.UI.Controls.Control_ID := 102; -- 102..103
   ID_CHK_INVERT       : constant CuBit.UI.Controls.Control_ID := 104;
   ID_CHK_TWOFINGER    : constant CuBit.UI.Controls.Control_ID := 105;
   ID_CHK_REPEAT       : constant CuBit.UI.Controls.Control_ID := 106;
   ID_DELAY_SPIN       : constant CuBit.UI.Controls.Control_ID := 107; -- 107..108
   ID_RATE_SPIN        : constant CuBit.UI.Controls.Control_ID := 109; -- 109..110

   --  Region & Time controls (Spinners reserve baseID and baseID + 1)
   ID_LOC_FIELD        : constant CuBit.UI.Controls.Control_ID := 130;
   ID_LOC_SET          : constant CuBit.UI.Controls.Control_ID := 131;
   ID_LOC_GEOIP        : constant CuBit.UI.Controls.Control_ID := 132;
   ID_CHK_AUTOTZ       : constant CuBit.UI.Controls.Control_ID := 133;
   ID_ZONE_FILTER      : constant CuBit.UI.Controls.Control_ID := 134;
   ID_ZONE_CLEAR       : constant CuBit.UI.Controls.Control_ID := 135;
   ID_ZONE_SCROLL      : constant CuBit.UI.Controls.Control_ID := 136;
   ID_LOCALE_SPIN      : constant CuBit.UI.Controls.Control_ID := 137; -- 137..138
   ID_KB_SPIN          : constant CuBit.UI.Controls.Control_ID := 139; -- 139..140
   ID_ZONE_ITEM_FIRST  : constant CuBit.UI.Controls.Control_ID := 150; -- 150..189

   --  Power controls (Spinners reserve baseID and baseID + 1)
   ID_POWER_PROF_FIRST  : constant CuBit.UI.Controls.Control_ID := 200; -- 200..202
   ID_POWER_REFRESH     : constant CuBit.UI.Controls.Control_ID := 205;
   ID_SAVER_KIND_FIRST  : constant CuBit.UI.Controls.Control_ID := 206; -- 206..210
   ID_SAVER_DELAY_SPIN  : constant CuBit.UI.Controls.Control_ID := 211; -- 211..212
   ID_BLANK_DELAY_SPIN  : constant CuBit.UI.Controls.Control_ID := 213; -- 213..214
   ID_CHK_KVM_RETRAIN   : constant CuBit.UI.Controls.Control_ID := 215;
   ID_BTN_SAVER_PREVIEW : constant CuBit.UI.Controls.Control_ID := 216;
   ID_BTN_BLANK_NOW     : constant CuBit.UI.Controls.Control_ID := 217;
   ID_BTN_RETRAIN_DISP  : constant CuBit.UI.Controls.Control_ID := 218;
   ID_BTN_KVM_HELP      : constant CuBit.UI.Controls.Control_ID := 219;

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
   LBL_FILL     : aliased constant String := "Fill";
   LBL_FIT      : aliased constant String := "Fit";
   LBL_CENTER   : aliased constant String := "Center";
   PLACE_TABS   : constant W.Tab_Title_List (1 .. 3) :=
     [LBL_FILL'Access, LBL_FIT'Access, LBL_CENTER'Access];

   CHORD_APPLY  : constant K.Chord := K."+" (K.Ctrl, K.S);
   CHORD_CLOSE  : constant K.Chord := K."+" (K.Ctrl, K.Q);

   function Img (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      return S (S'First + 1 .. S'Last);
   end Img;

   function Center_Y (R : CuBit.UI.Rect) return Natural is
      H : constant Natural := CuBit.UI.UI_Text_Height;
   begin
      return R.y + (if R.h > H then (R.h - H) / 2 else 0);
   end Center_Y;

   procedure Initialize (V : in out View_State) is
   begin
      M.Init (V.Model);
      V.Text_Focus := Focus_None;
      V.Show_KVM_Help := False;
      V.Dragging_Display := False;
   end Initialize;

   ---------------------------------------------------------------------------
   --  Machined Alloy section card & palette helpers (matching Desktop_Settings)
   ---------------------------------------------------------------------------
   function Is_Dark_Theme (Colors : CuBit.UI.Theme) return Boolean is
     ((Unsigned_32 (Colors.panel) / 65_536) mod 256 < 128);

   function Card_Bg_Color (Colors : CuBit.UI.Theme) return CuBit.UI.Color is
     (if Is_Dark_Theme (Colors) then 16#28303B# else 16#FAFBFD#);

   function Card_Edge_Color (Colors : CuBit.UI.Theme) return CuBit.UI.Color is
     (if Is_Dark_Theme (Colors) then 16#3A4656# else 16#C2CCD8#);

   function Card_Highlight_Color (Colors : CuBit.UI.Theme) return CuBit.UI.Color is
     (if Is_Dark_Theme (Colors) then 16#343F4E# else 16#FFFFFF#);

   function Seam_Color (Colors : CuBit.UI.Theme) return CuBit.UI.Color is
     (if Is_Dark_Theme (Colors) then 16#3D495A# else 16#B5C0CE#);

   --  Elevated machined section card matching Desktop_Settings' Draw_Section_Card
   --  with a crisp Colors.accent heading and padded interior rectangle.
   procedure Draw_Section_Card
     (C       : CuBit.UI.Canvas;
      Bounds  : CuBit.UI.Rect;
      Colors  : CuBit.UI.Theme;
      Title   : String;
      Inner   : out CuBit.UI.Rect;
      Padding : Natural := 10)
   is
      Top_H : constant Natural := (if Title'Length > 0 then 28 else Padding);
   begin
      Inner := (others => 0);
      if Bounds.w < 8 or else Bounds.h < 8 then
         return;
      end if;
      CuBit.UI.Fill_Rect (C, Bounds, Card_Bg_Color (Colors));
      CuBit.UI.Stroke_Rect (C, Bounds, Card_Edge_Color (Colors), Card_Edge_Color (Colors));
      if Bounds.w > 2 and then Bounds.h > 2 then
         CuBit.UI.Fill_Rect (C, (Bounds.x + 1, Bounds.y + 1, Bounds.w - 2, 1), Card_Highlight_Color (Colors));
      end if;
      if Title'Length > 0 and then Bounds.w > 2 * Padding and then Bounds.h >= Top_H then
         CuBit.UI.Draw_Emphasis_Text_Transparent
           (CuBit.UI.With_Clip (C, (Bounds.x + Padding, Bounds.y + 4, Bounds.w - 2 * Padding, 22)),
            Bounds.x + Padding, Bounds.y + 7, Title, Colors.accent);
      end if;
      if Bounds.w > 2 * Padding and then Bounds.h > Top_H + Padding then
         Inner :=
           (x => Bounds.x + Padding,
            y => Bounds.y + Top_H,
            w => Bounds.w - 2 * Padding,
            h => Bounds.h - Top_H - Padding);
      end if;
   end Draw_Section_Card;

   ---------------------------------------------------------------------------
   --  Procedural wallpaper thumbnail cache & live canvas painter
   ---------------------------------------------------------------------------
   Thumb_Cache_Max_W : constant := 240;
   Thumb_Cache_Max_H : constant := 120;
   type Thumb_Pixel_Row is array (0 .. Thumb_Cache_Max_W - 1) of Unsigned_32;
   type Thumb_Pixel_Buf is array (0 .. Thumb_Cache_Max_H - 1) of Thumb_Pixel_Row;
   type Thumb_Cache_Entry is record
      Valid : Boolean := False;
      W, H  : Natural := 0;
      Buf   : Thumb_Pixel_Buf;
   end record;
   Thumb_Cache : array (M.Wallpaper_Index) of Thumb_Cache_Entry;

   procedure Paint_Procedural_To_Canvas
     (C      : CuBit.UI.Canvas;
      Bounds : CuBit.UI.Rect;
      Kind   : CuBit.Procedural_Wallpapers.Wallpaper_Kind)
   is
      use type System.Address, CuBit.Procedural_Wallpapers.Wallpaper_Kind;
      package CG renames Client_Canvas_Geometry;
      P   : constant CuBit.UI.Rect := CuBit.UI.Clamp_Rect (C, Bounds);
      Num : constant CG.Component := C.densityNumerator;
      Den : constant CG.Component := C.densityDenominator;
      BX0, BY0, BX1, BY1, PX0, PY0, PX1, PY1 : Natural;
   begin
      if Kind = CuBit.Procedural_Wallpapers.None
        or else C.addr = System.Null_Address or else C.pitch = 0
        or else CuBit.UI.Is_Empty (P) or else Bounds.w = 0 or else Bounds.h = 0
      then
         return;
      end if;
      if C.originX > CG.Logical_Edge'Last - (Bounds.x + Bounds.w)
        or else C.originY > CG.Logical_Edge'Last - (Bounds.y + Bounds.h)
      then
         return;
      end if;
      BX0 := CG.Relative (C.originX, Bounds.x, Num, Den);
      BY0 := CG.Relative (C.originY, Bounds.y, Num, Den);
      BX1 := CG.Relative (C.originX, Bounds.x + Bounds.w, Num, Den);
      BY1 := CG.Relative (C.originY, Bounds.y + Bounds.h, Num, Den);
      PX0 := CG.Relative (C.originX, P.x, Num, Den);
      PY0 := CG.Relative (C.originY, P.y, Num, Den);
      PX1 := CG.Relative (C.originX, P.x + P.w, Num, Den);
      PY1 := CG.Relative (C.originY, P.y + P.h, Num, Den);
      if BX1 <= BX0 or else BY1 <= BY0 or else PX1 <= PX0 or else PY1 <= PY0
        or else PX0 < BX0 or else PY0 < BY0
        or else PX1 > C.pitch / 4
      then
         return;
      end if;
      CuBit.Procedural_Wallpapers.Render_Rect
        (Target   => C.addr + Storage_Offset (BY0 * C.pitch + BX0 * 4),
         Pitch    => C.pitch,
         Origin_X => 0,
         Origin_Y => 0,
         CW       => BX1 - BX0,
         CH       => BY1 - BY0,
         Clip_X   => PX0 - BX0,
         Clip_Y   => PY0 - BY0,
         Clip_W   => PX1 - PX0,
         Clip_H   => PY1 - PY0,
         Kind     => Kind);
   end Paint_Procedural_To_Canvas;

   procedure Blit_Cached_Thumbnail
     (C      : CuBit.UI.Canvas;
      Bounds : CuBit.UI.Rect;
      Idx    : M.Wallpaper_Index)
   is
      use type System.Address, CuBit.Procedural_Wallpapers.Wallpaper_Kind;
      package CG renames Client_Canvas_Geometry;
      Kind : constant CuBit.Procedural_Wallpapers.Wallpaper_Kind :=
        CuBit.Procedural_Wallpapers.For_Slug (M.Wallpaper_Slug (Idx));
      P    : constant CuBit.UI.Rect := CuBit.UI.Clamp_Rect (C, Bounds);
      Num  : constant CG.Component := C.densityNumerator;
      Den  : constant CG.Component := C.densityDenominator;
      BX0, BY0, BX1, BY1, PX0, PY0, PX1, PY1, TW, TH : Natural;
   begin
      if Kind = CuBit.Procedural_Wallpapers.None
        or else C.addr = System.Null_Address or else C.pitch = 0
        or else CuBit.UI.Is_Empty (P) or else Bounds.w = 0 or else Bounds.h = 0
      then
         return;
      end if;
      if C.originX > CG.Logical_Edge'Last - (Bounds.x + Bounds.w)
        or else C.originY > CG.Logical_Edge'Last - (Bounds.y + Bounds.h)
      then
         return;
      end if;
      BX0 := CG.Relative (C.originX, Bounds.x, Num, Den);
      BY0 := CG.Relative (C.originY, Bounds.y, Num, Den);
      BX1 := CG.Relative (C.originX, Bounds.x + Bounds.w, Num, Den);
      BY1 := CG.Relative (C.originY, Bounds.y + Bounds.h, Num, Den);
      PX0 := CG.Relative (C.originX, P.x, Num, Den);
      PY0 := CG.Relative (C.originY, P.y, Num, Den);
      PX1 := CG.Relative (C.originX, P.x + P.w, Num, Den);
      PY1 := CG.Relative (C.originY, P.y + P.h, Num, Den);
      if BX1 <= BX0 or else BY1 <= BY0 or else PX1 <= PX0 or else PY1 <= PY0
        or else PX0 < BX0 or else PY0 < BY0
        or else PX1 > C.pitch / 4
      then
         return;
      end if;
      TW := BX1 - BX0;
      TH := BY1 - BY0;
      if TW > Thumb_Cache_Max_W or else TH > Thumb_Cache_Max_H then
         Paint_Procedural_To_Canvas (C, Bounds, Kind);
         return;
      end if;
      if not Thumb_Cache (Idx).Valid
        or else Thumb_Cache (Idx).W /= TW
        or else Thumb_Cache (Idx).H /= TH
      then
         CuBit.Procedural_Wallpapers.Render_Rect
           (Target   => Thumb_Cache (Idx).Buf'Address,
            Pitch    => Thumb_Cache_Max_W * 4,
            Origin_X => 0,
            Origin_Y => 0,
            CW       => TW,
            CH       => TH,
            Clip_X   => 0,
            Clip_Y   => 0,
            Clip_W   => TW,
            Clip_H   => TH,
            Kind     => Kind);
         Thumb_Cache (Idx).W := TW;
         Thumb_Cache (Idx).H := TH;
         Thumb_Cache (Idx).Valid := True;
      end if;

      declare
         X_Off : constant Natural := PX0 - BX0;
         Y_Off : constant Natural := PY0 - BY0;
         CopyW : constant Natural := PX1 - PX0;
         CopyH : constant Natural := PY1 - PY0;
      begin
         for Row in 0 .. CopyH - 1 loop
            declare
               Dst : array (0 .. CopyW - 1) of Unsigned_32
                 with Import, Address => C.addr + Storage_Offset ((PY0 + Row) * C.pitch + PX0 * 4);
               Src_Row : Thumb_Pixel_Row renames Thumb_Cache (Idx).Buf (Y_Off + Row);
            begin
               for Col in 0 .. CopyW - 1 loop
                  Dst (Col) := Src_Row (X_Off + Col);
               end loop;
            end;
         end loop;
      end;
   end Blit_Cached_Thumbnail;

   procedure Paint_Backdrop_Preview
     (C      : CuBit.UI.Canvas;
      Bounds : CuBit.UI.Rect;
      Prefs  : A.Preferences)
   is
      package PW renames CuBit.Procedural_Wallpapers;
      use type PW.Wallpaper_Kind;
      Flat_Col : CuBit.UI.Color;
   begin
      if Prefs.Kind = A.Solid then
         if Prefs.Color = A.Ocean then
            Flat_Col := CuBit.UI.Color (PW.Ocean_Color and 16#00FF_FFFF#);
         elsif Prefs.Scheme = A.Alloy_Dark then
            Flat_Col := CuBit.UI.Color (PW.Slate_Dark_Color and 16#00FF_FFFF#);
         else
            Flat_Col := CuBit.UI.Color (PW.Slate_Light_Color and 16#00FF_FFFF#);
         end if;
         CuBit.UI.Fill_Rect (C, Bounds, Flat_Col);
      else
         declare
            Slug : constant String := A.Name (Prefs.Image);
            Kind : PW.Wallpaper_Kind := PW.For_Slug (Slug);
         begin
            if Kind = PW.None then
               Kind := PW.Alloy_Blueprint;
            end if;
            Paint_Procedural_To_Canvas (C, Bounds, Kind);
         end;
      end if;
   end Paint_Backdrop_Preview;

   procedure Draw_Appearance_Preview
     (C      : CuBit.UI.Canvas;
      Bounds : CuBit.UI.Rect;
      Prefs  : A.Preferences;
      Colors : CuBit.UI.Theme)
   is
      package WC renames CuBit.UI.Window_Chrome;
      Preview_Colors : constant CuBit.UI.Theme := CuBit.UI.Palette (Prefs.Scheme);
      Chrome         : constant WC.Palette := WC.Colors (Prefs.Scheme);
      Win_X          : constant Natural := Bounds.x + 14;
      Win_Y          : constant Natural := Bounds.y + 12;
      Win_W          : constant Natural := (if Bounds.w > 28 then Bounds.w - 28 else 0);
      Win_H          : constant Natural := (if Bounds.h > 24 then Bounds.h - 24 else 0);
      Win_R          : constant CuBit.UI.Rect := (Win_X, Win_Y, Win_W, Win_H);
      Inner_W        : constant Natural :=
        (if Win_W > 2 * WC.Border_Width then Win_W - 2 * WC.Border_Width else 0);
      Btn_W          : constant Natural :=
        (if Win_W > 2 * UM.Space_L then Win_W - 2 * UM.Space_L else 0);
      Btn_R          : constant CuBit.UI.Rect :=
        (Win_X + UM.Space_L, Win_Y + WC.Client_Top + UM.Space_S, Btn_W, UM.Control_Height);
   begin
      if Bounds.w < 40 or else Bounds.h < 40 then
         return;
      end if;

      Paint_Backdrop_Preview (C, Bounds, Prefs);
      CuBit.UI.Stroke_Rect (C, Bounds, Colors.shadow, Colors.highlight);

      if Win_W >= 60 and then Win_H >= WC.Client_Top + UM.Control_Height + UM.Space_S then
         CuBit.UI.Fill_Rect (C, Win_R, Preview_Colors.face);
         CuBit.UI.Stroke_Rect (C, Win_R, Chrome.Active_Border, Chrome.Active_Border);
         CuBit.UI.Fill_Rect
           (C, (Win_X + WC.Border_Width, Win_Y + WC.Border_Width, Inner_W, WC.Stripe_Height),
            Preview_Colors.accent);
         CuBit.UI.Fill_Rect
           (C, (Win_X + WC.Border_Width, Win_Y + WC.Bar_Top, Inner_W, WC.Bar_Height),
            Preview_Colors.titleBar);
         CuBit.UI.Fill_Rect
           (C, (Win_X + WC.Border_Width, Win_Y + WC.Bar_Top + WC.Bar_Height, Inner_W, WC.Rule_Height),
            Chrome.Rule);
         CuBit.UI.Fill_Rect
           (C, (Win_X + WC.Tile_Left,
                Win_Y + WC.Bar_Top + (WC.Bar_Height - WC.Tile_Size) / 2,
                WC.Tile_Size, WC.Tile_Size),
            Preview_Colors.accent);
         CuBit.UI.Draw_UI_Text_Transparent
           (CuBit.UI.With_Clip (C, (Win_X + WC.Title_Left, Win_Y + WC.Bar_Top,
                                    Win_W - WC.Title_Left - 6, WC.Bar_Height)),
            Win_X + WC.Title_Left,
            Win_Y + WC.Bar_Top + (WC.Bar_Height - Natural'Min (WC.Bar_Height, CuBit.UI.UI_Text_Height)) / 2,
            "Alloy", Chrome.Active_Title);
         if Btn_W >= 36 then
            CuBit.UI.Draw_Button (C, Btn_R, Preview_Colors, CuBit.UI.Button_Normal, "Preview");
         end if;
      end if;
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
      Top_H     : constant Natural := 136;
      Top_R     : constant CuBit.UI.Rect := (Area.x, Area.y, Area.w, Natural'Min (Top_H, Area.h));
      Bot_Y     : constant Natural := Top_R.y + Top_R.h + 10;
      Bot_H     : constant Natural := (if Area.y + Area.h > Bot_Y then Area.y + Area.h - Bot_Y else 0);
      Bot_R     : constant CuBit.UI.Rect := (Area.x, Bot_Y, Area.w, Bot_H);
      Inner     : CuBit.UI.Rect;
      Scheme_Ix : Natural := (if V.Model.Pending_Appearance.Scheme = A.Alloy_Dark then 1 else 0);
      Pl_Ix     : Natural := A.Placement'Pos (V.Model.Pending_Appearance.Position);
      Changed   : Boolean := False;
      Res       : CuBit.UI.Widget_Result;
      Is_Dark   : constant Boolean := Is_Dark_Theme (Colors);
      Card_Bg   : constant CuBit.UI.Color := (if Is_Dark then 16#232B35# else 16#F2F5F9#);
      Card_Hot  : constant CuBit.UI.Color := (if Is_Dark then 16#2E3845# else 16#FFFFFF#);
      Edge_Col  : constant CuBit.UI.Color := Card_Edge_Color (Colors);
   begin
      --  Section 1: Live Preview & Alloy Theme (matching Desktop_Settings)
      Draw_Section_Card (C, Top_R, Colors, "", Inner, Padding => 12);
      if Inner.w > 220 and then Inner.h >= 96 then
         declare
            Prev_W  : constant Natural := 172;
            Prev_H  : constant Natural := Natural'Min (96, Inner.h - 18);
            Prev_R  : constant CuBit.UI.Rect := (Inner.x, Inner.y, Prev_W, Prev_H);
            Right_X : constant Natural := Inner.x + Prev_W + 20;
            Right_W : constant Natural := (if Inner.w > Prev_W + 20 then Inner.w - Prev_W - 20 else 0);
         begin
            Draw_Appearance_Preview (C, Prev_R, V.Model.Pending_Appearance, Colors);
            W.Label (C, (Inner.x, Inner.y + Prev_H + 3, Prev_W, 18), Colors,
                     "Live preview", Muted => True);

            if Right_W >= 180 then
               CuBit.UI.Draw_Emphasis_Text_Transparent
                 (C, Right_X, Inner.y, "Theme", Colors.accent);
               declare
                  Light_W : constant Natural := 26 + CuBit.UI.UI_Text_Width ("Light") + 12;
                  Dark_W  : constant Natural := 26 + CuBit.UI.UI_Text_Width ("Dark") + 12;
               begin
                  W.Label (C, (Right_X, Inner.y + 27, 54, 20), Colors, "Theme:");
                  W.Radio_Button
                    (C, UI_St, Map, ID_SCHEME_FIRST,
                     (Right_X + 58, Inner.y + 25, Light_W, 22), Damage, Colors,
                     "Light", SelectedValue => 0, Value => Scheme_Ix, Result => Res);
                  W.Radio_Button
                    (C, UI_St, Map,
                     CuBit.UI.Controls.Control_ID (Natural (ID_SCHEME_FIRST) + 1),
                     (Right_X + 58 + Light_W + 10, Inner.y + 25, Dark_W, 22), Damage, Colors,
                     "Dark", SelectedValue => 1, Value => Scheme_Ix, Result => Res);
                  V.Model.Pending_Appearance.Scheme :=
                    (if Scheme_Ix = 1 then A.Alloy_Dark else A.Alloy_Light);
               end;
               W.Label (C, (Right_X, Inner.y + 58, Right_W, 20), Colors,
                        "Applies to desktop chrome and shared-toolkit apps immediately.",
                        Muted => True);
            end if;
         end;
      end if;

      --  Section 2: Desktop Background & Scrollable Procedural Wallpaper Gallery
      if Bot_H >= 140 then
         Draw_Section_Card (C, Bot_R, Colors, "", Inner, Padding => 12);
         if Inner.w > 220 and then Inner.h >= 110 then
            declare
               Ocean_W  : constant Natural := W.Button_Width ("Ocean");
               Slate_W  : constant Natural := W.Button_Width ("Slate");
               Ocean_X  : constant Natural := Inner.x + Inner.w - Ocean_W;
               Slate_X  : constant Natural := (if Ocean_X > Slate_W + 6 then Ocean_X - Slate_W - 6 else Inner.x);
               Solid_LX : constant Natural := (if Slate_X > 70 then Slate_X - 70 else Inner.x);
               Gal_Y    : constant Natural := Inner.y + 30;
               Bot_Bar_H : constant Natural := 30;
               Gal_H    : constant Natural :=
                 (if Inner.h > 30 + Bot_Bar_H + 8 then Inner.h - 30 - Bot_Bar_H - 8 else 0);
               Gal_R    : constant CuBit.UI.Rect := (Inner.x, Gal_Y, Inner.w, Gal_H);
               SB_W     : constant Positive := 16;
               Pad      : constant Positive := 8;
               Gap      : constant Positive := 8;
               Thumb_H  : constant Positive := 64;
               Foot_H   : constant Positive := 22;
               Card_H   : constant Positive := Thumb_H + Foot_H + 4;
               Row_Pitch : constant Positive := Card_H + Gap;
               Sel_Idx  : Natural := M.Selected_Wallpaper_Index (V.Model);
               Slate_Sel : constant Boolean :=
                 V.Model.Pending_Appearance.Kind = A.Solid
                 and then V.Model.Pending_Appearance.Color = A.Slate;
               Ocean_Sel : constant Boolean :=
                 V.Model.Pending_Appearance.Kind = A.Solid
                 and then V.Model.Pending_Appearance.Color = A.Ocean;
            begin
               --  Top header row: "Desktop background" + Solid fill Slate / Ocean buttons
               CuBit.UI.Draw_Emphasis_Text_Transparent
                 (C, Inner.x, Inner.y + 3, "Desktop background", Colors.accent);
               if Solid_LX > Inner.x + 150 then
                  W.Label (C, (Solid_LX, Inner.y + 3, 66, 20), Colors, "Solid fill", Muted => True);
               end if;
               W.Button (C, UI_St, Map, ID_SOLID_SLATE, (Slate_X, Inner.y, Slate_W, 24),
                         Damage, Colors, (if Slate_Sel then "* Slate" else "Slate"), Res);
               if Res.activated then
                  M.Select_Solid (V.Model, A.Slate);
                  Sel_Idx := 0;
               end if;
               W.Button (C, UI_St, Map, ID_SOLID_OCEAN, (Ocean_X, Inner.y, Ocean_W, 24),
                         Damage, Colors, (if Ocean_Sel then "* Ocean" else "Ocean"), Res);
               if Res.activated then
                  M.Select_Solid (V.Model, A.Ocean);
                  Sel_Idx := 0;
               end if;

               --  Sunken 3-column procedural wallpaper thumbnail gallery
               if Gal_H >= Card_H + Pad then
                  declare
                     Cols       : constant Positive := (if Gal_R.w >= 480 then 3 else 2);
                     Total_Rows : constant Positive := (M.Wallpaper_Count + Cols - 1) / Cols;
                     Vis_Rows   : constant Positive :=
                       Positive (Integer'Max (1, (Integer (Gal_H) - 2 * Pad + Gap) / Row_Pitch));
                     Need_SB    : constant Boolean := Total_Rows > Vis_Rows;
                     Max_Top    : constant Natural :=
                       (if Total_Rows > Vis_Rows then Total_Rows - Vis_Rows else 0);
                     View_W     : constant Natural :=
                       (if Need_SB and then Gal_R.w > SB_W + 4 then Gal_R.w - SB_W - 2 else Gal_R.w);
                     View_R     : constant CuBit.UI.Rect := (Gal_R.x, Gal_R.y, View_W, Gal_R.h);
                     Card_W     : constant Natural :=
                       (if View_W > 2 * Pad + (Cols - 1) * Gap
                        then (View_W - 2 * Pad - (Cols - 1) * Gap) / Cols
                        else 80);
                     Gal_Clip   : constant CuBit.UI.Canvas :=
                       CuBit.UI.With_Clip (C, (View_R.x + 1, View_R.y + 1,
                                               (if View_R.w > 2 then View_R.w - 2 else 0),
                                               (if View_R.h > 2 then View_R.h - 2 else 0)));
                     PC         : constant CuBit.UI.Canvas :=
                       CuBit.UI.With_Repair_Clip (C, Damage);
                  begin
                     if V.Model.Wallpaper_Scroll > Max_Top then
                        V.Model.Wallpaper_Scroll := Max_Top;
                     end if;
                     CuBit.UI.Fill_Rect (C, Gal_R, Colors.field);

                     for Row_Off in 0 .. Vis_Rows loop
                        declare
                           Grid_Row : constant Natural := V.Model.Wallpaper_Scroll + Row_Off;
                           Card_Y   : constant Natural := Gal_R.y + Pad + Row_Off * Row_Pitch;
                        begin
                           exit when Grid_Row >= Total_Rows;
                           exit when Row_Off > 0 and then Card_Y >= Gal_R.y + Gal_R.h - 4;
                           for Col in 0 .. Cols - 1 loop
                              declare
                                 Idx : constant Natural := Grid_Row * Cols + Col + 1;
                                 Card_X : constant Natural := Gal_R.x + Pad + Col * (Card_W + Gap);
                                 Card_R : constant CuBit.UI.Rect := (Card_X, Card_Y, Card_W, Card_H);
                                 Vis_Card : constant CuBit.UI.Rect := CuBit.UI.Clamp_Rect (Gal_Clip, Card_R);
                                 Thumb_R : constant CuBit.UI.Rect :=
                                   (Card_X + 2, Card_Y + 2,
                                    (if Card_W > 4 then Card_W - 4 else 0), Thumb_H);
                                 Foot_R : constant CuBit.UI.Rect :=
                                   (Card_X + 1, Card_Y + 2 + Thumb_H,
                                    (if Card_W > 2 then Card_W - 2 else 0),
                                    (if Card_H > Thumb_H + 3 then Card_H - Thumb_H - 3 else 0));
                                 CID : CuBit.UI.Controls.Control_ID;
                                 Card_Res : CuBit.UI.Widget_Result;
                                 Is_Chosen : Boolean;
                                 Rim_Col, Foot_Bg, Foot_Ink : CuBit.UI.Color;
                                 Lbl_X, Lbl_Y, Lbl_W : Natural;
                              begin
                                 exit when Idx > M.Wallpaper_Count;
                                 CID := CuBit.UI.Controls.Control_ID
                                   (Natural (ID_WP_ITEM_FIRST) + Idx - 1);
                                 CuBit.UI.Controls.Add (Map, CID, CuBit.UI.Input_Rect (PC, Vis_Card), Damage);
                                 Card_Res := CuBit.UI.State.Button
                                   (UI_St, CuBit.UI.Controls.Bounds (Map, CID),
                                    CuBit.UI.State.Widget_ID (CID));
                                 if Card_Res.activated then
                                    CuBit.UI.State.Request_Followup_Render (UI_St);
                                    M.Select_Wallpaper (V.Model, M.Wallpaper_Index (Idx));
                                    Sel_Idx := Idx;
                                 end if;

                                 Is_Chosen := (Idx = Sel_Idx);
                                 Rim_Col :=
                                   (if Is_Chosen then Colors.accent
                                    elsif Card_Res.hot then Colors.highlight
                                    else Edge_Col);
                                 Foot_Bg :=
                                   (if Is_Chosen then Colors.selection
                                    elsif Card_Res.hot then Card_Hot
                                    else Card_Bg);
                                 Foot_Ink :=
                                   (if Is_Chosen then Colors.selectionText else Colors.text);

                                 CuBit.UI.Fill_Rect
                                   (Gal_Clip, Card_R, (if Card_Res.hot then Card_Hot else Card_Bg));
                                 if Thumb_R.w > 0 and then Thumb_R.h > 0 then
                                    Blit_Cached_Thumbnail (Gal_Clip, Thumb_R, M.Wallpaper_Index (Idx));
                                    CuBit.UI.Stroke_Rect (Gal_Clip, Thumb_R, Edge_Col, Edge_Col);
                                 end if;
                                 if Foot_R.w > 0 and then Foot_R.h > 0 then
                                    declare
                                       Lbl : constant String := M.Wallpaper_Label (M.Wallpaper_Index (Idx));
                                    begin
                                       Lbl_W := CuBit.UI.UI_Text_Width (Lbl);
                                       Lbl_X := Foot_R.x + (if Foot_R.w > Lbl_W + 8 then (Foot_R.w - Lbl_W) / 2 else 4);
                                       Lbl_Y := Center_Y (Foot_R);
                                       CuBit.UI.Fill_Rect (Gal_Clip, Foot_R, Foot_Bg);
                                       CuBit.UI.Draw_UI_Text_Transparent
                                         (CuBit.UI.With_Clip (Gal_Clip, Foot_R), Lbl_X, Lbl_Y, Lbl, Foot_Ink);
                                    end;
                                 end if;
                                 CuBit.UI.Stroke_Rect (Gal_Clip, Card_R, Rim_Col, Rim_Col);
                                 if Is_Chosen and then Card_R.w > 4 and then Card_R.h > 4 then
                                    CuBit.UI.Stroke_Rect
                                      (Gal_Clip, (Card_R.x + 1, Card_R.y + 1, Card_R.w - 2, Card_R.h - 2),
                                       Colors.accent, Colors.accent);
                                 end if;
                              end;
                           end loop;
                        end;
                     end loop;

                     if Need_SB then
                        W.Vertical_Scrollbar
                          (C, UI_St, Map, ID_WP_SCROLL,
                           (Gal_R.x + Gal_R.w - SB_W - 1, Gal_R.y + 1, SB_W, Gal_R.h - 2),
                           Damage, Colors, 0, Max_Top, V.Model.Wallpaper_Scroll, Res,
                           PageSize => Vis_Rows, WheelArea => Gal_R, WheelStep => 1);
                     end if;
                     CuBit.UI.Stroke_Rect (C, Gal_R, Colors.shadow, Colors.highlight);
                  end;
               end if;

               --  Bottom row: Placement (Fill / Fit / Center)
               declare
                  Pl_Y : constant Natural := Gal_Y + Gal_H + 8;
                  Pl_W : constant Natural := Natural'Min (240, Inner.w - 90);
               begin
                  if Pl_Y + 26 <= Inner.y + Inner.h then
                     W.Label (C, (Inner.x, Pl_Y + 3, 86, 20), Colors, "Placement", Muted => True);
                     W.Segmented_Control
                       (C, UI_St, Map, ID_PLACEMENT_FIRST,
                        (Inner.x + Inner.w - Pl_W, Pl_Y, Pl_W, 26),
                        Damage, Colors, PLACE_TABS, Pl_Ix, Changed,
                        Enabled => V.Model.Pending_Appearance.Kind = A.Image);
                     if Changed then
                        V.Model.Pending_Appearance.Position := A.Placement'Val (Pl_Ix);
                     end if;
                  end if;
               end;
            end;
         end if;
      end if;
   end Render_Appearance;

   ---------------------------------------------------------------------------
   --  Display Arrangement Stage projection & tile geometry (matching Desktop)
   ---------------------------------------------------------------------------
   Stage_Margin       : constant := 14;
   Primary_Bar_Inset  : constant := 5;
   Primary_Bar_Height : constant := 5;

   function Project_Layout
     (Layout : CuBit.Display_Layouts.Layout;
      Area   : CuBit.UI.Rect) return Stage_Transform
   is
      package DG renames CuBit.Display_Geometry;
      Left, Top      : Long_Long_Integer := Long_Long_Integer'Last;
      Right, Bottom  : Long_Long_Integer := Long_Long_Integer'First;
      Divisor, W, H  : Positive;
      Inner_W        : constant Positive :=
        Positive (Integer'Max (1, Integer (Area.w) - Integer (Natural'Min (Area.w, 2 * Stage_Margin))));
      Inner_H        : constant Positive :=
        Positive (Integer'Max (1, Integer (Area.h) - Integer (Natural'Min (Area.h, 2 * Stage_Margin))));
      Span_W, Span_H : Long_Long_Integer;
   begin
      if Layout.Count = 0 then
         return (others => <>);
      end if;
      for I in 1 .. Layout.Count loop
         declare
            R : constant DG.Logical_Rectangle := DG.Bounds (Layout.Items (I).Geometry);
         begin
            Left   := Long_Long_Integer'Min (Left, Long_Long_Integer (R.Left));
            Top    := Long_Long_Integer'Min (Top, Long_Long_Integer (R.Top));
            Right  := Long_Long_Integer'Max (Right, Long_Long_Integer (R.Right));
            Bottom := Long_Long_Integer'Max (Bottom, Long_Long_Integer (R.Bottom));
         end;
      end loop;
      Span_W := Long_Long_Integer'Max (1, Long_Long_Integer'Min (Long_Long_Integer (Positive'Last), Right - Left));
      Span_H := Long_Long_Integer'Max (1, Long_Long_Integer'Min (Long_Long_Integer (Positive'Last), Bottom - Top));
      W := Positive (Span_W);
      H := Positive (Span_H);
      Divisor := Positive
        (Long_Long_Integer'Max
           (1,
            Long_Long_Integer'Max
              ((Long_Long_Integer (W) + Long_Long_Integer (Inner_W) - 1) / Long_Long_Integer (Inner_W),
               (Long_Long_Integer (H) + Long_Long_Integer (Inner_H) - 1) / Long_Long_Integer (Inner_H))));
      return
        (X         => Integer (Area.x) + (Integer (Area.w) - W / Divisor) / 2,
         Y         => Integer (Area.y) + (Integer (Area.h) - H / Divisor) / 2,
         Logical_X => Integer (Long_Long_Integer'Max (Long_Long_Integer (Integer'First),
                                Long_Long_Integer'Min (Long_Long_Integer (Integer'Last), Left))),
         Logical_Y => Integer (Long_Long_Integer'Max (Long_Long_Integer (Integer'First),
                                Long_Long_Integer'Min (Long_Long_Integer (Integer'Last), Top))),
         Divisor   => Divisor);
   end Project_Layout;

   function Tile_Rect
     (V    : View_State;
      Area : CuBit.UI.Rect;
      I    : CuBit.Display_Layouts.Viewport_Index) return CuBit.UI.Rect
   is
      package DG renames CuBit.Display_Geometry;
      package DL renames CuBit.Display_Layouts;
      use type DG.Logical_Coordinate;
      T : Stage_Transform :=
        (if V.Dragging_Display then V.Drag_Transform
         else Project_Layout (V.Model.Pending_Layout, Area));
      R : constant DG.Logical_Rectangle :=
        DG.Bounds (V.Model.Pending_Layout.Items (I).Geometry);
   begin
      if V.Dragging_Display and then V.Model.Pending_Layout.Count > 1
        and then V.Model.Selected_Display in 1 .. V.Model.Pending_Layout.Count
      then
         --  Normalization moves the desktop origin, not the stationary tile.
         declare
            Anchor : constant DL.Viewport_Index :=
              (if V.Model.Selected_Display = 1 then 2 else 1);
         begin
            T.Logical_X := T.Logical_X
              + Integer (V.Model.Pending_Layout.Items (Anchor).Geometry.X)
              - Integer (V.Drag_Original.Items (Anchor).Geometry.X);
            T.Logical_Y := T.Logical_Y
              + Integer (V.Model.Pending_Layout.Items (Anchor).Geometry.Y)
              - Integer (V.Drag_Original.Items (Anchor).Geometry.Y);
         end;
      end if;
      return
        (x => Natural (Integer'Max (0, T.X + (Integer (R.Left) - T.Logical_X) / T.Divisor)),
         y => Natural (Integer'Max (0, T.Y + (Integer (R.Top) - T.Logical_Y) / T.Divisor)),
         w => Natural (Integer'Max (1, Integer (R.Right - R.Left) / T.Divisor)),
         h => Natural (Integer'Max (1, Integer (R.Bottom - R.Top) / T.Divisor)));
   end Tile_Rect;

   procedure Render_Display
     (V      : in out View_State;
      C      : CuBit.UI.Canvas;
      UI_St  : in out CuBit.UI.State.UI_State;
      Map    : in out CuBit.UI.Controls.Control_Map;
      Full   : CuBit.UI.Rect;
      Area   : CuBit.UI.Rect;
      Damage : CuBit.UI.Rect;
      Colors : CuBit.UI.Theme;
      Action : in out Host_Action)
   is
      package DG renames CuBit.Display_Geometry;
      package DL renames CuBit.Display_Layouts;
      use type W.Spinner_Step, M.Scale_Preset, DL.Named_Display_ID;
      Is_Dark   : constant Boolean := Is_Dark_Theme (Colors);
      Edge_Col  : constant CuBit.UI.Color := Card_Edge_Color (Colors);
      Hi_Col    : constant CuBit.UI.Color := Card_Highlight_Color (Colors);
      Stage_Bg  : constant CuBit.UI.Color := (if Is_Dark then 16#141A22# else 16#D4DCE6#);
      Idle_Top  : constant CuBit.UI.Color := (if Is_Dark then 16#3A485B# else 16#6B7E94#);
      Idle_Bot  : constant CuBit.UI.Color := (if Is_Dark then 16#2A3646# else 16#526478#);
      Lbl_W     : constant Natural := 148;
      Val_Off   : constant Natural := 156;
      Stage_H   : constant Natural :=
        Natural'Min (162, Natural'Max (102, (if Area.h > 286 then Area.h - 286 else 102)));
      Box1_H    : constant Natural := Natural'Min (Area.h, Stage_H + 146);
      Box1      : constant CuBit.UI.Rect := (Area.x, Area.y, Area.w, Box1_H);
      Box2      : constant CuBit.UI.Rect :=
        (Area.x, Area.y + Box1_H + 10, Area.w,
         (if Area.h > Box1_H + 14 then Area.h - Box1_H - 10 else 0));
      Inner     : CuBit.UI.Rect;
      Step      : W.Spinner_Step;
      Res       : CuBit.UI.Widget_Result;
   begin
      Draw_Section_Card (C, Box1, Colors, "Display Arrangement", Inner, Padding => 12);
      if Inner.w > 260 and then Inner.h >= Stage_H + 88 then
         declare
            Stage_R  : constant CuBit.UI.Rect := (Inner.x, Inner.y, Inner.w, Stage_H);
            Clip     : constant CuBit.UI.Canvas := CuBit.UI.With_Clip (C, Stage_R);
            Y        : Natural := Stage_R.y + Stage_R.h + 10;
            Cur_Mode : Natural := (if V.Model.Pending_Mirror then 1 else 0);
            Has_Live : constant Boolean :=
              V.Model.Display_Live_Available and then V.Model.Pending_Layout.Count > 0;
            Can_Prim : constant Boolean :=
              Has_Live
              and then not V.Model.Pending_Mirror
              and then V.Model.Pending_Layout.Count > 1
              and then V.Model.Selected_Display in 1 .. V.Model.Pending_Layout.Count
              and then V.Model.Pending_Layout.Items (V.Model.Selected_Display).Display
                       /= V.Model.Pending_Primary;
         begin
            --  Register the arrangement stage for continuous drag repaints.
            CuBit.UI.Controls.Add
              (Map, ID_ARRANGEMENT_STAGE, Stage_R,
               actionDamage     => Full,
               cursor           => CuBit.UI.Pointer_Default,
               continuousAction => True);

            --  Process pointer select / drag before painting so tiles move with zero lag.
            if Has_Live and then not V.Model.Pending_Mirror then
               if UI_St.pointer.pressed
                 and then CuBit.UI.Point_In_Rect (UI_St.pointer.x, UI_St.pointer.y, Stage_R)
               then
                  for I in 1 .. V.Model.Pending_Layout.Count loop
                     if CuBit.UI.Point_In_Rect
                          (UI_St.pointer.x, UI_St.pointer.y, Tile_Rect (V, Stage_R, I))
                     then
                        M.Select_Display (V.Model, I);
                        V.Drag_Original    := V.Model.Pending_Layout;
                        V.Drag_Transform   := Project_Layout (V.Model.Pending_Layout, Stage_R);
                        V.Drag_Start_X     := Integer (UI_St.pointer.x);
                        V.Drag_Start_Y     := Integer (UI_St.pointer.y);
                        V.Dragging_Display := V.Model.Pending_Layout.Count > 1;
                        exit;
                     end if;
                  end loop;
               elsif V.Dragging_Display then
                  if V.Model.Selected_Display in 1 .. V.Drag_Original.Count then
                     declare
                        NX       : constant Integer :=
                          Integer (V.Drag_Original.Items (V.Model.Selected_Display).Geometry.X)
                          + (Integer (UI_St.pointer.x) - V.Drag_Start_X) * V.Drag_Transform.Divisor;
                        NY       : constant Integer :=
                          Integer (V.Drag_Original.Items (V.Model.Selected_Display).Geometry.Y)
                          + (Integer (UI_St.pointer.y) - V.Drag_Start_Y) * V.Drag_Transform.Divisor;
                        ClampedX : constant DG.Output_Origin :=
                          DG.Output_Origin
                            (Integer'Max (Integer (DG.Output_Origin'First),
                                          Integer'Min (Integer (DG.Output_Origin'Last), NX)));
                        ClampedY : constant DG.Output_Origin :=
                          DG.Output_Origin
                            (Integer'Max (Integer (DG.Output_Origin'First),
                                          Integer'Min (Integer (DG.Output_Origin'Last), NY)));
                        Accepted : Boolean := False;
                     begin
                        M.Move_Display_To
                          (V.Model, V.Drag_Original, V.Model.Selected_Display,
                           ClampedX, ClampedY, Accepted);
                        pragma Unreferenced (Accepted);
                     end;
                  end if;
                  if UI_St.pointer.released or else not UI_St.pointer.down then
                     V.Dragging_Display := False;
                  end if;
               end if;
            else
               V.Dragging_Display := False;
            end if;

            --  Recessed machined arrangement stage
            CuBit.UI.Fill_Rect (C, Stage_R, Stage_Bg);
            CuBit.UI.Stroke_Rect (C, Stage_R, Edge_Col, Hi_Col);

            if not Has_Live then
               declare
                  Msg : constant String :=
                    "Live display geometry unavailable -- click Refresh after Desktop starts.";
                  MW  : constant Natural := CuBit.UI.UI_Text_Width (Msg);
                  MX  : constant Natural :=
                    Stage_R.x + (if Stage_R.w > MW + 12 then (Stage_R.w - MW) / 2 else 6);
               begin
                  CuBit.UI.Draw_UI_Text_Transparent
                    (Clip, MX, Center_Y (Stage_R), Msg, Colors.muted);
               end;
            elsif V.Model.Pending_Mirror and then V.Model.Has_Secondary_Display then
               --  Stacked mirrored monitor tile preview
               declare
                  R   : constant CuBit.UI.Rect := Tile_Rect (V, Stage_R, 1);
                  G1  : DG.Output renames V.Model.Pending_Layout.Items (1).Geometry;
                  T1  : constant String := "Display 1 + 2";
                  T2  : constant String :=
                    "Mirrored (" & Img (Natural (G1.Width)) & "x" & Img (Natural (G1.Height)) & ")";
                  Back_R : constant CuBit.UI.Rect :=
                    (R.x + 6, R.y + 6, R.w, R.h);
               begin
                  CuBit.UI.Fill_Vertical_Gradient (Clip, Back_R, Idle_Top, Idle_Bot);
                  CuBit.UI.Stroke_Rect (Clip, Back_R, Colors.face, Colors.shadow);
                  CuBit.UI.Fill_Vertical_Gradient
                    (Clip, R, Colors.activeTitleTop, Colors.activeTitleBottom);
                  CuBit.UI.Stroke_Rect (Clip, R, Colors.highlight, Colors.shadow);
                  if R.w > 2 * Primary_Bar_Inset and then R.h > Primary_Bar_Inset + Primary_Bar_Height then
                     CuBit.UI.Fill_Rect
                       (Clip,
                        (R.x + Primary_Bar_Inset, R.y + Primary_Bar_Inset,
                         R.w - 2 * Primary_Bar_Inset, Primary_Bar_Height),
                        Colors.highlight);
                  end if;
                  declare
                     TClip : constant CuBit.UI.Canvas := CuBit.UI.With_Clip (Clip, R);
                     TY    : constant Natural := R.y + Primary_Bar_Inset + Primary_Bar_Height + 6;
                  begin
                     CuBit.UI.Draw_Emphasis_Text_Transparent
                       (TClip, R.x + 8, TY, T1, Colors.selectionText);
                     if R.h >= 46 then
                        CuBit.UI.Draw_UI_Text_Transparent
                          (TClip, R.x + 8, TY + 18, T2, Colors.selectionText);
                     end if;
                  end;
               end;
            else
               for I in 1 .. V.Model.Pending_Layout.Count loop
                  declare
                     R      : constant CuBit.UI.Rect := Tile_Rect (V, Stage_R, I);
                     Chosen : constant Boolean := I = V.Model.Selected_Display;
                     Is_P   : constant Boolean :=
                       V.Model.Pending_Layout.Items (I).Display = V.Model.Pending_Primary;
                     G      : DG.Output renames V.Model.Pending_Layout.Items (I).Geometry;
                     TClip  : constant CuBit.UI.Canvas := CuBit.UI.With_Clip (Clip, R);
                     Top_C  : constant CuBit.UI.Color :=
                       (if Chosen then Colors.activeTitleTop else Idle_Top);
                     Bot_C  : constant CuBit.UI.Color :=
                       (if Chosen then Colors.activeTitleBottom else Idle_Bot);
                     TY     : constant Natural := R.y + Primary_Bar_Inset + Primary_Bar_Height + 6;
                  begin
                     CuBit.UI.Fill_Vertical_Gradient (Clip, R, Top_C, Bot_C);
                     CuBit.UI.Stroke_Rect
                       (Clip, R, (if Chosen then Colors.highlight else Colors.face), Colors.shadow);
                     if Chosen and then R.w > 4 and then R.h > 4 then
                        CuBit.UI.Stroke_Rect
                          (Clip, (R.x + 1, R.y + 1, R.w - 2, R.h - 2),
                           Colors.accent, Colors.accent);
                     end if;
                     if Is_P and then R.w > 2 * Primary_Bar_Inset
                       and then R.h > Primary_Bar_Inset + Primary_Bar_Height
                     then
                        CuBit.UI.Fill_Rect
                          (Clip,
                           (R.x + Primary_Bar_Inset, R.y + Primary_Bar_Inset,
                            R.w - 2 * Primary_Bar_Inset, Primary_Bar_Height),
                           Colors.highlight);
                     end if;
                     CuBit.UI.Draw_Emphasis_Text_Transparent
                       (TClip, R.x + 8, TY, "Display " & Img (I), Colors.selectionText);
                     if R.h >= 46 then
                        CuBit.UI.Draw_UI_Text_Transparent
                          (TClip, R.x + 8, TY + 18,
                           Img (Natural (G.Width)) & "x" & Img (Natural (G.Height)),
                           Colors.selectionText);
                     end if;
                     if Is_P and then R.h >= 66 then
                        CuBit.UI.Draw_UI_Text_Transparent
                          (TClip, R.x + 8, TY + 34, "Primary", Colors.selectionText);
                     end if;
                  end;
               end loop;
            end if;

            --  Row 1: Display mode (Extend / Mirror radio buttons)
            W.Label (C, (Inner.x, Y + 2, Lbl_W, 20), Colors, "Display mode");
            if V.Model.Has_Secondary_Display then
               W.Radio_Button
                 (C, UI_St, Map, ID_DISP_MODE_EXTEND,
                  (Inner.x + Val_Off, Y, 96, 22), Damage, Colors,
                  "Extend", SelectedValue => 0, Value => Cur_Mode, Result => Res);
               W.Radio_Button
                 (C, UI_St, Map, ID_DISP_MODE_MIRROR,
                  (Inner.x + Val_Off + 104, Y, 96, 22), Damage, Colors,
                  "Mirror", SelectedValue => 1, Value => Cur_Mode, Result => Res);
               M.Set_Display_Mirror (V.Model, Cur_Mode = 1);
            else
               W.Label (C, (Inner.x + Val_Off, Y + 2, Inner.w - Val_Off, 20), Colors,
                        "Single display connected", Muted => True);
            end if;

            --  Row 2: Selected display + Make Primary
            Y := Y + 28;
            W.Label (C, (Inner.x, Y + 4, Lbl_W, 20), Colors, "Selected display");
            declare
               MP_W  : constant Natural := W.Button_Width ("Make Primary");
               MP_X  : constant Natural := Inner.x + Inner.w - MP_W;
               Sum_W : constant Natural :=
                 (if MP_X > Inner.x + Val_Off + 8 then MP_X - (Inner.x + Val_Off) - 8 else 80);
            begin
               W.Label (C, (Inner.x + Val_Off, Y + 4, Sum_W, 20), Colors,
                        M.Selected_Display_Summary (V.Model));
               if Can_Prim then
                  W.Button (C, UI_St, Map, ID_DISP_MAKE_PRIM, (MP_X, Y, MP_W, 26),
                            Damage, Colors, "Make Primary", Res);
                  if Res.activated then
                     M.Make_Selected_Primary (V.Model);
                  end if;
               else
                  W.Disabled_Button (C, (MP_X, Y, MP_W, 26), Colors, "Make Primary");
               end if;
            end;

            --  Row 3: Interface scale (Spinner) + inline drag hint
            Y := Y + 32;
            W.Label (C, (Inner.x, Y + 4, Lbl_W, 20), Colors, "Interface scale");
            W.Spinner
              (C, UI_St, Map, ID_SCALE_SPIN,
               (Inner.x + Val_Off, Y, 148, 26), Damage, Colors,
               M.Scale_Label (V.Model.Pending_Scale), Step,
               canDown => V.Model.Pending_Scale > M.Scale_Preset'First,
               canUp   => V.Model.Pending_Scale < M.Scale_Preset'Last);
            if Step = W.Step_Down then
               V.Model.Pending_Scale := M.Scale_Preset'Pred (V.Model.Pending_Scale);
            elsif Step = W.Step_Up then
               V.Model.Pending_Scale := M.Scale_Preset'Succ (V.Model.Pending_Scale);
            end if;
            if Inner.w > Val_Off + 164 then
               W.Label
                 (C, (Inner.x + Val_Off + 160, Y + 4, Inner.w - Val_Off - 160, 20), Colors,
                  (if V.Model.Pending_Layout.Count > 1 and then not V.Model.Pending_Mirror
                   then "Drag tiles above to arrange"
                   else "Auto follows physical DPI"),
                  Muted => True);
            end if;
         end;
      end if;

      if Box2.h >= 112 then
         Draw_Section_Card (C, Box2, Colors, "Saved Display Scenes", Inner, Padding => 10);
         if Inner.w > 140 and then Inner.h >= 72 then
            declare
               Btn_Row_H : constant Natural := 30;
               List_H    : constant Natural :=
                 (if Inner.h > Btn_Row_H + 8 then Inner.h - Btn_Row_H - 8 else 26);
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
               BX        : Natural := Inner.x;
               BW        : Natural;
            begin
               if V.Model.Scene_Scroll > Max_Top then
                  V.Model.Scene_Scroll := Max_Top;
               end if;
               if V.Model.Scene_Total = 0 then
                  W.Label (C, (Inner.x, Inner.y + 4, Inner.w, 22), Colors,
                           "No saved multi-monitor scenes yet. Arrange displays above and click Apply to save one.",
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
      use type W.Spinner_Step;
      Ptr_Box : constant CuBit.UI.Rect := (Area.x, Area.y, Area.w, 174);
      Kbd_Box : constant CuBit.UI.Rect :=
        (Area.x, Area.y + 184, Area.w, (if Area.h > 188 then Area.h - 184 else 0));
      Inner   : CuBit.UI.Rect;
      Res     : CuBit.UI.Widget_Result;
      Step    : W.Spinner_Step;
      Y       : Natural;
      Lbl_W   : constant Natural := 172;
      Val_Off : constant Natural := 180;
   begin
      Draw_Section_Card (C, Ptr_Box, Colors, "Pointer & Touchpad", Inner, Padding => 12);
      if Inner.w > 280 and then Inner.h >= 120 then
         Y := Inner.y;
         W.Label (C, (Inner.x, Y + 3, Lbl_W, 20), Colors, "Mouse sensitivity");
         W.Spinner
           (C, UI_St, Map, ID_MOUSE_SPIN, (Inner.x + Val_Off, Y, 136, 26), Damage, Colors,
            Img (V.Model.Pending_Input.Mouse_Sensitivity) & "%", Step,
            canDown => V.Model.Pending_Input.Mouse_Sensitivity >= M.Sensitivity_Min + M.Sensitivity_Step,
            canUp   => V.Model.Pending_Input.Mouse_Sensitivity <= M.Sensitivity_Max - M.Sensitivity_Step);
         if Step = W.Step_Down then
            V.Model.Pending_Input.Mouse_Sensitivity :=
              V.Model.Pending_Input.Mouse_Sensitivity - M.Sensitivity_Step;
         elsif Step = W.Step_Up then
            V.Model.Pending_Input.Mouse_Sensitivity :=
              V.Model.Pending_Input.Mouse_Sensitivity + M.Sensitivity_Step;
         end if;

         Y := Y + 32;
         W.Label (C, (Inner.x, Y + 3, Lbl_W, 20), Colors, "Touchpad sensitivity");
         W.Spinner
           (C, UI_St, Map, ID_PAD_SPIN, (Inner.x + Val_Off, Y, 136, 26), Damage, Colors,
            Img (V.Model.Pending_Input.Touchpad_Sensitivity) & "%", Step,
            canDown => V.Model.Pending_Input.Touchpad_Sensitivity >= M.Sensitivity_Min + M.Sensitivity_Step,
            canUp   => V.Model.Pending_Input.Touchpad_Sensitivity <= M.Sensitivity_Max - M.Sensitivity_Step);
         if Step = W.Step_Down then
            V.Model.Pending_Input.Touchpad_Sensitivity :=
              V.Model.Pending_Input.Touchpad_Sensitivity - M.Sensitivity_Step;
         elsif Step = W.Step_Up then
            V.Model.Pending_Input.Touchpad_Sensitivity :=
              V.Model.Pending_Input.Touchpad_Sensitivity + M.Sensitivity_Step;
         end if;

         Y := Y + 36;
         W.Label (C, (Inner.x, Y + 2, Lbl_W, 20), Colors, "Scroll direction");
         W.Checkbox (C, UI_St, Map, ID_CHK_INVERT,
                     (Inner.x + Val_Off, Y, Natural'Max (120, Inner.w - Val_Off), 22), Damage, Colors,
                     V.Model.Pending_Input.Invert_Scroll, Res,
                     Label => "Natural (inverted) scroll direction");

         Y := Y + 28;
         W.Label (C, (Inner.x, Y + 2, Lbl_W, 20), Colors, "Touchpad gestures");
         W.Checkbox (C, UI_St, Map, ID_CHK_TWOFINGER,
                     (Inner.x + Val_Off, Y, Natural'Max (120, Inner.w - Val_Off), 22), Damage, Colors,
                     V.Model.Pending_Input.Two_Finger_Scroll, Res,
                     Label => "Two-finger touchpad scrolling");
      end if;

      if Kbd_Box.h >= 120 then
         Draw_Section_Card (C, Kbd_Box, Colors, "Keyboard Auto-Repeat", Inner, Padding => 12);
         if Inner.w > 280 and then Inner.h >= 90 then
            Y := Inner.y;
            W.Label (C, (Inner.x, Y + 2, Lbl_W, 20), Colors, "Auto-repeat");
            W.Checkbox (C, UI_St, Map, ID_CHK_REPEAT,
                        (Inner.x + Val_Off, Y, Natural'Max (120, Inner.w - Val_Off), 22), Damage, Colors,
                        V.Model.Pending_Input.Key_Repeat_Enabled, Res,
                        Label => "Repeat keys while held down");

            Y := Y + 32;
            W.Label (C, (Inner.x, Y + 3, Lbl_W, 20), Colors, "Repeat delay");
            W.Spinner
              (C, UI_St, Map, ID_DELAY_SPIN, (Inner.x + Val_Off, Y, 136, 26), Damage, Colors,
               Img (V.Model.Pending_Input.Key_Repeat_Delay_Ms) & " ms", Step,
               canDown => V.Model.Pending_Input.Key_Repeat_Delay_Ms >= M.Repeat_Delay_Min + M.Repeat_Delay_Step,
               canUp   => V.Model.Pending_Input.Key_Repeat_Delay_Ms <= M.Repeat_Delay_Max - M.Repeat_Delay_Step,
               enabled => V.Model.Pending_Input.Key_Repeat_Enabled);
            if Step = W.Step_Down then
               V.Model.Pending_Input.Key_Repeat_Delay_Ms :=
                 V.Model.Pending_Input.Key_Repeat_Delay_Ms - M.Repeat_Delay_Step;
            elsif Step = W.Step_Up then
               V.Model.Pending_Input.Key_Repeat_Delay_Ms :=
                 V.Model.Pending_Input.Key_Repeat_Delay_Ms + M.Repeat_Delay_Step;
            end if;

            Y := Y + 32;
            W.Label (C, (Inner.x, Y + 3, Lbl_W, 20), Colors, "Repeat rate");
            W.Spinner
              (C, UI_St, Map, ID_RATE_SPIN, (Inner.x + Val_Off, Y, 136, 26), Damage, Colors,
               Img (V.Model.Pending_Input.Key_Repeat_Rate_Hz) & " Hz", Step,
               canDown => V.Model.Pending_Input.Key_Repeat_Rate_Hz >= M.Repeat_Rate_Min + M.Repeat_Rate_Step,
               canUp   => V.Model.Pending_Input.Key_Repeat_Rate_Hz <= M.Repeat_Rate_Max - M.Repeat_Rate_Step,
               enabled => V.Model.Pending_Input.Key_Repeat_Enabled);
            if Step = W.Step_Down then
               V.Model.Pending_Input.Key_Repeat_Rate_Hz :=
                 V.Model.Pending_Input.Key_Repeat_Rate_Hz - M.Repeat_Rate_Step;
            elsif Step = W.Step_Up then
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
      Draw_Section_Card (C, Loc_Box, Colors, "Current Location (Weather & Travel Time Zone)", Inner, Padding => 10);
      if Inner.w > 260 and then Inner.h >= 78 then
         declare
            Field_W : constant Natural :=
              Natural (Integer'Min (220, Integer'Max (100, Integer (Inner.w) - 310)));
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
         Draw_Section_Card
           (C, TZ_Box, Colors,
            "Time Zone (Selected: " & Time_Zones.Name (V.Model.Pending_Zone) & ")",
            Inner, Padding => 10);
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
                  Vis_Rows := Positive (Integer'Max (1, List_H / Row_H));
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
         Draw_Section_Card (C, Lcl_Box, Colors, "Home Locale (Holidays & Units) & Keyboard", Inner, Padding => 10);
         if Inner.w > 280 and then Inner.h >= 54 then
            declare
               use type W.Spinner_Step;
               Step : W.Spinner_Step;
               Spin_W : constant Natural := Natural'Min (260, Inner.w - 140);
            begin
               W.Label (C, (Inner.x, Inner.y + 3, 132, 20), Colors, "Home locale");
               W.Spinner
                 (C, UI_St, Map, ID_LOCALE_SPIN, (Inner.x + 136, Inner.y, Spin_W, 24), Damage, Colors,
                  CuBit.Locale.Tag (V.Model.Pending_Locale) & " - "
                  & CuBit.Locale.Display_Name (V.Model.Pending_Locale), Step);
               if Step = W.Step_Down then
                  if V.Model.Pending_Locale = CuBit.Locale.Locale_ID'First then
                     V.Model.Pending_Locale := CuBit.Locale.Locale_ID'Last;
                  else
                     V.Model.Pending_Locale := CuBit.Locale.Locale_ID'Pred (V.Model.Pending_Locale);
                  end if;
               elsif Step = W.Step_Up then
                  if V.Model.Pending_Locale = CuBit.Locale.Locale_ID'Last then
                     V.Model.Pending_Locale := CuBit.Locale.Locale_ID'First;
                  else
                     V.Model.Pending_Locale := CuBit.Locale.Locale_ID'Succ (V.Model.Pending_Locale);
                  end if;
               end if;

               W.Label (C, (Inner.x, Inner.y + 31, 132, 20), Colors, "Keyboard layout");
               W.Spinner
                 (C, UI_St, Map, ID_KB_SPIN, (Inner.x + 136, Inner.y + 28, Spin_W, 24), Damage, Colors,
                  CuBit.Locale.Keyboard_Tag (V.Model.Pending_Keyboard), Step);
               if Step = W.Step_Down then
                  if V.Model.Pending_Keyboard = CuBit.Locale.Keyboard_Layout'First then
                     V.Model.Pending_Keyboard := CuBit.Locale.Keyboard_Layout'Last;
                  else
                     V.Model.Pending_Keyboard := CuBit.Locale.Keyboard_Layout'Pred (V.Model.Pending_Keyboard);
                  end if;
               elsif Step = W.Step_Up then
                  if V.Model.Pending_Keyboard = CuBit.Locale.Keyboard_Layout'Last then
                     V.Model.Pending_Keyboard := CuBit.Locale.Keyboard_Layout'First;
                  else
                     V.Model.Pending_Keyboard := CuBit.Locale.Keyboard_Layout'Succ (V.Model.Pending_Keyboard);
                  end if;
               end if;
            end;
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
      package SP renames CuBit.Screen_Power;
      use type W.Spinner_Step, SP.Timeout_Seconds;
      Lbl_W    : constant Natural := 168;
      Val_Off  : constant Natural := 176;
      Prof_Box : constant CuBit.UI.Rect := (Area.x, Area.y, Area.w, 94);
      Disp_Y   : constant Natural := Area.y + 104;
      Disp_H   : constant Natural := (if V.Show_KVM_Help then 244 else 210);
      Disp_Box : constant CuBit.UI.Rect :=
        (Area.x, Disp_Y, Area.w, (if Area.y + Area.h > Disp_Y then Natural'Min (Disp_H, Area.y + Area.h - Disp_Y) else 0));
      Info_Y   : constant Natural := Disp_Y + Disp_Box.h + 10;
      Info_Box : constant CuBit.UI.Rect :=
        (Area.x, Info_Y, Area.w, (if Area.y + Area.h > Info_Y then Area.y + Area.h - Info_Y else 0));
      Inner    : CuBit.UI.Rect;
      P_Ix     : Natural := M.Power_Profile'Pos (V.Model.Pending_Profile);
      S_Ix     : Natural := SP.Screensaver_Kind'Pos (V.Model.Pending_Screen_Power.Saver);
      Res      : CuBit.UI.Widget_Result;
      Step     : W.Spinner_Step;

      function Radio_W (Text : String) return Natural is
        (26 + CuBit.UI.UI_Text_Width (Text) + 12);
   begin
      --  1. CPU Performance Profile (3D beveled radio buttons)
      Draw_Section_Card (C, Prof_Box, Colors, "CPU Performance Profile", Inner, Padding => 12);
      if Inner.w > 280 and then Inner.h >= 50 then
         W.Label (C, (Inner.x, Inner.y + 2, Lbl_W, 20), Colors, "Performance mode");
         declare
            RX : Natural := Inner.x + Val_Off;
            RW : Natural;
         begin
            for Prof in M.Power_Profile loop
               declare
                  Idx : constant Natural := M.Power_Profile'Pos (Prof);
                  Lbl : constant String := M.Profile_Label (Prof);
               begin
                  RW := Radio_W (Lbl);
                  exit when RX + RW > Inner.x + Inner.w + 4;
                  W.Radio_Button
                    (C, UI_St, Map,
                     CuBit.UI.Controls.Control_ID (Natural (ID_POWER_PROF_FIRST) + Idx),
                     (RX, Inner.y, RW, 22), Damage, Colors, Lbl,
                     SelectedValue => Idx, Value => P_Ix, Result => Res);
                  RX := RX + RW + 8;
               end;
            end loop;
            V.Model.Pending_Profile := M.Power_Profile'Val (P_Ix);
         end;
         W.Label (C, (Inner.x, Inner.y + 30, Lbl_W, 20), Colors, "Active profile", Muted => True);
         W.Label (C, (Inner.x + Val_Off, Inner.y + 30, Inner.w - Val_Off, 20), Colors,
                  M.Profile_Label (V.Model.Applied_Profile));
      end if;

      --  2. Screen Saver & Display Power (aligned linear Option -> Value rows)
      if Disp_Box.h >= 160 then
         Draw_Section_Card (C, Disp_Box, Colors, "Screen Saver & Display Power", Inner, Padding => 12);
         if Inner.w > 300 and then Inner.h >= 140 then
            declare
               Val_X   : constant Natural := Inner.x + Val_Off;
               Val_W   : constant Natural := (if Inner.w > Val_Off then Inner.w - Val_Off else 0);
               Y       : Natural := Inner.y;
               Help_W  : constant Natural := W.Button_Width (if V.Show_KVM_Help then "Hide help" else "What is this?");
               Prev_W  : constant Natural := W.Button_Width ("Preview Screensaver");
               Blk_W   : constant Natural := W.Button_Width ("Blank Screen");
               Ret_W   : constant Natural := W.Button_Width ("Reconnect Displays");

               function Saver_Label (K : SP.Screensaver_Kind) return String is
                 (case K is
                    when SP.Saver_Off       => "Off",
                    when SP.Saver_Blank     => "Blank",
                    when SP.Saver_Clock     => "Clock",
                    when SP.Saver_Starfield => "Starfield",
                    when SP.Saver_Emblem    => "Emblem");
            begin
               --  Option 1: Screensaver style (3D beveled radio buttons)
               W.Label (C, (Inner.x, Y + 2, Lbl_W, 20), Colors, "Screensaver");
               declare
                  RX : Natural := Val_X;
                  RW : Natural;
               begin
                  for Kind in SP.Screensaver_Kind loop
                     declare
                        Idx : constant Natural := SP.Screensaver_Kind'Pos (Kind);
                        Lbl : constant String := Saver_Label (Kind);
                     begin
                        RW := Radio_W (Lbl);
                        exit when RX + RW > Inner.x + Inner.w + 4;
                        W.Radio_Button
                          (C, UI_St, Map,
                           CuBit.UI.Controls.Control_ID (Natural (ID_SAVER_KIND_FIRST) + Idx),
                           (RX, Y, RW, 22), Damage, Colors, Lbl,
                           SelectedValue => Idx, Value => S_Ix, Result => Res);
                        RX := RX + RW + 6;
                     end;
                  end loop;
                  V.Model.Pending_Screen_Power.Saver := SP.Screensaver_Kind'Val (S_Ix);
               end;

               --  Option 2: Start screensaver after (3D Spinner)
               Y := Y + 32;
               W.Label (C, (Inner.x, Y + 3, Lbl_W, 20), Colors, "Start screensaver after");
               W.Spinner
                 (C, UI_St, Map, ID_SAVER_DELAY_SPIN,
                  (Val_X, Y, 148, 26), Damage, Colors,
                  M.Timeout_Label (V.Model.Pending_Screen_Power.Saver_Delay), Step,
                  canDown => V.Model.Pending_Screen_Power.Saver_Delay > 0,
                  canUp   => V.Model.Pending_Screen_Power.Saver_Delay < 3600);
               if Step = W.Step_Down then
                  V.Model.Pending_Screen_Power.Saver_Delay :=
                    M.Step_Timeout (V.Model.Pending_Screen_Power.Saver_Delay, Forward => False);
               elsif Step = W.Step_Up then
                  V.Model.Pending_Screen_Power.Saver_Delay :=
                    M.Step_Timeout (V.Model.Pending_Screen_Power.Saver_Delay, Forward => True);
               end if;

               --  Option 3: Turn off display after (3D Spinner)
               Y := Y + 32;
               W.Label (C, (Inner.x, Y + 3, Lbl_W, 20), Colors, "Turn off display after");
               W.Spinner
                 (C, UI_St, Map, ID_BLANK_DELAY_SPIN,
                  (Val_X, Y, 148, 26), Damage, Colors,
                  M.Timeout_Label (V.Model.Pending_Screen_Power.Blank_Delay), Step,
                  canDown => V.Model.Pending_Screen_Power.Blank_Delay > 0,
                  canUp   => V.Model.Pending_Screen_Power.Blank_Delay < 3600);
               if Step = W.Step_Down then
                  V.Model.Pending_Screen_Power.Blank_Delay :=
                    M.Step_Timeout (V.Model.Pending_Screen_Power.Blank_Delay, Forward => False);
               elsif Step = W.Step_Up then
                  V.Model.Pending_Screen_Power.Blank_Delay :=
                    M.Step_Timeout (V.Model.Pending_Screen_Power.Blank_Delay, Forward => True);
               end if;

               --  Option 4: KVM Retraining + [What is this?] disclosure
               Y := Y + 32;
               W.Label (C, (Inner.x, Y + 2, Lbl_W, 20), Colors, "KVM Retraining");
               W.Checkbox
                 (C, UI_St, Map, ID_CHK_KVM_RETRAIN,
                  (Val_X, Y, 118, 22), Damage, Colors,
                  V.Model.Pending_Screen_Power.Retrain_On_KVM_Wake, Res,
                  Label => "Enabled");
               if Val_W >= 126 + Help_W then
                  W.Button
                    (C, UI_St, Map, ID_BTN_KVM_HELP,
                     (Val_X + 126, Y - 1, Help_W, 24), Damage, Colors,
                     (if V.Show_KVM_Help then "Hide help" else "What is this?"), Res);
                  if Res.activated then
                     V.Show_KVM_Help := not V.Show_KVM_Help;
                  end if;
               end if;

               if V.Show_KVM_Help then
                  Y := Y + 28;
                  declare
                     Help_R : constant CuBit.UI.Rect := (Val_X, Y, Val_W, 26);
                  begin
                     CuBit.UI.Fill_Rect (C, Help_R, Colors.panel);
                     CuBit.UI.Stroke_Rect (C, Help_R, Card_Edge_Color (Colors), Card_Edge_Color (Colors));
                     W.Label
                       (C, (Help_R.x + 8, Help_R.y + 3, Natural (Integer'Max (40, Integer (Help_R.w) - 16)), 20), Colors,
                        "May be necessary if a screen does not wake from sleep when behind a KVM switch.",
                        Muted => True);
                  end;
                  Y := Y + 34;
               else
                  Y := Y + 30;
               end if;

               --  Divider + aligned action buttons
               if Y + 30 <= Inner.y + Inner.h then
                  CuBit.UI.Fill_Rect (C, (Inner.x, Y, Inner.w, 1), Card_Edge_Color (Colors));
                  Y := Y + 8;
                  W.Label (C, (Inner.x, Y + 3, Lbl_W, 20), Colors, "Display actions", Muted => True);
                  W.Button (C, UI_St, Map, ID_BTN_SAVER_PREVIEW,
                            (Val_X, Y, Prev_W, 26), Damage, Colors,
                            "Preview Screensaver", Res);
                  if Res.activated then
                     Action := Action_Preview_Screensaver;
                  end if;
                  if Val_X + Prev_W + 8 + Blk_W <= Inner.x + Inner.w then
                     W.Button (C, UI_St, Map, ID_BTN_BLANK_NOW,
                               (Val_X + Prev_W + 8, Y, Blk_W, 26), Damage, Colors,
                               "Blank Screen", Res);
                     if Res.activated then
                        Action := Action_Blank_Now;
                     end if;
                  end if;
                  if Val_X + Prev_W + 8 + Blk_W + 8 + Ret_W <= Inner.x + Inner.w then
                     W.Button (C, UI_St, Map, ID_BTN_RETRAIN_DISP,
                               (Val_X + Prev_W + 8 + Blk_W + 8, Y, Ret_W, 26),
                               Damage, Colors, "Reconnect Displays", Res);
                     if Res.activated then
                        Action := Action_Retrain_Displays;
                     end if;
                  end if;
               end if;
            end;
         end if;
      end if;

      --  3. Processor & Power Telemetry (aligned Option -> Value rows)
      if Info_Box.h >= 90 then
         Draw_Section_Card (C, Info_Box, Colors, "Processor & Power Telemetry", Inner, Padding => 12);
         if Inner.w > 260 and then Inner.h >= 54 then
            declare
               Val_X : constant Natural := Inner.x + Val_Off;
               Val_W : constant Natural := (if Inner.w > Val_Off then Inner.w - Val_Off else 0);
               Ref_W : constant Natural := W.Button_Width (if V.Model.Power_Busy then "Refreshing..." else "Refresh");
            begin
               if V.Model.Power_Info.Available then
                  W.Label (C, (Inner.x, Inner.y, Lbl_W, 20), Colors, "Online CPUs", Muted => True);
                  W.Label (C, (Val_X, Inner.y, Val_W, 20), Colors, Img (V.Model.Power_Info.Online_CPUs));
                  W.Label (C, (Inner.x, Inner.y + 22, Lbl_W, 20), Colors, "CPU frequency", Muted => True);
                  W.Label (C, (Val_X, Inner.y + 22, Val_W, 20), Colors,
                           Img (V.Model.Power_Info.Effective_MHz) & " MHz (base "
                           & Img (V.Model.Power_Info.Base_MHz) & ", max "
                           & Img (V.Model.Power_Info.Max_MHz) & " MHz)");
                  if Inner.h >= 64 then
                     W.Label (C, (Inner.x, Inner.y + 44, Lbl_W, 20), Colors, "Hardware P-States", Muted => True);
                     W.Label (C, (Val_X, Inner.y + 44, Val_W, 20), Colors,
                              (if V.Model.Power_Info.HWP_Active then "Active" else "Inactive")
                              & " / "
                              & (if V.Model.Power_Info.Turbo_Enabled then "Turbo On" else "Turbo Off"));
                  end if;
                  if V.Model.Power_Info.Source_Summary.Len > 0 and then Inner.h >= 86 then
                     W.Label (C, (Inner.x, Inner.y + 66, Lbl_W, 20), Colors, "Power source", Muted => True);
                     W.Label (C, (Val_X, Inner.y + 66, Val_W, 20), Colors,
                              M.Line_Text (V.Model.Power_Info.Source_Summary));
                  end if;
               else
                  W.Label (C, (Inner.x, Inner.y, Inner.w, 20), Colors,
                           "power.svc telemetry unavailable on this platform.", Muted => True);
               end if;

               if Inner.h >= 94 then
                  declare
                     Ref_Y : constant Natural := Inner.y + Inner.h - 26;
                  begin
                     if V.Model.Power_Busy then
                        W.Disabled_Button (C, (Val_X, Ref_Y, Ref_W, 26), Colors, "Refreshing...");
                     else
                        W.Button (C, UI_St, Map, ID_POWER_REFRESH, (Val_X, Ref_Y, Ref_W, 26),
                                  Damage, Colors, "Refresh", Res);
                        if Res.activated then
                           V.Model.Power_Busy := True;
                           Action := Action_Refresh_Power;
                        end if;
                     end if;
                  end;
               end if;
            end;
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
      Draw_Section_Card (C, Sec_Box, Colors, "Security & Isolation", Inner, Padding => 10);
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
         Draw_Section_Card (C, Snap_Box, Colors, "System Snapshots (snapshots.svc)", Inner, Padding => 10);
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
                     Vis_Rows := Positive (Integer'Max (1, List_H / Row_H));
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
      Draw_Section_Card (C, Pool_Box, Colors, "On-Demand Component Pool & Telemetry", Inner, Padding => 10);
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
         Draw_Section_Card (C, List_Box, Colors, "Installed CCL Interface Providers", Inner, Padding => 8);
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
                  Vis_Rows : constant Positive := Positive (Integer'Max (1, Inner.h / Row_H));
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
         Draw_Section_Card
           (C, Det_Box, Colors, "Selected Provider & Transitive Authority Policy", Inner, Padding => 10);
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
      Side_W    : constant Positive := 188;
      Body_H    : constant Natural := (if Full.h > Status_H then Full.h - Status_H else 0);
      Side_R    : constant CuBit.UI.Rect := (Full.x, Full.y, Natural'Min (Side_W, Full.w), Body_H);
      Main_X    : constant Natural := Side_R.x + Side_R.w;
      Main_W    : constant Natural := (if Full.w > Side_R.w then Full.w - Side_R.w else 0);
      Header_H  : constant Positive := 38;
      Work_H    : constant Natural :=
        (if Body_H > Header_H + Footer_H + 20 then Body_H - Header_H - Footer_H - 20 else 0);
      Work_R    : constant CuBit.UI.Rect :=
        (Main_X + 16, Full.y + Header_H + 10, (if Main_W > 32 then Main_W - 32 else 0), Work_H);
      Footer_R  : constant CuBit.UI.Rect :=
        (Main_X + 16, Full.y + Body_H - Footer_H, (if Main_W > 32 then Main_W - 32 else 0), Footer_H);
      Status_R  : constant CuBit.UI.Rect := (Full.x, Full.y + Body_H, Full.w, Status_H);
      Edge_Col  : constant CuBit.UI.Color := Card_Edge_Color (Colors);
      Res       : CuBit.UI.Widget_Result;
      Dirty     : constant Boolean := M.Page_Dirty (V.Model, V.Model.Active_Page);
      Hints     : SL.Line;
   begin
      Action := Action_None;
      --  Alloy face main canvas + recessed sidebar rail + full-height vertical seam
      CuBit.UI.Fill_Rect (C, Full, Colors.face);
      CuBit.UI.Fill_Rect (C, Side_R, Colors.panel);
      if Side_R.w > 0 and then Body_H > 0 then
         CuBit.UI.Fill_Rect (C, (Side_R.x + Side_R.w - 1, Side_R.y, 1, Body_H), Seam_Color (Colors));
      end if;

      --  1. Flush Vertical Notebook Sidebar (matching Desktop_Settings)
      if Side_R.w > 48 and then Side_R.h > 48 then
         CuBit.UI.Draw_Emphasis_Text_Transparent
           (CuBit.UI.With_Clip (C, (Side_R.x + 12, Side_R.y + 8, Side_R.w - 20, 24)),
            Side_R.x + 12, Side_R.y + 11, "Settings", Colors.text);
         CuBit.UI.Fill_Rect
           (C, (Side_R.x + 8, Side_R.y + 34, Side_R.w - 14, 1), Edge_Col);

         declare
            Cur_Tab : Natural := M.Page_Kind'Pos (V.Model.Active_Page);
         begin
            for P in M.Page_Kind loop
               declare
                  Idx       : constant Natural := M.Page_Kind'Pos (P);
                  --  Flush right edge touches Main_X so active tab opens directly into Colors.face
                  Tab_R     : constant CuBit.UI.Rect :=
                    (Side_R.x + 8, Side_R.y + 42 + Idx * 30, Side_R.w - 8, 28);
                  Label_Txt : constant String :=
                    M.Page_Title (P) & (if M.Page_Dirty (V.Model, P) then " *" else "");
               begin
                  W.Tab
                    (C, UI_St, Map,
                     CuBit.UI.Controls.Control_ID (Natural (ID_SIDEBAR_FIRST) + Idx),
                     Tab_R, Damage, Colors,
                     Label         => Label_Txt,
                     TabIndex      => Idx,
                     SelectedIndex => Cur_Tab,
                     Result        => Res,
                     Orientation   => CuBit.UI.Vertical);
                  if Res.activated then
                     V.Model.Active_Page := P;
                     V.Text_Focus := Focus_None;
                     V.Dragging_Display := False;
                     if P = M.Page_Interfaces then
                        Action := Action_Refresh_Interfaces;
                     elsif P = M.Page_Display then
                        Action := Action_Refresh_Scenes;
                     end if;
                  end if;
               end;
            end loop;
         end;
      end if;

      --  2. Page Header with precision rule & accent bar
      if Main_W > 80 then
         CuBit.UI.Draw_Emphasis_Text_Transparent
           (C, Main_X + 16,
            Center_Y ((Main_X + 16, Full.y + 2, Main_W - 32, Header_H - 4)),
            M.Page_Title (V.Model.Active_Page),
            Colors.text);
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
                 (C, (Main_X + Main_W - Meta_W - 16, Full.y + 10, Meta_W, 20),
                  Colors, Meta_Txt, Dot_Color => Dot_Col, With_Dot => True, Muted => True);
            end if;
         end;
         CuBit.UI.Fill_Rect (C, (Main_X + 16, Full.y + Header_H - 1, Main_W - 32, 1), Edge_Col);
         CuBit.UI.Fill_Rect
           (C, (Main_X + 16, Full.y + Header_H - 2, Natural'Min (32, Main_W - 32), 2), Colors.accent);
      end if;

      --  3. Active Page Content
      if Work_R.w > 80 and then Work_R.h > 80 then
         case V.Model.Active_Page is
            when M.Page_Appearance =>
               Render_Appearance (V, C, UI_St, Map, Work_R, Damage, Colors);
            when M.Page_Display =>
               Render_Display (V, C, UI_St, Map, Full, Work_R, Damage, Colors, Action);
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
            Footer_Dirty : constant Boolean := M.Page_Dirty (V.Model, V.Model.Active_Page);
            Apply_W  : constant Natural := W.Button_Width ("Apply", Hint => CHORD_APPLY);
            Revert_W : constant Natural := W.Button_Width ("Revert");
            Apply_X  : constant Natural := Footer_R.x + Footer_R.w - Apply_W;
            Revert_X : constant Natural := Apply_X - Revert_W - UM.Space_S;
            Btn_Y    : constant Natural := Footer_R.y + 6;
         begin
            CuBit.UI.Fill_Rect (C, (Footer_R.x, Footer_R.y, Footer_R.w, 1), Edge_Col);
            if Footer_Dirty then
               W.Button (C, UI_St, Map, ID_BTN_REVERT, (Revert_X, Btn_Y, Revert_W, 26),
                         Damage, Colors, "Revert", Res);
               if Res.activated then
                  V.Dragging_Display := False;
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
               V.Dragging_Display := False;
               if V.Model.Active_Page = M.Page_Interfaces then
                  Action := Action_Refresh_Interfaces;
               elsif V.Model.Active_Page = M.Page_Display then
                  Action := Action_Refresh_Scenes;
               end if;
               Handled := True;
               return;
            end;
         end if;
      end if;

      if Key = K.Escape and then V.Dragging_Display then
         V.Model.Pending_Layout := V.Drag_Original;
         V.Dragging_Display := False;
         Handled := True;
         return;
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
