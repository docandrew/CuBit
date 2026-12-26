------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Machined Alloy reference implementation of CuBit System Settings built on
--  CuBit.UI.Boxes + CuBit.UI.Boxes.Render (Precision Forms, Flow_Row wrapping,
--  Scroll_Box page bodies, CuBit Isometric CVIF artwork, Context_Help bubbles,
--  and instant-apply across ordinary preferences).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with System.Storage_Elements; use System.Storage_Elements;
with Client_Canvas_Geometry;
with CuBit.Appearance;
with CVIF.Codec;
with CuBit.Display_Geometry;
with CuBit.Guest_Clipboard_Protocol;
with CuBit.Procedural_Wallpapers;
with CuBit.Screen_Power;
with Desktop_Config_Notify;
with CuBit.Locale;
with CuBit.Location;
with CuBit.UI.Accessibility;
with CuBit.UI.Boxes.Render;
with CuBit.UI.Icon_Badges;
with CuBit.UI.Keycaps;
with CuBit.UI.Status_Lines;
with CuBit.UI.Symbols;
with CuBit.UI.Widgets;
with CuBit.UI.Window_Chrome;
with CuBit.UI_Metrics;
with Time_Zones;

package body Settings_View is
   package M  renames Settings_Model;
   package B  renames CuBit.UI.Boxes;
   package BR renames CuBit.UI.Boxes.Render;
   package W  renames CuBit.UI.Widgets;
   package SL renames CuBit.UI.Status_Lines;
   package K  renames CuBit.Keys;
   package UM renames CuBit.UI_Metrics;
   package A  renames CuBit.Appearance;
   package CW renames CuBit.UI.Color_Wheel;
   package I  renames CuBit.UI.Icons;
   package IB renames CuBit.UI.Icon_Badges;
   package TT renames CuBit.UI.Tooltips;
   package MD renames CuBit.UI.Message_Dialogs;
   package Tables renames CuBit.UI.Tables;
   package A11y renames CuBit.UI.Accessibility;
   package Codec renames CVIF.Codec;
   use type K.Key, M.Page_Kind,
            A.Color_Scheme, A.Backdrop_Kind, A.Solid_Color, A.Gradient_Direction,
            CW.Picker_Part,
            CuBit.Locale.Locale_ID, CuBit.Locale.Keyboard_Layout,
            Codec.Decode_Status, MD.Answer, W.Spinner_Step;

   --  Strictly disjoint Control_ID ranges.
   ID_SIDEBAR_FIRST     : constant CuBit.UI.Controls.Control_ID := 10;  -- 10..17
   ID_BTN_APPLY         : constant CuBit.UI.Controls.Control_ID := 20;
   ID_BTN_REVERT        : constant CuBit.UI.Controls.Control_ID := 21;
   ID_PAGE_SCROLL       : constant CuBit.UI.Controls.Control_ID := 22;

   --  Appearance controls
   ID_SCHEME_FIRST      : constant CuBit.UI.Controls.Control_ID := 30;  -- 30..31
   ID_BG_TYPE_FIRST     : constant CuBit.UI.Controls.Control_ID := 32;  -- 32..34
   ID_GRAD_DIR_FIRST    : constant CuBit.UI.Controls.Control_ID := 35;  -- 35..37
   ID_APPEARANCE_PREV   : constant CuBit.UI.Controls.Control_ID := 38;
   ID_WP_GALLERY        : constant CuBit.UI.Controls.Control_ID := 39;
   ID_PLACEMENT_FIRST   : constant CuBit.UI.Controls.Control_ID := 40;  -- 40..42
   ID_GRAD_STOP_1       : constant CuBit.UI.Controls.Control_ID := 43;
   ID_GRAD_STOP_2       : constant CuBit.UI.Controls.Control_ID := 44;
   ID_WP_SCROLL         : constant CuBit.UI.Controls.Control_ID := 45;
   ID_GRAD_SWAP         : constant CuBit.UI.Controls.Control_ID := 46;
   ID_GRAD_BAR          : constant CuBit.UI.Controls.Control_ID := 47;
   ID_COLOR_WHEEL       : constant CuBit.UI.Controls.Control_ID := 48;
   ID_WP_ITEM_FIRST     : constant CuBit.UI.Controls.Control_ID := 50;  -- 50..69

   Backdrop_Presets : constant CW.Preset_Array :=
     [1 => 16#545D63#,   --  Alloy Slate
      2 => 16#204058#,   --  Deep Ocean
      3 => 16#0F1C2E#,   --  Midnight Navy
      4 => 16#1B4332#,   --  Pine Slate
      5 => 16#3B2F5C#,   --  Dusk Indigo
      6 => 16#5C2C35#];  --  Warm Burgundy

   --  Display Arrangement & Scale controls (Spinner reserves baseID and baseID + 1)
   ID_SCALE_SPIN        : constant CuBit.UI.Controls.Control_ID := 80;  -- 80..81
   ID_ARRANGEMENT_STAGE : constant CuBit.UI.Controls.Control_ID := 82;
   ID_DISP_MODE_EXTEND  : constant CuBit.UI.Controls.Control_ID := 83;
   ID_DISP_MODE_MIRROR  : constant CuBit.UI.Controls.Control_ID := 84;
   ID_DISP_MAKE_PRIM    : constant CuBit.UI.Controls.Control_ID := 85;  -- 85..88
   ID_SCENE_LIST_BLOCK  : constant CuBit.UI.Controls.Control_ID := 90;

   --  Input controls (Spinners reserve baseID and baseID + 1)
   ID_MOUSE_SPIN        : constant CuBit.UI.Controls.Control_ID := 100; -- 100..101
   ID_PAD_SPIN          : constant CuBit.UI.Controls.Control_ID := 102; -- 102..103
   ID_CHK_INVERT        : constant CuBit.UI.Controls.Control_ID := 104;
   ID_CHK_TWOFINGER     : constant CuBit.UI.Controls.Control_ID := 105;
   ID_CHK_REPEAT        : constant CuBit.UI.Controls.Control_ID := 106;
   ID_DELAY_SPIN        : constant CuBit.UI.Controls.Control_ID := 107; -- 107..108
   ID_RATE_SPIN         : constant CuBit.UI.Controls.Control_ID := 109; -- 109..110

   --  Region & Time controls (Spinners reserve baseID and baseID + 1)
   ID_LOC_FIELD         : constant CuBit.UI.Controls.Control_ID := 130;
   ID_LOC_SET           : constant CuBit.UI.Controls.Control_ID := 131;
   ID_LOC_GEOIP         : constant CuBit.UI.Controls.Control_ID := 132;
   ID_CHK_AUTOTZ        : constant CuBit.UI.Controls.Control_ID := 133;
   ID_ZONE_FILTER       : constant CuBit.UI.Controls.Control_ID := 134;
   ID_ZONE_CLEAR        : constant CuBit.UI.Controls.Control_ID := 135;
   ID_ZONE_SCROLL       : constant CuBit.UI.Controls.Control_ID := 136;
   ID_LOCALE_SPIN       : constant CuBit.UI.Controls.Control_ID := 137; -- 137..138
   ID_KB_SPIN           : constant CuBit.UI.Controls.Control_ID := 139; -- 139..140
   ID_ZONE_LIST_BLOCK   : constant CuBit.UI.Controls.Control_ID := 141;
   ID_ZONE_ITEM_FIRST   : constant CuBit.UI.Controls.Control_ID := 150; -- 150..189

   --  Power controls (Spinners reserve baseID and baseID + 1)
   ID_POWER_PROF_FIRST  : constant CuBit.UI.Controls.Control_ID := 200; -- 200..202
   ID_SAVER_KIND_FIRST  : constant CuBit.UI.Controls.Control_ID := 206; -- 206..210
   ID_SAVER_DELAY_SPIN  : constant CuBit.UI.Controls.Control_ID := 211; -- 211..212
   ID_BLANK_DELAY_SPIN  : constant CuBit.UI.Controls.Control_ID := 213; -- 213..214
   ID_CHK_KVM_RETRAIN   : constant CuBit.UI.Controls.Control_ID := 215;
   ID_BTN_SAVER_PREVIEW : constant CuBit.UI.Controls.Control_ID := 216;
   ID_BTN_BLANK_NOW     : constant CuBit.UI.Controls.Control_ID := 217;
   ID_BTN_RETRAIN_DISP  : constant CuBit.UI.Controls.Control_ID := 218;

   --  System & Snapshots controls
   ID_SNAP_REFRESH      : constant CuBit.UI.Controls.Control_ID := 220;
   ID_SNAP_RECORD       : constant CuBit.UI.Controls.Control_ID := 221;
   ID_SNAP_GC           : constant CuBit.UI.Controls.Control_ID := 223;
   ID_SNAP_SCROLL       : constant CuBit.UI.Controls.Control_ID := 225;
   ID_SNAP_LIST_BLOCK   : constant CuBit.UI.Controls.Control_ID := 226;
   ID_SNAP_ITEM_FIRST   : constant CuBit.UI.Controls.Control_ID := 230; -- 230..259
   ID_SNAP_STAR_FIRST   : constant CuBit.UI.Controls.Control_ID := 400; -- 400..423

   --  Interfaces & On-Demand Providers controls (COMP-001.4)
   ID_IF_REFRESH        : constant CuBit.UI.Controls.Control_ID := 270;
   ID_IF_RESCAN         : constant CuBit.UI.Controls.Control_ID := 271;
   ID_IF_SET_DEFAULT    : constant CuBit.UI.Controls.Control_ID := 272;
   ID_IF_SCROLL         : constant CuBit.UI.Controls.Control_ID := 273;
   ID_IF_LIST_BLOCK     : constant CuBit.UI.Controls.Control_ID := 274;
   ID_IF_ITEM_FIRST     : constant CuBit.UI.Controls.Control_ID := 280; -- 280..311

   --  Saved Display Scenes controls (desktop.display.scene.*)
   ID_SCENE_REFRESH     : constant CuBit.UI.Controls.Control_ID := 320;
   ID_SCENE_TOGGLE      : constant CuBit.UI.Controls.Control_ID := 321;
   ID_SCENE_FORGET      : constant CuBit.UI.Controls.Control_ID := 322;
   ID_SCENE_SCROLL      : constant CuBit.UI.Controls.Control_ID := 323;
   ID_SCENE_ITEM_FIRST  : constant CuBit.UI.Controls.Control_ID := 330; -- 330..345

   --  Contextual help bubbles (CuBit.UI.Context_Help.Button, 360..368)
   ID_HELP_DISPLAY_SCALE     : constant CuBit.UI.Controls.Control_ID := 360;
   ID_HELP_DISPLAY_SCENES    : constant CuBit.UI.Controls.Control_ID := 361;
   ID_HELP_REGION_GEOIP      : constant CuBit.UI.Controls.Control_ID := 362;
   ID_HELP_KVM_RETRAIN       : constant CuBit.UI.Controls.Control_ID := 363;
   ID_HELP_SNAPSHOTS         : constant CuBit.UI.Controls.Control_ID := 365;
   ID_HELP_INTERFACES_POOL   : constant CuBit.UI.Controls.Control_ID := 366;
   ID_HELP_SERVICE_TECH      : constant CuBit.UI.Controls.Control_ID := 367;
   ID_HELP_DISPLAY_MODES     : constant CuBit.UI.Controls.Control_ID := 368;
   ID_HELP_BLUETOOTH         : constant CuBit.UI.Controls.Control_ID := 369;
   ID_HELP_GUEST_CLIP        : constant CuBit.UI.Controls.Control_ID := 370;

   --  VM Guest Clipboard radio buttons (520..522)
   ID_GUEST_CLIP_FIRST       : constant CuBit.UI.Controls.Control_ID := 520;

   --  Per-output hardware Resolution & Refresh Rate controls (430..463)
   ID_MODE_TARGET_PRIM       : constant CuBit.UI.Controls.Control_ID := 430;
   ID_MODE_TARGET_SEC        : constant CuBit.UI.Controls.Control_ID := 431;
   ID_MODE_LIST_BLOCK        : constant CuBit.UI.Controls.Control_ID := 432;
   ID_MODE_SCROLL            : constant CuBit.UI.Controls.Control_ID := 433;
   ID_MODE_APPLY             : constant CuBit.UI.Controls.Control_ID := 434;
   ID_MODE_REFRESH           : constant CuBit.UI.Controls.Control_ID := 435;
   ID_MODE_KEEP              : constant CuBit.UI.Controls.Control_ID := 436;
   ID_MODE_REVERT            : constant CuBit.UI.Controls.Control_ID := 437;
   ID_MODE_ITEM_FIRST        : constant CuBit.UI.Controls.Control_ID := 440; -- 440..463

   --  Bluetooth controls (480..515; Columns_Header reserves 16 IDs at 500..515)
   ID_BT_POWER          : constant CuBit.UI.Controls.Control_ID := 480;
   ID_BT_SCAN           : constant CuBit.UI.Controls.Control_ID := 481;
   ID_BT_REFRESH        : constant CuBit.UI.Controls.Control_ID := 482;
   ID_BT_PAIR           : constant CuBit.UI.Controls.Control_ID := 483;
   ID_BT_CONNECT        : constant CuBit.UI.Controls.Control_ID := 484;
   ID_BT_FORGET         : constant CuBit.UI.Controls.Control_ID := 485;
   ID_BT_TABLE_BLOCK    : constant CuBit.UI.Controls.Control_ID := 486;
   ID_BT_SCROLL         : constant CuBit.UI.Controls.Control_ID := 487;
   ID_BT_TABLE_SURF     : constant CuBit.UI.Controls.Control_ID := 488;
   ID_BT_SHOW_UNNAMED   : constant CuBit.UI.Controls.Control_ID := 489;
   ID_BT_COLS_BASE      : constant Tables.Column_ID_Base        := 500;

   --  Icon slot indices for Boxes.Render.Render_Extras.Icons
   Slot_Action_Base : constant Natural := 1;   -- 1 .. Action_Icon_Kind'Length
   Slot_Empty_Snap  : constant Natural := 40;
   Slot_Empty_If    : constant Natural := 41;
   Slot_Empty_BT    : constant Natural := 42;

   function Action_Slot (Kind : Action_Icon_Kind) return Natural is
     (Slot_Action_Base + Action_Icon_Kind'Pos (Kind));

   --  Active View_State pointer bound only during Render for Boxes.Render icon lookup.
   type View_Access is access all View_State;
   Current_View : View_Access := null;

   function Lookup_Icon (Slot : Natural) return BR.Icon_Object_Access is
   begin
      if Current_View = null then
         return null;
      end if;
      if Slot >= Slot_Action_Base
        and then Slot < Slot_Action_Base + Action_Icon_Kind'Pos (Action_Icon_Kind'Last) + 1
      then
         declare
            K_Idx : constant Action_Icon_Kind := Action_Icon_Kind'Val (Slot - Slot_Action_Base);
         begin
            return Current_View.Action_Icons (K_Idx)'Unchecked_Access;
         end;
      elsif Slot = Slot_Empty_Snap then
         return Current_View.Empty_Snap_Icon'Unchecked_Access;
      elsif Slot = Slot_Empty_If then
         return Current_View.Empty_If_Icon'Unchecked_Access;
      elsif Slot = Slot_Empty_BT then
         return Current_View.Empty_BT_Icon'Unchecked_Access;
      end if;
      return null;
   end Lookup_Icon;

   CHORD_APPLY : constant K.Chord := K."+" (K.Ctrl, K.S);
   CHORD_CLOSE : constant K.Chord := K."+" (K.Ctrl, K.Q);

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

   function Is_Dark_Theme (Colors : CuBit.UI.Theme) return Boolean is
     ((Unsigned_32 (Colors.panel) / 65_536) mod 256 < 128);

   function Card_Edge_Color (Colors : CuBit.UI.Theme) return CuBit.UI.Color is
     (if Is_Dark_Theme (Colors) then 16#3A4656# else 16#C2CCD8#);

   function Card_Highlight_Color (Colors : CuBit.UI.Theme) return CuBit.UI.Color is
     (if Is_Dark_Theme (Colors) then 16#343F4E# else 16#FFFFFF#);

   function Seam_Color (Colors : CuBit.UI.Theme) return CuBit.UI.Color is
     (if Is_Dark_Theme (Colors) then 16#3D495A# else 16#B5C0CE#);

   procedure Initialize (V : in out View_State) is
      Pack   : Codec.Pack_View;
      Status : Codec.Decode_Status;

      procedure Load_Page_Symbol (P : M.Page_Kind; Name : String) is
         Found : Boolean := False;
         St    : Codec.Decode_Status;
      begin
         if Status = Codec.OK then
            I.Load_From_Pack_Name
              (V.Page_Icons (P), CuBit.UI.Symbols.Bytes, Pack, Name, Found, St);
            if not (Found and then St = Codec.OK) then
               I.Clear (V.Page_Icons (P));
            end if;
         end if;
      end Load_Page_Symbol;

      procedure Load_Action_Symbol (Kind : Action_Icon_Kind; Name : String) is
         Found : Boolean := False;
         St    : Codec.Decode_Status;
      begin
         if Status = Codec.OK then
            I.Load_From_Pack_Name
              (V.Action_Icons (Kind), CuBit.UI.Symbols.Bytes, Pack, Name, Found, St);
            if not (Found and then St = Codec.OK) then
               I.Clear (V.Action_Icons (Kind));
            end if;
         end if;
      end Load_Action_Symbol;
   begin
      M.Init (V.Model);
      B.Clear (V.Layout_Tree);
      V.Page_Scroll := [others => 0];
      V.Text_Focus := Focus_None;
      V.Dragging_Display := False;
      V.Activate_Help_ID := CuBit.UI.Controls.NO_CONTROL;
      MD.Close (V.Help_Dialog);
      V.Pending_Forget_Confirm := False;
      V.Confirmed_Action := Action_None;
      TT.Clear (V.Tips);
      V.BT_Cols :=
        (Count        => 5,
         Width        => [1 => 156, 2 => 100, 3 => 64, 4 => 72, 5 => 96, others => 80],
         Minimum      => [1 => 132, 2 => 98, 3 => 62, 4 => 70, 5 => 94, others => 32],
         Flexible     => 1,
         Sortable     => False,
         Sort_Column  => 0,
         Order        => Tables.Ascending,
         Cell_Padding => 4);
      V.BT_Hovered_Row := 0;

      --  Decode embedded CuBit Isometric CVIF artwork once at startup and
      --  reuse the cached Icon_Object bitmaps across every subsequent paint.
      Codec.Inspect_Pack (CuBit.UI.Symbols.Bytes, Pack, Status);
      if Status = Codec.OK then
         declare
            Found : Boolean;
            St    : Codec.Decode_Status;
         begin
            I.Load_From_Pack_Name (V.Settings_Icon, CuBit.UI.Symbols.Bytes, Pack, "settings", Found, St);
            I.Load_From_Pack_Name (V.Page_Icons (M.Page_Input), CuBit.UI.Symbols.Bytes, Pack, "osk", Found, St);
            I.Load_From_Pack_Name (V.Page_Icons (M.Page_Region), CuBit.UI.Symbols.Bytes, Pack, "clock", Found, St);
         end;
         Load_Page_Symbol (M.Page_Appearance, "daylight");
         Load_Page_Symbol (M.Page_Display, "snmp-monitor");
         Load_Page_Symbol (M.Page_Power, "power-meter");
         Load_Page_Symbol (M.Page_Bluetooth, "bluetooth");
         Load_Page_Symbol (M.Page_System, "snapshot");
         Load_Page_Symbol (M.Page_Interfaces, "package");

         Load_Action_Symbol (Icon_Refresh, "sync");
         Load_Action_Symbol (Icon_Backup, "backup");
         Load_Action_Symbol (Icon_Prune, "prune");
         Load_Action_Symbol (Icon_Reconnect, "reconnect");
         Load_Action_Symbol (Icon_Preview_Saver, "light");
         Load_Action_Symbol (Icon_Blank_Screen, "plug");
         Load_Action_Symbol (Icon_GeoIP, "globe");
         Load_Action_Symbol (Icon_Online, "online");
         Load_Action_Symbol (Icon_Offline, "offline");
         Load_Action_Symbol (Icon_Metrics, "metrics");
         Load_Action_Symbol (Icon_Star_On, "star-on");
         Load_Action_Symbol (Icon_Star_Off, "star-off");
         Load_Action_Symbol (Icon_BT_On, "bluetooth");
         Load_Action_Symbol (Icon_BT_Connected, "bt-connected");
         Load_Action_Symbol (Icon_BT_Off, "bt-off");
         declare
            Found : Boolean := False;
            St    : Codec.Decode_Status;
         begin
            I.Load_From_Pack_Name
              (V.Empty_Snap_Icon, CuBit.UI.Symbols.Bytes, Pack, "snapshot", Found, St);
            if not (Found and then St = Codec.OK) then
               I.Clear (V.Empty_Snap_Icon);
            end if;
            I.Load_From_Pack_Name
              (V.Empty_If_Icon, CuBit.UI.Symbols.Bytes, Pack, "package", Found, St);
            if not (Found and then St = Codec.OK) then
               I.Clear (V.Empty_If_Icon);
            end if;
            I.Load_From_Pack_Name
              (V.Empty_BT_Icon, CuBit.UI.Symbols.Bytes, Pack, "bluetooth", Found, St);
            if not (Found and then St = Codec.OK) then
               I.Clear (V.Empty_BT_Icon);
            end if;
         end;
         V.Icons_Loaded := True;
      else
         V.Icons_Loaded := False;
      end if;
   end Initialize;

   function Is_Help_Control (ID : CuBit.UI.Controls.Control_ID) return Boolean is
     (ID in ID_HELP_DISPLAY_SCALE .. ID_HELP_BLUETOOTH);

   function Dialog_Open (V : View_State) return Boolean is
     (MD.Is_Open (V.Help_Dialog));

   function Next_Tooltip_Deadline (V : View_State) return Unsigned_64 is
   begin
      if MD.Is_Open (V.Help_Dialog) then
         return 0;
      end if;
      return TT.Next_Deadline (V.Tip);
   end Next_Tooltip_Deadline;

   procedure Tick_Tooltips
     (V      : in out View_State;
      Now_Ms : Unsigned_64;
      Damage : out CuBit.UI.Rect)
   is
   begin
      if MD.Is_Open (V.Help_Dialog) then
         Damage := (others => 0);
         return;
      end if;
      TT.Tick (V.Tip, V.Tips, Now_Ms, Damage);
   end Tick_Tooltips;

   procedure Handle_Pointer_Move
     (V      : in out View_State;
      Map    : CuBit.UI.Controls.Control_Map;
      X, Y   : Natural;
      Now_Ms : Unsigned_64;
      Damage : out CuBit.UI.Rect)
   is
      Ans : MD.Answer;
   begin
      V.Last_Pointer_X := X;
      V.Last_Pointer_Y := Y;
      if MD.Is_Open (V.Help_Dialog) then
         MD.Handle_Pointer (V.Help_Dialog, CuBit.UI.Controls.Pointer_Move, X, Y, Ans);
         pragma Unreferenced (Ans);
         Damage := MD.Area (V.Help_Dialog);
         return;
      end if;
      TT.Pointer_At (V.Tip, V.Tips, Map, X, Y, Now_Ms, Damage);
   end Handle_Pointer_Move;

   procedure Handle_Pointer_Button
     (V       : in out View_State;
      Pressed : Boolean;
      X, Y    : Natural;
      Handled : out Boolean;
      Damage  : out CuBit.UI.Rect)
   is
      Ans  : MD.Answer;
      Prev : CuBit.UI.Rect;
   begin
      V.Last_Pointer_X := X;
      V.Last_Pointer_Y := Y;
      Handled := False;
      Damage := (others => 0);
      if MD.Is_Open (V.Help_Dialog) then
         Prev := MD.Area (V.Help_Dialog);
         MD.Handle_Pointer
           (V.Help_Dialog,
            (if Pressed then CuBit.UI.Controls.Pointer_Press else CuBit.UI.Controls.Pointer_Release),
            X, Y, Ans);
         if V.Pending_Forget_Confirm and then Ans /= MD.No_Answer then
            V.Pending_Forget_Confirm := False;
            if Ans = MD.Accepted then
               V.Confirmed_Action := Action_BT_Forget;
            end if;
         end if;
         Handled := True;
         Damage := (if Ans /= MD.No_Answer or else not MD.Is_Open (V.Help_Dialog)
                    then Prev else MD.Area (V.Help_Dialog));
      else
         TT.Dismiss (V.Tip, Damage);
      end if;
   end Handle_Pointer_Button;

   procedure Handle_Focus_Change
     (V      : in out View_State;
      Map    : CuBit.UI.Controls.Control_Map;
      ID     : CuBit.UI.Controls.Control_ID;
      Now_Ms : Unsigned_64;
      Damage : out CuBit.UI.Rect)
   is
   begin
      if MD.Is_Open (V.Help_Dialog) then
         Damage := (others => 0);
         return;
      end if;
      TT.Focus_On (V.Tip, V.Tips, Map, ID, Now_Ms, Damage);
   end Handle_Focus_Change;

   procedure Dismiss_Tooltips
     (V      : in out View_State;
      Damage : out CuBit.UI.Rect)
   is
   begin
      TT.Dismiss (V.Tip, Damage);
   end Dismiss_Tooltips;

   procedure Request_Help_Activate
     (V  : in out View_State;
      ID : CuBit.UI.Controls.Control_ID)
   is
   begin
      if Is_Help_Control (ID) then
         V.Activate_Help_ID := ID;
      end if;
   end Request_Help_Activate;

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

   function RGB_To_Color (C : A.RGB_Color) return CuBit.UI.Color is
     (CuBit.UI.Color (Unsigned_32 (C.Red) * 65_536 + Unsigned_32 (C.Green) * 256 + Unsigned_32 (C.Blue)));

   function RGB_To_ARGB (C : A.RGB_Color) return Unsigned_32 is
     (16#FF00_0000# or Shift_Left (Unsigned_32 (C.Red), 16)
      or Shift_Left (Unsigned_32 (C.Green), 8) or Unsigned_32 (C.Blue));

   function Color_To_RGB (C : CuBit.UI.Color) return A.RGB_Color is
      Raw : constant Unsigned_32 := Unsigned_32 (C);
   begin
      return
        (Red   => A.Color_Channel ((Shift_Right (Raw, 16)) and 255),
         Green => A.Color_Channel ((Shift_Right (Raw, 8)) and 255),
         Blue  => A.Color_Channel (Raw and 255));
   end Color_To_RGB;

   function Preset_Solid_RGB (Prefs : A.Preferences) return A.RGB_Color is
      package PW renames CuBit.Procedural_Wallpapers;
      Raw : constant Unsigned_32 :=
        (if Prefs.Color = A.Ocean then PW.Ocean_Color
         elsif Prefs.Scheme = A.Alloy_Dark then PW.Slate_Dark_Color
         else PW.Slate_Light_Color);
   begin
      return Color_To_RGB (CuBit.UI.Color (Raw and 16#00FF_FFFF#));
   end Preset_Solid_RGB;

   procedure Paint_Gradient_To_Canvas
     (C              : CuBit.UI.Canvas;
      Bounds         : CuBit.UI.Rect;
      Primary_ARGB   : Unsigned_32;
      Secondary_ARGB : Unsigned_32;
      Direction      : A.Gradient_Direction)
   is
      use type System.Address;
      package CG renames Client_Canvas_Geometry;
      P   : constant CuBit.UI.Rect := CuBit.UI.Clamp_Rect (C, Bounds);
      Num : constant CG.Component := C.densityNumerator;
      Den : constant CG.Component := C.densityDenominator;
      BX0, BY0, BX1, BY1, PX0, PY0, PX1, PY1 : Natural;
   begin
      if C.addr = System.Null_Address or else C.pitch = 0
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
      CuBit.Procedural_Wallpapers.Render_Gradient_Rect
        (Target         => C.addr + Storage_Offset (BY0 * C.pitch + BX0 * 4),
         Pitch          => C.pitch,
         Origin_X       => 0,
         Origin_Y       => 0,
         CW             => BX1 - BX0,
         CH             => BY1 - BY0,
         Clip_X         => PX0 - BX0,
         Clip_Y         => PY0 - BY0,
         Clip_W         => PX1 - PX0,
         Clip_H         => PY1 - PY0,
         Primary_ARGB   => Primary_ARGB,
         Secondary_ARGB => Secondary_ARGB,
         Direction      => Direction);
   end Paint_Gradient_To_Canvas;

   procedure Paint_Backdrop_Preview
     (C      : CuBit.UI.Canvas;
      Bounds : CuBit.UI.Rect;
      Prefs  : A.Preferences)
   is
      package PW renames CuBit.Procedural_Wallpapers;
      use type PW.Wallpaper_Kind;
   begin
      case Prefs.Kind is
         when A.Solid =>
            CuBit.UI.Fill_Rect (C, Bounds, RGB_To_Color (Preset_Solid_RGB (Prefs)));
         when A.Custom_Solid =>
            CuBit.UI.Fill_Rect (C, Bounds, RGB_To_Color (Prefs.Custom_Primary));
         when A.Gradient =>
            Paint_Gradient_To_Canvas
              (C, Bounds,
               RGB_To_ARGB (Prefs.Custom_Primary),
               RGB_To_ARGB (Prefs.Custom_Secondary),
               Prefs.Direction);
         when A.Image =>
            declare
               Slug : constant String := A.Name (Prefs.Image);
               Kind : PW.Wallpaper_Kind := PW.For_Slug (Slug);
            begin
               if Kind = PW.None then
                  Kind := PW.Alloy_Blueprint;
               end if;
               Paint_Procedural_To_Canvas (C, Bounds, Kind);
            end;
      end case;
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

   ---------------------------------------------------------------------------
   --  Display Arrangement Stage projection & tile geometry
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

   ---------------------------------------------------------------------------
   --  Declarative Boxes.Tree builders (one per Settings page)
   ---------------------------------------------------------------------------
   procedure Build_Appearance_Tree (V : in out View_State) is
      T        : B.Tree renames V.Layout_Tree;
      Prefs    : A.Preferences renames V.Model.Pending_Appearance;
      Is_Dark  : constant Boolean := Prefs.Scheme = A.Alloy_Dark;
      Is_Img   : constant Boolean := Prefs.Kind = A.Image;
      Is_Solid : constant Boolean := Prefs.Kind in A.Solid | A.Custom_Solid;
      Is_Grad  : constant Boolean := Prefs.Kind = A.Gradient;
      Pl_Ix    : constant Natural := A.Placement'Pos (Prefs.Position);
      Dir_Ix   : constant Natural := A.Gradient_Direction'Pos (Prefs.Direction);
      C1_Hex   : constant String := CW.Format_Hex (RGB_To_Color (Prefs.Custom_Primary));
      C2_Hex   : constant String := CW.Format_Hex (RGB_To_Color (Prefs.Custom_Secondary));
   begin
      B.Begin_Section (T, "Theme & Preview");
         B.Begin_Row (T, Spacing => UM.Space_L, Align => B.Align_Center, Width_Growth => B.Fill);
            B.Begin_Column (T, Spacing => UM.Space_XS, Align => B.Align_Center);
               B.Add_Block (T, ID_APPEARANCE_PREV, B.Fixed_Hint (172), B.Fixed_Hint (96));
               B.Add_Label (T, "Live preview", B.Muted_Text);
            B.End_Box (T);
            B.Begin_Form (T);
               B.Begin_Form_Row (T, "Theme");
                  B.Begin_Flow_Row (T, Spacing => UM.Space_M);
                     B.Add_Radio (T, "Light", not Is_Dark, ID_SCHEME_FIRST);
                     B.Add_Radio (T, "Dark", Is_Dark, ID_SCHEME_FIRST + 1);
                  B.End_Box (T);
               B.End_Box (T);
            B.End_Box (T);
         B.End_Box (T);
      B.End_Box (T);

      B.Begin_Section (T, "Desktop Background");
         if Is_Grad then
            B.Begin_Form (T);
               B.Begin_Form_Row (T, "Style");
                  B.Begin_Flow_Row (T, Spacing => UM.Space_M);
                     B.Add_Radio (T, "Wallpaper", Is_Img, ID_BG_TYPE_FIRST);
                     B.Add_Radio (T, "Solid Color", Is_Solid, ID_BG_TYPE_FIRST + 1);
                     B.Add_Radio (T, "Gradient", Is_Grad, ID_BG_TYPE_FIRST + 2);
                  B.End_Box (T);
               B.End_Box (T);
               B.Begin_Form_Row (T, "Direction");
                  B.Begin_Flow_Row (T, Spacing => UM.Space_M);
                     B.Add_Radio (T, "Vertical", Dir_Ix = 0, ID_GRAD_DIR_FIRST);
                     B.Add_Radio (T, "Horizontal", Dir_Ix = 1, ID_GRAD_DIR_FIRST + 1);
                     B.Add_Radio (T, "Diagonal", Dir_Ix = 2, ID_GRAD_DIR_FIRST + 2);
                  B.End_Box (T);
               B.End_Box (T);
               B.Begin_Form_Row (T, "Gradient stops");
                  B.Begin_Flow_Row (T, Spacing => UM.Space_M);
                     B.Add_Radio
                       (T, "Color 1 (" & C1_Hex & ")",
                        V.Editing_Stop = 1, ID_GRAD_STOP_1);
                     B.Add_Radio
                       (T, "Color 2 (" & C2_Hex & ")",
                        V.Editing_Stop = 2, ID_GRAD_STOP_2);
                     B.Add_Button (T, "Swap", ID_GRAD_SWAP);
                  B.End_Box (T);
               B.End_Box (T);
            B.End_Box (T);
            B.Add_Block
              (T, ID_GRAD_BAR,
               Width  => B.Expand_Hint (Minimum => 240, Preferred => 480),
               Height => B.Fixed_Hint (24));
            B.Add_Block
              (T, ID_COLOR_WHEEL,
               Width  => B.Expand_Hint (Minimum => 260, Preferred => 480),
               Height => B.Fixed_Hint (152));
         else
            B.Begin_Form (T);
               B.Begin_Form_Row (T, "Style");
                  B.Begin_Flow_Row (T, Spacing => UM.Space_M);
                     B.Add_Radio (T, "Wallpaper", Is_Img, ID_BG_TYPE_FIRST);
                     B.Add_Radio (T, "Solid Color", Is_Solid, ID_BG_TYPE_FIRST + 1);
                     B.Add_Radio (T, "Gradient", Is_Grad, ID_BG_TYPE_FIRST + 2);
                  B.End_Box (T);
               B.End_Box (T);
            B.End_Box (T);

            if Is_Img then
               B.Add_Block
                 (T, ID_WP_GALLERY,
                  Width   => B.Expand_Hint (Minimum => 240, Preferred => 480),
                  Height  => B.Fixed_Hint (254),
                  Scrolls => True);
               B.Begin_Form (T);
                  B.Begin_Form_Row (T, "Placement");
                     B.Begin_Flow_Row (T, Spacing => UM.Space_M);
                        B.Add_Radio (T, "Fill", Pl_Ix = 0, ID_PLACEMENT_FIRST);
                        B.Add_Radio (T, "Fit", Pl_Ix = 1, ID_PLACEMENT_FIRST + 1);
                        B.Add_Radio (T, "Center", Pl_Ix = 2, ID_PLACEMENT_FIRST + 2);
                     B.End_Box (T);
                  B.End_Box (T);
               B.End_Box (T);
            else
               B.Add_Block
                 (T, ID_COLOR_WHEEL,
                  Width  => B.Expand_Hint (Minimum => 260, Preferred => 480),
                  Height => B.Fixed_Hint (164));
            end if;
         end if;
      B.End_Box (T);
   end Build_Appearance_Tree;

   procedure Build_Display_Tree (V : in out View_State) is
      use type M.Scale_Preset;
      T       : B.Tree renames V.Layout_Tree;
      Has_Sel : constant Boolean := V.Model.Scene_Selected in 1 .. V.Model.Scene_Total;
   begin
      B.Begin_Section (T, "Display Arrangement");
         B.Add_Block
           (T, ID_ARRANGEMENT_STAGE,
            Width  => B.Expand_Hint (Minimum => 240, Preferred => 480),
            Height => B.Fixed_Hint (164));
         B.Begin_Form (T);
            B.Begin_Form_Row (T, "Display mode");
               if V.Model.Has_Secondary_Display then
                  B.Begin_Flow_Row (T, Spacing => UM.Space_M);
                     B.Add_Radio (T, "Extend", not V.Model.Pending_Mirror, ID_DISP_MODE_EXTEND);
                     B.Add_Radio (T, "Mirror", V.Model.Pending_Mirror, ID_DISP_MODE_MIRROR);
                  B.End_Box (T);
               else
                  B.Add_Label (T, "Single display connected", B.Muted_Text);
               end if;
            B.End_Box (T);
            B.Begin_Form_Row (T, "Interface scale");
               B.Add_Spinner
                 (T, M.Scale_Label (V.Model.Pending_Scale), ID_SCALE_SPIN,
                  Can_Down => V.Model.Pending_Scale > M.Scale_Preset'First,
                  Can_Up   => V.Model.Pending_Scale < M.Scale_Preset'Last,
                  Width    => 148);
               B.Add_Context_Help
                 (T, ID_HELP_DISPLAY_SCALE,
                  Title => "Interface scale",
                  Text  => "Logical UI scale for desktop chrome and apps." & ASCII.LF
                           & "Auto picks a scale from each monitor's physical DPI. "
                           & "Custom scales apply immediately when you click Apply.");
            B.End_Box (T);
         B.End_Box (T);
         B.Begin_Flow_Row (T, Spacing => UM.Space_S);
            BR.Add_Icon_Button
              (T, "Refresh", ID_SCENE_REFRESH,
               Icon_Slot => Action_Slot (Icon_Refresh), Icon_Size => 16);
            if V.Model.Pending_Layout.Count > 1 and then not V.Model.Pending_Mirror then
               B.Add_Label (T, "Drag monitor tiles above to arrange, then click Try these settings.", B.Muted_Text);
            end if;
         B.End_Box (T);
      B.End_Box (T);

      --  Per-output hardware resolution & refresh rate (CuBit.Output_Modes)
      declare
         package DCN renames Desktop_Config_Notify;
         use type DCN.Output_Slot, DCN.Mode_Trial_Status;
         Asking     : constant Boolean := V.Model.Mode_Trial_Status = DCN.Trial_Asking;
         Trial_Note : constant String := M.Trial_Status_Text (V.Model);
         Row_Total  : constant Natural := V.Model.Mode_Total + 1;
      begin
         B.Begin_Section (T, "Resolution & Refresh Rate");
            if V.Model.Has_Secondary_Display then
               B.Begin_Form (T);
                  B.Begin_Form_Row (T, "Monitor");
                     B.Begin_Flow_Row (T, Spacing => UM.Space_M);
                        B.Add_Radio
                          (T, "Display 1 (Primary)",
                           V.Model.Mode_Target = DCN.Primary_Output,
                           ID_MODE_TARGET_PRIM);
                        B.Add_Radio
                          (T, "Display 2 (Secondary)",
                           V.Model.Mode_Target = DCN.Secondary_Output,
                           ID_MODE_TARGET_SEC);
                     B.End_Box (T);
                  B.End_Box (T);
               B.End_Box (T);
            end if;

            if Asking then
               B.Add_Label (T, Trial_Note, B.Heading_Text);
               B.Begin_Flow_Row (T, Spacing => UM.Space_S);
                  B.Add_Button (T, "Keep Mode", ID_MODE_KEEP);
                  B.Add_Button (T, "Revert Now", ID_MODE_REVERT, Tone => B.Button_Danger);
               B.End_Box (T);
            elsif Trial_Note'Length > 0 then
               B.Add_Label (T, Trial_Note, B.Muted_Text);
            end if;

            if V.Model.Mode_Total = 0 then
               B.Add_Label (T, "No hardware modes reported by display driver.", B.Muted_Text);
            else
               declare
                  List_H : constant B.Extent :=
                    B.Extent (Natural'Min (172, Row_Total * 24 + 4));
               begin
                  B.Add_Block
                    (T, ID_MODE_LIST_BLOCK,
                     Width   => B.Expand_Hint (Minimum => 240, Preferred => 500),
                     Height  => B.Fixed_Hint (List_H),
                     Scrolls => True);
               end;
            end if;

            B.Begin_Flow_Row (T, Spacing => UM.Space_S);
               B.Add_Label (T, "Select a mode, then click Try these settings below.", B.Muted_Text);
               B.Add_Context_Help
                 (T, ID_HELP_DISPLAY_MODES,
                  Title => "Resolution & Refresh Rate",
                  Text  => "Switch display resolution and refresh rate." & ASCII.LF
                           & "Modes come directly from your monitor's EDID and GPU admission checks. "
                           & "Primary-display changes revert automatically after 10 seconds unless you click Keep. "
                           & "Kept modes are saved per monitor by EDID.");
            B.End_Box (T);
         B.End_Box (T);
      end;

      B.Begin_Section (T, "Saved Display Scenes");
         if V.Model.Scene_Total = 0 then
            B.Add_Label (T, "No saved scenes yet.", B.Muted_Text);
         else
            declare
               List_H : constant B.Extent :=
                 B.Extent (Natural'Min (104, V.Model.Scene_Total * 26 + 4));
            begin
               B.Add_Block
                 (T, ID_SCENE_LIST_BLOCK,
                  Width   => B.Expand_Hint (Minimum => 200, Preferred => 480),
                  Height  => B.Fixed_Hint (List_H),
                  Scrolls => True);
            end;
         end if;
         B.Begin_Flow_Row (T, Spacing => UM.Space_S);
            B.Add_Button (T, "Toggle Extend / Mirror", ID_SCENE_TOGGLE, Enabled => Has_Sel);
            B.Add_Button (T, "Forget Scene", ID_SCENE_FORGET, Enabled => Has_Sel);
            B.Add_Context_Help
              (T, ID_HELP_DISPLAY_SCENES,
               Title => "Saved Display Scenes",
               Text  => "Remembers multi-monitor layouts by EDID." & ASCII.LF
                        & "CuBit saves Extend/Mirror topology, positions, primary screen, "
                        & "and scale automatically when you click Try these settings.");
         B.End_Box (T);
      B.End_Box (T);
   end Build_Display_Tree;

   procedure Build_Input_Tree (V : in out View_State) is
      T  : B.Tree renames V.Layout_Tree;
      IP : M.Input_Prefs renames V.Model.Pending_Input;
   begin
      B.Begin_Section (T, "Pointer & Touchpad");
         B.Begin_Form (T);
            B.Begin_Form_Row (T, "Mouse sensitivity");
               B.Add_Spinner
                 (T, Img (IP.Mouse_Sensitivity) & "%", ID_MOUSE_SPIN,
                  Can_Down => IP.Mouse_Sensitivity >= M.Sensitivity_Min + M.Sensitivity_Step,
                  Can_Up   => IP.Mouse_Sensitivity <= M.Sensitivity_Max - M.Sensitivity_Step,
                  Width    => 144);
            B.End_Box (T);
            B.Begin_Form_Row (T, "Touchpad sensitivity");
               B.Add_Spinner
                 (T, Img (IP.Touchpad_Sensitivity) & "%", ID_PAD_SPIN,
                  Can_Down => IP.Touchpad_Sensitivity >= M.Sensitivity_Min + M.Sensitivity_Step,
                  Can_Up   => IP.Touchpad_Sensitivity <= M.Sensitivity_Max - M.Sensitivity_Step,
                  Width    => 144);
            B.End_Box (T);
            B.Begin_Form_Row (T, "Scroll direction");
               B.Add_Checkbox (T, "Natural (inverted) scroll", IP.Invert_Scroll, ID_CHK_INVERT);
            B.End_Box (T);
            B.Begin_Form_Row (T, "Touchpad gestures");
               B.Add_Checkbox (T, "Two-finger scrolling", IP.Two_Finger_Scroll, ID_CHK_TWOFINGER);
            B.End_Box (T);
         B.End_Box (T);
      B.End_Box (T);

      B.Begin_Section (T, "Keyboard Auto-Repeat");
         B.Begin_Form (T);
            B.Begin_Form_Row (T, "Auto-repeat");
               B.Add_Checkbox (T, "Repeat keys while held down", IP.Key_Repeat_Enabled, ID_CHK_REPEAT);
            B.End_Box (T);
            B.Begin_Form_Row (T, "Repeat delay");
               B.Add_Spinner
                 (T, Img (IP.Key_Repeat_Delay_Ms) & " ms", ID_DELAY_SPIN,
                  Can_Down => IP.Key_Repeat_Delay_Ms >= M.Repeat_Delay_Min + M.Repeat_Delay_Step,
                  Can_Up   => IP.Key_Repeat_Delay_Ms <= M.Repeat_Delay_Max - M.Repeat_Delay_Step,
                  Enabled  => IP.Key_Repeat_Enabled,
                  Width    => 144);
            B.End_Box (T);
            B.Begin_Form_Row (T, "Repeat rate");
               B.Add_Spinner
                 (T, Img (IP.Key_Repeat_Rate_Hz) & " Hz", ID_RATE_SPIN,
                  Can_Down => IP.Key_Repeat_Rate_Hz >= M.Repeat_Rate_Min + M.Repeat_Rate_Step,
                  Can_Up   => IP.Key_Repeat_Rate_Hz <= M.Repeat_Rate_Max - M.Repeat_Rate_Step,
                  Enabled  => IP.Key_Repeat_Enabled,
                  Width    => 144);
            B.End_Box (T);
         B.End_Box (T);
      B.End_Box (T);
   end Build_Input_Tree;

   procedure Build_Region_Tree (V : in out View_State) is
      T        : B.Tree renames V.Layout_Tree;
      Auto_Loc : constant Boolean := V.Model.Pending_Auto_Location;
      Q_Text   : constant String :=
        V.Model.Location_Query (1 .. V.Model.Location_Q_Len);
      Filt_Txt : constant String :=
        V.Model.Zone_Filter (1 .. V.Model.Zone_Filter_Len);
      Loc_Info : constant String :=
        (if V.Model.GeoIP_Busy then "Detecting location via Geo-IP..."
         elsif V.Model.Location_Status.Len > 0 then M.Line_Text (V.Model.Location_Status)
         else CuBit.Location.Summary (V.Model.Pending_Location));
   begin
      B.Begin_Section (T, "Location & Travel Time Zone");
         B.Begin_Form (T);
            B.Begin_Form_Row (T, "Automatic location");
               B.Add_Checkbox
                 (T, "Detect location automatically", Auto_Loc, ID_LOC_GEOIP,
                  Enabled => not V.Model.GeoIP_Busy);
               B.Add_Context_Help
                 (T, ID_HELP_REGION_GEOIP,
                  Title => "Automatic location",
                  Text  => "Detects your city and time zone via Geo-IP." & ASCII.LF
                           & "Sends one read-only HTTPS request to get.geojs.io:443 "
                           & "from settings.app only; the compositor has zero network access.");
            B.End_Box (T);
            B.Begin_Form_Row (T, "Automatic time zone");
               B.Add_Checkbox
                 (T, "Update time zone automatically", V.Model.Pending_Auto_TZ, ID_CHK_AUTOTZ);
            B.End_Box (T);
            B.Begin_Form_Row (T, "ZIP / City");
               B.Add_Text_Field
                 (T, Q_Text, ID_LOC_FIELD,
                  Enabled    => not Auto_Loc,
                  Min_Width  => 120,
                  Pref_Width => 200,
                  Fill       => True);
               B.Add_Button (T, "Set", ID_LOC_SET, Enabled => not Auto_Loc);
            B.End_Box (T);
            B.Begin_Form_Row (T, "Active location", Label_Style => B.Muted_Text);
               B.Add_Wrapping_Label (T, Loc_Info, B.Muted_Text);
            B.End_Box (T);
         B.End_Box (T);
      B.End_Box (T);

      B.Begin_Section (T, "Time Zone (" & Time_Zones.Name (V.Model.Pending_Zone) & ")");
         B.Begin_Form (T);
            B.Begin_Form_Row (T, "Filter");
               B.Add_Text_Field (T, Filt_Txt, ID_ZONE_FILTER, Min_Width => 120, Pref_Width => 220, Fill => True);
               B.Add_Button (T, "Clear", ID_ZONE_CLEAR);
            B.End_Box (T);
         B.End_Box (T);
         B.Add_Block
           (T, ID_ZONE_LIST_BLOCK,
            Width   => B.Expand_Hint (Minimum => 200, Preferred => 480),
            Height  => B.Fixed_Hint (136),
            Scrolls => True);
      B.End_Box (T);

      B.Begin_Section (T, "Home Locale & Keyboard");
         B.Begin_Form (T);
            B.Begin_Form_Row (T, "Home locale");
               B.Add_Spinner
                 (T, CuBit.Locale.Tag (V.Model.Pending_Locale) & " - "
                     & CuBit.Locale.Display_Name (V.Model.Pending_Locale),
                  ID_LOCALE_SPIN, Width => 240);
            B.End_Box (T);
            B.Begin_Form_Row (T, "Keyboard layout");
               B.Add_Spinner
                 (T, CuBit.Locale.Keyboard_Tag (V.Model.Pending_Keyboard),
                  ID_KB_SPIN, Width => 180);
            B.End_Box (T);
         B.End_Box (T);
      B.End_Box (T);
   end Build_Region_Tree;

   procedure Build_Power_Tree (V : in out View_State) is
      package SP renames CuBit.Screen_Power;
      use type M.Power_Profile, SP.Screensaver_Kind, SP.Timeout_Seconds;
      T : B.Tree renames V.Layout_Tree;

      function Saver_Label (K : SP.Screensaver_Kind) return String is
        (case K is
           when SP.Saver_Off       => "Off",
           when SP.Saver_Blank     => "Blank",
           when SP.Saver_Clock     => "Clock",
           when SP.Saver_Starfield => "Starfield",
           when SP.Saver_Emblem    => "Emblem");
   begin
      B.Begin_Section (T, "CPU Performance Profile");
         B.Begin_Form (T);
            B.Begin_Form_Row (T, "Performance mode");
               B.Begin_Flow_Row (T, Spacing => UM.Space_M);
                  for Prof in M.Power_Profile loop
                     B.Add_Radio
                       (T, M.Profile_Label (Prof),
                        Selected => V.Model.Pending_Profile = Prof,
                        Id       => ID_POWER_PROF_FIRST + M.Power_Profile'Pos (Prof));
                  end loop;
               B.End_Box (T);
            B.End_Box (T);
            B.Begin_Form_Row (T, "Active profile", Label_Style => B.Muted_Text);
               B.Add_Label (T, M.Profile_Label (V.Model.Applied_Profile));
            B.End_Box (T);
         B.End_Box (T);
      B.End_Box (T);

      B.Begin_Section (T, "Screen Saver & Display Power");
         B.Begin_Form (T);
            B.Begin_Form_Row (T, "Screensaver");
               B.Begin_Flow_Row (T, Spacing => UM.Space_M, Row_Spacing => UM.Space_XS);
                  for Kind in SP.Screensaver_Kind loop
                     B.Add_Radio
                       (T, Saver_Label (Kind),
                        Selected => V.Model.Pending_Screen_Power.Saver = Kind,
                        Id       => ID_SAVER_KIND_FIRST + SP.Screensaver_Kind'Pos (Kind));
                  end loop;
               B.End_Box (T);
            B.End_Box (T);
            B.Begin_Form_Row (T, "Start after");
               B.Add_Spinner
                 (T, M.Timeout_Label (V.Model.Pending_Screen_Power.Saver_Delay),
                  ID_SAVER_DELAY_SPIN,
                  Can_Down => V.Model.Pending_Screen_Power.Saver_Delay > 0,
                  Can_Up   => V.Model.Pending_Screen_Power.Saver_Delay < 3600,
                  Width    => 148);
            B.End_Box (T);
            B.Begin_Form_Row (T, "Turn off after");
               B.Add_Spinner
                 (T, M.Timeout_Label (V.Model.Pending_Screen_Power.Blank_Delay),
                  ID_BLANK_DELAY_SPIN,
                  Can_Down => V.Model.Pending_Screen_Power.Blank_Delay > 0,
                  Can_Up   => V.Model.Pending_Screen_Power.Blank_Delay < 3600,
                  Width    => 148);
            B.End_Box (T);
            B.Begin_Form_Row (T, "KVM Retraining");
               B.Add_Checkbox
                 (T, "Enabled", V.Model.Pending_Screen_Power.Retrain_On_KVM_Wake,
                  ID_CHK_KVM_RETRAIN);
               B.Add_Context_Help
                 (T, ID_HELP_KVM_RETRAIN,
                  Title => "KVM Retraining",
                  Text  => "Re-trains HDMI/DisplayPort links on wake." & ASCII.LF
                           & "Enable this if an external monitor does not wake "
                           & "from sleep when connected through a KVM switch or dock.");
            B.End_Box (T);
            B.Add_Separator (T);
            B.Begin_Form_Row (T, "Display actions", Label_Style => B.Muted_Text);
               B.Begin_Flow_Row (T, Spacing => UM.Space_S, Row_Spacing => UM.Space_XS);
                  BR.Add_Icon_Button
                    (T, "Preview", ID_BTN_SAVER_PREVIEW,
                     Icon_Slot => Action_Slot (Icon_Preview_Saver), Icon_Size => 16,
                     Accessible_Name => "Preview Screensaver");
                  BR.Add_Icon_Button
                    (T, "Blank Screen", ID_BTN_BLANK_NOW,
                     Icon_Slot => Action_Slot (Icon_Blank_Screen), Icon_Size => 16);
                  BR.Add_Icon_Button
                    (T, "Reconnect Displays", ID_BTN_RETRAIN_DISP,
                     Icon_Slot => Action_Slot (Icon_Reconnect), Icon_Size => 16);
               B.End_Box (T);
            B.End_Box (T);
         B.End_Box (T);
      B.End_Box (T);

      B.Begin_Section (T, "Processor & Power Telemetry");
         if V.Model.Power_Info.Available then
            B.Begin_Form (T);
               B.Begin_Form_Row (T, "Online CPUs", Label_Style => B.Muted_Text);
                  B.Add_Label (T, Img (V.Model.Power_Info.Online_CPUs));
               B.End_Box (T);
               B.Begin_Form_Row (T, "CPU frequency", Label_Style => B.Muted_Text);
                  B.Add_Wrapping_Label
                    (T, Img (V.Model.Power_Info.Effective_MHz) & " MHz (base "
                        & Img (V.Model.Power_Info.Base_MHz) & ", max "
                        & Img (V.Model.Power_Info.Max_MHz) & " MHz)");
               B.End_Box (T);
               B.Begin_Form_Row (T, "Hardware P-States", Label_Style => B.Muted_Text);
                  B.Add_Label
                    (T, (if V.Model.Power_Info.HWP_Active then "Active" else "Inactive")
                        & " / "
                        & (if V.Model.Power_Info.Turbo_Enabled then "Turbo On" else "Turbo Off"));
               B.End_Box (T);
               if V.Model.Power_Info.Source_Summary.Len > 0 then
                  B.Begin_Form_Row (T, "Power source", Label_Style => B.Muted_Text);
                     B.Add_Wrapping_Label (T, M.Line_Text (V.Model.Power_Info.Source_Summary));
                  B.End_Box (T);
               end if;
            B.End_Box (T);
         else
            B.Add_Wrapping_Label
              (T, "power.svc telemetry unavailable on this platform.", B.Muted_Text);
         end if;
      B.End_Box (T);
   end Build_Power_Tree;

   procedure Build_Bluetooth_Tree (V : in out View_State) is
      use type M.BT_Adapter_Status;
      T           : B.Tree renames V.Layout_Tree;
      BT          : M.BT_State renames V.Model.BT;
      Has_Sel     : constant Boolean := BT.Selected in 1 .. BT.Total;
      Any_Conn    : Boolean := BT.A2DP_Active;
      Radio_OK    : constant Boolean :=
        BT.Available and then BT.Adapter_Status in M.BT_Ready | M.BT_Scanning;
      Status_Icon : Action_Icon_Kind;
      Badge_Txt   : constant String :=
        (if not BT.Available or else BT.Adapter_Status = M.BT_Unavailable then "Unavailable"
         elsif BT.Adapter_Status = M.BT_Initializing then "Initializing..."
         elsif BT.Adapter_Status = M.BT_Error then "Adapter Error"
         elsif BT.Scanning then "Scanning"
         elsif BT.Powered then "On"
         else "Off");
      Badge_Tone  : constant B.Badge_Tone :=
        (if BT.Adapter_Status = M.BT_Error then B.Badge_Danger
         elsif not BT.Available or else BT.Adapter_Status in M.BT_Unavailable | M.BT_Initializing
         then B.Badge_Neutral
         elsif BT.Scanning or else BT.Powered then B.Badge_Good
         else B.Badge_Neutral);
      Ctrl_Txt    : constant String :=
        (if BT.Controller_Label.Len > 0 then M.Line_Text (BT.Controller_Label)
         elsif BT.Available then "USB Bluetooth Controller"
         else "No Bluetooth adapter detected");
   begin
      for I in 1 .. BT.Total loop
         if BT.Devices (I).Connected then
            Any_Conn := True;
            exit;
         end if;
      end loop;
      if not BT.Available or else not BT.Powered then
         Status_Icon := Icon_BT_Off;
      elsif Any_Conn then
         Status_Icon := Icon_BT_Connected;
      else
         Status_Icon := Icon_BT_On;
      end if;

      B.Begin_Section (T, "Bluetooth Adapter");
         B.Begin_Form (T);
            B.Begin_Form_Row (T, "Adapter");
               B.Begin_Flow_Row (T, Spacing => UM.Space_XS);
                  B.Add_Icon (T, Action_Slot (Status_Icon), Edge => 20);
                  B.Add_Label (T, Ctrl_Txt);
                  B.Add_Badge (T, Badge_Txt, Tone => Badge_Tone);
                  B.Add_Context_Help
                    (T, ID_HELP_BLUETOOTH,
                     Title => "Bluetooth",
                     Text  => "Connect headphones, keyboards, mice, and BLE sensors." & ASCII.LF
                              & "When A2DP headphones connect, CuBit Mixer switches audio output "
                              & "automatically and controls headphone volume with the system slider. "
                              & (if BT.Realtek and then BT.FW_Patched
                                 then "Realtek firmware patch is loaded and active."
                                 else "Standard USB HCI adapter mode."));
               B.End_Box (T);
            B.End_Box (T);
            B.Begin_Form_Row (T, "Radio");
               B.Add_Checkbox
                 (T, "Power On", BT.Powered, ID_BT_POWER,
                  Enabled => BT.Available and then BT.Adapter_Status /= M.BT_Initializing);
            B.End_Box (T);
            if BT.Local_Addr.Len > 0 then
               B.Begin_Form_Row (T, "Address", Label_Style => B.Muted_Text);
                  B.Add_Label (T, M.Line_Text (BT.Local_Addr));
               B.End_Box (T);
            end if;
            B.Begin_Form_Row (T, "Audio Output");
               if BT.A2DP_Active and then BT.A2DP_Sink_Name.Len > 0 then
                  B.Begin_Flow_Row (T, Spacing => UM.Space_XS);
                     B.Add_Label (T, M.Line_Text (BT.A2DP_Sink_Name));
                     B.Add_Badge (T, "A2DP", Tone => B.Badge_Good);
                     if BT.A2DP_Battery_Detail.Len > 0 then
                        declare
                           B_Tone : constant B.Badge_Tone :=
                             (if not BT.A2DP_Battery_Known or else BT.A2DP_Battery_Pct >= 50
                              then B.Badge_Good
                              elsif BT.A2DP_Battery_Pct > 20 then B.Badge_Neutral
                              else B.Badge_Danger);
                        begin
                           B.Add_Badge (T, M.Line_Text (BT.A2DP_Battery_Detail), Tone => B_Tone);
                        end;
                     elsif BT.A2DP_Battery_Known then
                        declare
                           Pct_Img : constant String := Natural'Image (BT.A2DP_Battery_Pct);
                           Pct_Lbl : constant String :=
                             Pct_Img (Pct_Img'First + 1 .. Pct_Img'Last) & "%";
                           B_Tone  : constant B.Badge_Tone :=
                             (if BT.A2DP_Battery_Pct >= 50 then B.Badge_Good
                              elsif BT.A2DP_Battery_Pct > 20 then B.Badge_Neutral
                              else B.Badge_Danger);
                        begin
                           B.Add_Badge (T, Pct_Lbl, Tone => B_Tone);
                        end;
                     end if;
                  B.End_Box (T);
               else
                  B.Add_Wrapping_Label
                    (T, "System default (not Bluetooth)", B.Muted_Text);
               end if;
            B.End_Box (T);
         B.End_Box (T);

         B.Begin_Flow_Row (T, Spacing => UM.Space_S, Align => B.Align_Center);
            BR.Add_Icon_Button
              (T, (if BT.Scanning then "Stop Scan" else "Scan"), ID_BT_SCAN,
               Icon_Slot => Action_Slot (Icon_BT_On), Icon_Size => 16,
               Enabled   => Radio_OK and then BT.Powered,
               Selected  => BT.Scanning);
            BR.Add_Icon_Button
              (T, "Refresh", ID_BT_REFRESH,
               Icon_Slot => Action_Slot (Icon_Refresh), Icon_Size => 16);
            B.Add_Checkbox
              (T,
               (if not BT.Show_Unnamed and then BT.Hidden_Unnamed > 0
                then "Show unnamed (" & Img (BT.Hidden_Unnamed) & ")"
                else "Show unnamed"),
               BT.Show_Unnamed, ID_BT_SHOW_UNNAMED,
               Enabled => BT.Available);
         B.End_Box (T);
      B.End_Box (T);

      B.Begin_Section (T, "Devices", Height_Growth => B.Fill);
         if not BT.Available then
            B.Begin_Row (T, Spacing => UM.Space_S, Align => B.Align_Center, Width_Growth => B.Fill);
               B.Add_Icon (T, Slot_Empty_BT, Edge => 32);
               B.Add_Wrapping_Label
                 (T, "Bluetooth service is not active in this session.", B.Muted_Text);
            B.End_Box (T);
         elsif BT.Adapter_Status = M.BT_Initializing then
            B.Begin_Row (T, Spacing => UM.Space_S, Align => B.Align_Center, Width_Growth => B.Fill);
               B.Add_Icon (T, Slot_Empty_BT, Edge => 32);
               B.Add_Wrapping_Label
                 (T, "Initializing Bluetooth adapter...", B.Muted_Text);
            B.End_Box (T);
         elsif BT.Adapter_Status = M.BT_Error then
            B.Begin_Row (T, Spacing => UM.Space_S, Align => B.Align_Center, Width_Growth => B.Fill);
               B.Add_Icon (T, Slot_Empty_BT, Edge => 32);
               B.Add_Wrapping_Label
                 (T, "Bluetooth adapter reported an error. Click Refresh or toggle Power to retry.",
                  B.Muted_Text);
            B.End_Box (T);
         elsif BT.Total = 0 then
            B.Begin_Row (T, Spacing => UM.Space_S, Align => B.Align_Center, Width_Growth => B.Fill);
               B.Add_Icon (T, Slot_Empty_BT, Edge => 32);
               B.Add_Wrapping_Label
                 (T,
                  (if not BT.Show_Unnamed and then BT.Hidden_Unnamed > 0
                   then "No named devices yet (" & Img (BT.Hidden_Unnamed)
                        & " unnamed hidden). Put headphones in pairing mode or check Show unnamed."
                   else "No devices discovered yet. Turn on Bluetooth and click Scan."),
                  B.Muted_Text);
            B.End_Box (T);
         else
            B.Add_Block
              (T, ID_BT_TABLE_BLOCK,
               Width   => B.Expand_Hint (Minimum => 200, Preferred => 480),
               Height  => B.Expand_Hint (Minimum => 84, Preferred => 320),
               Scrolls => True);
         end if;

         if Has_Sel and then BT.Devices (BT.Selected).Telemetry.Len > 0 then
            B.Add_Wrapping_Label
              (T,
               "Telemetry: " & M.Line_Text (BT.Devices (BT.Selected).Telemetry),
               B.Muted_Text);
         end if;

         declare
            use type M.BT_Peer_Phase;
            Is_Paired : constant Boolean :=
              Has_Sel and then BT.Devices (BT.Selected).Paired;
            Is_Conn   : constant Boolean :=
              Has_Sel and then BT.Devices (BT.Selected).Connected;
            Sel_Phase : constant M.BT_Peer_Phase :=
              (if Has_Sel then BT.Devices (BT.Selected).Phase else M.BT_Phase_Discovered);
            Is_Busy   : constant Boolean :=
              Sel_Phase in M.BT_Phase_Pairing | M.BT_Phase_Connecting | M.BT_Phase_Configuring_Audio;
            Can_Act   : constant Boolean :=
              Radio_OK and then BT.Powered and then Has_Sel and then not Is_Busy;
            Can_Fgt   : constant Boolean :=
              BT.Available and then Has_Sel and then (Is_Paired or else Is_Conn) and then not Is_Busy;
         begin
            B.Begin_Action_Bar (T, Trailing => False);
               if Is_Conn then
                  B.Add_Button (T, "Disconnect", ID_BT_CONNECT, Enabled => Can_Act);
               elsif Sel_Phase = M.BT_Phase_Pairing then
                  B.Add_Button (T, "Pairing...", ID_BT_PAIR, Enabled => False);
               elsif Sel_Phase = M.BT_Phase_Connecting then
                  B.Add_Button (T, "Connecting...", ID_BT_CONNECT, Enabled => False);
               elsif Sel_Phase = M.BT_Phase_Configuring_Audio then
                  B.Add_Button (T, "Setting up audio...", ID_BT_CONNECT, Enabled => False);
               elsif Is_Paired then
                  B.Add_Button (T, "Connect", ID_BT_CONNECT, Enabled => Can_Act);
               else
                  B.Add_Button (T, "Pair & Connect", ID_BT_PAIR, Enabled => Can_Act);
               end if;
               B.Add_Button (T, "Forget Device", ID_BT_FORGET, Enabled => Can_Fgt,
                             Tone => B.Button_Danger);
            B.End_Box (T);
         end;
      B.End_Box (T);
   end Build_Bluetooth_Tree;

   procedure Build_System_Tree (V : in out View_State) is
      package GCP renames CuBit.Guest_Clipboard_Protocol;
      use type GCP.Clipboard_Mode;
      T : B.Tree renames V.Layout_Tree;

      function Guest_Clip_Label (Mode : GCP.Clipboard_Mode) return String is
        (case Mode is
            when GCP.Disabled      => "Disabled",
            when GCP.Host_To_Guest => "Host -> Guest",
            when GCP.Bidirectional => "Bidirectional");
   begin
      B.Begin_Section (T, "VM Guest Tools");
         B.Begin_Form (T);
            B.Begin_Form_Row (T, "Clipboard");
               B.Begin_Flow_Row (T, Spacing => UM.Space_M);
                  for Mode in GCP.Clipboard_Mode loop
                     B.Add_Radio
                       (T, Guest_Clip_Label (Mode),
                        Selected => V.Model.Guest_Clipboard_Mode = Mode,
                        Id       => ID_GUEST_CLIP_FIRST + GCP.Clipboard_Mode'Pos (Mode));
                  end loop;
                  B.Add_Context_Help
                    (T, ID_HELP_GUEST_CLIP,
                     Title => "VM Guest Clipboard",
                     Text  => "Controls clipboard sharing with the VM host." & ASCII.LF
                              & "Host -> Guest (default) lets you paste from your host into CuBit "
                              & "without exposing guest copies. Bidirectional also shares ordinary, "
                              & "unranked CuBit copies with the host. Secrets and classified trust "
                              & "domains are never sent to the host.");
               B.End_Box (T);
            B.End_Box (T);
         B.End_Box (T);
      B.End_Box (T);

      B.Begin_Section (T, "System Snapshots");
         B.Begin_Flow_Row (T, Spacing => UM.Space_S);
            BR.Add_Icon_Button (T, "Refresh", ID_SNAP_REFRESH,
                                Icon_Slot => Action_Slot (Icon_Refresh), Icon_Size => 16);
            if V.Model.Snap_Control then
               BR.Add_Icon_Button (T, "Record Now", ID_SNAP_RECORD,
                                   Icon_Slot => Action_Slot (Icon_Backup), Icon_Size => 16);
               BR.Add_Icon_Button (T, "Prune Old", ID_SNAP_GC,
                                   Icon_Slot => Action_Slot (Icon_Prune), Icon_Size => 16);
            end if;
            B.Add_Context_Help
              (T, ID_HELP_SNAPSHOTS,
               Title => "System Snapshots",
               Text  => "Atomic bootable generations managed by snapshots.svc." & ASCII.LF
                        & "Click the star beside any snapshot to protect it from pruning.");
         B.End_Box (T);

         if not V.Model.Snap_Available then
            B.Begin_Row (T, Spacing => UM.Space_S, Align => B.Align_Center, Width_Growth => B.Fill);
               B.Add_Icon (T, Slot_Empty_Snap, Edge => 32);
               B.Add_Wrapping_Label
                 (T, "snapshots.svc not active on this boot profile.", B.Muted_Text);
            B.End_Box (T);
         elsif V.Model.Snap_Total = 0 then
            B.Begin_Row (T, Spacing => UM.Space_S, Align => B.Align_Center, Width_Growth => B.Fill);
               B.Add_Icon (T, Slot_Empty_Snap, Edge => 32);
               B.Add_Wrapping_Label (T, "No system snapshots recorded yet.", B.Muted_Text);
            B.End_Box (T);
         else
            B.Add_Block
              (T, ID_SNAP_LIST_BLOCK,
               Width   => B.Expand_Hint (Minimum => 200, Preferred => 480),
               Height  => B.Fixed_Hint (340),
               Scrolls => True);
         end if;
      B.End_Box (T);
   end Build_System_Tree;

   function Friendly_Title_Case (Raw : String) return String is
      Buf       : String (1 .. 64) := [others => ' '];
      Len       : Natural := 0;
      New_Word  : Boolean := True;
      Ch        : Character;
   begin
      for C of Raw loop
         exit when Len = Buf'Length;
         if C = '-' or else C = '_' or else C = '.' or else C = '/' then
            if Len > 0 and then Buf (Len) /= ' ' then
               Len := Len + 1;
               Buf (Len) := ' ';
            end if;
            New_Word := True;
         else
            Ch := C;
            if New_Word and then Ch in 'a' .. 'z' then
               Ch := Character'Val (Character'Pos (Ch) - 32);
            end if;
            Len := Len + 1;
            Buf (Len) := Ch;
            New_Word := False;
         end if;
      end loop;
      while Len > 0 and then Buf (Len) = ' ' loop
         Len := Len - 1;
      end loop;
      return Buf (1 .. Len);
   end Friendly_Title_Case;

   function Friendly_Task_Name (Contract : String) return String is
      First : Positive := Contract'First;
      Last  : Natural := Contract'Last;
   begin
      if Contract = "cubit.media.image-decode/v1" then
         return "Image Decoding";
      elsif Contract = "cubit.net.geoip/v1" then
         return "Location Lookup";
      end if;
      --  Strip leading "cubit." and trailing "/v*" version segment.
      if Contract'Length > 6 and then Contract (First .. First + 5) = "cubit." then
         First := First + 6;
      end if;
      for I in reverse First .. Last loop
         if Contract (I) = '/' then
            Last := I - 1;
            exit;
         end if;
      end loop;
      --  Prefer the final dot-separated segment when present (e.g. "media.image-decode" -> "Image Decode").
      for I in reverse First .. Last loop
         if Contract (I) = '.' and then I < Last then
            First := I + 1;
            exit;
         end if;
      end loop;
      if Last < First then
         return Contract;
      end if;
      return Friendly_Title_Case (Contract (First .. Last));
   end Friendly_Task_Name;

   function Friendly_Handler_Name (Program : String) return String is
      Last : Natural := Program'Last;
   begin
      if Program = "image-codec.svc" then
         return "Image Codec";
      elsif Program = "geoip-worker.svc" then
         return "Geo-IP Worker";
      end if;
      if Program'Length > 4
        and then (Program (Last - 3 .. Last) = ".svc"
                  or else Program (Last - 3 .. Last) = ".app")
      then
         Last := Last - 4;
      end if;
      if Last < Program'First then
         return Program;
      end if;
      return Friendly_Title_Case (Program (Program'First .. Last));
   end Friendly_Handler_Name;

   function Friendly_Startup_Label (Activation : Natural) return String is
     (case Activation is
        when 0      => "Always running",
        when 1      => "Starts on demand",
        when 2      => "Isolated per app",
        when others => "Managed automatically");

   function Friendly_Access_Label
     (Purity : Natural; Has_Net, Zone_Off : Boolean) return String is
   begin
      case Purity is
         when 0 =>
            return "Offline (no network or file access)";
         when 1 =>
            return "Local workspace only (no network)";
         when 2 =>
            if Zone_Off then
               return "Offline (network disabled in this zone)";
            elsif Has_Net then
               return "Read-only internet lookup";
            else
               return "Read-only local data";
            end if;
         when 3 =>
            return "External service (asks permission)";
         when others =>
            return "Standard sandboxed service";
      end case;
   end Friendly_Access_Label;

   procedure Build_Interfaces_Tree (V : in out View_State) is
      T : B.Tree renames V.Layout_Tree;
   begin
      B.Begin_Section (T, "Service Handlers");
         B.Begin_Flow_Row (T, Spacing => UM.Space_S);
            BR.Add_Icon_Button (T, "Refresh", ID_IF_REFRESH,
                                Icon_Slot => Action_Slot (Icon_Refresh), Icon_Size => 16);
            BR.Add_Icon_Button (T, "Scan for Services", ID_IF_RESCAN,
                                Icon_Slot => Action_Slot (Icon_Refresh), Icon_Size => 16);
            B.Add_Context_Help
              (T, ID_HELP_INTERFACES_POOL,
               Title => "Default Services",
               Text  => "Choose which app or background service handles each system task." & ASCII.LF
                        & "Background services start automatically when needed and stop "
                        & "when idle so unused features consume zero memory.");
         B.End_Box (T);

         if not V.Model.If_Available then
            B.Begin_Row (T, Spacing => UM.Space_S, Align => B.Align_Center, Width_Growth => B.Fill);
               B.Add_Icon (T, Slot_Empty_If, Edge => 32);
               B.Add_Wrapping_Label
                 (T, "Service catalog unavailable in this session.", B.Muted_Text);
            B.End_Box (T);
         elsif V.Model.If_Total = 0 then
            B.Begin_Row (T, Spacing => UM.Space_S, Align => B.Align_Center, Width_Growth => B.Fill);
               B.Add_Icon (T, Slot_Empty_If, Edge => 32);
               B.Add_Wrapping_Label
                 (T, "No optional service handlers installed yet. Click Scan for Services.", B.Muted_Text);
            B.End_Box (T);
         else
            B.Add_Block
              (T, ID_IF_LIST_BLOCK,
               Width   => B.Expand_Hint (Minimum => 200, Preferred => 480),
               Height  => B.Fixed_Hint (180),
               Scrolls => True);
         end if;
      B.End_Box (T);

      B.Begin_Section (T, "Selected Service");
         if V.Model.If_Selected not in 1 .. V.Model.If_Total then
            B.Add_Wrapping_Label
              (T, "Select a service handler above to view its permissions or set it as default.",
               B.Muted_Text);
         else
            declare
               R       : M.Interface_Offer_Row renames V.Model.If_Rows (V.Model.If_Selected);
               Task_N  : constant String := Friendly_Task_Name (M.Line_Text (R.Contract));
               Hand_N  : constant String := Friendly_Handler_Name (M.Line_Text (R.Program));
               Btn_Lbl : constant String :=
                 (if R.Is_Default then "Default Handler" else "Use as Default");
            begin
               B.Begin_Form (T);
                  B.Begin_Form_Row (T, "Task");
                     B.Add_Label (T, Task_N);
                     B.Add_Context_Help
                       (T, ID_HELP_SERVICE_TECH,
                        Title => Task_N,
                        Text  => "Handled by " & M.Line_Text (R.Program) & "." & ASCII.LF
                                 & "Contract: " & M.Line_Text (R.Contract) & ASCII.LF
                                 & "Identity: " & M.Line_Text (R.Identity)
                                 & " (limit " & Img (R.RAM_Ceiling_MB) & " MiB)");
                  B.End_Box (T);
                  B.Begin_Form_Row (T, "Handler");
                     B.Add_Icon
                       (T, Action_Slot ((if R.Is_Active then Icon_Online else Icon_Offline)), Edge => 20);
                     B.Add_Label (T, Hand_N);
                     B.Add_Badge
                       (T, (if R.Is_Active then "Running" else "Idle"),
                        Tone => (if R.Is_Active then B.Badge_Good else B.Badge_Neutral));
                  B.End_Box (T);
                  B.Begin_Form_Row (T, "Starts", Label_Style => B.Muted_Text);
                     B.Add_Label (T, Friendly_Startup_Label (R.Activation));
                  B.End_Box (T);
                  B.Begin_Form_Row (T, "Permissions", Label_Style => B.Muted_Text);
                     B.Add_Wrapping_Label
                       (T, Friendly_Access_Label (R.Purity, R.Has_Network, R.Zone_Offline));
                  B.End_Box (T);
               B.End_Box (T);
               B.Begin_Action_Bar (T, Trailing => False);
                  B.Add_Button (T, Btn_Lbl, ID_IF_SET_DEFAULT, Enabled => not R.Is_Default);
               B.End_Box (T);
            end;
         end if;
      B.End_Box (T);
   end Build_Interfaces_Tree;

   ---------------------------------------------------------------------------
   --  Custom block painters (wallpaper gallery, display stage, scrollable lists)
   ---------------------------------------------------------------------------
   procedure Paint_Appearance_Blocks
     (V      : in out View_State;
      C      : CuBit.UI.Canvas;
      UI_St  : in out CuBit.UI.State.UI_State;
      Map    : in out CuBit.UI.Controls.Control_Map;
      Full   : CuBit.UI.Rect;
      Damage : CuBit.UI.Rect;
      Colors : CuBit.UI.Theme;
      Action : in out Host_Action)
   is
      Prev_R   : constant CuBit.UI.Rect := B.Bounds (V.Layout_Tree, ID_APPEARANCE_PREV);
      Gal_R    : constant CuBit.UI.Rect := B.Bounds (V.Layout_Tree, ID_WP_GALLERY);
      Bar_R    : constant CuBit.UI.Rect := B.Bounds (V.Layout_Tree, ID_GRAD_BAR);
      Wheel_R  : constant CuBit.UI.Rect := B.Bounds (V.Layout_Tree, ID_COLOR_WHEEL);
      Is_Dark  : constant Boolean := Is_Dark_Theme (Colors);
      Card_Bg  : constant CuBit.UI.Color := (if Is_Dark then 16#232B35# else 16#F2F5F9#);
      Card_Hot : constant CuBit.UI.Color := (if Is_Dark then 16#2E3845# else 16#FFFFFF#);
      Edge_Col : constant CuBit.UI.Color := Card_Edge_Color (Colors);
      Res      : CuBit.UI.Widget_Result;

      procedure Apply_Stop_Color (Col : CuBit.UI.Color) is
         RGB : constant A.RGB_Color := Color_To_RGB (Col);
      begin
         V.Wheel_Synced_RGB := Col;
         if V.Model.Pending_Appearance.Kind = A.Gradient then
            if V.Editing_Stop = 2 then
               V.Model.Pending_Appearance.Custom_Secondary := RGB;
            else
               V.Model.Pending_Appearance.Custom_Primary := RGB;
            end if;
         else
            M.Select_Custom_Solid (V.Model, RGB);
         end if;
      end Apply_Stop_Color;
   begin
      if not CuBit.UI.Is_Empty (Wheel_R) then
         declare
            Block_C   : constant CuBit.UI.Canvas :=
              BR.Clipped_Canvas (C, V.Layout_Tree, ID_COLOR_WHEEL);
            Vis_Wheel : constant CuBit.UI.Rect := CuBit.UI.Clamp_Rect (Block_C, Wheel_R);
            Active_RGB : constant A.RGB_Color :=
              (if V.Model.Pending_Appearance.Kind = A.Gradient and then V.Editing_Stop = 2
               then V.Model.Pending_Appearance.Custom_Secondary
               elsif V.Model.Pending_Appearance.Kind = A.Solid
               then Preset_Solid_RGB (V.Model.Pending_Appearance)
               else V.Model.Pending_Appearance.Custom_Primary);
            Active_Col : constant CuBit.UI.Color := RGB_To_Color (Active_RGB);
         begin
            --  Sync HSV from the active stop whenever external state or stop selection changed.
            if V.Wheel_Part = CW.Part_None and then Active_Col /= V.Wheel_Synced_RGB then
               CW.RGB_To_HSV (Active_Col, V.Wheel_H, V.Wheel_S, V.Wheel_V);
               V.Wheel_Synced_RGB := Active_Col;
            end if;

            if not CuBit.UI.Is_Empty (Vis_Wheel) then
               CuBit.UI.Controls.Add
                 (Map, ID_COLOR_WHEEL, Vis_Wheel,
                  actionDamage     => Full,
                  cursor           => CuBit.UI.Pointer_Default,
                  continuousAction => True);
               CuBit.UI.Controls.Record_Semantic
                 (Map, ID_COLOR_WHEEL, A11y.Role_Region, Vis_Wheel, "Color Picker");
            end if;

            if UI_St.pointer.pressed
              and then CuBit.UI.Point_In_Rect (UI_St.pointer.x, UI_St.pointer.y, Vis_Wheel)
            then
               declare
                  Part       : CW.Picker_Part;
                  Swatch_Idx : Natural;
                  Changed    : Boolean := False;
               begin
                  CW.Hit_Test (Wheel_R, UI_St.pointer.x, UI_St.pointer.y, Part, Swatch_Idx);
                  if Part = CW.Part_Swatch and then Swatch_Idx in Backdrop_Presets'Range then
                     declare
                        Picked : constant CuBit.UI.Color := Backdrop_Presets (Swatch_Idx);
                     begin
                        CW.RGB_To_HSV (Picked, V.Wheel_H, V.Wheel_S, V.Wheel_V);
                        Apply_Stop_Color (Picked);
                        V.Wheel_Part := CW.Part_None;
                        Action := Action_Apply_Page;
                     end;
                  elsif Part in CW.Part_Wheel | CW.Part_Value_Bar then
                     V.Wheel_Part := Part;
                     CW.Apply_Pointer
                       (Wheel_R, Part, UI_St.pointer.x, UI_St.pointer.y,
                        V.Wheel_H, V.Wheel_S, V.Wheel_V, Changed);
                     if Changed then
                        Apply_Stop_Color (CW.HSV_To_RGB (V.Wheel_H, V.Wheel_S, V.Wheel_V));
                     end if;
                  end if;
               end;
            elsif V.Wheel_Part /= CW.Part_None then
               if UI_St.pointer.down then
                  declare
                     Changed : Boolean := False;
                  begin
                     CW.Apply_Pointer
                       (Wheel_R, V.Wheel_Part, UI_St.pointer.x, UI_St.pointer.y,
                        V.Wheel_H, V.Wheel_S, V.Wheel_V, Changed);
                     if Changed then
                        Apply_Stop_Color (CW.HSV_To_RGB (V.Wheel_H, V.Wheel_S, V.Wheel_V));
                     end if;
                  end;
               end if;
               if UI_St.pointer.released or else not UI_St.pointer.down then
                  V.Wheel_Part := CW.Part_None;
                  Action := Action_Apply_Page;
               end if;
            end if;

            CW.Draw (Block_C, Wheel_R, Colors, V.Wheel_H, V.Wheel_S, V.Wheel_V, Backdrop_Presets);
         end;
      else
         V.Wheel_Part := CW.Part_None;
      end if;

      if not CuBit.UI.Is_Empty (Bar_R) and then Bar_R.w > 4 and then Bar_R.h > 4 then
         declare
            Block_C : constant CuBit.UI.Canvas :=
              BR.Clipped_Canvas (C, V.Layout_Tree, ID_GRAD_BAR);
            Inner_B : constant CuBit.UI.Rect := (Bar_R.x + 1, Bar_R.y + 1, Bar_R.w - 2, Bar_R.h - 2);
         begin
            Paint_Gradient_To_Canvas
              (Block_C, Inner_B,
               RGB_To_ARGB (V.Model.Pending_Appearance.Custom_Primary),
               RGB_To_ARGB (V.Model.Pending_Appearance.Custom_Secondary),
               V.Model.Pending_Appearance.Direction);
            CuBit.UI.Stroke_Rect (Block_C, Bar_R, Colors.shadow, Colors.highlight);
         end;
      end if;

      --  Paint live mini-window preview AFTER wheel input so drags reflect with zero lag.
      if not CuBit.UI.Is_Empty (Prev_R) then
         Draw_Appearance_Preview
           (BR.Clipped_Canvas (C, V.Layout_Tree, ID_APPEARANCE_PREV),
            Prev_R, V.Model.Pending_Appearance, Colors);
      end if;

      if not CuBit.UI.Is_Empty (Gal_R) and then Gal_R.w >= 140 and then Gal_R.h >= 96 then
         declare
            Block_C    : constant CuBit.UI.Canvas :=
              BR.Clipped_Canvas (C, V.Layout_Tree, ID_WP_GALLERY);
            SB_W       : constant Positive := 16;
            Pad        : constant Positive := 6;
            Gap        : constant Positive := 6;
            Thumb_H    : constant Positive := 52;
            Foot_H     : constant Positive := 20;
            Card_H     : constant Positive := Thumb_H + Foot_H + 4;
            Row_Pitch  : constant Positive := Card_H + Gap;
            Cols       : constant Positive := (if Gal_R.w >= 460 then 3 else 2);
            Total_Rows : constant Positive := (M.Wallpaper_Count + Cols - 1) / Cols;
            Vis_Rows   : constant Positive :=
              Positive (Integer'Max (1, (Integer (Gal_R.h) - 2 * Pad + Gap) / Row_Pitch));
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
              CuBit.UI.With_Clip (Block_C, (View_R.x + 1, View_R.y + 1,
                                            (if View_R.w > 2 then View_R.w - 2 else 0),
                                            (if View_R.h > 2 then View_R.h - 2 else 0)));
            Sel_Idx    : Natural := M.Selected_Wallpaper_Index (V.Model);
         begin
            if V.Model.Wallpaper_Scroll > Max_Top then
               V.Model.Wallpaper_Scroll := Max_Top;
            end if;
            CuBit.UI.Fill_Rect (Block_C, Gal_R, Colors.field);

            for Row_Off in 0 .. Vis_Rows loop
               declare
                  Grid_Row : constant Natural := V.Model.Wallpaper_Scroll + Row_Off;
                  Card_Y   : constant Natural := Gal_R.y + Pad + Row_Off * Row_Pitch;
               begin
                  exit when Grid_Row >= Total_Rows;
                  exit when Row_Off > 0 and then Card_Y >= Gal_R.y + Gal_R.h - 4;
                  for Col in 0 .. Cols - 1 loop
                     declare
                        Idx       : constant Natural := Grid_Row * Cols + Col + 1;
                        Card_X    : constant Natural := Gal_R.x + Pad + Col * (Card_W + Gap);
                        Card_R    : constant CuBit.UI.Rect := (Card_X, Card_Y, Card_W, Card_H);
                        Vis_Card  : constant CuBit.UI.Rect := CuBit.UI.Clamp_Rect (Gal_Clip, Card_R);
                        Thumb_R   : constant CuBit.UI.Rect :=
                          (Card_X + 2, Card_Y + 2,
                           (if Card_W > 4 then Card_W - 4 else 0), Thumb_H);
                        Foot_R    : constant CuBit.UI.Rect :=
                          (Card_X + 1, Card_Y + 2 + Thumb_H,
                           (if Card_W > 2 then Card_W - 2 else 0),
                           (if Card_H > Thumb_H + 3 then Card_H - Thumb_H - 3 else 0));
                        CID       : CuBit.UI.Controls.Control_ID;
                        Card_Res  : CuBit.UI.Widget_Result;
                        Is_Chosen : Boolean;
                        Rim_Col, Foot_Bg, Foot_Ink : CuBit.UI.Color;
                     begin
                        exit when Idx > M.Wallpaper_Count;
                        declare
                           Lbl : constant String := M.Wallpaper_Label (M.Wallpaper_Index (Idx));
                        begin
                           CID := CuBit.UI.Controls.Control_ID
                             (Natural (ID_WP_ITEM_FIRST) + Idx - 1);
                           if not CuBit.UI.Is_Empty (Vis_Card) then
                              CuBit.UI.Controls.Add (Map, CID, Vis_Card, Damage);
                              Card_Res := CuBit.UI.State.Button
                                (UI_St, CuBit.UI.Controls.Bounds (Map, CID),
                                 CuBit.UI.State.Widget_ID (CID));
                              if Card_Res.activated then
                                 CuBit.UI.State.Request_Followup_Render (UI_St);
                                 M.Select_Wallpaper (V.Model, M.Wallpaper_Index (Idx));
                                 Sel_Idx := Idx;
                                 Action := Action_Apply_Page;
                              end if;
                              CuBit.UI.Controls.Record_Semantic
                                (Map, CID, A11y.Role_Button, Vis_Card, Lbl,
                                 state => (Selected => Idx = Sel_Idx, others => False));
                           else
                              Card_Res := (others => False);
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
                                 Lbl_W : constant Natural := CuBit.UI.UI_Text_Width (Lbl);
                                 Lbl_X : constant Natural :=
                                   Foot_R.x + (if Foot_R.w > Lbl_W + 8 then (Foot_R.w - Lbl_W) / 2 else 4);
                                 Lbl_Y : constant Natural := Center_Y (Foot_R);
                              begin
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
                     end;
                  end loop;
               end;
            end loop;

            if Need_SB then
               W.Vertical_Scrollbar
                 (Block_C, UI_St, Map, ID_WP_SCROLL,
                  (Gal_R.x + Gal_R.w - SB_W - 1, Gal_R.y + 1, SB_W, Gal_R.h - 2),
                  Damage, Colors, 0, Max_Top, V.Model.Wallpaper_Scroll, Res,
                  PageSize => Vis_Rows, WheelArea => Gal_R, WheelStep => 1);
            end if;
            CuBit.UI.Stroke_Rect (Block_C, Gal_R, Colors.shadow, Colors.highlight);
         end;
      end if;
   end Paint_Appearance_Blocks;

   procedure Paint_Display_Blocks
     (V      : in out View_State;
      C      : CuBit.UI.Canvas;
      UI_St  : in out CuBit.UI.State.UI_State;
      Map    : in out CuBit.UI.Controls.Control_Map;
      Full   : CuBit.UI.Rect;
      Damage : CuBit.UI.Rect;
      Colors : CuBit.UI.Theme)
   is
      package DG renames CuBit.Display_Geometry;
      package DL renames CuBit.Display_Layouts;
      use type DL.Named_Display_ID;
      Stage_R  : constant CuBit.UI.Rect := B.Bounds (V.Layout_Tree, ID_ARRANGEMENT_STAGE);
      List_R   : constant CuBit.UI.Rect := B.Bounds (V.Layout_Tree, ID_SCENE_LIST_BLOCK);
      Is_Dark  : constant Boolean := Is_Dark_Theme (Colors);
      Edge_Col : constant CuBit.UI.Color := Card_Edge_Color (Colors);
      Hi_Col   : constant CuBit.UI.Color := Card_Highlight_Color (Colors);
      Stage_Bg : constant CuBit.UI.Color := (if Is_Dark then 16#141A22# else 16#D4DCE6#);
      Idle_Top : constant CuBit.UI.Color := (if Is_Dark then 16#3A485B# else 16#6B7E94#);
      Idle_Bot : constant CuBit.UI.Color := (if Is_Dark then 16#2A3646# else 16#526478#);
      Has_Live : constant Boolean :=
        V.Model.Display_Live_Available and then V.Model.Pending_Layout.Count > 0;
      Res      : CuBit.UI.Widget_Result;

      function Make_Primary_Btn_Rect (Tile : CuBit.UI.Rect) return CuBit.UI.Rect is
         BW : constant Natural := W.Button_Width ("Make Primary");
         BH : constant Natural := UM.Compact_Row_Height;
      begin
         if Tile.w < BW + 8 or else Tile.h < BH + 38 then
            return (0, 0, 0, 0);
         end if;
         return (x => Tile.x + 6, y => Tile.y + Tile.h - BH - 5, w => BW, h => BH);
      end Make_Primary_Btn_Rect;
   begin
      if not CuBit.UI.Is_Empty (Stage_R) then
         declare
            Clip      : constant CuBit.UI.Canvas :=
              BR.Clipped_Canvas (C, V.Layout_Tree, ID_ARRANGEMENT_STAGE);
            Vis_Stage : constant CuBit.UI.Rect := CuBit.UI.Clamp_Rect (Clip, Stage_R);
         begin
            if not CuBit.UI.Is_Empty (Vis_Stage) then
               CuBit.UI.Controls.Add
                 (Map, ID_ARRANGEMENT_STAGE, Vis_Stage,
                  actionDamage     => Full,
                  cursor           => CuBit.UI.Pointer_Default,
                  continuousAction => True);
               CuBit.UI.Controls.Record_Semantic
                 (Map, ID_ARRANGEMENT_STAGE, A11y.Role_Region, Vis_Stage,
                  "Display Arrangement Stage");
            end if;

            if Has_Live and then not V.Model.Pending_Mirror then
               if UI_St.pointer.pressed
                 and then CuBit.UI.Point_In_Rect (UI_St.pointer.x, UI_St.pointer.y, Vis_Stage)
               then
                  for I in 1 .. V.Model.Pending_Layout.Count loop
                     declare
                        TR   : constant CuBit.UI.Rect := Tile_Rect (V, Stage_R, I);
                        Is_P : constant Boolean :=
                          V.Model.Pending_Layout.Items (I).Display = V.Model.Pending_Primary;
                        BR_R : constant CuBit.UI.Rect :=
                          (if not Is_P and then V.Model.Pending_Layout.Count > 1
                           then Make_Primary_Btn_Rect (TR)
                           else (0, 0, 0, 0));
                     begin
                        if not CuBit.UI.Is_Empty (BR_R)
                          and then CuBit.UI.Point_In_Rect (UI_St.pointer.x, UI_St.pointer.y, BR_R)
                        then
                           --  Let the in-tile "Make Primary" button take this click cleanly.
                           M.Select_Display (V.Model, I);
                           V.Dragging_Display := False;
                           exit;
                        elsif CuBit.UI.Point_In_Rect (UI_St.pointer.x, UI_St.pointer.y, TR) then
                           M.Select_Display (V.Model, I);
                           V.Drag_Original    := V.Model.Pending_Layout;
                           V.Drag_Transform   := Project_Layout (V.Model.Pending_Layout, Stage_R);
                           V.Drag_Start_X     := Integer (UI_St.pointer.x);
                           V.Drag_Start_Y     := Integer (UI_St.pointer.y);
                           V.Dragging_Display := V.Model.Pending_Layout.Count > 1;
                           exit;
                        end if;
                     end;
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

            CuBit.UI.Fill_Rect (Clip, Stage_R, Stage_Bg);
            CuBit.UI.Stroke_Rect (Clip, Stage_R, Edge_Col, Hi_Col);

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
               declare
                  R      : constant CuBit.UI.Rect := Tile_Rect (V, Stage_R, 1);
                  G1     : DG.Output renames V.Model.Pending_Layout.Items (1).Geometry;
                  T1     : constant String := "Display 1 + 2";
                  T2     : constant String :=
                    "Mirrored (" & Img (Natural (G1.Width)) & "x" & Img (Natural (G1.Height)) & ")";
                  Back_R : constant CuBit.UI.Rect := (R.x + 6, R.y + 6, R.w, R.h);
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
                     CuBit.UI.Draw_Emphasis_Text_Transparent (TClip, R.x + 8, TY, T1, Colors.selectionText);
                     if R.h >= 46 then
                        CuBit.UI.Draw_UI_Text_Transparent (TClip, R.x + 8, TY + 18, T2, Colors.selectionText);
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
                     TY     : constant Natural :=
                       (if Is_P then R.y + Primary_Bar_Inset + Primary_Bar_Height + 6
                        else R.y + 6);
                  begin
                     CuBit.UI.Fill_Vertical_Gradient (Clip, R, Top_C, Bot_C);
                     CuBit.UI.Stroke_Rect
                       (Clip, R, (if Chosen then Colors.highlight else Colors.face), Colors.shadow);
                     if Chosen and then R.w > 4 and then R.h > 4 then
                        CuBit.UI.Stroke_Rect
                          (Clip, (R.x + 1, R.y + 1, R.w - 2, R.h - 2), Colors.accent, Colors.accent);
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
                     elsif not Is_P and then V.Model.Pending_Layout.Count > 1
                       and then not V.Dragging_Display
                     then
                        declare
                           Btn_R   : constant CuBit.UI.Rect := Make_Primary_Btn_Rect (R);
                           Btn_Vis : constant CuBit.UI.Rect := CuBit.UI.Clamp_Rect (Clip, Btn_R);
                           Btn_Res : CuBit.UI.Widget_Result;
                        begin
                           if not CuBit.UI.Is_Empty (Btn_Vis) and then I <= 4 then
                              W.Button
                                (Clip, UI_St, Map,
                                 CuBit.UI.Controls.Control_ID (Natural (ID_DISP_MAKE_PRIM) + I - 1),
                                 Btn_R, Damage, Colors, "Make Primary", Btn_Res);
                              if Btn_Res.activated then
                                 M.Select_Display (V.Model, I);
                                 M.Make_Selected_Primary (V.Model);
                              end if;
                           end if;
                        end;
                     end if;
                  end;
               end loop;
            end if;
         end;
      end if;

      --  Render per-output hardware Resolution & Refresh Rate list (ID_MODE_LIST_BLOCK)
      declare
         Mode_R : constant CuBit.UI.Rect := B.Bounds (V.Layout_Tree, ID_MODE_LIST_BLOCK);
      begin
         if not CuBit.UI.Is_Empty (Mode_R) and then V.Model.Mode_Total > 0 then
            declare
               Block_C   : constant CuBit.UI.Canvas :=
                 BR.Clipped_Canvas (C, V.Layout_Tree, ID_MODE_LIST_BLOCK);
               Row_H     : constant Positive := 24;
               Inner_R   : constant CuBit.UI.Rect :=
                 (Mode_R.x + 1, Mode_R.y + 1,
                  (if Mode_R.w > 2 then Mode_R.w - 2 else 0),
                  (if Mode_R.h > 2 then Mode_R.h - 2 else 0));
               Total_Rows : constant Positive := V.Model.Mode_Total + 1;
               Vis_Rows  : constant Positive :=
                 Positive (Integer'Min (24, Integer'Max (1, Inner_R.h / Row_H)));
               Max_Top   : constant Natural :=
                 (if Total_Rows > Vis_Rows then Total_Rows - Vis_Rows else 0);
               Need_SB   : constant Boolean := Total_Rows > Vis_Rows;
               SB_W      : constant Natural := (if Need_SB then 16 else 0);
               List_W    : constant Natural :=
                 (if Inner_R.w > SB_W + 2 then Inner_R.w - SB_W else Inner_R.w);
            begin
               CuBit.UI.Draw_Sunken_Box (Block_C, Mode_R, Colors.field, Colors);
               if V.Model.Mode_Scroll > Max_Top then
                  V.Model.Mode_Scroll := Max_Top;
               end if;
               for Row in 0 .. Vis_Rows - 1 loop
                  declare
                     --  Idx 0 = Auto (Best Admitted); 1..Mode_Total = EDID modes
                     Idx     : constant Natural := V.Model.Mode_Scroll + Row;
                     RY      : constant Natural := Inner_R.y + Row * Row_H;
                     Row_R   : constant CuBit.UI.Rect := (Inner_R.x, RY, List_W, Row_H);
                     Vis_Row : constant CuBit.UI.Rect := CuBit.UI.Clamp_Rect (Block_C, Row_R);
                     Cur_Sel : Natural := V.Model.Mode_Selected;
                  begin
                     exit when Idx > V.Model.Mode_Total or else RY + Row_H > Inner_R.y + Inner_R.h;
                     if not CuBit.UI.Is_Empty (Vis_Row) then
                        declare
                           Label : constant String :=
                             (if Idx = 0 then M.Auto_Mode_Label (V.Model)
                              else M.Mode_Row_Label
                                (V.Model.Mode_Rows (Idx),
                                 Is_Saved => (not V.Model.Mode_Saved_Auto
                                              and then Idx = V.Model.Mode_Saved)));
                           Can_Pick : constant Boolean := M.Mode_Row_Selectable (V.Model, Idx);
                        begin
                           if Can_Pick then
                              W.List_Item
                                (Block_C, UI_St, Map,
                                 CuBit.UI.Controls.Control_ID (Natural (ID_MODE_ITEM_FIRST) + Row),
                                 Row_R, Damage, Colors,
                                 Label,
                                 ItemIndex => Idx, SelectedIndex => Cur_Sel,
                                 Result => Res);
                              if Res.activated then
                                 V.Model.Mode_Selected := Idx;
                              end if;
                           else
                              W.Label
                                (Block_C,
                                 (Row_R.x + 8, Row_R.y + 2,
                                  (if Row_R.w > 16 then Row_R.w - 16 else Row_R.w),
                                  (if Row_R.h > 4 then Row_R.h - 4 else Row_R.h)),
                                 Colors, Label, muted => True);
                           end if;
                        end;
                     end if;
                  end;
               end loop;
               if Need_SB then
                  W.Vertical_Scrollbar
                    (Block_C, UI_St, Map, ID_MODE_SCROLL,
                     (Inner_R.x + List_W, Inner_R.y, SB_W, Inner_R.h),
                     Damage, Colors, 0, Max_Top, V.Model.Mode_Scroll, Res,
                     PageSize => Vis_Rows, WheelArea => Mode_R, WheelStep => 1);
               end if;
            end;
         end if;
      end;

      if not CuBit.UI.Is_Empty (List_R) and then V.Model.Scene_Total > 0 then
         declare
            Block_C  : constant CuBit.UI.Canvas :=
              BR.Clipped_Canvas (C, V.Layout_Tree, ID_SCENE_LIST_BLOCK);
            Row_H    : constant Positive := 24;
            Inner_R  : constant CuBit.UI.Rect :=
              (List_R.x + 1, List_R.y + 1,
               (if List_R.w > 2 then List_R.w - 2 else 0),
               (if List_R.h > 2 then List_R.h - 2 else 0));
            Vis_Rows : constant Positive := Positive (Integer'Max (1, Inner_R.h / Row_H));
            Max_Top  : constant Natural :=
              (if V.Model.Scene_Total > Vis_Rows then V.Model.Scene_Total - Vis_Rows else 0);
            Need_SB  : constant Boolean := V.Model.Scene_Total > Vis_Rows;
            SB_W     : constant Natural := (if Need_SB then 16 else 0);
            List_W   : constant Natural := (if Inner_R.w > SB_W + 2 then Inner_R.w - SB_W else Inner_R.w);
         begin
            CuBit.UI.Draw_Sunken_Box (Block_C, List_R, Colors.field, Colors);
            if V.Model.Scene_Scroll > Max_Top then
               V.Model.Scene_Scroll := Max_Top;
            end if;
            for Row in 0 .. Vis_Rows - 1 loop
               declare
                  Idx     : constant Natural := V.Model.Scene_Scroll + Row + 1;
                  RY      : constant Natural := Inner_R.y + Row * Row_H;
                  Row_R   : constant CuBit.UI.Rect := (Inner_R.x, RY, List_W, Row_H);
                  Vis_Row : constant CuBit.UI.Rect := CuBit.UI.Clamp_Rect (Block_C, Row_R);
                  Cur_Sel : Natural :=
                    (if V.Model.Scene_Selected > 0 then V.Model.Scene_Selected - 1 else Natural'Last);
               begin
                  exit when Idx > V.Model.Scene_Total or else RY + Row_H > Inner_R.y + Inner_R.h;
                  if not CuBit.UI.Is_Empty (Vis_Row) then
                     W.List_Item
                       (Block_C, UI_St, Map,
                        CuBit.UI.Controls.Control_ID (Natural (ID_SCENE_ITEM_FIRST) + Row),
                        Row_R, Damage, Colors,
                        M.Scene_Row_Label (V.Model.Scene_Rows (Idx)),
                        ItemIndex => Idx - 1, SelectedIndex => Cur_Sel, Result => Res);
                     if Res.activated then
                        V.Model.Scene_Selected := Idx;
                     end if;
                  end if;
               end;
            end loop;
            if Need_SB then
               W.Vertical_Scrollbar
                 (Block_C, UI_St, Map, ID_SCENE_SCROLL,
                  (Inner_R.x + List_W, Inner_R.y, SB_W, Inner_R.h),
                  Damage, Colors, 0, Max_Top, V.Model.Scene_Scroll, Res,
                  PageSize => Vis_Rows, WheelArea => List_R, WheelStep => 1);
            end if;
         end;
      end if;
   end Paint_Display_Blocks;

   procedure Paint_Region_Blocks
     (V      : in out View_State;
      C      : CuBit.UI.Canvas;
      UI_St  : in out CuBit.UI.State.UI_State;
      Map    : in out CuBit.UI.Controls.Control_Map;
      Damage : CuBit.UI.Rect;
      Colors : CuBit.UI.Theme;
      Action : in out Host_Action)
   is
      List_R : constant CuBit.UI.Rect := B.Bounds (V.Layout_Tree, ID_ZONE_LIST_BLOCK);
      Res    : CuBit.UI.Widget_Result;
   begin
      if CuBit.UI.Is_Empty (List_R) then
         return;
      end if;
      declare
         Block_C  : constant CuBit.UI.Canvas :=
           BR.Clipped_Canvas (C, V.Layout_Tree, ID_ZONE_LIST_BLOCK);
         Row_H    : constant Positive := 22;
         Inner_R  : constant CuBit.UI.Rect :=
           (List_R.x + 1, List_R.y + 1,
            (if List_R.w > 2 then List_R.w - 2 else 0),
            (if List_R.h > 2 then List_R.h - 2 else 0));
         SB_W     : constant Positive := 16;
         Total    : constant Natural := M.Filtered_Zone_Count (V.Model);
         Vis_Rows : constant Positive := Positive (Integer'Max (1, Inner_R.h / Row_H));
         Max_Top  : constant Natural := (if Total > Vis_Rows then Total - Vis_Rows else 0);
         Sel_Pos  : constant Natural := M.Filtered_Zone_Position (V.Model, V.Model.Pending_Zone);
      begin
         CuBit.UI.Draw_Sunken_Box (Block_C, List_R, Colors.field, Colors);
         if V.Model.Zone_Scroll > Max_Top then
            V.Model.Zone_Scroll := Max_Top;
         end if;
         if Total = 0 then
            W.Label (Block_C, (Inner_R.x + 6, Inner_R.y + 4, (if Inner_R.w > 12 then Inner_R.w - 12 else 0), 22), Colors,
                     "No matching IANA time zones", Muted => True);
         else
            for Line in 0 .. Vis_Rows - 1 loop
               declare
                  Pos_Idx : constant Natural := V.Model.Zone_Scroll + Line + 1;
                  Row_R   : constant CuBit.UI.Rect :=
                    (Inner_R.x, Inner_R.y + Line * Row_H,
                     (if Inner_R.w > SB_W then Inner_R.w - SB_W else Inner_R.w), Row_H);
                  Vis_Row : constant CuBit.UI.Rect := CuBit.UI.Clamp_Rect (Block_C, Row_R);
                  Cur_Sel : Natural := (if Sel_Pos > 0 then Sel_Pos - 1 else Natural'Last);
                  Zone    : Time_Zones.Time_Zone;
               begin
                  exit when Pos_Idx > Total or else Line >= 32;
                  if not CuBit.UI.Is_Empty (Vis_Row) then
                     Zone := M.Filtered_Zone_At (V.Model, Pos_Idx);
                     W.List_Item
                       (Block_C, UI_St, Map,
                        CuBit.UI.Controls.Control_ID (Natural (ID_ZONE_ITEM_FIRST) + Line),
                        Row_R, Damage, Colors,
                        Time_Zones.Name (Zone),
                        ItemIndex => Pos_Idx - 1, SelectedIndex => Cur_Sel, Result => Res);
                     if Res.activated then
                        V.Model.Pending_Zone := Zone;
                        Action := Action_Apply_Page;
                     end if;
                  end if;
               end;
            end loop;
            if Inner_R.w > SB_W + 2 then
               W.Vertical_Scrollbar
                 (Block_C, UI_St, Map, ID_ZONE_SCROLL,
                  (Inner_R.x + Inner_R.w - SB_W, Inner_R.y, SB_W, Inner_R.h),
                  Damage, Colors, 0, Max_Top, V.Model.Zone_Scroll, Res,
                  PageSize => Vis_Rows, WheelArea => List_R, WheelStep => 3);
            end if;
         end if;
      end;
   end Paint_Region_Blocks;

   procedure Draw_Star_Glyph
     (V       : in out View_State;
      C       : CuBit.UI.Canvas;
      Cell    : CuBit.UI.Rect;
      Starred : Boolean)
   is
      Edge : constant Positive := 16;
      OX   : constant Natural := Cell.x + (if Cell.w > Edge then (Cell.w - Edge) / 2 else 0);
      OY   : constant Natural := Cell.y + (if Cell.h > Edge then (Cell.h - Edge) / 2 else 0);
      Slot : constant Action_Icon_Kind := (if Starred then Icon_Star_On else Icon_Star_Off);
   begin
      if I.Is_Loaded (V.Action_Icons (Slot)) then
         I.Draw_Icon (C, (OX, OY, Edge, Edge), V.Action_Icons (Slot), Use_Tint => False);
      end if;
   end Draw_Star_Glyph;

   procedure Paint_System_Blocks
     (V      : in out View_State;
      C      : CuBit.UI.Canvas;
      UI_St  : in out CuBit.UI.State.UI_State;
      Map    : in out CuBit.UI.Controls.Control_Map;
      Damage : CuBit.UI.Rect;
      Colors : CuBit.UI.Theme;
      Action : in out Host_Action)
   is
      List_R : constant CuBit.UI.Rect := B.Bounds (V.Layout_Tree, ID_SNAP_LIST_BLOCK);
      Res    : CuBit.UI.Widget_Result;
   begin
      if CuBit.UI.Is_Empty (List_R) or else not V.Model.Snap_Available or else V.Model.Snap_Total = 0 then
         return;
      end if;
      declare
         Block_C    : constant CuBit.UI.Canvas :=
           BR.Clipped_Canvas (C, V.Layout_Tree, ID_SNAP_LIST_BLOCK);
         Row_H      : constant Positive := 24;
         Star_Col_W : constant Positive := 28;
         Inner_R    : constant CuBit.UI.Rect :=
           (List_R.x + 1, List_R.y + 1,
            (if List_R.w > 2 then List_R.w - 2 else 0),
            (if List_R.h > 2 then List_R.h - 2 else 0));
         SB_W       : constant Positive := 16;
         Content_W  : constant Natural :=
           (if Inner_R.w > SB_W then Inner_R.w - SB_W else Inner_R.w);
         Label_W    : constant Natural :=
           (if Content_W > Star_Col_W then Content_W - Star_Col_W else 0);
         Vis_Rows   : constant Positive := Positive (Integer'Max (1, Inner_R.h / Row_H));
         Max_Top    : constant Natural :=
           (if V.Model.Snap_Total > Vis_Rows then V.Model.Snap_Total - Vis_Rows else 0);
      begin
         CuBit.UI.Draw_Sunken_Box (Block_C, List_R, Colors.field, Colors);
         if V.Model.Snap_Scroll > Max_Top then
            V.Model.Snap_Scroll := Max_Top;
         end if;
         for Line in 0 .. Vis_Rows - 1 loop
            declare
               Idx      : constant Natural := V.Model.Snap_Scroll + Line + 1;
               RY       : constant Natural := Inner_R.y + Line * Row_H;
               Star_R   : constant CuBit.UI.Rect := (Inner_R.x, RY, Star_Col_W, Row_H);
               Vis_Star : constant CuBit.UI.Rect := CuBit.UI.Clamp_Rect (Block_C, Star_R);
               Label_R  : constant CuBit.UI.Rect := (Inner_R.x + Star_Col_W, RY, Label_W, Row_H);
               Vis_Lbl  : constant CuBit.UI.Rect := CuBit.UI.Clamp_Rect (Block_C, Label_R);
               Is_Sel   : constant Boolean := V.Model.Snap_Selected = Idx;
               Cur_Sel  : Natural :=
                 (if V.Model.Snap_Selected > 0 then V.Model.Snap_Selected - 1 else Natural'Last);
               Star_ID  : constant CuBit.UI.Controls.Control_ID :=
                 CuBit.UI.Controls.Control_ID (Natural (ID_SNAP_STAR_FIRST) + Line);
               Star_Res : CuBit.UI.Widget_Result := (others => False);
            begin
               exit when Idx > V.Model.Snap_Total or else Line >= 24;
               if not CuBit.UI.Is_Empty (Vis_Star) then
                  declare
                     Row : M.Snap_Row renames V.Model.Snap_Rows (Idx);
                     A11y_Name : constant String :=
                       (if Row.Starred then "Unstar snapshot #" else "Star snapshot #")
                       & Img (Row.Number);
                  begin
                     if V.Model.Snap_Control then
                        CuBit.UI.Controls.Add (Map, Star_ID, Vis_Star, Damage);
                        Star_Res := CuBit.UI.State.Button
                          (UI_St, CuBit.UI.Controls.Bounds (Map, Star_ID),
                           CuBit.UI.State.Widget_ID (Star_ID));
                        CuBit.UI.Controls.Record_Semantic
                          (Map, Star_ID, A11y.Role_Button, Vis_Star, A11y_Name,
                           state => (Selected => Row.Starred, others => False));
                        TT.Set
                          (V.Tips, Star_ID,
                           (if Row.Starred then "Unstar snapshot"
                            else "Star snapshot to protect from pruning"));
                        if Star_Res.activated then
                           CuBit.UI.State.Request_Followup_Render (UI_St);
                           V.Model.Snap_Selected := Idx;
                           V.Model.Snap_Busy := True;
                           Action := Action_Snapshot_Star;
                        end if;
                     end if;
                     CuBit.UI.Fill_Rect
                       (Block_C, Star_R,
                        (if Is_Sel then Colors.selection
                         elsif Star_Res.hot then Colors.panel
                         else Colors.field));
                     Draw_Star_Glyph (V, Block_C, Star_R, Starred => Row.Starred);
                  end;
               end if;
               if not CuBit.UI.Is_Empty (Vis_Lbl) and then Label_W > 0 then
                  W.List_Item
                    (Block_C, UI_St, Map,
                     CuBit.UI.Controls.Control_ID (Natural (ID_SNAP_ITEM_FIRST) + Line),
                     Label_R, Damage, Colors,
                     M.Line_Text (V.Model.Snap_Rows (Idx).Label),
                     ItemIndex => Idx - 1, SelectedIndex => Cur_Sel, Result => Res);
                  if Res.activated then
                     V.Model.Snap_Selected := Idx;
                  end if;
               end if;
            end;
         end loop;
         if Inner_R.w > SB_W + 2 then
            W.Vertical_Scrollbar
              (Block_C, UI_St, Map, ID_SNAP_SCROLL,
               (Inner_R.x + Inner_R.w - SB_W, Inner_R.y, SB_W, Inner_R.h),
               Damage, Colors, 0, Max_Top, V.Model.Snap_Scroll, Res,
               PageSize => Vis_Rows, WheelArea => List_R, WheelStep => 3);
         end if;
      end;
   end Paint_System_Blocks;

   procedure Paint_Interfaces_Blocks
     (V      : in out View_State;
      C      : CuBit.UI.Canvas;
      UI_St  : in out CuBit.UI.State.UI_State;
      Map    : in out CuBit.UI.Controls.Control_Map;
      Damage : CuBit.UI.Rect;
      Colors : CuBit.UI.Theme)
   is
      List_R : constant CuBit.UI.Rect := B.Bounds (V.Layout_Tree, ID_IF_LIST_BLOCK);
      Res    : CuBit.UI.Widget_Result;
   begin
      if CuBit.UI.Is_Empty (List_R) or else not V.Model.If_Available or else V.Model.If_Total = 0 then
         return;
      end if;
      declare
         Block_C  : constant CuBit.UI.Canvas :=
           BR.Clipped_Canvas (C, V.Layout_Tree, ID_IF_LIST_BLOCK);
         Row_H    : constant Positive := 24;
         Inner_R  : constant CuBit.UI.Rect :=
           (List_R.x + 1, List_R.y + 1,
            (if List_R.w > 2 then List_R.w - 2 else 0),
            (if List_R.h > 2 then List_R.h - 2 else 0));
         SB_W     : constant Positive := 16;
         Vis_Rows : constant Positive := Positive (Integer'Max (1, Inner_R.h / Row_H));
         Max_Top  : constant Natural :=
           (if V.Model.If_Total > Vis_Rows then V.Model.If_Total - Vis_Rows else 0);
      begin
         CuBit.UI.Draw_Sunken_Box (Block_C, List_R, Colors.field, Colors);
         if V.Model.If_Scroll > Max_Top then
            V.Model.If_Scroll := Max_Top;
         end if;
         for Line in 0 .. Vis_Rows - 1 loop
            declare
               Idx     : constant Natural := V.Model.If_Scroll + Line + 1;
               Row_R   : constant CuBit.UI.Rect :=
                 (Inner_R.x, Inner_R.y + Line * Row_H,
                  (if Inner_R.w > SB_W then Inner_R.w - SB_W else Inner_R.w), Row_H);
               Vis_Row : constant CuBit.UI.Rect := CuBit.UI.Clamp_Rect (Block_C, Row_R);
               Cur_Sel : Natural :=
                 (if V.Model.If_Selected > 0 then V.Model.If_Selected - 1 else Natural'Last);
            begin
               exit when Idx > V.Model.If_Total or else Line >= 32;
               if not CuBit.UI.Is_Empty (Vis_Row) then
                  declare
                     R      : M.Interface_Offer_Row renames V.Model.If_Rows (Idx);
                     Task_N : constant String := Friendly_Task_Name (M.Line_Text (R.Contract));
                     Hand_N : constant String := Friendly_Handler_Name (M.Line_Text (R.Program));
                     Tag_S  : constant String := (if R.Is_Default then "  [Default]" else "");
                     Row_T  : constant String := Task_N & "  --  " & Hand_N & Tag_S;
                  begin
                     W.List_Item
                       (Block_C, UI_St, Map,
                        CuBit.UI.Controls.Control_ID (Natural (ID_IF_ITEM_FIRST) + Line),
                        Row_R, Damage, Colors, Row_T,
                        ItemIndex => Idx - 1, SelectedIndex => Cur_Sel, Result => Res);
                     if Res.activated then
                        V.Model.If_Selected := Idx;
                     end if;
                  end;
               end if;
            end;
         end loop;
         if Inner_R.w > SB_W + 2 then
            W.Vertical_Scrollbar
              (Block_C, UI_St, Map, ID_IF_SCROLL,
               (Inner_R.x + Inner_R.w - SB_W, Inner_R.y, SB_W, Inner_R.h),
               Damage, Colors, 0, Max_Top, V.Model.If_Scroll, Res,
               PageSize => Vis_Rows, WheelArea => List_R, WheelStep => 2);
         end if;
      end;
   end Paint_Interfaces_Blocks;

   procedure Paint_Bluetooth_Blocks
     (V      : in out View_State;
      C      : CuBit.UI.Canvas;
      UI_St  : in out CuBit.UI.State.UI_State;
      Map    : in out CuBit.UI.Controls.Control_Map;
      Damage : CuBit.UI.Rect;
      Colors : CuBit.UI.Theme)
   is
      Box_R : constant CuBit.UI.Rect := B.Bounds (V.Layout_Tree, ID_BT_TABLE_BLOCK);
      Res   : CuBit.UI.Widget_Result;
   begin
      V.BT_Hovered_Row := 0;
      if CuBit.UI.Is_Empty (Box_R) or else not V.Model.BT.Available or else V.Model.BT.Total = 0 then
         return;
      end if;
      declare
         Block_C  : constant CuBit.UI.Canvas :=
           BR.Clipped_Canvas (C, V.Layout_Tree, ID_BT_TABLE_BLOCK);
         Inner_R  : constant CuBit.UI.Rect :=
           (Box_R.x + 1, Box_R.y + 1,
            (if Box_R.w > 2 then Box_R.w - 2 else 0),
            (if Box_R.h > 2 then Box_R.h - 2 else 0));
         Hdr_H    : constant Positive := 22;
         Row_H    : constant Positive := 22;
         SB_W     : constant Positive := 16;
         Body_H   : constant Natural :=
           (if Inner_R.h > Hdr_H then Inner_R.h - Hdr_H else 0);
         Vis_Rows : constant Positive := Positive (Integer'Max (1, Body_H / Row_H));
         Need_SB  : constant Boolean := V.Model.BT.Total > Vis_Rows;
         SB_Room  : constant Natural := (if Need_SB and then Inner_R.w > SB_W + 2 then SB_W else 0);
         Max_Top  : constant Natural :=
           (if V.Model.BT.Total > Vis_Rows then V.Model.BT.Total - Vis_Rows else 0);
         Hdr_R    : constant CuBit.UI.Rect := (Inner_R.x, Inner_R.y, Inner_R.w, Hdr_H);
         Rows_W   : constant Natural :=
           (if Inner_R.w > SB_Room then Inner_R.w - SB_Room else 0);
         Rows_R   : constant CuBit.UI.Rect := (Inner_R.x, Inner_R.y + Hdr_H, Rows_W, Body_H);
         Right_F  : constant Tables.Column_Flags := [3 => True, 4 => True, others => False];

         function Col_Title (Col : Tables.Column_Index) return String is
           (case Col is
              when 1      => "Name",
              when 2      => "Type",
              when 3      => "Battery",
              when 4      => "Signal",
              when others => "Status");
         procedure Draw_Hdr is new Tables.Columns_Header (Col_Title);
      begin
         if Inner_R.w < 24 or else Body_H < Row_H then
            return;
         end if;
         CuBit.UI.Draw_Sunken_Box (Block_C, Box_R, Colors.field, Colors);
         V.BT_Visible_Rows := Vis_Rows;
         if V.Model.BT.Scroll > Max_Top then
            V.Model.BT.Scroll := Max_Top;
         end if;

         Draw_Hdr
           (Block_C, UI_St, Map, ID_BT_COLS_BASE, Hdr_R, Damage, Colors,
            V.BT_Cols, Scrollbar_Room => SB_Room, Right_Aligned => Right_F,
            Tips => V.Tips'Unchecked_Access);

         declare
            Vis_Rows_R : constant CuBit.UI.Rect := CuBit.UI.Clamp_Rect (Block_C, Rows_R);
         begin
            if not CuBit.UI.Is_Empty (Vis_Rows_R) then
               CuBit.UI.Controls.Add_Surface (Map, ID_BT_TABLE_SURF, Vis_Rows_R);
               if CuBit.UI.Point_In_Rect (UI_St.pointer.x, UI_St.pointer.y, Vis_Rows_R)
                 and then UI_St.pointer.y >= Rows_R.y
               then
                  declare
                     Line : constant Natural := (UI_St.pointer.y - Rows_R.y) / Row_H;
                     Idx  : constant Natural := V.Model.BT.Scroll + Line + 1;
                  begin
                     if Idx in 1 .. V.Model.BT.Total then
                        V.BT_Hovered_Row := Idx;
                        if UI_St.pointer.pressed and then not MD.Is_Open (V.Help_Dialog) then
                           V.Model.BT.Selected := Idx;
                        end if;
                     end if;
                  end;
               end if;
            end if;
         end;

         for Line in 0 .. Vis_Rows - 1 loop
            declare
               Idx : constant Natural := V.Model.BT.Scroll + Line + 1;
            begin
               exit when Idx > V.Model.BT.Total;
               declare
                  RBox : constant CuBit.UI.Rect :=
                    (Rows_R.x, Rows_R.y + Line * Row_H, Rows_R.w, Row_H);
                  Row  : M.BT_Device_Row renames V.Model.BT.Devices (Idx);
                  Sel  : constant Boolean := Idx = V.Model.BT.Selected;
                  Hot  : constant Boolean := Idx = V.BT_Hovered_Row;

                  function Cell (Col : Tables.Column_Index) return String is
                    (case Col is
                       when 1      => M.Line_Text (Row.Name),
                       when 2      => M.BT_Device_Kind_Label (Row),
                       when 3      => M.BT_Battery_Label (Row),
                       when 4      => M.BT_Signal_Label (Row.RSSI),
                       when others => M.BT_Status_Label (Row));

                  function Ink (Col : Tables.Column_Index; Default : CuBit.UI.Color)
                    return CuBit.UI.Color
                  is
                     use type M.BT_Peer_Phase;
                     Is_Dark  : constant Boolean := (Unsigned_32 (Colors.face) and 16#FF#) < 16#80#;
                     Warn_Ink : constant CuBit.UI.Color :=
                       (if Is_Dark then 16#E6A23C# else 16#9A5B00#);
                  begin
                     if Sel then
                        return Default;
                     elsif Col = 3 then
                        if not Row.Has_Battery then
                           return Colors.muted;
                        elsif Row.Battery_Pct >= 50 then
                           return Colors.good;
                        elsif Row.Battery_Pct > 20 then
                           return Warn_Ink;
                        else
                           return Colors.danger;
                        end if;
                     elsif Col = 4 then
                        return Colors.muted;
                     elsif Col = 5 then
                        if Row.Phase = M.BT_Phase_Failed then
                           return Colors.danger;
                        elsif Row.Connected then
                           return Colors.good;
                        else
                           return Default;
                        end if;
                     else
                        return Default;
                     end if;
                  end Ink;

                  procedure Draw_Row is new Tables.Draw_Columns_Row (Cell, Ink);
               begin
                  Draw_Row
                    (Block_C, RBox, Colors, V.BT_Cols, Sel, Hot,
                     Right_Aligned => Right_F,
                     Tips => V.Tips'Unchecked_Access);
               end;
            end;
         end loop;

         if Need_SB and then SB_Room > 0 then
            W.Vertical_Scrollbar
              (Block_C, UI_St, Map, ID_BT_SCROLL,
               (Inner_R.x + Inner_R.w - SB_W, Inner_R.y + Hdr_H, SB_W, Body_H),
               Damage, Colors, 0, Max_Top, V.Model.BT.Scroll, Res,
               PageSize => Vis_Rows, WheelArea => Box_R, WheelStep => 2);
         end if;
      end;
   end Paint_Bluetooth_Blocks;

   ---------------------------------------------------------------------------
   --  Handle interactive Boxes.Render outcomes (Instant-Apply on 6 of 7 pages)
   ---------------------------------------------------------------------------
   procedure Process_Page_Interactions
     (V      : in out View_State;
      Action : in out Host_Action)
   is
      T : B.Tree renames V.Layout_Tree;
   begin
      case V.Model.Active_Page is
         when M.Page_Appearance =>
            if BR.Activated (T, ID_SCHEME_FIRST)
              and then V.Model.Pending_Appearance.Scheme /= A.Alloy_Light
            then
               V.Model.Pending_Appearance.Scheme := A.Alloy_Light;
               Action := Action_Apply_Page;
            elsif BR.Activated (T, ID_SCHEME_FIRST + 1)
              and then V.Model.Pending_Appearance.Scheme /= A.Alloy_Dark
            then
               V.Model.Pending_Appearance.Scheme := A.Alloy_Dark;
               Action := Action_Apply_Page;
            elsif BR.Activated (T, ID_BG_TYPE_FIRST)
              and then V.Model.Pending_Appearance.Kind /= A.Image
            then
               V.Model.Pending_Appearance.Kind := A.Image;
               if V.Model.Pending_Appearance.Image.Length = 0 then
                  M.Select_Wallpaper (V.Model, 1);
               end if;
               Action := Action_Apply_Page;
            elsif BR.Activated (T, ID_BG_TYPE_FIRST + 1)
              and then V.Model.Pending_Appearance.Kind /= A.Custom_Solid
            then
               declare
                  Prim : constant A.RGB_Color :=
                    (if V.Model.Pending_Appearance.Kind = A.Solid
                     then Preset_Solid_RGB (V.Model.Pending_Appearance)
                     else V.Model.Pending_Appearance.Custom_Primary);
               begin
                  M.Select_Custom_Solid (V.Model, Prim);
               end;
               V.Editing_Stop := 1;
               Action := Action_Apply_Page;
            elsif BR.Activated (T, ID_BG_TYPE_FIRST + 2)
              and then V.Model.Pending_Appearance.Kind /= A.Gradient
            then
               declare
                  Prim : constant A.RGB_Color := V.Model.Pending_Appearance.Custom_Primary;
                  Sec  : constant A.RGB_Color := V.Model.Pending_Appearance.Custom_Secondary;
                  Dir  : constant A.Gradient_Direction := V.Model.Pending_Appearance.Direction;
               begin
                  M.Select_Gradient (V.Model, Prim, Sec, Dir);
               end;
               Action := Action_Apply_Page;
            elsif BR.Activated (T, ID_GRAD_DIR_FIRST)
              and then V.Model.Pending_Appearance.Direction /= A.Vertical
            then
               V.Model.Pending_Appearance.Direction := A.Vertical;
               Action := Action_Apply_Page;
            elsif BR.Activated (T, ID_GRAD_DIR_FIRST + 1)
              and then V.Model.Pending_Appearance.Direction /= A.Horizontal
            then
               V.Model.Pending_Appearance.Direction := A.Horizontal;
               Action := Action_Apply_Page;
            elsif BR.Activated (T, ID_GRAD_DIR_FIRST + 2)
              and then V.Model.Pending_Appearance.Direction /= A.Diagonal
            then
               V.Model.Pending_Appearance.Direction := A.Diagonal;
               Action := Action_Apply_Page;
            elsif BR.Activated (T, ID_GRAD_STOP_1) then
               V.Editing_Stop := 1;
            elsif BR.Activated (T, ID_GRAD_STOP_2) then
               V.Editing_Stop := 2;
            elsif BR.Activated (T, ID_GRAD_SWAP) then
               M.Swap_Gradient_Colors (V.Model);
               Action := Action_Apply_Page;
            elsif BR.Activated (T, ID_PLACEMENT_FIRST) then
               V.Model.Pending_Appearance.Position := A.Placement'Val (0);
               Action := Action_Apply_Page;
            elsif BR.Activated (T, ID_PLACEMENT_FIRST + 1) then
               V.Model.Pending_Appearance.Position := A.Placement'Val (1);
               Action := Action_Apply_Page;
            elsif BR.Activated (T, ID_PLACEMENT_FIRST + 2) then
               V.Model.Pending_Appearance.Position := A.Placement'Val (2);
               Action := Action_Apply_Page;
            end if;

         when M.Page_Display =>
            declare
               package DCN renames Desktop_Config_Notify;
               use type M.Scale_Preset, DCN.Output_Slot;
               Step : constant W.Spinner_Step := BR.Spinner_Step_Of (T, ID_SCALE_SPIN);
            begin
               if BR.Activated (T, ID_DISP_MODE_EXTEND) then
                  M.Set_Display_Mirror (V.Model, False);
               elsif BR.Activated (T, ID_DISP_MODE_MIRROR) then
                  M.Set_Display_Mirror (V.Model, True);
               elsif Step = W.Step_Down and then V.Model.Pending_Scale > M.Scale_Preset'First then
                  V.Model.Pending_Scale := M.Scale_Preset'Pred (V.Model.Pending_Scale);
               elsif Step = W.Step_Up and then V.Model.Pending_Scale < M.Scale_Preset'Last then
                  V.Model.Pending_Scale := M.Scale_Preset'Succ (V.Model.Pending_Scale);
               elsif BR.Activated (T, ID_MODE_TARGET_PRIM)
                 and then V.Model.Mode_Target /= DCN.Primary_Output
               then
                  V.Model.Mode_Target := DCN.Primary_Output;
                  Action := Action_Refresh_Modes;
               elsif BR.Activated (T, ID_MODE_TARGET_SEC)
                 and then V.Model.Mode_Target /= DCN.Secondary_Output
               then
                  V.Model.Mode_Target := DCN.Secondary_Output;
                  Action := Action_Refresh_Modes;
               elsif BR.Activated (T, ID_MODE_APPLY) then
                  Action := Action_Apply_Mode;
               elsif BR.Activated (T, ID_MODE_REFRESH) then
                  Action := Action_Refresh_Modes;
               elsif BR.Activated (T, ID_MODE_KEEP) then
                  Action := Action_Keep_Mode;
               elsif BR.Activated (T, ID_MODE_REVERT) then
                  Action := Action_Revert_Mode;
               elsif BR.Activated (T, ID_SCENE_TOGGLE) then
                  Action := Action_Toggle_Scene_Topology;
               elsif BR.Activated (T, ID_SCENE_FORGET) then
                  Action := Action_Forget_Scene;
               elsif BR.Activated (T, ID_SCENE_REFRESH) then
                  Action := Action_Refresh_Scenes;
               end if;
            end;

         when M.Page_Input =>
            declare
               IP      : M.Input_Prefs renames V.Model.Pending_Input;
               M_Step  : constant W.Spinner_Step := BR.Spinner_Step_Of (T, ID_MOUSE_SPIN);
               P_Step  : constant W.Spinner_Step := BR.Spinner_Step_Of (T, ID_PAD_SPIN);
               D_Step  : constant W.Spinner_Step := BR.Spinner_Step_Of (T, ID_DELAY_SPIN);
               R_Step  : constant W.Spinner_Step := BR.Spinner_Step_Of (T, ID_RATE_SPIN);
               Changed : Boolean := False;
            begin
               if M_Step = W.Step_Down and then IP.Mouse_Sensitivity >= M.Sensitivity_Min + M.Sensitivity_Step then
                  IP.Mouse_Sensitivity := IP.Mouse_Sensitivity - M.Sensitivity_Step;
                  Changed := True;
               elsif M_Step = W.Step_Up and then IP.Mouse_Sensitivity <= M.Sensitivity_Max - M.Sensitivity_Step then
                  IP.Mouse_Sensitivity := IP.Mouse_Sensitivity + M.Sensitivity_Step;
                  Changed := True;
               elsif P_Step = W.Step_Down and then IP.Touchpad_Sensitivity >= M.Sensitivity_Min + M.Sensitivity_Step then
                  IP.Touchpad_Sensitivity := IP.Touchpad_Sensitivity - M.Sensitivity_Step;
                  Changed := True;
               elsif P_Step = W.Step_Up and then IP.Touchpad_Sensitivity <= M.Sensitivity_Max - M.Sensitivity_Step then
                  IP.Touchpad_Sensitivity := IP.Touchpad_Sensitivity + M.Sensitivity_Step;
                  Changed := True;
               elsif BR.Activated (T, ID_CHK_INVERT) then
                  IP.Invert_Scroll := not IP.Invert_Scroll;
                  Changed := True;
               elsif BR.Activated (T, ID_CHK_TWOFINGER) then
                  IP.Two_Finger_Scroll := not IP.Two_Finger_Scroll;
                  Changed := True;
               elsif BR.Activated (T, ID_CHK_REPEAT) then
                  IP.Key_Repeat_Enabled := not IP.Key_Repeat_Enabled;
                  Changed := True;
               elsif D_Step = W.Step_Down and then IP.Key_Repeat_Delay_Ms >= M.Repeat_Delay_Min + M.Repeat_Delay_Step then
                  IP.Key_Repeat_Delay_Ms := IP.Key_Repeat_Delay_Ms - M.Repeat_Delay_Step;
                  Changed := True;
               elsif D_Step = W.Step_Up and then IP.Key_Repeat_Delay_Ms <= M.Repeat_Delay_Max - M.Repeat_Delay_Step then
                  IP.Key_Repeat_Delay_Ms := IP.Key_Repeat_Delay_Ms + M.Repeat_Delay_Step;
                  Changed := True;
               elsif R_Step = W.Step_Down and then IP.Key_Repeat_Rate_Hz >= M.Repeat_Rate_Min + M.Repeat_Rate_Step then
                  IP.Key_Repeat_Rate_Hz := IP.Key_Repeat_Rate_Hz - M.Repeat_Rate_Step;
                  Changed := True;
               elsif R_Step = W.Step_Up and then IP.Key_Repeat_Rate_Hz <= M.Repeat_Rate_Max - M.Repeat_Rate_Step then
                  IP.Key_Repeat_Rate_Hz := IP.Key_Repeat_Rate_Hz + M.Repeat_Rate_Step;
                  Changed := True;
               end if;
               if Changed then
                  Action := Action_Apply_Page;
               end if;
            end;

         when M.Page_Region =>
            declare
               L_Step : constant W.Spinner_Step := BR.Spinner_Step_Of (T, ID_LOCALE_SPIN);
               K_Step : constant W.Spinner_Step := BR.Spinner_Step_Of (T, ID_KB_SPIN);
            begin
               if BR.Activated (T, ID_LOC_FIELD) then
                  V.Text_Focus := Focus_Location_Query;
               elsif BR.Activated (T, ID_ZONE_FILTER) then
                  V.Text_Focus := Focus_Zone_Filter;
               elsif BR.Activated (T, ID_ZONE_CLEAR) then
                  V.Model.Zone_Filter := [others => ' '];
                  V.Model.Zone_Filter_Len := 0;
                  V.Model.Zone_Scroll := 0;
               elsif BR.Activated (T, ID_LOC_SET) then
                  declare
                     OK : Boolean;
                  begin
                     M.Resolve_Location_Query (V.Model, OK);
                     if OK then
                        Action := Action_Apply_Page;
                     end if;
                  end;
               elsif BR.Activated (T, ID_LOC_GEOIP) then
                  declare
                     Enable_Auto : constant Boolean := not V.Model.Pending_Auto_Location;
                  begin
                     M.Set_Auto_Location (V.Model, Enable_Auto);
                     if Enable_Auto then
                        if V.Text_Focus = Focus_Location_Query then
                           V.Text_Focus := Focus_None;
                        end if;
                        V.Model.GeoIP_Busy := True;
                        V.Model.Location_Status := M.Make_Line ("Detecting location via Geo-IP...");
                        Action := Action_Detect_GeoIP;
                     else
                        V.Model.Location_Status := M.Make_Line ("");
                        Action := Action_Apply_Page;
                     end if;
                  end;
               elsif BR.Activated (T, ID_CHK_AUTOTZ) then
                  M.Set_Auto_TZ (V.Model, not V.Model.Pending_Auto_TZ);
                  Action := Action_Apply_Page;
               elsif L_Step = W.Step_Down then
                  if V.Model.Pending_Locale = CuBit.Locale.Locale_ID'First then
                     V.Model.Pending_Locale := CuBit.Locale.Locale_ID'Last;
                  else
                     V.Model.Pending_Locale := CuBit.Locale.Locale_ID'Pred (V.Model.Pending_Locale);
                  end if;
                  Action := Action_Apply_Page;
               elsif L_Step = W.Step_Up then
                  if V.Model.Pending_Locale = CuBit.Locale.Locale_ID'Last then
                     V.Model.Pending_Locale := CuBit.Locale.Locale_ID'First;
                  else
                     V.Model.Pending_Locale := CuBit.Locale.Locale_ID'Succ (V.Model.Pending_Locale);
                  end if;
                  Action := Action_Apply_Page;
               elsif K_Step = W.Step_Down then
                  if V.Model.Pending_Keyboard = CuBit.Locale.Keyboard_Layout'First then
                     V.Model.Pending_Keyboard := CuBit.Locale.Keyboard_Layout'Last;
                  else
                     V.Model.Pending_Keyboard := CuBit.Locale.Keyboard_Layout'Pred (V.Model.Pending_Keyboard);
                  end if;
                  Action := Action_Apply_Page;
               elsif K_Step = W.Step_Up then
                  if V.Model.Pending_Keyboard = CuBit.Locale.Keyboard_Layout'Last then
                     V.Model.Pending_Keyboard := CuBit.Locale.Keyboard_Layout'First;
                  else
                     V.Model.Pending_Keyboard := CuBit.Locale.Keyboard_Layout'Succ (V.Model.Pending_Keyboard);
                  end if;
                  Action := Action_Apply_Page;
               end if;
            end;

         when M.Page_Power =>
            declare
               package SP renames CuBit.Screen_Power;
               use type M.Power_Profile, SP.Screensaver_Kind, SP.Timeout_Seconds;
               S_Step  : constant W.Spinner_Step := BR.Spinner_Step_Of (T, ID_SAVER_DELAY_SPIN);
               B_Step  : constant W.Spinner_Step := BR.Spinner_Step_Of (T, ID_BLANK_DELAY_SPIN);
               Changed : Boolean := False;
            begin
               for Prof in M.Power_Profile loop
                  if BR.Activated (T, ID_POWER_PROF_FIRST + M.Power_Profile'Pos (Prof))
                    and then V.Model.Pending_Profile /= Prof
                  then
                     V.Model.Pending_Profile := Prof;
                     Changed := True;
                  end if;
               end loop;
               for Kind in SP.Screensaver_Kind loop
                  if BR.Activated (T, ID_SAVER_KIND_FIRST + SP.Screensaver_Kind'Pos (Kind))
                    and then V.Model.Pending_Screen_Power.Saver /= Kind
                  then
                     V.Model.Pending_Screen_Power.Saver := Kind;
                     Changed := True;
                  end if;
               end loop;
               if S_Step = W.Step_Down and then V.Model.Pending_Screen_Power.Saver_Delay > 0 then
                  V.Model.Pending_Screen_Power.Saver_Delay :=
                    M.Step_Timeout (V.Model.Pending_Screen_Power.Saver_Delay, Forward => False);
                  Changed := True;
               elsif S_Step = W.Step_Up and then V.Model.Pending_Screen_Power.Saver_Delay < 3600 then
                  V.Model.Pending_Screen_Power.Saver_Delay :=
                    M.Step_Timeout (V.Model.Pending_Screen_Power.Saver_Delay, Forward => True);
                  Changed := True;
               elsif B_Step = W.Step_Down and then V.Model.Pending_Screen_Power.Blank_Delay > 0 then
                  V.Model.Pending_Screen_Power.Blank_Delay :=
                    M.Step_Timeout (V.Model.Pending_Screen_Power.Blank_Delay, Forward => False);
                  Changed := True;
               elsif B_Step = W.Step_Up and then V.Model.Pending_Screen_Power.Blank_Delay < 3600 then
                  V.Model.Pending_Screen_Power.Blank_Delay :=
                    M.Step_Timeout (V.Model.Pending_Screen_Power.Blank_Delay, Forward => True);
                  Changed := True;
               elsif BR.Activated (T, ID_CHK_KVM_RETRAIN) then
                  V.Model.Pending_Screen_Power.Retrain_On_KVM_Wake :=
                    not V.Model.Pending_Screen_Power.Retrain_On_KVM_Wake;
                  Changed := True;
               end if;

               if Changed then
                  Action := Action_Apply_Page;
               elsif BR.Activated (T, ID_BTN_SAVER_PREVIEW) then
                  Action := Action_Preview_Screensaver;
               elsif BR.Activated (T, ID_BTN_BLANK_NOW) then
                  Action := Action_Blank_Now;
               elsif BR.Activated (T, ID_BTN_RETRAIN_DISP) then
                  Action := Action_Retrain_Displays;
               end if;
            end;

         when M.Page_Bluetooth =>
            if BR.Activated (T, ID_BT_POWER) then
               Action := Action_BT_Toggle_Power;
            elsif BR.Activated (T, ID_BT_SCAN) then
               Action := Action_BT_Toggle_Scan;
            elsif BR.Activated (T, ID_BT_REFRESH) then
               Action := Action_BT_Refresh;
            elsif BR.Activated (T, ID_BT_SHOW_UNNAMED) then
               V.Model.BT.Show_Unnamed := not V.Model.BT.Show_Unnamed;
               Action := Action_BT_Refresh;
            elsif BR.Activated (T, ID_BT_PAIR) then
               Action := Action_BT_Pair;
            elsif BR.Activated (T, ID_BT_CONNECT) then
               if V.Model.BT.Selected in 1 .. V.Model.BT.Total
                 and then V.Model.BT.Devices (V.Model.BT.Selected).Connected
               then
                  Action := Action_BT_Disconnect;
               else
                  Action := Action_BT_Connect;
               end if;
            elsif BR.Activated (T, ID_BT_FORGET) then
               if V.Model.BT.Selected in 1 .. V.Model.BT.Total then
                  declare
                     Dev_Name : constant String :=
                       M.Line_Text (V.Model.BT.Devices (V.Model.BT.Selected).Name);
                  begin
                     MD.Open
                       (V.Help_Dialog, MD.Confirm,
                        "Forget Bluetooth Device?",
                        "Remove pairing and saved keys for """ & Dev_Name & """?"
                        & ASCII.LF
                        & "You will need to put the device back in pairing mode to reconnect.");
                     V.Pending_Forget_Confirm := True;
                  end;
               end if;
            end if;

         when M.Page_System =>
            declare
               package GCP renames CuBit.Guest_Clipboard_Protocol;
               use type GCP.Clipboard_Mode;
            begin
               for Mode in GCP.Clipboard_Mode loop
                  if BR.Activated (T, ID_GUEST_CLIP_FIRST + GCP.Clipboard_Mode'Pos (Mode)) then
                     if V.Model.Guest_Clipboard_Mode /= Mode then
                        V.Model.Guest_Clipboard_Mode := Mode;
                        Action := Action_Save_Guest_Clipboard;
                     end if;
                  end if;
               end loop;
            end;
            if Action /= Action_None then
               null;
            elsif BR.Activated (T, ID_SNAP_REFRESH) then
               V.Model.Snap_Busy := True;
               Action := Action_Refresh_Snapshots;
            elsif BR.Activated (T, ID_SNAP_RECORD) then
               V.Model.Snap_Busy := True;
               Action := Action_Snapshot_Record;
            elsif BR.Activated (T, ID_SNAP_GC) then
               V.Model.Snap_Busy := True;
               Action := Action_Snapshot_GC;
            end if;

         when M.Page_Interfaces =>
            if BR.Activated (T, ID_IF_REFRESH) then
               Action := Action_Refresh_Interfaces;
            elsif BR.Activated (T, ID_IF_RESCAN) then
               Action := Action_Rescan_Interfaces;
            elsif BR.Activated (T, ID_IF_SET_DEFAULT) then
               Action := Action_Set_Default_Provider;
            end if;
      end case;
   end Process_Page_Interactions;

   procedure Render
     (V      : aliased in out View_State;
      C      : CuBit.UI.Canvas;
      UI_St  : in out CuBit.UI.State.UI_State;
      Map    : in out CuBit.UI.Controls.Control_Map;
      Full   : CuBit.UI.Rect;
      Damage : CuBit.UI.Rect;
      Colors : CuBit.UI.Theme;
      Action : out Host_Action)
   is
      Status_H     : constant Positive := 24;
      Has_Footer   : constant Boolean := V.Model.Active_Page = M.Page_Display;
      Footer_H     : constant Natural := (if Has_Footer then 40 else 0);
      Side_W       : constant Positive := 188;
      Body_H       : constant Natural := (if Full.h > Status_H then Full.h - Status_H else 0);
      Side_R       : constant CuBit.UI.Rect := (Full.x, Full.y, Natural'Min (Side_W, Full.w), Body_H);
      Main_X       : constant Natural := Side_R.x + Side_R.w;
      Main_W       : constant Natural := (if Full.w > Side_R.w then Full.w - Side_R.w else 0);
      Header_H     : constant Positive := 38;
      Work_H       : constant Natural :=
        (if Body_H > Header_H + Footer_H + 16 then Body_H - Header_H - Footer_H - 16 else 0);
      Work_R       : constant CuBit.UI.Rect :=
        (Main_X + 12, Full.y + Header_H + 8, (if Main_W > 24 then Main_W - 24 else 0), Work_H);
      Footer_R     : constant CuBit.UI.Rect :=
        (Main_X + 16, Full.y + Body_H - Footer_H, (if Main_W > 32 then Main_W - 32 else 0), Footer_H);
      Status_R     : constant CuBit.UI.Rect := (Full.x, Full.y + Body_H, Full.w, Status_H);
      Edge_Col     : constant CuBit.UI.Color := Card_Edge_Color (Colors);
      Res          : CuBit.UI.Widget_Result;
      Display_Dirty : constant Boolean :=
        Has_Footer and then M.Page_Dirty (V.Model, M.Page_Display);
      Hints        : SL.Line;
   begin
      if V.Confirmed_Action /= Action_None then
         Action := V.Confirmed_Action;
         V.Confirmed_Action := Action_None;
      else
         Action := Action_None;
      end if;
      TT.Clear (V.Tips);

      --  Alloy face main canvas + recessed sidebar rail + full-height vertical seam
      CuBit.UI.Fill_Rect (C, Full, Colors.face);
      CuBit.UI.Fill_Rect (C, Side_R, Colors.panel);
      if Side_R.w > 0 and then Body_H > 0 then
         CuBit.UI.Fill_Rect (C, (Side_R.x + Side_R.w - 1, Side_R.y, 1, Body_H), Seam_Color (Colors));
      end if;

      --  1. Flush Vertical Notebook Sidebar with CuBit Isometric Settings icon
      if Side_R.w > 48 and then Side_R.h > 48 then
         I.Draw_Icon (C, (Side_R.x + 10, Side_R.y + 7, 22, 22), V.Settings_Icon);
         CuBit.UI.Draw_Emphasis_Text_Transparent
           (CuBit.UI.With_Clip (C, (Side_R.x + 38, Side_R.y + 8, Side_R.w - 44, 24)),
            Side_R.x + 38, Side_R.y + 11, "Settings", Colors.text);
         CuBit.UI.Fill_Rect
           (C, (Side_R.x + 8, Side_R.y + 34, Side_R.w - 14, 1), Edge_Col);

         declare
            Cur_Tab : Natural := M.Page_Kind'Pos (V.Model.Active_Page);
         begin
            for P in M.Page_Kind loop
               declare
                  Idx       : constant Natural := M.Page_Kind'Pos (P);
                  Tab_R     : constant CuBit.UI.Rect :=
                    (Side_R.x + 8, Side_R.y + 42 + Idx * 30, Side_R.w - 8, 28);
                  Label_Txt : constant String :=
                    M.Page_Title (P)
                    & (if P = M.Page_Display and then M.Page_Dirty (V.Model, P) then " *" else "");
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
                     elsif P = M.Page_Power and then not V.Model.Power_Busy then
                        V.Model.Power_Busy := True;
                        Action := Action_Refresh_Power;
                     elsif P = M.Page_Bluetooth then
                        Action := Action_BT_Refresh;
                     elsif P = M.Page_System and then not V.Model.Snap_Busy then
                        V.Model.Snap_Busy := True;
                        Action := Action_Refresh_Snapshots;
                     end if;
                  end if;
               end;
            end loop;
         end;
      end if;

      --  2. Page Header with full-color CuBit Isometric icon + adaptive badge
      if Main_W > 80 then
         declare
            Header_Badge : constant IB.Badge :=
              (case V.Model.Active_Page is
                 when M.Page_Display =>
                   (Form     => IB.Count,
                    Position => IB.Top_Right,
                    Fill     => Colors.accent,
                    Ink      => 16#FFFFFF#,
                    Value    => V.Model.Applied_Layout.Count,
                    Limit    => 99),
                 when M.Page_Bluetooth =>
                   (Form     => IB.Count,
                    Position => IB.Top_Right,
                    Fill     => Colors.accent,
                    Ink      => 16#FFFFFF#,
                    Value    => V.Model.BT.Total,
                    Limit    => 99),
                 when M.Page_System =>
                   (Form     => IB.Count,
                    Position => IB.Top_Right,
                    Fill     => Colors.accent,
                    Ink      => 16#FFFFFF#,
                    Value    => V.Model.Snap_Total,
                    Limit    => 99),
                 when M.Page_Interfaces =>
                   (Form     => IB.Count,
                    Position => IB.Top_Right,
                    Fill     => Colors.accent,
                    Ink      => 16#FFFFFF#,
                    Value    => V.Model.If_Total,
                    Limit    => 99),
                 when others => IB.No_Badge);
         begin
            I.Draw_Icon
              (C, (Main_X + 16, Full.y + 5, 28, 28),
               V.Page_Icons (V.Model.Active_Page),
               Badge => Header_Badge);
            CuBit.UI.Draw_Emphasis_Text_Transparent
              (C, Main_X + 52,
               Center_Y ((Main_X + 52, Full.y + 2, Main_W - 68, Header_H - 4)),
               M.Page_Title (V.Model.Active_Page),
               Colors.text);
         end;
         declare
            Meta_Txt : constant String :=
              (if Display_Dirty then "Unsaved changes"
               elsif Has_Footer then "Synced with Config"
               else "Changes apply automatically");
            Meta_W   : constant Natural := W.Metadata_Width (Meta_Txt, With_Dot => True);
            Dot_Col  : constant CuBit.UI.Color :=
              (if Display_Dirty then 16#D97706# else 16#16A34A#);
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

      --  3. Active Page Body built & rendered with CuBit.UI.Boxes + Boxes.Render
      if Work_R.w > 80 and then Work_R.h > 80 then
         B.Clear (V.Layout_Tree);
         if V.Model.Active_Page = M.Page_Bluetooth then
            --  Fill the full viewport height so the Bluetooth Devices table
            --  stretches smoothly as the user resizes Settings.
            B.Begin_Column
              (V.Layout_Tree,
               Spacing       => UM.Space_M,
               Margin        => UM.Space_XS,
               Width_Growth  => B.Fill,
               Height_Growth => B.Fill);
            Build_Bluetooth_Tree (V);
            B.End_Box (V.Layout_Tree);
         else
            B.Begin_Scroll
              (V.Layout_Tree,
               Id       => ID_PAGE_SCROLL,
               Scroll_Y => V.Page_Scroll (V.Model.Active_Page),
               Padding  => UM.Space_XS,
               Spacing  => UM.Space_M);
            case V.Model.Active_Page is
               when M.Page_Appearance => Build_Appearance_Tree (V);
               when M.Page_Display    => Build_Display_Tree (V);
               when M.Page_Input      => Build_Input_Tree (V);
               when M.Page_Region     => Build_Region_Tree (V);
               when M.Page_Power      => Build_Power_Tree (V);
               when M.Page_Bluetooth  => null;
               when M.Page_System     => Build_System_Tree (V);
               when M.Page_Interfaces => Build_Interfaces_Tree (V);
            end case;
            B.End_Box (V.Layout_Tree);
         end if;
         B.Arrange (V.Layout_Tree, Work_R);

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
            Idle_St : CuBit.UI.State.UI_State;
         begin
            Current_View := V'Unchecked_Access;
            if MD.Is_Open (V.Help_Dialog) then
               BR.Draw
                 (C, Idle_St, Map, V.Layout_Tree, Colors, Damage,
                  Retained_Input => False, Extras => Extras);
               case V.Model.Active_Page is
                  when M.Page_Appearance =>
                     Paint_Appearance_Blocks (V, C, Idle_St, Map, Full, Damage, Colors, Action);
                  when M.Page_Display =>
                     Paint_Display_Blocks (V, C, Idle_St, Map, Full, Damage, Colors);
                  when M.Page_Region =>
                     Paint_Region_Blocks (V, C, Idle_St, Map, Damage, Colors, Action);
                  when M.Page_Bluetooth =>
                     Paint_Bluetooth_Blocks (V, C, Idle_St, Map, Damage, Colors);
                  when M.Page_System =>
                     Paint_System_Blocks (V, C, Idle_St, Map, Damage, Colors, Action);
                  when M.Page_Interfaces =>
                     Paint_Interfaces_Blocks (V, C, Idle_St, Map, Damage, Colors);
                  when M.Page_Input | M.Page_Power =>
                     null;
               end case;
            else
               if V.Model.Active_Page = M.Page_Region then
                  if V.Text_Focus = Focus_Location_Query and then not V.Model.Pending_Auto_Location then
                     UI_St.keyboardItem := CuBit.UI.State.Widget_ID (ID_LOC_FIELD);
                     UI_St.textCursor := V.Model.Location_Q_Len;
                     UI_St.textSelectionStart := V.Model.Location_Q_Len;
                     UI_St.textSelectionEnd := V.Model.Location_Q_Len;
                  elsif V.Text_Focus = Focus_Zone_Filter then
                     UI_St.keyboardItem := CuBit.UI.State.Widget_ID (ID_ZONE_FILTER);
                     UI_St.textCursor := V.Model.Zone_Filter_Len;
                     UI_St.textSelectionStart := V.Model.Zone_Filter_Len;
                     UI_St.textSelectionEnd := V.Model.Zone_Filter_Len;
                  end if;
               end if;
               BR.Draw
                 (C, UI_St, Map, V.Layout_Tree, Colors, Damage,
                  Retained_Input => False, Extras => Extras);
               V.Page_Scroll (V.Model.Active_Page) :=
                 BR.Scroll_Value_Of (V.Layout_Tree, ID_PAGE_SCROLL);
               Process_Page_Interactions (V, Action);
               case V.Model.Active_Page is
                  when M.Page_Appearance =>
                     Paint_Appearance_Blocks (V, C, UI_St, Map, Full, Damage, Colors, Action);
                  when M.Page_Display =>
                     Paint_Display_Blocks (V, C, UI_St, Map, Full, Damage, Colors);
                  when M.Page_Region =>
                     Paint_Region_Blocks (V, C, UI_St, Map, Damage, Colors, Action);
                  when M.Page_Bluetooth =>
                     Paint_Bluetooth_Blocks (V, C, UI_St, Map, Damage, Colors);
                  when M.Page_System =>
                     Paint_System_Blocks (V, C, UI_St, Map, Damage, Colors, Action);
                  when M.Page_Interfaces =>
                     Paint_Interfaces_Blocks (V, C, UI_St, Map, Damage, Colors);
                  when M.Page_Input | M.Page_Power =>
                     null;
               end case;
            end if;
            Current_View := null;
         end;
      end if;

      --  4. Explicit Revert / Try these settings Footer ONLY on Page_Display
      if Has_Footer and then Footer_R.w > 220 then
         declare
            Footer_Dirty : constant Boolean := M.Page_Dirty (V.Model, M.Page_Display);
            Apply_W  : constant Natural := W.Button_Width ("Try these settings", Hint => CHORD_APPLY);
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
                  M.Revert_Page (V.Model, M.Page_Display);
               end if;
               W.Button (C, UI_St, Map, ID_BTN_APPLY, (Apply_X, Btn_Y, Apply_W, 26),
                         Damage, Colors, "Try these settings", Res,
                         Hint => CHORD_APPLY, Shade => CuBit.UI.Keycaps.Neutral);
               if Res.activated then
                  Action := Action_Apply_Page;
               end if;
            else
               W.Disabled_Button (C, (Revert_X, Btn_Y, Revert_W, 26), Colors, "Revert");
               W.Disabled_Button (C, (Apply_X, Btn_Y, Apply_W, 26), Colors, "Try these settings");
            end if;
         end;
      end if;

      --  5. Status Line with Raised Keycaps
      SL.Clear (Hints);
      if Has_Footer then
         SL.Add_Hint (Hints, CHORD_APPLY, "Try these settings");
      end if;
      SL.Add_Hint (Hints, CHORD_CLOSE, "Close");
      SL.Draw (C, Status_R, Colors, M.Line_Text (V.Model.Status_Message), Hints,
               "settings.app");

      V.Activate_Help_ID := CuBit.UI.Controls.NO_CONTROL;

      --  6. Active contextual help modal or hover/focus tooltip painted last
      if MD.Is_Open (V.Help_Dialog) then
         MD.Draw (C, V.Help_Dialog, Full, Colors, V.Last_Pointer_X, V.Last_Pointer_Y);
      else
         TT.Draw (C, V.Tip, V.Tips, Full, Colors);
      end if;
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

      if MD.Is_Open (V.Help_Dialog) then
         declare
            Ans : MD.Answer;
         begin
            MD.Handle_Key (V.Help_Dialog, (Pressed => Key, Modifiers => Mods), Ans);
            if V.Pending_Forget_Confirm and then Ans /= MD.No_Answer then
               V.Pending_Forget_Confirm := False;
               if Ans = MD.Accepted then
                  Action := Action_BT_Forget;
               end if;
            end if;
            Handled := True;
            return;
         end;
      end if;

      if Ctrl then
         if Key = K.Q then
            Action := Action_Close;
            Handled := True;
            return;
         elsif Key = K.S then
            Action := Action_Apply_Page;
            Handled := True;
            return;
         elsif Key in K.Digit_1 .. K.Digit_8 then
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
               elsif V.Model.Active_Page = M.Page_Power and then not V.Model.Power_Busy then
                  V.Model.Power_Busy := True;
                  Action := Action_Refresh_Power;
               elsif V.Model.Active_Page = M.Page_Bluetooth then
                  Action := Action_BT_Refresh;
               elsif V.Model.Active_Page = M.Page_System and then not V.Model.Snap_Busy then
                  V.Model.Snap_Busy := True;
                  Action := Action_Refresh_Snapshots;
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
               if OK then
                  Action := Action_Apply_Page;
               end if;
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

      --  Keyboard navigation inside the Bluetooth Devices table
      if V.Model.Active_Page = M.Page_Bluetooth and then V.Model.BT.Total > 0 then
         declare
            BT      : M.BT_State renames V.Model.BT;
            Vis     : constant Positive := V.BT_Visible_Rows;
            Max_Top : constant Natural :=
              (if BT.Total > Vis then BT.Total - Vis else 0);
            procedure Ensure_Visible is
            begin
               if BT.Selected = 0 then
                  return;
               end if;
               if BT.Selected - 1 < BT.Scroll then
                  BT.Scroll := BT.Selected - 1;
               elsif BT.Selected > BT.Scroll + Vis then
                  BT.Scroll := BT.Selected - Vis;
               end if;
               if BT.Scroll > Max_Top then
                  BT.Scroll := Max_Top;
               end if;
            end Ensure_Visible;
         begin
            if Key = K.Up then
               if BT.Selected > 1 then
                  BT.Selected := BT.Selected - 1;
               elsif BT.Selected = 0 then
                  BT.Selected := 1;
               end if;
               Ensure_Visible;
               Handled := True;
               return;
            elsif Key = K.Down then
               if BT.Selected < BT.Total then
                  BT.Selected := BT.Selected + 1;
               end if;
               Ensure_Visible;
               Handled := True;
               return;
            elsif Key = K.Home then
               BT.Selected := 1;
               Ensure_Visible;
               Handled := True;
               return;
            elsif Key = K.End_Key then
               BT.Selected := BT.Total;
               Ensure_Visible;
               Handled := True;
               return;
            elsif Key = K.Page_Up then
               if BT.Selected > Vis then
                  BT.Selected := BT.Selected - Vis;
               else
                  BT.Selected := 1;
               end if;
               Ensure_Visible;
               Handled := True;
               return;
            elsif Key = K.Page_Down then
               if BT.Selected + Vis <= BT.Total then
                  BT.Selected := BT.Selected + Vis;
               else
                  BT.Selected := BT.Total;
               end if;
               Ensure_Visible;
               Handled := True;
               return;
            elsif Key = K.Enter and then BT.Available and then BT.Powered
              and then BT.Selected in 1 .. BT.Total
            then
               declare
                  use type M.BT_Peer_Phase;
                  Sel_P : constant M.BT_Peer_Phase := BT.Devices (BT.Selected).Phase;
               begin
                  if Sel_P not in M.BT_Phase_Pairing | M.BT_Phase_Connecting | M.BT_Phase_Configuring_Audio then
                     if BT.Devices (BT.Selected).Connected then
                        Action := Action_BT_Disconnect;
                     elsif BT.Devices (BT.Selected).Paired then
                        Action := Action_BT_Connect;
                     else
                        Action := Action_BT_Pair;
                     end if;
                  end if;
               end;
               Handled := True;
               return;
            end if;
         end;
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
         if V.Model.Active_Page = M.Page_Bluetooth then
            Action := Action_BT_Refresh;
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
      if MD.Is_Open (V.Help_Dialog) then
         MD.Handle_Text (V.Help_Dialog, [1 => Ch]);
         Handled := True;
         return;
      end if;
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
