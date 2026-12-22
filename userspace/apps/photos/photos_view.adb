------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Machined Alloy HIG & CuBit.UI.Boxes View implementation for photos.app
--  (APP-010.7). Strictly composed from CuBit.UI.Boxes + Boxes.Render with
--  cached CuBit Isometric icons, zero per-frame heap allocations, and direct
--  fixed-point scanline image blitting.
------------------------------------------------------------------------------
pragma Ada_2022;
with System;
with System.Storage_Elements;
with CuBit.CVIF.Codec;
with CuBit.Image;
with CuBit.UI.Accessibility;
with CuBit.UI.Boxes.Render;
with CuBit.UI.Icon_Catalogs;
with CuBit.UI.Status_Lines;
with CuBit.UI.Stock_Icons;
with CuBit.UI_Metrics;

package body Photos_View is
   package UI      renames CuBit.UI;
   package A11y    renames CuBit.UI.Accessibility;
   package BR      renames CuBit.UI.Boxes.Render;
   package Catalog renames CuBit.UI.Icon_Catalogs;
   package Codec   renames CuBit.CVIF.Codec;
   package State   renames CuBit.UI.State;
   package Ctrls   renames CuBit.UI.Controls;
   package Combo   renames CuBit.UI.Combo_Boxes;
   package Icons   renames CuBit.UI.Icons;
   package Menus   renames CuBit.UI.Menus;
   package MD      renames CuBit.UI.Message_Dialogs;
   package SL      renames CuBit.UI.Status_Lines;
   package Stock   renames CuBit.UI.Stock_Icons;
   package TT      renames CuBit.UI.Tooltips;
   package Metrics renames CuBit.UI_Metrics;
   package Keys    renames CuBit.Keys;
   package PM      renames Photos_Model;
   package Img     renames CuBit.Image;

   Stock_Art : Catalog.Context (1);

   use type Keys.Key, Codec.Decode_Status;
   use type System.Address;
   use type System.Storage_Elements.Storage_Offset;
   use type PM.View_Mode, PM.Zoom_Mode, PM.Media_Kind, PM.Pix_Buf_Access, PM.Thumb_Buf_Access;

   --  Control & Widget IDs (strictly disjoint; Combo uses 200..266, Menus 500..572)
   ID_BTN_PREV         : constant Ctrls.Control_ID := 10;
   ID_BTN_NEXT         : constant Ctrls.Control_ID := 11;
   ID_MODE_BASE        : constant Ctrls.Control_ID := 12; -- 12..13
   ID_BTN_SLIDE        : constant Ctrls.Control_ID := 14;
   ID_ZOOM_BASE        : constant Ctrls.Control_ID := 15; -- 15..17
   ID_BTN_ROT_L        : constant Ctrls.Control_ID := 18;
   ID_BTN_ROT_R        : constant Ctrls.Control_ID := 19;
   ID_SEARCH_FIELD     : constant Ctrls.Control_ID := 20;
   ID_BTN_INSPECT      : constant Ctrls.Control_ID := 21;
   ID_BTN_CLEAR_SEARCH : constant Ctrls.Control_ID := 22;
   ID_HELP_VIEWER      : constant Ctrls.Control_ID := 23;
   ID_HELP_EXPORT      : constant Ctrls.Control_ID := 24;
   ID_SORT_BLK         : constant B.Widget_Id      := 25;
   ID_STATUS_BAR       : constant B.Widget_Id      := 26;
   ID_STAGE_BLK        : constant B.Widget_Id      := 27;
   ID_STRIP_BLK        : constant B.Widget_Id      := 28;
   ID_GRID_BLK         : constant B.Widget_Id      := 29;

   ID_SPLIT_MAIN       : constant Ctrls.Control_ID := 30;
   ID_STAGE_SURF       : constant Ctrls.Control_ID := 31;
   ID_STRIP_SURF       : constant Ctrls.Control_ID := 32;
   ID_GRID_SURF        : constant Ctrls.Control_ID := 33;
   ID_INSP_SCROLL      : constant B.Widget_Id      := 34;

   ID_BTN_WALL         : constant Ctrls.Control_ID := 40;
   ID_BTN_EXPORT       : constant Ctrls.Control_ID := 41;
   ID_BTN_RESET_ROT    : constant Ctrls.Control_ID := 42;
   ID_BTN_EMPTY_CLEAR  : constant Ctrls.Control_ID := 43;

   ID_SORT_COMBO       : constant Combo.ID_Base    := 200; -- 200..266
   ID_MENU_BASE        : constant Menus.ID_Base    := 500; -- 500..572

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

   --  Cached CuBit Isometric icon slot mapping for Boxes.Render
   Slot_Small_Base : constant Natural := 1;
   Slot_Hero_Base  : constant Natural := 20;

   function Small_Slot (Kind : Small_Icon_Kind) return Natural is
     (Slot_Small_Base + Small_Icon_Kind'Pos (Kind));

   function Hero_Slot (Kind : Hero_Icon_Kind) return Natural is
     (Slot_Hero_Base + Hero_Icon_Kind'Pos (Kind));

   type View_Access is access all View_State;
   Current_View : View_Access := null;

   function Lookup_Icon (Slot : Natural) return BR.Icon_Object_Access is
   begin
      if Current_View = null then
         return null;
      end if;
      if Slot >= Slot_Small_Base
        and then Slot < Slot_Small_Base + Small_Icon_Kind'Pos (Small_Icon_Kind'Last) + 1
      then
         declare
            K_Idx : constant Small_Icon_Kind := Small_Icon_Kind'Val (Slot - Slot_Small_Base);
         begin
            return Current_View.Small_Icons (K_Idx)'Unchecked_Access;
         end;
      elsif Slot >= Slot_Hero_Base
        and then Slot < Slot_Hero_Base + Hero_Icon_Kind'Pos (Hero_Icon_Kind'Last) + 1
      then
         declare
            K_Idx : constant Hero_Icon_Kind := Hero_Icon_Kind'Val (Slot - Slot_Hero_Base);
         begin
            return Current_View.Hero_Icons (K_Idx)'Unchecked_Access;
         end;
      end if;
      return null;
   end Lookup_Icon;

   procedure Ensure_Icons_Loaded (V : in out View_State) is
      procedure Load_Small (Slot : Small_Icon_Kind; Ref : Catalog.Icon_Ref) is
         St : Codec.Decode_Status;
      begin
         Catalog.Load (Stock_Art, Ref, V.Small_Icons (Slot), St);
         if St /= Codec.OK then
            Icons.Clear (V.Small_Icons (Slot));
         end if;
      end Load_Small;

      procedure Load_Hero (Slot : Hero_Icon_Kind; Ref : Catalog.Icon_Ref) is
         St : Codec.Decode_Status;
      begin
         Catalog.Load (Stock_Art, Ref, V.Hero_Icons (Slot), St);
         if St /= Codec.OK then
            Icons.Clear (V.Hero_Icons (Slot));
         end if;
      end Load_Hero;

      St_Emp : Codec.Decode_Status;
   begin
      if V.Icons_Loaded then
         return;
      end if;
      V.Icons_Loaded := True;
      Load_Small (Icon_Photos,     Stock.Photos);
      Load_Small (Icon_Files,      Stock.Files);
      Load_Small (Icon_Save,       Stock.Save);
      Load_Small (Icon_Rotate_Ccw, Stock.Rotate_Ccw);
      Load_Small (Icon_Rotate_Cw,  Stock.Rotate_Cw);
      Load_Small (Icon_Reset,      Stock.Reset);
      Load_Small (Icon_Sidebar,    Stock.Sidebar);
      Load_Small (Icon_Arrow_Back, Stock.Arrow_Back);
      Load_Small (Icon_Arrow_Fwd,  Stock.Arrow_Fwd);
      Load_Small (Icon_Video,      Stock.Video);
      Load_Small (Icon_Tag,        Stock.Tag);
      Load_Hero  (Hero_Photos,     Stock.Photos);
      Load_Hero  (Hero_Video,      Stock.Video);
      Catalog.Load (Stock_Art, Stock.Photos, V.Empty_Icon, St_Emp);
      if St_Emp /= Codec.OK then
         Icons.Clear (V.Empty_Icon);
      end if;
   end Ensure_Icons_Loaded;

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

   function Folder_Leaf (Path : String) return String is
      Last_Slash : Natural := 0;
   begin
      for I in Path'Range loop
         if Path (I) = '/' then
            Last_Slash := I;
         end if;
      end loop;
      if Last_Slash > 0 and then Last_Slash < Path'Last then
         return Path (Last_Slash + 1 .. Path'Last);
      else
         return Path;
      end if;
   end Folder_Leaf;

   function Pretty_Title (Filename : String) return String is
      Dot : Natural := 0;
   begin
      for I in reverse Filename'Range loop
         if Filename (I) = '.' then
            Dot := I;
            exit;
         end if;
      end loop;
      declare
         Last_I : constant Natural :=
           (if Dot > Filename'First then Dot - 1 else Filename'Last);
         Res    : String := Filename (Filename'First .. Last_I);
      begin
         for I in Res'Range loop
            if Res (I) = '_' then
               Res (I) := ' ';
            end if;
         end loop;
         return Res;
      end;
   end Pretty_Title;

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
      V.Export_Error := False;
   end Clear_Status;

   procedure Initialize (V : in out View_State; Seed_Demo : Boolean := True) is
      Acc : Boolean := False;
   begin
      PM.Initialize (V.Model, Seed_Demo => Seed_Demo);
      Ensure_Icons_Loaded (V);
      TT.Clear (V.Tips);
      V.Split_Pos := 0;
      V.Split_Sized := False;
      V.Insp_Scroll_Y := 0;
      V.Grid_Scroll_Y := 0;
      V.Grid_Max_Scroll := 0;
      Combo.Set_Selection (V.Sort_Combo, Sort_Model, PM.Sort_Mode'Pos (V.Model.Sort) + 1);
      Search_Edits.Initialize (V.Search_Edit, "", Acc);
      pragma Unreferenced (Acc);
      V.Search_Focus := False;
      V.Panning := False;
      V.Activate_Help_ID := Ctrls.NO_CONTROL;
      Clear_Status (V);
   end Initialize;

   ----------------------------------------------------------------------------
   --  Accessible 3D Beveled Navigation Arrow Button (Prev / Next)
   ----------------------------------------------------------------------------
   procedure Draw_Nav_Button
     (C               : UI.Canvas;
      UI_St           : in out State.UI_State;
      Map             : in out Ctrls.Control_Map;
      Tips            : in out TT.Tip_Table;
      ID              : Ctrls.Control_ID;
      R               : UI.Rect;
      Damage          : UI.Rect;
      Colors          : UI.Theme;
      Icon_Obj        : in out Icons.Icon_Object;
      Accessible_Name : String;
      Tip_Chord       : Keys.Chord;
      Activated       : out Boolean)
   is
      Res   : UI.Widget_Result;
      Style : UI.Button_Style;
   begin
      Activated := False;
      if UI.Is_Empty (R) then
         return;
      end if;
      Ctrls.Add_Button (Map, ID, R, Damage);
      Res := State.Button (UI_St, Ctrls.Bounds (Map, ID), State.Widget_ID (ID));
      if Res.activated then
         State.Request_Followup_Render (UI_St);
      end if;
      Style :=
        (if Res.active then UI.Button_Pressed
         elsif Res.hot then UI.Button_Hot
         else UI.Button_Normal);
      UI.Draw_Button_Frame (C, R, Colors, Style);
      Icons.Draw_Icon
        (C,
         (R.x + (if R.w > 16 then (R.w - 16) / 2 else 0),
          R.y + (if R.h > 16 then (R.h - 16) / 2 else 0),
          16, 16),
         Icon_Obj);
      Ctrls.Set_Shortcut (Map, ID, Tip_Chord);
      Ctrls.Record_Semantic
        (Map, ID, A11y.Role_Button, R, Accessible_Name,
         state    => (Focused => State.Is_Last_Widget_Focused (UI_St), others => False),
         shortcut => Tip_Chord);
      TT.Set (Tips, ID, Accessible_Name, Hint => Tip_Chord);
      if State.Is_Last_Widget_Focused (UI_St) then
         UI.Stroke_Rect (C, UI.Inflate_Rect (R, 1), Colors.accent, Colors.accent);
      end if;
      Activated := Res.activated;
   end Draw_Nav_Button;

   ----------------------------------------------------------------------------
   --  Ultra-fast direct scanline image blitter (with HiDPI / clip fallback)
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

   procedure Draw_Video_Overlay
     (C     : UI.Canvas;
      Box   : UI.Rect;
      Dur_S : Natural)
   is
      M   : constant Natural := Dur_S / 60;
      S   : constant Natural := Dur_S mod 60;
      Lbl : constant String :=
        "VIDEO " & Trim_Nat (M) & ":" & (if S < 10 then "0" else "") & Trim_Nat (S);
      BW  : constant Natural := UI.UI_Text_Width (Lbl) + 12;
      BH  : constant Natural := UI.UI_Text_Height + 4;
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
   end Draw_Video_Overlay;

   ----------------------------------------------------------------------------
   --  Calm Empty State (48px CuBit Isometric photos icon + plain message)
   ----------------------------------------------------------------------------
   procedure Draw_Empty_Canvas
     (V        : in out View_State;
      C        : UI.Canvas;
      Area     : UI.Rect;
      On_Dark  : Boolean;
      Has_Filt : Boolean;
      Colors   : UI.Theme)
   is
      Title : constant String :=
        (if Has_Filt then "No photos match your search" else "This folder has no photos");
      Sub   : constant String :=
        (if Has_Filt then "Try a different keyword or date, or press Esc to clear."
         else "Open a folder with JPEG, PNG, BMP, QOI, or PPM images.");
      Ink_T : constant UI.Color := (if On_Dark then UI.Color (16#FFE2_E8F0#) else Colors.text);
      Ink_S : constant UI.Color := (if On_Dark then UI.Color (16#FF94_A3B8#) else Colors.muted);
      Clip  : constant UI.Canvas := UI.With_Clip (C, Area);
      TW    : constant Natural := UI.Emphasis_Text_Width (Title);
      SW    : constant Natural := UI.UI_Text_Width (Sub);
      CX    : constant Natural := Area.x + Area.w / 2;
      Top_Y : constant Natural :=
        Area.y + (if Area.h > 96 then (Area.h - 96) / 2 else 8);
   begin
      if Area.w < 64 or else Area.h < 64 then
         return;
      end if;
      Icons.Draw_Icon (Clip, (CX - 24, Top_Y, 48, 48), V.Empty_Icon);
      UI.Draw_Emphasis_Text_Transparent
        (Clip,
         (if Area.w > TW then Area.x + (Area.w - TW) / 2 else Area.x + 8),
         Top_Y + 56, Title, Ink_T);
      if Area.h >= 110 then
         UI.Draw_UI_Text_Transparent
           (Clip,
            (if Area.w > SW then Area.x + (Area.w - SW) / 2 else Area.x + 8),
            Top_Y + 78, Sub, Ink_S);
      end if;
   end Draw_Empty_Canvas;

   ----------------------------------------------------------------------------
   --  Custom Block: Single-Photo Stage + Theme-Aware Beveled Filmstrip Tray
   ----------------------------------------------------------------------------
   procedure Draw_Photo_Stage_And_Strip
     (V          : in out View_State;
      C          : UI.Canvas;
      UI_St      : in out State.UI_State;
      Map        : in out Ctrls.Control_Map;
      Stage_R    : UI.Rect;
      Strip_R    : UI.Rect;
      Colors     : UI.Theme;
      Popup_Open : Boolean;
      Has_Filter : Boolean;
      Action     : in out Host_Action)
   is
      Dark      : constant Boolean := UI.Is_Dark_Theme (Colors);
      Stage_Bg  : constant UI.Color :=
        (if Dark then UI.Color (16#FF14_1920#) else UI.Color (16#FF1E_242D#));
      Tray_Bg   : constant UI.Color :=
        (if Dark then UI.Blend (Colors.shadow, Colors.panel, 130)
         else UI.Blend (Colors.shadow, Colors.face, 42));
      Card_Sel  : constant UI.Color :=
        (if Dark then UI.Blend (Colors.accent, Colors.panel, 65) else Colors.panel);
      Stage_In  : constant UI.Rect :=
        (Stage_R.x + 2, Stage_R.y + 2,
         UI.Sub_Clamp (Stage_R.w, 4),
         UI.Sub_Clamp (Stage_R.h, 4));
   begin
      --  1. Deep recessed dark-slate photo stage
      if not UI.Is_Empty (Stage_R) then
         UI.Fill_Rect (C, Stage_R, Stage_Bg);
         UI.Stroke_Rect (C, Stage_R, Colors.edge, Colors.highlight);
         if Stage_In.w > 4 and then Stage_In.h > 4 then
            UI.Stroke_Rect
              (C, (Stage_R.x + 1, Stage_R.y + 1, Stage_R.w - 2, Stage_R.h - 2),
               UI.Color (16#FF10_141A#), UI.Color (16#FF33_3D4A#));
         end if;

         if PM.Has_Selection (V.Model)
           and then V.Model.Cache (2).Pixels /= null
           and then V.Model.Cache (2).W > 0
           and then V.Model.Cache (2).H > 0
           and then Stage_In.w > 32
           and then Stage_In.h > 32
         then
            declare
               Pad_S  : constant Natural := 16;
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
               UI.Fill_Rect (C, (DX - 1, DY - 1, DW + 2, DH + 2), UI.Color (16#FF0C_1015#));
               Blit_Buffer (C, V.Model.Cache (2).Pixels.all, SW, SH, (DX, DY, DW, DH),
                            Crop_X, Crop_Y, Crop_W, Crop_H);
               if Cur_P.Kind = PM.Kind_Video then
                  Draw_Video_Overlay (C, (DX, DY, DW, DH), Cur_P.Duration_S);
               end if;

               --  Click-drag pan when zoomed in
               Ctrls.Add_Surface (Map, ID_STAGE_SURF, Stage_In);
               if not Popup_Open and then V.Model.Zoom /= PM.Zoom_Fit then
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
            Draw_Empty_Canvas (V, C, Stage_In, On_Dark => True, Has_Filt => Has_Filter, Colors => Colors);
         end if;
      end if;

      --  2. Theme-aware sunken beveled filmstrip tray
      if not UI.Is_Empty (Strip_R) and then Strip_R.h >= 72 then
         UI.Fill_Rect (C, Strip_R, Tray_Bg);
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
            Clip_S   : constant UI.Canvas := UI.With_Clip (C, Strip_R);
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
                        UI.Fill_Rect (C, FrameR, Card_Sel);
                     else
                        UI.Fill_Rect (C, FrameR, Colors.panel);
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
                        Draw_Video_Overlay (C, ImgR, P.Duration_S);
                     end if;

                     if Sel and then not V.Model.Show_Inspector then
                        declare
                           Cap : constant String := Img.Image (P.Filename);
                           CW  : constant Natural := UI.Emphasis_Text_Width (Cap);
                           CX  : constant Natural :=
                             Natural'Max
                               (Strip_R.x + 8,
                                Natural'Min
                                  (UI.Sub_Clamp (Strip_R.x + Strip_R.w, CW + 8),
                                   (if TX + Tile_W / 2 > CW / 2
                                    then TX + Tile_W / 2 - CW / 2
                                    else Strip_R.x + 8)));
                        begin
                           UI.Draw_Emphasis_Text_Transparent
                             (Clip_S, CX, Tile_Y + Tile_H + 6, Cap, Colors.text);
                        end;
                     end if;

                     if not Popup_Open and then UI_St.pointer.pressed
                       and then UI.Point_In_Rect (UI_St.pointer.x, UI_St.pointer.y, FrameR)
                     then
                        PM.Select_Visible (V.Model, V_Pos);
                        Clear_Status (V);
                        Action := Action_Selection_Changed;
                        State.Request_Followup_Render (UI_St);
                     end if;
                  end;
               end;
            end loop;
         end;
      end if;
   end Draw_Photo_Stage_And_Strip;

   ----------------------------------------------------------------------------
   --  Custom Block: Scannable Theme-Aware Multi-Column Folder Thumbnail Grid
   ----------------------------------------------------------------------------
   procedure Draw_Photo_Grid
     (V          : in out View_State;
      C          : UI.Canvas;
      UI_St      : in out State.UI_State;
      Map        : in out Ctrls.Control_Map;
      Grid_R     : UI.Rect;
      Colors     : UI.Theme;
      Popup_Open : Boolean;
      Has_Filter : Boolean;
      Action     : in out Host_Action)
   is
      Dark     : constant Boolean := UI.Is_Dark_Theme (Colors);
      Grid_Bg  : constant UI.Color :=
        (if Dark then UI.Blend (Colors.shadow, Colors.panel, 130)
         else UI.Blend (Colors.shadow, Colors.face, 42));
      Card_Sel : constant UI.Color :=
        (if Dark then UI.Blend (Colors.accent, Colors.panel, 48)
         else UI.Blend (Colors.accent, Colors.panel, 22));
      Clip_G   : constant UI.Canvas := UI.With_Clip (C, (Grid_R.x + 1, Grid_R.y + 1,
                                                         UI.Sub_Clamp (Grid_R.w, 2),
                                                         UI.Sub_Clamp (Grid_R.h, 2)));
   begin
      if UI.Is_Empty (Grid_R) then
         return;
      end if;
      UI.Fill_Rect (C, Grid_R, Grid_Bg);
      UI.Stroke_Rect (C, Grid_R, Colors.edge, Colors.highlight);
      Ctrls.Add_Surface (Map, ID_GRID_SURF, Grid_R);

      if V.Model.Visible_Count = 0 then
         V.Grid_Max_Scroll := 0;
         V.Grid_Scroll_Y := 0;
         Draw_Empty_Canvas (V, C, Grid_R, On_Dark => False, Has_Filt => Has_Filter, Colors => Colors);
         return;
      end if;

      declare
         Pad_G   : constant Natural := 12;
         Gap_G   : constant Natural := 12;
         Cols    : constant Positive :=
           (if Grid_R.w >= 720 then 4 elsif Grid_R.w >= 490 then 3 else 2);
         Card_W  : constant Natural :=
           (if Grid_R.w > 2 * Pad_G + (Cols - 1) * Gap_G
            then (Grid_R.w - 2 * Pad_G - (Cols - 1) * Gap_G) / Cols
            else 150);
         Pic_H   : constant Natural := (Card_W * 60) / 100;
         Card_H  : constant Natural := Pic_H + 46;
         Rows    : constant Positive := (V.Model.Visible_Count + Cols - 1) / Cols;
         Total_H : constant Natural := 2 * Pad_G + Rows * Card_H + (Rows - 1) * Gap_G;
      begin
         V.Grid_Max_Scroll := (if Total_H > Grid_R.h then Total_H - Grid_R.h else 0);
         V.Grid_Scroll_Y := Natural'Min (V.Grid_Scroll_Y, V.Grid_Max_Scroll);

         for V_Pos in 1 .. V.Model.Visible_Count loop
            declare
               Col    : constant Natural := (V_Pos - 1) mod Cols;
               Row    : constant Natural := (V_Pos - 1) / Cols;
               CX     : constant Natural := Grid_R.x + Pad_G + Col * (Card_W + Gap_G);
               CY_Int : constant Integer :=
                 Integer (Grid_R.y + Pad_G + Row * (Card_H + Gap_G)) - Integer (V.Grid_Scroll_Y);
            begin
               if CY_Int + Integer (Card_H) >= Integer (Grid_R.y)
                 and then CY_Int < Integer (Grid_R.y + Grid_R.h)
                 and then CY_Int >= 0
               then
                  declare
                     CY   : constant Natural := Natural (CY_Int);
                     Card : constant UI.Rect := (CX, CY, Card_W, Card_H);
                     PicR : constant UI.Rect := (CX + 6, CY + 6, UI.Sub_Clamp (Card_W, 12), Pic_H);
                     TxtR : constant UI.Rect := (CX + 7, CY + Pic_H + 8, UI.Sub_Clamp (Card_W, 14), 36);
                     TxtC : constant UI.Canvas := UI.With_Clip (Clip_G, TxtR);
                     P    : PM.Photo_Entry renames V.Model.Photos (V.Model.Visible (V_Pos));
                     Sel  : constant Boolean := (V_Pos = V.Model.Selected_Pos);
                  begin
                     if Sel then
                        UI.Fill_Rect (Clip_G, (CX - 2, CY - 2, Card_W + 4, Card_H + 4), Colors.accent);
                        UI.Fill_Rect (Clip_G, Card, Card_Sel);
                     else
                        UI.Draw_Raised_Box (Clip_G, Card, Colors);
                     end if;

                     if P.Thumb_Ready and then P.Thumb /= null then
                        declare
                           T_Buf : Img.Pixel_Buffer (0 .. PM.Thumb_Px - 1)
                             with Import, Address => P.Thumb.all (0)'Address;
                        begin
                           Blit_Buffer (Clip_G, T_Buf, PM.Thumb_W, PM.Thumb_H, PicR);
                        end;
                     end if;
                     UI.Stroke_Rect (Clip_G, PicR, Colors.edge, Colors.edge);
                     if P.Kind = PM.Kind_Video then
                        Draw_Video_Overlay (Clip_G, PicR, P.Duration_S);
                     end if;

                     declare
                        Name  : constant String := Pretty_Title (Img.Image (P.Filename));
                        DateS : constant String :=
                          (if P.EXIF.Date_Taken.Len >= 10
                           then P.EXIF.Date_Taken.Data (1 .. 10)
                           else PM.Format_Size (P.File_Bytes));
                     begin
                        if Sel then
                           UI.Draw_Emphasis_Text_Transparent (TxtC, CX + 7, CY + Pic_H + 10, Name, Colors.text);
                        else
                           UI.Draw_UI_Text_Transparent (TxtC, CX + 7, CY + Pic_H + 10, Name, Colors.text);
                        end if;
                        UI.Draw_UI_Text_Transparent (TxtC, CX + 7, CY + Pic_H + 27, DateS, Colors.muted);
                     end;

                     if not Popup_Open and then UI_St.pointer.pressed
                       and then UI.Point_In_Rect (UI_St.pointer.x, UI_St.pointer.y, Grid_R)
                       and then UI.Point_In_Rect (UI_St.pointer.x, UI_St.pointer.y, Card)
                     then
                        if Sel then
                           V.Model.Mode := PM.Mode_Photo;
                        else
                           PM.Select_Visible (V.Model, V_Pos);
                        end if;
                        Clear_Status (V);
                        Action := Action_Selection_Changed;
                        State.Request_Followup_Render (UI_St);
                     end if;
                  end;
               end if;
            end;
         end loop;
      end;
   end Draw_Photo_Grid;

   ----------------------------------------------------------------------------
   --  Main Render (CuBit.UI.Boxes + CuBit.UI.Boxes.Render)
   ----------------------------------------------------------------------------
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
      Menu_Rect  : constant UI.Rect := (Full.x, Full.y, Full.w, Natural'Min (MENU_HEIGHT, Full.h));
      Shell_Rect : constant UI.Rect :=
        (Full.x, Full.y + Menu_Rect.h, Full.w, UI.Sub_Clamp (Full.h, Menu_Rect.h));
      Menu_Def   : constant Menus.Model := Build_Menu_Model (V);
      S_Def      : constant Combo.Model := Sort_Model;
      Sort_W     : constant Natural := Combo.Preferred_Width (S_Def, Min_Width => 96);
      Search_Str : constant String := Search_Edits.Content (V.Search_Edit);
      Has_Search : constant Boolean := Search_Str'Length > 0;
      Help_Open  : constant Boolean := MD.Is_Open (V.Help_Dialog);
      Popup_Open : constant Boolean :=
        Help_Open
        or else Combo.Is_Open (V.Sort_Combo)
        or else Menus.Is_Open (V.Menu_State);
      Slide_Lbl  : constant String := (if V.Model.Slideshow_On then "Stop" else "Slide");
      Has_Sel    : constant Boolean := PM.Has_Selection (V.Model);
      Split_W    : constant Natural := UI.Sub_Clamp (Shell_Rect.w, 2 * Metrics.Space_M);
      Min_Left   : constant Natural := 360;
      Min_Right  : constant Natural := 296;
   begin
      Action := Action_None;
      Ensure_Icons_Loaded (V);
      TT.Clear (V.Tips);
      UI.Fill_Rect (C, Full, Colors.face);

      if not V.Split_Sized and then Split_W >= Min_Left + Min_Right + 7 then
         V.Split_Pos := (Split_W * 68) / 100;
         V.Split_Sized := True;
      end if;

      -------------------------------------------------------------------------
      --  1. Build Canonical CuBit.UI.Boxes Layout Tree
      -------------------------------------------------------------------------
      B.Clear (V.Layout);
      B.Begin_App_Shell (V.Layout, Margin => Metrics.Space_M, Spacing => Metrics.Space_S);

         --  1A. Responsive Alloy Toolbar (single row at 1180px, wraps cleanly at 720px)
         B.Begin_Toolbar (V.Layout, Spacing => Metrics.Space_S);
            B.Begin_Flow_Row
              (V.Layout,
               Spacing      => Metrics.Space_S,
               Row_Spacing  => Metrics.Space_XS,
               Align        => B.Align_Center,
               Width_Growth => B.Fill);

               --  Cluster 1: Prev, Next, Photo|Grid, Slide
               B.Begin_Row (V.Layout, Spacing => Metrics.Space_XS, Align => B.Align_Center);
                  B.Add_Block
                    (V.Layout, B.Widget_Id (ID_BTN_PREV),
                     B.Fixed_Hint (30), B.Fixed_Hint (Metrics.Control_Height));
                  B.Add_Block
                    (V.Layout, B.Widget_Id (ID_BTN_NEXT),
                     B.Fixed_Hint (30), B.Fixed_Hint (Metrics.Control_Height));
                  B.Add_Segmented
                    (V.Layout, "Photo|Grid", PM.View_Mode'Pos (V.Model.Mode),
                     B.Widget_Id (ID_MODE_BASE));
                  BR.Add_Icon_Button
                    (V.Layout, Slide_Lbl, B.Widget_Id (ID_BTN_SLIDE),
                     Icon_Slot       => Small_Slot (Icon_Video),
                     Icon_Size       => 16,
                     Selected        => V.Model.Slideshow_On,
                     Tone            => (if V.Model.Slideshow_On then B.Button_Accent else B.Button_Normal),
                     Shortcut        => Chord_S,
                     Accessible_Name => (if V.Model.Slideshow_On then "Stop slideshow" else "Start slideshow"));
               B.End_Box (V.Layout);

               --  Cluster 2: Live Search + optional Clear + Sort Combo
               B.Begin_Row (V.Layout, Spacing => Metrics.Space_XS, Align => B.Align_Center);
                  B.Add_Block
                    (V.Layout, B.Widget_Id (ID_SEARCH_FIELD),
                     B.Fixed_Hint (188), B.Fixed_Hint (Metrics.Control_Height));
                  if Has_Search then
                     B.Add_Button (V.Layout, "Clear", B.Widget_Id (ID_BTN_CLEAR_SEARCH));
                  end if;
                  B.Add_Block
                    (V.Layout, ID_SORT_BLK,
                     B.Fixed_Hint (Sort_W), B.Fixed_Hint (Metrics.Control_Height));
               B.End_Box (V.Layout);

               --  Cluster 3: Zoom, Rotate, Inspector toggle, Contextual Help
               B.Begin_Row (V.Layout, Spacing => Metrics.Space_XS, Align => B.Align_Center);
                  B.Add_Segmented
                    (V.Layout, "Fit|100%|200%", PM.Zoom_Mode'Pos (V.Model.Zoom),
                     B.Widget_Id (ID_ZOOM_BASE));
                  BR.Add_Icon_Button
                    (V.Layout, "Rot L", B.Widget_Id (ID_BTN_ROT_L),
                     Icon_Slot       => Small_Slot (Icon_Rotate_Ccw),
                     Icon_Size       => 16,
                     Enabled         => Has_Sel,
                     Accessible_Name => "Rotate left 90 degrees");
                  BR.Add_Icon_Button
                    (V.Layout, "Rot R", B.Widget_Id (ID_BTN_ROT_R),
                     Icon_Slot       => Small_Slot (Icon_Rotate_Cw),
                     Icon_Size       => 16,
                     Enabled         => Has_Sel,
                     Accessible_Name => "Rotate right 90 degrees");
                  BR.Add_Icon_Button
                    (V.Layout, "Inspector", B.Widget_Id (ID_BTN_INSPECT),
                     Icon_Slot       => Small_Slot (Icon_Sidebar),
                     Icon_Size       => 16,
                     Selected        => V.Model.Show_Inspector,
                     Shortcut        => Chord_I,
                     Accessible_Name => "Toggle photo inspector");
                  B.Add_Context_Help
                    (V.Layout, B.Widget_Id (ID_HELP_VIEWER),
                     Title => "Photo Viewer & Search",
                     Text  => "Filter by filename, camera, tags, or EXIF date." & ASCII.LF
                              & "Try month filters (2026-10), ranges (2026-09-01..2026-10-10), "
                              & "or after:2026-10-14. Neighbors are prefetched for instant "
                              & "Left/Right browsing. At 100% or 200% zoom, drag the photo to pan.");
               B.End_Box (V.Layout);
            B.End_Box (V.Layout);
         B.End_Box (V.Layout);

         --  1B. Main Workspace: Resizable Split (Stage/Grid | Scrollable Inspector)
         if V.Model.Show_Inspector and then Split_W >= Min_Left + Min_Right + 7 then
            B.Begin_Split
              (V.Layout, B.Widget_Id (ID_SPLIT_MAIN),
               Position     => Natural'Max (Min_Left, Natural'Min (Split_W - Min_Right - 7, V.Split_Pos)),
               Vertical     => True,
               Min_First    => Min_Left,
               Min_Second   => Min_Right,
               Divider_Size => 7);
         end if;

         --  Left Pane: Stage + Filmstrip OR Grid Preview
         B.Begin_Column
           (V.Layout, Spacing => Metrics.Space_S,
            Width_Growth => B.Fill, Height_Growth => B.Fill);
            if V.Model.Mode = PM.Mode_Photo then
               B.Add_Block
                 (V.Layout, ID_STAGE_BLK,
                  B.Expand_Hint (Minimum => 260),
                  B.Expand_Hint (Minimum => 160));
               B.Add_Block
                 (V.Layout, ID_STRIP_BLK,
                  B.Expand_Hint (Minimum => 260),
                  B.Fixed_Hint ((if V.Model.Show_Inspector then 90 else 112)),
                  Scrolls => True);
            else
               B.Add_Block
                 (V.Layout, ID_GRID_BLK,
                  B.Expand_Hint (Minimum => 260),
                  B.Expand_Hint (Minimum => 180),
                  Scrolls => True);
            end if;
         B.End_Box (V.Layout);

         --  Right Pane: Scrollable Precision Form Inspector
         if V.Model.Show_Inspector and then Split_W >= Min_Left + Min_Right + 7 then
            B.Begin_Scroll
              (V.Layout, ID_INSP_SCROLL,
               Scroll_Y      => V.Insp_Scroll_Y,
               Min_Height    => 160,
               Padding       => 0,
               Spacing       => Metrics.Space_S,
               Sunken        => False,
               Width_Growth  => B.Fill,
               Height_Growth => B.Fill);

               if Has_Sel then
                  declare
                     P   : PM.Photo_Entry renames V.Model.Photos (PM.Active_Index (V.Model));
                     Exp : constant String :=
                       Img.Image (P.EXIF.Exposure) & "  " & Img.Image (P.EXIF.Aperture)
                       & "  ISO " & Trim_Nat (P.EXIF.ISO_Speed);
                  begin
                     --  Section 1: Photo Info (Hero 32px icon + Precision Form)
                     B.Begin_Section
                       (V.Layout, "Photo Info",
                        Padding       => Metrics.Space_S,
                        Spacing       => Metrics.Space_S,
                        Width_Growth  => B.Fill,
                        Height_Growth => B.From_Content);

                        B.Begin_Row
                          (V.Layout, Spacing => Metrics.Space_S, Align => B.Align_Center,
                           Width_Growth => B.Fill);
                           B.Add_Icon
                             (V.Layout,
                              Hero_Slot ((if P.Kind = PM.Kind_Video then Hero_Video else Hero_Photos)),
                              Edge => 32);
                           B.Begin_Column (V.Layout, Spacing => Metrics.Space_XS, Width_Growth => B.Fill);
                              B.Add_Wrapping_Label (V.Layout, Img.Image (P.Filename), B.Heading_Text);
                              --  Exception-only badges (never on healthy JPEG/PNG/Ready states!)
                              if P.Rot_Quarter /= 0 then
                                 B.Add_Badge
                                   (V.Layout,
                                    "Modified (" & Trim_Nat (P.Rot_Quarter * 90) & " deg)",
                                    B.Badge_Danger);
                              end if;
                              if V.Export_Error then
                                 B.Add_Badge (V.Layout, "Export Error", B.Badge_Danger);
                              end if;
                           B.End_Box (V.Layout);
                        B.End_Box (V.Layout);

                        B.Add_Separator (V.Layout);

                        B.Begin_Form
                          (V.Layout,
                           Row_Spacing     => Metrics.Space_XS,
                           Label_Gap       => Metrics.Space_M,
                           Min_Label_Width => 64);
                           B.Begin_Form_Row (V.Layout, "Format", Label_Style => B.Muted_Text);
                              B.Add_Wrapping_Label
                                (V.Layout,
                                 (if P.Kind = PM.Kind_Video then "Video (Preview)"
                                  else Img.Format_Name (P.Format)),
                                 B.Body_Text);
                           B.End_Box (V.Layout);

                           B.Begin_Form_Row (V.Layout, "Pixels", Label_Style => B.Muted_Text);
                              B.Add_Wrapping_Label
                                (V.Layout,
                                 Trim_Nat (P.Orig_W) & " x " & Trim_Nat (P.Orig_H) & " px",
                                 B.Body_Text);
                           B.End_Box (V.Layout);

                           B.Begin_Form_Row (V.Layout, "Size", Label_Style => B.Muted_Text);
                              B.Add_Wrapping_Label (V.Layout, PM.Format_Size (P.File_Bytes), B.Body_Text);
                           B.End_Box (V.Layout);

                           B.Begin_Form_Row (V.Layout, "Tags", Label_Style => B.Muted_Text);
                              B.Add_Wrapping_Label
                                (V.Layout,
                                 (if P.Tags.Len > 0 then Img.Image (P.Tags) else "-"),
                                 B.Body_Text);
                           B.End_Box (V.Layout);
                        B.End_Box (V.Layout);
                     B.End_Box (V.Layout);

                     --  Section 2: Camera & EXIF Precision Form
                     B.Begin_Section
                       (V.Layout, "Camera & EXIF",
                        Padding       => Metrics.Space_S,
                        Spacing       => Metrics.Space_S,
                        Width_Growth  => B.Fill,
                        Height_Growth => B.From_Content);

                        B.Begin_Form
                          (V.Layout,
                           Row_Spacing     => Metrics.Space_XS,
                           Label_Gap       => Metrics.Space_M,
                           Min_Label_Width => 64);
                           B.Begin_Form_Row (V.Layout, "Camera", Label_Style => B.Muted_Text);
                              B.Add_Wrapping_Label
                                (V.Layout,
                                 (if P.EXIF.Camera_Model.Len > 0 then Img.Image (P.EXIF.Camera_Model) else "-"),
                                 B.Body_Text);
                           B.End_Box (V.Layout);

                           B.Begin_Form_Row (V.Layout, "Lens", Label_Style => B.Muted_Text);
                              B.Add_Wrapping_Label
                                (V.Layout,
                                 (if P.EXIF.Lens_Model.Len > 0 then Img.Image (P.EXIF.Lens_Model) else "-"),
                                 B.Body_Text);
                           B.End_Box (V.Layout);

                           B.Begin_Form_Row (V.Layout, "Exposure", Label_Style => B.Muted_Text);
                              B.Add_Wrapping_Label
                                (V.Layout,
                                 (if P.EXIF.Has_EXIF then Exp else "-"),
                                 B.Body_Text);
                           B.End_Box (V.Layout);

                           B.Begin_Form_Row (V.Layout, "Focal", Label_Style => B.Muted_Text);
                              B.Add_Wrapping_Label
                                (V.Layout,
                                 (if P.EXIF.Focal_MM > 0 then Trim_Nat (P.EXIF.Focal_MM) & " mm" else "-"),
                                 B.Body_Text);
                           B.End_Box (V.Layout);

                           B.Begin_Form_Row (V.Layout, "Taken", Label_Style => B.Muted_Text);
                              B.Add_Wrapping_Label
                                (V.Layout,
                                 (if P.EXIF.Date_Taken.Len > 0 then Img.Image (P.EXIF.Date_Taken) else "-"),
                                 B.Body_Text);
                           B.End_Box (V.Layout);
                        B.End_Box (V.Layout);

                        B.Add_Separator (V.Layout);

                        B.Begin_Flow_Row
                          (V.Layout,
                           Spacing      => Metrics.Space_S,
                           Row_Spacing  => Metrics.Space_XS,
                           Align        => B.Align_Center,
                           Width_Growth => B.Fill);
                           BR.Add_Icon_Button
                             (V.Layout, "Wallpaper", B.Widget_Id (ID_BTN_WALL),
                              Icon_Slot       => Small_Slot (Icon_Files),
                              Icon_Size       => 16,
                              Accessible_Name => "Set as desktop wallpaper");
                           BR.Add_Icon_Button
                             (V.Layout, "Export PNG", B.Widget_Id (ID_BTN_EXPORT),
                              Icon_Slot       => Small_Slot (Icon_Save),
                              Icon_Size       => 16,
                              Accessible_Name => "Export lossless PNG");
                           if P.Rot_Quarter /= 0 then
                              BR.Add_Icon_Button
                                (V.Layout, "Reset", B.Widget_Id (ID_BTN_RESET_ROT),
                                 Icon_Slot       => Small_Slot (Icon_Reset),
                                 Icon_Size       => 16,
                                 Accessible_Name => "Reset rotation");
                           end if;
                           B.Add_Context_Help
                             (V.Layout, B.Widget_Id (ID_HELP_EXPORT),
                              Title => "Non-Destructive Rotation & Export",
                              Text  => "Rotations are lossless in memory; originals stay untouched." & ASCII.LF
                                       & "Export PNG writes a lossless RGB image with the current "
                                       & "orientation and strips camera EXIF and GPS metadata.");
                        B.End_Box (V.Layout);
                     B.End_Box (V.Layout);
                  end;
               else
                  B.Begin_Section
                    (V.Layout, "Photo Info",
                     Padding       => Metrics.Space_M,
                     Spacing       => Metrics.Space_S,
                     Width_Growth  => B.Fill,
                     Height_Growth => B.From_Content);
                     B.Add_Wrapping_Label
                       (V.Layout,
                        "Select a photo or clear the active filter to inspect file and camera EXIF details.",
                        B.Muted_Text);
                     if Has_Search then
                        B.Begin_Action_Bar (V.Layout, Trailing => False);
                           B.Add_Button (V.Layout, "Clear Search", B.Widget_Id (ID_BTN_EMPTY_CLEAR));
                        B.End_Box (V.Layout);
                     end if;
                  B.End_Box (V.Layout);
               end if;
            B.End_Box (V.Layout);
            B.End_Box (V.Layout); -- End Split
         end if;

         --  1C. Quiet Status Bar
         B.Add_Status_Bar (V.Layout, ID_STATUS_BAR);
      B.End_Box (V.Layout);

      B.Arrange (V.Layout, Shell_Rect);

      -------------------------------------------------------------------------
      --  2. Render Boxes Tree & Process Immediate-Mode Control Actions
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
         Idle_St : State.UI_State;
      begin
         Current_View := V'Unchecked_Access;
         if Popup_Open then
            BR.Draw (C, Idle_St, Map, V.Layout, Colors, Damage, Retained_Input => False, Extras => Extras);
         else
            BR.Draw (C, UI_St, Map, V.Layout, Colors, Damage, Retained_Input => False, Extras => Extras);
         end if;
         Current_View := null;
         V.Activate_Help_ID := Ctrls.NO_CONTROL;
      end;

      --  Sync inspector scroll offset
      if V.Model.Show_Inspector and then Split_W >= Min_Left + Min_Right + 7 then
         V.Insp_Scroll_Y := BR.Scroll_Value_Of (V.Layout, ID_INSP_SCROLL);
      end if;

      --  Interactive split sash drag
      if V.Model.Show_Inspector and then Split_W >= Min_Left + Min_Right + 7 and then not Popup_Open then
         declare
            Div : UI.Rect;
            Origin, Pos, Min_P, Max_P : Natural;
            Vert : Boolean;
            Div_Res : UI.Widget_Result;
            pragma Warnings (Off, Div_Res);
         begin
            B.Split_Info (V.Layout, B.Widget_Id (ID_SPLIT_MAIN), Div, Origin, Pos, Min_P, Max_P, Vert);
            if not UI.Is_Empty (Div) and then Max_P > Min_P then
               Div_Res := State.Button (UI_St, Div, State.Widget_ID (ID_SPLIT_MAIN));
               if State.Is_Last_Widget_Captured (UI_St) then
                  declare
                     Raw : constant Natural :=
                       (if UI_St.pointer.x > Origin then UI_St.pointer.x - Origin else 0);
                  begin
                     V.Split_Pos := Natural'Max (Min_P, Natural'Min (Max_P, Raw));
                     V.Split_Sized := True;
                  end;
               end if;
            end if;
         end;
      end if;

      --  Process Boxes toolbar & inspector activations
      if not Popup_Open then
         if BR.Activated (V.Layout, B.Widget_Id (ID_MODE_BASE)) then
            declare
               Sel : constant Natural := BR.Value_Of (V.Layout, B.Widget_Id (ID_MODE_BASE));
            begin
               if Sel <= 1 then
                  V.Model.Mode := PM.View_Mode'Val (Sel);
                  Clear_Status (V);
               end if;
            end;
         end if;

         if BR.Activated (V.Layout, B.Widget_Id (ID_BTN_SLIDE)) then
            V.Model.Slideshow_On := not V.Model.Slideshow_On;
            if V.Model.Slideshow_On then
               V.Model.Mode := PM.Mode_Photo;
               Set_Status (V, "Slideshow playing (3s interval) - press S to stop");
            else
               Clear_Status (V);
            end if;
         end if;

         if BR.Activated (V.Layout, B.Widget_Id (ID_BTN_CLEAR_SEARCH))
           or else BR.Activated (V.Layout, B.Widget_Id (ID_BTN_EMPTY_CLEAR))
         then
            declare
               Acc : Boolean := False;
            begin
               Search_Edits.Initialize (V.Search_Edit, "", Acc);
               pragma Unreferenced (Acc);
            end;
            V.Search_Focus := False;
            PM.Set_Search (V.Model, "");
            Clear_Status (V);
            Action := Action_Selection_Changed;
         end if;

         if BR.Activated (V.Layout, B.Widget_Id (ID_ZOOM_BASE)) then
            declare
               Sel : constant Natural := BR.Value_Of (V.Layout, B.Widget_Id (ID_ZOOM_BASE));
            begin
               if Sel <= 2 then
                  V.Model.Zoom := PM.Zoom_Mode'Val (Sel);
                  V.Model.Pan_X := 0;
                  V.Model.Pan_Y := 0;
               end if;
            end;
         end if;

         if BR.Activated (V.Layout, B.Widget_Id (ID_BTN_ROT_L)) then
            PM.Rotate_Active (V.Model, Clockwise => False);
            Set_Status (V, "Rotated 90 deg counter-clockwise");
            Action := Action_Selection_Changed;
         end if;

         if BR.Activated (V.Layout, B.Widget_Id (ID_BTN_ROT_R)) then
            PM.Rotate_Active (V.Model, Clockwise => True);
            Set_Status (V, "Rotated 90 deg clockwise");
            Action := Action_Selection_Changed;
         end if;

         if BR.Activated (V.Layout, B.Widget_Id (ID_BTN_INSPECT)) then
            V.Model.Show_Inspector := not V.Model.Show_Inspector;
         end if;

         if Has_Sel and then BR.Activated (V.Layout, B.Widget_Id (ID_BTN_WALL)) then
            declare
               P : PM.Photo_Entry renames V.Model.Photos (PM.Active_Index (V.Model));
            begin
               V.Model.Wallpaper_Set := P.Filename;
               Set_Status (V, "Wallpaper set to " & Img.Image (P.Filename));
               Action := Action_Set_Wallpaper;
            end;
         end if;

         if Has_Sel and then BR.Activated (V.Layout, B.Widget_Id (ID_BTN_EXPORT)) then
            V.Export_Error := False;
            Action := Action_Export_PNG;
         end if;

         if Has_Sel and then BR.Activated (V.Layout, B.Widget_Id (ID_BTN_RESET_ROT)) then
            declare
               Idx : constant Natural := PM.Active_Index (V.Model);
            begin
               while Idx > 0 and then V.Model.Photos (Idx).Rot_Quarter /= 0 loop
                  PM.Rotate_Active (V.Model, Clockwise => False);
               end loop;
               Set_Status (V, "Orientation restored");
               Action := Action_Selection_Changed;
            end;
         end if;
      end if;

      -------------------------------------------------------------------------
      --  3. Custom Blocks: Prev/Next Nav Buttons, Search Line_Edit, Stage/Grid
      -------------------------------------------------------------------------
      declare
         Idle_St : State.UI_State;
         Act_Btn : Boolean := False;
         PR      : constant UI.Rect := B.Bounds (V.Layout, B.Widget_Id (ID_BTN_PREV));
         NR      : constant UI.Rect := B.Bounds (V.Layout, B.Widget_Id (ID_BTN_NEXT));
         SR      : constant UI.Rect := B.Bounds (V.Layout, B.Widget_Id (ID_SEARCH_FIELD));
      begin
         if Popup_Open then
            Draw_Nav_Button (C, Idle_St, Map, V.Tips, ID_BTN_PREV, PR, Damage, Colors,
                             V.Small_Icons (Icon_Arrow_Back), "Previous photo", Chord_Left, Act_Btn);
            Draw_Nav_Button (C, Idle_St, Map, V.Tips, ID_BTN_NEXT, NR, Damage, Colors,
                             V.Small_Icons (Icon_Arrow_Fwd), "Next photo", Chord_Right, Act_Btn);
         else
            Draw_Nav_Button (C, UI_St, Map, V.Tips, ID_BTN_PREV, PR, Damage, Colors,
                             V.Small_Icons (Icon_Arrow_Back), "Previous photo", Chord_Left, Act_Btn);
            if Act_Btn then
               PM.Step_Prev (V.Model);
               Clear_Status (V);
               Action := Action_Selection_Changed;
            end if;

            Draw_Nav_Button (C, UI_St, Map, V.Tips, ID_BTN_NEXT, NR, Damage, Colors,
                             V.Small_Icons (Icon_Arrow_Fwd), "Next photo", Chord_Right, Act_Btn);
            if Act_Btn then
               PM.Step_Next (V.Model);
               Clear_Status (V);
               Action := Action_Selection_Changed;
            end if;
         end if;

         --  Search field (real Line_Edit cursor + accessible name + concise placeholder)
         if not UI.Is_Empty (SR) then
            Ctrls.Add (Map, ID_SEARCH_FIELD, SR, Damage, UI.Pointer_Text);
            Ctrls.Record_Semantic
              (Map, ID_SEARCH_FIELD, A11y.Role_Text_Field, SR, "Search photos",
               value => Search_Str,
               state => (Focused => V.Search_Focus, others => False));
            UI.Draw_Text_Edit_Field
              (C, SR, Colors, Search_Str,
               Search_Edits.Cursor (V.Search_Edit) - 1,
               Search_Edits.Selection_First (V.Search_Edit) - 1,
               Search_Edits.Selection_Last (V.Search_Edit) - 1,
               focused     => V.Search_Focus,
               hot         => (not Popup_Open and then UI_St.pointer.enabled
                               and then UI.Point_In_Rect (UI_St.pointer.x, UI_St.pointer.y, SR)),
               placeholder => "Search photos (/)");
            if not Popup_Open and then UI_St.pointer.pressed then
               if UI.Point_In_Rect (UI_St.pointer.x, UI_St.pointer.y, SR) then
                  V.Search_Focus := True;
               else
                  V.Search_Focus := False;
               end if;
            end if;
         end if;
      end;

      if V.Model.Mode = PM.Mode_Photo then
         Draw_Photo_Stage_And_Strip
           (V, C, UI_St, Map,
            B.Bounds (V.Layout, ID_STAGE_BLK),
            B.Bounds (V.Layout, ID_STRIP_BLK),
            Colors, Popup_Open, Has_Search, Action);
      else
         Draw_Photo_Grid
           (V, C, UI_St, Map,
            B.Bounds (V.Layout, ID_GRID_BLK),
            Colors, Popup_Open, Has_Search, Action);
      end if;

      -------------------------------------------------------------------------
      --  4. Quiet Bottom Status Bar (raised keycaps; zero duplicated dimensions)
      -------------------------------------------------------------------------
      declare
         Line    : SL.Line;
         Lead    : constant String := V.Status_Text (1 .. V.Status_Len);
         Folder  : constant String := Folder_Leaf (Img.Image (V.Model.Folder_Path));
         Right_S : constant String :=
           (if Has_Search
            then Trim_Nat (V.Model.Visible_Count) & " of " & Trim_Nat (V.Model.Total_Count) & " matching"
            elsif Has_Sel
            then Folder & " · " & Trim_Nat (V.Model.Selected_Pos) & " of " & Trim_Nat (V.Model.Visible_Count)
            else Folder & " · 0 items");
      begin
         SL.Clear (Line);
         SL.Add_Hint (Line, Chord_Left, "prev");
         SL.Add_Hint (Line, Chord_Right, "next");
         SL.Add_Hint (Line, Chord_G, "grid");
         SL.Add_Hint (Line, Chord_R, "rotate");
         SL.Add_Hint (Line, Chord_I, "info");
         SL.Draw (C, B.Bounds (V.Layout, ID_STATUS_BAR), Colors, Lead, Line, Right_S);
      end;

      -------------------------------------------------------------------------
      --  5. Top-Layer Overlays (Sort Combo, Menu Bar, Help Modal / Tooltips)
      -------------------------------------------------------------------------
      declare
         Sort_R : constant UI.Rect := B.Bounds (V.Layout, ID_SORT_BLK);
      begin
         if not UI.Is_Empty (Sort_R) then
            Combo.Sync_Selection
              (V.Sort_Combo, S_Def, PM.Sort_Mode'Pos (V.Model.Sort) + 1);
            Combo.Draw
              (C, Map, V.Sort_Combo, S_Def, ID_SORT_COMBO, Sort_R, Colors,
               Focused => False, Enabled => not Help_Open);
         end if;
      end;
      Menus.Draw
        (C, Map, V.Menu_State, Menu_Def, ID_MENU_BASE, Menu_Rect, Colors,
         Popup_Width => Menus.Required_Width (Menu_Def));

      if Help_Open then
         Ctrls.Clear (Map);
         MD.Draw (C, V.Help_Dialog, Full, Colors, UI_St.pointer.x, UI_St.pointer.y);
      else
         TT.Draw (C, V.Tip, V.Tips, Full, Colors);
      end if;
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

      if MD.Is_Open (V.Help_Dialog) then
         Handled := True;
         return;
      end if;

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
                        Set_Status (V, "Wallpaper set to " & Img.Image (V.Model.Wallpaper_Set));
                        Action := Action_Set_Wallpaper;
                     end if;
                  when CMD_EXPORT     => V.Export_Error := False; Action := Action_Export_PNG;
                  when CMD_CLOSE      => Action := Action_Close;
                  when CMD_VIEW_PHOTO => V.Model.Mode := PM.Mode_Photo; Clear_Status (V);
                  when CMD_VIEW_GRID  => V.Model.Mode := PM.Mode_Grid; Clear_Status (V);
                  when CMD_SLIDE      =>
                     if V.Model.Visible_Count > 0 then
                        V.Model.Slideshow_On := not V.Model.Slideshow_On;
                        if V.Model.Slideshow_On then
                           V.Model.Mode := PM.Mode_Photo;
                           Set_Status (V, "Slideshow playing (3s interval) - press S to stop");
                        else
                           Clear_Status (V);
                        end if;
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
                  Set_Status (V, "Sorted by " & S_Def.Choices (Sel).Caption.all);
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

      if MD.Is_Open (V.Help_Dialog) then
         declare
            Ans : MD.Answer;
            pragma Warnings (Off, Ans);
         begin
            MD.Handle_Key (V.Help_Dialog, (Pressed => Key, Modifiers => Mods), Ans);
         end;
         Handled := True;
         return;
      end if;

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
            Clear_Status (V);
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
                  Clear_Status (V);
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
                  Clear_Status (V);
                  Action := Action_Selection_Changed;
               end if;
            end;
            Handled := True;
            return;
         elsif Key = Keys.Left then
            Search_Edits.Move (V.Search_Edit, Search_Edits.Move_Left, Extend_Selection => Mods (Keys.Shift));
            Handled := True;
            return;
         elsif Key = Keys.Right then
            Search_Edits.Move (V.Search_Edit, Search_Edits.Move_Right, Extend_Selection => Mods (Keys.Shift));
            Handled := True;
            return;
         elsif Ctrl and then Key = Keys.A then
            Search_Edits.Select_All (V.Search_Edit);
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
                        Set_Status (V, "Wallpaper set to " & Img.Image (V.Model.Wallpaper_Set));
                        Action := Action_Set_Wallpaper;
                     end if;
                  when CMD_EXPORT     => V.Export_Error := False; Action := Action_Export_PNG;
                  when CMD_CLOSE      => Action := Action_Close;
                  when CMD_VIEW_PHOTO => V.Model.Mode := PM.Mode_Photo; Clear_Status (V);
                  when CMD_VIEW_GRID  => V.Model.Mode := PM.Mode_Grid; Clear_Status (V);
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

      if (Key = Keys.Slash and then not Ctrl) or else (Ctrl and then Key = Keys.F) then
         V.Search_Focus := True;
         Search_Edits.Select_All (V.Search_Edit);
         Handled := True;
      elsif Key = Keys.Right then
         PM.Step_Next (V.Model);
         Clear_Status (V);
         Handled := True;
         Action := Action_Selection_Changed;
      elsif Key = Keys.Left then
         PM.Step_Prev (V.Model);
         Clear_Status (V);
         Handled := True;
         Action := Action_Selection_Changed;
      elsif Key = Keys.Enter and then V.Model.Mode = PM.Mode_Grid and then PM.Has_Selection (V.Model) then
         V.Model.Mode := PM.Mode_Photo;
         Clear_Status (V);
         Handled := True;
      elsif Key = Keys.G and then not Ctrl then
         V.Model.Mode := (if V.Model.Mode = PM.Mode_Grid then PM.Mode_Photo else PM.Mode_Grid);
         Clear_Status (V);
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
            Set_Status (V, "Slideshow playing (3s interval) - press S to stop");
         else
            Clear_Status (V);
         end if;
         Handled := True;
      elsif Key = Keys.Escape then
         if V.Model.Slideshow_On then
            V.Model.Slideshow_On := False;
            Clear_Status (V);
            Handled := True;
         elsif Search_Edits.Content (V.Search_Edit)'Length > 0 then
            declare
               Acc : Boolean := False;
            begin
               Search_Edits.Initialize (V.Search_Edit, "", Acc);
               pragma Unreferenced (Acc);
            end;
            PM.Set_Search (V.Model, "");
            Clear_Status (V);
            Handled := True;
            Action := Action_Selection_Changed;
         end if;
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
      if MD.Is_Open (V.Help_Dialog) then
         Handled := True;
         return;
      end if;
      if V.Search_Focus and then Text'Length > 0 then
         Search_Edits.Insert (V.Search_Edit, Text, Mod_E);
         if Mod_E then
            PM.Set_Search (V.Model, Search_Edits.Content (V.Search_Edit));
            Clear_Status (V);
            Action := Action_Selection_Changed;
         end if;
         Handled := True;
      end if;
   end Handle_Text;

   procedure Handle_Wheel
     (V       : in out View_State;
      X, Y    : Natural;
      Delta_Y : Integer;
      Handled : out Boolean;
      Action  : out Host_Action)
   is
      Target : constant B.Widget_Id := B.Scroll_Target (V.Layout, X, Y);
      Step   : constant Natural := 48;
   begin
      Handled := False;
      Action := Action_None;
      if MD.Is_Open (V.Help_Dialog) or else Delta_Y = 0 then
         return;
      end if;

      if Target = ID_INSP_SCROLL then
         declare
            View_R, Bar_R : UI.Rect;
            Content_H, Max_S, Clamped : Natural;
            Needs_B : Boolean;
            pragma Warnings (Off, View_R);
            pragma Warnings (Off, Bar_R);
            pragma Warnings (Off, Content_H);
            pragma Warnings (Off, Clamped);
            pragma Warnings (Off, Needs_B);
         begin
            B.Scroll_Info (V.Layout, ID_INSP_SCROLL, View_R, Bar_R, Content_H, Max_S, Clamped, Needs_B);
            if Delta_Y > 0 then
               V.Insp_Scroll_Y := UI.Sub_Clamp (V.Insp_Scroll_Y, Step);
            else
               V.Insp_Scroll_Y := Natural'Min (Max_S, V.Insp_Scroll_Y + Step);
            end if;
            Handled := True;
         end;
      elsif Target = ID_GRID_BLK then
         if Delta_Y > 0 then
            V.Grid_Scroll_Y := UI.Sub_Clamp (V.Grid_Scroll_Y, Step);
         else
            V.Grid_Scroll_Y := Natural'Min (V.Grid_Max_Scroll, V.Grid_Scroll_Y + Step);
         end if;
         Handled := True;
      elsif Target = ID_STRIP_BLK then
         if Delta_Y > 0 then
            PM.Step_Prev (V.Model);
         else
            PM.Step_Next (V.Model);
         end if;
         Clear_Status (V);
         Action := Action_Selection_Changed;
         Handled := True;
      end if;
   end Handle_Wheel;

   function Next_Tooltip_Deadline (V : View_State) return Unsigned_64 is
     (TT.Next_Deadline (V.Tip));

   procedure Tick_Tooltip
     (V      : in out View_State;
      Now_Ms : Unsigned_64;
      Damage : out CuBit.UI.Rect)
   is
   begin
      TT.Tick (V.Tip, V.Tips, Now_Ms, Damage);
   end Tick_Tooltip;

   procedure Dismiss_Tooltip (V : in out View_State; Damage : out CuBit.UI.Rect) is
   begin
      TT.Dismiss (V.Tip, Damage);
   end Dismiss_Tooltip;
end Photos_View;
